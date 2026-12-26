# The body of quietbook-install. installer.nix adds the shell options, PATH, and QUIETBOOK_SYSTEM.

readonly mnt=/mnt/quietbook
readonly min_gib=20

usage() {
  cat <<'EOF'
Usage: sudo quietbook-install [DISK]

Puts QuietBook on a disk inside this computer, so that it starts without the USB
stick. Everything on that disk is erased, including Windows or macOS.

  DISK        The disk to erase, such as /dev/sda. Leave it out to choose from a list.
  -h, --help  Show this help and exit

Nothing is changed until you type ERASE. The disk gets three partitions: one to
start from, the QuietBook system, and /var/lib/quietbook, where the kids' work is
kept. You do not need this helper to use QuietBook from the USB stick.
EOF
}

die() {
  echo "quietbook-install: $*" >&2
  exit 1
}

list_disks() {
  lsblk --nodeps --noheadings --paths --exclude 1,2,7,11,253 --output NAME,SIZE,MODEL
}

case "${1-}" in
  -h | --help) usage; exit 0 ;;
  -*) usage >&2; exit 2 ;;
esac
if [ $# -gt 1 ]; then
  usage >&2
  exit 2
fi
if [ "$EUID" -ne 0 ]; then
  die "this needs administrator rights. Run: sudo quietbook-install"
fi
if [ ! -t 0 ]; then
  die "this asks before it erases anything, so run it from a keyboard, not from a script."
fi
if [ ! -d /sys/firmware/efi ]; then
  die "this computer started in legacy BIOS mode. In its firmware settings choose UEFI, then start from the USB stick again. If it has no UEFI, keep using the USB stick."
fi

disk=${1-}
if [ -z "$disk" ]; then
  echo "Disks in this computer:"
  list_disks
  echo
  read -r -p "Which disk should QuietBook erase and use? (such as /dev/sda; Enter to stop) " disk
  [ -n "$disk" ] || die "stopped. Nothing was changed."
fi

[ -b "$disk" ] || die "$disk is not a disk. Run quietbook-install without a disk to see the list."
disk=$(readlink -f "$disk")
[ "$(lsblk --nodeps --noheadings --output TYPE "$disk")" = disk ] ||
  die "$disk is only part of a disk. Run quietbook-install without a disk to see the list."
if lsblk --noheadings --output MOUNTPOINTS "$disk" | grep -q '[^[:space:]]'; then
  die "$disk is in use. It may be the USB stick that this computer started from. Choose another disk."
fi
[ "$(lsblk --nodeps --noheadings --bytes --output SIZE "$disk" | tr -d ' ')" -ge $((min_gib * 1024 ** 3)) ] ||
  die "$disk is too small. QuietBook needs a disk of at least $min_gib GiB."

echo
echo "This is on $disk now:"
lsblk --output NAME,SIZE,FSTYPE,LABEL,MODEL "$disk"
echo
echo "ALL OF IT WILL BE ERASED, and it cannot be brought back. If you may want Windows or"
echo "macOS on this computer again, first back up its files and make its recovery USB stick."
echo
read -r -p "To erase $disk and install QuietBook, type ERASE: " answer
[ "$answer" = ERASE ] || die "stopped. Nothing was changed."

finish() {
  local -r status=$?
  if mountpoint -q "$mnt"; then umount -R "$mnt"; fi
  if [ "$status" -ne 0 ]; then
    echo "quietbook-install: the installation did not finish, so $disk will not start yet. Fix the problem above, then run this again." >&2
  fi
}
trap finish EXIT

echo "Erasing $disk..."
sfdisk --quiet --wipe always --wipe-partitions always "$disk" <<'EOF'
label: gpt
size=1GiB, type=uefi, name=QB_BOOT
size=14GiB, type=linux, name=QB_ROOT
type=linux, name=QB_DATA
EOF
udevadm settle
mapfile -t parts < <(lsblk --noheadings --list --paths --output NAME,TYPE "$disk" | awk '$2 == "part" { print $1 }')
[ "${#parts[@]}" -eq 3 ] || die "could not find the new partitions on $disk."
mkfs.vfat -F 32 -n QB_BOOT "${parts[0]}" >/dev/null
mkfs.ext4 -qF -L QB_ROOT "${parts[1]}"
mkfs.ext4 -qF -L QB_DATA "${parts[2]}"

echo "Copying QuietBook. This takes several minutes..."
mkdir -p "$mnt"
mount "${parts[1]}" "$mnt"
mkdir -p "$mnt/boot" "$mnt/var/lib/quietbook"
mount -o umask=077 "${parts[0]}" "$mnt/boot"
mount "${parts[2]}" "$mnt/var/lib/quietbook"
nixos-install --root "$mnt" --system "$QUIETBOOK_SYSTEM" --no-root-passwd --no-channel-copy \
  --option substituters ""
sync

cat <<EOF

QuietBook is installed. Turn the computer off with: sudo poweroff
Then remove the USB stick and turn it on again.

To go back to Windows or macOS later:
  - If it is on another disk in this computer, choose that disk in the firmware's boot menu.
  - If it was on $disk, start from a Windows installation USB stick, or macOS Recovery
    (hold Command-Option-R while turning on a Mac), and install it again. That erases
    QuietBook, so first copy anything you want to keep from the QB_DATA partition.
EOF
