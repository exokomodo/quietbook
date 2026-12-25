#!/usr/bin/env bash
# Refreshes bazelVendorHash in nix/quietbook-pkg.nix; see --help.
set -euo pipefail

usage() {
  cat <<'EOF'
Usage: nix/update-bazel-vendor.sh [--check]

Downloads the external archives that the Bazel build needs, and writes their
hash for this system to bazelVendorHashes in nix/quietbook-pkg.nix. The hash
depends on the system, so run this once on each one you build for.

Run it after changing MODULE.bazel, MODULE.bazel.lock, or third_party/summa,
or after `nix flake update` brings a new Bazel.

  --check     Change nothing; exit 1 if the hash is out of date
  -h, --help  Show this help and exit
EOF
}

check=false
case "${1-}" in
  "") ;;
  --check) check=true ;;
  -h | --help) usage; exit 0 ;;
  *) usage >&2; exit 2 ;;
esac

root=$(cd "$(dirname "$0")/.." && pwd)
readonly root package="$root/nix/quietbook-pkg.nix"

if ! command -v nix >/dev/null; then
  echo "error: nix is not installed. Get it from https://nixos.org/download, then run this again." >&2
  exit 1
fi
if [ ! -e "$root/third_party/summa/MODULE.bazel" ]; then
  echo "error: third_party/summa is empty. Run: git submodule update --init --recursive" >&2
  exit 1
fi

nix=(nix --extra-experimental-features 'nix-command flakes')
system=$("${nix[@]}" eval --impure --raw --expr builtins.currentSystem)
readonly nix system
old=$(sed -n "s/^    $system = \(.*\);\$/\1/p" "$package")
if [ -z "$old" ]; then
  echo "error: no line like '    $system = \"sha256-...\";' in $package. Add it to bazelVendorHashes, then run this again." >&2
  exit 1
fi

# A fake hash makes Nix download everything again and report the real hash.
echo "Downloading Bazel's external archives. This takes a few minutes..." >&2
log=$("${nix[@]}" build --no-link --impure --expr "
  let
    flake = builtins.getFlake \"path:$root\";
    pkgs = flake.inputs.nixpkgs.legacyPackages.\${builtins.currentSystem};
  in
  (flake.lib.mkQuietbookPackage { inherit pkgs; bazelVendorHash = pkgs.lib.fakeHash; }).bazelVendor
" 2>&1) || true
new=$(printf '%s\n' "$log" | sed -n 's/^ *got: *\(sha256-[A-Za-z0-9+/=]*\).*$/\1/p')
if [ -z "$new" ]; then
  printf '%s\n' "$log" >&2
  echo "error: the download failed, so there is no new hash. Fix the problem above, then run this again." >&2
  exit 1
fi

if [ "\"$new\"" = "$old" ]; then
  echo "The $system hash is up to date: $new"
elif $check; then
  echo "The $system hash is $old but should be \"$new\". Run: nix/update-bazel-vendor.sh" >&2
  exit 1
else
  text=$(sed "s|^    $system = .*;\$|    $system = \"$new\";|" "$package")
  printf '%s\n' "$text" >"$package"
  echo "The $system hash is now $new. Next, run: nix build .#quietbook"
fi
