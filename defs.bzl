"""Shared C flags, headless test rules, and the distribution tree for QuietBook."""

QUIETBOOK_COPTS = [
    "-std=c2x",
    "-Wall",
    "-Wextra",
    "-Wpedantic",
    "-Werror",
]

_TEST_ATTRS = {
    "entry": attr.label(
        allow_single_file = [".scm"],
        doc = "Cartridge to run; omit to launch the default QuietBook cartridge.",
    ),
    "srcs": attr.label_list(allow_files = True, doc = "Libraries and assets needed at runtime."),
    "lib_paths": attr.string_list(doc = "Package-relative .sld search directories."),
    "width": attr.int(default = 1280),
    "height": attr.int(default = 800),
    "seed": attr.int(default = 1),
    "frames": attr.int(default = 1),
    "room": attr.string(doc = "Initial room; omit for the default."),
    "littles": attr.bool(default = False, doc = "Run in Littles mode."),
    "_quietbook": attr.label(
        default = "//quietbook:quietbook",
        executable = True,
        cfg = "target",
    ),
}

def _shell_quote(s):
    return "'" + s.replace("'", "'\"'\"'") + "'"

def _script(ctx, body, files = []):
    """Writes a test script that defines run_quietbook, then executes body."""
    args = [
        "--headless",
        "--seed {}".format(ctx.attr.seed),
        "--frames {}".format(ctx.attr.frames),
        "--width {}".format(ctx.attr.width),
        "--height {}".format(ctx.attr.height),
    ]
    if ctx.file.entry:
        args.append('--cartridge "$ROOT"/' + _shell_quote(ctx.file.entry.short_path))
        files = files + [ctx.file.entry]
    for path in ctx.attr.lib_paths:
        args.append('--lib-path "$ROOT"/' + _shell_quote(ctx.label.package + "/" + path))
    if ctx.attr.room:
        args.append("--room " + _shell_quote(ctx.attr.room))
    if ctx.attr.littles:
        args.append("--littles")

    out = ctx.actions.declare_file(ctx.label.name + ".sh")
    ctx.actions.write(
        output = out,
        is_executable = True,
        content = """#!/usr/bin/env bash
set -euo pipefail
ROOT="${{RUNFILES_DIR:-${{TEST_SRCDIR:-$0.runfiles}}}}/{workspace}"
run_quietbook() {{
  "$ROOT"/{quietbook} {args} "$@"
}}
{body}
""".format(
            workspace = ctx.workspace_name,
            quietbook = _shell_quote(ctx.executable._quietbook.short_path),
            args = " ".join(args),
            body = body,
        ),
    )
    runfiles = ctx.runfiles(files = [ctx.executable._quietbook] + ctx.files.srcs + files)
    runfiles = runfiles.merge_all([
        target[DefaultInfo].default_runfiles
        for target in [ctx.attr._quietbook] + ctx.attr.srcs
    ])
    return [DefaultInfo(executable = out, runfiles = runfiles)]

def _quietbook_scheme_test_impl(ctx):
    return _script(ctx, """export HOME="$TEST_TMPDIR"
run_quietbook""")

quietbook_scheme_test = rule(
    doc = "Runs a cartridge headless; it fails by raising an error or exiting nonzero.",
    implementation = _quietbook_scheme_test_impl,
    test = True,
    attrs = _TEST_ATTRS,
)

def _quietbook_smoke_test_impl(ctx):
    replay = ctx.file.replay
    checks = "\n".join([
        'grep -qF -- {0} "$TEST_TMPDIR/1.dron" || {{ echo "Missing from DRON dump:" {0} >&2; cat "$TEST_TMPDIR/1.dron" >&2; exit 1; }}'.format(_shell_quote(needle))
        for needle in ctx.attr.expected_dron_substrings
    ])
    return _script(
        ctx,
        """for i in 1 2; do
  export HOME="$TEST_TMPDIR/home$i"
  mkdir -p "$HOME"
  run_quietbook{replay} --capture "$TEST_TMPDIR/$i.png" --dump-dron > "$TEST_TMPDIR/$i.dron"
done
cmp "$TEST_TMPDIR/1.png" "$TEST_TMPDIR/2.png"
diff -u "$TEST_TMPDIR/1.dron" "$TEST_TMPDIR/2.dron"
{checks}""".format(
            replay = ' --replay "$ROOT"/' + _shell_quote(replay.short_path) if replay else "",
            checks = checks,
        ),
        [replay] if replay else [],
    )

quietbook_smoke_test = rule(
    doc = "Runs QuietBook twice and requires identical frames and state, plus expected state.",
    implementation = _quietbook_smoke_test_impl,
    test = True,
    attrs = _TEST_ATTRS | {
        "expected_dron_substrings": attr.string_list(),
        "replay": attr.label(
            allow_single_file = [".dron"],
            doc = "Recorded inputs; its seed overrides `seed`.",
        ),
    },
)

def _quietbook_dist_tree_impl(ctx):
    share = "share/quietbook/"
    files = {"bin/quietbook": ctx.executable.binary}
    for f in ctx.files.scheme_srcs:
        files[share + f.short_path.removeprefix(ctx.label.package + "/")] = f
    for f in ctx.attr.simplogic[DefaultInfo].default_runfiles.files.to_list():
        if f.extension == "sld":
            files[share + "simplogic/lib/" + f.short_path.partition("/simplogic/lib/")[2]] = f

    out = ctx.actions.declare_directory(ctx.label.name)
    args = ctx.actions.args()
    args.add(out.path)
    for path, f in files.items():
        args.add(path)
        args.add(f)
    ctx.actions.run_shell(
        inputs = files.values(),
        outputs = [out],
        arguments = [args],
        mnemonic = "QuietbookDist",
        command = """set -eu
out="$1"
shift
while [ $# -gt 0 ]; do
  mkdir -p "$out/$(dirname "$1")"
  cp -L "$2" "$out/$1"
  shift 2
done
""",
    )
    return [DefaultInfo(files = depset([out]))]

quietbook_dist_tree = rule(
    doc = "Copies QuietBook into bin/ and share/quietbook/. A rule because a genrule cannot declare a directory.",
    implementation = _quietbook_dist_tree_impl,
    attrs = {
        "binary": attr.label(mandatory = True, executable = True, cfg = "target"),
        "scheme_srcs": attr.label_list(allow_files = True, doc = "This package's lib/ and cartridges/ files."),
        "simplogic": attr.label(mandatory = True, doc = "A target with simplogic's .sld files in its runfiles."),
    },
)
