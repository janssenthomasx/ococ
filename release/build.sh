#!/usr/bin/env bash
# Build a release tarball with the same shape the opencode installer
# expects: cli-<target>-<version>.tgz containing package/bin/opencode.
set -euo pipefail

APP=opencode
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUT_DIR="$ROOT/dist"
VERSION="${VERSION:-}"
REQUESTED_TARGET=""

usage() {
    cat <<EOF
Usage: release/build.sh [options]

Options:
    -h, --help              Display this help message
    -v, --version <version> Release version (default: aligned version in lib/cli_wire.ml)
        --out <dir>         Output directory (default: dist/)
        --target <target>   Build target suffix (default: host; see --list-targets)
        --list-targets      List the 12 release targets and exit
EOF
}

while [[ $# -gt 0 ]]; do
    case "$1" in
        -h|--help) usage; exit 0 ;;
        -v|--version) VERSION="${2:?--version requires a version argument}"; shift 2 ;;
        --out) OUT_DIR="${2:?--out requires a directory argument}"; shift 2 ;;
        --target) REQUESTED_TARGET="${2:?--target requires a target argument}"; shift 2 ;;
        --list-targets)
            # build.ts allTargets order; triple is the OCaml cross plan.
            cat <<'TARGETS'
linux-arm64 aarch64-linux-gnu
linux-x64 x86_64-linux-gnu
linux-x64-baseline x86_64-linux-gnu
linux-arm64-musl aarch64-linux-musl
linux-x64-musl x86_64-linux-musl
linux-x64-baseline-musl x86_64-linux-musl
darwin-arm64 aarch64-apple-darwin
darwin-x64 x86_64-apple-darwin
darwin-x64-baseline x86_64-apple-darwin
windows-arm64 aarch64-w64-mingw32
windows-x64 x86_64-w64-mingw32
windows-x64-baseline x86_64-w64-mingw32
TARGETS
            exit 0 ;;
        *) echo "Unknown option '$1'" >&2; usage >&2; exit 1 ;;
    esac
done

if [ -z "$VERSION" ]; then
    VERSION=$(sed -n 's/.*| Error _ -> "\([0-9][^"]*\)".*/\1/p' "$ROOT/lib/cli_wire.ml" | head -n 1)
fi
VERSION="${VERSION#v}"
if [ -z "$VERSION" ]; then
    echo "Error: could not determine version" >&2
    exit 1
fi

# Target naming mirrors the original installer: <os>-<arch> with
# -baseline (x64 without AVX2) and -musl suffixes on Linux.
raw_os=$(uname -s)
case "$raw_os" in
    Darwin*) os="darwin" ;;
    Linux*) os="linux" ;;
    MINGW*|MSYS*|CYGWIN*) os="windows" ;;
    *) os=$(echo "$raw_os" | tr '[:upper:]' '[:lower:]') ;;
esac
arch=$(uname -m)
case "$arch" in
    aarch64|arm64) arch="arm64" ;;
    x86_64|amd64) arch="x64" ;;
esac
case "$os-$arch" in
    linux-x64|linux-arm64|darwin-x64|darwin-arm64|windows-x64|windows-arm64) ;;
    *) echo "Unsupported OS/Arch: $os/$arch" >&2; exit 1 ;;
esac
target="$os-$arch"
if [ -n "$REQUESTED_TARGET" ]; then
    case "$REQUESTED_TARGET" in
        linux-arm64|linux-x64|linux-x64-baseline|linux-arm64-musl|linux-x64-musl|linux-x64-baseline-musl|darwin-arm64|darwin-x64|darwin-x64-baseline|windows-arm64|windows-x64|windows-x64-baseline) ;;
        *) echo "Unknown build target: $REQUESTED_TARGET" >&2; exit 1 ;;
    esac
    # The original cross-compiles every target with Bun from one host.
    # An OCaml build needs a cross toolchain per triple; only the host
    # target (and its baseline/musl naming) builds here.
    case "$REQUESTED_TARGET" in
        "$target"|"$target-baseline"|"$target-musl"|"$target-baseline-musl") target="$REQUESTED_TARGET" ;;
        *) echo "Error: cross target $REQUESTED_TARGET needs an OCaml cross toolchain for its triple (see --list-targets); this host builds $target" >&2; exit 1 ;;
    esac
fi
if [ -z "$REQUESTED_TARGET" ] && [ "$arch" = "x64" ] && [ "$os" = "linux" ] && ! grep -qwi avx2 /proc/cpuinfo 2>/dev/null; then
    target="$target-baseline"
fi
if [ -z "$REQUESTED_TARGET" ] && [ "$os" = "linux" ]; then
    if [ -f /etc/alpine-release ] || { command -v ldd >/dev/null 2>&1 && ldd --version 2>&1 | grep -qi musl; }; then
        target="$target-musl"
    fi
fi

cd "$ROOT"
dune build --profile release bin/main.exe
binary="$ROOT/_build/default/bin/main.exe"
if [ ! -f "$binary" ]; then
    echo "Error: built binary not found at $binary" >&2
    exit 1
fi

# Ubuntu 22.04 (glibc 2.35) is the floor: fail the release if the
# binary picked up a newer GLIBC symbol version (lib/pty_stubs.c
# pins the known ones; this catches future drift).
if [ "$os" = "linux" ] && command -v objdump >/dev/null 2>&1; then
    max_glibc=$(objdump -T "$binary" | grep -o 'GLIBC_[0-9.]*' | sort -Vu | tail -n 1)
    if [ -n "$max_glibc" ]; then
        echo "Max GLIBC symbol version: $max_glibc"
        if [ "$(printf '%s\nGLIBC_2.35\n' "$max_glibc" | sort -V | tail -n 1)" != "GLIBC_2.35" ]; then
            echo "Error: binary requires $max_glibc, above the glibc 2.35 (Ubuntu 22.04) floor" >&2
            objdump -T "$binary" | grep -E 'GLIBC_2\.(3[6-9]|[4-9][0-9])' >&2 || true
            exit 1
        fi
    fi
fi

mkdir -p "$OUT_DIR"
stage=$(mktemp -d "${TMPDIR:-/tmp}/opencode_release_XXXXXX")
trap 'rm -rf "$stage"' EXIT
mkdir -p "$stage/package/bin"
installed_binary="$APP"
if [ "$os" = "windows" ]; then
    installed_binary="$APP.exe"
fi
cp "$binary" "$stage/package/bin/$installed_binary"
chmod 755 "$stage/package/bin/$installed_binary"
cat > "$stage/package/package.json" <<EOF
{
  "name": "@opencode/cli-$target",
  "version": "$VERSION",
  "license": "MIT",
  "bin": {
    "opencode": "./bin/$installed_binary"
  },
  "files": [
    "bin"
  ]
}
EOF

filename="cli-$target-$VERSION.tgz"
tar -czf "$OUT_DIR/$filename" -C "$stage" package
cp "$ROOT/release/install.sh" "$OUT_DIR/install.sh"
# Version discovery for install.sh (stands in for the update API,
# which the OCaml build is not published to).
printf '%s\n' "$VERSION" > "$OUT_DIR/latest.txt"
# Standalone archive shape (pack.ts archive()): linux tar.gz with
# fixed timestamps, other targets zip; <binary>-<target>.<ext>.
case "$target" in
    linux-*)
        archive="opencode-$target.tar.gz"
        touch -d '1980-01-01T00:00:00Z' "$stage/package/bin/$installed_binary" 2>/dev/null || true
        tar --mtime=@0 --owner=0 --group=0 --numeric-owner -czf "$OUT_DIR/$archive" -C "$stage/package/bin" "$installed_binary" 2>/dev/null \
            || tar -czf "$OUT_DIR/$archive" -C "$stage/package/bin" "$installed_binary"
        ;;
    *)
        archive="opencode-$target.zip"
        if command -v zip >/dev/null 2>&1; then
            (cd "$stage/package/bin" && zip -X -q "$OUT_DIR/$archive" "$installed_binary")
        else
            archive=""
            echo "Warning: no zip found, skipping standalone archive" >&2
        fi
        ;;
esac
chmod 755 "$OUT_DIR/install.sh"

# Checksums in sha256sum format so installers can verify downloads.
if command -v sha256sum >/dev/null 2>&1; then
    (cd "$OUT_DIR" && sha256sum "$filename" install.sh latest.txt ${archive:+"$archive"} > checksums.txt)
elif command -v shasum >/dev/null 2>&1; then
    (cd "$OUT_DIR" && shasum -a 256 "$filename" install.sh latest.txt ${archive:+"$archive"} > checksums.txt)
else
    echo "Warning: no sha256sum/shasum found, skipping checksums.txt" >&2
fi

echo "Built $OUT_DIR/$filename"
echo "Target: $target  Version: $VERSION"
ls -lh "$OUT_DIR/$filename"
