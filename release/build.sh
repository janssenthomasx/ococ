#!/usr/bin/env bash
# Build a release tarball with the same shape the opencode installer
# expects: cli-<target>-<version>.tgz containing package/bin/opencode.
set -euo pipefail

APP=opencode
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUT_DIR="$ROOT/dist"
VERSION="${VERSION:-}"

usage() {
    cat <<EOF
Usage: release/build.sh [options]

Options:
    -h, --help              Display this help message
    -v, --version <version> Release version (default: version in lib/cli.ml)
        --out <dir>         Output directory (default: dist/)
EOF
}

while [[ $# -gt 0 ]]; do
    case "$1" in
        -h|--help) usage; exit 0 ;;
        -v|--version) VERSION="${2:?--version requires a version argument}"; shift 2 ;;
        --out) OUT_DIR="${2:?--out requires a directory argument}"; shift 2 ;;
        *) echo "Unknown option '$1'" >&2; usage >&2; exit 1 ;;
    esac
done

if [ -z "$VERSION" ]; then
    VERSION=$(sed -n 's/^let version = "\([^"]*\)".*/\1/p' "$ROOT/lib/cli.ml" | head -n 1)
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
if [ "$arch" = "x64" ] && [ "$os" = "linux" ] && ! grep -qwi avx2 /proc/cpuinfo 2>/dev/null; then
    target="$target-baseline"
fi
if [ "$os" = "linux" ]; then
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
chmod 755 "$OUT_DIR/install.sh"

# Checksums in sha256sum format so installers can verify downloads.
if command -v sha256sum >/dev/null 2>&1; then
    (cd "$OUT_DIR" && sha256sum "$filename" install.sh > checksums.txt)
elif command -v shasum >/dev/null 2>&1; then
    (cd "$OUT_DIR" && shasum -a 256 "$filename" install.sh > checksums.txt)
else
    echo "Warning: no sha256sum/shasum found, skipping checksums.txt" >&2
fi

echo "Built $OUT_DIR/$filename"
echo "Target: $target  Version: $VERSION"
ls -lh "$OUT_DIR/$filename"
