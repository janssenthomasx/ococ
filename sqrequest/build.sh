#!/bin/sh
# Build sqrequest (OCaml, standalone; no Bun/Node needed at runtime).
# SA is not used here: it is reserved for crypto/ASM hot paths
# (bear ocaml-sci mlkem etc. are OCaml components).
set -eu
cd "$(dirname "$0")/.."
export OPAMROOT="${OPAMROOT:-$HOME/workspace/lion-relay/opam-root}"
export PATH="$OPAMROOT/lion-4.14.1/bin:$PATH"
if [ "$(uname -s)" = "Linux" ]; then
    # Same link shape as release/build.sh: no exported dynamic
    # symbols (no Dynlink), PIE kept, and DT_NEEDED
    # libdl/libpthread/libutil so the glibc 2.31 floor shims in
    # sq_stubs.c resolve on Ubuntu 20.04 / Debian 11 hosts.
    workspace_file=$(mktemp "${TMPDIR:-/tmp}/sqrequest_dune_workspace_XXXXXX")
    trap 'rm -f "$workspace_file"' EXIT
    cat > "$workspace_file" <<'WORKSPACE'
(lang dune 3.0)
(env
 (release
  (link_flags -ccopt -Wl,--no-export-dynamic
  -ccopt -Wl,--no-as-needed -cclib -l:libdl.so.2 -cclib -l:libpthread.so.0
  -cclib -l:libutil.so.1)))
WORKSPACE
    dune build --profile release --workspace "$workspace_file" \
        sqrequest/sqrequest.exe
else
    dune build --profile release sqrequest/sqrequest.exe
fi
rm -f sqrequest/sqrequest
cp _build/default/sqrequest/sqrequest.exe sqrequest/sqrequest
chmod u+w sqrequest/sqrequest
# glibc 2.31 floor (Ubuntu 20.04 / Debian 11, the original's
# floor): fail if the binary picked up a newer GLIBC symbol
# version (sq_stubs.c pins the known ones; this catches drift).
if [ "$(uname -s)" = "Linux" ] && command -v objdump >/dev/null 2>&1; then
    max_glibc=$(objdump -T sqrequest/sqrequest | grep -o 'GLIBC_[0-9.]*' | sort -Vu | tail -n 1)
    if [ -n "$max_glibc" ]; then
        echo "Max GLIBC symbol version: $max_glibc"
        if [ "$(printf '%s\nGLIBC_2.31\n' "$max_glibc" | sort -V | tail -n 1)" != "GLIBC_2.31" ]; then
            echo "Error: sqrequest requires $max_glibc, above the glibc 2.31 floor" >&2
            objdump -T sqrequest/sqrequest | grep -E 'GLIBC_2\.(3[2-9]|[4-9][0-9])' >&2 || true
            exit 1
        fi
    fi
fi
strip sqrequest/sqrequest
ls -la sqrequest/sqrequest
