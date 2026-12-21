#!/usr/bin/env python3
# Fake sqlite3 CLI for the sqlite_store oracle: speaks the
# run_script protocol (script + sentinel SELECT line). Logs
# spawn argv and every script byte-exact to $SQ_FAKE_LOG;
# responses come from the queue file $SQ_FAKE_QUEUE (blocks:
# "@@RESP@@\nOK|ERR\n<output lines...>" popped from the front).
# OK: emit queued lines then the encoded sentinel row.
# ERR: emit queued lines and exit 1 (EOF = SQL error signal).
# A ".quit" script exits 0 silently without consuming a
# response, like the real CLI. Empty queue: OK with no lines.
import os, sys

LOG = os.environ["SQ_FAKE_LOG"]
QUEUE = os.environ["SQ_FAKE_QUEUE"]

def log(text):
    with open(LOG, "a", encoding="utf-8", errors="surrogateescape") as f:
        f.write(text)

def pop_response():
    try:
        with open(QUEUE, encoding="utf-8", errors="surrogateescape") as f:
            content = f.read()
    except FileNotFoundError:
        return ("OK", [])
    if not content:
        return ("OK", [])
    blocks = content.split("@@RESP@@\n")
    # blocks[0] is "" before first marker
    first = blocks[1]
    rest = "@@RESP@@\n".join(blocks[2:])
    if rest:
        rest = "@@RESP@@\n" + rest
    with open(QUEUE, "w", encoding="utf-8", errors="surrogateescape") as f:
        f.write(rest)
    lines = first.split("\n")
    # trailing "" from final newline of block
    if lines and lines[-1] == "":
        lines.pop()
    kind = lines[0] if lines else "OK"
    return (kind, lines[1:])

def main():
    log("@@SPAWN@@ " + " ".join(sys.argv) + "\n")
    script_lines = []
    for raw in sys.stdin:
        line = raw.rstrip("\n")
        if line.startswith("SELECT (CASE WHEN (CAST(x'"):
            # sentinel select: extract first hex literal
            start = line.index("CAST(x'") + len("CAST(x'")
            end = line.index("'", start)
            hexv = line[start:end]
            sentinel = bytes.fromhex(hexv).decode()
            assert sentinel.startswith("__lion_sqlite_done_"), sentinel
            script = "\n".join(script_lines)
            log("@@SCRIPT@@\n" + script + "\n@@END@@\n")
            script_lines = []
            if script == ".quit":
                return 0
            kind, out_lines = pop_response()
            for out in out_lines:
                sys.stdout.write(out + "\n")
            sys.stdout.flush()
            if kind == "ERR":
                return 1
            sys.stdout.write("V" + sentinel.encode().hex() + "\n")
            sys.stdout.flush()
        else:
            script_lines.append(line)
    return 0

if __name__ == "__main__":
    sys.exit(main())
