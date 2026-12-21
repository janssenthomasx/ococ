#!/usr/bin/env python3
# Scripted fake MCP server for the mcp differential oracle.
# Usage: fake_server.py SPEC_JSON LOG_FILE [extra args...]
# SPEC: {"initial": [chunk...], "initial_stderr": str,
#        "initial_eof": exit_code|null,
#        "rules": [{"method": str, "occ": int, "chunks": [str],
#                   "stderr": str, "eof": exit_code|null,
#                   "delay_ms": int}],
#        "on_eof": "exit"|"sleep", "sigterm": "default"|"ignore"|"log"}
# Chunks are written to stdout verbatim ($ID/$METHOD substituted
# from the triggering request). Every received line is appended
# to LOG_FILE; the first log lines record argv/cwd/env.
import json
import os
import signal
import sys
import time


def main():
    spec_path = sys.argv[1]
    log_path = sys.argv[2]
    with open(spec_path, "r", encoding="utf-8") as fh:
        spec = json.load(fh)
    log = open(log_path, "a", encoding="utf-8")

    def record(text):
        log.write(text + "\n")
        log.flush()

    record("argv:" + json.dumps(sys.argv))
    record("cwd:" + os.getcwd())
    for key, value in os.environ.items():
        record("env:" + key + "=" + value)

    sigterm = spec.get("sigterm", "default")
    if sigterm == "ignore":
        signal.signal(signal.SIGTERM, signal.SIG_IGN)
    elif sigterm == "log":
        def on_term(signum, frame):
            record("signal:15")
            sys.exit(0)
        signal.signal(signal.SIGTERM, on_term)

    def emit(chunks, req_id, method):
        for chunk in chunks:
            text = chunk.replace("$ID", str(req_id)).replace(
                "$METHOD", method)
            sys.stdout.write(text)
            sys.stdout.flush()

    if spec.get("first_run_eof") is not None:
        marker = spec_path + ".marker"
        if not os.path.exists(marker):
            with open(marker, "w", encoding="utf-8") as fh:
                fh.write("1")
            if spec.get("first_run_stderr"):
                sys.stderr.write(spec["first_run_stderr"])
                sys.stderr.flush()
            sys.exit(spec["first_run_eof"])
    if spec.get("initial_stderr"):
        sys.stderr.write(spec["initial_stderr"])
        sys.stderr.flush()
    emit(spec.get("initial", []), "", "")
    if spec.get("initial_eof") is not None:
        sys.exit(spec["initial_eof"])

    counts = {}
    rules = spec.get("rules", [])
    for line in sys.stdin:
        record("recv:" + line.rstrip("\n"))
        try:
            message = json.loads(line)
        except Exception:
            continue
        method = message.get("method")
        if not isinstance(method, str):
            continue
        counts[method] = counts.get(method, 0) + 1
        occ = counts[method]
        for rule in rules:
            if rule.get("method") != method:
                continue
            if rule.get("occ", 1) not in (occ, -1):
                continue
            if rule.get("delay_ms"):
                time.sleep(rule["delay_ms"] / 1000.0)
            if rule.get("stderr"):
                sys.stderr.write(rule["stderr"])
                sys.stderr.flush()
            emit(rule.get("chunks", []), message.get("id", ""), method)
            if rule.get("eof") is not None:
                sys.exit(rule["eof"])
    record("stdin-eof")
    if spec.get("on_eof") == "sleep":
        while True:
            time.sleep(60)
    sys.exit(spec.get("exit_code", 0))


if __name__ == "__main__":
    main()
