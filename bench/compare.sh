#!/bin/sh
# 对照测量：OCaml 版 vs 原版 opencode 二进制，同法同机。
# 用法：sh bench/compare.sh [runs]   （默认每命令测 21 次，另预热 3 次丢弃）
# 只跑 --version / --help / debug paths，不启动 TUI、不登录、不编译原版源码。
set -eu

RUNS="${1:-21}"
ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

export OPAMROOT="${OPAMROOT:-$HOME/workspace/lion-relay/opam-root}"
export PATH="$HOME/workspace/lion-relay/bin:$PATH"
if command -v opam >/dev/null 2>&1; then
  eval "$(opam env --switch=lion-4.14.1 2>/dev/null)" || true
fi

ORIG="${ORIG:-$HOME/.opencode/bin/opencode}"
OURS="$ROOT/_build/default/bin/main.exe"

echo "## 环境"
echo
echo "- 日期: $(date '+%Y-%m-%d %H:%M:%S %Z')"
echo "- 内核: $(uname -srm)"
echo "- CPU 核数(可见): $(nproc 2>/dev/null || echo unknown)"
echo "- OCaml: $(ocaml -version 2>/dev/null || echo unknown)"
echo "- dune: $(dune --version 2>/dev/null || echo unknown)"
echo "- 原版: $ORIG ($("$ORIG" --version 2>/dev/null || echo unknown))"
echo "- 本地 commit: $(git -C "$ROOT" log -1 --format='%h %s' 2>/dev/null || echo unknown)"
echo

echo "## 冷编译与产物"
echo
dune clean
start=$(date +%s.%N)
dune build
end=$(date +%s.%N)
cold=$(python3 -c "print(f'{$end-$start:.2f}')")
start=$(date +%s.%N)
dune build
end=$(date +%s.%N)
warm=$(python3 -c "print(f'{$end-$start:.2f}')")
ours_bytes=$(stat -c %s "$OURS")
orig_bytes=$(stat -c %s "$ORIG")
python3 - "$cold" "$warm" "$ours_bytes" "$orig_bytes" <<'PYEOF'
import sys
cold, warm, ours, orig = float(sys.argv[1]), float(sys.argv[2]), int(sys.argv[3]), int(sys.argv[4])
print(f"- OCaml 版冷编译 (dune clean 后 dune build): {cold:.2f} s")
print(f"- OCaml 版热编译 (无变更 dune build): {warm:.2f} s")
print(f"- OCaml 版产物: {ours} bytes ({ours/1048576:.2f} MiB)")
print(f"- 原版产物: {orig} bytes ({orig/1048576:.2f} MiB)")
print(f"- 产物大小比 (原版/OCaml): {orig/ours:.1f}x")
PYEOF
echo

echo "## 启动时间与峰值 RSS（每命令预热 3 次 + 测 $RUNS 次，stdout 丢弃）"
echo
python3 - "$ORIG" "$OURS" "$RUNS" <<'PYEOF'
import os, statistics, sys, time

orig, ours, runs = sys.argv[1], sys.argv[2], int(sys.argv[3])

def run_once(argv):
    """fork/exec/wait4：返回 (墙钟秒, 子进程峰值 RSS KiB)。"""
    devnull = os.open(os.devnull, os.O_WRONLY)
    start = time.perf_counter()
    pid = os.fork()
    if pid == 0:
        os.dup2(devnull, 1)
        os.dup2(devnull, 2)
        os.execv(argv[0], argv)
    _, status, ru = os.wait4(pid, 0)
    elapsed = time.perf_counter() - start
    os.close(devnull)
    if not os.WIFEXITED(status) or os.WEXITSTATUS(status) != 0:
        raise SystemExit(f"command failed: {argv} status={status}")
    return elapsed, ru.ru_maxrss

def measure(binary, args):
    for _ in range(3):
        run_once([binary] + args)
    times, rss = [], []
    for _ in range(runs):
        t, r = run_once([binary] + args)
        times.append(t * 1000)
        rss.append(r / 1024)
    return statistics.median(times), min(times), max(times), statistics.median(rss)

print("| 命令 | 版本 | 中位 ms | min ms | max ms | 峰值 RSS 中位 MiB |")
print("|---|---|---:|---:|---:|---:|")
for args in (["--version"], ["--help"], ["debug", "paths"]):
    label = "opencode " + " ".join(args)
    for name, binary in (("原版", orig), ("OCaml", ours)):
        med, lo, hi, rss = measure(binary, args)
        print(f"| {label} | {name} | {med:.1f} | {lo:.1f} | {hi:.1f} | {rss:.1f} |")
PYEOF
