#!/bin/bash
# startup.sh <binary> [N]: median wall time of --version / --help under qemu-x86_64 (N runs each, 1 warm-up)
B=$1; N=${2:-9}
for a in "--version" "--help"; do
  qemu-x86_64 $B $a >/dev/null 2>&1
  ts=$(for i in $(seq $N); do s=$(date +%s%N); qemu-x86_64 $B $a >/dev/null 2>&1; e=$(date +%s%N); echo $(( (e-s)/1000 )); done | sort -n)
  med=$(echo "$ts" | sed -n "$(( (N+1)/2 ))p"); mn=$(echo "$ts" | head -1); mx=$(echo "$ts" | tail -1)
  rss=$(/usr/bin/time -f %M qemu-x86_64 $B $a 2>&1 >/dev/null | tail -1)
  echo "$B $a median_us=$med min_us=$mn max_us=$mx maxrss_kb=$rss"
done
