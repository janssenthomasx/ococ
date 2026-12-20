#!/bin/sh
# Fake curl / sqrequest spawn engine for the differential.
# Env: PT_SPAWN_LOG, PT_RESP_FILE, PT_EXIT, PT_STDERR_TEXT,
# PT_SLEEP_BEFORE, PT_SLEEP_MID, PT_SPLIT_AT, PT_SIGNAL.
log="${PT_SPAWN_LOG:-/dev/null}"
printf 'argv:' >> "$log"
for a in "$@"; do printf ' %s' "$a" >> "$log"; done
printf '\n' >> "$log"
prev=""
for a in "$@"; do
  if [ "$prev" = "-K" ]; then
    printf 'config:' >> "$log"
    cat "$a" >> "$log" 2>/dev/null
    printf '\n' >> "$log"
  fi
  prev="$a"
done
printf 'body:' >> "$log"
cat >> "$log"
printf '\n' >> "$log"
if [ -n "${PT_SLEEP_BEFORE:-}" ]; then sleep "$PT_SLEEP_BEFORE"; fi
if [ -n "${PT_SPLIT_AT:-}" ]; then
  head -c "$PT_SPLIT_AT" "$PT_RESP_FILE"
  if [ -n "${PT_SLEEP_MID:-}" ]; then sleep "$PT_SLEEP_MID"; fi
  tail -c "+$((PT_SPLIT_AT + 1))" "$PT_RESP_FILE"
else
  cat "$PT_RESP_FILE"
fi
if [ -n "${PT_SIGNAL:-}" ]; then kill -9 $$; fi
if [ -n "${PT_STDERR_TEXT:-}" ]; then printf '%s' "$PT_STDERR_TEXT" >&2; fi
exit "${PT_EXIT:-0}"
