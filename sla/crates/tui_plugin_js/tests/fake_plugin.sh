#!/bin/bash
# Scripted fake TUI plugin: directives from $TPJ_SCRIPT (fd 3),
# received lines appended to $TPJ_LOG as "<tag>:<line>".
while IFS= read -r line <&3 || [ -n "$line" ]; do
  case "$line" in
    "outpair "*) rest="${line#outpair }"; a="${rest%%$'\t'*}"; b="${rest#*$'\t'}"; printf '%s\n%s\n' "$a" "$b" ;;
    "outpart "*) printf '%s' "${line#outpart }" ;;
    "out "*) printf '%s\n' "${line#out }" ;;
    "in "*) tag="${line#in }"; if IFS= read -r got; then printf '%s:%s\n' "$tag" "$got" >> "$TPJ_LOG"; else printf '%s:<EOF>\n' "$tag" >> "$TPJ_LOG"; fi ;;
    "sleep "*) sleep "${line#sleep }" ;;
    "closein") exec 0<&- ;;
    "argvlog") printf 'argv:%s\n' "$1" >> "$TPJ_LOG" ;;
    "exit "*) exit "${line#exit }" ;;
    "exit") exit 0 ;;
    "#"*) ;;
    "") ;;
  esac
done 3<"$TPJ_SCRIPT"
exit 0
