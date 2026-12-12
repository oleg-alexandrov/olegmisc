#!/usr/bin/env bash
# PreToolUse/Bash guard: on neon (the NASA work Mac, not admin), block running a
# debugger. Attaching one pops a "Developer Tools Access" PIN dialog that Oleg must
# dismiss, and the debugger hangs until then. Other boxes are not affected.

set -euo pipefail

case "$(hostname -s 2>/dev/null)" in
  neon*) ;;
  *) exit 0 ;;
esac

input=$(cat)
cmd=$(printf '%s' "$input" | jq -r '.tool_input.command // ""')

# A debugger as a command word: at the start of a line, or after ; & or |. Not
# after "(", which is common in prose that only mentions a debugger.
if ! printf '%s' "$cmd" | grep -Eq '(^|[;&|])[[:space:]]*(lldb|gdb|debugserver|dtruss|dtrace)([[:space:]]|$)'; then
  exit 0
fi

reason='No debugger on neon: it pops a Developer Tools Access PIN prompt. Load the machines-tools skill. Locate a crash with temporary prints, or check the library load order (DYLD_PRINT_LIBRARIES=1), or debug on l1 (gdb) or mac_arm.'
jq -nc --arg r "$reason" '{hookSpecificOutput:{hookEventName:"PreToolUse",permissionDecision:"deny",permissionDecisionReason:$r}}'
exit 0
