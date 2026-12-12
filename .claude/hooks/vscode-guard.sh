#!/usr/bin/env bash
# PreToolUse/Bash guard: block a bare "code" command (VS Code CLI on PATH). On the
# Macs the PATH copy can be the broken Jamf /Applications app. Use the per-user app.

set -euo pipefail

input=$(cat)
cmd=$(printf '%s' "$input" | jq -r '.tool_input.command // ""')

# "code" as a command word: at the start, or after ; & | ( or a newline.
if ! printf '%s' "$cmd" | grep -Eq '(^|[;&|(]|\n)[[:space:]]*code([[:space:]]|$)'; then
  exit 0
fi

reason='Bare "code" may launch the broken VS Code copy. Open files with the per-user app: "$HOME/Applications/Visual Studio Code.app/Contents/Resources/app/bin/code" -r -g <file>:<line> (-r opens a tab in the current window, never a new window)'
jq -nc --arg r "$reason" '{hookSpecificOutput:{hookEventName:"PreToolUse",permissionDecision:"deny",permissionDecisionReason:$r}}'
exit 0
