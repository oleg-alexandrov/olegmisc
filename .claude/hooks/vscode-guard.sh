#!/usr/bin/env bash
# PreToolUse/Bash guard: block a bare "code" command (VS Code CLI on PATH). On the
# Macs the PATH copy can be the broken Jamf /Applications app. Use the per-user app.
# Logic in shell_guards.py, tests in test_shell_guards.py.
exec python3 "$(dirname "$0")/shell_guards.py" vscode
