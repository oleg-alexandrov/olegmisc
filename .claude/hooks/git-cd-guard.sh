#!/usr/bin/env bash
# PreToolUse/Bash guard: block ANY git command (read or write) that does not
# explicitly target a repo, either with "git -C /absolute/path" or a prior
# "cd /absolute/path". A bare git op runs in the home dir: a wrong-repo push
# reports "Everything up-to-date" and a wrong-repo read gives a wrong answer.
# Logic in shell_guards.py, tests in test_shell_guards.py.
exec python3 "$(dirname "$0")/shell_guards.py" git
