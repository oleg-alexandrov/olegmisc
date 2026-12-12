#!/usr/bin/env python3
# PreToolUse/Bash guards that look only at real command words, not at text.
# Heredoc bodies, quoted strings and comments are dropped before scanning, so a
# commit message or a grep pattern that mentions git or code does not trip them.
#   shell_guards.py git     a git command must name its repo (git -C /abs, or cd /abs first)
#   shell_guards.py vscode  a bare "code" may launch the broken /Applications VS Code
# Reads the hook JSON on stdin, prints a deny decision or nothing.

import json, re, sys

WRAPPERS = {"sudo", "time", "nohup", "env", "command", "exec", "if", "then", "else",
            "elif", "while", "until", "do", "!", "{", "xargs"}
ASSIGN = re.compile(r"^[A-Za-z_][A-Za-z0-9_]*=")
HEREDOC = re.compile(r"<<-?\s*['\"]?([A-Za-z_][A-Za-z0-9_]*)['\"]?")
QUOTED = re.compile(r"'[^']*'|\"(?:\\.|[^\"\\])*\"")
PLACEHOLDER = re.compile(r"\x01(\d+)\x02")
SEPARATORS = re.compile(r"\|\||&&|\$\(|[;|&\n()`]")

def drop_heredocs(cmd):
  out, lines, i = [], cmd.split("\n"), 0
  while i < len(lines):
    line = lines[i]
    out.append(line)
    i += 1
    for tag in HEREDOC.findall(line):
      while i < len(lines) and lines[i].strip() != tag:
        i += 1
      i += 1
  return "\n".join(out)

def simple_commands(cmd):
  """List of word lists, one per simple command, with wrappers and VAR= removed.
  Quoted text is kept inside its word (quotes removed) but cannot split commands."""
  quotes = []
  def keep(m):
    quotes.append(m.group(0)[1:-1])
    return "\x01%d\x02" % (len(quotes) - 1)
  s = QUOTED.sub(keep, drop_heredocs(cmd))
  s = re.sub(r"(^|\s)#[^\n]*", r"\1", s)
  cmds = []
  for part in SEPARATORS.split(s):
    words = [PLACEHOLDER.sub(lambda m: quotes[int(m.group(1))], w) for w in part.split()]
    while words and (words[0] in WRAPPERS or ASSIGN.match(words[0])):
      words.pop(0)
    if words:
      cmds.append(words)
  return cmds

def is_abs(path):
  return bool(re.match(r"(/|~(/|$)|\$HOME(/|$)|\$\{HOME\}(/|$))", path))

def is_git(word):
  return word == "git" or word.endswith("/git")

def git_ok(words):
  args = words[1:]
  if args[:1] and args[0] in ("--version", "version", "--help", "help"):
    return True
  if args[:1] == ["config"] and ("--global" in args or "--system" in args):
    return True
  i = 0
  while i < len(args) and args[i].startswith("-"):
    if args[i] == "-C":
      return i + 1 < len(args) and is_abs(args[i + 1])
    i += 2 if args[i] == "-c" else 1
  return False

def git_violation(cmd):
  cwd_abs = False
  for words in simple_commands(cmd):
    if words[0] in ("cd", "pushd") and len(words) > 1 and is_abs(words[1]):
      cwd_abs = True
    elif is_git(words[0]) and not cwd_abs and not git_ok(words):
      return True
  return False

def vscode_violation(cmd):
  return any(words[0] == "code" for words in simple_commands(cmd))

REASONS = {
  "git": 'git command with no explicit repo target. Shell state does not persist between '
         'tool calls, so a bare git op runs in the home dir: a wrong-repo push reports a '
         'misleading "Everything up-to-date", and a wrong-repo read (status/log/rev-list/tag) '
         'returns a confident but wrong answer. Rewrite the command to start with '
         '"cd /absolute/path/to/repo &&", or use "git -C /absolute/path/to/repo".',
  "vscode": 'Bare "code" may launch the broken VS Code copy. Open files with the per-user '
            'app: "$HOME/Applications/Visual Studio Code.app/Contents/Resources/app/bin/code" '
            '-r -g <file>:<line> (-r opens a tab in the current window, never a new window)',
}
CHECKS = {"git": git_violation, "vscode": vscode_violation}

def main():
  mode = sys.argv[1]
  cmd = json.load(sys.stdin).get("tool_input", {}).get("command", "") or ""
  if CHECKS[mode](cmd):
    print(json.dumps({"hookSpecificOutput": {"hookEventName": "PreToolUse",
      "permissionDecision": "deny", "permissionDecisionReason": REASONS[mode]}}))

if __name__ == "__main__":
  main()
