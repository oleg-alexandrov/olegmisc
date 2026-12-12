#!/usr/bin/env python3
# Tests for shell_guards.py: run each sample through the real hook scripts.
import json, os, subprocess, sys

here = os.path.dirname(os.path.abspath(__file__))
H = "$HOME/Applications/Visual Studio Code.app/Contents/Resources/app/bin/code"

# (hook script, command, should_block)
cases = [
  ("vscode-guard.sh", "code .", True),
  ("vscode-guard.sh", "code -r -g foo.cc:10", True),
  ("vscode-guard.sh", "ls; code foo", True),
  ("vscode-guard.sh", "ls && code foo", True),
  ("vscode-guard.sh", "echo hi | code -", True),
  ("vscode-guard.sh", "x=$(code --version)", True),
  ("vscode-guard.sh", "ls\ncode foo", True),
  ("vscode-guard.sh", "cat <<EOF\ncode x\nEOF\ncode foo", True),
  ("vscode-guard.sh", "git commit -F - <<'EOF'\nTitle\n\ncode -r -g in a message\nEOF", False),
  ("vscode-guard.sh", "cat <<-END\n  code foo\n  END", False),
  ("vscode-guard.sh", "git commit -m 'x\ncode -r -g'", False),
  ("vscode-guard.sh", "git commit -m \"x\ncode -r -g\"", False),
  ("vscode-guard.sh", '"%s" -r -g f' % H, False),
  ("vscode-guard.sh", 'C="%s"; "$C" --list-extensions' % H, False),
  ("vscode-guard.sh", "grep code file.txt", False),
  ("vscode-guard.sh", "vscode foo", False),
  ("vscode-guard.sh", "ls ~/code", False),
  ("vscode-guard.sh", "ls # code foo", False),

  ("git-cd-guard.sh", "git status", True),
  ("git-cd-guard.sh", "ls && git log", True),
  ("git-cd-guard.sh", "git -C foo status", True),
  ("git-cd-guard.sh", "git -C /abs status && git push", True),
  ("git-cd-guard.sh", "cd foo && git status", True),
  ("git-cd-guard.sh", "x=$(git rev-parse HEAD)", True),
  ("git-cd-guard.sh", "if git diff --quiet; then echo ok; fi", True),
  ("git-cd-guard.sh", "/usr/bin/git status", True),
  ("git-cd-guard.sh", "GIT_PAGER=cat git log", True),
  ("git-cd-guard.sh", "cat <<EOF\ngit x\nEOF\ngit push", True),
  ("git-cd-guard.sh", "git -C /abs status", False),
  ("git-cd-guard.sh", "git -C ~ status", False),
  ("git-cd-guard.sh", "git -C ~/projects log", False),
  ("git-cd-guard.sh", "git -C $HOME/projects log", False),
  ("git-cd-guard.sh", "git -C \"$HOME/a b\" log", False),
  ("git-cd-guard.sh", "git -c core.pager=cat -C /abs log", False),
  ("git-cd-guard.sh", "git -C /a add f && git -C /a commit -m 'x' && git -C /a push", False),
  ("git-cd-guard.sh", "cd /abs && git status", False),
  ("git-cd-guard.sh", "cd ~/projects; git log", False),
  ("git-cd-guard.sh", "git --version", False),
  ("git-cd-guard.sh", "git config --global user.name", False),
  ("git-cd-guard.sh", "grep \"git -C\" file", False),
  ("git-cd-guard.sh", "grep -rn 'git status' ~/.claude/skills", False),
  ("git-cd-guard.sh", "echo use git push to publish", False),
  ("git-cd-guard.sh", "ls ~/projects/git_notes.sh", False),
  ("git-cd-guard.sh", "cat > m.txt <<'EOF'\nthen git push\nEOF", False),
  ("git-cd-guard.sh", "ls # git status", False),
  ("git-cd-guard.sh", "gitk --all", False),

  ("rm-guard.sh", "rm -f done", True),
  ("rm-guard.sh", "rm -rf $W/x", True),
  ("rm-guard.sh", "rm -f /a/*.tif", True),
  ("rm-guard.sh", "ssh host 'rm -rf rel/dir'", True),
  ("rm-guard.sh", "ssh host \"rm -rf $D\"", True),
  ("rm-guard.sh", "bash -c 'rm -f x'", True),
  ("rm-guard.sh", "echo ok; rm -f rel", True),
  ("rm-guard.sh", "echo \"x\"; ssh h 'rm -rf rel'", True),
  ("rm-guard.sh", "rm -f /Users/oalexan1/x.txt", False),
  ("rm-guard.sh", "ssh host 'rm -rf /abs/dir'", False),
  ("rm-guard.sh", "echo \"rm done\"", False),
  ("rm-guard.sh", "echo 'rm done'", False),
  ("rm-guard.sh", "rm -f /a/x.txt\necho \"rm done\"", False),
  ("rm-guard.sh", "printf '%s\\n' \"rm done\"", False),
  ("rm-guard.sh", "git commit -F - <<'EOF'\nso echo \"rm done\" was blocked\nEOF", False),
  ("rm-guard.sh", "ssh h \"echo hi && rm -rf rel\"", True),
]

fail = 0
for script, cmd, want in cases:
  inp = json.dumps({"tool_input": {"command": cmd}})
  out = subprocess.run(["bash", os.path.join(here, script)], input=inp,
                       capture_output=True, text=True)
  got = "deny" in out.stdout
  if got != want or out.stderr.strip():
    fail += 1
    print("FAIL", script, repr(cmd), "block" if got else "allow", out.stderr.strip())
print("%d cases, %d failures" % (len(cases), fail))
sys.exit(1 if fail else 0)
