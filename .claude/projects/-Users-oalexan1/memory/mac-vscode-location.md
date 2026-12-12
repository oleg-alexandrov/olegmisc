---
name: mac-vscode-location
description: "On the Mac, Oleg's VS Code is ~/Applications/Visual Studio Code.app, not the /Applications copy"
metadata:
  node_type: memory
  type: user
  originSessionId: 206e7413-9962-47b5-ab1b-8107b1d45843
  modified: 2026-12-07T21:36:17.790Z
---

Oleg's VS Code on the Mac is `~/Applications/Visual Studio Code.app` (CLI:
`~/Applications/Visual Studio Code.app/Contents/Resources/app/bin/code`). The
`/Applications/Visual Studio Code.app` copy is not the one he uses, so do not reach
for it. Both share `~/.vscode/extensions`. He rarely uses VS Code, and the C++
extensions (cpptools, which pinned a core for days) were uninstalled 2026-12-07.
Relaunch with `code .` from the home dir.
The `/Applications` copy cannot be removed: we lack permission to delete it.
Leave it alone and just never use it.

"Pop it in the IDE" / "open in a new tab" means a tab in the CURRENT VS Code window,
never a new window: "$HOME/Applications/Visual Studio Code.app/Contents/Resources/app/bin/code"
-r -g path/to/file:LINE (-r reuses the active window, -g jumps to the line). Always the
full path: a PreToolUse hook blocks bare `code`. No /ide connection needed.
Claude Code extension anthropic.claude-code installed 2026-12-11.
