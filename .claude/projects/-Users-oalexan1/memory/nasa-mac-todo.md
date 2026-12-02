---
name: nasa-mac-todo
description: "Open action items on the NASA work Mac (nasa_mac, neon). Durable box facts live in the machines-tools skill."
metadata:
  node_type: memory
  type: project
  originSessionId: 322aa5b5-87b2-4a2b-bf1d-c9c9b818f7e3
  modified: 2026-12-01T17:20:25.774Z
---

Open items only. Box facts (ssh, tunnel, gh, curl, keyboard, iTerm hooks) are in
[[machines-tools]]. Drop each line when done.

- Delete the Miniforge installer dir `/Users/oalexan1/Downloads/miniforge`
  (holds only Miniforge3-MacOSX-arm64.sh).
- Fix the asp_deps tarball curl CA path (open defect in [[build-env]]).

- 2026-12-01 VS Code on neon: TWO copies. /Applications (root-owned, Jamf Self Service
  package ARC-3249-X-visual_studio_code-1.143.0, installed Nov 18, auto-updated to 1.147.0)
  is BROKEN: its 576 node-compile-cache files (Contents/Resources/app/node-compile-cache)
  are root:wheel mode 0600, unreadable by oalexan1. Self Service only offers "reinstall"
  of 1.143, which PackageKit SKIPS (newer 1.147 present), so it cannot repair it. Fix needs
  IT (no sudo on neon): chmod -R a+rX that dir, or remove the app. USE the user copy at
  ~/Applications/Visual Studio Code.app (works, signature valid). The `code` CLI on PATH
  still points into the /Applications copy (inherited PATH, not set in any dotfile).
  Also: the asp_deps env puts a conda `codesign` ahead of /usr/bin/codesign on PATH.
