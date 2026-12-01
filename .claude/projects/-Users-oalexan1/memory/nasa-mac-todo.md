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
- First real test of `bash ~/bin/tunnel.sh` on neon (direct to l1, needs the VPN).
- Fix the asp_deps tarball curl CA path (open defect in [[build-env]]).
