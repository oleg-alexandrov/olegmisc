---
name: l1-storage
description: >-
  Disk usage and storage on l1 (lunokhod1) - the shared /home volume (/dev/vdb1,
  6.0T), the 2026-12-03 inventory of who and what uses it, what is safe to clean
  (conda clean) and what must never be wiped without explicit permission
  (isis3data, isis_test_data), and the open request to wipe a departed user's
  home. Load whenever disk usage, free space, storage, quota, or cleanup on l1
  comes up.
---

# l1 storage

## The volume

- `/home` is `/dev/vdb1`, 6.0T, shared by all users on l1. Check with `df -h /home`.
- 2026-12-03: 2.0T used, 3.8T free (34%). No pressure at that level.
- Inventory command (takes a few minutes on 1.5T):
  `du -xsh /home/* | sort -rh | head`, then the same one level down.

## Inventory 2026-12-03

Per user: oalexan1 1.6T, rbeyer 147G, aannex 68G, everyone else empty.

Inside `/home/oalexan1` (1.6T):

| Path | Size | Status |
|---|---|---|
| projects/isis3data | 1.5T | ISIS kernels, KEEP |
| miniconda3 | 35G | after conda clean |
| projects/StereoPipelineTest | 29G | regression data, KEEP |
| projects/BinaryBuilder | 28G | build trees, could trim after a look |
| projects/isis_test_data | 19G | $ISISTESTDATA, KEEP |
| projects/sli_fusion | 11G | active project |
| rest of projects | ~8G | hundreds of small dirs, not worth it |

isis3data breakdown: lro 635G (almost all `kernels/ck`, 617G), mro 343G (ck 325G),
tgo 192G (ck 126G, spk 60G), lro_south 47G (custom USGS polar kernels + .mk files,
not a duplicate of lro), juno 43G, chandrayaan2 41G, dawn 35G, kplo 33G, base 27G,
mgs 13G, smart1 12G, the rest under 5G each.

## Rules

- NEVER delete `projects/isis3data` or `projects/isis_test_data` (or any mission
  under them) without Oleg's explicit permission. lro/mro/tgo kernels back SfS, CTX
  and CaSSIS work. If space is ever needed, the candidates to propose are missions
  no longer in use (smart1, mgs, dawn, juno, kplo), re-fetchable via
  [[isis-data]].
- Safe, no-ask cleanup: `~/miniconda3/bin/conda clean -a -y`. Note the pkgs cache
  is mostly hardlinked into envs, so it frees only a few GB (11G pkgs gave ~3G on
  2026-12-03).
- Useful data is also on pfe tape ([[tape-archive]]), so l1 copies are working
  copies, but kernels are slow to re-fetch, so do not wipe them casually.
- Any wipe goes through a subagent with literal absolute paths (CLAUDE.md
  deletion rules).

## Open items

- `/home/aannex` (68G) belongs to Andrew Annex, who has left. At some point ask
  the l1 sysadmins to wipe it. Not ours to delete.
- `/home/rbeyer` (147G) is another user's. Not ours to touch.
