---
name: feedback-validate-big-picture-first
description: "Oleg approved the 12-10 ASTER way of working - staged runs, synthetic tests to prove a bug, validate the big picture before fine-tuning"
metadata:
  node_type: memory
  type: feedback
  originSessionId: 747fbadf-6238-4711-855f-8aba87ec9026
  modified: 2026-12-11T02:30:33.748Z
---

Oleg 2026-12-10, after the ASTER rig10 day: "you did good". What he liked, keep doing it:
- Stage by stage, look at each product before launching the next, log every qsub and result.
- When numbers look systematic, prove the cause with a minimal synthetic test (the one-spike
  pixel-is-point DEM) instead of reasoning about signs, then fix at the root (VW reader).
- Validate the big picture first. A few meters of leftover horizontal offset is fine and is
  fine-tuned later (pc_align Nuth, slope fit). Do not worry prematurely.
- Not in a hurry, no sloppy work. Push to origin for the record, god only on his word.

**Why:** he wants trustworthy progress on the KH-9/ASTER items, not speed.
**How to apply:** for multi-stage pipeline work, keep this cadence and these checks. See
[[feedback-dont-cover-bugs]] for the root-cause rule.
