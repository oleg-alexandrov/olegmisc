# Claude Code Memory - oalexan1 Home Dir Project

Temporary scratchpad for in-flight reminders and active project pointers.
Durable engineering rules and workflows belong in skills (~/.claude/skills/)
and CLAUDE.md per the auto-memory lifecycle policy.

## How this file is organized (keep it this way, adjust as work moves)
- One block per active effort under "In flight". Each block has three short lines:
  NOW (what is running or being worked), DONE (recent, last 1-2 weeks), NEXT (what
  comes up, who is waiting on whom). Plus the notes file to read first.
- Update a block the moment its state changes. Move landed items from NOW to DONE,
  drop DONE items older than ~2 weeks (the notes file keeps the history).
- Detail lives in the per-project notes file, not here. Keep each block to ~6 lines.
- Paused efforts keep a block with a RESUME date. Finished efforts drop out.

## In flight (updated 2026-12-08)

### DSI Shean / KH-9 (David). Notes: ~/projects/kh9_fy27/kh9_fy27_notes.sh (PLAN INDEX at top)
- NOW: Round 3, Dec 7 list, Oleg's weeks Dec 8-18 (0.4 month). Mode: no self-management,
  work the list top to bottom per spec, doc B comment on each, rest rolls over to David.
  Reporting rule: when an item lands, PROMPT Oleg for a doc B status comment (google-workspace).
  "What is next" = ROUND STATUS table in the PLAN INDEX. A3 (Task 6) DONE 12-09: ASP 2d18f2628
  pushed, doc B comment posted, test regolded (StereoPipelineTest aee61b9). Next row after: B1 (Task 7, ASTER orbit).
  A1 DONE Dec 8: ASP 31902fce0..fbb283cd1 pushed, PR 518 + 516 + 517 closed. Open: UW
  reruns the 48-run stress test on the Dec 9 daily. Doc B comment on A1 posted.
- DONE: 514 closed Dec 8 (Scott's ASP PR 519 + VW PR 70, Oleg reviewed and landed).
  Scott/Oleg GitHub split settled Dec 7 (Scott 514 + 515, Oleg 516/517/518).
  Tasking goes through Ross since Dec 1. Pattern and history recorded in
  ~/projects/kh9_fy27/dsi_coordination_record.sh (pushed 2026-12-08).
- NEXT: A3 (Task 6), B1 orbit/ASTER, B2-B4, C1-C4. David reviews after Dec 9
  (AGU). Also Dec: ASP 3.8.0 release, DSI-21 report review. Sponsor report
  ~/projects/dsi_shean_report.sh (Dec open), MPR 12/2026 block in mpr_todo.sh.
- Docs: doc A (Nov, CLOSED) https://docs.google.com/document/d/11Bma6mJAfQnHGPWSYlVTqDSnjpf6c93oATWMEiUieck
  doc B (FY27 overview, live list) https://docs.google.com/document/d/1lm8qfFuHW4bYOkzbK-SyOvdGENknBgvDpOPy7AXzYcY

### SLI-FUSION / Shashank. Notes: ~/projects/sli_fusion/l1b_gcp_prototype_notes.sh (read FIRST)
- NOW: PAUSED since 2026-12-08. RESUME the week of Dec 21 (resume block "2026-12-08 PAUSE"
  at the end of the notes). Shashank at AGU then vacation, discuss in the new year.
- DONE: sparse_disp placement fix pushed 44a559384 (origin + god), l1 test
  ss_sparse_disp_matches regolded 12-08. Joint 47-scene run + Google Doc writeup (Dec 4).
- NEXT: check the Dec 9 nightly. Parked on origin-only branches: ASP
  sparse_disp_subpixel_modes, VW masked_prefilter (Oleg's call). Trim scenes_fr (463G) on
  Oleg's OK. Non-rigid fix for the ~2 m edge warp is Oleg's call. Done log ->
  ~/projects/sli_fusion_todo.sh.

### M2M SfS BCT0717 (Mons Mouton west). Notes: ~/projects/sfs_BCT0717-BCT2124-MM/sfs_bct0717_bct2124_mm_notes.sh
- NOW: waiting on Oleg's look at the ship candidate sfs_dem_drop5_tiles_blend_lola.tif
  (drop5 SfS, shipped blend params, plain lola fill). Clips: swa $(cat review_clips/sg_list_blend_lola_1.txt)
- DONE (Dec 7): low-light 0.005 rerun stopped (Oleg: keep SfS as before, only fix max-lit
  registration). Blend done on pfe devel, top-100 spots std vs LOLA 0.72 -> 0.43 m.
- NEXT: Oleg's review, then manual artifact touch-up. ASP sfs_blend default is now lola
  (pushed ab2284b45).
- 2026-12-08: results_v2 dir on pfe (drop5 SfS, H3 max-lit, 10-spot bowl blend, geodiff, dh/dv), page
  review_clips/delivery_v1_vs_v2.html. Sitewide crater-floor fix (23 floors) ->
  v5 (88 biharmonic crater-floor fixes on the plain lola blend) = sfs_dem_blend_v5.tif, now in results_v2.
  Gallery review_clips/v5_gallery/index.html. Undo: sfs_dem_drop5_tiles_blend_lola_bowl.tif.
  Work dir wiped (1.14 TB freed). Waiting on Oleg. No jitter work on BCT (Oleg).

### M2M SfS BCU2314 (Mons Mouton north). Notes: ~/projects/sfs_BCU2314-BDU1224-MM/sfs_bcu2314_bdu1224_mm_notes.sh
- NOW: max-lit registration, jitter guard ladder with GCP sigma 5 (holds the LOLA frame).
  g300 (jgg) and g500 (jg5) both bend the same ~dozen images. g1000 (jgk) eval chain
  running on pfe 2026-12-08 morning. No SfS rerun yet.
- DONE: GCP sigma 5 closed the 2.2 m frame offset. Best map so far g3 (maxlit_cmp/maxlit_g3.tif, 0.80% > 1 px).
- NEXT: if jgk still bends, the guard is ruled out. Options for Oleg: (a) GCP sigma 10/20
  with guard 300, (b) g3 + one rigid 2.2 m camera shift to the LOLA frame. Then SfS with
  shadow 0.005 + low-light 0.03, blend with plain lola fill. sfs_blend smooth-min is in
  ASP master (857bc5069, pushed, checked 2026-12-08). Re-blend each WHOLE site once the
  cameras land.

### Scott's M2M SfS sites (Oleg reviews, Scott runs, pfe user smcmich1)
- BIG ~/projects/BDS0912-BDS1819-Nobile_NW_Rim/bds0912_bds1819_nobile_nw_rim_notes.sh:
  SfS not rerun on the ba_gcp cameras, still ~4.6 m off LOLA.
- SMALL ~/projects/AYN1112-AYN1516-de_Gerlache_NE_Rim/ayn1112_ayn1516_de_gerlache_ne_rim_notes.sh
  and ~/projects/AXN2014-AYN0018-de_Gerlache_NW_Rim/axn2014_ayn0018_de_gerlache_nw_rim_notes.sh:
  bad bundle adjust traced to doc bugs (fixed). Open: did Scott rerun step 7. Scott is on
  DSI SAR now, so these are likely stalled.

### OSTFL24 (ASP grant). Notes: ~/projects/ostfl_2026_notes.sh. See [[ostfl]].
- ASP 3.8.0 release prep (Dec): skill asp-release (new 2026-12-09, not pushed). 16 feedstocks
  cloned on neon ~/projects/*-feedstock. Not releasing yet. Open: usgscsm pin mismatch,
  plan to drop ALL inline builds from stereopipeline-feedstock build.sh (see skill).
- NEXT: check the Dec 9 nightly (also covers the Dec 2 GCP sigma frame docs, ASP
  721b06cb6, VW 9873a15c). jitter_solve at-scale: the open item is VW-bound DEM reads
  (Oleg's look), notes end of ~/projects/sfs_BCU2314-BDU1224-MM/jitter_analytic_eval_notes.sh.

### CSM (USGS ASC) / JunoCam CSM fix. Notes: ~/projects/csm_todo.sh (JunoCam block, 2026-12-08 STATUS)
- NOW: usgscsm PR 547 open (JUNOCAM distortion type), waiting on USGS review.
  CI fails match main (commented). usgscsm PR 548 (open, waiting on USGS review): PROJ
  use-after-free + uninitialized PJ_COORD (the true macos-intel NaN cause, fabb951 pushed
  12-09, follow-up comment posted, Intel CI passes, one Intel job runner infra fail).
  ARM SAR tolerance fail left to USGS. No ale PR yet. PR INDEX in the notes JunoCam block.
- DONE (Dec 8): branches moved mac_arm -> neon, usgscsm rebased onto DOI-USGS main, 354/354 tests pass.
- NEXT: after 547 merges, rebase ale juno_distortion (276e2b6, neon only, not pushed),
  rerun cam_test, open the ale PR linking 547.

### Other
- [nasa-mac-todo](nasa-mac-todo.md): open neon leftovers (Miniforge installer, curl CA path).
- sfs_south: ~/projects/sfs_south/overnight_plan.sh. SfsPipeline/bin synced to pfe 2026-11-16.
- SDB (DSI Palaseanu): ~/projects/sdb/, TODO ~/projects/sdb_todo.sh.
- mac_arm is no longer a work machine (2026-12-08): do not track its unpushed state.
  It stays as the conda package build box for releases (all 4 targets, Docker), see asp-release.
- Any NEXT SfS run MUST use --low-light-threshold 0.03 (launch_sfs_tiles.sh default since
  SfsPipeline 0711091). Never LOW_LIGHT=none or 0.005 (in effect OFF).

## Feedback / Lessons
- [Load product skill before shipping](feedback-load-product-skill-before-shipping.md) — writing to a delivery/results dir means load the delivery skill first (alt-10 hillshade slip, 2026-10-14).
- [Push authorization is per change](feedback-push-authorization-per-change.md) — a "push" covers only the change it was given for (per-anchor GSD slip, 2026-11-16).
- [Galleries are local HTML](feedback-galleries-local-html.md) — image galleries open locally in the browser, never as an Artifact (too big, 2026-11-20).
- [Mac VS Code location](mac-vscode-location.md) — use ~/Applications/Visual Studio Code.app, not /Applications.
