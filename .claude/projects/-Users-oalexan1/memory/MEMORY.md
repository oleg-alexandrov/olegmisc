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

## In flight (updated 2026-12-10)

### DSI Shean / KH-9 (David). Notes: ~/projects/kh9_fy27/kh9_fy27_notes.sh (PLAN INDEX at top)
- NOW: Round 3, Dec 7 list. 10 days for David (0.5 month, Oleg's call), 8 LEFT Dec 10-18.
  PLAN OF WORK + THE TABLE (optimistic 8 days = the plan / full estimate 16 = ceiling, Status
  column, revised after the code homework, "forced" wording dropped 12-10) in the notes PLAN INDEX: give Oleg the table
  whenever asked, with "how we are doing". Step 4 = rig mechanics only (ASTER rig blocked
  by camera timing, out of window). Order: B1 steps 1-4
  (ASTER orbit), B4, B3, ASP 3.8.0 release (by end of Dec, beats B1), DSI-21 report.
  Done Dec 8-9: A1, A3 (2d18f2628), B2 (0035c7e7b cam_gen --linescan-crop), C1-C4 replied.
  Scope guard: no new asks from David inside the window. Oleg cannot edit doc B at all.
- DONE: 514 closed Dec 8 (Scott's ASP PR 519 + VW PR 70, Oleg reviewed and landed).
  Scott/Oleg GitHub split settled Dec 7 (Scott 514 + 515, Oleg 516/517/518).
  Tasking goes through Ross since Dec 1. Pattern and history recorded in
  ~/projects/kh9_fy27/dsi_coordination_record.sh (pushed 2026-12-08).
- NOW (12-11): B1 steps 1-3 ON GOD (ASP f028d112a) and the pixel-is-point fix ON GOD (VW c0db57f0,
  ASP 0fb99447e, issue 506 corrected). Step 4 (rig) on origin rig_orbit only.
  rig20 (all 20 Nevada scenes, nv/rig20): jitter without the rig works (NMAD 5.7 -> 3.3).
  Both rig runs bad (covered 13: NMAD 44): per-scene intrinsics. 12-11: shared intrinsics
  per band (cam_gen --linescan-intrinsics-from, python twin convert_shared_intrinsics.py)
  fixes the rig scatter (1.65 -> 0.03 mrad). A/B on pfe running (jobs 25483123..126,
  js_shared_{norig,rig} + stereo). Code on origin rig_orbit e4388e956 only, NOT god.
  Notes ~/projects/aster_rig/aster_rig_notes.sh (tail).
- TODO (12-11): when cam_gen --linescan-intrinsics-from (origin rig_orbit, commits efb4c04f5..6de1384b0)
  lands on god, add its regression test, staged in ~/projects/aster_rig/builds/regress
  (ss_cam_gen_linescan_intrinsics + 3 small data files), make the gold on l1. Squash the 3 commits first.
- WATCH (12-11): another bot is doing minor VW work on matches, not ready yet. Before my next
  code change or pfe overlay: fetch god VW, integrate, rebuild Mac + l1, and redo the pfe
  overlay (BinaryBuilder/StereoPipeline_rig) once it lands. Check on it now and then.
- REMIND OLEG 12-11: reload the ASTER report ~/projects/aster_rig/nv/report/index.html
  (new sections added overnight, not popped up).
- DONE 12-11: pixel-is-point fix pushed (VW c0db57f0, ASP 0fb99447e, god+origin), issue 506
  correction posted. Regold after nightly: ss_dem_mosaic_gdal_tap, ss_dem2gcp, ss_dem2gcp_multi.
- OVERNIGHT 12-10/11: Oleg offline, continue the rig plan (true ASTER times first) on l1, transfer
  builds to pfe private copy aster_rig/asp_pip (BCU SfS bot uses the shared package). The pfe
  connection likely dies ~8 am (VPN): have compute results pulled by then.
- DONE 12-11: D1 / issue 515 closed. PR 520 (+ Oleg fixes) and PR 521 merged by Oleg. doc B
  "D1. Task 8" comment is Scott's to post (Oleg asked him in Chat). Do not post it ourselves.
  Follow-up pushed 12-11 (god + origin master ca5efa94e): local-epi stats prefix regression fix
  + old first_is_newer 3rd-file bug. 150 regressions pass, edge suite identical. PR 520 comment
  issuecomment-7636239053. Log: "D1 / PR 520 REVIEW" at end of kh9_fy27_notes.sh.
- NEXT: David away to Dec 16. Sponsor report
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
- NOW (2026-12-11 14:50, 3 h cron 9bf6d335): R1/R2 jitter solves (guard 10, 2000 matches/pair, 2M tri,
  7500 anchors, GCP sigma 10 / 5), jobs 25482945/946, then mkeval + mkset397. Fallback pick jag3d5 (392 images).
  Lesson (Oleg): get self-consistency in one solve, not by dropping images afterwards.
  12-11 18:00: + R3 (GCP sigma 50, guard 10) 25483164, R4 (sigma 50, guard 50) 25483165. Tie data cannot grow
  (fixed IP set per image, ip_reuse.py). + R5 (sigma 200, guard 200) 25483400. Heartbeat covers all 5 overnight,
  Oleg wants scored results by morning (end of notes).
- DONE: build ruled out (jo100r = jo100), anchors, iterations, GCP sigma, start cams all minor.
- NEXT: pick winner, drop/replace offenders with azimuth coverage, score on 397, shipped-vs-best gallery, SfS on Oleg's go.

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
  12-10 dep audit (in skill): ceres pins OK, opencv has NO nonfree (SURF broken, need own
  feedstock), ISIS dev needs ale >=2 (we ship 1.2.0). Policy: pick ISIS dev base, solve the
  unified dep set first, then build. Parked, no time now. ISIS3 cloned on neon.
  NEW 12-10: the osx-arm64 asp_deps tarball ships ale asp_8 (bad libale ABI, random
  spiceinit traps on M5). Repack with asp_9 before release. neon env fixed. See build-env.
- NEXT: check the Dec 9 nightly (also covers the Dec 2 GCP sigma frame docs, ASP
  721b06cb6, VW 9873a15c). jitter_solve at-scale: the open item is VW-bound DEM reads
  (Oleg's look), notes end of ~/projects/sfs_BCU2314-BDU1224-MM/jitter_analytic_eval_notes.sh.

### CSM (USGS ASC) / JunoCam CSM fix. Notes: ~/projects/csm_todo.sh (JunoCam block, PR INDEX)
- NOW: usgscsm PR 547 (JUNOCAM distortion type) open, waiting on Adam to merge. Per his
  12-11 ask, the external/ale bump went INTO 547 (22b160d, ale 4f002c8), 370/370 on neon, replied.
- DONE: ale PR 768 (JunoCam driver) MERGED 2026-12-11 by Adam. usgscsm PR 548 (PROJ
  use-after-free + uninitialized PJ_COORD) MERGED 2026-12-10.
- NEXT: watch 547 CI. End-to-end JunoCam frame ISD test not added yet.
  cam_test on the real image not rerun on neon (needs ISIS Juno kernels + ASP on 547 usgscsm).
- FILED (12-10): ale 770 + usgscsm 550 (Apollo Metric), ale 771 + usgscsm 551 (Rosetta
  OSIRIS). Issues only. Notes ~/projects/usgs_distortion/apollo_rosetta_notes.sh. Apollo CSM
  is 27000 px off ISIS (two ale driver bugs, 180 deg one not root-caused). Watch responses.
- ENV (12-10): neon asp_deps usgscsm needs asp_8 libale, ISIS needs asp_9. CSM frame loads
  abort with asp_9. Release needs one ABI. See asp-deps-tarball.

### neon data setup (added 2026-12-11, WIPE this block once both copies are done)
- Notes (read FIRST, plan + log): ~/projects/neon_setup/neon_setup_notes.sh. l1 stays the
  complete copy: push anything only mac_arm has to l1 too (Oleg 12-11).
- NOW: ONLY StereoPipelineTest/data/ from l1 to neon (15 GB, Oleg: not l1's other junk),
  `rsync -a --update l1:/home/oalexan1/projects/StereoPipelineTest/data/
  ~/projects/StereoPipelineTest/data/` (macOS openrsync: no --info). Rerun to resume.
- MORNING 2026-12-12, ~8 am the VPN drops: then copy ISIS data from mac_arm over the home LAN
  (fast, `ssh mac_arm_lan`, works only with the VPN down): isis_test_data (19 GB, all) and
  isis3data MINUS lro (~46 GB) into ~/projects/ on neon. rsync -a, no --delete. If the VPN does
  not drop cleanly (mac_arm_lan times out), REMIND OLEG first thing to drop it for ~1 h, or run
  it over `mac_arm_direct` (2.3 MB/s, ~8 h). Plan and the who-does-what (neon dev loop, l1 full
  ctest) were agreed 2026-12-11. isis_dev env on neon: create fresh, do not copy.

### Other
- 12-11 VW 505d246e (god+origin): cnet tracks no longer replace a feature already in a track,
  plus MVG naming cleanup. l1: VW at 505d246e installed, all 61 cnet tests run, 5 changed
  (dg_ceres, per_sensor, per_sensor_share, frame_linescan, sat_sim_linescan) and REGOLDED 12-11.
  l1 leftovers wiped 12-11. Follow-ups
  (OpenMVG out of rig_calibrator, better builder) at the top of ~/projects/todo.sh.
- [nasa-mac-todo](nasa-mac-todo.md): open neon leftovers (Miniforge installer, curl CA path).
- sfs_south: ~/projects/sfs_south/overnight_plan.sh. SfsPipeline/bin synced to pfe 2026-11-16.
- SDB (DSI Palaseanu): ~/projects/sdb/, TODO ~/projects/sdb_todo.sh.
- mac_arm is no longer a work machine (2026-12-08): do not track its unpushed state.
  It stays as the conda package build box for releases (all 4 targets, Docker), see asp-release.
- Any NEXT SfS run MUST use --low-light-threshold 0.03 (launch_sfs_tiles.sh default since
  SfsPipeline 0711091). Never LOW_LIGHT=none or 0.005 (in effect OFF).

## Feedback / Lessons
- [Validate big picture first](feedback-validate-big-picture-first.md) — Oleg approved the 12-10 ASTER cadence: staged checks, synthetic proof of bugs, fine-tune later.
- [Load product skill before shipping](feedback-load-product-skill-before-shipping.md) — writing to a delivery/results dir means load the delivery skill first (alt-10 hillshade slip, 2026-10-14).
- [Push authorization is per change](feedback-push-authorization-per-change.md) — a "push" covers only the change it was given for (per-anchor GSD slip, 2026-11-16).
- [Galleries are local HTML](feedback-galleries-local-html.md) — image galleries open locally in the browser, never as an Artifact (too big, 2026-11-20).
- [tkdiff over VS Code diff](feedback-tkdiff-over-vscode-diff.md) — side-by-side diffs go to tkdiff, not code --diff.
- [Mac VS Code location](mac-vscode-location.md) — use ~/Applications/Visual Studio Code.app, "pop in IDE" = full-path code -r -g file:LINE (tab, not new window).
