# Claude Code Memory - oalexan1 Home Dir Project

Temporary scratchpad for in-flight reminders and active project pointers.
Durable engineering rules and workflows belong in skills (~/.claude/skills/)
and CLAUDE.md per the auto-memory lifecycle policy.

## Immediate Reminders
- mac_arm is no longer a work machine (Oleg 2026-12-08): do not track or remind about its unpushed state.
- ASP GCP sigma frame (2026-12-02): DONE and pushed (ASP 721b06cb6, VW 9873a15c), PR 513
  follow-up comment posted. Check the 2026-12-02 nightly passes (docs not built on neon),
  then drop this line. Log: end of ~/projects/ostfl_2026_notes.sh.
- ASP nightly with 816c431e5 (orbit + cost print) SHIPPED as 2026-11-21-daily-build
  (23:05 cron after the l1 power outage, all 4 pass). Tell Shean the build is out if not
  done. Drop this line after.
- [nasa-mac-todo](nasa-mac-todo.md): OPEN nasa_mac leftovers (wipe the Miniforge installer,
  confirm claude/gh auth, first test of tunnel.sh on neon) once the tunnel is back.
- KH-9 DEC LIST 2026-12-07 (live): 12 UW tasks in doc B section 2 "December 7 to 18" + UW repo
  kh9pc_stereo branch feat/control-surface docs/oleg_tasks_2026-12-07.md. Logged in the last section
  of ~/projects/kh9_fy27/kh9_fy27_notes.sh ("DECEMBER 7 TASK LIST (UW)"). "What is next this round"
  = ROUND STATUS table in the PLAN INDEX at the top of that file (Oleg works top to bottom, no
  self-management, Scott has 514 + 515). Supersedes the older lines below.
- KH-9 2026-12-01: tasking now goes through ROSS (bridge to David), not David. Pending
  list (on us / on hold / on David) at end of ~/projects/kh9_fy27/kh9_fy27_notes.sh.
  Orbit constraint v2 is now OLEG's (overview doc, 2026-12-03), not Scott's. Oleg on
  Shean Dec weeks 2-3, Scott full Dec-Jan. Ross plan 2026-12-02: David adds Oleg's
  December tasks to the KH-9 plan doc Sun Dec 6, check it Mon Dec 7 and work from it.
  Scott on SAR radargrammetry (FY27 overview doc section 3), Oleg advises only.
  Oleg's Dec items = overview doc section 2 (orbit constraint v2 first, then 5 small
  KH-9/optical bar items, ASP 3.8.0 release, DSI-21 report). Task split recorded
  2026-12-03 at the end of ~/projects/kh9_fy27/dsi_coordination_record.sh. Nov<->Dec
  cross-link + REPORTING CHECKLIST (report must cover both docs) at the end of
  kh9_fy27_notes.sh. Log each December item there as it lands.
  SPONSOR REPORT for David: ~/projects/dsi_shean_report.sh (Nov seeded, Dec open), MPR
  12/2026 STV/DSI block added to mpr_todo.sh (2026-12-04).
  TWO DAVID DOCS: (1) KH-9 plan doc (task list, Nov work + Dec "Next steps"):
  https://docs.google.com/document/d/11Bma6mJAfQnHGPWSYlVTqDSnjpf6c93oATWMEiUieck
  (2) FY27 overview "DSI24 ASP work for FY27: priorities" (sec 2 Oleg Dec, sec 3 Scott SAR):
  https://docs.google.com/document/d/1lm8qfFuHW4bYOkzbK-SyOvdGENknBgvDpOPy7AXzYcY
- KH-9 FY27 sprint (2026-11-18 late): per-sensor --intrinsics-to-share DONE (ASP
  a353801d1 + docs 515be374e/4873d1335 pushed, new nightly test
  ss_bundle_adjust_per_sensor_share pushed + gold seeded on l1, reply posted to
  Shean). Option C effectively closed (no gain at 1/16). NEXT: orbit constraint
  prep (Task 4, Oleg promised). Waiting: shared-velocity DEM comparison, build
  tests, Task 5 spec, Task 7 slide. PUSHED 2026-11-20: cost print 8d5983188 + orbit 816c431e5
  (god + origin).
  THIS BOT OWNS ALL KH-9 WORK (Oleg 2026-11-19), only sfs_blend is not ours. REMIND
  Doc posts DONE by Oleg 2026-11-20 (cost print + orbit blurb), await Shean.
  2026-11-19: Shean confirmed 8 items in the doc, 4 resolved, no blockers, no reply
  owed. ORBIT CONSTRAINT (option B, jitter_solve --orbital-group-list) IMPLEMENTED,
  UNCOMMITTED in Mac ASP (JitterSolveOrbit.{h,cc}, test, docs, news). Casa Grande
  eval DONE 2026-11-19 (works as designed, does not fix heights, ECEF = stereographic, commit the ECEF version). Ran on pfe via a private pkg StereoPipeline_orbit (l1 build in a separate
  clone StereoPipeline_orbit). Resume from "CASA GRANDE ORBIT EVAL ON pfe" at the
  end of ~/projects/kh9_fy27/kh9_fy27_notes.sh.
- sfs_south: SfsPipeline/bin synced Mac -> pfe on 2026-11-16, so the pending sync
  reminder is done (the pfe checkout is behind its files, harmless). Notes:
  ~/projects/sfs_south/overnight_plan.sh.
- jitter_solve at-scale speed: all app-level wins are pushed (trimmed linescan model,
  parallel match read, no second read). The one open item is VW-bound: anchor placement
  and the reporting mapproject are slow on DEM reads through the VW block cache. Needs a
  bounded per-camera DEM crop or thread-safe DEM access in VW (Oleg's look). Same
  bottleneck as KH-9 Task 3's deferred fix. Notes:
  ~/projects/sfs_BCU2314-BDU1224-MM/jitter_analytic_eval_notes.sh (end).

- Ross reviews of the two Mons Mouton SfS sites (2026-11-16): BCT0717 = other bot,
  BCU2314 = this bot. BCU max-lit 2026-11-18: recommended C8
  maxlit_cmp/cascade_c8_xclean08_le0.8_le1.0_c7T2_c7T3_c8T6_all334_f0.7_0.95.tif, gallery
  https://claude.ai/artifact/CwZyV7dek9FzgjcPdqiTtx v8, waiting on Oleg's look. BCU ghosting study done 2026-11-17: a few-images problem, not
  global. Joint jitter with GCPs does not visibly help, dropping 10 offenders does
  (maxlit_cmp/delivered_no_offenders.tif). Oleg decides drop vs SfS rerun. Staged cubs
  tar wiped from pfe. ASP sfs_blend.cc smooth-min change COMMITTED LOCALLY 149951a5f
  (2026-11-18, Oleg's call), NOT pushed. REMIND Oleg: re-blend each WHOLE site once it lands.
  SfsPipeline 0711091 PUSHED 2026-11-17: fixed-camera trap doc + ba_fixed_check.py,
  vwip-only cleanup, LOW_LIGHT 0.03 now ON by default in launch_sfs_tiles.sh (shipped
  BCU/BCT SfS ran without it, readmes say 0.03). pfe SfsPipeline copy synced 2026-11-17.
  Notes: end of
  ~/projects/sfs_BCU2314-BDU1224-MM/sfs_bcu2314_bdu1224_mm_notes.sh.

- BCT (2026-12-07 22:00): low-light 0.005 full rerun STOPPED (0.005 = effectively off, 2 tiles 75x slow). Oleg: keep
  SfS as before (shadow 0.005, low-light 0.03 per doc), only fix max-lit registration. Ship candidate =
  sfs_dem_drop5_tiles_blend_lola.tif (drop5 SfS, shipped blend params, plain lola fill, pfe devel 2.5 min).
  Clips: swa $(cat review_clips/sg_list_blend_lola_1.txt). Waiting on Oleg's look, then manual artifact touch-up.
  ASP sfs_blend default now lola (pushed ab2284b45). Notes end of
  ~/projects/sfs_BCT0717-BCT2124-MM/sfs_bct0717_bct2124_mm_notes.sh.
- NEXT SfS (any site): MUST use --low-light-threshold (Oleg 2026-11-17). launch_sfs_tiles.sh
  passes 0.03 by default since SfsPipeline 0711091; never set LOW_LIGHT=none. HELD by Oleg,
  do not push yet: sfs_blend.cc (5e06259ff). --fixed-image-list already pushed (0de185333).

- BCU max-lit 2026-12-04: best hybrid g3 (maxlit_cmp/maxlit_g3.tif, 397 maps, 2.2 m off LOLA frame, no GCP). NEW PLAN (Oleg OK 15:10): one replicable jitter re-solve jit_gcp5_g300 (dem2gcp GCP sigma 5 from shipped sfs_dem + shipped cams, guard 300 on all, anchor ratio 2-3, new matches), inventory + wipe first. 3 h cron 24c7fb1c. Notes end of sfs_bcu2314_bdu1224_mm_notes.sh.
  Base is hyb3 (maxlit_cmp/maxlit_hyb3.tif). neon reaches mac_arm via temp ssh alias mac_arm_hop.
- BCU camera work (2026-11-21 00:45): BEST SET = hyb1, the free no-GCP re-solve jreg (jit_regen_nogcp) with 14
  wild images swapped for the 100 m guarded re-solve (jit_regen_nogcp_o100). Site misreg 0.03% (jreg 0.03%,
  shipped 0.15%), no wild streaks. SfS cam list lists/sfs334_cams_hyb1.txt on pfe. Local gallery
  review_clips/gallery_hyb/index.html. Waiting on Oleg: extras for coverage (~530 GB, the 15 held map_* chunk jobs were qdel'd by Oleg's order 2026-12-01, resubmit if wanted),
  SfS on hyb1, LOLA frame shift (2.2 m). Notes end of ~/projects/sfs_BCU2314-BDU1224-MM/sfs_bcu2314_bdu1224_mm_notes.sh.

- SLI-FUSION / "Shashank work" (GSFC, Shashank Bhushan; Scott cc'd only): Dec 2026 round
  STARTED 2026-12-01, 0.5 month, weeks of Dec 1 and Dec 22. L1B PlanetScope RPC -> lidar
  basemap GCP + bundle_adjust prototype. The ~1.9 m "seam" was CORRUPTED LIDAR OVERVIEWS
  (2 m shift south of 3999300), read by our gdal downsample. Refs rebuilt, lean pass on 4
  scenes DONE 2026-12-02 (A works to ~0.1 m, sparse_disp GCPs = dense, B adds nothing with
  lidar), old work wiped (2.8T freed). 2026-12-03: ps_ tools + walkthrough + 47-scene
  scale-up DONE and pushed (A to 0.05 m, no lidar step, report wt/report.html local).
  Next: non-rigid correction for the ~2 m edge warp, Oleg's call. 2026-12-03: approach A
  worked page done (Oleg posted it as a child doc for Shashank), pfe build refreshed with
  the GCP loss fix. Joint 47-scene run DONE 18:20 (lidar offset median 0.08/0.13 m,
  pairs 1.17 -> 0.76 m), page wt/joint.html local, tools pushed b0d91406. 2026-12-04: joint writeup is its own Google Doc (1ZpvRPe1og0TO1xunZ8A3q-jXsqA_I19dDN6tCOqYUEY), filled via bin/html2gdoc.py. TBDs moved from the main doc to an OPEN TBD list at the end of the notes. Check SBU daily (acct_ytd), log it in the notes. Trim scenes_fr (463G) on Oleg's OK. sparse_disp subpixel fix PUSHED 2026-12-02
  (ASP aff8d4b61, god + origin). Shared doc "December-SLI-effort" is Shashank's ledger.
  2026-12-04 night: TBD 1, 2, 4 done (sparse_disp placement fix, modes 3/20/21/22,
  --left-right-tol, asp_bm masked prefilter eval), report wt/sd_subpix.html local. ALL
  UNCOMMITTED: ASP sparse_disp + docs/tools/sparse_disp.rst + docs/news.rst, VW
  PreFilter.cc/h, CorrelationView.cc, TestPreFilter.cxx (Mac and l1). VW zero fill should
  not ship as is (shared-hole blunders), masked cost is Oleg's call.
  2026-12-08: placement fix PUSHED 44a559384 (origin + god). Offshoots deleted.
  Rest PARKED on origin-only branches: ASP sparse_disp_subpixel_modes, VW masked_prefilter.
  PAUSED 2026-12-08. RESUME the week of Dec 21 (FY27 sheet: Oleg SLI Dec weeks 1 and 4,
  Apr 0.5. Scott SLI Feb, May, Aug). Shashank at AGU then on vacation, discuss in new year.
  Resume block "2026-12-08 PAUSE" at the end of the SLI notes. Check the Dec 9 nightly
  (fix validated vs dense + ramps, l1 reset to master, ss_sparse_disp_matches regolded 12-08).
  Shashank mode 1 doc: wt/lock_m1/sparse_disp_m1_locking.html.
  Notes, read FIRST: ~/projects/sli_fusion/l1b_gcp_prototype_notes.sh. Done items ->
  ~/projects/sli_fusion_todo.sh.


## Feedback / Lessons
- [Load product skill before shipping](feedback-load-product-skill-before-shipping.md) — writing to a delivery/results dir means load the delivery skill first (alt-10 hillshade slip, 2026-10-14).
- [Push authorization is per change](feedback-push-authorization-per-change.md) — a "push" covers only the change it was given for (per-anchor GSD slip, 2026-11-16).
- [Galleries are local HTML](feedback-galleries-local-html.md) — image galleries open locally in the browser, never as an Artifact (too big, 2026-11-20).
- [Mac VS Code location](mac-vscode-location.md) — use ~/Applications/Visual Studio Code.app, not /Applications.

## Active Projects
- `~/projects/sfs_BCT0717-BCT2124-MM/sfs_bct0717_bct2124_mm_notes.sh`: Artemis Quad
  BCT0717-BCT2124 (Mons Mouton west) SfS DEM. At delivery stage. SfS-to-LOLA dh/dv numeric
  bands produced 2026-10-15 (dh -0.313 / MAD 0.934, dv -0.082 / MAD 0.865), results + pfe
  synced. Keep hcorr_redo/ until the delivery is accepted.
- `~/projects/sfs_BCU2314-BDU1224-MM/sfs_bcu2314_bdu1224_mm_notes.sh`: Artemis Quad
  BCU2314-BDU1224 (Mons Mouton north) SfS DEM. At delivery stage. dh/dv done 2026-10-15
  (dh -0.043 / MAD 0.918, dv -0.034 / MAD 0.948, well registered), results + pfe synced.
  Keep hcorr_redo/ until accepted.
- Scott McMichael's three M2M SfS sites (Oleg reviews, Scott runs, pfe user smcmich1,
  work in /nobackupp18/smcmich1/data/<site>). One Mac dir + notes per site:
  BIG `~/projects/BDS0912-BDS1819-Nobile_NW_Rim/bds0912_bds1819_nobile_nw_rim_notes.sh`
  (ba_gcp done 2026-11-16, but SfS NOT rerun on those cameras, so sfs_dem and the blend
  are still ~4.6 m off LOLA, blurry areas open). SMALL, both with bad bundle adjust:
  `~/projects/AYN1112-AYN1516-de_Gerlache_NE_Rim/ayn1112_ayn1516_de_gerlache_ne_rim_notes.sh`
  (we can read it) and `~/projects/AXN2014-AYN0018-de_Gerlache_NW_Rim/axn2014_ayn0018_de_gerlache_nw_rim_notes.sh`
  (locked to us, Scott must chmod). NE root cause found 2026-11-17: plain SPICE cameras
  held fixed instead of usgs_south ones (WORKFLOW.md 5b doc trap, since fixed).
  2026-11-18: second doc bug, section 7 mapproject passed a camera list that replaced the
  ba_htdem cameras (fixed, SfsPipeline 15c830c). Waiting on Scott: did he rerun step 7
  without it? NE notes end. Scott stops end of Nov 2026, then KH-9 for Shean.
- `~/projects/sdb/`: SDB (shallow depth bathymetry), FY26 USGS task.
- [ostfl](ostfl.md): OSTFL24, the grant to maintain and expand ASP (FY27 funded). Live
  notes `~/projects/ostfl_2026_notes.sh`. Full FY27 project list is in CLAUDE.md.
