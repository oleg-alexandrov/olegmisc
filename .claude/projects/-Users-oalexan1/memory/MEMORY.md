# Claude Code Memory - oalexan1 Home Dir Project

Temporary scratchpad for in-flight reminders and active project pointers.
Durable engineering rules and workflows belong in skills (~/.claude/skills/)
and CLAUDE.md per the auto-memory lifecycle policy.

## Immediate Reminders
- ASP GCP sigma header follow-up (2026-12-02): PR 513 squash-merged (ba57353b3), issue 512
  closed. NEXT: '# sigma_frame: neu' GCP header in VW reader + ASP writer/dem2gcp, throw on
  header/flag mismatch in bundle_adjust/jitter_solve, VW unit test, push origin+god, then
  follow-up comment on PR 513. Log: end of ~/projects/ostfl_2026_notes.sh.
- ASP nightly with 816c431e5 (orbit + cost print) SHIPPED as 2026-11-21-daily-build
  (23:05 cron after the l1 power outage, all 4 pass). Tell Shean the build is out if not
  done. Drop this line after.
- [nasa-mac-todo](nasa-mac-todo.md): OPEN nasa_mac leftovers (wipe the Miniforge installer,
  confirm claude/gh auth, first test of tunnel.sh on neon) once the tunnel is back.
- KH-9 2026-12-01: tasking now goes through ROSS (bridge to David), not David. Pending
  list (on us / on hold / on David) at end of ~/projects/kh9_fy27/kh9_fy27_notes.sh.
  Reply owed on the general orbit constraint (Scott implements, Oleg advises). Oleg on
  Shean Dec weeks 2-3, Scott full Dec-Jan. Ross plan 2026-12-02: David adds Oleg's
  December tasks to the KH-9 plan doc Sun Dec 6, check it Mon Dec 7 and work from it.
  Scott on SAR radargrammetry (FY27 overview doc section 3), Oleg advises only.
  Record: ~/projects/kh9_fy27/dsi_coordination_record.sh.
- KH-9 FY27 sprint (2026-11-18 late): per-sensor --intrinsics-to-share DONE (ASP
  a353801d1 + docs 515be374e/4873d1335 pushed, new nightly test
  ss_bundle_adjust_per_sensor_share pushed + gold seeded on l1, reply posted to
  Shean). Option C effectively closed (no gain at 1/16). NEXT: orbit constraint
  prep (Task 4, Oleg promised). Waiting: shared-velocity DEM comparison, build
  tests, Task 5 spec, Task 7 slide. PUSHED 2026-11-20: cost print 8d5983188 + orbit 816c431e5
  (god + origin). sfs_blend 0f9a5cca9 local, the SfS bot's, held by Oleg.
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

- BCT max-lit (2026-12-02): FINAL = H2, maxlit_u80ref_drop3_423.tif (shipped minus 3), Oleg accepted, streak
  screen clean (no H3). 190 priority-sorted 300 px clips review_clips/clips_h2/ + sg_list_h2_1/2.txt on neon
  and pfe, waiting on Oleg's look. Wipe A+B done (0.53 TB). SfS rerun later. Nothing running. Notes: end of
  ~/projects/sfs_BCT0717-BCT2124-MM/sfs_bct0717_bct2124_mm_notes.sh.
- NEXT SfS (any site): MUST use --low-light-threshold (Oleg 2026-11-17). launch_sfs_tiles.sh
  passes 0.03 by default since SfsPipeline 0711091; never set LOW_LIGHT=none. HELD by Oleg,
  do not push yet: sfs_blend.cc (5e06259ff). --fixed-image-list already pushed (0de185333).

- BCU 2026-12-02 overnight (neon, cron b964efea every 3 h): drop+grow max-lit, extras maps 25456028..42, d1 eval 25456043. Notes OVERNIGHT RUN section.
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
  lidar), old work wiped (2.8T freed). Open: ~1 m x step north of 3999330 (lidar itself?),
  ask Shashank. Trim scenes_fr (463G) on Oleg's OK. sparse_disp subpixel fix PUSHED 2026-12-02
  (ASP aff8d4b61, god + origin). Shared doc "December-SLI-effort" is Shashank's ledger.
  Notes, read FIRST: ~/projects/sli_fusion/l1b_gcp_prototype_notes.sh. Done items ->
  ~/projects/sli_fusion_todo.sh.

- usgscsm issue 544 (SAR partials, Mac vs Linux): root cause brentRoot missing per-iteration
  swap. Fix local and uncommitted in ~/projects/usgscsm (Mac + l1). Comment posted 2026-12-01,
  PR offered, waiting on Adam. Notes: ~/projects/usgscsm_sar_partials_notes.sh. Logged
  in ~/projects/csm_todo.sh (December 2026). Single clone layout: ~/projects/usgscsm on
  Mac and l1 (conda env usgscsm), the old usgscsm3/refactor/logger dirs are gone.

- asp_deps_mac_arm64_v4 p1 REPUBLISHED 2026-12-02 from neon (baked prefix fixed, usgscsm packaged as
  2.1.0 asp_jul17). Manual CI pass (run 47004193358). After the 2026-12-02 23:05 nightly passes on
  cloudMacArm64, delete release asset backup_2026_09_26_asp_deps.tar.gz. Log: end of
  ~/projects/mac_arm_deps_tarball.sh.

## Feedback / Lessons
- [Load product skill before shipping](feedback-load-product-skill-before-shipping.md) — writing to a delivery/results dir means load the delivery skill first (alt-10 hillshade slip, 2026-10-14).
- [Push authorization is per change](feedback-push-authorization-per-change.md) — a "push" covers only the change it was given for (per-anchor GSD slip, 2026-11-16).
- [Galleries are local HTML](feedback-galleries-local-html.md) — image galleries open locally in the browser, never as an Artifact (too big, 2026-11-20).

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
