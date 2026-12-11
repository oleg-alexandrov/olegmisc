---
name: asp-regressions
description: >-
  Hub for ASP regression-test work and judging a FAILED ASP nightly: acceptable-vs-real,
  reset-to-god, run-vs-gold coverage, the zero-tolerance stat-diff trap,
  build-break-vs-drift, regold, relaunch. ALSO the mandatory always-read before running ANY
  StereoPipelineTest regression ON THE MAC: l1 is the reference nightly machine, Mac gold is
  almost always stale, so freshen a baseline gold from current code FIRST, then make the change,
  then validate. Load when an ASP nightly fails, before touching a regression on the Mac, or to
  find, run, or judge a StereoPipelineTest regression.
---

# Evaluating a failed ASP nightly / regression

These skills are general-purpose: how to inspect builds and runs and judge
acceptable-vs-real. They are NOT a log of past regolds or drift. Do not add
per-incident history.

**Co-maintainer: Scott McMichael (scott.t.mcmichael@nasa.gov) jointly maintains ASP with
Oleg.** He gets the nightly status email too (`mailto` in BinaryBuilder
`auto_build/launch_master.sh`, since 2026-12-01). So a failed nightly may already be on his
radar, and a regold or test fix he pushed can explain a change you did not make.

## ON THE MAC, READ THIS FIRST (before running any regression here)

l1 is the reference nightly machine. It runs and regolds every night, so the Mac mini's
StereoPipelineTest `gold/` is almost always STALE and will FAIL as-is for reasons that have
NOTHING to do with your change. Never validate a Mac code change against the shipped Mac gold.
The ONLY correct order on the Mac is: freshen a baseline gold from CURRENT code FIRST, then make
your change, then validate against that fresh baseline. Full step-by-step is STEP 0b below -
go read it before you run a single test here. Skipping this has burned us repeatedly.

## Where regression knowledge lives (routing)

Three skills cover regression work. Pick by the verb:
- AUTHOR a new test (any tool, new or existing) -> asp-packaging, "Regression
  test (StereoPipelineTest)" section (dir layout, run.sh/validate.sh, seed+verify
  gold, the metadata-only fake-it trick, `ss*` auto-discovery).
- DRIVE the nightly (retrigger, monitor, cloud children) -> nightly-regression.
- JUDGE a failure / regold / reset-to-god -> this skill, below.

## Judging a failure

The judgement layer on top of the build-env skill's mechanics. The question is
almost always: are these failures BENIGN (regrid/edge drift, regold) or REAL (a
missing DEM chunk, a build break, wrong heights)? Do not guess - inspect.

## STEP 0 - reset local to what the nightly built (do this FIRST)

The nightly builds **god/master**; your local l1 clone can be STALE (stuck behind,
with dead uncommitted experiments from a peer/Mac bot). A local re-run then uses
stale code and disagrees with the nightly. So before concluding anything:
- `cd ~/projects/StereoPipeline && git fetch god` (and VW too).
- Compare: `git log --oneline god/master..HEAD` (local-only) and
  `HEAD..god/master` (behind). If a peer bot pushed local_epi/other commits, local
  is BEHIND.
- If local has stale uncommitted experiments AND is not ahead: save the diff to
  scratch (`git diff <files> > /tmp/.../stale.diff`), then `git reset --hard
  god/master`, and remove stale untracked cruft (build logs, `.bak`) by explicit
  path. (See the repo-sync skill for the full stale-local-nuke pattern.)
- Rebuild+install before re-running any test. (Burned 2026-07-06: local VW 2 commits
  behind -> tests wrongly "passed". Burned 2026-08-23: local ASP stuck at an old
  HEAD while god had 15 newer local_epi commits.)

## STEP 0b - dev-testing a change on the MAC: BASELINE-REGOLD FIRST (do this, always)

The Mac mini is NOT the nightly machine. Its StereoPipelineTest `gold/` is almost
always STALE - the nightly runs and regolds on l1, so Mac golds lag far behind the
current code and FAIL as-is for reasons that have NOTHING to do with your change.
Skipping this and jumping straight to "run my change -> it failed -> is it me or
pre-existing?" has burned us THREE times (2026-10-22 the worst): you waste a long
time isolating a failure that was stale gold all along.

So when you pick some tests to validate a Mac code change, the ONLY correct order is:
  1. BUILD CURRENT code (clean, no change yet) OR just use the installed tools as they
     are if you have not touched them. Run the chosen tests AS-IS.
  2. Expect a chunk to FAIL against the stale Mac gold. Do a SHALLOW sanity check on
     each failure (did the tool run and converge? is the diff a benign stat/regrid
     nudge, not a crash or a missing DEM chunk?) - see "Judging a failure" below. You
     are NOT fixing these, just confirming they are stale-gold noise, not a live bug.
  3. REGOLD those tests now (`runs_to_golds.py <names>`), establishing a FRESH baseline
     gold that matches CURRENT code. This is the reference your change will be judged
     against - NOT the shipped stale gold.
  4. NOW make your code change, rebuild+install, and run the SAME tests again.
  5. Against the fresh baseline gold, your change must now AGREE (byte-identical for a
     refactor that should preserve behavior). A failure here is REAL and yours - the
     stale-gold confound has been removed up front.

Litmus: if a test fails and its `gold/` mtime predates recent god commits, that is
stale-Mac-gold, not your bug. Check `stat -f '%Sm %N' gold/<file>` (BSD/Mac stat).
A gold dated months ago while the code path changed since = regold-lag, judge+regold.
Only after the baseline regold does "my change makes it fail" mean anything.

## A single-test "regression" with NO matching code change = suspect the DATA

When exactly one test flips to Fail and no god/master commit touched its code path
(and VW is in sync), the input DATA was almost certainly clobbered - do NOT chase a
phantom code bug. Check the input files' **ctime, not mtime**: `rsync -a` preserves
the source mtime, so a file re-copied/overwritten today still shows an old mtime, but
`stat --format='%n ctime=%z' <file>` reveals when the inode was actually rewritten on
this fs. Confirmed 2026-09-04: `ss_rpc_mapproject_cambox_bug2` failed because a test
crop image was overwritten (a stale Mac copy synced onto l1), enlarging the RPC
footprint 5x; ctime showed "yesterday" while mtime lied "months ago". Fix path when a
crop got un-trimmed: re-crop it to a small TOP-LEFT window (`gdal_translate -srcwin
0 0 W H`, origin at pixel 0,0 so the full-image RPC still aligns) sized to match the
gold's footprint - the tests then pass against the EXISTING gold, no regold. Grep
`*/run.sh` for the data filename first to see every test that shares it, and re-run
all of them. Then propagate the fixed file to the Mac (`mac_arm`) and pfe (`pfx`) so a
later sync cannot re-clobber it. (See machines-tools for the ssh/rsync mechanics.)

## Where the results live (and the traps)

- `~/projects/BinaryBuilder/status_master.txt` = per-platform overall (localLinux,
  cloudMacX64, cloudMacArm64, cloudLinuxArm64). On full success its last line is the
  releases URL; launch_master writes that ONLY when all pass.
- `status_<platform>.txt` = `<tarball> test_done Success|Fail` (or `now_building` /
  `now_testing` while live).
- `~/projects/StereoPipelineTest/report.txt` = the localLinux pytest summary
  (`FAILED test_run.py::test_run[<name>] ...`).
- The REAL per-test output is `ss<name>/run/` vs `ss<name>/gold/`. **TRAP:
  `ss*/validate_out.txt` is STALE manual scratch (check mtime) - ignore it; the honest
  diff is re-running `validate.sh` on `run/`. This file does not just look old, it can
  show a SMALLER or ENTIRELY DIFFERENT diff than the real one, so reading it will make
  you MISJUDGE THE MAGNITUDE (e.g. call a several-km camera shift a "sub-mm benign
  nudge"). NEVER characterize a failure's size or kind from validate_out.txt - re-run
  validate.sh first, then judge only the fresh diff. Burned 2026-10-17 on
  ss_bundle_adjust_brownconrady: a Jun validate_out.txt showed a 0.2 m `.tsai` diff
  while the fresh diff was ~6 km.**
- Cloud (Mac/LinuxArm) run a SMALL bundled subset (`CLOUD-MAC TEST` marker,
  StereoPipelineTest.tar); their golds are in that tarball, compared TOLERANTLY
  (`max_err.pl`), unlike localLinux's exact diff.

## The zero-tolerance diff trap (DEM stats and camera adjust files)

Many `validate.sh` do an EXACT `diff` of:
- `gdalinfo -stats` on DEMs (size, origin, pixel size, min/max/mean/stddev, valid_percent).
- `.adjust` and `.tsai` camera files in bundle adjust and jitter solve tests.

ANY sub-millimeter shift in camera center, fractional change in rotation, or minor
regridding nudge fails them. A failure after an intentional solver, triangulation, or
outlier-filtering update is EXPECTED and is NOT evidence of a real regression. Check
the initial vs final reprojection errors, residual stats, and camera offsets: when
residuals improve or remain stable and camera positions agree closely, the test is
healthy and safe to regold. Judge the underlying geometry and residuals, not the diff.

## A reordered report file: `diff` MASSIVELY overstates the change - sort and compare sets

A plain `diff` of a text report (mapproj_match_offsets.txt, a match/csv dump, any
line-per-record file) aligns by longest-common-subsequence, so a pure REORDER of the
same rows prints as a huge `17,23c17,1101`-style hunk that LOOKS like "23 rows now vs
1101 before" - a catastrophic collapse. It is usually nothing of the sort. Before
judging magnitude, strip the header and compare the two as SETS:
`tail -n +3 run/X | sort > a; tail -n +3 gold/X | sort > b; diff a b; wc -l a b`. Often
the sets are identical (or differ by a handful), and the only real change is row ORDER.
Confirmed 2026-10-22 on ss_bundle_adjust_heights_from_dem: the raw diff screamed
23-vs-1101, but sorted the files were 3006 vs 3008 - a position-sorted reorder plus 2
exact-duplicate rows the control-network path deduped (each "missing" row appeared twice
in gold). Benign: cameras byte-identical, regold. Cause was the intended
`bundle_adjust: rebuild clean matches from the control network, not a re-read` commit
(clean matches now come out position-sorted and position-keyed deduped, immaterial for a
match file). When a report reorders, prove the SET first, then judge.

## Regold ONLY from a god/master run, never from a debug/experiment build

runs_to_golds.py does `cp -r run gold` on whatever `run/` is currently on disk. If you
overwrote `run/` while diagnosing (reverting a commit, building an older file to bisect),
that `run/` is from the WRONG binary. After the diagnosis, rebuild clean at god/master,
re-run the test, confirm the expected new behavior, THEN regold. Burned-adjacent
2026-10-22: a bisect left a pre-change (old-gold-matching) run/ in the dir; regolding then
would have silently re-frozen the stale gold.

## point2las benign LAS drift - regold

point2las on the PROJECTED path (georeferenced cloud, no `--ecef`/`--dem`) derives the
LAS int32 offset/scale from an estimated subsample bbox, not an exact full pass. Tests
that `diff` `pdal info --metadata` then fail on ONLY the `offset_x/y/z` + `scale_x/y/z`
header lines. Benign (regold) when `count` and every `minx/maxx/.../minz/maxz` data
bound are identical: the coordinates are unchanged, only the quantization header moved.
- Benign-fail (projected): `ss_point2las_{nozip,nad83,srs,wkt_moon,stddev}`. Must stay
  bit-exact (exact-bbox path; a drift here IS a bug): `ss_point2las_ecef`, `ss_point2las_dem`.
- Cloud stays green: the `ss_point2las_*` tests are not in the cloud subset; the one
  point2las-touching cloud test (`ss_pc_align_utm`) regenerates its own gold and compares
  tolerantly. No cloud regold.

## Thread-count default change -> pc_align Nuth drifts, benign regold

When VW's default thread resolution changes (the `default_num_threads = 0` means
all-cores default, the absurd-value clamp, or tools being made to HONOR `--threads`
where they used to ignore it), the one numerically sensitive regression is
`ss_pc_align_nuth`. Nuth alignment runs OpenMP reductions whose FP summation order
depends on the thread count, so a changed count nudges the recovered transform. On l1
the Nuth path went from raw `std::thread::hardware_concurrency()` (16) to
`vw_settings().default_num_threads()`, which honors the test's `--threads 1`, so Nuth
now runs at 1 thread. The transform shifts ~1 mm (rel err ~6e-5), past the test's 2e-5
`max_err.pl` tolerance -> FAIL. BENIGN: the Nuth code is unchanged, and the new
1-thread result is deterministic (two runs byte-identical) and thus MORE reproducible
than the old 16-thread gold. Regold it.
- Other pc_align methods (point_to_plane, similarity, fgr, lola, utm, large_shift) are
  thread-insensitive: they pass no `--threads`, run at the `.vwrc` default (8 on l1,
  unchanged old-vs-new), and validate byte/tolerance-clean. Only Nuth drifts.
- The general per-tool default on l1 stays 8 (from `~/.vwrc default_num_threads = 8`),
  not 16 - confirm with the tool's `--> Setting number of processing threads to: N`
  line before assuming the whole suite shifted.
- The VW `build_control_network` parallel match-file read (chunked, then serial
  assembly, subset RNG kept in the serial pass) is designed byte-identical to a serial
  read, and is: every exact-diff bundle_adjust/jitter_solve test (incl. multi-image
  per_sensor, parallel_bundle_adjust_isis, spot5/6, skysat, rig_calib) stays bit-exact.
  So a ba/jitter `.adjust`/`.tsai` drift after this change is NOT the parallel read -
  look elsewhere.

## Nightly topology & trigger -> nightly-regression

The l1 launch_master orchestrator, the four children (localLinux + 3 cloud), the status
files, the 23:05 Pacific cron, and the retrigger/resume commands are owned by the
**nightly-regression** skill (it owns the nightly topology and driving it). The one triage
signal to keep in mind while judging failures: localLinux can FAIL while all 3 cloud PASS
because **the cloud runs only a ~12-test SUBSET**, not the full l1 suite. So a test that
fails on l1 is often simply NOT run on the cloud. Check before assuming the cloud "agrees".
(Do NOT say "pfe" - the remotes are cloud CI on GitHub Actions.)

## The cloud (remote) test scheme is SEPARATE from l1 - do not clobber it

The cloud build+test is `StereoPipeline/.github/workflows/build_test.sh` (run in GitHub Actions,
one .yml per platform). It clones VW from **god** (`visionworkbench/visionworkbench`), builds ASP,
then fetches the tests+data+gold from a tarball: `StereoPipelineTest.tar`, GitHub release **0.0.1**
on **NeoGeographyToolkit/StereoPipelineTest**. CRUCIAL facts:
- That tarball is a **~12-test SUBSET** with its OWN, SEPARATELY MAINTAINED `validate.sh` files that
  use **RELAXED tolerances** (`bin/max_err.pl`, e.g. 0.25) for cross-platform float/alignment drift
  (pc_align UTM/Mars, opencv_sgbm). It also has no `run/` dirs and no AppleDouble junk. Most l1 tests
  (incl. ss_hillshade, ss_colormap, ss_pc_align_large_shift, and every other hillshade test) are
  **NOT in the cloud subset** -> a hillshade/algo change touching only l1-exclusive tests does NOT
  affect the cloud at all. Verify by `tar tf StereoPipelineTest.tar | grep <test>`.
- To regold the cloud, use `StereoPipeline/.github/workflows/update_mac_tests.sh`: it takes the
  CLOUD's own run/ (from the build artifact `StereoPipelineTest.tar`), does `mv run gold` per test,
  re-tars, and `gh release create` back to tag 0.0.1. NEVER re-tar from the l1 checkout and push it -
  that clobbers the cloud's relaxed-tolerance validate.sh and its subset, breaking cross-platform CI.
  The cloud gold must come from a cloud run (float-sensitive tests differ across arch).

## Prove a tool matches a reference byte-for-byte (fixed-grid gold)

When a new or refactored tool should produce the SAME result as an existing path
(distributed vs pairwise, a wrapper vs the hand-run tools), make equality byte-EXACT,
not "close". Recipe (used for multi_stereo, see [[multi-stereo]]):
- Pin BOTH `--tr` and `--t_srs` in point2dem (fixed grid + projection), so a given
  point cloud always rasterizes to the identical DEM.
- Generate the gold from the INDEPENDENT reference path run by hand (e.g. plain
  parallel_stereo + point2dem + dem_mosaic), NOT from the tool under test.
- run.sh runs the tool; a `make_gold.sh` kept in the test dir regenerates the gold
  from the reference path and `cmp`s the two. Byte-identical = proven. That
  make_gold.sh also documents how the gold was made.

## Declare-success-and-publish shortcut (benign failures, no rebuild)

When a nightly's only failures are BENIGN (an intended algo change; the build itself is
fine) and you do NOT want to rebuild, publish the already-built tarballs directly: regold
the failed l1 tests (see "Regold, relaunch, iterate" below), flip the failing
`status_<platform>.txt` from `test_done Fail` to `test_done Success` (KEEP the same tarball
name), then `launch_master.sh resume` - which skips every platform already at Success,
launches no build, and goes straight to upload + Success email. Full step-by-step recipe
(status-file echo, the resume mechanics): the **nightly-regression** skill (it owns the
republish runbook, "Publish an already-built nightly").
Order matters if also pushing an algo change to god: PUBLISH the current build FIRST (gold
matching the built tarball), THEN push the new code to god and roll the gold forward, so
the published tarball and its gold stay consistent at publish time.

## Hillshade / colormap / IP-match failures (Horn's method, gdaldem split)

Hillshade-touching tests fail as a group when the VW hillshade normal algo changes
(e.g. `vw@d9b24799`, 2026-09-01, one-sided forward diff -> Horn's 3x3 central
difference in `src/vw/Image/ImageSurface.h ComputeNormalsFunc`, to match gdaldem).
Such a change moves ~60-76% of DN globally, so the exact stat-diff fails -> REGOLD,
not a bug. Key facts for triage:
- Affected: `ss_hillshade`, `ss_colormap` (colorized x hillshade), and any pc_align
  test that passes `--hillshade-options` (routes to ASP's `hillshade` tool).
- NOT affected: `ss_pc_align_hillshade` - with NO `--hillshade-options`, pc_align's
  DEFAULT is `gdaldem hillshade -multidirectional` (GDAL, unchanged) -> byte-identical
  (matching md5, identical .vwip/.match, identical transform). This split is itself
  proof the cause is the VW hillshade code. (Traced in `src/asp/Tools/pc_align.cc`
  ~line 689: default gdaldem vs `program_path("hillshade")` when options are set.)
- Horn handles missing points well: a no-data NEIGHBOR is replaced by the CENTER
  value; the pixel is masked ONLY if its own center is no-data; borders via
  ConstantEdgeExtension. A point with only one live neighbor still yields a finite,
  sensible (one-sided/flat) normal - never NaN, never a bail. The OLD code masked any
  pixel whose right(+1,0) or down(0,+1) sample was missing (that's what "bailed").
- Cross-check determinism: same commit on l1 (Linux) and mac_arm (Mac ARM64) gives
  IDENTICAL new stats -> it's the algo, not platform noise. Confirm the Mac's
  `git -C ~/projects/visionworkbench log -1 --oneline` has the commit.

**Inspect the interest points, not just the DEM.** For IP/match-affecting failures
compare `ss*/run/*.match` vs `ss*/gold/*.match`:
- Parse: `~/projects/StereoPipeline/install/bin/parse_match_file.py in.match out.txt`
  (header "nL nR"; then nL reference pts, then nR source pts; cols `x y ix iy ...`;
  the .match holds RANSAC INLIERS). More inliers usually = better texture in the new
  hillshade (e.g. large_shift 1002 -> 1396).
- Plot (solid red dots, stereo_gui look): `~/bin/plot_matches.py ref.tif src.tif
  pair.match out.png <width> <maxpts> --red --radius 7`. It draws reference|source
  side by side and prints residual-to-best-fit-TRANSLATION. CAVEAT: that residual (and
  its "mediocre" verdict) is inflated for pairs with real rotation/scale (a similarity
  fit) - do NOT read it as bad matches; judge by the pc_align beg/end errors instead.
- Judge the alignment by `run-beg_errors.csv`/`run-end_errors.csv` (col 4 = error m):
  use the MEDIAN (mean is inflated by the shared non-overlap tail). A better hillshade
  shows a better START (beg median drops) and an equal FINAL residual.

## Judge acceptable vs real: run-vs-gold coverage + dz

For each failing DEM test, put run and gold on ONE common grid and look:
- `gdalwarp -te <union> -tr <coarser> -tap -r near` BOTH run and gold to a common
  grid. **run and gold share the CRS -> do NOT pass `-t_srs` a raster path (it errors
  "Invalid SRS"); just use -te/-tr/-tap.** `-tap` is essential or the occupancy diff
  is garbage.
- Coverage: count valid px in each; LOST = valid-in-gold-but-not-run (the notch
  concern), gained = the reverse. dz where both valid: report **median + NMAD**
  (robust), not mean/std.
- Render: `gdaldem hillshade -multidirectional -compute_edges` both, plus a coverage
  map (red=lost, green=gained, gray=both). LOOK at it.

ACCEPTABLE (regold): terrain identical; differences are a sub-pixel origin/pixel-size
shift trimming one edge and adding the opposite (clean 1-px border in the coverage
map), or boundary speckle in naturally low-texture/patchy regions (balanced
lost/gained), small median dz. This is Oleg's "corners clipped/added by regridding".

NOT ACCEPTABLE (show-stopper - stop, report, do NOT regold): a COHERENT rectangular
missing block (a failed local_epi tile = a notch - see local-epi-debug), or wrong
heights (large median dz / a shifted surface). A missing DEM chunk from a failed tile
is a real bug.

SfM / Theia tests (e.g. ssPinHole_SfM_Moon) are documented NON-bit-exact; a clipped
marginal-overlap corner with identical heights (dz median ~0) is acceptable, regold.

## Remote failures are OFTEN a BUILD break, not test drift - CHECK

A cloud platform "failing" with every test erroring `run/run-DEM.tif does not exist`
usually means the BUILD produced no binaries. Fetch the GH Actions log and look:
```
GH=$(ls -d $HOME/*conda3/envs/gh/bin/gh)
$GH api repos/NeoGeographyToolkit/StereoPipeline/actions/runs/<RUNID>/logs > z.zip
mkdir z && (cd z && unzip -oq ../z.zip); grep -rinE "error:|Error 2|packages//bin does not exist" z/
```
`Directory: .../packages//bin does not exist. Build failed.` = the build died; all
downstream test "failures" are spurious. Find the real compile error above it. A
classic cause is a DEPS VERSION SKEW: ASP calls a symbol present only in a newer
lib on some platforms' asp_deps tarball (e.g. usgscsm `isUsgsCsmIsd` from PR 502 -
present on l1/Mac-ARM, absent on the older Mac-x64/Linux-ARM tarballs). The platform
that passed has the newer dep.

Fix a too-new-deps-symbol break by DECOUPLING ASP: add a small local copy of the
symbol inside ASP (pure, self-contained) instead of rebuilding every tarball -
faster and platform-robust. Leave a TODO to revert once all tarballs carry it.
Verify the fix is transparent (re-run a representative test; output should be
bit-identical). (Done 2026-08-23: local `aspIsCsmIsd` in CsmModel.cc.)

## Regold, relaunch, iterate

- Regold benign failures: `python2 ~/projects/StereoPipelineTest/bin/runs_to_golds.py
  <names>` (replaces each test's gold/ with its run/ via pure-Python shutil). Pass
  LITERAL test names, never a shell `$var` - on l1 the login shell is zsh, which
  does not word-split an unquoted `$var`, so it arrives as one joined argument.
  The script now refuses a name with spaces/slashes rather than acting on it (the
  old shell `rm -rf $joined` once deleted 7 test dirs), but still pass clean names. Then re-run each `validate.sh` and
  confirm it passes. **gold/ and run/ (all test data) are NEVER committed to any
  repo - IRONCLAD policy, do NOT even ask.** Regolding writes gold/ on l1 disk only
  (gitignored, ~40 GB); it never enters git. Commits carry source + docs only (the
  lone binary exception is documentation figures). So a first nightly reddening on a
  brand-new test whose gold does not yet exist is EXPECTED - regold on l1 and move on;
  never propose adding the gold/run to git.
- Relaunch the nightly from scratch:
  `cd ~/projects/BinaryBuilder && nohup bash auto_build/launch_master.sh > output_master.txt 2>&1 &`
  (no arg = full rebuild+retest all platforms; `resume` = skip platforms already at
  test_done Success). Confirm the build's fresh clone is at your commit:
  `git -C build_asp/build/stereopipeline/stereopipeline-git log --oneline -1`.
- Monitor: arm a CronCreate heartbeat + OS watchdog (autonomous-ops skill). A
  platform is done when `status_<p>.txt` says `test_done Success|Fail`; all-green
  writes the releases URL into status_master.txt.
- Cloud tolerant compare often ABSORBS local_epi drift -> no cloud regold needed. If
  only minor Mac cloud drift fails: iteration-2 = regold the cloud subset + rebuild &
  push a new StereoPipelineTest.tar (build-env "Cloud tests") + relaunch. Up to two
  iterations.

## Running many tests by hand: judge by exit code, and what the suite misses

- Judge a test by the EXIT CODE of `validate.sh`, never by grepping its output.
  Seven validate.sh print no success line, and one prints "Validation succeded".
- The stereo tests almost never use more than one tile (crops of a few hundred px
  with 2048 job tiles), and every run.sh starts with `rm -rfv run`. So multi-tile
  paths (stereo_blend neighbors), reruns in an existing dir (D_sub and match caches),
  `--resume-at-corr`, entry points, `--prev-run-prefix`, `--keep-only` and
  `--dry-run` are essentially untested. For a parallel_stereo change, A/B the old
  and new build with `--job-size-w 128 --job-size-h 128` and compare DEMs pixel by
  pixel. (2026-12-11, PR 520: this caught a blend failure on every multi-tile SGM run.)

## Pointers
- Mechanics, regold/republish runbook: **build-env** skill (deps tarballs: **asp-deps-tarball**) and
  `~/projects/nightly_regression.sh`, `~/projects/asp_regression_tests.sh`.
- Tile notches / why a local_epi tile fails: **local-epi-debug** skill.
- DEM-vs-DEM dh/dv/dz depth: **dem-comparison** skill.
- Repo path/remote table, gh recipes: **git-repos** skill.
