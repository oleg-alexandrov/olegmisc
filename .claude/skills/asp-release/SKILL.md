---
name: asp-release
description: >-
  Preparing and cutting an Ames Stereo Pipeline (ASP) release - the release checklist
  from the ASP doc (docs/building_asp.rst: version bump in VW and ASP, NEWS, tags on
  origin and god, conda build, self-contained tarballs, the GitHub release, the Zenodo
  create-once rule, announce, post-release alpha bump), plus the 16 conda feedstocks
  in ~/projects/*-feedstock (what each builds, current version and build string, build
  order, the asp_N build-string convention, upload, and the pins to update at release).
  Load before any ASP release work, any feedstock edit or conda package re-spin, or when
  asked which feedstock builds what.
---

# ASP release preparation

Source of truth for the steps is the ASP doc itself:
`~/projects/StereoPipeline/docs/building_asp.rst` (sections `asp_release_guide`,
`conda_build`, `packages_to_build`, `build_binaries`, `build_asp_doc`, `zenodo`). Reread
it at release time, it may have moved on. This skill condenses it and adds the feedstock
map and what the doc does not say. Related: [[asp-deps-tarball]] (deps tarballs, repack before 3.8.0 with ONE libale ABI for isis and usgscsm, see the required-variants rule 4), [[build-env]] (make-dist,
channel cleanup, glibc floor), [[nightly-regression]] (daily builds and tests),
[[docker-asp-build]] (linux-aarch64 packages on the Mac mini), [[asp-geoids]] (geoid
package), [[docs-writing]] (doc build), [[repo-sync]] (tags and pushes).

## Release checklist (from building_asp.rst)

1. Version: in BOTH `visionworkbench` and `StereoPipeline`, edit `src/CMakeLists.txt`,
  drop `-alpha` from `x.y.z-alpha`. Same version in both. Semver.
2. Docs: grep ALL docs for the old ASP and ISIS version numbers, including `.rst` files
  in the ASP repo base dir (not only `docs/`). NEWS.rst gets the release date on top.
  Bump the copyright year in `README.rst` and `docs/conf.py`. Build the doc
  (`cd docs && make html`, sphinx env), fix warnings. See [[docs-writing]].
3. Commit, then tag BOTH repos and push the tag to `origin` (fork) and `god` (upstream).
  `git -C <repo> tag <ver>`, `git -C <repo> push origin <ver>`, `git -C <repo> push god
  <ver>`. Retag only before the GitHub release exists (`git tag -d`, `push
  :refs/tags/<ver>` to both remotes). Each push needs Oleg's explicit go.
4. Conda packages: update the feedstocks (below) and build in dependency order, upload
  to the `nasa-ames-stereo-pipeline` channel.
5. Self-contained tarballs on all four platforms (Linux x86_64, Linux ARM64, macOS
  Intel, macOS ARM64): BinaryBuilder `build.py` then `make-dist.py` with
  `--python-env` pointing at the small `python_isis10` env (numpy, scipy, gdal at the
  asp_deps versions, gdal must match). In practice the nightly machinery produces these
  ([[nightly-regression]], [[build-env]]).
6. Test: StereoPipelineTest via `auto_build/launch_master.sh`. All four nightly
  children must pass on the release commit.
7. GitHub release on StereoPipeline with the tag. Notes link to the NEWS section.
  Upload the four tarballs with `gh release upload <ver> <file> -R
  NeoGeographyToolkit/StereoPipeline` (portable gh path per CLAUDE.md). Creating the
  release is public, needs Oleg's explicit go.
8. Zenodo: the release triggers the DOI. CREATE THE RELEASE ONCE PER TAG. Never delete
  and recreate it, never rename a daily build into the release (both give a wrong
  permanent DOI). Binaries can be replaced freely. When minted, find the DOI via
  https://zenodo.org/badge/latestdoi/714891, put it in the README.rst `target` field,
  bump the version in the image field above it, add it under the release in NEWS.rst,
  commit and push (a commit after the tag is fine, do not move the tag).
9. Announce on the ames-stereo-pipeline-support Google group with the NEWS link
  (draft only, Oleg sends).
10. Post-release: bump both `src/CMakeLists.txt` to the next `x.y.z-alpha`.

## The feedstocks (cloned on neon 2026-12-09 from GitHub)

All in `~/projects/<name>-feedstock`, remote `origin` =
`NeoGeographyToolkit/<name>-feedstock` (master), except csm (conda-forge's own, main).
usgscsm-feedstock also has remotes `conda-forge` and `oleg`. The copies on mac_arm were
clean and GitHub had everything they had, so GitHub is canonical, do not use mac_arm's.
Recipes are `recipe/meta.yaml` (conda-build). Versions as of 2026-12-09:

| Feedstock | Package / version / build | Source | Role |
|---|---|---|---|
| stereopipeline | stereo-pipeline 3.7.0 asp_9 | ASP git_rev 3d1953916 | THE ASP package. build.sh also builds PDAL, cgal_tools, MultiView (theia, voxblox, mve), geoid, libnabo, libpointmatcher, s2p inline |
| visionworkbench | visionworkbench 3.7.0 asp_9 | VW git_rev = version tag | Separate package since 2026-06, ASP pins it |
| isis | isis 10.0.0 asp_5 | oleg-alexandrov/ISIS3 fork | ISIS libs for ASP |
| ale | ale 1.2.0 asp_9 | oleg-alexandrov/ale fork | Pre-#726 libale ABI, see [[build-env]] ABI section |
| usgscsm | usgscsm 2.1.0 cassis_2 | oleg-alexandrov/usgscsm fork | CaSSIS umbrella branch |
| spiceql | spiceql 1.3.0 asp_5 | oleg-alexandrov/SpiceQL fork | conda-forge's spiceql crashes, ours is pinned |
| cgal_tools | 1.0.0 asp_3 | NGT/cgal_tools | Prebuilt only on aarch64 and osx-64 |
| theia | 0.7.0 asp_3 | NGT/TheiaSfM | Same, MultiView breakup |
| voxblox | 0.1.0 asp_3 | NGT/voxblox + minkindr | Same |
| texrecon | 0.1.0 asp_3 | NGT mve, mapmap_cpu, rayint, mvs-texturing | Same |
| geoid | geoid asp3.7.0 (2) | geoids.tgz from release geoid2.0 | Standalone, see [[asp-geoids]] |
| s2p | asp3.5.0 (1) | NGT/s2p | Behind (asp3.5.0), ASP builds s2p/mgm inline for now. To revive |
| libnabo | asp3.5.0 (1) | NGT/libnabo | Behind (asp3.5.0), built inline by ASP for now. To revive |
| libpointmatcher | asp3.5.0 (1) | NGT/libpointmatcher | Behind (asp3.5.0), built inline by ASP for now. To revive |
| multiview | asp_3.6.0_alpha (0) | NGT/MultiView | Behind, replaced by the theia/voxblox/texrecon split |
| csm | csm 3.1.0 (1) | conda-forge | Reference only, ASP pins csm >=3.0.3,<3.0.4 |

The conda-forge VW feedstock (`conda-forge/visionworkbench-feedstock`, rattler
`recipe.yaml`) is a separate thing. Its point-release procedure:
`~/projects/vw_conda_release.sh`.

## Feedstock conventions

- Build string `asp_N_{{ target_platform }}`. Bump N for every re-spin, append-only,
  never reuse a number (the target_platform part stops cross-arch cache collisions).
- ASP's meta.yaml pins our packages with `=<ver>=asp*` so conda never swaps in the
  conda-forge build. Pin gdal/libgdal exactly (a loose pin lets the build env pick a
  newer gdal whose run_export then blocks install into asp_deps).
- Build order: spiceql, ale, usgscsm, isis, VW, breakup packages (cgal_tools, theia,
  voxblox, texrecon), ASP. After each: upload, reinstall from the channel, `conda list |
  grep asp` to verify our build landed.
- Build: `conda build -c nasa-ames-stereo-pipeline -c usgs-astrogeology -c conda-forge
  <feedstock>` from a `tools` env (conda-build, anaconda-client), channel_priority
  flexible. Linux: check max GLIBC <= 2.17 with objdump before upload ([[build-env]]
  glibc floor). linux-aarch64 builds go through Docker on mac_arm ([[docker-asp-build]]).
- Upload with `anaconda upload` from a host that has the channel token, then prune old
  `asp_N` builds with `~/bin/wipe_old_asp_conda.sh` (dry run first).
- Feedstock commits and pushes follow the normal rules: Oleg's explicit go per push.

## At release time, edit these in the feedstocks

- stereopipeline: `version`, `git_rev` to the release tag, reset or bump `number` and
  `string`, the `visionworkbench =<ver>=asp*` pin, and every other `=asp*` pin to what is
  on the channel.
- visionworkbench: `version` (git_rev follows it, so the tag must be on god first).
- geoid, isis, ale, usgscsm, spiceql only if their source moved since the last spin.

## POLICY (TOP PRIORITY): solve the full unified dep set BEFORE building any package

The recurring failure, every past round: build 11 of 12 packages, conda install them,
build the 12th, and the solve fails on some dependency. Then rebuild several, chase
pins across recipes, repeat. Dependency hell. The fix is to settle the whole set first.
1. Pick the ISIS dev base first. A specific ISIS dev commit (or dev label build
  `YYYY.MM.DD`) is the core. Its environment.yml / recipe pins are the starting set.
2. Grow the UNION on top of it, on paper and in a dry solve, before building anything:
  ISIS deps + ALL our packages' deps (ale, usgscsm, spiceql, isis, VW, ASP, theia,
  MultiView remainder, voxblox, texrecon, cgal_tools, PDAL, libnabo, libpointmatcher, s2p,
  geoid, opencv nonfree), with the required variants below (ceres SuiteSparse+LAPACK,
  opencv nonfree). Packages we rebuild ourselves (isis, ale, usgscsm, spiceql, opencv)
  are built WITHIN those same constraints, never pulling a pin away from the set.
3. Write the resolved set down as ONE shared pin list (exact version + build where it
  matters) and use it in every recipe and in asp_deps. Prove it by solving the full env
  `conda create --dry-run` on all 4 platforms with conda-forge stand-ins for our
  packages, and only then build, in dependency order.
4. Any pin change mid-round means re-solving the whole set before the next build.
Heaviest dep sources to inspect, in order: ISIS, then MultiView and theia (ceres, opencv,
protobuf, rocksdb, vlfeat, flann, glog/gflags, rapidjson, tbb, suitesparse, plus vendored
akaze and other in-tree libs, check for vendored cereal etc.), then PCL/PDAL, then s2p
(fftw, easy). The old multiview-feedstock pins are years stale (boost 1.78, opencv 4.7,
protobuf 3.21, pcl 1.13, qt5), do not reuse them. Homework to do once the ISIS dev base
is chosen: read MultiView's and theia's CMake find_package lists and vendored dirs and
fold them into the union.

## RULE: required dep variants (check on all 4 platforms, every release and env update)

1. ceres-solver with BOTH sparse and dense solvers. Sparse = SuiteSparse (CHOLMOD),
  dense = LAPACK. ASP uses SPARSE_SCHUR (bundle_adjust, jitter_solve, sfs, pc_align) and
  DENSE_SCHUR, Theia needs SuiteSparse. conda-forge `cpulgpl*`/`gpulgpl*` builds have NO
  suitesparse, and the solver silently picks them when ISIS's `suitesparse <7.7.0` pin
  collides with newer ceres. Pin the exact 2.2.0 `_2` hash (suitesparse 5.10.1, LAPACK)
  in ASP, theia, and any recipe or env linking ceres: osx-arm64 h036b7f2_2, osx-64
  haa0d064_2, linux-64 h30ec75d_2, linux-aarch64 hae81a69_2 (rechecked on conda-forge
  2026-12-10). If ISIS ever lifts the suitesparse pin, the `_5` builds (suitesparse
  7.8.3) are the next candidates. Verify in the installed env:
  `include/ceres/internal/config.h` must NOT define `CERES_NO_SUITESPARSE` or
  `CERES_NO_LAPACK`.
2. OpenCV with contrib AND nonfree. VW interest point method 3 and rig_calibrator's
  Detector use `cv::xfeatures2d::SURF`, which needs `OPENCV_ENABLE_NONFREE=ON`. SIFT is in
  core features2d since 4.4, ORB is free, so only SURF needs this. conda-forge opencv
  builds contrib but NEVER sets nonfree and has no variant for it (checked 2026-12-10,
  the 4.12.0 qt6 _612 build in neon asp_deps prints "This algorithm is patented and is
  excluded in this configuration"). So we ship our own: an opencv-feedstock (fork of
  conda-forge's at its 4.12.0 commit) adding `-DOPENCV_ENABLE_NONFREE=ON`, same version
  as ISIS uses (4.12.0), build string `asp_N`, uploaded as libopencv + opencv +
  py-opencv. Pin `libopencv 4.12.0 *asp*` in VW, ASP, isis, theia, and in asp_deps (the
  tarballs ship asp_deps's opencv). Verify: `grep OPENCV_ENABLE_NONFREE
  include/opencv4/opencv2/opencv_modules.hpp` shows a define, not `#undef`, and
  `python -c "import cv2; cv2.xfeatures2d.SURF_create()"` succeeds.
3. Compatible with the latest ISIS dev conda package
  (`conda search -c usgs-astrogeology/label/dev isis --info`, weekly `YYYY.MM.DD`
  builds), even though we ship our own isis, ale, usgscsm built from their latest
  upstream. Match its pins for gdal, proj, boost, qt6, protobuf, python, opencv,
  suitesparse, pcl, geos, embree, hdf5, bullet, gsl. Diff its deps against asp_deps
  before every release. As of 2026-12-10 asp_deps matches dev label 2026.11.22 on all of
  these. The gaps are ours: ISIS dev requires ale >=2,<3 since ISIS3 cf1f85fd4
  (2026-12-02, PR 6190), ale 2.0.0 released 2026-11-12, while we ship ale 1.2.0 with the
  pre-726 ABI, and spiceql 1.9.0 upstream vs our pinned 1.3.0. ISIS3 is cloned on neon
  at ~/projects/ISIS3 (blobless, origin DOI-USGS, plus oleg).
4. ONE libale ABI for isis AND usgscsm (and anything else linking libale). Both link
  `libale` at run time, but each inlines `ale::Orientations` and friends from the ale
  HEADERS it was compiled against. Built against different ale builds, the env works
  for one and corrupts the heap for the other. As of 2026-12-10 the shipped osx-arm64
  set is split: isis 10.0.0 asp_4 needs ale asp_9 (pre-#726), usgscsm 2.1.0
  asp_jul17 (built on `ale 1.2.0 cassis*`) needs the post-#726 one (asp_8). asp_8
  breaks spiceinit/campt, asp_9 aborts every CSM frame camera load ("pointer being
  freed was not allocated" in `ale::Orientations::~Orientations`). So build ale FIRST,
  then rebuild usgscsm AND isis against that exact ale build, pin it exactly
  (`ale 1.2.0 asp_N`, never a loose `ale 1.2.0`) in both recipes, and never mix in a
  `cassis*` or older ale/usgscsm. Verify on an M5 Mac (neon, where the corruption
  traps) under Guard Malloc, BOTH sides:
  `DYLD_INSERT_LIBRARIES=/usr/lib/libgmalloc.dylib spiceinit from=<cube>` and
  `DYLD_INSERT_LIBRARIES=/usr/lib/libgmalloc.dylib cam_test --session1 csm --session2 csm`
  on a frame ISD (e.g. the ale test ISD for AS15-M-1450). Both rc 0. Older Macs and
  Linux hide the corruption, so passing tests there proves nothing. Detail:
  [[asp-deps-tarball]] pre-ship check, [[build-env]] ABI section.

## RULE: audit every tag, version, and build number before ANY release

Before any release (or any conda re-spin meant to ship), go through EVERY feedstock and
check each `version`, `git_rev`/tag/url+sha256, `number`, `string`, and every `=<ver>=asp*`
pin in the ASP and VW recipes. They need updating as a rule, they are never right by
default. Cross-check the recipes against what is actually on the channel (recipes drift
ahead of the channel when a spin is prepared but never built, and pins drift behind).
Query per platform:
`conda search -c nasa-ames-stereo-pipeline --override-channels --platform <plat> <pkg>`
for linux-64, linux-aarch64, osx-64, osx-arm64.

## RULE: keep the feedstocks moving between releases

Do not let the feedstocks fall far behind the source repos between releases. Bring them
forward a little now and then (git_rev to a recent tested commit, pins to what is on the
channel, refresh the ones that are behind), so release time is an update, not an
archaeology dig. Final values still get set at release time per the rule above.

## Prior notes from past env updates and releases (reread, but some is old)

Past rounds left many per-project logs in `~/projects/` (projects repo). Skim the
relevant ones at the start of the next release or env update. They hold the real
history and failure modes, but parts are outdated (old build numbers, old
platforms, plans that changed), so verify any fact against the current recipes and
channel before acting on it. Fold whatever is still true into this skill.
- June 2026 env update, per platform: `env_update_06_2026_mac_arm.sh`,
  `env_update_06_2026_mac_intel.sh`, `env_update_06_2026_linux_intel.sh`,
  `env_update_06_2026_linux_arm.sh`, and the cross-platform
  `env_update_06_2026_coordination.sh` (cross-arch cache policy).
- Older plans: `env_update_plan.sh`, `env_update_plan_linux.sh`,
  `env_update_plan_mac_intel.sh`.
- glibc floor: `conda_stdlib_glibc_fix.sh`, `asp_glibc_floor_notes.sh`.
- Deps tarballs and envs: `asp_deps_repack_2026_10_22_notes.sh`, `make_asp_deps_env.sh`,
  `install_asp_notes.sh`, `cross_compile_linux.sh`.
- VW conda-forge point releases: `vw_conda_release.sh`. Cloud nightly plan:
  `cloud_nightly_release_plan.sh`.

## mac_arm is the conda package build box (release plan)

Build the release conda packages on mac_arm (home Mac mini, reached from neon as `ssh
mac_arm` via pfx), NOT on neon. neon is a gov Mac without admin rights, mac_arm has
full control (Docker Desktop, installs, signing). mac_arm is no longer a daily work box,
but it stays as part of the release system. From that one machine all four targets are
built: osx-arm64 natively, osx-64 with `CONDA_SUBDIR=osx-64` under Rosetta,
linux-aarch64 natively in the Docker container `asp_arm`, and linux-64 in Docker too
(or on l1). Detail: [[docker-asp-build]]. What to keep in mind:
- Docker Desktop must be started by Oleg in the GUI and signed in. Automation cannot
  start it (`open -a Docker` silently does nothing before the sign-in). If `docker info`
  shows no Server Version, ask Oleg. Daemon was down on 2026-12-09.
- Give the Docker VM 16+ GB RAM before ISIS or ASP builds (it came up with 7.65 GB).
- Cross-arch pkgs cache collision (broke the Mac Intel nightly, June 2026): set
  `CONDA_PKGS_DIRS=/tmp/pkgs_<arch>` for every build, install, and conda-pack, never
  bind-mount the host conda or its cache into Docker, and check one lib per package in
  the PACKED tarball with `file`/`lipo`, not just the env.
- The container bind-mounts `~/projects` at `/projects`, so never run a recursive delete
  inside it. Build output goes to `/projects/asp_conda_channel` (disposable, recreated
  per build, absent on all boxes as of 2026-12-09). Upload with `anaconda upload` from
  the mac_arm host, not from inside the container.
- The feedstocks live at `~/projects/*-feedstock` on mac_arm too. Pull them from GitHub
  before building there.

## PLAN (not now): split the inline builds out of the ASP feedstock

The stereopipeline-feedstock `build.sh` builds too much inline: PDAL, cgal_tools,
MultiView (theia, voxblox, mve), geoid, libnabo, libpointmatcher, s2p/mgm. Not redoing it
now. The inline build was a hack from before we had bot help, and it goes away
entirely: ALL of these come out of build.sh, nothing gets built inline anymore, and each
returns to its own small feedstock, one package each, which ASP then lists as `=asp*` host deps (as already done
for VW, isis, ale, usgscsm, spiceql, and the breakup packages on aarch64 and osx-64).
Take theia OUT of MultiView for good (its own feedstock, as it already is on aarch64 and
osx-64), so MultiView is slimmed to the rest (voxblox, mve, rig tools). Whether other
MultiView parts get their own feedstocks is undecided. MultiView is our biggest source
of deps after ISIS, so each piece split out must fit the unified pin set (POLICY above).
The hard constraint: every small package must be built against the SAME dep versions as
ASP and ISIS (gdal, proj, boost, eigen, pcl, opencv, ceres, compilers, sysroot), or the
solve conflicts or ABIs mismatch. Keep one shared pin list in sync across the recipes
and solve the full ASP env with all of them before uploading any. Also apply the glibc
floor setup below to each new recipe.

## glibc floor (this bit us badly, check on EVERY Linux package and tarball)

History: the June 2026 respin of our ale/usgscsm/isis/spiceql dropped `{{ stdlib('c') }}`
(it expanded to a bogus `c_osx-arm64` locally), so Linux libs were built against the
host sysroot and needed GLIBC 2.29 to 2.34. The 3.8.0-alpha tarball then failed to load
on HECC (glibc 2.28, David Shean, "Latest build broken on HEC", June 2026), and the 3.7.0
tarball failed for Maud Bernat and Ben Purinton (`GLIBC_2.29 not found`). Worse, the
conda packages carried no `__glibc` constraint, so conda installed them on hosts where
they could not load. The same mistake left our isis on macOS minos 15.0.
- Every recipe keeps `{{ stdlib('c') }}` in build requirements AND defines in
  `recipe/conda_build_config.yaml`: `c_stdlib: sysroot` (linux) /
  `macosx_deployment_target` (osx), `c_stdlib_version: "2.17"` (linux) / `"11.0"` (osx).
  Pass `$CC`/`$CXX` to cmake, never a system gcc.
- Before every upload: `objdump -T <lib> | grep -oE 'GLIBC_2\.[0-9]+' | sort -uV | tail
  -1` must be <= 2.17, and on Mac `otool -l` minos must be 11.0, not the SDK version.
- Tarball: package with the env solved under `CONDA_OVERRIDE_GLIBC=2.17`. The only honest
  test is running the tarball in a glibc-2.17 (centos7) container, since objdump
  over-reads dead files (see [[build-env]] glibc floor section for the stray glib 2.72).
- Below 2.17 there is no fix (Monica's INGV node is glibc 2.12, Oct 2026). Point such
  users at an Apptainer/Singularity container or a newer node.

## Conda quirk: a package installs fine but a lib is missing at run time

Conda only installs what the package's `run` deps (written or picked up via run_exports)
declare. It never checks the shared libs the binaries actually link. So a missing run
dep gives a clean install and then `error while loading shared libraries` at run time.
Seen with our isis 10.0.0 asp_4 on pfe (env `isis10asp`, found 2026-10-29, cause traced
2026-12-09): `ldd libisis.so` shows `libLinearMath-float64`, `libBulletCollision-float64`,
`libBulletDynamics-float64` (bullet 3.25) and `libgsl.so.25` (gsl 2.6) not found. The
USGS isis env `isis10` on the same box has them.
- Cause: our isis recipe has bullet and gsl in `host` but trims `run` to a short list,
  trusting run_exports to fill in the rest. conda-forge `bullet` is a metapackage
  (bullet-cpp + pybullet) with no run_exports, and gsl 2.6 adds none either, so neither
  reached the run deps. The USGS isis recipe lists them (and libboost, proj, kakadu,
  nlohmann_json, inja, plio, ...) explicitly in `run`, so it works. Not a conda bug, our
  recipe's gap.
- History: the original isis recipe (Dec 2025) had the full ISIS run list, bullet and gsl
  included. A June 2026 bot rewrite (isis-feedstock a270ebb, isis asp_0) moved the list
  into `host` and trimmed `run`, trusting run_exports. Every spin since inherited it.
  Lesson: never trim `run` to lean on run_exports for a package that links many libs.
- Fixed in the recipe 2026-12-09 (not built yet, goes into the unbuilt asp_5): `run` now
  mirrors `host` (bullet, bullet-cpp, gsl, libboost, proj stack, ...) with our `=asp*`
  pins, plus a linux test that fails if `ldd libisis.so` shows any `not found`.
- Why nobody using conda ASP noticed: the stereo-pipeline recipe itself lists bullet and
  gsl in run (added 2026-03-30, c0bf014, with the whole ISIS 10.x environment.yml list).
  So `conda install stereo-pipeline` brought them in and libisis found them. Only isis
  installed alone (pfe `isis10asp`) failed. An earlier cautious addition hid a later
  careless removal.
- Cleanup for next time (with the feedstock split): each package declares exactly the
  run deps its own binaries link, no relying on a neighbor to bring them in. Then prune
  from stereo-pipeline the deps it only carries because ISIS needs them (bullet, gsl,
  likely more), unless ASP code links them directly (check with ldd on the ASP libs).
- Check for EVERY package before upload: install it into a fresh env from the channel,
  then `ldd` (Mac: `otool -L`) its main libs and a few binaries, and require zero
  `not found`. Compare `conda search --info` deps with the upstream package's.

## Recipe vs channel, 2026-12-09 (latest asp build on the channel, all 4 platforms)

| Package | Recipe | Channel |
|---|---|---|
| stereo-pipeline 3.7.0 | asp_9 | asp_8 |
| visionworkbench 3.7.0 | asp_9 | asp_8 |
| isis 10.0.0 | asp_5 | asp_4 |
| spiceql 1.3.0 | asp_5 | asp_4 |
| ale 1.2.0 | asp_9 | asp_9 |
| usgscsm | 2.1.0 cassis_2 | 2.0.2 asp_6 and 2.1.0 cassis_2 |
| cgal_tools, theia, voxblox, texrecon | asp_3 | asp_1 (aarch64 asp_2) |
| geoid asp3.7.0 | 2 | 2 |

So the glibc-floor re-spin (asp_9 ASP/VW, asp_5 isis/spiceql, asp_3 breakup) was
prepared in the recipes but never built and uploaded. Linux-64 also carries stray
`cassis_N` builds of isis, ale, usgscsm from the CaSSIS work.

## Open issues carried forward (not releasing yet, settle before 3.8.0)

- ASP meta.yaml pins `usgscsm =2.0.2=asp*` (channel has 2.0.2 asp_6), but
  usgscsm-feedstock master builds 2.1.0 with build string `cassis_2`, which matches
  neither the version nor `asp*`. Decide which usgscsm ships (the JunoCam usgscsm PR 547
  and PROJ fix PR 548 land here too), then give it an `asp_N` build string and align
  the ASP pin.
- ASP meta.yaml git_rev is still 3d1953916 (June 2026, 3.7.0 era).
- The prepared-but-unbuilt re-spin above: build it or fold it into the 3.8.0 spin.
- libnabo, libpointmatcher, s2p, multiview feedstocks are behind (asp3.5.0 era). They
  are NOT reference-only. They come back as real packages under the direction below.
- Moving ASP git_rev forward is not a one-line edit. The last nightly-pass commit is
  fbb283cd1 (2026-12-09 daily build), but ASP master is 3.8.0-alpha and needs VW master,
  while the recipe builds VW 3.7.0 from its tag. Move ASP and VW together (VW git_rev
  to a commit, not the version tag, until 3.8.0 is tagged).
