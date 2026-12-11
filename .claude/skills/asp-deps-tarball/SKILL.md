---
name: asp-deps-tarball
description: >-
  The prebuilt asp_deps dependency tarballs (conda-pack of the asp_deps env plus
  python_isis10, one per platform, stored as BinaryBuilder GitHub releases) that
  the cloud nightlies and fresh dev boxes use - building, repacking, adding a
  plugin, the stale-lib/symbol-skew and baked-prefix traps, the pre-pack audit,
  the pre-ship checks (including the libale ABI check with Guard Malloc), the
  Linux glibc floor, and fixing an env born from a tarball. Load before building,
  repacking, checking or publishing a deps tarball, or when an env set up from
  one misbehaves.
---

Owns the asp_deps tarballs. Related: [[build-env]] (the conda packages that go into
the env, including the libale ABI rule for respinning `ale`), [[asp-dev-build]]
(setting up a dev box FROM a tarball), [[nightly-regression]] (the cloud CI that
consumes them), [[asp-release]] (release checklist, repack before a release),
[[machines-tools]] (per-box detail). Helper scripts live in this skill's `scripts/`.

## Pre-ship check: libale ABI vs ISIS (the asp_8 lesson, 2026-12-10)

- **The published osx-arm64 asp_deps tarball shipped `ale` asp_8** (found
  2026-12-10 on neon, which was set up from it). Check any env with `ls
  $E/conda-meta | grep ^ale-`. Fix an env: download
  `ale-1.2.0-asp_9_osx_arm64.conda` and `conda install -n asp_deps --offline <file>`
  (the solver refuses the plain spec). REPACK the tarball before a release (open as of 2026-12-10), but see the usgscsm bullet below: asp_9 alone breaks CSM. Why asp_8 is
  bad: [[build-env]] libale ABI section.
- **The corruption hides on older Macs and is random on an M5.** mac_arm (no MTE)
  runs spiceinit 10/10 with asp_8. neon (M5, macOS 26 memory tagging) traps
  (rc 133, no message) at random allocations 3-8 times in 10, at sites far from
  the cause (Qt strings, Pvl label writing). Guard Malloc makes it deterministic
  and names the culprit (`ale::Orientations` ctor from `SpiceRotation::LoadCache`):
  `DYLD_INSERT_LIBRARIES=/usr/lib/libgmalloc.dylib:<sigtrap-backtrace dylib>
  spiceinit ...`. This is the honest pre-release test for any libale respin.
- **asp_9 alone is NOT the fix: usgscsm is on the other ABI (found 2026-12-10).** The
  tarball's `usgscsm 2.1.0 asp_jul17_osx_arm64` (depends `ale 1.2.0 cassis*`, plugin
  `lib/csmplugins/libusgscsm.2.1.0.dylib` links `@rpath/libale.0.dylib`) was built
  against the post-#726 headers. With asp_9 every CSM frame camera load in ASP aborts
  ("pointer being freed was not allocated" in `ale::Orientations::~Orientations` from
  `UsgsAstroFrameSensorModel::constructStateFromIsd`). asp_8 fixes CSM and breaks ISIS,
  asp_9 the reverse. The release fix is ONE libale ABI for isis AND usgscsm: rebuild
  usgscsm against asp_9 (or isis against asp_8), then test BOTH under Guard Malloc:
  `spiceinit` and `cam_test --session1 csm --session2 csm` on a frame ISD.
  neon's env is in this split state (asp_9). Workaround for a CSM run only, labeled as
  such: `DYLD_LIBRARY_PATH=~/miniconda3/pkgs/ale-1.2.0-asp_8_osx_arm64/lib`.

## Nightly asp_deps Cloud Tarballs (CRITICAL - canonical location)

The Mac/Linux cloud nightlies build ASP against a prebuilt asp_deps tarball per
platform, stored as BinaryBuilder GitHub releases (conda-pack of the asp_deps
env, plus python_isis10):
- `asp_deps_mac_arm64_v4`, `asp_deps_mac_x64_v4` (x64 may be split p1/p2 for the
  2 GB limit), `asp_deps_linux_arm_v1`, and the linux-intel one.
CANONICAL per-platform worklogs (the recipe to build/repackage/upload these):
`~/projects/env_update_06_2026_{mac_arm,mac_intel,linux_arm,linux_intel}.sh`, plus
the repackaging plan `~/projects/mac_arm_deps_tarball.sh`. (A CaSSIS-capable-deps
sub-job lives in `~/projects/cassis_asp/asp_cassis_deps_plan.sh`; that is a
specific task, not the general recipe.)

- **The ACTUAL fetch/extract/relocate mechanics live in
  `StereoPipeline/.github/workflows`** (`build_test.sh`, `build_test_linux_arm.sh`,
  `save_mac_deps.sh`, `save_linux_deps.sh`) and MUST be respected: the tarball
  naming (`asp_deps_p1.tar.gz` [+p2], `python_isis10.tar.gz`), the tag synced in
  build_test.sh, `conda-unpack` on the runner, and the MAC-ARM-ONLY ad-hoc
  `codesign --force -s -` re-sign after conda-unpack (arm64 SIGKILLs binaries
  whose signature conda-unpack invalidated). Do not change the tarball format
  without updating those scripts.
- Stereo correlation plugins (mgm, mgm_multi, msmw, msmw2, libelas) live in the
  packed env's `plugins/stereo/<algo>/bin`. `plugins/` MUST be an honest real
  directory, NEVER a symlink to `lib/qt6/plugins` (see the Qt6-plugins rule
  above). Plugin binaries must be relocatable: on Mac their `LC_RPATH` is
  `@loader_path/../../../../lib/` (Linux uses `$ORIGIN/../../../../lib`), matching
  the existing mgm plugin, NOT an absolute build-time path.
- To ADD a plugin binary to an existing tarball (no full deps rebuild): NO
  version bump. Download the release asset, extract, drop in the platform-built
  relocatable binary, ensure `plugins/` is a real dir, re-tar, and re-upload to
  the SAME tag with `gh release upload <tag> --clobber`.
- **VERIFY the `lib/csmplugins` usgscsm symlinks resolve before publishing a deps
  tarball, and ship NO `*.bak*` libs.** conda-pack snapshots symlinks verbatim, so a
  usgscsm rebuild/respin that renames the real lib but does not regenerate the soname
  links bakes DANGLING links into the release. The lib's DT_SONAME is
  `libusgscsm.so.1` (Mac `libusgscsm.1.dylib`), so a broken `libusgscsm.so.1` link
  makes the runtime loader fail to find usgscsm at all. Correct chain:
  `libusgscsm.so -> libusgscsm.so.1 -> libusgscsm.so.2.1.0` (both links must resolve
  to the real file). Check the PUBLISHED asset, not just the live env, with
  `curl -sL <url> | tar tzv | grep csmplugins/libusgscsm`. Bit us 2026-07-16: the same
  usgscsm respin that caused the editable-ale `.pth` (see below) left the linux-intel
  tarball (`asp_deps_linux_v2`) with both links pointing at an absent `libusgscsm.so.2.0.1`
  plus two stray `libusgscsm.so.2.1.0.bak_*` copies. The mac/linux-arm tarballs were
  packed before the rename and stayed correct. Fix in place via the extract/re-tar/
  `--clobber` mechanic above: recreate the two links, delete the `.bak_*` files, no
  version bump.
- **`conda-pack` ships the conda-meta-RECORDED package files, NOT dev-overlay files
  make-installed over the prefix.** This is the #1 deps-tarball trap and it bit us hard
  2026-10-22. If you `make install` a dev-built ale/usgscsm/geoid OVER the conda package
  without updating conda-meta, the live env's bin+lib are the new consistent dev set, but
  conda-meta still records the OLD package. conda-pack follows conda-meta (it must, to
  rewrite baked prefixes for relocation), so it pulls the OLD cached binary and pairs it
  with your respun lib -> a bin<->lib SYMBOL SKEW in the tarball that the live env never
  shows. Scott's crash: shipped `usgscsm_cam_test` needed `getUsgsCsmModelFromJson` but the
  shipped `libusgscsm.so` only exported `getUsgsCsmModelFromJsonState` -> "undefined symbol"
  + a SIGSEGV in `ale::Orientations` during `constructStateFromIsd`. DIAGNOSE with
  `nm -D -u bin/usgscsm_cam_test | grep getUsgsCsm` vs `nm -D lib/csmplugins/libusgscsm.so.*
  | grep ' T '` - any undefined-in-bin symbol absent from the lib's exports is the skew.
  The CSM json is NOT the problem.
- **FIX a skew by making conda-meta + cache + prefix agree, then conda-pack.** Reinstall a
  real matched conda package (e.g. `usgscsm 2.1.0 cassis_0` + `ale 1.2.0 cassis_0`, which
  are built together and self-consistent). If the package exists only as an EXTRACTED pkgs
  cache dir with no archive, rebuild an installable `.tar.bz2` straight from it:
  `tar cjf name-version-buildstring.tar.bz2 -C ~/miniconda3/pkgs/<extracted-dir> .` then
  `conda install -p <env> --freeze-installed ./a.tar.bz2 ./b.tar.bz2` (explicit local files
  need no channel/index; `--freeze-installed` guarantees only those packages change - verify
  with a conda-meta file-list diff before/after).
- **Do it in a CLONE, never the live nightly env.** `conda create --clone asp_deps -n
  asp_deps_ship`, reinstall the matched packages there, conda-pack the clone. The result is
  the IDENTICAL tarball to packing the live env (conda-pack follows conda-meta either way),
  but the nightly env is never mutated and there is no restore step. Bonus: a clone can only
  contain conda-meta-tracked files, so it is inherently free of manual `.bak_*` overlay
  cruft. ALWAYS back up the full live env first anyway (`tar cf env.tar asp_deps`, ~6.5 GB).
- **`libarcher.so.bak` is a REAL `llvm-openmp` package file, not a stale backup** - it is
  recorded in conda-meta. A blanket `find -name '*.bak*' -delete` over-strips it and leaves
  the live env missing a package file. Only reject `.bak` files that are NOT in any
  conda-meta `files` list (those are the manual `.bak_pre_respin`/`.bak_preGeoT` overlays).
- **PUBLISH by `--clobber`, NEVER delete-then-create.** `gh release upload <tag> -R <repo>
  --clobber asp_deps_p1.tar.gz [asp_deps_p2.tar.gz] python_isis10.tar.gz` (gh =
  `~/*conda3/envs/gh/bin/gh`). A `gh release delete` + `gh release create` that fails between
  the two steps leaves the release GONE (burned 2026-10-22: a no-`set -e` script fell through
  a failed conda-pack into the delete and wiped the published release; recovered from a
  backup). WARNING: the production `save_linux_deps.sh`/`save_linux_arm_deps.sh`/
  `save_mac_deps.sh` still use delete-then-create - convert them to `--clobber` (create once
  if the tag is absent). Back up the CURRENT published assets before any clobber. If a repack
  changes the part count, fix the asset set: a new 2-part split must ADD `asp_deps_p2.tar.gz`;
  a shrink back to one part must DELETE a stale `asp_deps_p2.tar.gz` (else `cat
  asp_deps_p*.tar.gz` appends garbage). Consumer side: `build_test.sh` fetches p1 (required)
  + p2 (optional) then `cat asp_deps_p*.tar.gz | tar xzf -`.
- **VERIFY by fetch-back with the UPSTREAM tools, not just the local pack.** Download the
  PUBLISHED assets fresh, `cat asp_deps_p*.tar.gz | tar xzf -`, run `conda-unpack`, re-check
  the symbol skew, and then run the two UPSTREAM tools from the extracted tarball - a
  consumer's tools, NOT ASP's cam_test, since the whole point is proving the shipped deps
  stand alone:
  - `usgscsm_cam_test --model <CSM isd json>` (USGS CSM) under `LD_LIBRARY_PATH=ext/lib:
    ext/lib/csmplugins`; exit 0, no "symbol lookup error", no segfault.
  - `spiceinit from=<a COPY of an ISIS cub> web=false` (ISIS) with `ISISROOT=<extracted
    tarball>` and `ISISDATA=~/projects/isis3data`; exit 0, Source=ale, kernels resolve.
  Both exit 0 = the shipped deps are self-consistent for an external builder. A symbol
  lookup error or segfault = the tarball is messed up, do NOT ship. This is cheap insurance
  and MANDATORY after every deps re-pack/publish: conda-pack ships the conda-meta view, so a
  dev-overlay or stale cached `.conda` can skew the published tarball even when the live env
  is fine (Scott McMichael's crash). The matched Jul-13 cassis_0 build loads fine but logs a
  benign `constructModelFromISD ... key 'geotransform' not found` ERROR before loading the
  model-state (exit still 0) - cosmetic, does NOT appear on ASP's normal model-state load
  path. Repro fixture: `~/projects/ls_csm_bug/`.
- **conda-pack needs the PACKAGE CACHE, else it silently ships unrelocatable binaries.**
  It finds each package's cache through `extracted_package_dir` / `link.source` in
  `conda-meta/*.json`. An env born from a tarball (or with a cleaned pkgs dir) has these
  empty, so conda-pack prints "Conda-managed packages were found without entries in the
  package cache ... Uncached packages:" and packs EVERYTHING as unmanaged: text prefixes
  get a heuristic rewrite, binary prefixes none. The tarball then works only at the exact
  pack prefix. TREAT THAT WARNING AS FATAL. Bit us 2026-12-02: the 09-26
  `asp_deps_mac_arm64_v4` p1 carried `/Users/oalexan1/ale_tarball_refresh/osx-arm64/env`
  in 389 binaries (sqlite3 failed on libncurses, curl exit 77 on the CA path, fontconfig
  cached there). Fixed and republished from neon the same day. Recipe for a
  tarball-born env:
  1. Foreign prefix already baked in: `scripts/fix_conda_prefix.py <env> <old-prefix>`
     (null-padded binary replace, same as conda; prints changed Mach-O files to
     re-sign with `codesign --force -s -`). New prefix must not be longer than old.
  2. `conda list -p <env> --explicit --md5 > spec`, then
     `conda create -p <scratch> --file spec --download-only` fills `~/miniconda3/pkgs`.
     A package missing from its channel (404: `ale-1.2.0-asp_8_osx_arm64` is not on
     nasa-ames-stereo-pipeline) must be copied from a box's pkgs cache (mac_arm
     `~/anaconda3/pkgs`), md5 checked against the spec.
  3. Set `extracted_package_dir` and `link.source` in every `conda-meta/*.json` to
     `<pkgs>/<dist>` (back up conda-meta first). Pack: no "Uncached" warning.
  4. BEFORE packing, run `audit_env_overlays.py` (PRE-PACK rule below). A tarball-born
     env silently inherits the old pack's overlays, and a cache-aware pack DROPS them.
     Burned 2026-12-02: the first republish lost the usgscsm 2.1.0 overlay (conda-meta
     said 2.0.2, whose lib was absent), CI failed "Failed to find REQUIRED library
     USGSCSM", rolled back by asset rename. Matching HEADERS do NOT prove the same build:
     the second try installed `usgscsm-2.1.0-cassis_0` (headers identical) and CI failed
     again (groundToImage off ~2500 px). Three different `libusgscsm.2.1.0.dylib` builds
     exist (Jul 14 cassis_0, Jul 17 in the 09-26 tarball, Sep 3 in mac_arm's env). Fix
     that held: wrap the EXACT shipped overlay files in a local package (copy a real
     package dir, swap the file, update `info/paths.json` sha256/size and the
     `index.json` build string, `tar cjf` it), install with `--freeze-installed`. Now
     shipped: `usgscsm-2.1.0-asp_jul17_osx_arm64`.
     On Mac the auditor also lists re-signed binaries (size differs) and noarch
     `site-packages/` paths as missing: both are noise, read past them.
  5. Keep the tarball content stable: `--exclude "plugins/stereo/elas/*"` (Mac tarballs
     do not ship elas, the CI builds it).
- **VERIFY RELOCATION before any deps publish.** Unpack at a DIFFERENT, shorter prefix
  (the CI unpacks at `/Users/runner/miniconda3/envs/asp_deps`, 38 chars, so the packed
  prefix must be at least that long), run conda-unpack and codesign, RENAME the live env
  away so nothing resolves through it, `unset PROJ_DATA` (the shell may point at the live
  env), then `grep -rl <packed-prefix>` and `grep -rl <any old build prefix>` outside
  conda-meta must both be 0, and sqlite3, `curl -sI https://github.com`, gdalinfo,
  projinfo, python imports, `isd_generate --version` (env bin on PATH, it is
  `#!/usr/bin/env python`) and the stereo plugins must run, and `usgscsm_cam_test
  --model <csm json>` must load (a model state is in `~/projects/usgscsm/build/tests/`).
  Also COMPARE CONTENT, not just names, against the currently published asset: extract
  both raw (no conda-unpack) and run `scripts/compare_env_trees.py <old> <new>`. It
  md5-compares every file, sets aside files that differ only where a prefix or
  placeholder sits, and lists symlink and real content diffs. Real content diffs must
  be 0 or each explained. A name-only diff passed the cassis_0 build that broke CI.
  Known pre-existing (09-26 and now): libnabo/libpointmatcher/libegm2008 carry an
  absolute LC_RPATH `/Users/oalexan1/anaconda3/envs/asp_deps/lib` (mac_arm's env), and
  641 `lib/python3.13` files hold that path as text. These were hand-built and copied
  in, never conda packages, so neither conda-unpack nor fix_conda_prefix.py touches
  them (the prefix is not the packed one). It works ONLY because the lib also sits next
  to its users via `@rpath` / `@loader_path` entries: on any box without that dir the
  absolute entry is just a dead search path. It becomes a real bug the day a lib is
  found ONLY through it, or on mac_arm itself, where it silently resolves into the live
  env instead of the unpacked one (a relocation test on mac_arm proves nothing). Check
  on every deps tarball, every platform: `otool -l <lib> | grep -A2 LC_RPATH` (Linux:
  `patchelf --print-rpath`) on every non-conda lib, and grep for ANY home-dir prefix,
  not just the packed one. Honest fix: rebuild them as conda packages (the overlay rule
  below), or at minimum `install_name_tool -delete_rpath` the absolute entry and
  re-sign. Not yet done on any platform. The mac x64 tarball is unchecked for the
  baked-prefix defect.
  The `usgscsm-2.1.0-asp_jul17_osx_arm64` package exists ONLY in neon's
  `~/miniconda3/pkgs` (not on any channel). Never wipe that pkgs dir while it is the
  only copy: a repack needs it.
- **Then rerun the platform's cloud CI and wait for pass before dropping the backup asset.**
- **Publish with a rename-backup, not a delete.** Rename the current asset via
  `gh api -X PATCH repos/<o>/<r>/releases/assets/<id> -f name=backup_<date>_asp_deps.tar.gz`
  (CI fetches only exact names), then `gh release upload <tag> --clobber`. Rollback =
  delete the new asset, rename the backup back. No download needed for the backup.
- **conda-pack non-interactively: use `-p <PREFIX>`, not `-n <name>`.** A non-login
  shell has no `conda` on PATH, so `conda pack -n asp_deps` fails with "Failed to
  determine path to environment". Use `~/miniconda3/bin/conda-pack -p
  ~/miniconda3/envs/asp_deps -o asp_deps.tar.gz ...`. Always run the packer under
  `set -euo pipefail` with the upload GATED on the pack and tests passing, so a pack
  failure can never fall through to the publish step.
- **PRE-PACK GATE: run the overlay auditor so a dev overlay never ships silently.**
  `StereoPipeline/.github/workflows/audit_env_overlays.py <env-prefix>` compares every
  tracked file's on-disk size to conda-meta's `size_in_bytes` (relocation null-pads
  binaries, so a size mismatch = a real content overlay conda-pack will mis-ship). It
  is multi-claimant aware (a path owned by two pkgs passes if it matches EITHER), skips
  `*.pyc`/`__pycache__` and `etc/conda/test-files`, exits 0 on a clean env and 1 with a
  list on an overlaid one. Wired into `save_linux_deps.sh` before conda-pack. Do NOT
  compare to the package cache file (it is the pre-relocation placeholder copy, differs
  by size on every relocated binary = thousands of false positives). The 2026-10 live
  linux-intel env had FOUR overlay families it flagged: a non-conda ISIS build (514
  binaries, from `~/projects/ISIS3`, over conda `isis-asp_4` - violates the isis_2026
  "NEVER install ISIS into asp_deps" rule), the dev ale + usgscsm (cassis), and a
  dev `libegm2008.so` (geoid). An overlay in a clean clone is a package-metadata quirk
  (e.g. mysql-connector-c records sizes that mismatch even a fresh install), not ours -
  diff live-minus-clone to separate the two.
- **The honest fix for any such overlay: make it a real conda package (its own build
  string), install via conda, re-audit.** Do NOT keep the make-install overlay and
  "patch the tarball after conda-pack" - that is the per-env hack that silently rots.
  For CaSSIS, our custom builds are the `=cassis_N` build-string series on
  nasa-ames-stereo-pipeline (ale/usgscsm/isis), never touching the stable `=asp`
  packages. Pin the exact closure: the cassis build string carries a platform suffix
  (`cassis_0_linux_64`), so a spec is `ale=1.2.0=cassis_0*`. BEWARE closure skew: the
  newer `usgscsm cassis_2` needs `libsqlite >=3.53.3` and will NOT install into an env
  pinned to 3.53.2 - pick the cassis build that matches your env's closure (cassis_0
  did on linux-intel) or rebuild the whole deps env for the newer one.
- **The linux-intel asp_deps tarball is a CONCATENATED OVERLAY: many paths appear
  TWICE** (e.g. a 2026-06-09 base set and a later 2026-09-26 set of `share/geoids/*`,
  `libmysqlclient*`, GL/X11 headers). `tar x` is last-wins, so extraction yields the
  LAST copy (here the June set) and the earlier/newer listed copy is shadowed dead
  weight. So a member-NAME diff of a repack vs the original shows thousands of bogus
  "differences" (dup paths collapsed to one, plus explicit dir entries) - do NOT panic:
  compare the EXTRACTED TREE, not tar member lists. Re-taring ONCE collapses each path
  to one copy (leaner tarball) - GOOD, but **GOTCHA: a naive extract keeps the LAST copy,
  which here is the OLDER June set, so the newer Sep geoids are SHADOWED and a naive
  repack would re-ship the STALE data.** When patching a tarball, WATCH for such
  duplicate/overlay sets and deliberately KEEP THE LATEST, WIPE THE STALE: the newer copy
  is listed FIRST, so `tar --occurrence=1 -x share/geoids/<f>` pulls the latest and
  overwrite the extracted (stale) one before re-taring. Verify sizes/dates after. If the
  repack fits under ~1.9 GB it becomes a single `asp_deps_p1.tar.gz` - then DELETE the
  stale `asp_deps_p2.tar.gz` release asset, else `cat asp_deps_p*.tar.gz` appends garbage.
  (2026-10: fixed the geoids to the latest set for the linux-intel tarball. Audited the
  other three the same day - mac_arm64, mac_x64, linux_arm are CLEAN: symlinks resolve and
  the geoids are a single copy already at the latest Sep set. The overlay/stale-set/dangling
  weirdo was unique to the linux-intel tarball, so only it needed a repack.)
- Watch storage: each tarball is ~1-2 GB; extract in a scratch dir, wipe it after,
  and never leave stray conda-pack scratch or half-extracted envs around.

## Linux tarball glibc floor (do not let it creep)

The x86_64-Linux tarball's glibc floor is the MAX `GLIBC_x.y` symbol over ALL bundled
ELFs. 3.6.0 was 2.17 (ran everywhere), 3.7.0/3.8.0 regressed to 2.34 and users on
old-glibc HPCs got `/lib64/libm.so.6: version GLIBC_2.29 not found` (Maud, Ben).
- Culprits are conda-forge deps (glib) and OUR own package builds (spiceql, isis, ale,
  usgscsm) compiled on a newer toolchain. ASP's own code is 2.17 (built against the
  conda sysroot 2.17). As of 2026-10, spiceql asp_4 and the cassis ale/usgscsm are all
  GLIBC_2.14 (fine); the live regression was a DEAD duplicate glib 2.72 FILE shipped
  beside the good 2.88 (the active soname is 2.88 = 2.17, so the loaded lib was fine).
- FIX: solve the packaging env with `CONDA_OVERRIDE_GLIBC=2.17` so conda-forge deps come
  2.17-floor and no 2.34 glib file is present. Build OUR conda packages against
  `sysroot_linux-64=2.17`, else they silently raise the floor AND may not declare it
  (conda then installs them on a 2.17 host and they crash at runtime = Maud's libm error).
- objdump max-GLIBC-symbol OVER-ESTIMATES the floor (a dead 2.34 file reads as a 2.34
  floor though nothing loads it; pfe shows 2.34 yet runs on glibc 2.28). The ONLY honest
  acceptance test is RUNNING the tarball in a real glibc-2.17 (centos7) container. Add
  that as a CI gate so the floor cannot creep silently again.
- **The classic stray: make-dist bundling a SYSTEM lib beside our conda one.** Symptom:
  the tarball has BOTH `libglib-2.0.so.0.8800.1` (conda 2.88, the soname target, used)
  AND a dead `libglib-2.0.so.0.7200.4` (the Ubuntu build host's /usr/lib glib 2.72,
  floor 2.34, nothing links it). Root cause (fixed 2026-10-23, BinaryBuilder make-dist.py
  commit 55bd7bd0): the `LIB_SHIP_PREFIX` force-ship step added each soname from its
  ldd-RESOLVED path, and ldd resolves the glib family to /usr/lib on the build host. Fix:
  force-ship from the first `SEARCHPATH` hit (the conda env precedes the system dirs),
  not the ldd path. To confirm a stray is dead before stripping: `readelf -d` every
  shipped ELF for a NEEDED on the exact versioned name (0 = nothing links it), then hide
  it and run real tools (cam_test, stereo_gui) - they should still run. Pin WHERE a stray
  came from with `find / -name '<lib>.so.<ver>'` (the hit under /usr is the culprit).
Detail: `~/projects/asp_glibc_floor_notes.sh`.
