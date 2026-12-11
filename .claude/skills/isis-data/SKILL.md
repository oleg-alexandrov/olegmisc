---
name: isis-data
description: ISIS mission data and SPICE kernels - the LRO NAC end-to-end ingest pipeline, CSM JSON via isd_generate, ODE search, illumination analysis, and fetching kernels with downloadIsisData or targeted rclone. Load only when working with ISIS mission cubes, spiceinit, or kernel downloads.
---

## Never run an ISIS app with no arguments (it pops a GUI)

Running any ISIS app bare (e.g. `spiceinit`, `campt`) with no arguments launches
its Qt GUI and hangs the session. To see parameters, use `<app> -h`, or read the
parameter XML at `$ISISROOT/bin/xml/<app>.xml`. Always pass real arguments (or
`-h`) to an ISIS app.

## ISIS Mission Data and Kernels

**LRO NAC end-to-end + generic ISIS kernel fetch: `~/projects/lronac_processing.sh`.**
Full ingest pipeline (lronac2isis → spiceinit → lronaccal → lronacecho), CSM JSON
via isd_generate, ODE search, illumination/azimuth analysis, and failure modes
(missing CK, ALE driver crash, sub-solar lon vs ground azimuth).

### Pleiades ISIS & rclone Environment
On Pleiades (pfe), the ISIS environment containing both `rclone` and `downloadIsisData` is `isis10`:
```bash
export ISISROOT=/swbuild/oalexan1/miniconda3/envs/isis10
export ISISDATA=/nobackupnfs1/oalexan1/projects/isis3data
export ALESPICEROOT=$ISISDATA
export PATH=$ISISROOT/bin:$PATH
```
**`conda activate isis10`/`isis10asp` does NOT set `ISISROOT`/`ISISDATA` in a non-interactive ssh - they come back EMPTY. You MUST `export` them manually (as above) every session. This keeps getting rediscovered (2026-10-29).** TGO/CaSSIS SPICE kernels ARE present on pfe at `$ISISDATA/tgo/kernels/{ck,fk,ik,lsk,mk,pck,sclk,spk}` - do NOT look under `/nobackupp19` or `/swbuild` (the tree is only on `/nobackupnfs1`). ALE auto-discovers the ESA `em16_cassis.tm` metakernel from `ALESPICEROOT`, so no hand-built per-orbit metakernel is needed.

The USGS rclone configuration is at `$ISISROOT/etc/isis/rclone.conf` (with remotes `lro:`, `mro:`, `base:`, etc.).

### Targeted Kernel Fetch Recipe
Reconstructed CK pointing files are ~1.5 GB each so are fetched on demand. When observations are more recent than the local archive:
1. Update the database index files first (without these, `spiceinit` reports "No Camera Kernels found"):
   ```bash
   rclone copy -P --config=$ISISROOT/etc/isis/rclone.conf \
     lro:kernels/ck/ $ISISDATA/lro/kernels/ck/ --include="*.db" --no-traverse
   rclone copy -P --config=$ISISROOT/etc/isis/rclone.conf \
     lro:kernels/spk/ $ISISDATA/lro/kernels/spk/ --include="*.db" --no-traverse
   ```
2. Pull the specific observation month's CK, SPK, or SCLK files with `--no-traverse`:
   ```bash
   rclone copy -P --config=$ISISROOT/etc/isis/rclone.conf \
     lro:kernels/ck/ $ISISDATA/lro/kernels/ck/ \
     --include="moc42r_YYYYDDD_YYYYDDD_v01.bc" --no-traverse -P
   ```
Always pass `--no-traverse` when targeting specific files from the USGS S3 bucket to avoid slow directory listings over thousands of objects.

## SpiceQL env for ale / isd_generate (scattered, consolidate into its own skill)

- SpiceQL reads its config from `$CONDA_PREFIX/etc/SpiceQL/db`. A shell whose
  CONDA_PREFIX is the miniconda base (not the env) gives `Config Directory
  .../miniconda3/etc/SpiceQL/db Not Found` inside `pyspiceql.utcToEt`, and `ale.loads`
  swallows it into the useless `No viable Driver for Label`. Always export
  `CONDA_PREFIX=$E` with the env's PATH (hit 2026-12-10 on Apollo Metric).
- To see the real error behind `No viable Driver`, call the driver directly:
  `with D(cube, props={"kernels": k}) as d: d.frame_chain` (or the property that
  fails). `to_isd` converts property errors to None, so the crash surfaces later as
  `'NoneType' object has no attribute 'last_time_dependent_frame_between'`.
- The local index search (`isd_generate` without `-k`/`-w`) returns nothing: see
  [[build-env]]. Use `-k <cube>` or `generate_kernels_from_cube`.
- Kernels with no rclone (neon): the ISIS data bucket is public over https, list with
  `curl "https://asc-isisdata.s3.us-west-2.amazonaws.com/?list-type=2&prefix=usgs_data/<mission>/kernels/"`
  and fetch each Key with curl into `$ISISDATA/<mission>/...`.

## NEVER hand-build a local metakernel to make isd_generate / ALE run (CRITICAL)

Reaching to write your own local metakernel (`.tm`) so that `isd_generate` or
`ale.loads` will produce an ISD is almost always CHEATING. It is the SPICE analog
of the symlink hack. It papers over a real defect and makes a broken path look like
it works. The Cassini cheat was exactly this: a hand-authored `.tm` masked a
NaifSpice driver that had never run end to end (2026-08-30 notes). When you catch
yourself about to assemble a kernel list into a `.tm`, STOP and name the real reason
`isd_generate` cannot find kernels, then fix THAT.

The honest ways to furnish kernels, in order of preference:
1. Web SpiceQL. If the mission has a non-empty `spiceql_mission` in
   `ale/base/__init__.py` `spiceql_mission_map`, use `spiceinit ... web=true` or
   `isd_generate -w`. No local kernels, no metakernel.
2. Local, from the cube's own spiceinit. Download the mission kernels into
   `$ISISDATA` (`downloadIsisData` or targeted rclone), run `spiceinit` normally so
   ISIS resolves the exact kernels from the kernel `.db` files, then let ALE read the
   cube's own resolved Kernels group with `ale.kernel_access.generate_kernels_from_cube(cube, expand=True)`
   and pass that via `props={"kernels": ...}`. This is reading spiceinit's honest
   resolution, NOT hand-picking, so it is fine.
3. An official mission metakernel that ships in the data area is fine to use. You did
   not author it.

Common real root causes when `isd_generate` fails with "No viable Driver" or cannot
find kernels, each with the honest fix, not a metakernel:
- The driver has an EMPTY `spiceql_mission` (seen for NEAR MSI, and the Voyager and
  OSIRIS-REx OCAMS drivers). SpiceQL web and local search cannot load it. Fix: add
  the `spiceql_mission`, or furnish via option 2 above.
- The mission CK/SPK/IK are simply not in `$ISISDATA` (seen for JUNO: only iak and
  tspk are on the isisdata rclone mirror; the rest is at NAIF). Fix: download them.
- The driver itself is broken. Fix the driver.

If a driver genuinely needs to stop depending on a hand-fed kernel list, the fix is
in the DRIVER (give it a `spiceql_mission`, or make it read the cube's attached
tables), never a `.tm` sitting in the work dir. Report the root cause to Oleg.
