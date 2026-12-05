---
name: jitter-solve
description: >-
  Refine per-line CSM linescan poses with jitter_solve to remove jitter, twist, or a
  low-frequency bend, constrained to a reference DEM and/or GCP. Load when asked to run
  jitter_solve, solve for jitter, remove a linescan twist or wobble, or set
  num-lines-per-position/orientation, anchor points, or GCP for a linescan refine.
---

# jitter_solve: refining linescan per-line poses (jitter / twist)

**AFTER EVERY jitter_solve: LOAD [[sfs-post-bundle-eval]] and run its section 2a checks** (cam_test
pre vs post, the per-image MAX in `run-orientation_offsets.txt`, map-vs-map NCC) and eyeball the
max-lit for wild-jitter streaks BEFORE reporting the set as good. Free padding knots past the image
ends can swing km and drag the image ends. A ~100 m `--orientation-uncertainty` guards that, 20 m
fought legit center moves and stalled convergence (BCU, 2026-11-20). Also a lit-outside-footprint
check (jitter map lit where the bundle-cam map of the same image is empty = flung lines). Before
combining GCP, anchors and heights, read "Who holds the absolute FRAME" below.

`jitter_solve` resamples a CSM linescan's position and orientation samples and
optimizes them against tie points, a reference DEM (`--heights-from-dem`), anchor
points, and optionally GCP. Use it to remove jitter, a low-order twist, or a
residual bend AFTER the linescan is already well-initialized and aligned.

## ALWAYS the FULL image set, never an SfS subset

Run jitter_solve (and bundle_adjust before it) over EVERY image you can get for
the site, not a downselected cover. The solve needs a dense tie-point network -
the more overlapping frames, the more connections constrain each per-line pose,
and wide/coarse footprints are tie-point assets here even when they are poor for
SfS. The minimal-but-covering SUBSET is an SfS-only concept (the SfS photoclinometry
cost scales with images-per-tile, so it is thinned). The camera refine is the
opposite: feed it all. Example - at Mons Mouton we bundle+jitter the full ~1000-1200
image set, then run SfS on only a ~300-450 image azimuth-selected cover. The jitter
output cameras exist for all of them; SfS just indexes the subset it needs.

## Runtime range (educated, for a full-set GCP re-registration)

On ONE compute node (28-core bro_ele), a GCP-driven per-line re-registration of a
lunar-polar NAC set scales with image count times residual-block count (tri + GCP +
anchors). Measured/estimated reference points: ~1000 images at `MAX_NUM_TRI=80000`
(so 160k GCP + 160k anchors at ratio 2.0) finished in about 3.5 h; ~1200 images at
`MAX_NUM_TRI=120000` (240k/240k) is about 5 to 6 h. A few-hundred-image site is 2 to
4 h. An 8 h wall covers all of these (and bro_ele caps at 8 h anyway); move to a
larger-memory / more-core node rather than extending if it ever runs tight. ALWAYS
record each solve's actual elapsed time and peak memory (from the worker's
`/usr/bin/time` line or `qstat -x -f`) into the project notes - last time the overnight
logs were wiped and the timing had to be reconstructed. See [[pfe-nas]].

## VALIDATE the linescan first (do not skip)

Before jitter, run plain stereo with the linescan (no mapproject,
`--alignment-method affineepipolar`) and grid a DEM. If that DEM is horrible, the
linescan MODEL is bad: fix the initialization (refit from a good pinhole, then
pc_align the CAMERAS; see [[solve-intrinsics]] prereqs and [[dem-sanity-check]]),
do NOT jitter. A recognizable-but-tilted DEM is the right starting point; the tilt
is usually a rigid rotation pc_align removes, leaving a small residual for jitter.

## OBALoG vs SIFT: match detector for varying illumination

When generating match files to feed `jitter_solve` (via `bundle_adjust` or
`parallel_stereo --num-matches-from-disparity` on mapprojected images), use
`--ip-detect-method 0` (OBALoG), not SIFT (`1`), for planetary, shadow-dominated,
low-contrast, or cross-illumination scenes. Detail: the **bundle-adjust** skill (it owns
the OBALoG-vs-SIFT lesson and the ~8000-11000 vs 7-38 match counts).

## Knot count: two-view twist vs long linescan scaling

`--num-lines-per-position` and `--num-lines-per-orientation` set how densely the
pose is sampled. With `NL` total scan lines, `NL/K` gives about `K` knots.
Count NL from the camera json (`m_nLines`).

1. **Two-view panoramic / short strip (low-order twist)**:
   - FEW knots (3 positions, 3 orientations: `NL/3`) fit a low-order TWIST or tilt and
     CANNOT oscillate. Start minimal (K=3) and only add knots if a real high-frequency
     signal is present.
2. **Long linescan strips (OHRC, LRO NAC, CTX)**:
   - Strips have 50,000 to 100,000 lines. Nominal settings:
     `--num-lines-per-position 5000` to `15000` (~10-20 position knots) and
     `--num-lines-per-orientation 1000` to `4000` (~25-90 orientation knots).
3. **The orientation smearing trap (OHRC lesson)**:
   - In OHRC Pass 2, dropping `--num-lines-per-orientation` to `500` (~190 knots) caused
     severe high-frequency orientation instability on frame `20241207T1022596159`,
     creating an along-track streaked/smeared image.
   - **Rule**: Keep orientation knots at `1000` lines/knot or coarser unless high-frequency
     jitter is conclusively proven.
   - **Coupling with anchors**: `1000` (the finer, floor value) is safer to use when you
     ALSO deploy MANY anchor points (lightly weighted - see the anchor-balance section): the
     dense anchors damp the extra orientation freedom so it stabilizes instead of oscillating.
     Finer orientation + sparse anchors is the oscillation risk; finer orientation + many
     light anchors is fine. Still never go below 1000.

## Constraints and invocation

    jitter_solve                                       \
      --image-list run-image_list.txt                  \
      --camera-list run-camera_list.txt                \
      --clean-match-files-prefix ba/run                \
      --num-lines-per-position 5000                    \
      --num-lines-per-orientation 1000                 \
      --heights-from-dem ref_dem.tif                   \
      --heights-from-dem-uncertainty 10.0              \
      --anchor-dem ref_dem.tif                         \
      --anchor-dem-uncertainty 25.0                    \
      --num-anchor-points 5000                         \
      --num-anchor-points-extra-lines 500              \
      --camera-position-uncertainty "100 100"          \
      --max-initial-reprojection-error 25              \
      --mapproj-dem ref_dem.tif                        \
      --robust-threshold 2                             \
      --min-triangulation-angle 1e-10                  \
      --forced-triangulation-distance 100000           \
      --num-iterations 100 --num-passes 2              \
      -o out/run

### RECOMMENDED recipe for an SfS->LOLA re-registration (polar NAC, validated on the BCT / Mons Mouton sites)

Dense anchors + GCP (with a robust GCP threshold) + 2000-line orientation knots. This is the
PRODUCTION recipe. It reaches the sharp-and-tame result with existing knobs only: the real
lever that sharpened the DEM was the finer 2000-line (not 4000) orientation knots, and dense
un-pruned anchors + a robust GCP threshold tame the blow-ups that finer knots can open. NO
`--orientation-uncertainty` (see the note after the recipe):

    jitter_solve                                                 \
      --image-list run-image_list.txt                            \
      --camera-list run-camera_list.txt                          \
      run.gcp                                                     \
      --clean-match-files-prefix ba/run                          \
      --max-pairwise-matches 5000                                \
      --num-lines-per-position 15000                             \
      --num-lines-per-orientation 2000                           \
      --camera-position-uncertainty "20 20"                      \
      --heights-from-dem ref_dem.tif                             \
      --heights-from-dem-uncertainty 20                          \
      --anchor-dem ref_dem_padded.tif                            \
      --anchor-dem-uncertainty 20                                \
      --num-anchor-points 5000                                   \
      --num-anchor-points-extra-lines 2000                       \
      --mapproj-dem ref_dem.tif                                  \
      --max-num-tri-points 300000                                \
      --max-gcp-to-tri-points-ratio 2.0                          \
      --max-anchor-points-to-tri-points-ratio 4.0                \
      --gcp-robust-threshold 20                                  \
      --max-gcp-reproj-err 50                                    \
      --robust-threshold 2                                       \
      --min-triangulation-angle 1e-10                            \
      --forced-triangulation-distance 100000                     \
      --max-initial-reprojection-error 50                        \
      --num-iterations 50 --num-passes 1                         \
      -o out/run

**Optional `--orientation-uncertainty` (tested, NOT at scale).** A per-pose constraint (1 sigma
in meters, build 2026/10) that pins each variable orientation sample so its look rays do not
move more than ~sigma on the mean-terrain sphere. It caged the blow-ups on the BCT site and is
a cheap, off-by-default hedge. But within the shipped 430-image set the no-guard recipe above
matched or beat it, so it is left OUT of production and is unproven at scale. Reach for it only
if finer knots throw frames you cannot prune and dense anchors + gcp-robust do not hold them
(use a value similar to `--anchor-dem-uncertainty`). It also writes a per-camera
`-orientation_offsets.txt` (orientation change as ground meters) that is useful on any run.
UPDATE (BCU, 2026-12): at ~1000 images with fresh dense matches and NO guard, a few image ends
swung and FLUNG lines km away (sparse dotted streaks in the max-lit, missed by NCC tile scans;
the bundle-cam map of the same image had zero lit pixels there). Guard 100 on ALL images fixed
the flings but bent a few images (it fights legit rotation). Next try: guard ~300 on all.

## Who holds the absolute FRAME (read before mixing GCP, anchors, heights)

Verified in source (JitterSolvePoseConstraints.cc, 2026-12-04):
- `--heights-from-dem` is a FULL 3D xyz constraint (`weightedXyzError`, 3 residuals, weight
  1/uncertainty) to a FIXED DEM point found from the START cameras, with a Cauchy loss at
  `--heights-from-dem-robust-threshold` (default 0.1, on the weighted residual). So it holds
  the start frame HORIZONTALLY too, not only heights.
- Anchors also fix ground points from the START cameras, so they hold the start frame as well.
- GCP use a TrivialLoss (non-robust) unless `--gcp-robust-threshold` is set.
- With no GCP the solve stays in the start frame (BCU: no-GCP re-solve 0.05 px from the
  bundle max-lit, 2.2 m from the GCP-tied delivery). GCP set the frame, tie points set the
  internal consistency, they are separate levers.
- Rough balance when a GCP must MOVE the frame by d: each term pulls like count / sigma^2.
  E.g. 1M GCP at sigma 5 (40k) vs 1.2M heights at 20 (3k) vs 3M anchors at 50 (1.2k) closes
  ~90% of d. Heavy anchors (unc 20, ratio 3) leave more. Measure the result (image_align of the
  new max-lit vs a frame-true one), do not trust the estimate.
- GCP sigma ~ GSD (1 m) makes a GCP weigh like a tie point, so per-image errors in the GCP
  source get COPIED into the cams (ghosting comes back). Use sigma ~5 to set the frame only,
  tighten (2-3) only if the frame does not close. Guard against non-robust GCP outliers at
  build time (`dem2gcp --max-disp`, drop known-bad images).

**Building a GCP with dem2gcp: the cameras used to BUILD it must be consistent with the warped
DEM** (the cams that made that SfS DEM), else each pixel ray lands where the wrong cams think and
the GCP just freezes their frame. The cameras the SOLVE starts from are independent of that (the
GCP is raw-pixel to ground, valid for any cams). Recipe: shipped SfS DEM + the shipped jitter cams
that made it + SfS->LOLA disparity + raw-image matches, sigma 5, then solve from the bundle cams.

**SCALE the tri and anchor point counts with the site.** `--max-num-tri-points` and the
anchor budget (`--num-anchor-points` times `--max-anchor-points-to-tri-points-ratio`) must GROW
with image count and site extent. Too few and specific orientation knots land in the solver's
null space and blow up (a ~72 deg yaw swing throws the ground point tens of km), the solution is
GOOD but POORLY CONSTRAINED, not wrong. On a ~15 by 15 km, ~1000-image polar site, 300k tri at
anchor-ratio 4 (about 1.2M anchors) held it; a 120k-tri, ratio-2 setup left knots starved and
blowing up. Larger site means raise both. The fix is dense anchors, not the orientation guard.

**A SMALL, image-poor site needs the tri cap HELD HIGH, not cut.** The instinct to shrink
`--max-num-tri-points` for a small site is backwards: a 5 km, ~280-image polar site has a
SPARSE tie network already, so cutting the cap (e.g. 300000 -> 150000, done at sfs_south
2026-10) starves it further and a few orientation knots blow up (anchor residuals to 1e36 px).
Hold `--max-num-tri-points` at the 300000 default (or higher) regardless of how small the
site is. But note the deeper lesson: on such a site the SfS->LOLA error is usually a near-
UNIFORM few-meter shift that a rigid GCP `bundle_adjust` corrects exactly, with no structured
per-line field for jitter to recover. There, jitter has no upside and only the blow-up
downside, so a rigid bundle is the right tool and dropping jitter costs nothing. Jitter earns
its keep only on a DENSE-network site (~1000+ images) that ALSO carries a structured per-line
residual (e.g. the BCT/BCU ~2 m N-S gradient jitter beat the bundle on).

**DEGENERATE / unreasonably-moving poses = the signal to RAISE tri, gcp, AND anchor counts.**
If after a solve some cameras are degenerate (0 valid ground matches) or move unreasonably
(camera-center offsets or per-camera reprojection error far above the bulk), that is not a
reason to clamp harder, it is the symptom of a POORLY CONSTRAINED problem: too few control
points per pose. First lever is to raise `--max-num-tri-points` (and with it, via the ratios,
gcp and anchors), NOT to add the orientation guard. Confirmed at sfs_south 2026-10: re-running
the four sites at 300000 tri (up from the 150000 that blew to 1e36) with dense anchors + gcp and
NO `--orientation-uncertainty` TAMED it completely. The worst camera-center move was ~720 m
VERTICAL (the degenerate, ground-negligible line-of-sight direction); horizontal moves stayed
55-231 m, and the registered frames reached ~0.9-1.1 px median ground offset. So the earlier
catastrophe was tri-point STARVATION, period, not a missing guard.

**A handful of frames can stay degenerate even at high tri: the UNDER-ANCHORED far frame.** When
the solve is fed the FULL image set, some frames only clip the domain and image terrain tens of
km away, so (a) they carry few tie points and (b) their anchor rays all miss the padded anchor DEM
and they get ZERO anchors (confirmed: `Num anchor points per image: 0` for those frames). With
neither ties nor anchors, that pose is a near-free body and stays degenerate (though bounded, not
exploding, once tri is high). These frames are EXPECTED and harmless to the deliverable if they are
outside the SfS subset, but to fix them: grow the `--anchor-dem` well beyond +4 km (10-40 km, a
regional LOLA covering the actual union of footprints) so they get anchored, OR drop them from the
set. A per-image anchor count of 0 in the log is the direct tell.

### Flag differences vs bundle_adjust
- **NO `--datum`**: `jitter_solve` reads datum directly from CSM cameras.
- **NO `--remove-outliers-params`**: The outlier lever in `jitter_solve` is
  `--max-initial-reprojection-error` (default 20, relax to 25-50 when initial poses differ).
- **Quote `--camera-position-uncertainty "100 100"`**: Two numbers must be quoted as one
  string argument, or space-separated tokens get misparsed as positional images.

## Two-pass jitter refinement workflow

When refining a multi-camera linescan network (such as OHRC co-registering to LRO NAC):
1. **Pass 1**: Run `jitter_solve` starting from bundle-adjusted cameras with coarse orientation
   (`--num-lines-per-orientation 1000`) and soft position clamp (`--camera-position-uncertainty "100 100"`).
2. **Pass 2**: Warm-start from Pass 1 cameras, tighten position clamp
   (`--camera-position-uncertainty "50 50"` to clamp position and let orientation do fine work),
   and **reuse original clean match files from the bundle adjustment** (`--clean-match-files-prefix ba/run`),
   because `jitter_solve` does not write out clean match files.

## Ground evaluation: ALWAYS pass `--mapproj-dem`

- **The `--mapproj-dem` requirement**: You MUST pass `--mapproj-dem <ref_dem.tif>` so
  `jitter_solve` generates `run-mapproj_match_offset_stats.txt` (the ground registration
  metric in meters). If omitted, this critical ground verification stat is absent.
- **Judge jitter on the ground, NEVER by reprojection error or anchor movement**:
  - Reprojection error can barely budge (e.g. 1.24 px to 1.10 px) while ground craterlets
    visibly sharpen from doubled features into crisp single rims.
  - Camera centers moving up to ~1 km along the line of sight is a degenerate direction that
    has negligible ground effect from a 100 km orbit.
  - Anchor movement in `anchor_points.csv` measures straying from initial ray intersections,
    not ground error; anchors exist to stop pose oscillation.
  - Evaluate success by:
    1. Ground offset stats (`run-mapproj_match_offset_stats.txt`, e.g. medians dropping from 0.82 to 0.61 px).
    2. Visual inspection of max-lit mosaics or hillshade overlays ([[visual-inspection]]).
    3. Mapprojected correlation dh/dv against the reference DEM ([[dem-comparison]]).

## Anchor points vs triangulated points balance

- **Set anchor STRENGTH via `--anchor-dem-uncertainty` (meters on the ground), NOT
  `--anchor-weight`**: the weight form is DEPRECATED and slated for removal (raw pixel
  weight, not GSD-adjusted); the docs/`--help` both steer to the uncertainty. As of build
  2026/10 the uncertainty is genuinely in ground meters: jitter_solve converts it to a
  per-image pixel sigma by dividing by the median GSD at the anchor points on the anchor
  DEM. Before that fix the meters value was applied directly as a pixel weight, so on a
  6 m/pixel CTX image a 10 m
  uncertainty was really ~10 px, not ~1.7 px (a ~6x error). The `w == 1/w` equivalence no
  longer holds. LARGER uncertainty = LOOSER = lighter anchors. To deploy MANY anchors that
  stabilize pose WITHOUT freezing the solve to the DEM, use a large uncertainty (~50-150 m),
  not a tight one.
- **`--num-anchor-points` is PER IMAGE** (not a global total): e.g. `--num-anchor-points 5000`
  makes ~5000 per image, distributed; `--num-anchor-points-per-tile` and
  `--num-anchor-points-extra-lines` are the other count levers. Over-provision and let
  `--max-anchor-points-to-tri-points-ratio` prune if needed.
- **Anchors must NOT dominate triangulated tie points**: Anchors provide stability across
  shadowed or low-match regions. They are not an accuracy lever.
- Check printed counts at startup: Ensure triangulated match points outnumber anchor points
  substantially (aim for 10:1 to 20:1 ratio, e.g. 216k tri points vs 12k anchors).
- If anchors dominate, the solver freezes the cameras to the DEM and real corrections fail.

### Explicit balance controls (NEW, build 2026/10 - verify availability first)

As of ASP build 2026/10, `jitter_solve` has three flags (all default -1 = off) to bound and
balance the network for large runs (:numref:`jitter_anchor_points`):
- `--max-num-tri-points <N>` - cap triangulated points (random subset).
- `--max-gcp-to-tri-points-ratio <r>` - cap GCP at r x the (possibly reduced) tri-point count.
- `--max-anchor-points-to-tri-points-ratio <r>` - cap anchor points at r x the tri-point count.
`bundle_adjust` has `--max-gcp-to-tri-points-ratio` only (:numref:`gcp_vs_tri`). Setting a
ratio = 1.0 is a CEILING (that control class <= tri count), not a target - the quality aim is
still tri points OUTNUMBERING anchors (~10:1); drop the anchor ratio to ~0.1-0.25 if anchors
crowd the tri points. Use these to keep a dense dem2gcp GCP set (and anchors) from hogging the
network instead of hand-tuning `--max-pairwise-matches` / `--max-num-gcp`.
**AVAILABILITY: these are build-2026/10+ only. VERIFY before use** (`jitter_solve --help |
grep max-gcp-to-tri`). Older builds LACK them; if absent, fall back to bounding counts with
`--max-num-gcp` (at dem2gcp) + `--max-pairwise-matches`.

## Large-scale linescan blocks (Mons Mouton / SfS lessons)

When running `jitter_solve` on massive datasets (e.g. 3,650 LRO NAC images at Mons Mouton,
58k x 42k DEM at 1 m/pixel; `sfs_usage.rst` :numref:`sfs_jitter`):
1. **Problem-size / memory control is the CONTROL-POINT TOTAL, not `--max-pairwise-matches`**:
   now that `--max-num-tri-points` and the ratio caps bound the points that enter Ceres, leave
   `--max-pairwise-matches` GENEROUS (5000) so tri supply is never starved, and manage the Ceres
   Jacobian memory via the control-point total = `max-num-tri-points` x (1 + gcp-ratio + anchor-ratio).
   For a very large site that total can hit the Ceres problem-size limit, so raise the counts enough
   to constrain the knots but not so far it overflows. (The older "max-pairwise 75 for memory" advice
   predates the `--max-num-tri-points` cap and is superseded.)
2. **Padded anchor DEM**: Use an expanded `--anchor-dem` (padded 10 to 40 km beyond the target
   DEM) together with `--num-anchor-points-extra-lines 40000` to anchor the linescan trajectory
   well before and after data acquisition, preventing wild edge departures.
3. **Anchor points per tile**: `--num-anchor-points-per-tile 1` to `4` with a loose
   `--anchor-dem-uncertainty` (~50-150 m) keeps poses stable across dark/unmatched polar
   terrain. (Old notes used `--anchor-weight 0.05`, now deprecated.)
4. **Mega-GCP harvesting**: When consolidating converged geometry across multiple runs, run
   `jitter_solve --save-cnet-as-gcp` to dump triangulated tie points as a unified mega GCP file,
   then optimize with `--camera-position-uncertainty` and zero matches (`--clean-match-files-prefix empty/`).
5. **Uncertainty hierarchy**: Maintain `GCP sigma < heights-from-dem-uncertainty < anchor-dem-uncertainty`.

## Borderline / edge images: the padded anchor DEM is MANDATORY once poses get finer

The padded `--anchor-dem` above is not only a massive-dataset concern. A SINGLE borderline
image (footprint pokes past the domain edge) will smear the instant you make the orientation
poses finer, even in an otherwise-clean solve. Mechanism (BCU2314, 2026-10-03): refining
`--num-lines-per-orientation` from 4000 to 2000 gave an under-observed span of one west-edge
frame its own orientation knot. That span images terrain just OUTSIDE the domain (and in
shadow, so no tie points). Anchors are spread over the whole image and even beyond its first/
last line (:numref:`jitter_anchor_points`: "uniformly distributed over each image ... can even
go beyond the first and last image line ... where there may be no interest point matches"), but
their ground coverage is BOUNDED BY THE ANCHOR DEM EXTENT. With the anchor DEM ending at the
domain, that knot got ZERO anchors, floated, and its projected footprint EXPLODED ~7x into a
streak (mapprojected-footprint area and valid-fraction jump: 0% inside the bad window at 4000
lines vs 98.5% at 2000). The camera CENTER barely moved (<1 m), so per-camera stats (camera
offset, mapproj offset, reproj error) are BLIND; only the max-lit mosaic (a localized smear /
"explosion") and the mapprojected-footprint bbox reveal it. See [[sfs-post-bundle-eval]] for the
per-chunk-partial + per-image localization recipe.

RULE: any time you go finer on orientation knots AND the set has edge/borderline frames, the
`--anchor-dem` MUST extend well beyond the domain (a genuine source DEM, e.g. regrid the Barker
LDEM, NOT a fabricated pad). +4 km (4000 px at 1 m) each side fixed it here; 10 to 40 km for
long trajectories. Keep `--heights-from-dem` / `--mapproj-dem` at the domain DEM; only the
ANCHOR DEM grows. More anchors or tighter `--anchor-dem-uncertainty` INSIDE the domain do NOT
help this (the span has no in-domain anchors at any density/weight). Immediate mosaic fix if you
cannot re-solve: drop the one frame and rebuild the max-lit (its real footprint is a sliver
neighbors cover); the real fix is the padded anchor DEM.

BUILD the padded anchor DEM on the HEAD NODE, not a qsub. It is just a single-thread cubicspline
gdalwarp regrid of the source LOLA (e.g. `make_ref_dem.sh`, which pins `GDAL_NUM_THREADS=1`, no
`-multi`), so it is head-node-compliant and finishes in ~1 to 2 MINUTES even for a ~25k x 18k
output. A qsub for this trivial GDAL step is wasteful and risks landing on a wedged compute node:
seen 2026-10-08, such a job sat "R" for 3 h with zero `resources_used.cput` and no output (even
`qdel -W force` would not reap it), while the head-node rebuild took under 2 minutes. If you must
qsub it, use the short `devel` queue. See [[pfe-nas]] (big single-thread GDAL on the head node is
explicitly allowed).

## GCP: optional, and a double-edged lever

`dem2gcp` turns an ours-vs-reference hillshade disparity into GCP (gcp-sigma =
ground accuracy, e.g. 30 m for Copernicus GLO-30). GCP can pull the solution to
the reference, but they are a STRONG lever: they can force huge (especially
vertical/radial) camera moves that `--camera-position-uncertainty` cannot hold.
The clean approach: run jitter BOTH with GCP and without (heights-from-dem +
anchors + ties only), and compare `run-final_residuals_stats.txt` /
`pointmap.csv`: keep whichever is better behaved.

### Guard noisy GCP with `--gcp-robust-threshold`

When the ours-vs-reference disparity that dem2gcp is built from is noisy or patchy:
- DEFINITION (jitter_solve.rst / bundle_adjust.rst): the GCP residual is
  `|optimized GCP position - measured GCP position| / gcp_sigma` (the sigma from
  the GCP file). The threshold is in those NORMALIZED (sigma) units.
- CHOOSE it comparable to the largest normalized residual expected from REASONABLE
  GCP. Run once, inspect `run-final_residuals_stats.txt`, and set the threshold near the knee
  so crazy movers are down-weighted while good control still pulls.
- See also `--max-gcp-reproj-err` (a hard cap on GCP reprojection error, e.g. 30).

## Hard lessons (watch for these)

- **Jitter can EXPLODE**: Loose rope (large `--camera-position-uncertainty`, loose
  height/anchor, strong GCP) makes the cameras move kilometers and BENDS the strip
  into a "banana". Symptom: `run-camera_offsets.txt` shows km-scale moves; coverage collapses.
- **Two-view tension**: Jitter lowers triangulation error but can DEGRADE terrain
  agreement by bending the surface AWAY from true terrain. ALWAYS judge by dh/dv or
  geodiff vs the reference, not triangulation error alone.
- **Fitting GCP is not success**: A plausible GCP residual (~2 px) means nothing if
  the resulting DEM matches the reference worse.

## Three kinds of ground control (know which is doing what)

`jitter_solve` constrains the solution with up to three distinct kinds of control.
Plot all three ON the reference DEM and print counts:
1. **HEIGHTS-FROM-DEM tie points**: In `run-final_residuals_pointmap.csv` tagged `# from DEM`.
   Triangulated tie points whose HEIGHT is pulled to the reference DEM (vertical control).
   Stiffness = `--heights-from-dem-uncertainty`.
2. **GCP**: In the SAME pointmap file tagged `# GCP`. Carries full XYZ ground position
   (horizontal + vertical control) with `--gcp-sigma` and `--gcp-robust-threshold`. Repairs
   horizontal (dh/dv) warps.
3. **ANCHOR POINTS**: In `run-final_residuals_anchor_points.csv`. Ties image pixels to where
   their rays meet the anchor DEM. Stabilizes poses across empty or shadowed areas.

## Inspect (report files)

- `run-camera_offsets.txt`: How far cameras moved (km = trouble; check camera elevation is physical).
- `run-mapproj_match_offset_stats.txt`: Real ground misregistration metrics (generated when `--mapproj-dem` is passed).
- `run-initial_residuals_stats.txt` and `run-final_residuals_stats.txt`: Reprojection error breakdown.
- `pointmap.csv` (split by `# from DEM` vs `# GCP`) and `anchor_points.csv`: Inspect control distribution.

## Doc pointer

ASP manual: `docs/tools/jitter_solve.rst`, `docs/sfs_usage.rst` (:numref:`sfs_jitter`).
Alignment context: `docs/bundle_adjustment.rst`.
Related: [[bundle-adjust]], [[coregister-linescan]], [[solve-intrinsics]], [[dem-sanity-check]], [[lens-distortion]].
