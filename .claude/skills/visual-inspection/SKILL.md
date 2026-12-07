---
name: visual-inspection
description: Visual inspection of geo rasters and artifacts, and the HUB for all DEM/ortho inspection - the warp-to-common-grid, hillshade, red/green overlay, colorbar procedure for eyeballing DEMs/geodiffs/orthos/tri-err, the HTML Artifact tool workflow, and image sizing. Load ANY time you are asked to inspect, eyeball, look at, check, or compare a DEM/ortho/raster, to judge whether a result "looks right", or to build an HTML artifact - then route to the specialist below.
---

## THIS IS THE INSPECTION HUB - route to the specialist

Inspecting a produced DEM/ortho/raster? Start here for the "how to look" mechanics
(warp-to-common-grid, hillshade, overlay, colorbar, eyeball-every-step), THEN load the
specialist for the question at hand:
- **"Is it flipped / mirrored / rotated / upside-down / globally shifted?"** (orientation
  correctness, especially for a DEM built from a hand-assembled camera - sat_sim/cam_gen/custom
  GCPs) -> load **[[dem-sanity-check]]**. It carries the crater pose-cluster flip detector, the
  mapproject-vs-independent-reference test, and the hard mechanism (dz/NMAD and bundle residual
  are BLIND to a mirror; bundle adjustment CANNOT reflect, so a flip is fixed by flipping the
  IMAGE, never a GCP-column change alone).
- **Quantitative difference between two DEMs** (dh/dv/dz, horizontal disparity, a bulk offset)
  -> load **[[dem-comparison]]**.
- **Aligning a DEM to a reference** -> load **[[pc-align]]**.
The universal rule that ties them together: a good NUMBER (small dz/NMAD, sub-pixel residual)
is NECESSARY but NOT SUFFICIENT - it is blind to orientation. Orientation and registration are
decided by MEASURING FEATURES against an independent reference (mapproject + crater pose-cluster
or a red/green hillshade overlay), never by a statistic. Right after ANY camera generation, the
first move is mapproject-and-compare-to-an-independent-ortho (see [[dem-sanity-check]]).

## JUDGE BY DISCRETE RECOGNIZABLE FEATURES, NOT A CORRELATION SCORE (CRITICAL)

The verdict on "does our DEM/ortho match the reference" is made by putting the two side-by-side
on a common grid and CONFIRMING SPECIFIC, NAMED FEATURES land in the SAME PLACES: the main
valley, a particular tributary junction, a distinctive ridge line, a named peak, a river bend, a
crater. NEVER report a scalar score (high-pass corr, raw corr, Spearman, NMAD) AS the verdict.
A correlation number is un-verifiable by the user and actively misleads - a low-frequency tilt or
ramp aligning with the reference can inflate it while the real terrain is absent, and it hides
inversion and warp. Oleg's words (2026-09-11, KH-7): "this kind of oblivious driving without
visual inspection where I can catch you... you must inspect discrete features rather than you say
corr score." A score that says "+0.22, fine" let a whole session drive into the wilderness on a
DEM whose valley you could not even see.
- EVERY DEM/ortho stage: warp ours + reference to the same grid, colorize + hillshade both,
  place side-by-side, and NAME the discrete features and whether each lands correctly. Colorize
  each by its OWN percentile range if there is a big offset, so structure is not washed out.
- The score MAY accompany the figure, never replace the feature look. If you cannot point at
  matching discrete features, the result is BAD no matter what the number says.
- This is the honest, user-checkable judge - it is what lets Oleg catch a mistake by glancing at
  the figure. Give him figures with recognizable features, not numbers he cannot verify.

## "HTML Artifact" = the Artifact Tool (know the drill)

When Oleg asks for an "HTML artifact" (or just "artifact"), that means: use the
`Artifact` tool. I write an HTML file for the CURRENT project (plots, colorized
rasters, tables, whatever), publish it, and it pops up as a claude.ai-hosted URL
in a browser tab (private by default, shareable). No need to re-explain what it
is each time. Key rule: an artifact is SELF-CONTAINED - a strict CSP blocks every
external file, so all images must be INLINED as base64 data URIs. Follow the
sizing rule just below (downsample hard). For a purely local glance instead of a
hosted URL, use `SendUserFile ... display:render`. See also
`~/projects/visual_raster_inspection.sh` (colorbar/preview recipe) and
`~/projects/html_for_google_docs.sh` (base64-embedded HTML for Google Docs).

**Big image galleries (hundreds of crops) are LOCAL HTML, not an Artifact** (Oleg 2026-11-20,
"too big"): write `index.html` + `img/` in the project dir and `open` it. **When reusing an old
page's header, cut at the `</style>` line by marker (`grep -n '^</style>'`), never a guessed line
number.** A cut short of `</style>` leaves the whole body inside the stylesheet, so the page
renders blank (BCU gallery, 2026-11-20). Check `grep -c '</style>'` before opening.

## The Python/GDAL env (don't fight `ModuleNotFoundError`)

The Mac system `python3` has NEITHER `osgeo` (GDAL) NOR `PIL`. Do not waste calls
rediscovering this. For ANY raster read / overlay / stacking in python on the Mac,
FIRST activate the `asp_deps` conda env, which carries both (plus numpy) and also
puts the `gdalinfo`/`gdal_translate`/`gdaldem`/`gdalwarp` CLI tools on PATH:
```
source ~/anaconda3/etc/profile.d/conda.sh && conda activate asp_deps
```
On pfe, use whatever conda env the current project's ASP install activates (it
carries the same GDAL + osgeo python). Don't hardcode a project-specific
`asp_env.sh` path here - those come and go; the durable rule is: activate the ASP
deps env for GDAL/osgeo/PIL. General rule: whenever a step needs a tool/module,
note in the project `.sh` notes WHICH env provides it, so a cold restart activates
it instead of hitting `command not found` / `No module named`.

**Rendering figures / HTML galleries on pfe is HEAD-NODE-LEGAL - don't wait on a slow queue.**
Panel rendering (matplotlib Agg) and HTML/gallery assembly (gdal-python read + base64 embed) is
a SINGLE-PROCESS, SINGLE-THREAD job with NO ASP multi-thread tool inside, so run it directly on
the pfe head node (set `GDAL_NUM_THREADS=1 OMP_NUM_THREADS=1`, process the sites SEQUENTIALLY one
python invocation at a time). The head-node ban is about multi-process/multi-thread ASP compute
(parallel_stereo, bundle_adjust, dem_mosaic, pc_align), NOT about single-process python drawing.
This is the fast path when the supercomputer queue is congested (CaSSIS stage7/stage8 gallery,
2026-11-03): qdel the stuck devel job and just `ssh pfeNN 'bash render.sh'`. (The eval/dz/dd
numeric work that FEEDS the panels - geodiff, the hillshade correlation - is the heavy part and
still belongs in qsub; only the final drawing/assembly from existing products is head-node work.)

## Artifact and Preview Image Sizing

For HTML artifacts and uploaded previews, downsample DRASTICALLY: <=1000 px long side,
<1 MB per image (dpi ~80-100). Over ~1 MB or ~1000x1000 px is overkill. Full-res stays on
disk. Detail in `~/projects/visual_raster_inspection.sh`.

## NO TEXT BAKED INTO FIGURES - put it in the caption UNDERNEATH (long-standing rule)

Do NOT draw titles/annotations/long labels as PIXELS inside a matplotlib/plot image - they get
cut off, don't reflow, and can't be edited. Keep the RASTER clean (the data, a colorbar, minimal
axis ticks) and put ALL explanation as PLAIN TEXT in the HTML `<figcaption>` BELOW the figure.
For side-by-side panels, DON'T title each panel in-image; write one caption under that says "Left:
... Right: ...". Same for stacked panels ("Top/Bottom: ..."). This keeps text legible, complete,
and reflowable, and lets the wording be revised without regenerating the PNG. (Oleg has asked for
this repeatedly; suppress `ax.set_title`, keep colorbars, describe in the figcaption.)
- NO guide lines or overlays that pre-draw the conclusion (a dashed line on a suspected seam, an
  arrow at the "problem"). In a figure meant to show a finding, the reader must SEE the pattern
  unaided, or it looks like we are steering or faking it. Give the location in the caption
  instead. (Oleg 2026-12-01, lidar seam figures for a sponsor doc.)
- When comparing two things side by side, make the panels the SAME extent/scale so differences are
  real, and say which is which in the caption. Prefer PURE grayscale hillshade (no color) for a
  shift eyeball (color distracts from whether features move); a colorized version can go alongside.
- ALWAYS hillshade with `gdaldem hillshade -multidirectional -compute_edges`, NOT a homemade
  numpy-gradient shade - it looks right at edges and matches what the correlator sees. (More
  hillshade/align examples in `docs/tools/pc_align.rst` and the dem-comparison + pc-align skills.)
  That default is for INSPECTION. A hillshade that will SHIP (e.g. the SfS delivery hillshade)
  uses its own convention, add `-alt 10`: see [[sfs-delivery]]. If the DEM goes to a delivery
  results dir, you are making a product, not a quick-look - load the delivery skill first.

## INSPECT CONSTANTLY - eyeballing IS the job (photogrammetry hat)

Wear the photogrammetry hat: **observation of IMAGE PATTERNS tells you things RMSE/medians
cannot.** A number can look fine while the raster shows a tilt, a bowl, a seam, a junk patch,
a mirrored/rotated frame, a checkerboard, an edge notch, a shifted feature. So at EVERY step,
do not just print stats - render the product and LOOK. State the HYPOTHESIS first (what it
should look like), then confirm by eye before moving on. Frequent inspection is not overhead;
it is the work, and it catches blunders (junk pairs, wrong datum, wrong convention) that stats
hide. Specific comparisons to eyeball (all after warping to a COMMON grid/extent/proj):
- **DEM vs DEM**: colorized + hillshade, side by side; and the geodiff (dz) with a symmetric
  diverging colorbar. A junk pair shows as a bright blob in the DEM AND the tri-error map.
- **image/ortho vs hillshaded DEM**: overlay or side-by-side - do features (shoreline, roads,
  buildings) land on the terrain? Mis-registration/tilt/rotation jump out.
- **hillshade vs hillshade** (your DEM vs the reference): the two must look visually SIMILAR
  before correlating them; a horizontal shift is visible as offset relief.
- **residual/pointmap CSVs**: plot the points colored by value over a terrain background, and
  ZOOM to the core (crop far outliers, cap the colorbar) to reveal spatial STRUCTURE (e.g.
  low-on-texture / high-on-water, or a per-frame radial pattern) - structure that the median
  hides. Even a dense match/disparity CSV can be gridded to a raster (point2dem) and inspected.
- **disparity** (run-F.tif / disparitydebug): a smoothly varying, near-constant field = a good
  correlation lock; blocky/noisy = a bad one. Always look before trusting dh/dv.
REVIEW YOUR OWN PLOTS after making them - re-open the PNG and read it critically, don't just
save and move on. Keep ADDING inspected figures to the running HTML artifact as you go.

## When Oleg asks for files TO VIEW, hand him ONE copy-pasteable command (standing preference)

Whenever Oleg asks for a path to files so he can look at them (DEMs, hillshades,
colorized diffs/disparity, orthos, matches), do NOT just list paths. After rsync'ing the
files to the Mac at their MIRRORED relative paths, give him a single copy-pasteable block:
a `cd <the one work dir>` line, then the viewer command (`sg` / `stereo_gui`, `sw`, etc.)
with ONE file per line, backslash-continued and the `\` columns ALIGNED (run
`~/bin/align_backslashes.py` before showing it), and trailing `&` to background it. Group
sensibly with `--grid-cols N` (e.g. hillshades on the top row, colorized disparity below).
He pastes one block and sees everything. Example shape:
```
cd ~/projects/<proj>
sg --grid-cols 2                          \
  left_hill.tif                           \
  right_hill.tif                          \
  dx_cmap.tif                             \
  dy_cmap.tif &
```

## Many locations to visit: spot crops + stereo_gui click-to-zoom (Oleg's standing ask)

When there is a LIST of areas of interest (review flags, fid polygons, boxes Oleg gave, my
own suspects) on a big mosaic, do not make him hunt by coordinates. Cut a small crop
(default 300 x 300 px) centered on each spot and open the big mosaic(s) plus all crops in
ONE stereo_gui window (`sg -w`, single-window mode). Clicking a crop's NAME in the layer
list zooms to it and puts it on top (keys `n`/`p` cycle). Steps:
1. A spots CSV `name,x,y` (projected coords of the mosaic), names that say the source
   (`ross_fid17`, `oleg_fid18`, `north_edge`). Long strips: one crop every ~300 m.
2. `~/bin/spot_crops.py <mosaic.tif> spots.csv 300 <outDir>` writes `<outDir>/<name>.tif`
   (crops near the raster edge shift inward so they stay inside).
3. Hand ONE block: `cd <work dir>` then `sg -w mosaicA.tif mosaicB.tif <outDir>/*.tif &`.
   Uncheck a crop's box to see the mosaics under it, toggle mosaic A/B to compare.
Example: BCU, review_clips/sg_spots.csv (2026-11-17).

Rules Oleg set (2026-12-02, after a BCT round with 1.4 km and 600 m clips that needed too much
zooming, and a BCU round of 141 clips that hit the 256 open-file limit):
- 300 x 300 px clips, always.
- Cut the clips FROM THE SAME MAX-LIT that is displayed with them, not from the SfS hillshade. Then
  a clip blends into the full image and he sees at once where things stand, with no toggling of a
  hillshade layer to see the max-lit under it. Hillshade clips only if he asks for them.
- One clip per spot that matters (Ross fids, his own boxes, real problem spots). Diagnostic spots
  stay out unless they show a real problem. Keep the list under ~100 files.
- Sort by priority, worst first (by a misreg score), and hand a list file:
  `swa $(cat sg_list_by_priority.txt)` with the max-lit first, then the clips in priority order.

### HIGH PRIORITY: the priority-sorted clip review is THE default way to hand Oleg a mosaic to judge

Oleg (2026-12-04): "I really like the methodology with little clips sorted by priority." Use it
for EVERY mosaic or max-lit handed over for review, unasked. The deliverable is always:
1. The full mosaic plus 300 px clips cut from that SAME mosaic, in list files of under ~100 entries.
   Each list starts with the full mosaic, then the clips, worst first.
2. Spots, all of them: his own boxes and fids, the reviewer's fids (Ross), my scan suspects (worst
   misregistration windows, wild-map tiles, eye-pass oddities). Names say the source
   (`oleg_fid18_ghosting`, `ross_fid111`, `scan07`, `eye01_wispy`).
3. Score per spot = a measured badness, not a guess. On SfS max-lits, use the max-lit share won by
   maps more than 1 px misregistered (per-window offender scan) plus the bad wild-map tiles near the
   clip. Ties keep the group order. Write a scores file next to the lists.
4. Give ONE command block: `cd <work dir>` then `swa $(cat <list>_1.txt)`, plus the second list.
Reference tool (BCT 2026-12-02, to be promoted to `~/bin`):
`review_clips/spot_study/priority_clips.py maxlit.tif spots.csv offenders.csv wild.csv outDir listPrefix`
in the BCT0717 project. Example output: review_clips/sg_list_h2_1.txt, sg_list_h2_scores.txt.

Follow-up when he flags a clip (for example, "double rims at fid18"): cut every map at that clip,
and build a DROP-ONE set: the max-lit, the max-lit minus each of the top ~6 winners, and each
winner's own map, all GeoTIFFs. Hand it as one more swa list, so he can flip and see which removal
fixes it. The pairwise phase-correlation metric is often too weak at a single 300 m clip (shifts
under 1 px, low peaks), so the eye decides. Tools (BCT): review_clips/spot_study/dbl/cut_spot_maps.sh
(pfe, one gdal_translate at a time) and drop_one_tifs.py (Mac).

## Visual Raster Inspection - "Claude has eyes"

Claude can SEE images - use vision to verify rasters (orthos, DEMs, geodiffs,
camera/rotation alignment). Full technique, recipes, and where preview files live
(with the data on pfe, not /tmp): **`~/projects/visual_raster_inspection.sh` -
READ IT before inspecting/eyeballing any geo raster.**

**WHEN THE USER SAYS "eyeball" / "inspect" / "look at" / "compare" an ortho, DEM,
geodiff, tri-err, or any geo raster, it ALWAYS means this EXACT procedure (do NOT
re-derive it each time, do NOT skip a step):**
1. Put EVERY raster on ONE identical grid first: `gdalwarp -t_srs <one proj>
   -te <one extent> -ts <one size> -r cubicspline` (same PROJECTION, same EXTENT,
   same GRID, cubicspline). Comparing rasters on different grids/framing - or with
   raw numpy (index-aligned) - is NONSENSICAL and worthless.
   **`-te` order is `xmin ymin xmax ymax`** - NOT the `--t_projwin`/`-projwin` order
   (`xmin ymax xmax ymin`). `gdal_win.sh` emits projwin order by default; pass a 2nd
   arg (`gdal_win.sh dem minmin`) for `-te`. Feeding projwin order to `gdalwarp -te`
   swaps ymin/ymax and silently builds a FLIPPED south-up grid (positive Y pixel),
   which surfaces later as an upside-down plot. After any warp, `gdalinfo` and confirm
   identical Size/extent, NEGATIVE Y pixel size (north-up), right proj - especially
   before correlation, where both inputs must be pixel-for-pixel identical. When
   overlaying points on a raster, plot in projected coords (imshow `extent` in UTM,
   scatter easting/northing; flip south-up arrays to north-up) - never raw pixel indices.
2. HILLSHADE any DEM before viewing: `gdaldem hillshade -multidirectional`. NEVER
   eyeball raw elevation; you compare terrain by its hillshade.
   **HILLSHADE AT FULL RES *THEN* DOWNSAMPLE (CRITICAL gotcha).** Always run gdaldem
   on the full-resolution DEM and downsample the *hillshade* for the preview. If you
   downsample the DEM first and hillshade after, low-relief/flat terrain (Key West
   ~0-5 m) loses all its slope and the hillshade comes out uniform/blank. For flat
   terrain also add vertical exaggeration (`-z 3`) to reveal the relief. Same order
   for any slope/aspect product: compute at native res, then downsample the product.
3. Downsample to <=1000 px, write PNG, THEN look.
4. Judge REGISTRATION only by the red/green hillshade overlay (aligned = yellow),
   NEVER by dz/geodiff std (blind to horizontal misregistration on low relief).
5. Colorize a geodiff/tri-err/dz with a matplotlib colorbar (per-panel, numeric
   ticks only; plasma for error, RdBu_r for signed), not bare grayscale.
   **SIGNED/DIFFERENCE MAPS - POLARITY (Oleg's standing convention): BLUE = NEGATIVE,
   RED = POSITIVE.** Use `cmap="RdBu_r"` (or `bwr`/`coolwarm`), NEVER plain `RdBu` - plain
   RdBu is the OPPOSITE (red=negative, blue=positive) and is wrong here. This covers every
   dh/dv/dz/geodiff/disparity map. Center the scale on 0 (symmetric vmin/vmax) so white = no
   difference. (Burned 2026-10-04: shipped dh/dv + geodiff panels in plain RdBu, backwards.)
This applies to the mapproj ortho-on-hillshade geometry check too: warp the ortho
and the DEM hillshade to the same grid, then look.

**NEVER combine two geo-referenced rasters with raw python/numpy pixel ops.** numpy
aligns arrays by row/col INDEX, not ground coordinates, so differencing/overlaying/
comparing rasters on different grids or projections in python is silently wrong.
ALWAYS use the projection-aware tools: `geodiff` to difference two DEMs/rasters (it
regrids the 2nd onto the 1st, respects proj+datum), and `gdalwarp` to put rasters on
ONE common grid (-t_srs + -te + -tr/-ts, -r cubicspline). Warp BOTH onto the shared
canonical grid FIRST, THEN read into python only to DISPLAY (imshow) or compute robust
stats. Do NOT warp the raster whose pattern you care about onto a DIFFERENTLY-centered
projection - it tilts/rotates it into an artifact (burned 2026-07-21: warped a dz onto a
CTX pair's stereographic center 0.12 deg off, faking a cross-track pattern). Detail in
`~/projects/visual_raster_inspection.sh`.

Colorizing a raster for inspection (geodiff/dz, disparity, tri-err): render WITH a
colorbar (matplotlib, not bare `gdaldem color-relief`). EACH plot gets its OWN vertical
full-height colorbar on the RIGHT, **numeric ticks ONLY, no unit label** (unit goes in
the caption); tick `labelsize ~16`; NEVER a shared colorbar. Robust clamp, not min/max.
Multidirectional hillshade (`gdaldem hillshade -multidirectional`) for DEMs. Full recipe
(pfe gdal-vs-matplotlib env split): `~/projects/visual_raster_inspection.sh` section 5.

**Interest-point / match-point plots: RED FILLED balls, NO connecting lines.** When
overlaying tie-point matches or interest points on an image, draw them as red FILLED
circles (`scatter(..., c='red', marker='o')`) - filled, not hollow, not yellow, and
make them BIG enough to see (radius ~6-8 px). NEVER draw lines connecting the
corresponding points across the two panels (no "fan" of correspondence segments) - the
two hillshades sit side by side and correspondence is read by matching the red-dot
CLUSTERS by eye (or by shared position-color, the plot_matches.py default), never by
drawn lines. Do NOT hand-roll this: use `~/bin/plot_matches.py L.tif R.tif f.match
out.png [width] [maxpts] --red --radius 7` (it also prints the residual-to-best-fit-
translation, the real-vs-junk metric). House style for ALL match plots (docs, notes,
chat). Same rule in the asp-photogrammetry skill. **For ANY match/tie-point/.match plot,
load [[match-plot]] FIRST** - it carries the full procedure (the `plot_matches.py --red
--radius` invocation, the panel-order-must-match-the-document rule, and the match-file
block-swap trick). (Reinforced 2026-09-17: a hand-rolled plot drew lime dots + a fan of
correspondence lines - both wrong; the "no lines" part was previously only implicit.)

**COLORMAP CONVENTION (permanent, Oleg 2026-08-18; used in the ASP doc figures):**
- **Unsigned / error** (tri-err, |dz|, residual/disparity magnitude): **`plasma`,
  `vmin=0`**. Chosen deliberately because plasma's low end is deep PURPLE, so it stays
  visually distinct from BLACK nodata (black is reserved for nodata - never let a
  colormap's min be black). Not magma, not viridis - plasma.
- **Signed** (dz, dh, before-minus-after, DEM-minus-ref): **`RdBu_r`** (blue negative,
  white zero, red positive), **symmetric clamp** about 0.
- **Within ONE document/report, keep ONE fixed subtraction order and ONE fixed colour
  polarity - never flip it mid-way** (Oleg gets confused). Pick the document's
  convention up front and hold it for every panel. (The prior CTX-Jezero artifact used
  [evaluated - reference] with BLUE = evaluated ABOVE reference, i.e. plain `RdBu` blue
  at +vmax; that per-document choice can differ from the `RdBu_r` default above -
  consistency within the document wins.) Do NOT add an artificial vertical shift to make
  a diff look nicer, and do NOT claim a specific datum cause (areoid, geoid) unless
  actually verified.
- **nodata = BLACK** for every colorized plot (`cmap.set_bad("black")`, nodata->NaN),
  so it reads as "not covered", distinct from real low values.
- **STAT the raster BEFORE plotting - never assume a value range.** ASP orthoimages
  (`point2dem --orthoimage` -> `run-DRG.tif`, and mapprojected `run-L/R.tif`) are
  NORMALIZED FLOAT ~0..1.2 with a LARGE-NEGATIVE nodata (e.g. -1e6 or -32768), NOT byte
  0-255. So read the band's nodata, mask it to NaN, and stretch on the VALID-pixel
  percentiles (p2..p98). A hardcoded assumption bit me on Kabul: masking `ortho > 1` (as if
  0-255) threw away every valid pixel and the panel plotted blank. Rule: for ANY raster,
  compute nodata + valid-pixel min/p2/p50/p98 FIRST, then set vmin/vmax from those - the
  same discipline as the "cheap gdalinfo check on every output" rule. (Oleg 2026-09-14.)
The ASP tools `colormap`/`point2dem --colormap-style` take these names too
(`plasma`, `inferno`, `viridis`, ...); the full list is in the ASP
`docs/tools/colormap.rst`. Canonical plotting recipe with these conventions:
`~/projects/visual_raster_inspection.sh` (colormap-conventions section).
**Reusable single-panel renderer (copy it):**
`~/projects/cassis_asp/ctx_k19_jitter_scripts/render_panels.py` — reads a raster
via gdal, tight valid-data crop, p95 clamp, plasma(error)/RdBu_r(signed), nodata
black, own full-height right colorbar via `make_axes_locatable` (numeric ticks,
labelsize 16), `ax.axis("off")`, writes a self-contained PNG. Run it in a
matplotlib+gdal env. On the MAC, base `~/anaconda3/bin/python` lacks `osgeo` (gdal),
but the `asp_deps` env has BOTH gdal and matplotlib - use
`~/anaconda3/envs/asp_deps/bin/python` (or just `python3` when `asp_deps` is
active); `bathy`, `asp`, and `isis_dev` also have both. On pfe use `geo`/`isis10`.
(Note: on l1 the ASP build env has gdal but NO matplotlib; the Mac asp_deps does
have matplotlib - keeps biting, so this is the go-to for figures.)
Note: ASP's `colormap --legend` gives only an UNLABELED strip — for a real labeled
colorbar use matplotlib (this renderer), not the ASP tool.

**No text inside a figure that ships with an RST/HTML caption - the caption below carries almost ALL of it.** No panel titles ("before"/"after"/"hillshade"), no baked-in descriptions. The prose caption names the panels left-to-right and states the units and clamp. The ONE allowed exception is the colorbar: KEEP its tick numbers AND a short unit label - that label is fine and helpful (Oleg 2026-09-04, revising the 2026-08-20 stricter rule that had banned it). SPELL OUT the unit word ("elevation in meters", "meters", "pixels"), never a bare single letter like "m" (at figure scale a lone "m" reads like a sideways epsilon). Everything else stays out of the image. (Oleg 2026-08-20.)

**Size the in-figure text (colorbar label + ticks) LARGE - the PNG is downscaled in the doc.** An RST `.. figure::` renders at maybe 50-60% of column width, so matplotlib's default label/tick sizes shrink to illegible - the colorbar text ends up far smaller than the caption prose right below it, which looks broken. There is no autoscale that fixes this; you must set it. Use a generous colorbar label fontsize (~20-24) and tick labelsize (~18-20) so the text is still readable after the doc shrinks the image. Before finalizing, look at the rendered figure at its doc size (open the built HTML/PDF, or scale the PNG to the figure width) and confirm the colorbar text reads at roughly the caption's size; if it is visibly smaller, bump the fonts and re-render. (Oleg 2026-09-04.)

**No black FRAME around any image panel (hillshade, ortho, colorized raster) - NEVER put one.** Call `ax.axis('off')` (or hide all four spines) so matplotlib draws no box or ticks around the imshow. A framed panel reads as sloppy. This applies to every panel in every figure. NOTE the distinction: the FRAME (axis spine rectangle) is gone, but nodata PIXELS are rendered BLACK (`cmap.set_bad("black")`) - black is reserved for nodata, which is why error plots use `plasma` (purple min, not black min). Do not confuse "no black frame" with "no black nodata".

**All image panels in a multi-panel figure must be the SAME height (1:1).** A colorbar attached with `fig.colorbar(im, ax=a)` steals width from that panel, and with `aspect='equal'` a narrower image is also shorter - so panels with a colorbar end up shorter than those without. Fix: give EVERY panel an equal-width right slot via `make_axes_locatable(a).append_axes("right", size="6%", pad=0.05)` - a real colorbar on the panels that need one, `cax.axis("off")` (invisible spacer) on the rest. Then all panels render at identical height and the colorbars are full panel height. (Oleg 2026-08-20.)

Match-point inspection: `~/bin/plot_matches.py` overlays an ASP .match file on both images and reports the residual to the best-fit translation (the real-vs-junk metric for co-registered pairs). For the stereo_gui solid-red-dot look use `--red --radius N`.

**Low-texture pc_align (CRITICAL, see the alignment primer in `~/projects/visual_raster_inspection.sh`):** on bland terrain (few craters) the correlator dh/dv MEDIAN and geodiff/dz BOTH LIE - swamped by spurious ~0 matches on featureless plains, so a real ~20 px crater misalignment reads as "2 px". NEVER judge an align by dh/dv median or dz there; ALWAYS eyeball a ZOOMED, fully-covered textured window (crater/ridge) as a red/green hillshade overlay (aligned = yellow, misaligned = red/green fringes). Sparse IP (`pc_align --initial-transform-from-hillshading rigid`, no match file) beats dense `--correlator-mode` (which locks onto the plains); `--compute-translation-only` kills spurious-rotation blowups; regrid both DEMs to the same grid first. Burned a whole session trusting the correlator median.

Checking a bundle_adjust `pointmap.csv` (GCP / from-DEM points) against a reference DEM with `geodiff` (split by population, the `--csv-srs` gotcha): see `~/projects/visual_raster_inspection.sh`. Keywords: bundle_adjust pointmap.csv, geodiff --csv-format, heights-from-dem on-DEM check, fix-gcp-xyz.

Google-Doc-ready section (prose + real tables + inline figures, in one copy-paste): build a self-contained HTML with base64-embedded images, open in Chrome, select-all, copy, paste. See `~/projects/html_for_google_docs.sh`.

## Eyeball after EVERY step - hypothesis then confirm (the core discipline)

Geospatial/mapping tools are FRAGILE and fail SILENTLY (bad otsu/KDE mask, junk
correlation, wrong-grid mapproject, spurious pc_align rotation). The recurring
expensive failure is running a multi-step pipeline WITHOUT LOOKING, so a bad
product at step 2 is caught 10 steps later after wasted compute. For EACH product
(image or DEM - both inspectable): FIRST state the hypothesis (what it must look
like), THEN colorize/hillshade -> PNG -> LOOK to confirm, BEFORE the next step.
Never proceed on an unlooked-at product. To compare two rasters by eye you MUST
first `gdalwarp` both to the SAME grid+extent+projection, then PNG them - otherwise
the comparison is meaningless. MASKS: overlay the mask on its source image (or show
masked-vs-raw side by side) and confirm the boundary sits at the shoreline - keeps
land (runway/buildings), drops water (coral/underwater). Frequent inspection IS the
work, not overhead.

## GDAL Python gotcha: hold the Dataset ref before ReadAsArray (CRITICAL)

`gdal.Open(f).GetRasterBand(1).ReadAsArray()` on ONE line intermittently throws
`TypeError: in method 'Band_XSize_get', argument 1 of type 'GDALRasterBandShadow *'`
- the Dataset is garbage-collected before the Band is read. ALWAYS bind the Dataset
to a variable that outlives the read:
    d = gdal.Open(f); a = d.GetRasterBand(1).ReadAsArray()   # d stays alive
Never `gdal.Open(f).GetRasterBand(1).ReadAsArray()` inline, and never inside a
comprehension where the Dataset is temporary. Call `gdal.DontUseExceptions()` (or
UseExceptions) once up front to silence the 4.0 FutureWarning. Best practice: define
one reader helper at the top of every raster script and use it EVERYWHERE (it keeps
the Dataset alive for the whole read and closes it deterministically):
    def r1(p):
        ds = gdal.Open(p); a = ds.GetRasterBand(1).ReadAsArray().astype(float); ds = None; return a
The same trap bites `gdal.Warp(out, ...)` results: bind `w = gdal.Warp(...); w = None`
to flush the file to disk before you re-open it, or the re-open reads a stale/empty band.
