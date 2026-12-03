---
name: docs-writing
description: >-
  Documentation and prose writing - building/compiling ASP docs (sphinx, make html) and checking a doc build for warnings, recognizing that any .rst file in the ASP repo base dir (outside docs/) is also part of the doc, RST formatting and :ref: vs :numref:, citing papers, NEWS.rst conventions, the say-once/short-sentence/words-to-avoid writing style, commit-message style, and how to show diffs. Load before building, compiling, or checking the ASP docs (sphinx-build / make html), or before writing or editing RST docs, NEWS entries, commit messages, PR/issue text, or any prose.
---

## Displaying Diffs and Changes

**ALWAYS show what you changed** - never make silent edits!

Use markdown diff blocks:
```diff
- old line
+ new line
```

## Building ASP Docs

`conda activate sphinx; make -C ~/projects/StereoPipeline/docs html` (output in
`docs/_build/html/`). Full build/cmake mechanics: `~/projects/cmake_build_notes.sh`.
ASP's own instructions: `docs/building_asp.rst` ("Building the documentation").

**Always build into the standard `_build/html`** (Oleg 2026-09-04). Do NOT use a
custom output dir like `_build/html_aerialcheck` to "check one page" - it litters
`_build/` with stray trees. Build the whole thing into `_build/html` and grep the
log for warnings (below).

**The `sphinx` env is mandatory** - the base/anaconda3 sphinx lacks
`sphinxcontrib.bibtex` (declared in `docs/conf.py` `extensions`), and a build
without it dies immediately with `Extension error: Could not import extension
sphinxcontrib.bibtex`. The env is `sphinx`, under the box's conda dir (anaconda3 on
mac_arm, miniconda3 on neon and l1), so find the binary portably and call it directly
from within `docs/`:
`S=$(ls -d ~/*conda3/envs/sphinx/bin/sphinx-build | head -1); $S -b html . _build/html`.
Then grep the log for `WARNING|ERROR:|undefined label|citation not found` (empty =
clean). If the env is missing, create it once per `building_asp.rst` (about a minute):
`conda create -n sphinx -c conda-forge sphinx sphinxcontrib-bibtex` (neon got it
2026-12-02, sphinx 9.2.0, full ASP doc build clean).

**Documentation is NOT confined to `docs/`, and the content-vs-stub split runs BOTH ways
depending on the file.** For some topics the real content is a root-level `.rst` and `docs/`
holds a one-line `.. include:: ../<FILE>` stub: `CONTRIBUTING.rst` (via docs/contributing.rst),
`AUTHORS.rst` (via docs/acknowledgements.rst), `THIRDPARTYLICENSES.rst` (via docs/thirdparty.rst).
For INSTALLGUIDE and NEWS it is now the OPPOSITE: the root `INSTALLGUIDE.rst` and `NEWS.rst` are
tiny stubs that just link to readthedocs, and the real content lives in `docs/installation.rst`
and `docs/news.rst`. So do NOT assume a fixed direction. Edit wherever the actual CONTENT is (the
large file), never the tiny readthedocs-pointer stub. A root file that is a few hundred bytes and
contains a readthedocs link is the stub. When searching, auditing, or editing, grep BOTH `docs/`
and the repo base directory.

**Checking a build for real problems.** Grepping the build log for `error` gives
false positives - many ASP page/image names contain "error"
(`error_propagation`, `*_error.png`). Filter for genuine issues instead:
`sphinx-build ... 2>&1 | grep -iE "WARNING|ERROR:|undefined label|citation not
found" | grep -viE "RemovedInSphinx|deprecated"`. Empty output = clean. A bad
`:numref:` shows as `WARNING: undefined label`; a missing bib entry as
`citation not found`. PDF/latexpdf output is no longer supported - HTML only.

## RST Documentation Formatting

**Documentation file locations:** check both `docs/` and the repository root. Content lives in
both places (root: `CONTRIBUTING.rst`, `AUTHORS.rst`, `THIRDPARTYLICENSES.rst`, `README.rst`;
under docs/: `docs/installation.rst`, `docs/news.rst`), so a cross-reference label
(`.. _foo:` targeted by `:numref:`foo``) can be in either. Before calling a `:numref:` broken,
grep the WHOLE repo for its label (`git grep '^.. _foo:'`), not just `docs/`. Example:
`:numref:`release`` resolves to `docs/installation.rst` and `:numref:`news`` to `docs/news.rst` -
neither is missing.

**ALWAYS verify a label EXISTS before you write `:numref:`foo`` - do NOT invent or
guess the anchor name (CRITICAL, Oleg 2026-08-27).** The moment you add a cross
reference, `git grep '^.. _foo:'` the whole repo to confirm the target is real. An
invented label renders as `WARNING: undefined label` and breaks the build. This is
easy to get wrong when the obvious name is not the actual one: the bathymetry doc's
anchor is `.. _bathy_intro:` (section "Shallow-water bathymetry"), NOT `bathymetry`
- I referenced the made-up `:numref:`bathymetry`` twice. Grep first, then cite.

**Style:** Be concise - users are expert researchers. Give hints and pointers, not tutorials.

**Formatting rules:**
- Section underlines must be exactly the same length as heading text.
  - **CRITICAL: Sphinx only warns when an underline is too SHORT, never too
    LONG, so a clean doc build does NOT prove the underlines are right. A
    one-too-long underline sails through the build. ALWAYS measure, do not
    eyeball (off-by-one is the classic bug, Oleg caught this 2026-10-19).**
  - After adding or editing any RST heading, verify every heading's underline
    equals its heading length with a tool. One way:
    ```
    python3 - FILE.rst <<'PY'
    import sys
    L=open(sys.argv[1]).read().split('\n')
    for i,h in enumerate(L[:-1]):
        u=L[i+1]
        if h and u and set(u)<=set("=-~^\"'`#*+.") and len(set(u))==1:
            print(("OK " if len(u)==len(h) else "BAD "), len(h), len(u), repr(h))
    PY
    ```
    Fix every BAD line so the underline length matches the heading.
- Heading levels: `=` top, `-` subsection, `~` sub-sub, `^` sub-sub-sub
- **Literal/code blocks (after `::`) must be SHORT - keep each line to about 66
  chars INCLUDING indent** (Oleg 2026-09-04). The ASP HTML renders literal blocks
  in a narrow fixed-width box; a longer line adds an ugly horizontal scrollbar.
  Wrap long shell commands with a trailing backslash and indent the continuation.
  This applies ONLY to `::` literal blocks; option-help text and ordinary prose
  wrap on their own and are exempt. A data example that cannot be wrapped (e.g. a
  wide CSV header) is the hard case - show fewer columns rather than let it
  overflow. Check with: `awk 'length>66 && /^    [^ ]/' file.rst`.
- **In a command block, put ONE option per line (Oleg 2026-09-23).** A multi-option
  command in a `::` block gets the tool (optionally with its first token) on the
  first line, then EACH `--option value` on its own continuation line, backslash-
  continued. Do NOT pack several options onto one line (`mapproject -t csm --tr 0.5
  --t_srs "$proj"` should be three lines). Positional args (dem, image, camera,
  output) also go one per line. Align the trailing backslashes to ONE column
  exactly one space past the SINGLE longest line - NOT a guessed far column
  (over-padding reads as the backslashes drifting way out to the right, Oleg
  2026-11-10). Run `~/bin/align_backslashes.py <file> <start> <end> --inplace` to
  get this right - it aligns the indented shell inside a `::` block too. Still
  obey the ~66-char line cap above.
- **Prose paragraphs in RST are HARD-WRAPPED at ~78 chars, one newline per source
  line (Oleg 2026-11-10).** This is the OPPOSITE of GitHub prose (which flows as
  one long unwrapped line and lets the renderer wrap - see github-issues). RST doc
  source wraps each paragraph line at about 78 characters, matching the surrounding
  text. Do not write a paragraph as one long line, and do not leave a line much
  shorter than its neighbors unless a long inline ``literal`` forces an early
  break. Re-wrap after editing so the block fills evenly.
- **`:ref:` vs `:numref:` - name tools with `:ref:`, not `:numref:` (I keep getting this
  wrong).** `:numref:`geodiff`` renders "Section 16.26" (a NUMBER); `:ref:`geodiff``
  renders "geodiff" (the NAME). So to name a tool inline, use `:ref:` - "made with
  :ref:`point2dem`" reads "made with point2dem". NEVER "made with :numref:`point2dem`"
  (that reads "made with Section 16.56", which is nonsense in a sentence). Use `:numref:`
  ONLY to cite a section by its number ("see :numref:`cassis_ba`" -> "see Section 12.3"),
  or as a trailing parenthetical AFTER the plain word ("geodiff (:numref:`geodiff`)" ->
  "geodiff (Section 16.26)"). Verified by rendering the built HTML, 2026-07-17. Litmus:
  read the sentence with the ref replaced by "Section N" - if it reads wrong, use `:ref:`.

## Citing Papers in ASP Docs

ASP docs cite papers via `sphinxcontrib.bibtex` (configured in `docs/conf.py`,
`bibtex_bibfiles`). To add a citation:
1. Add a BibTeX entry to `docs/bibliography.bib` (the general reference bib).
   `docs/papersusingasp.bib` is ONLY for papers that USE ASP - do not put a
   cited work there. Use a short lowercase key (e.g. `alrousan98`). Brace proper
   nouns/acronyms so BibTeX keeps their case: `{DEM}`, `{SPOT}`.
2. Cite inline with ``:cite:`key` `` (renders a numbered, linked reference). It
   reads well right after the author names - "assessed by Al-Rousan and Petrie
   :cite:`alrousan98`", NOT "by (1998)" and NOT a bare "[1]" mid-sentence.
3. The reference list renders automatically from `docs/zzreferences.rst`
   (`.. bibliography:: bibliography.bib`); no per-doc bibliography directive is
   needed. Existing `:cite:` uses (e.g. in `bundle_adjustment.rst`) are the model.
Verify by building the docs: a missing entry warns "citation not found".

## NEWS.rst Conventions

**Release notes live in `docs/news.rst`** (the real file, ~170 KB, with the
`.. _news:` label and "Changes since last release" at the top). As of 2026-10-22
the root `NEWS.rst` is just a tiny stub - do NOT edit it; edit `docs/news.rst`.

- New items go in the **first section** ("Changes since last release"), never
  in older release sections below it.
- **CRITICAL: grep for all `^RELEASE` headers first** to find where the top
  section ends. Do NOT assume a large line number is still in the top section.
  The file has many `RELEASE X.Y.Z` headers and the top section may be short.
- Entries are grouped by tool name (e.g., `stereo_gui (:numref:`stereo_gui`):`)
  with bullet points underneath. Create a new tool group if one doesn't exist
  yet in the current section, or append a bullet to an existing group.
- The `Misc:` group always comes last in a section, after all tool entries.
- **A NEWS entry is a very brief ANNOUNCEMENT, not an explanation. Format:
  a brief CLAIM (what is new/changed) + a `:numref:` to where it is explained -
  and nothing more.** The whole reason the `:numref:` is there is that the
  detail lives in the doc it points to; do NOT restate the mechanism, rationale,
  or effect in the NEWS bullet. One sentence, then the link. (Oleg cut a drafted
  "The rays are bent... so the vertical uncertainty grows..." tail from a bathy
  error-prop entry 2026-08-27 - that belonged in the doc, not NEWS.) If you feel
  the bullet needs a second explanatory sentence, that sentence belongs in the
  referenced section instead.

## Writing Style

**Say each thing once, in the one place it belongs, then point (CRITICAL,
recurring).** My drafts over-produce: a concept stated in an intro and again in
its own section, two cross-references where one does the job, a narrated outcome
("the crater should snap together", "the height difference is centered on zero"),
a doubled word ("residual disparity" for just "disparity"). None of these is
wrong. Each is one layer too many, and for an expert reader the value is in what
is cut. So: state each idea ONCE, in the section that owns it, then cross-ref -
do NOT foreshadow it earlier, restate it later, cite the same reference twice, or
describe what the reader is about to see. "Be concise" does not self-execute for
me (my sense of "enough" runs high), so run a deliberate SUBTRACTIVE pass before
showing any doc, comment, notes entry, commit, or PR: does this repeat something
above? is this cross-ref already made? am I narrating an expected result? Cut
what survives those questions. Applies everywhere - RST docs, code comments,
notes, commits, chat.

Never write "TL;DR" anywhere (notes, docs, chat, commits) - it is an ugly
macro-hack abbreviation. Use plain English: "Summary" (or just write the
summary). Keep summaries brief and to the point.

- Write SHORT sentences. Never join two sentences with a dash, an em dash, or a
  semicolon. Use a period and start a new sentence. Break long sentences up.
  Hyphens INSIDE a word are fine (model-based, cross-sensor). Applies everywhere:
  docs, notes, commits, chat (per Google/Microsoft/Apple style guides).
- Do not write three dots (an ellipsis). Use "etc." or just end the sentence.
- Do not use capital letters, underscores, asterisks, or any other markup to
  emphasize words (applies everywhere: code comments, docs, notes, commits,
  chat). Emphasis markup reads as shouting and clutters the text. Write plain
  prose and let word choice carry the emphasis. Real identifiers (PATH, NED,
  CSM, DOF) keep their normal casing.

**Words to avoid** (everywhere: code, comments, docs, notes, commits, chat). Use
plain English instead:
- "downweight" / "upweight" -> "give less weight" / "give more weight"
- "drape" / "draping" (a DEM used for mapprojection) -> "DEM for mapprojection",
  "mapprojection DEM", "mapproject onto the DEM". This is the universal ASP
  convention. Avoid "drape" everywhere - docs, code, and even our own notes. (When
  adding this rule, existing notes were left as-is by request; just do not write it
  going forward.)
- "tailable" -> "a log you can follow with tail" (not a real word)
- "downcase" / "upcase" -> "lowercase" / "uppercase"
- "honor" -> "respect", "obey", "use"
- "TL;DR" -> "Summary"
- "special casing" / "special-case" (as a verb) -> "handling as a special case",
  "a special case", "special-case handling" (noun). "special casing" is terrible
  English. And do NOT invent other analogous noun-to-verb coinages of the same
  shape (they read just as badly) - write the plain phrase instead.
When one of these is added here, also grep the projects `.sh` files and the ASP
and VW source and docs for it and fix existing occurrences.

**Informal INTERNAL terms and tools must NOT bleed into EXTERNAL / user-facing
docs (RST, published docs, PR and issue text). They stay valuable for our own
work; they just never ship.**
- "eyeball" -> "inspect" in external docs. Between you and me, "eyeball" is fine.
- "nuke" (as in remove/zero-out pixels) -> "remove", "mask out", "set to nodata"
  in external docs. Fine in our notes and chat, too casual for a shipped doc.
- Do NOT mention a "red/green overlay" (or "red/green hillshade overlay") in
  external docs. Describe the visual check plainly. The red/green (or red/blue,
  whatever helps you see the shift) overlay is a valuable INTERNAL inspection
  tool - keep using it for our work, just never name it in a shipped doc.
The rule is scoped: keep external docs professional; internal notes stay casual.

## Commit Message Style

Write like a human, not a robot. Short title; skip the body for trivial
changes. Avoid pedantic precision in the title:
- no quoted exact wording, no full function signatures, no `(file:foo.cc:123)`
- no parameter syntax with equals sign - "add csm parameter" not "add CSM= parameter"
- no `(#1234)` issue/PR number in the title - the body or PR cross-reference handles linking
- "fix changelog wording" beats `replace "plumbing" with "approach"`
- "added the csm parameter to campt" beats `Add CSM= parameter to campt (#6035)`
