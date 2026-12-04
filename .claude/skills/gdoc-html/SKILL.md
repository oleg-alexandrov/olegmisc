---
name: gdoc-html
description: Writing a plain, self-contained HTML report for EXTERNAL consumption that Oleg pastes into a Google Doc - goal/method/verification/results write-ups with tables and figures. Load when asked for a "pasteable"/"external"/"Google Doc" report, or a plain HTML (no stylesheet) as opposed to the styled Artifact reports. NOT for the visual Artifact docs (those use full CSS + the Artifact tool).
---

## What this is (and is not)

Oleg periodically wants a **plain HTML write-up for external consumption** - goal,
method, verification, results, plans - that he **pastes into a Google Doc** himself
(he mirrors it; you edit a Google Doc yourself only when he hands you one, see "Filling
a Google Doc directly" below). This is the OPPOSITE of the styled,
CSS-heavy Artifact reports: here the constraint is Google-Docs paste fidelity, so
keep it PLAIN. Deliver a local `.html` file and `open` it in the browser for him to
copy-paste. Prior examples: `sdb_2026_08/wvgreen_ccd_report_plain.html`.

## The one rule that governs everything: Google Docs paste ignores CSS

When you select-all in a browser and paste into Google Docs, Docs keeps ONLY
semantic structure + **inline** style attributes. It **discards `<style>` blocks and
`class=` entirely**. So:
- Use semantic tags: `<h1>/<h2>/<h3>` (Docs maps them to Heading 1/2/3), `<p>`,
  `<b>`/`<strong>`, `<ul>/<li>`, `<table>`.
- Put any formatting you need as **inline `style="..."`** (e.g. `font-size` on a
  heading, `color:#777` to grey out a row). NEVER rely on a `<style>` block or classes.
- Wrap the body in one `<div style="font-family:Arial,Helvetica,sans-serif;font-size:11pt">`.
- Tables: `<table border="1" cellpadding="6" style="border-collapse:collapse;font-size:10.5pt">`
  with `<th align="left">`. The `border` attribute + inline `border-collapse` are what
  make the grid survive the paste.
- Figures: `<img src="data:image/jpeg;base64,...." style="width:100%;max-width:820px;height:auto">`.
  Base64 images **DO** transfer when copy-pasting the rendered page from a browser
  (Docs re-embeds them). Use JPEG (q~72-88, `sips -s format jpeg -Z 1500`) to keep size
  down - a figure-heavy report is many MB otherwise.
- **NO TEXT BAKED INTO THE FIGURE - it goes in the caption below, in plain text (Oleg,
  recurring).** Follow the `visual-inspection` skill rule: the figure carries NO panel
  titles ("before"/"after"/"hillshade"), NO annotations, NO std values drawn as pixels.
  Suppress `ax.set_title`. Put ALL of it - what each panel is, left-to-right, and the
  numbers - in the plain-text `<figcaption>`/paragraph UNDER the image. Keep the only
  in-figure text (colorbar label + ticks) and size it LARGE (label ~20-24, ticks ~18-20)
  so it survives the doc downscale; small default matplotlib fonts read as broken. When a
  figure tool bakes titles in (e.g. an old `pan_validate_fig.py`), FIX the tool
  (`ax.set_title("")`, bump fonts) before using its output in a report - do not ship the
  in-image text and re-describe it in the caption too.

## How to build it

For a figure-heavy report, assemble with a small python script that base64-embeds the
JPEGs (cleaner than hand-writing giant `<img>` tags). Structure: `<div style=font...>`
wrapper, `<h1>` title, then sections. Put the KEY conclusion up front (Oleg: "say
upfront the strongest/most effective result"), then Method, Verification, Results
(tables + figures, all variants so he can pick), then Excluded/Future. Write real
flowing prose from his dictation, clean it up, be honest about caveats.

Then `open file.html` so it renders in his browser; he copies into the Google Doc.
No `<!doctype>`/`<head>` needed for paste, but a plain standalone file is fine.

## Filling a Google Doc directly (Docs API, no paste)

When Oleg makes a doc (often a copy of a parent doc, so sharing is inherited) and gives
the link, wipe its body and refill it from the HTML with the Google Docs MCP
(`update_doc` = documents.batchUpdate). The doc id, link and sharing stay the same, and
the old text stays in version history. Tool: `~/projects/sli_fusion/l1b_gcp/bin/html2gdoc.py`
(handles h1/h2/p/pre/i/table, link bullets under the title). Done 2026-12-04, worked.
- Pass 1: one batch deletes the body `[1, end-1)` (the final newline cannot be deleted)
  and inserts all text, with a `TABLE_n` placeholder line per table, then sets headings,
  grey-shaded Courier blocks for `<pre>`, italics, and links. Reset paragraph and text
  style over the whole range first, since inserted text inherits the old first paragraph.
- Pass 2: read the doc, replace each placeholder (last first) with `insertTable`.
- Pass 3: read again, fill cells in DESCENDING index order so no insert shifts a later
  one. Split into ~160 requests per call. Then read back and compare every cell.
- Style after: 8 pt table text and a bold header row over each table's range. Fewer
  digits (2 decimals) is what stops the cell wrapping, more than the font size.
- Later number fixes go in place with `replaceAllText` on whole strings like
  "1.020 m (0.340 px)", no rebuild. The API has no regex backreferences. Round from
  the full-precision data, not from the text in the doc: rounding 3 decimals to 2
  shifted 38 cells by one unit, fixed by deleting and reinserting those cells.
- `read_doc` output over the token cap is saved to a file: query it with jq.
- Images need a public URL, so this route suits text and table pages.

## Gotchas
- Do NOT use the Artifact tool for these - that publishes a styled web page; this is a
  paste-into-Docs file. (The two are different deliverables; ask if unsure which.)
- No em dashes, no backticks-as-inline-code in the prose (Oleg style; use plain words
  or *italics* only where it helps).
- Keep one figure size cap (`max-width`) so the Doc doesn't get giant images.
- If he says "put all N results", show every variant/figure and let him choose which
  to keep - don't pre-trim.
