# How R positions margin text: the gory details

This document records what we learned while implementing cex-aware dynamic
margins for tinyplot (#590). It covers how R's `title()` / `mtext()` actually
position text in margins, the asymmetry between horizontal and rotated text
placement, and the formulas we derived to keep gaps constant as `cex.lab` and
`cex.axis` scale. For the short version, see `dynmar.md`.

Last checked against the code: 2026-12-02 (main @ 446e87a0). Code snippets
are illustrative; if a name below no longer exists, trust the code.

## Background: what we're trying to achieve

tinyplot computes margins dynamically (`dynmar_side()` plus the precompute in
`tinyplot.default()`; `tinytheme()` only sets `mgp`) based on what's actually
being drawn (labels, titles, ticks). When a user sets `cex.lab = 3` or
`cex.axis = 2`, the margins need to grow to accommodate the larger text. But
they should grow *just enough* — the visible gaps between elements (tick labels
↔ axis title, axis title ↔ figure edge) should remain constant regardless of
cex. No clipping, no growing whitespace.

This turned out to be much harder than expected because R's text positioning
model has undocumented asymmetries between horizontal and rotated text.

---

## The character cell model

R's margin system works in "lines" — one line equals `par("csi")` inches at
`cex = 1`. All `mgp`, `mar`, and `mtext(line=...)` values are in these units.
At `cex = k`, one character cell occupies `k` lines.

A character "cell" at a given cex occupies `1 * cex` lines vertically. But
glyphs don't fill the entire cell:

```r
strheight("X", units = "inches", cex = k) / par("csi")  # ≈ 0.597 * k
strheight("gyp descender", units = "inches", cex = k) / par("csi")  # ≈ 0.597 * k (same!)
```

Key facts:
- The glyph occupies ~60% of the cell; ~40% is internal leading
- `strheight()` returns the same value for ANY string at a given cex — "X",
  "gyp", "Gg" all give 0.597*k. It's a font-level line-height metric, not a
  per-glyph bounding box
- This ratio is constant across cex values (scales perfectly linearly)
- There is no R API to get actual glyph ascent/descent metrics

The consequence: at large cex, there's proportionally more unused space within
each cell. Any formula that uses `0.5*cex` (half-cell) to model the ink extent
will over-allocate space, and that over-allocation grows with cex.

---

## The mgp coordinate system

`par("mgp")` controls where margin text is placed:
- `mgp[1]`: line number for axis titles (xlab, ylab)
- `mgp[2]`: line number for tick labels
- `mgp[3]`: line number for the axis line itself

Lines are counted outward from the plot edge. Line 0 is the plot boundary;
larger values go further into the margin (toward the device edge).

In tinyplot's dynamic system, mgp is computed from spacing primitives:

```r
mgp[2] = gap.axis + 0.5 * cex_axis         # tick label line
mgp[1] = mgp[2] + gap.lab + 0.5 * cex_lab  # axis title line
```

Because mgp is shared across sides, `cex_axis` and `cex_lab` here are the max
of `cex.axis`/`cex.xaxs`/`cex.yaxs` and `cex.lab`/`cex.xlab`/`cex.ylab` (see the
FIXME in `tinytheme()`).

Where `gap.axis` (default 0.2) is the gap from the tick tip to the near edge
of the tick label cell, and `gap.lab` (default 1.0) is the gap from the far
edge of the tick label cell to the near edge of the title cell.

---

## Side 1 (x-axis): horizontal text

`title(xlab=...)` anchors the **baseline** of horizontal text at
`line + (1 - ylbias)` = `mgp[1] + 0.8` margin lines (default `ylbias = 0.2`),
independent of cex. Capitals rise ~0.58*cex from the baseline *toward the
plot*; descenders drop ~0.19*cex toward the device edge. Measured ink extents
for `title(xlab=, line = 2)` (lines from plot edge, 200 dpi PNG):

| text | cex | near (toward plot) | far (toward device) |
|------|-----|--------------------|---------------------|
| HHHH | 1 | 2.22 | 2.80 |
| HHHH | 5 | -0.15 | 2.80 |
| gHg  | 1 | 2.22 | 2.97 |
| gHg  | 5 | -0.15 | 3.67 |

(An earlier version of this note modelled side-1 text as a cell *centred* on
`mgp[1]`, extending 0.5*cex both ways. That model is wrong, though it gives
similar numbers.)

With `mgp[1] = mgp[2] + gap.lab + 0.5*cex_lab`, the near ink edge (cap top) is:

```
mgp[1] + 0.8 - 0.58*cex_lab = mgp[2] + gap.lab + 0.8 - 0.08*cex_lab
```

So the `0.5*cex_lab` in `mgp[1]` pushes the baseline out by almost exactly as
much as the glyphs grow inward. The cancellation is close but not exact: the
xlab drifts ~0.08 lines toward the tick labels per unit of cex (~0.3 lines at
cex 5).

### Side 1 descent formula

The margin must extend past `mgp[1]` far enough to contain descenders, which
sit at `mgp[1] + 0.8 + 0.19*cex_lab`. We use:

```r
descent = 0.2 * cex_lab + 0.8
```

The `0.2*cex_lab` tracks descender growth (~0.19*cex) and the 0.8 matches the
fixed baseline offset. The coefficients were also checked empirically: 0.5
made the whitespace below the xlab grow with cex, and 0.3 let the xlab drift
into the tick labels at cex 5. R does not clip margin text at any "cell"
boundary, only at the figure region (or device, with `xpd`).

---

## Side 2 (y-axis): rotated text — the critical asymmetry

**This is the non-obvious part.** `title(ylab=...)` places rotated (90°) text
completely differently from horizontal text.

### Discovery: baseline anchoring

Rotated (90°) `title(ylab=...)` anchors the **baseline** at `line + ylbias` =
`mgp[1] + 0.2` margin lines, independent of cex. Capitals extend ~0.57*cex
*outward* (toward the device edge); descenders extend ~0.18*cex back toward
the plot. Measured for `title(ylab=, line = 2)`:

| text | cex | near (toward plot) | far (toward device) |
|------|-----|--------------------|---------------------|
| HHHH | 1 | 2.20 | 2.77 |
| HHHH | 5 | 2.20 | 5.15 |
| gHg  | 1 | 2.02 | 2.77 |
| gHg  | 5 | 1.32 | 5.15 |

```
    figure edge                                         plot edge
    |                                                   |
    |  buffer  |←────── 0.57*cex ─────→|                |
    |          [======== Y label ========]              |
    |                                    ↑ baseline     |
    |                                    |              |
    |                              mgp[1] + 0.2         |
    |                                    |              |
    |                                    |← gap.lab →|  |
    |                                                tick labels
```

This is the opposite of side 1:
- Horizontal text: baseline fixed, capitals grow ~0.58*cex TOWARD the plot
- Rotated text: baseline fixed, capitals grow ~0.57*cex AWAY from the plot

Side 1's `0.5*cex_lab` in `mgp[1]` offsets inward growth. Side 2 has no inward
growth (descenders aside) to offset, so the same term opens a gap.

### Why this creates a growing gap

With the mgp formula `mgp[1] = mgp[2] + gap.lab + 0.5*cex_lab`, the baseline
moves outward by `0.5*cex_lab`. Since the baseline IS the near edge for rotated
text, the gap between ylab and tick labels is:

```
visible_gap = mgp[1] - (mgp[2] + 0.5*cex_axis)
            = gap.lab + 0.5*cex_lab - 0.5*cex_axis
            = gap.lab + 0.5*(cex_lab - cex_axis)
```

At cex_lab=1, cex_axis=1: gap = gap.lab = 1.0 (correct)
At cex_lab=3, cex_axis=1: gap = 1.0 + 1.0 = 2.0 (GROWING!)
At cex_lab=5, cex_axis=1: gap = 1.0 + 2.0 = 3.0 (way too much)

Meanwhile, the text extends 0.6*cex outward from the baseline. The total
extent from plot edge = mgp[1] + 0.6*cex, which grows faster than the margin,
causing clipping at large cex.

### The fix: ylab_cex_shift

We correct the positioning by subtracting `0.5*(cex_lab - 1)` from the line at
which ylab is drawn:

```r
.ylab_cex_shift = 0.5 * (.cex_lab - 1)
ylab_line = mgp[1] + whtsbp[2] - ymgp_shift - ylab_cex_shift
```

This cancels the `0.5*cex_lab` growth in mgp[1]. The effective baseline
position becomes:

```
effective_line = mgp[1] - 0.5*(cex_lab - 1)
               = mgp[2] + gap.lab + 0.5*cex_lab - 0.5*cex_lab + 0.5
               = mgp[2] + gap.lab + 0.5
```

This is constant regardless of cex_lab — the baseline (and thus the visible
gap to tick labels) stays anchored.

### Side 2 descent formula

With the shift applied, the capital-letter far edge is at:

```
far_edge = (mgp[1] + 0.2 - 0.5*(cex_lab-1)) + 0.57*cex_lab
         = mgp[1] + 0.7 + 0.07*cex_lab
```

The margin is `mgp[1] + descent`, with **`descent = 0.1*cex_lab + 0.9`**. That
leaves ~0.2 + 0.03*cex_lab lines of clearance (plus the theme's `mar`
baseline), and gives exactly 1.0 at cex=1, preserving existing snapshots.

**Known limitation:** descenders reach ~0.18*cex_lab back toward the tick
labels. With `ylab_cex_shift` applied, a ylab with descenders ("gyp") at
cex 5 eats ~0.9 of the default 1.0-line `gap.lab`.

---

## The ymgp_shift: why las=1 needs special treatment

### The problem

`par("mgp")` is a single global value — it applies to both x and y axes.
`mgp[2]` controls how far tick labels sit from the axis line.

On the **x-axis** (side 1), tick labels are horizontal text below the axis.
They extend downward (away from the plot) by `0.5*cex_axis`. The full `mgp[2]`
spacing is needed to prevent labels from overlapping into the plot region.

On the **y-axis** (side 2) with `las = 1` (horizontal tick labels), the labels
extend **leftward** into the margin, not toward the plot. The vertical extent
is minimal. So the scaled `mgp[2] = gap.axis + 0.5*cex_axis` creates
unnecessary vertical gap between the plot edge and where the tick labels sit.

```
   With las=1 and cex.axis=3:

   Horizontal y-tick labels extend LEFT, not DOWN:

   plot edge
   |
   |←── mgp[2] = 1.7 ──→|  ← labels drawn here (way too far from edge!)
   |                      |
   |    10                |
   |     8                |
   |     6                |  ← big unnecessary gap between labels and plot edge
   |     4                |
   |     2                |
```

This gap is correct for side 1 (where vertical extent matters) but wrong for
side 2 with las=1 (where labels go sideways).

### The fix

We compute the excess `mgp[2]` beyond what cex=1 needs:

```r
.ymgp_shift = if (las %in% c(0, 1)) 0.5 * (cex_axis - 1) else 0
```

This is applied in three places:

1. **Margin calculation**: subtract from the left margin so it doesn't
   over-allocate space for the non-existent vertical extent:
   ```r
   if (.ymgp_shift > 0) .dyn[2] = .dyn[2] - .ymgp_shift
   ```

2. **Axis drawing** (in `facet.R`): temporarily reduce `par(mgp[2])` before
   drawing the y-axis, then restore:
   ```r
   par(mgp = par("mgp") - c(0, .ymgp_shift, 0))
   axis(side = 2, ...)
   par(mgp = par("mgp") + c(0, .ymgp_shift, 0))
   ```

3. **ylab positioning**: subtract from the ylab line offset so the title
   doesn't inherit the excess spacing:
   ```r
   ylab_line_offset = whtsbp[2] - .ymgp_shift - .ylab_cex_shift
   ```

### Why not axis(line = -X)?

We tried `axis(side = 2, line = -shift)` first. This moves the ENTIRE axis
inward — the axis line, tick marks, AND labels all shift toward the plot. But
we only want to move the labels; the axis line should stay at the plot edge
(aligned with `box()`). The `par(mgp)` override is the correct approach because
mgp only controls label and title positioning, not the axis line or tick marks
(those use `tcl`).

### When does ymgp_shift apply?

Only when `las %in% c(0, 1)`:
- `las = 0`: labels parallel to axis. Y-axis labels are rotated 90°, extending
  leftward. Same situation as las=1 — vertical extent is just the strheight.
- `las = 1`: labels always horizontal. Same reasoning.
- `las = 2`: labels perpendicular to axis. Y-axis labels are horizontal (same
  as las=1 for side 2 — but this is the default for las=2 on side 1 too, so
  the shift logic could interfere; we skip it for safety).
- `las = 3`: labels always vertical. On side 2 this renders the same as
  `las = 0`, yet the code shifts one and not the other. The original rationale
  ("labels extend downward") doesn't hold, so treat this as an open question
  (possibly a bug) rather than a design constraint.

---

## whtsbp: tick label width/height bump

`whtsbp` (width/height tick label bump) accounts for tick labels that extend
further into the margin than `mgp[2]` alone predicts. This matters when:

- y-axis labels are wide (e.g., "10,000,000") with las=1
- x-axis labels are tall (e.g., rotated long strings) with las=2

The bump is computed from actual rendered string widths, in
`tick_label_extent()` (`R/tinyAxis.R`):

```r
w = max(strwidth(labels, "inches", cex = cex)) / par("csi")  # width in lines
w - 0.5                                                       # unrotated case
```

For rotated labels (`srt`), the perpendicular extent replaces `w` before the
same `- 0.5`.

### Why 0.5 (not 1, not cex-dependent)

The old formula subtracted `1` (or `min(1, 0.5 * cex_axis)`), which created
an inconsistent gap between the y-title and y-labels depending on label width.
The correct constant is **0.5**, derived algebraically:

The gap between the title baseline and the tick label far edge is:

```
gap = title_line - (mgp[2] + label_width)
    = (mgp[1] + whtsbp_y_raw - ylab_cex_shift) - (mgp[2] + label_width)
    = mgp[1] + (label_width - 0.5) - 0.5*(cex_lab - 1) - mgp[2] - label_width
    = mgp[1] - mgp[2] - 0.5*cex_lab + 0.5
```

Substituting `mgp[1] = mgp[2] + gap.lab + 0.5*cex_lab`:

```
gap = gap.lab + 0.5*cex_lab - 0.5*cex_lab + 0.5 - 0.5
    = gap.lab
```

The `label_width` cancels completely, the `cex_lab` cancels via `ylab_cex_shift`,
and the 0.5 is a geometric constant that drops out — independent of theme
settings, cex values, or label content. The gap is always exactly `gap.lab`.

### Margin vs title offset: the split

The raw whtsbp value can be negative (narrow labels like single digits). Two
separate values serve different purposes:

- **`.whtsbp[2]`** (used for margin): the raw value, applied directly to
  `par(mar)`. Allows the margin to shrink for narrow labels so the title
  stays close to the figure edge.
- **`.whtsbp_y_raw`** (used for title offset): the same raw value, passed to
  `draw_title` as `ylab_line_offset`. Shifts the title inward/outward.

In the non-faceted path both use the same value, so the margin and title
move in lockstep and the gap stays at `gap.lab`. The no-facet `else if
(dynmar)` branch of `draw_facet_window()` applies it to `omar[2]` unclamped.

Caveats:
- The faceted branch only adds whtsbp to the margin when it is > 0, and
  measures across all panels' limits under free scales (`free_lims`). The
  title offset still uses the raw (possibly negative) precompute, so margin
  and title are *not* in lockstep under facets.
- The title offset is really `.side2_raw`, not `.whtsbp_y_raw`. They differ
  under `flip` with rotated x labels (`xaxr`), where `.side2_raw` is the
  x-label measurement.

### ymgp_shift clamping in title offset

The `ymgp_shift` correction (for `cex_axis > 1`) must be clamped to ≥ 0 in
the title offset formula:

```r
ylab_line_offset = .whtsbp_y_raw - max(0, .ymgp_shift) - .ylab_cex_shift
```

Without the clamp, when `cex_axis < 1` (e.g., bw theme's 0.8), ymgp_shift
goes negative (-0.1) and pushes the title AWAY from labels — breaking the
gap.lab invariant. The clamp ensures ymgp_shift only acts when cex_axis > 1
(its intended purpose: pulling labels closer to the axis).

### Degenerate ylim edge case

When `ylim` has zero range (e.g., `plt(1)` → `ylim = c(1,1)`), the
pre-computation uses `axisTicks(extendrange(c(1,1), f=0.04))` which returns
just `c(1)` — a single narrow label. But `plot.window(ylim=c(1,1))` with
`yaxs="r"` internally expands to `c(0.568, 1.432)`, rendering decimal labels
like "0.6", "0.8", "1.0", "1.2", "1.4" (much wider).

Fix: detect zero-range and expand by ±0.5 before calling `axisTicks`. This
now lives in `axis_usr()` (`R/tinyAxis.R`) and produces the same tick labels
that `plot.window` will actually render.

### Shared computation (tinyplot.default + draw_facet_window)

The whtsbp logic runs at three sites:
1. `tinyplot.default()` dynmar precompute: `.whtsbp_y_raw` for the margin and
   title offset
2. `draw_facet_window()` faceted branch: applies it to `omar`/`fmar`
3. `draw_facet_window()` no-facet `else if (dynmar)` branch: applies it to
   `omar[2]`, which sets the final margin used by `plot.window`

These used to rebuild labels and thresholds inline and drifted apart (only one
branch lacked the zero-range guard). They now share `axis_tick_labels()`,
`axis_usr()` and `tick_label_extent()` in `R/tinyAxis.R`. Keep it that way:
if the sites diverge, the margin and title offset diverge.

---

## Summary of all formulas

| Component | Formula | What it does |
|-----------|---------|--------------|
| mgp[2] | `gap.axis + 0.5*cex_axis` | Tick label line |
| mgp[1] | `mgp[2] + gap.lab + 0.5*cex_lab` | Title line (baseline at +0.8 on side 1, +0.2 on side 2) |
| descent (side 1) | `0.2*cex_lab + 0.8` | Margin below xlab: baseline offset + descenders |
| descent (side 2) | `0.1*cex_lab + 0.9` | Margin left of ylab: accounts for cex_shift, gives 1.0 at cex=1 |
| tick_extent | `max(0,-tcl) + mgp[2] + 0.4*cex_axis + 0.6` | Margin for tick labels alone (no title) |
| ymgp_shift | `0.5*(cex_axis - 1)` | Remove excess mgp[2] gap for las=0,1 y-axis |
| ylab_cex_shift | `0.5*(cex_lab - 1)` | Anchor rotated ylab baseline near ticks |

### Default gap primitives

| Parameter | Default | Meaning |
|-----------|---------|---------|
| gap.axis | 0.2 | Lines from tick tip to tick label cell near edge |
| gap.lab | 1.0 | Lines from tick label cell far edge to title cell near edge |

---

## Key gotchas for future work

1. **strheight() is useless for per-glyph measurement.** It returns the same
   value for any string at a given cex. It measures the font's line height
   (~0.6 of the cell), not actual ink bounds. There is no R API to get true
   ascent/descent metrics for specific glyphs. Don't rely on it for
   distinguishing characters with descenders from those without.

2. **Horizontal and rotated text grow in opposite directions.** Both anchor
   the baseline at a fixed offset from the line (+0.8 horizontal, +0.2
   rotated), but horizontal capitals grow toward the plot and rotated ones
   away from it. Any formula derived for one axis will NOT work for the other
   without a correction term.

3. **Descenders are the main source of residual drift.** They grow ~0.19*cex
   away from the baseline: outward on side 1 (covered by the descent term),
   toward the tick labels on side 2 (not covered; see the side-2 limitation).

4. **mgp is global — it cannot differ between sides.** Any side-specific
   correction must happen at draw time via: (a) line offsets passed to
   `title()`, (b) temporary `par(mgp=...)` overrides around `axis()` calls, or
   (c) post-hoc adjustment variables like `ymgp_shift` and `ylab_cex_shift`.

5. **The 0.5 in mgp is correct even though it isn't an ink extent.** On side
   1 it pushes the fixed baseline out to offset ~0.58*cex of inward glyph
   growth. Using 0.3 would leave ~0.28*cex of drift, which we confirmed
   empirically: the xlab ran into the tick labels at cex=5.

6. **The gap between ink edges is NOT the same as gap.axis/gap.lab.** The
   primitives are nominal line offsets; the visible ink gap differs by a
   roughly constant amount (and drifts slightly with cex, as above). The
   important property is near-constancy, not absolute value. Users control the
   visual spacing by adjusting the gap primitives.

7. **recordGraphics() is required for resize correctness.** All of these
   calculations depend on device dimensions (strwidth, grconvertX). If they run
   once at initial draw time, resizing the window will misalign everything.
   Coordinate-dependent calculations (especially legends) must be wrapped in
   `recordGraphics()` so they replay on resize.

---

## Empirical methodology

The formulas above were derived through iterative visual testing:

1. Generate plots at cex.lab = 1, 3, 5 with `box("inner", lty=2)` (plot
   region) and `box("figure", col="red", lty=3)` (figure region)
2. Draw reference lines at predicted cell edges using `grconvertX(...,
   from="lines", to="user")` to verify where R actually renders text
3. Sweep coefficient values (0.2, 0.3, 0.4, 0.5) and observe which keeps
   gaps constant on both the near and far edges simultaneously
4. The "green/red/blue line" test was decisive for discovering the rotated
   text baseline behaviour — it showed that the cell center prediction was
   wrong, and the baseline prediction matched perfectly

### Diagnostic technique: colored reference lines

The technique that cracked the positioning problem was drawing colored vertical
lines in the left margin at positions predicted by different anchoring models,
then seeing which line aligned with which text edge. This general approach —
"draw what you predict, then see if reality matches" — is invaluable for any
future margin/positioning work in R.

#### Script 1: Discovery (run WITHOUT ylab_cex_shift)

This is the test that revealed the asymmetry. It assumes a cell-center model
(which we then believed held for side 1; it doesn't, see above) and draws three
predictions. The
mismatch between predictions and rendered text proves that rotated text uses
baseline anchoring instead.

To reproduce the original discovery, temporarily set `.ylab_cex_shift = 0` in
`tinyplot.default()` (don't delete the line; it's used later) before running.

```r
pkgload::load_all()

cex_lab = 5     # try 1, 3, 5 — differences most visible at large cex
cex_axis = 1

tinytheme("clean", cex.lab = cex_lab, cex.axis = cex_axis)
tinyplot(1:10, xlab = "gyp descender test", ylab = "Y label",
         main = sprintf("cex.lab = %g (no cex_shift)", cex_lab))

mgp1 = par("mgp")[1]
par(xpd = TRUE)  # allow drawing into margins

# 1 margin line in user-x units (side 2 lines go leftward from plot edge)
lh = par("csi") / par("pin")[1] * diff(par("usr")[1:2])
plot_left = par("usr")[1]

# Three predictions under the cell-center model:
#   Blue  = near edge:  mgp[1] - 0.5*cex (toward ticks)
#   Green = center:     mgp[1] (where cell midpoint "should" be)
#   Red   = far edge:   mgp[1] + 0.5*cex (toward device)
near_x   = plot_left - (mgp1 - 0.5 * cex_lab) * lh
center_x = plot_left - mgp1 * lh
far_x    = plot_left - (mgp1 + 0.5 * cex_lab) * lh

abline(v = near_x,   col = "blue",   lty = 2, lwd = 2)
abline(v = center_x, col = "green3", lty = 3, lwd = 2)
abline(v = far_x,    col = "red",    lty = 2, lwd = 2)

legend("topright", lty = c(2, 3, 2), lwd = 2, col = c("blue", "green3", "red"),
       legend = c("predicted near edge", "predicted center (mgp[1])",
                  "predicted far edge"), cex = 0.8)

par(xpd = FALSE)
tinytheme()
```

**What we observed (without cex_shift):**
- The **bottom** (near edge) of the rendered "Y label" text always sits on
  the **green** line — the predicted *center*, i.e., raw `mgp[1]` (more
  precisely `mgp[1] + 0.2`, the `ylbias` offset)
- The **middle** of the text sits near the **red** line (predicted far edge)
- The text **never reaches** the **blue** line (predicted near edge)

**Interpretation:** If the cell-center model were correct, the green line
would be at the text midpoint and blue/red would bracket it equally. Instead,
the green line is at the text's *near edge*. This proves R places the
**baseline** (not cell center) at `mgp[1]` for rotated text. The text extends
only leftward (~0.6*cex lines) from the baseline.

#### Script 2: Verification (run WITH ylab_cex_shift, i.e. current code)

After applying the fix, run this to verify the correction works. The reference
lines now show the *corrected* effective positions.

```r
pkgload::load_all()

cex_lab = 5     # try 1, 3, 5
cex_axis = 1

tinytheme("clean", cex.lab = cex_lab, cex.axis = cex_axis)
tinyplot(1:10, xlab = "gyp descender test", ylab = "Y label",
         main = sprintf("cex.lab = %g (with cex_shift)", cex_lab))

mgp1 = par("mgp")[1]
par(xpd = TRUE)

lh = par("csi") / par("pin")[1] * diff(par("usr")[1:2])
plot_left = par("usr")[1]

# With the shift applied, the baseline sits at mgp[1] + ylbias plus the
# title offset. "clean" uses las = 1, so whtsbp applies (~+0.4 lines for
# tinyplot(1:10)); ymgp_shift is 0 at cex_axis = 1. Neither depends on
# cex_lab, so the result should be constant regardless of cex_lab.
cex_shift = 0.5 * (cex_lab - 1)
whtsbp = tick_label_extent(axTicks(2), cex = par("cex.axis"))  # internal fn
effective_baseline = mgp1 + par("ylbias") + whtsbp - cex_shift

baseline_x = plot_left - effective_baseline * lh
far_x      = plot_left - (effective_baseline + 0.6 * cex_lab) * lh

abline(v = baseline_x, col = "green3", lty = 2, lwd = 2)
abline(v = far_x,      col = "red",    lty = 2, lwd = 2)

# Also show where the margin boundary is (should clear far_x)
mar_edge = plot_left - par("mar")[2] * lh
abline(v = mar_edge, col = "orange", lty = 3, lwd = 2)

legend("topright", lty = c(2, 2, 3), lwd = 2,
       col = c("green3", "red", "orange"),
       legend = c("effective baseline (near edge of text)",
                  "predicted far edge (0.6*cex past baseline)",
                  "figure edge (margin boundary)"),
       cex = 0.8)

par(xpd = FALSE)
tinytheme()
```

**What to check:**
- Green line should align with the **right/near edge** of the ylab text
  (the side closest to the tick labels), confirming the shift anchored it
- Red line should align with or slightly undershoot the **left/far edge**
  of the text ink
- Orange line (figure edge) should sit to the left of the red line, never
  overlapping the text

#### General technique for future margin debugging

1. **Formulate a hypothesis** about where R places text (e.g., "cell center
   at line X")
2. **Derive predicted positions** for the edges (near, center, far) under
   that hypothesis
3. **Convert line positions to user coordinates** using:
   ```r
   lh = par("csi") / par("pin")[axis_dim] * diff(par("usr")[axis_range])
   position = plot_edge - line_number * lh  # side 2 (left margin)
   position = plot_edge + line_number * lh  # side 1 (bottom margin, y-axis)
   ```
4. **Draw with `par(xpd = TRUE)`** so lines extend into margins
5. **Compare predictions against rendered text** — if one line consistently
   aligns with an unexpected edge, your anchoring model is wrong
6. **Test at multiple cex values** (1, 3, 5) — errors in the model that are
   invisible at cex=1 become obvious at cex=5

This same approach works for debugging side 1 (horizontal text), side 3/4,
`mtext()` positioning, or any margin placement issue.
