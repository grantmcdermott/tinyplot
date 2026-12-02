# Dynamic margins: key ideas

Quick reference for tinyplot's dynamic margin system. For the full derivation
with empirical methodology and diagnostic scripts, see `dynmar-internals.md`.

Last checked against the code: 2026-12-02 (main @ 446e87a0; outer-legend
sections updated for #329). Formulas are
stable; if a function name below no longer exists, trust the code.

---

## Spacing primitives

| Parameter | Default | Controls |
|-----------|---------|----------|
| `gap.axis` | 0.2 | Tick tip → tick label near edge |
| `gap.lab` | 1.0 | Tick label far edge → axis title near edge |
| `gap.main` | 0.7 | Main title baseline → element below (plot or sub top) |
| `gap.sub` | 0.7 | Subtitle baseline → plot box |

`gap.axis` and `gap.lab` feed into `mgp` computation in `tinytheme()`.
`gap.main` and `gap.sub` are consumed directly by `dynmar_side()` and
`draw_title()`.

---

## mgp formula

```r
mgp[2] = gap.axis + 0.5 * cex_axis         # tick label line
mgp[1] = mgp[2] + gap.lab + 0.5 * cex_lab  # axis title line
mgp[3] = 0                                 # axis line at plot edge
```

`cex_axis`/`cex_lab` are the max over the per-side variants (`cex.xaxs`,
`cex.ylab`, ...) because mgp is shared across sides.

On side 1 the `0.5 * cex` terms push the (fixed) baseline out by about as much
as the glyphs grow inward, so gaps stay nearly constant as text scales (~0.08
lines of drift per unit cex). This is the core invariant.

---

## The x/y asymmetry

R anchors the text baseline at a fixed offset from the line, independent of
cex:

- **Side 1 (x-axis):** Horizontal text. Baseline at `mgp[1] + 0.8`. Capitals
  grow ~0.58*cex TOWARD the plot; descenders ~0.19*cex outward.
- **Side 2 (y-axis):** Rotated text. Baseline at `mgp[1] + 0.2`. Capitals
  grow ~0.57*cex OUTWARD; descenders ~0.18*cex back toward the plot (at cex 5
  they eat most of `gap.lab`; known limitation).

This asymmetry requires two correction terms for the y-axis:

| Correction | Formula | Purpose |
|------------|---------|---------|
| `ylab_cex_shift` | `0.5 * (cex_lab - 1)` | Anchors rotated ylab baseline at constant position |
| `ymgp_shift` | `0.5 * (cex_axis - 1)` | Pulls y-axis labels closer when cex_axis > 1 (las=0,1 only) |

Both are subtracted from `ylab_line_offset`. `ymgp_shift` is clamped to ≥ 0
in the title offset to prevent negative values (cex_axis < 1) from pushing
the title away.

---

## whtsbp (tick label width/height bump)

Accounts for y-axis labels wider than `mgp[2]` predicts (or x-axis labels
taller than expected under las=2/3).

```r
whtsbp_y_raw = label_width_in_lines - 0.5   # tick_label_extent() in R/tinyAxis.R
```

**Why 0.5?** Algebraically makes the title-to-label gap exactly `gap.lab`
regardless of label width:

```
gap = mgp[1] + whtsbp_y_raw - ylab_cex_shift - mgp[2] - label_width
    = gap.lab  (all other terms cancel)
```

The raw value can be negative (narrow labels). Without facets it's applied
to both margin AND title offset, so they move in lockstep. Under facets the
margin only takes positive values (measured across free-scale panels), so
they can diverge.

**Degenerate ylim:** When `diff(ylim) == 0` and `yaxb` is NULL, expand to
`ylim ± 0.5` before calling `axisTicks` to match what `plot.window` renders
(handled in `axis_usr()`).

---

## Title spacing (gap.main / gap.sub)

Layout with subtitle (side.sub = 3):
```
plot box
  ↕ gap.sub → sub baseline
  ↕ 0.6 * cex_sub (ascender)
  ↕ gap.main → main baseline
  ↕ 0.6 * cex_main (ascender) → margin edge
```

Without subtitle:
```
plot box
  ↕ gap.main → main baseline
  ↕ 0.6 * cex_main (ascender) → margin edge
```

In `draw_title()`:
```r
line_main = mgp[3] + gap_main - 0.1
# If sub present, push main up:
line_main = line_main + gap_sub + (sub_lines - 1 + 0.6) * cex_sub
```

---

## Shared computation paths

whtsbp is computed at three sites:

1. **`tinyplot.default()`** dynmar precompute: `.whtsbp_y_raw` feeds the margin
   (`par(mar = ...)`) and the title offset (`ylab_line_offset`).
2. **`draw_facet_window()`**, faceted branch: applies whtsbp to `omar`/`fmar`.
3. **`draw_facet_window()`**, no-facet `else if (dynmar)` branch: applies it
   to `omar`. This sets the FINAL margin used by `plot.window`.

All three share helpers in `R/tinyAxis.R`: `axis_tick_labels()` (which labels
to measure), `axis_usr()` (degenerate-range guard) and `tick_label_extent()`
(the `- 0.5` threshold, rotation). Change spacing logic there, not inline, or
the margin and title offset will diverge.

---

## Key gotchas

1. **strheight() is font-level, not glyph-level.** Same value for "X" and "gyp"
   at a given cex. No R API for true ascent/descent.

2. **mgp is global.** Side-specific corrections require draw-time overrides
   (line offsets, temporary `par(mgp=...)` around axis calls).

3. **The 0.5 in mgp matters for the cancellation.** Using 0.3 (ink extent)
   breaks the constant-gap invariant at large cex.

4. **recordGraphics() for resize.** Any coordinate-dependent calculation
   (strwidth, grconvertX) must replay on device resize.

5. **tpar overrides for non-par params.** User overrides like
   `tinytheme("bw", gap.main = 0.3)` go to `.tpar` (not hooks).
   `tinyplot.default()` merges them: `modifyList(.theme_def, tpar())`.

---

## Debugging technique

### Colored reference lines

The technique that cracked most positioning problems: draw colored lines at
positions predicted by your model, then see which line aligns with which text
edge.

```r
par(xpd = TRUE)
# Convert line position to user coordinates (side 2, left margin)
lh = par("csi") / par("pin")[1] * diff(par("usr")[1:2])
plot_left = par("usr")[1]
position_x = plot_left - line_number * lh
abline(v = position_x, col = "red", lty = 2)
```

### Workflow

1. **Formulate a hypothesis** ("cell center at line X" or "baseline at line X")
2. **Draw predictions** for near edge, center, far edge under that model
3. **Compare** with actual rendered text — if a line aligns with an unexpected
   edge, your anchoring model is wrong
4. **Test at cex = 1, 3, 5** — errors invisible at cex=1 become obvious at cex=5
5. **Use `box("inner", lty=2)`** to see the plot region boundary
6. **Use `box("figure", col="red")`** to see the figure region boundary

### Common traps

- The hook (`before.plot.new`) resets `par(mar)` — check what margin is active
  at draw time, not just what you set
- `strwidth("figure")` depends on device dimensions; verify pre-draw vs
  post-draw values match when margins change
- `plot.window()` re-establishes the plot region with CURRENT `par(mar)` —
  calling it after setting margins is what makes them take effect
- `axisTicks(extendrange(c(x,x), f=0.04))` produces degenerate results for
  zero-range inputs — R's internal `plot.window` expansion is different

### Useful diagnostic prints

```r
# What margin is actually active?
cat("mar:", par("mar"), "\n")
cat("pin:", par("pin"), "\n")  # plot region size in inches

# Where will the title land?
cat("mgp:", par("mgp"), "\n")
cat("csi:", par("csi"), "\n")  # one line in inches

# What labels will render?
cat("axTicks(2):", axTicks(2), "\n")

# Label width in margin lines
sw = max(strwidth(axTicks(2), "inches", cex = par("cex.axis")))
cat("label width:", sw / par("csi"), "lines\n")
```

See `dynmar-internals.md` for the full discovery scripts with annotated
output.

---

## recordGraphics and outer legends

### The "top!" problem (solved in #605)

"top!" shares `mar[3]` with the title, because the desired stacking is
title → legend → plot. (Historically the other outer legends used `oma`;
since #329 they all keep their space in `mar` too, but only "top!" has to
coexist with a title on its side. See `window-layout.md`.)

This creates a conflict with `recordGraphics`: `tinylegend`'s replay resets
`omar` to `omar_base` and adds `soma` (legend height). If `omar_base` is just
the theme baseline (~0.6), the total `mar[3]` is too small for the title.

### Key insight: `draw_facet_window` uses `dynmar_computed` directly

After `draw_legend`, `tinyplot.R` reinstates margins. But `draw_facet_window`
ignores `par("mar")` and uses `dynmar_computed` for its own `par(mar = ...)`
call. So inflating `par("mar")[3]` alone is insufficient — you must also update
`dynmar_computed[3]` so the plot region doesn't overwrite the legend.

### The solution pattern

Pass the pre-computed `dynmar_computed[3]` into the legend system as
`dynmar_title_mar`. When set:
- `tinylegend` uses `omar[3] = dynmar_title_mar + soma` (not `omar_base + soma`)
- After `draw_legend`, update `dynmar_computed[3] = par("mar")[3] - whtsbp[3]`
- The legend still sits `topmar_epsilon` (0.1 lines) above the plot via its
  inset (`measure_legend_inset()`); that epsilon no longer touches `oma`

This gives structurally identical title-to-device-edge distance:
```
distance = mar[3] - line_main = (dynmar_computed[3] + soma) - (soma + gap_main - 0.1)
         = dynmar_computed[3] - gap_main + 0.1
```
Same formula as the "right!" case: `dynmar_computed[3] - (gap_main - 0.1)`.

### Other outer legends carry their soma in `mar` too

"right!", "left!" and "bottom!" add their soma to that side's `mar`
(`apply_legend_soma()`), recorded as `legend_env$mar_added`. `dynmar_computed`
itself stays *without* it: `legend_mar()` adds it back where the margins are
reinstated after `draw_legend` and in `draw_facet_window()`, both inside
`recordGraphics()`, because the soma is re-measured on resize and is not
exactly size-invariant (e.g. under `tinytheme("clean")`).
Margins left over from a previous plot are handed back by
`reset_pending_mar()`, not guessed from magic values. See `window-layout.md`.

### Subtitle with side.sub = 3

When the subtitle sits on top, `line_sub` must also be bumped by `soma` so it
renders between the title and legend (not between the legend and plot). The
`dynmar_side(3)` return value already accounts for subtitle space, so the
total margin is correct without additional adjustment.
