# Window layout: staying inside the user's arrangement

How tinyplot shares the device with a user's `par(mfrow = ...)` or `layout()`
arrangement, and which graphical parameters it must never write. Read before
changing outer legends, facet arrangement, `restore.par`, or `setup_device()`.

Last checked against the code: 2026-12-09 (branch feat/multi-legend-engine).

---

## The rule

A tinyplot owns **one figure region**: whatever the next `plot.new()` gives it
(the whole device, or the current `mfrow`/`layout()` cell). It divides that
region with `mar` and `plt` only. It must not write:

| Parameter | What setting it does |
|-----------|----------------------|
| `oma`, `omd`, `omi` | Forces `currentFigure = lastFigure` (the "force eject of multiple figures" rule in R's `par.c`), **even when set to its current value**. The next `plot.new()` starts a new page. |
| `mfrow`, `mfcol` | Replaces a user's `layout()` with a uniform grid. |
| `fig`, `fin` | Switches to a single explicit figure; the layout is gone (`mfg` becomes `1 1 1 1`). |
| `mfg` | Only meaningful inside the arrangement above. |

`par_safe()` (`R/utils.R`) drops all of these (plus the derived `pin`/`plt`)
from a saved `par()` list before it is restored. Use it whenever restoring a
`par(no.readonly = TRUE)` snapshot. Restoring `par(opar)` wholesale re-sets
`oma` and `mfrow` and breaks the user's arrangement.

`plt` is safe: setting it neither ejects nor advances, and the next
`plot.new()` moves on to the next cell as usual. But it is **sticky**: a later
figure keeps an explicit `plt` until `mar` is set again.

Reproduce the eject rule in base R:

```r
pdf(NULL); par(mfrow = c(2, 2)); plot(1)
par(oma = par("oma")); par("mfg")   # 2 2 2 2, i.e. jumped to the last cell
layout(matrix(1:2, 1)); plot(1); op = par(no.readonly = TRUE)
par(op); plot(2); par("mfg")        # 1 1 2 2: layout replaced by a 2x2 grid
```

---

## Outer legends live in `mar`

An outer legend's space ("soma") is added to the plot's inner margin on the
legend's side by `apply_legend_soma()` (`R/legend.R`), never to `oma`. The
legend is positioned with `legend(inset > 1)` relative to the plot region, so
its picture is the same whichever margin holds the space. In a single figure,
moving soma from `oma[k]` to `mar[k]` leaves the plot region where it was,
because both are measured in the same lines (`mex * cexbase * cin`).

Consequences to keep in mind:

- **Anything that later rewrites `mar` on the legend's side must add the soma
  back, inside `recordGraphics()`.** `apply_legend_soma()` records what it
  added on the legend env (`mar_added`, `c(b, l, t, r)`), and `legend_mar()`
  adds it to margins computed without it (`dynmar_computed`). The legend's
  replay re-measures the soma on a resize, and it is not exactly size-invariant
  (it drifts by ~0.01 lines under `tinytheme("clean")`), so a value baked into a
  plain `par(mar = ...)` call goes stale. Bind the legend env into the
  `recordGraphics()` list (`.last_legend_env` hands it from `render_legends()`
  to `tinyplot.default()`; with several legends, the first one's env, which
  owns the shared band). "top!" has its own path (`.top_legend_soma`,
  `dynmar_title_mar`); see `dynmar.md`. Its band is already in
  `dynmar_computed[3]` as first drawn (`top_added0`), so `legend_mar()` adds
  only the change since then. That change can be a whole row: a stack of
  "top!" legends goes from side by side to one row each when the plot gets
  too narrow. With a "top!" legend, the title, which sits above the band, is
  drawn in `recordGraphics()` for the same reason (other plots keep the plain
  call, which replays in C).
- **Axis-label space next to a "left!"/"bottom!" legend** is the *base* margin
  (`legend_env$omar_base`), not `par("mar")`, which now includes the soma.
  See `measure_legend_inset()` and `draw_gradient_swatch(mar_base = )`.
- **The bottom!-legend caption** is drawn with `mtext(at = grconvertX(adj,
  "nfc", "user"))`, i.e. justified across the figure, which is what
  `mtext(outer = TRUE)` did before.

- **Never overwrite `mar` on a legend side with an absolute value.** Set the
  base value first, then add the soma with `legend_mar()`. E.g. the
  `has_rhs_axis` reservation (`omar[4] = 2.1`, spineplot) runs *before*
  `legend_mar()` in `draw_facet_window()`; the other way round, the plot
  covers a "right!" legend.
- **Re-measuring after `par(mar = ...)` needs a coordinate refresh first.** R
  doesn't refresh its character-size mapping when `mar` changes, only when the
  coordinate system is next set. So `legend(plot = FALSE)` measured in between
  gets the width wrong (e.g. 9.018 vs 9.084 lines). A second legend in a
  multi-legend (`new_plot = FALSE`) hits this; `legend_outer_margins()` calls
  `par(usr = par("usr"))`, which (unlike `plot.window()`) is safe on log axes.

### Several legends: one band, one pass (#472)

All of a plot's legends are drawn by one `tinylegends(envs)` call inside one
`recordGraphics()` (`render_legends()`). `setup_legend()` builds and measures
each legend first (only the first starts the plot); `draw_legend()` is the
one-legend case and `draw_multi_legend()` the general one.

- **One band.** `legend_band_soma()` sizes a single margin band for all of
  them, and `apply_legend_soma()` applies it once, on the first env, whose
  `mar_added` the others share. Side legends ("right!", "left!") stack top to
  bottom, so the band is the widest one's soma. End legends ("bottom!",
  "top!") sit side by side if they fit in the plot's width (band = tallest),
  else one row each (band = summed heights, one `lmar`, gaps of `legend_gap`
  lines). Separate `recordGraphics()` calls per legend can't do this: each
  replays against the region the previous one left, and npc offsets measured
  for one are stale by the next. That is why the old code only managed two
  legends, by anchoring them on opposite edges.
- **Placement stays keyword + inset.** A lone, centred legend takes exactly
  the old path, so single-legend output is byte-identical. Otherwise
  `stack_legends()` turns each legend's keyword into the matching corner
  (e.g. "topleft" for a "right!" stack) and adds the stack offset (npc of the
  final plot region, measured there) to its inset. Gradient legends are drawn
  by hand, so they get a `shift` (user units) instead; their keyword must stay
  as it is, since `draw_gradient_swatch()` reads it.
- **`align`** (#663) places the whole block along the band: `"left"`,
  `"center"`, `"right"` for end legends, `"top"`, `"center"`, `"bottom"` for
  side ones, relative to the plot region at legend time, i.e. the facet
  panels' outer edges. It is stripped from the args in `build_legend_args()`
  (`legend()` has no such argument) and ignored for inner legends. Without
  it, the theme's `tpar(adj.legend)` (0 to 1) applies; `setup_legend()`
  turns either into one fraction, `legend_env$adj`, which `stack_legends()`
  uses for every position (0 = left/top, 1 = right/bottom). For end
  legends it also sets the default `title.adj` (0 or 1) in `setup_legend()`.
  A corner keyword for several legends (`"bottomright!"`) is its side
  (`"right!"`) with that corner as the default `align`.
- **Dynamic themes move the plot after the legend.** The theme's hook resets
  `mar` to the theme's own at the legend's `plot.new()`, and tinyplot()
  reinstates its computed margins afterwards, so the plot ends up in a
  different region from the one the legend was placed against.
  `stack_legends()` corrects for this (`legend_env$mar_plot`, the margins
  tinyplot() set before the legend), so aligned and stacked legends line up
  with the final plot. A lone centred legend takes the old path and is still
  off-centre by half the difference (already the case on main; see "Not done
  yet").
- **No internal `plot.new()`.** After the band is applied, `tinylegends()`
  refreshes the coordinate mapping with `par(usr = par("usr"))` and moves the
  clipping region with `clip()`, which is all the old internal `plot.new()`
  did for us. Being inside `recordGraphics()`, it runs on every replay, where
  a `plot.new()` would fire the `before.plot.new` hooks (the margin
  hand-back included) mid-redraw. At that point `usr` is the linear one
  `setup_legend()`'s `plot.new()` left, so `clip()` needs no log handling.

---

## Handing margins back

A tinyplot leaves its margins (soma included) in place on exit, so that
`tinyplot_add()` and low-level calls like `abline()` draw into the same region.
The *next* plot must start from the caller's margins again:

- `arm_mar_reset(mar)` stores the caller's `mar` and the device, and the
  recorded `refresh_pending_mar()` that follows it adds two sentinels
  describing the state we left behind: `mar` and `plt`. Resets are kept per
  device, so a plot on another device in between doesn't lose this one's, and
  one only ever fires on its own device. A closed device's reset stays until
  its number is reused, where the device check (`identical(dev.cur(), ...)`,
  which compares the device type too) and the sentinels reject it. None is
  armed for a `file` device (closed on exit; its number may be reused).
- `reset_pending_mar()` runs from a prepended `before.plot.new` hook (base
  plots) and directly at the start of `tinyplot.default()`, before anything is
  measured. Sentinels are compared with `near_equal()` (absolute 1e-8), never
  `==`: a replay leaves floating-point noise (~1e-15) in `mar`.
  - `mar` changed: the user set it, theirs wins. Do nothing.
  - Otherwise restore the caller's `mar`. That recomputes `plt`, which is right
    if nothing changed or the user moved to another cell (`par(mfrow = ...)`,
    `layout()`: `plt` and the cell move, `mar` doesn't).
  - If the live `plt` is explicit (`plt_is_explicit()`: it differs from what
    `mai`/`fin` imply) *and* differs from the `plt` sentinel, the user set a
    region (`par(plt = ...)`, `par(pin = ...)`), possibly after moving to
    another cell: put it back after restoring `mar`. Both tests are needed.
    Under an ephemeral theme our own region is explicit too
    (`restore_plot_region()`), and an explicit `plt` survives
    `par(mfrow = ...)`, so "explicit" alone would hand the themed region on.
    A cell-change test (the earlier design) misses a region set *after*
    `par(mfrow = ...)`.
  - Restoring `mar` regardless matters. Skipping it lets the next tinyplot
    start from the legend's margins, and "top!" then adds its space again
    on every plot (8.2, 12.3, 16.4, ... lines).

### Replays (window resize, `replayPlot()`, recorded plots)

Base `plot.new()` entries in the display list replay at C level and never
run R hooks. Code inside `recordGraphics()` runs in R on every replay, at any
size, so two rules follow:

- **No `plot.new()` inside `recordGraphics()`.** It would fire the hand-back
  hook part-way through a replay, using up the reset, so the next plot would
  inherit the legend's margins. A `dev.size()` check cannot guard it:
  same-size replays (`replayPlot()`, printing a recorded plot) hit it too.
  `tinylegends()` used to call `plot.new()` and filter our hook out of the
  hook list (`is_mar_reset_hook()`) around it; it now refreshes the
  coordinates without one (see "Several legends" above). (Positron's Ark
  device does not replay in R on a pane resize at all.)
- **The sentinels are refreshed at the end of every replay.** A resize
  re-measures the legend (its space shifted by ~0.02 lines on Quartz) and
  changes `plt`, so sentinels from the original draw no longer match.
  `record_mar_refresh()` records `refresh_pending_mar()` on the display list
  after the plot, so it runs last. It only updates an existing entry, never
  creates one, so a replay onto another device can't arm that device.
  Anything that changes `mar`/`plt` after a replay must refresh again:
  `print.recordedtinyplot()` does, after it resets the theme's `par`.

For the same reason, `restore_plot_region()` (#629: under an ephemeral theme,
put the drawn-into region back on exit) sets `plt` inside `recordGraphics()`,
reading it from `.saved_par_after`, which the replay has just re-recorded. A
plain `par(plt = ...)` would be recorded with the original size's values,
and a resize would end in the old region, so additions after it misalign.

### `restore.par = TRUE`

No hand-back is armed, and `restore_plot_region()` is skipped: the caller's
state comes back on exit and no additions are expected. An explicit plot
region on entry (`plt_is_explicit()`: `plt` differs from what `mai`/`fin`
imply) is put back last, after the theme rollback, because `par_safe()` has to
leave `plt` alone for the derived case. Faceted plots also restore par on exit
(their text size and panel regions), so they put an explicit region back the
same way.

### Reloading the namespace

The hook is a closure in the namespace and reads that namespace's state.
`install_mar_reset_hook()` replaces any `tinyplot_mar` hook that isn't the
current one when a reset is armed. Otherwise a hook from an earlier
`pkgload::load_all()` stays first in line, the current one is never
installed, and resets armed after the reload are never applied. Do **not**
remove the hook in `.onUnload()`: until a new reset is armed, the old hook is
what finishes one the old namespace armed (themed plot, reload, base plot).

This replaced the old `restore_margin_inner()`/`restore_margin_outer()`
heuristics, which guessed "dirty" margins from magic values (`mar[4] == 0`,
`mar[3] > 4.1`) and reset `omd` on every legend.

---

## `file =` (#426)

`setup_device()` copies the current device's `par()` to the device it opens,
via `par_safe()`, so the window arrangement is *not* carried over. A `file`
device holds exactly one tinyplot call and is closed on exit. To save several
plots or layers, users open and close the device themselves (documented
under `@param file`).

---

## Facets: a `plt` grid inside the figure

`draw_facet_window()` used to set `par(oma = noma, mar = nmar, mfrow = ...)`
and select panels with `par(mfg = ...)`, which broke any user arrangement and
replaced it on exit. Now it keeps the same `noma`/`nmar` arithmetic but treats
`noma` as a *virtual* outer margin inside the current figure region:

- `facet_plt(k, grid)` gives panel `k`'s plot region as a `plt` value: equal
  cells inside `noma`, each inset by `nmar`, exactly the regions mfrow would
  give (checked to ~1e-16 NDC on every facet snapshot). The grid spec (rows,
  columns, `noma`, `nmar`, in lines) lives in `.tinyplot_env$.facet_grid`, so
  `tinyplot_add()` finds it too (it used to read `par("mfrow")`).
- `facet_focus(k)` selects a panel. Call it via `recordGraphics()`: `plt` is a
  fraction of the figure, so a recorded literal `par(plt = )` would be wrong
  after a resize (a recorded `par(mfg = )` wasn't, being an index). The
  `layout_facets_resize` snapshot guards this: it records a faceted plot at
  one size and redraws it at another.
- mfrow's automatic text shrink (`cexbase` 0.83/0.66, mirrored by
  `cex_fct_adj`) becomes `par(cex = par("cex") * cex_fct_adj)`. Relative, not
  absolute, so inside a user's mfrow the two shrinks compound, matching the
  margins, which were measured at the user's size. Margin lines are
  `mex * cex * cin[2]` either way.

Four base-R gotchas that mfrow used to handle for us, all in `facet_focus()`
or next to `par(cex = )`:

- **`par(plt = )` leaves the user-coordinate mapping stale.** R recomputes it
  only in `plot.window()` and `par(usr = )`, so points land in the previous
  panel. Under mfrow every panel shared one `plt`, so the stale mapping was
  still right. Fix: set `usr` (to the panel's own extent, or to itself) in the
  same call as `plt`.
- **`par(usr = )` resets the tick parameters (`xaxp`/`yaxp`) as if the axes
  were linear**, which is invalid on a log axis (there the third value must
  be 1-3). The plot still draws, as `plot.window()` sets them right again, but
  restoring the saved par afterwards fails, e.g. in `tinyplot_add()` with
  "invalid value specified for graphical parameter "xaxp"". Fix: for fixed
  scales, put the previous `xaxp`/`yaxp` back in the same call. (Free scales
  are reverted to fixed on log axes anyway.)
- **`par(plt = )` doesn't move the clipping region.** R re-clips only when
  `xpd` changes, or on `plot.new()`/`par(mfg = )`, so drawing gets clipped to
  the previous panel. Fix: `clip()` to the panel's `usr` corners (`10^usr` on
  a log axis; `usr[1]` is the left edge even on a reversed axis) when `xpd` is
  `FALSE`.
- **`par(cex = )` leaves `par("csi")` and the margin-line size stale** until
  something calls `GReset()`. Re-setting `mex` to itself in the same call does.
  Without it the first panel gets the old line height.

**A behaviour change that can't be avoided: `xpd = TRUE` clips to the whole
faceted plot**, not to each panel's cell. Under mfrow each panel was its own
figure, so `xpd = TRUE` drawing stopped at the panel's cell (including its
small margins). Now the figure is the whole faceted plot, so lines or labels
drawn with `xpd = TRUE` can reach into neighbouring panels and the axis
titles. It can't be emulated: R re-clips to the figure itself whenever `xpd`
changes mid-drawing, e.g. `text(..., xpd = TRUE)`, which is what
`type_text(xpd = TRUE)` does, and what `draw_facet_box()`'s
`segments(xpd = 2)` gets (R reads `2` as `TRUE`). `xpd = NA` (device) and the
default `FALSE` (panel) are unaffected.

Byte-level check (2026-12-02): rendering every snapshot fresh on this branch
and on fix/layout-safe-legends, 645 of 646 SVGs draw the same elements under
the same clip regions. The exception is the `draw_facet_box()` clip above. The
remaining text differences are empty clip groups: the old `on.exit(par(opar))`
restored `mfg`, which forced one last re-clip.

---

## Not done yet

- A user-facing way to ask for more than two legends (e.g. legends for
  `pch` or `lty` alongside `col`; #31, #210, #455). The engine takes any
  number; only bubble plots use more than one today.
- Margin hand-back ideas still open:
  - **Make the reserved legend space size-invariant.** The post-replay
    refresh (`record_mar_refresh()`) exists because a resize re-measures the
    legend and its space drifts by ~0.02 lines, which would otherwise look
    like a user's change to `mar`. If the band reserved the same number of
    lines at any size, that refresh may be unnecessary outside ephemeral
    themes (`reinstate_plot_region()` refreshes for those anyway).
  - **Fewer places that know about the legend's share of `mar`.** The band
    now has one owner (the first legend's `mar_added`), but `legend_mar()`
    still has to be called wherever `mar` is rewritten later.
- Custom titles for each of several legends. Today only the `by` legend's
  title can be set (`legend = list(title = )`); a bubble legend's is always
  the deparsed `cex` argument, set in `prepare_legend_multi()`. To follow
  this PR (possibly with the formula-aesthetics API).
- Under dynamic themes, a lone centred `"bottom!"`/`"top!"` legend is
  centred on the theme's plot region, not the final one (e.g. ~40 px left of
  centre under `tinytheme("clean")`), and side legends likewise vertically.
  Placing every legend against the final region (start
  `legend_outer_margins()` from `legend_env$omar` rather than the hook's
  `par("mar")`) fixes it, but also moves the plot itself through the dynmar
  code and changes ~60 themed snapshots, so it needs its own PR.
- Gradient swatches at the bottom/top are drawn with `ybottom > ytop`, which
  svglite renders one swatch-height too high (overlapping the axis title in
  the SVG snapshots only; PNG and PDF are fine).
- Pairs plots (`tinyplot.data.frame()`) still use `par(mfrow = c(n, n))`, so a
  pairs plot can't sit inside a user's layout.
- Later, not tied to a PR: when `restore.par` is finally removed, its branches
  go too (skipping `restore_plot_region()`, and the `restore.par` part of the
  explicit-region restore, which facets still need).
