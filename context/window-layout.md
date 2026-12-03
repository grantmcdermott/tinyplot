# Window layout: staying inside the user's arrangement

How tinyplot shares the device with a user's `par(mfrow = ...)` or `layout()`
arrangement, and which graphical parameters it must never write. Read before
changing outer legends, facet arrangement, `restore.par`, or `setup_device()`.

Last checked against the code: 2026-12-02 (branch fix/layout-safe-legends).

---

## The rule

A tinyplot owns **one figure region**: whatever the next `plot.new()` gives it
(the whole device, or the current `mfrow`/`layout()` cell). It divides that
region with `mar` (and, in future, `plt`) only. It must not write:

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
  `recordGraphics()` list (`.last_legend_env` hands it from `draw_legend()` to
  `tinyplot.default()`). "top!" has its own path (`.top_legend_soma`,
  `dynmar_title_mar`); see `dynmar.md`.
- **Axis-label space next to a "left!"/"bottom!" legend** is the *base* margin
  (`legend_env$omar_base`), not `par("mar")`, which now includes the soma.
  See `measure_legend_inset()` and `draw_gradient_swatch(mar_base = )`.
- **The bottom!-legend caption** is drawn with `mtext(at = grconvertX(adj,
  "nfc", "user"))`, i.e. justified across the figure, which is what
  `mtext(outer = TRUE)` did before.
- **Faceted plots still use `oma`** (`draw_facet_window()` splits margins into
  `noma`/`nmar` and sets `par(mfrow)`), so facets do not yet work inside a
  user's layout. The split takes `ooma + omar`, so moving soma between the two
  leaves facet geometry unchanged.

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

---

## Handing margins back

A tinyplot leaves its margins (soma included) in place on exit, so that
`tinyplot_add()` and low-level calls like `abline()` draw into the same region.
The *next* plot must start from the caller's margins again:

- `arm_mar_reset(mar, plt)` stores the caller's `mar`, the device, and two
  sentinels: the `plt` and `mar` we left behind. Resets are kept per device,
  so a plot on another device in between doesn't lose this one's, and one
  only ever fires on its own device. A closed device's reset is dropped at
  the next check, and none is armed for a `file` device (closed on exit; its
  number may be reused).
- `reset_pending_mar()` restores it if either sentinel still matches. The `mar`
  sentinel covers a user `par(mfrow = ...)` in between, which moves `plt` but
  not `mar`. It runs from a prepended `before.plot.new` hook (base plots) and
  directly at the start of `tinyplot.default()`, before anything is measured.
- A user's explicit `par(mar = ...)` changes both sentinels, so it wins.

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

## Not done yet (see the plan for #329/#472)

- Facets as a `plt` grid inside the current figure instead of `mfrow` +
  `oma`. That needs per-panel `plt`/`usr` stored for `tinyplot_add()`, and an
  explicit `par(cex, mex)` in place of mfrow's automatic `cexbase` shrink
  (0.83/0.66).
- One `recordGraphics()` pass for all legends, placing each at explicit
  coordinates in a shared band, so that more than two legends can stack (#472).
