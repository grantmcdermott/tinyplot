# Mapping aesthetics to variables

How `col = ~z`, `pch = ~z` etc. work (#41, #455). Code: `R/aesthetics_formula.R`.

## Why formulas

A string (`pch = "sex"`) is ambiguous with a literal value (`col = "red"`,
`pch = "a"`) and can't hold an expression. A bare name would need NSE. A formula
has neither problem, and matches `facet = ~z`. `"by"` is the only keyword.

Two-sided formulas are an error on purpose: this keeps the left-hand side free
for custom values, e.g. `pch = c(1, 16) ~ sex`.

## Rules

- `by` (after the `|`) defines groups. `col = NULL` follows `by`.
- Without a `by`, the `col` variable becomes `by` (`promote_aes_by()`), so that
  `col = ~z` and `| z` are the same thing everywhere, `facet = "by"` included.
- A discrete variable splits the data only if the type draws the aesthetic
  (`type_draws_aes()`). This is read off the arguments of its `draw` function
  (`ipch`, `ilty`, ...), so there is no list of types to maintain. The shared
  line and ribbon functions name more than they use, which is why it also asks
  `by_pch()`/`by_lty()`, and knows which line types have no symbols. So `tinyplot_add(type = "lm")` can inherit `pch = ~z`
  without fitting one line per `z`.
- Numeric variables: gradient (`col`, `bg`) or bubbles (`cex`), without a
  split. A numeric `by` that nothing shows as a gradient is a plain grouping
  variable, e.g. `y ~ time | id, col = ~z`. Missing values get
  `tpar("col.na")`, see `gradient_colors()`.
- `fill = "by"` follows `by`. `fill = 0.3`, and any default fill set by a type,
  follows `col`, or `by` if `col` is fixed.
- `| factor(z)` and `pch = ~z` count as the same variable (`same_aes_var()`).

## Base values

Grouped `pch`, `lty` and `lwd` start from (or scale around) a base value. In
order: explicit argument, ephemeral theme, persistent theme or `tpar()`, `par()`.
Read it with `get_pending_par()`, not `par()`: themes set `lty` and `lwd`
through a `before.plot.new` hook, which has not fired yet at this point (#778).

`cex = "by"` has a fixed range of 1 to 2.5 on purpose. `points()` multiplies by
`par("cex")` anyway, so a base `cex` is already respected. Starting from it
would count it twice.

## Mechanics

- **One grouping variable in total: nothing special happens.** The mapping is
  rewritten as a `by` / `"by"` input and `settings$aes` stays `NULL`. All plots
  without a formula take this path too, so they can't be affected.
- **Several:** `settings$by` becomes the observed combinations of the splitting
  variables ("cells"), and types just see more groups. `settings$aes` has:
  - `vars`: the variables by key (`"by"`, or the aesthetic that introduced it).
  - `follows`: aesthetic -> key. No entry means a constant.
  - `cells`: level codes of each variable, with the cell labels as row names.
    Always look cells up by name, as types may drop or reorder levels.
  - `vals`: values per level of the aesthetic's own variable, for the legends.
  - `ramps`: per-observation colours, resolved in the drawing loop.
- Numeric variables travel as `datapoints` columns (`aes_*`), so that they stay
  aligned if a type's data function sorts the rows. Types that build new rows
  lose them, hence `gradient_types`. Custom types get gradients by using one of these
  names; `ibg`/`icol` are then vectors. The sf method relies on `"rect"`.
- To draw something that is more than a point per row (e.g. the polygons of a
  map), keep one row per shape: pass its extent as `xmin` etc., and set
  `datapoints$z` to the row number. The draw function gets the subset as `iz`,
  and can look up the shapes with it. Don't expand the vertices into rows.
- Types in `single_by_types` compute their own fill or layout from `by`, and
  raise an error for more than one variable.
- Legends: `aes_legend_specs()` makes one per variable. Aesthetics belonging to
  another variable are drawn at a neutral value. For the fill of points, that is
  the theme's foreground (`fg`) at the plot's own transparency, so that filled symbols
  look filled in every legend.

## Layers on dodged plots

`type_jitter()` places points with the base layer's offsets. With mappings, the
layer and the base can have different groups, so `layer_offsets()` matches them
by label: on the full cell, else on `by` (centred on that group's cells). Not
covered: adding a second *boxplot* layer with a different grouping, since
`draw_boxplot()` still indexes the offsets by position.

## Not done yet

- **One path instead of two.** `y ~ x | z` is really shorthand for "group by
  `z`, with `col = ~z`", which `settings$aes` can already describe. Plots with a
  single grouping variable still take the older path, so that adding mappings
  could not change them. Merging the two would make `by` just the default
  mapping:

  | | One variable | Several |
  |---|---|---|
  | Aesthetics | `by_aesthetics()` | `by_aesthetics_mapped()` |
  | Legends | `prepare_legend()`, `prepare_legend_multi()` | `aes_legend_specs()` |
  | Gradients | `by_continuous` | `ramps` |

  The reason to do it is simpler code, not speed: expect no real change there.
  It should be an internal-only PR with all existing snapshots identical. The
  hard part is the types with their own handling of `by` (`single_by_types`) or
  `by_continuous` (violin, abline family).

  Splitting the data by group is not part of this, and has to stay: lines,
  per-group statistics, and the `draw` functions of (custom) types rely on it.
- Two-sided formulas for custom values (see "Why formulas").
- **Labellers per legend.** With several legends, a `labeller` applies to all of
  them. Titles can be named by aesthetic (`legend_title()`), but for labellers
  a named vector or list is already a dictionary of labels (see `?tinylabel`).
  One option is to read a *list* whose names are all aesthetics as one labeller
  per legend, e.g. `list(cex = ",")`.
- **Gradient fills.** Mapping `fill` to a numeric variable is ignored with a
  warning for types that draw areas. What matters is whether `z` has a single
  value per slice or shape. In order, one PR each:
  1. Strips along x for `ribbon`, `area`, `density` and `violin`, sharing one
     helper with ridge. `segmented_polygon()` is close, but assumes a flat
     baseline and colours by x. For `ribbon`/`area`, any `z` with one value per
     x works; for `density`/`violin`, only the plotted variable itself does.
     Keep the warning otherwise.
  2. One colour per shape for `polygon` and `polypath`, e.g.
     `| id, fill = ~z`. Their data have one row per vertex, so the colours have
     to be reduced to one per shape first. (`rect` has one row per shape, and
     works.) Bars and bins would need a summary of `z`.
  3. A 2D density type (`type_bkde()`, cf. #667). This is a type rather than a
     fill, since the colour is computed from x and y. A binned estimate needs
     only a few lines of base R (not `KernSmooth`), and can draw through
     `type_tile()` with a numeric `by`, as hexbin does.
