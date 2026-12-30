#' @title Lightweight extension of the base R plotting function
#'
#' @description
#' Enhances the base \code{\link[graphics]{plot}} function. Supported features
#' include automatic legends and facets for grouped data, additional plot types,
#' theme customization, and so on. Users can call either `tinyplot()`, or its
#' shorthand alias `plt()`.
#'
#' @md
#' @section Mapping aesthetics to variables:
#' By default, the grouping variable(s) after the `|` (i.e., `by`) determine both
#' the groups and their colours. Pass a one-sided formula to `col`, `bg`/`fill`,
#' `pch`, `lty`, `lwd` or `cex` to map that aesthetic to a variable of its own,
#' e.g. `tinyplot(y ~ x | z1, data = dat, pch = ~z2)`. The rules are as follows:
#'
#' - `by` always defines groups. If `col` is mapped to another variable, then
#'   `by` groups the data without colouring it. For example,
#'   `tinyplot(y ~ time | id, data = dat, type = "l", col = ~z)` draws one line
#'   per `id`, coloured by `z`. If there is no `by`, then `col = ~z` is the same
#'   as `y ~ x | z`.
#' - Discrete variables split the data into further groups, but only if the plot
#'   type draws that aesthetic. For example, `pch = ~z` has no effect on a
#'   regression line, so a `type = "lm"` layer ignores it.
#' - Numeric variables give a colour gradient for `col` and `bg` (supported for
#'   points, text, and simple lines), and a bubble plot for `cex` (points and
#'   text). They are treated as categories by `pch`, `lty` and `lwd`. Use
#'   `factor()` to get discrete groups in all cases. Missing values are grey in
#'   a gradient, if they are kept, e.g. with `na.action = na.pass`. See `col.na`
#'   in [`tpar`] for changing this colour.
#' - Each variable gets its own legend. A custom legend title applies to the
#'   first one.
#' - Types that derive their fill or layout from a single variable (`"tile"`,
#'   `"heatmap"`, `"hexbin"`, `"spineplot"`, and `"ridge"`) don't support
#'   additional ones.
#'
#' @param x,y the x and y arguments provide the x and y coordinates for the
#'   plot. Any reasonable way of defining the coordinates is acceptable; most
#'   likely the names of existing vectors or columns of data frames. See the
#'   'Examples' section below, or the function
#'   \code{\link[grDevices]{xy.coords}} for details. If supplied separately, `x`
#'   and `y` must be of the same length.
#' @param xmin,xmax,ymin,ymax minimum and maximum coordinates of relevant area
#'   or interval plot types. Only used when the `type` argument is one of
#'   `"rect"` or `"segments"` (where all four min-max coordinates are required),
#'   or `"pointrange"`, `"errorbar"`, or `"ribbon"` (where only `ymin` and
#'   `ymax` required alongside `x`). Can be passed as unquoted (NSE) variable
#'   names when called from the `tinyplot.formula` method, e.g. `ymin = varname`
#'   where `varname` is a variable in `data`.
#' @param by grouping variable(s). The default behaviour is for groups to be
#'   represented in the form of distinct colours, which will also trigger an
#'   automatic legend. (See `legend` below for customization options.) However,
#'   groups can also be presented through other plot parameters (e.g., `pch`,
#'   `lty`, or `cex`) by passing an appropriate `"by"` keyword; see Examples.
#'   These parameters can also be mapped to variables other than `by`; see the
#'   "Mapping aesthetics to variables" section.
#'   Note that continuous (i.e., gradient) colour legends are also supported if
#'   the user passes a numeric or integer to `by`. To group by multiple
#'   variables, wrap them with \code{\link[base]{interaction}}.
#' @param facet the faceting variable(s) that you want arrange separate plot
#'   windows by. Can be specified in various ways:
#'   - In "atomic" form, e.g. `facet = fvar`. To facet by multiple variables in
#'   atomic form, simply interact them, e.g.
#'   `interaction(fvar1, fvar2)` or `factor(fvar1):factor(fvar2)`.
#'   - As a one-sided formula, e.g. `facet = ~fvar`. Multiple variables can be
#'   specified in the formula RHS, e.g. `~fvar1 + fvar2` or `~fvar1:fvar2`. Note
#'   that these multi-variable cases are _all_ treated equivalently and
#'   converted to `interaction(fvar1, fvar2, ...)` internally. (No distinction
#'   is made between different types of binary operators, for example, and so
#'   `f1+f2` is treated the same as `f1:f2`, is treated the same as `f1*f2`,
#'   etc.)
#'   - As a two-side formula, e.g. `facet = fvar1 ~ fvar2`. In this case, the
#'   facet windows are arranged in a fixed grid layout, with the formula LHS
#'   defining the facet rows and the RHS defining the facet columns. At present
#'   only single variables on each side of the formula are well supported. (We
#'   don't recommend trying to use multiple variables on either the LHS or RHS
#'   of the two-sided formula case.)
#'   - As a special `"by"` convenience keyword, in which case facets will match
#'   the grouping variable(s) passed to `by` above.
#' @param facet.args an optional list of arguments for controlling faceting
#'   behaviour. (Ignored if `facet` is NULL.) Supported arguments are as
#'   follows:
#'   - `nrow`, `ncol` for overriding the default "square" facet window
#'   arrangement. Only one of these should be specified, but `nrow` will take
#'   precedence if both are specified together. Ignored if a two-sided formula
#'   is passed to the main `facet` argument, since the layout is arranged in a
#'   fixed grid.
#'   - `free` a logical value indicating whether the axis limits (scales) for
#'   each individual facet should adjust independently to match the range of
#'   the data within that facet. Default is `FALSE`. Separate free scaling of
#'   the x- or y-axis (i.e., whilst holding the other axis fixed) is not
#'   currently supported.
#'   - `drop` a logical value indicating whether facet levels that no
#'   observation uses should be dropped, rather than drawing an empty panel.
#'   Such levels arise from an unused factor level, or from a multi-variable
#'   facet like `~fvar1 + fvar2` whose cross-product covers combinations that
#'   the data never observe. Default is `FALSE`, i.e. the empty panels are
#'   drawn. For a two-sided (`fvar1 ~ fvar2`) grid, `drop = TRUE` cannot remove
#'   the panel outright, since the layout is a rectangle of rows by columns and
#'   doing so would misalign the panels that remain; instead the slot is kept
#'   but left blank, so that it reads as a gap rather than an empty box.
#'   - `drop.levels` a logical value indicating whether each facet should keep
#'   only the categories of a categorical axis that it actually uses. Default is
#'   `FALSE`, i.e. every facet shows the full set of categories, even those with
#'   no data in that panel. With `drop.levels = TRUE` a panel's axis is
#'   recomputed as if its data had been passed through `factor()` on its own, so
#'   the surviving categories are re-spaced evenly and no gaps are left behind.
#'   Requires free scales (`free = TRUE`), since fixed panels share a single
#'   axis and per-panel categories would misalign them. Note that this is
#'   distinct from `drop` above: `drop` removes empty *facets*, whereas
#'   `drop.levels` removes unused *categories within* a facet.
#'   - `axes` a character string for controlling which facets draw their own
#'   axes. One of `"all"` (every facet gets its own axes), `"outer"` (only the
#'   facets along the bottom and left edges of the grid, so that redundant
#'   interior axes are dropped), or `"none"` (no facet axes at all). If left
#'   unspecified (the default), the behaviour is inherited from `frame.plot`:
#'   framed plots draw axes in every facet, since each frame visually contains
#'   its own axes, while frameless plots (e.g. `tinytheme("clean2")`) draw only
#'   the outer ones. Use `axes = "outer"` to drop the interior axes while
#'   *keeping* the facet frames. Note that `axes` is ignored for free-scaled
#'   facets (`free = TRUE`), which necessarily require their own axes; the
#'   sole exception being `axes = "none"`, which is always respected.
#'   - `fmar` a vector of form `c(b,l,t,r)` for controlling the base margin
#'   between facets in terms of lines. Defaults to the value of `tpar("fmar")`,
#'   which should be `c(1,1,1,1)`, i.e. a single line of padding around each
#'   individual facet, assuming it hasn't been overridden by the user as part
#'   their global \code{\link[tinyplot]{tpar}} settings. Note some automatic
#'   adjustments are made for certain layouts, and depending on whether the plot
#'   is framed or not, to reduce excess whitespace. See
#'   \code{\link[tinyplot]{tpar}} for more details.
#'   - `labeller` a formatting function or convenience string passed to
#'   \code{\link[tinyplot]{tinylabel}} for adjusting facet titles. This is
#'   applied to the underlying facet values, i.e. before any `prefix` (below) is
#'   added, and component-wise if the facets are defined over several variables.
#'   For the latter case, a (named) list or character vector can be used to
#'   format each variable differently, e.g.
#'   `labeller = list(firm = toupper, yield = "%")`, with any variable left
#'   unnamed not formatted. While not recommended, unnamed values are matched
#'   positionally, according to the variable order in the `facet` formula
#'   specification. Note that this per-variable naming claims the same slot that
#'   a [`tinylabel`] dictionary would, so a dictionary has to be nested inside
#'   it, e.g. `labeller = list(Species = c(setosa = "SET"))`; a bare named
#'   vector is read as a per-variable mapping instead. Defaults to the value of
#'   `tpar("facet.labeller")`, which is `NULL` (no formatting).
#'   - `prefix` a logical or character value for prefixing the facet titles with
#'   a descriptive name. Pass `TRUE` to prefix with the (deparsed) facet
#'   variable name(s), e.g. `"am = 0"` instead of just `"0"`. Alternatively,
#'   pass a custom prefix name as a character value, e.g. `prefix = "Automatic"`
#'   yields `"Automatic = 0"`. Like the `labeller` argument (above), a (named)
#'   character vector or list can be used to prefix multiple facet variables,
#'   e.g. `prefix = c(am = "Automatic", vs = "V-shaped")`, with any omitted
#'   variable taking its own (deparsed) name. While not recommended, unnamed
#'   values are matched positionally, according to the variable order in the
#'   `facet` formula specification. Similarly, a single string is recycled
#'   across all facet variables. (Regardless of how they are specified, note
#'   that prefixed multi-variable facet titles are separated by commas, rather
#'   than the usual colon.) Defaults to the value of `tpar("facet.prefix")`,
#'   which is `NULL` (equivalent to `FALSE`, i.e. no prefix).
#'   - `sep` a character string separating the individual variables of a
#'   multi-variable facet title (ignored otherwise). For example, pass
#'   `sep = "\n"` to stack each variable on a separate line. Defaults to the
#'   value of `tpar("facet.sep")`, which is `NULL` and implies conditional
#'   behaviour depending on whether the combined variables are prefixed (then:
#'   `", "`) or the not (then: `":"`) for readability.
#'   - `cex`, `font`, `col`, `bg`, `border` for adjusting the facet title text
#'   and background. Default values for these arguments are inherited from
#'   \code{\link[tinyplot]{tpar}} (where they take a "facet." prefix, e.g.
#'   `tpar("facet.cex")`). The latter function can also be used to set these
#'   features globally for all `tinyplot` plots.
#' @param formula a \code{\link[stats]{formula}} that optionally includes
#'   grouping variable(s) after a vertical bar, e.g. `y ~ x | z`. One-sided
#'   formulae are also permitted, e.g. `~ y | z`. Only a single `y` and `x`
#'   variable (if any) must be specified but multiple grouping variables
#'   can be included in different ways, e.g. `y ~ x | z1:z2` or
#'   `y ~ x | z1 + z2`. (These two representations are treated as equivalent;
#'   both are parsed as `interaction(z1, z2)` internally.) If arithmetic
#'   operators are used for transforming variables, they should be wrapped in
#'   `I()`, e.g., `I(y1/y2) ~ x`. Note that the `formula` and `x` arguments
#'   should not be specified in the same call.
#' @param data a data.frame (or list) from which the variables in formula
#'   should be taken. A matrix is converted to a data frame.
#' @param type character string or call to a `type_*()` function giving the
#'   type of plot desired.
#'   - NULL (default): Choose a sensible type for the type of `x` and `y` inputs
#'     (i.e., usually `"p"`).
#'   - 1-character values supported by \code{\link[graphics]{plot}}:
#'     - `"p"` Points
#'     - `"l"` Lines
#'     - `"b"` Both points and lines
#'     - `"c"` Empty points joined by lines
#'     - `"o"` Overplotted points and lines
#'     - `"s"` Stair steps
#'     - `"S"` Stair steps
#'     - `"h"` Histogram-like vertical lines
#'     - `"n"` Empty plot over the extent of the data
#'   - `tinyplot`-specific types. These fall into several categories:
#'     - Shapes:
#'       - `"area"` / [`type_area()`]: Plots the area under the curve from `y` = 0 to `y` = f(`x`).
#'       - `"errorbar"` / [`type_errorbar()`]: Adds error bars to points; requires `ymin` and `ymax`.
#'       - `"jitter"` / [`type_jitter()`]: Jittered points.
#'       - `"pointrange"` / [`type_pointrange()`]: Combines points with error bars.
#'       - `"polygon"` / [`type_polygon()`]: Draws polygons.
#'       - `"polypath"` / [`type_polypath()`]: Draws a path whose vertices are given in `x` and `y`.
#'       - `"rect"` / [`type_rect()`]: Draws rectangles; requires `xmin`, `xmax`, `ymin`, and `ymax`.
#'       - `"ribbon"` / [`type_ribbon()`]: Creates a filled area between `ymin` and `ymax`.
#'       - `"rug"` / [`type_rug()`]: Adds a rug to an existing plot.
#'       - `"segments"` / [`type_segments()`]: Draws line segments between pairs of points.
#'       - `"text"` / [`type_text()`]: Add text annotations.
#'       - `"tile"` / [`type_tile()`]: Draws a grid of tiles, with the fill given by `by`.
#'     - Visualizations:
#'       - `"barplot"` / [`type_barplot()`]: Creates a bar plot.
#'       - `"boxplot"` / [`type_boxplot()`]: Creates a box-and-whisker plot.
#'       - `"chull"` / [`type_chull()`]: Draws convex hull(s) around grouped points.
#'       - `"density"` / [`type_density()`]: Plots the density estimate of a variable.
#'       - `"ellipse"` / [`type_ellipse()`]: Draws confidence ellipse(s) around grouped points.
#'       - `"heatmap"` / [`type_heatmap()`]: Draws a grid of tiles, optionally rescaling the fill along one axis.
#'       - `"hexbin"` / [`type_hexbin()`]: Creates a hexagonal bin plot, a 2D analogue of a histogram.
#'       - `"histogram"` / [`type_histogram()`]: Creates a histogram of a single variable.
#'       - `"qq"` / [`type_qq()`]: Creates a quantile-quantile plot.
#'       - `"ridge"` / [`type_ridge()`]: Creates a ridgeline (aka joy) plot.
#'       - `"spineplot"` / [`type_spineplot()`]: Creates a spineplot or spinogram.
#'       - `"violin"` / [`type_violin()`]: Creates a violin plot.
#'     - Models:
#'       - `"loess"` / [`type_loess()`]: Local regression curve.
#'       - `"lm"` / [`type_lm()`]: Linear regression line.
#'       - `"glm"` / [`type_glm()`]: Generalized linear model fit.
#'       - `"spline"` / [`type_spline()`]: Cubic (or Hermite) spline interpolation.
#'     - Functions:
#'       - [`type_abline()`]: line(s) with intercept and slope.
#'       - [`type_hline()`]: horizontal line(s).
#'       - [`type_vline()`]: vertical line(s).
#'       - [`type_function()`]: arbitrary function.
#'       - [`type_summary()`]: summarize `y` by unique values of `x`.
#' @param legend one of the following options:
#'    - NULL (default), in which case the legend will be determined by the
#'    grouping variable. If there is no group variable (i.e., `by` is NULL) then
#'    no legend is drawn. If a grouping variable is detected, then an automatic
#'    legend is drawn to the _outer_ right of the plotting area. Note that the
#'    legend title and categories will automatically be inferred from the `by`
#'    argument and underlying data.
#'    - A convenience string indicating the legend position. Supported keywords:
#'      - Standard position keywords from base `legend()`, e.g. `"right"`,
#'        `"topleft"`, `"bottom"`, etc.
#'      - Outer positions via a trailing `"!"`, e.g. `"right!"`, `"topleft!"`,
#'        or `"bottom!"`. This places the legend _outside_ the plotting area and
#'        adjusts the margins accordingly.
#'      - `"direct"`: places text labels at the last point of each group's data,
#'        coloured to match. Best suited to line-based plots with x-sorted data,
#'        where "last" corresponds to "rightmost". The right margin is
#'        automatically expanded to prevent clipping. Requires discrete groups
#'        via `by`. For faceted plots, labels are drawn in each panel for the
#'        groups present there. Supports additional arguments when passed
#'        via `legend(...)`:
#'        - `nudge_x`, `nudge_y`: numeric vectors of per-group offsets in data
#'          units. Recycled to the number of groups. Supports named vectors
#'          for targeted adjustment, e.g.
#'          `nudge_y = c("Group A" = -10, "Group B" = 20)`.
#'        - `repel`: if `TRUE`, automatically separates overlapping labels
#'          vertically. If a positive number, sets the minimum gap between
#'          labels in data units.
#'      - `"none"`: turns off legend printing.
#'    - Logical value, where TRUE corresponds to the default case above (same
#'    effect as specifying NULL) and FALSE turns the legend off (same effect as
#'    specifying "none").
#'    - A list or, equivalently, a dedicated `legend()` function with supported
#'    legend arguments, e.g. "bty", "horiz", and so forth. To suppress the
#'    legend title, set `title = NULL` or `title = FALSE`, e.g.
#'    `legend = list(title = FALSE)`. If there are several legends, a title goes
#'    with the first of them. To set each one's title, name them by aesthetic
#'    (or `by`), e.g. `legend = list(title = c(by = "Foo", cex = "Bar"))`; use a
#'    list to turn off individual titles, e.g. `title = list(cex = FALSE)`.
#'    For the outer positions `"bottom!"` and `"top!"`, the tinyplot-specific
#'    `align` argument places the whole legend along the plot (or facet panels):
#'    `"left"`, `"center"` (default) or `"right"`, e.g. `legend = list("bottom!",
#'    align = "left")`, which also left-justifies the legend title (override with
#'    `title.adj`). Likewise for `"right!"` and `"left!"`, with `"top"`,
#'    `"center"` or `"bottom"`.
#'    A theme (or `tpar()`) can set the default via the numeric `adj.legend`
#'    parameter (`0` = left/top, `0.5` = centre, `1` = right/bottom).
#'    When a plot has more than one legend (e.g., a `by` grouping plus bubble
#'    sizes), they share the outer margin and `align` places them as a block.
#' @param main a main title for the plot, see also `title`.
#' @param sub a subtitle for the plot.
#' @param cap a caption for the plot, drawn at the bottom. Useful for
#'   annotations like data sources. Best paired with a dynamic
#'   \code{\link[tinyplot]{tinytheme}}. For the default theme, should be seen as
#'   a substitute for `sub`, since these two will otherwise overlap. Appearance
#'   can be customized via \code{\link[tinyplot]{tpar}} parameters `adj.cap`,
#'   `cex.cap`, `col.cap`, `font.cap`, and `line.cap`.
#' @param xlab a label for the x axis, defaults to a description of x.
#' @param ylab a label for the y axis, defaults to a description of y.
#' @param ann a logical value indicating whether the default annotation (title
#'   and x and y axis labels) should appear on the plot.
#' @param xlim the x limits (x1, x2) of the plot. Note that x1 > x2 is allowed
#'   and leads to a reversed axis (although see the `"rev(erse)"` keyword option
#'   below). The default value, `NULL`, indicates that the range of the `finite`
#'   values to be plotted should be used. Alongside the standard length-2 vector
#'   (e.g., `xlim = c(0, 1)`), `tinyplot` supports three further convenience
#'   forms:
#'   - a single scalar (e.g. `xlim = 0`) ensures that the provided value is
#'     covered by the axis range, irrespective of the data extent.
#'   - a length-2 vector with one `NA` (e.g. `xlim = c(0, NA)`) pins the
#'     non-`NA` limit and lets the data determine the other limit.
#'   - the convenience string `"rev"` (or the longer `"reverse"`) reverses the
#'     automatically-computed axis range. This is equivalent to passing a
#'     descending vector, but without having to know the data extent in advance.
#' @param ylim the y limits of the plot. Accepts the same input forms as `xlim`.
#' @param axes logical or character. Should axes be drawn (`TRUE` or `FALSE`)?
#'   Or alternatively what type of axes should be drawn: `"standard"` (with
#'   axis, ticks, and labels; equivalent to `TRUE`), `"none"` (no axes;
#'   equivalent to `FALSE`), `"ticks"` (only ticks and labels without axis line),
#'   `"labels"` (only labels without ticks and axis line), `"axis"` (only axis
#'   line and labels but no ticks). To control this separately for the two
#'   axes, use the character specifications for `xaxt` and/or `yaxt`.
#' @param xaxt,yaxt character specifying the type of x-axis and y-axis,
#'   respectively. See `axes` for the possible values.
#' @param xaxs,yaxs character specifying the style of the interval calculation
#'   used for the x-axis and y-axis, respectively. See
#'   \code{\link[graphics]{par}} for the possible values.
#' @param xpad,ypad numeric specifying how much padding, as a fraction of the
#'   data range, should be added to each end of the axes. If `NULL` (the
#'   default), follows an automatic padding heuristic that tries to optimize for
#'   plot aesthetic depending on the axis type:
#'
#'   - numeric axis: inherited from `x/yaxs`. Under the default `x/yaxs = "r"`
#'     style, this means `0.04`, i.e. 4% padding on each end (see
#'     \code{\link[graphics]{par}}).
#'
#'   - categorical axis: behaviour depends on the glyph-type and number of
#'     unique categories, and therefore tick marks. For example, point-like
#'     glyphs with numerous (8+) categories inherit the same padding logic as a
#'     numeric axis (i.e., usually 4%). For cases with fewer unique categories,
#'     the padding will instead correspond to 25% of the gap between interior
#'     tick marks, so that the end categories aren't drawn flush against the
#'     plot frame. Note that providing an explicit `x/ylim` or setting
#'     `x/yaxs = "i"` skips this heuristic in favour of the standard numeric
#'     behaviour.
#' @param xaxb,yaxb numeric vector (or character vector, if appropriate) giving
#'   the break points at which the axis tick-marks are to be drawn. Break points
#'   outside the range of the data will be ignored if the associated axis
#'   variable is categorical, or an explicit `x/ylim` range is given.
#' @param xaxl,yaxl a function, character keyword, or dictionary (named vector
#'   or list) for formatting or (re)labelling the x- or y-axis tick labels.
#'   Passed to [`tinylabel`]; see the latter's help file for more detailed
#'   documentation and examples. Note that this is a post-processing step that
#'   affects the _appearance_ of the tick labels only; use in conjunction with
#'   `x/yaxb` if you would like to adjust the position of the tick marks too.
#' @param las numeric in `0:3` giving the orientation of the axis tick labels,
#'   following the base \code{\link[graphics]{par}} convention: `0` (parallel
#'   to the axis), `1` (always horizontal), `2` (perpendicular to the axis), or
#'   `3` (always vertical). `NULL` (the default) defers to the active theme,
#'   then to `par("las")`. Passing it here overrides both, but
#'   only for this plot; unlike `tpar(las=)` or `tinytheme(las=)` it does not
#'   persist. For rotations other than the four right angles, see `xaxr`/`yaxr`
#'   below.
#' @param xaxr,yaxr numeric giving the rotation of the x- or y-axis tick labels,
#'   in degrees counter-clockwise; `NULL` (the default) leaves them unrotated.
#'   Setting one overrides `las` for that axis alone, leaving the other axis
#'   under `las` as usual, and `0` (or any multiple of 360) counts as no
#'   rotation at all. Best paired with a dynamic theme (see `tinytheme`), since
#'   that is what resizes the margins to fit the tilted labels; under the
#'   default theme a long rotated label will be clipped unless you widen `mar`
#'   yourself. Defaults to the value of `tpar("xaxr")` / `tpar("yaxr")`, whose
#'   documentation covers this and the label-spacing caveat in more detail.
#' @param log a character string which contains `"x"` if the x axis is to be
#'   logarithmic, `"y"` if the y axis is to be logarithmic and `"xy"` or `"yx"`
#'   if both axes are to be logarithmic.
#' @param flip logical. Should the plot orientation be flipped, so that the
#'   y-axis is on the horizontal plane and the x-axis is on the vertical plane?
#'   Default is FALSE.
#' @param frame.plot a logical indicating whether a box should be drawn around
#'   the plot. Can also use `frame` as an acceptable argument alias.
#'   The default is to draw a frame if both axis types (set via `axes`, `xaxt`,
#'   or `yaxt`) include axis lines.
#' @param grid argument for plotting a background panel grid, one of:
#'    - a logical (i.e., `TRUE` to draw the grid on both axes).
#'    - a character string controlling which axes get grid lines and at what
#'      resolution. Uppercase letters (`"X"`, `"Y"`, `"XY"`) draw grid lines at
#'      the standard axis tick positions (with the latter equivalent to `TRUE`),
#'      while lowercase letters (`"x"`, `"y"`, `"xy"`) draw a finer grid with
#'      additional lines at the midpoints between ticks. (Note: the finer grid
#'      has no effect on log-scale axes, since tick positions already include
#'      intermediate values.)
#'    - a panel grid plotting function like `grid()`.
#'    - a function that draws a custom grid, e.g. `function(col, ...) abline(h =
#'      0, col = col)`. It is called once per facet, after the plot window has
#'      been set up but before the data are drawn, and again if the window is
#'      resized. The following arguments are passed on, if the function names
#'      them: `col`, `lty` and `lwd`, the grid line settings of the
#'      current theme; `ifacet`, the index of the current facet; and `sides`, the
#'      sides of this facet where axes go (1 = bottom, 2 = left), which can
#'      differ if only the outer facets have axes.
#'   Note that this argument replaces the `panel.first` and `panel.last`
#'   arguments from base `plot()` and tries to make the process more seamless
#'   with better default behaviour. The default behaviour is determined by (and
#'   can be set globally through) the value of `tpar("grid")`.
#' @param palette one of the following options:
#'    - NULL (default), in which case the palette will be chosen according to
#'    the class and cardinality of the "by" grouping variable. For non-ordered
#'    factors or strings with a reasonable number of groups, this will inherit
#'    directly from the user's default \code{\link[grDevices]{palette}} (e.g.,
#'    "R4"). In other cases, including ordered factors and high cardinality, the
#'    "Viridis" palette will be used instead. Note that a slightly restricted
#'    version of the "Viridis" palette---where extreme color values have been
#'    trimmed to improve visual perception---will be used for ordered factors
#'    and continuous variables. In the latter case of a continuous grouping
#'    variable, we also generate a gradient legend swatch.
#'    - A convenience string corresponding to one of the many palettes listed by
#'    either `palette.pals()` or `hcl.pals()`. Note that the string can be
#'    case-insensitive (e.g., "Okabe-Ito" and "okabe-ito" are both valid).
#'    - A palette-generating function. This can be "bare" (e.g.,
#'    `palette.colors`) or "closed" with a set of named arguments (e.g.,
#'    `palette.colors(palette = "Okabe-Ito", alpha = 0.5)`). Note that any
#'    unnamed arguments will be ignored and the key `n` argument, denoting the
#'    number of colours, will automatically be spliced in as the number of
#'    groups.
#'    - A vector or list of colours, e.g. `c("darkorange", "purple", "cyan4")`.
#'    If too few colours are provided for a discrete (qualitative) set of
#'    groups, then the colours will be recycled with a warning. For continuous
#'    (sequential) groups, a gradient palette will be interpolated. 
#' @param col plotting color. Character, integer, or vector of length equal to
#'   the number of categories in the `by` variable. See `col`. Note that the
#'   default behaviour in `tinyplot` is to vary group colors along any variables
#'   declared in the `by` argument. Thus, specifying colors manually should not
#'   be necessary unless users wish to override the automatic colors produced by
#'   this grouping process. Typically, this would only be done if grouping
#'   features are deferred to some other graphical parameter (i.e., passing the
#'   "by" keyword to one of `pch`, `lty`, `lwd`, or `bg`; see below.) Can also be
#'   mapped to a variable of its own with a formula, e.g. `col = ~z`; see the
#'   "Mapping aesthetics to variables" section.
#' @param pch plotting "character", i.e., symbol to use. Character, integer, or
#'   vector of length equal to the number of categories in the `by` variable.
#'   See `pch`. In addition, users can supply a special `pch = "by"` convenience
#'   argument, in which case the characters will automatically loop over the
#'   number groups. This automatic looping will begin at the default character
#'   value (i.e., that of the theme or `tpar("pch")` if set, else `par("pch")`)
#'   and recycle as necessary. If the theme sets several characters, then these
#'   are recycled instead. To vary the characters
#'   by some other variable than `by`, pass a formula, e.g. `pch = ~z`; see the
#'   "Mapping aesthetics to variables" section.
#' @param lty line type. Character, integer, or vector of length equal to the
#'   number of categories in the `by` variable. See `lty`. In addition, users
#'   can supply a special `lty = "by"` convenience argument, in which case the
#'   line type will automatically loop over the number groups. This automatic
#'   looping will begin at the default line type value (i.e., that of the theme
#'   if set, else `par("lty")`) and recycle as necessary. To vary the line type
#'   by some other variable than
#'   `by`, pass a formula, e.g. `lty = ~z`; see the
#'   "Mapping aesthetics to variables" section.
#' @param lwd line width. Numeric scalar or vector of length equal to the
#'   number of categories in the `by` variable. See `lwd`. In addition, users
#'   can supply a special `lwd = "by"` convenience argument, in which case the
#'   line width will automatically loop over the number of groups. This
#'   automatic looping will be centered at the default line width value (i.e.,
#'   that of the theme if set, else `par("lwd")`) and pad on either side of
#'   that. To vary the line width by some
#'   other variable than `by`, pass a formula, e.g. `lwd = ~z`; see the
#'   "Mapping aesthetics to variables" section.
#' @param bg background fill color for the open plot symbols 21:25 (see
#'   `points.default`), as well as ribbon and area plot types.
#'   Users can also supply either one of two special convenience arguments that
#'   will cause the background fill to inherit the automatic grouped coloring
#'   behaviour of `col`:
#'
#'   - `bg = "by"` will insert a background fill that inherits the main color
#'   mappings from `col`.
#'   - `bg = <numeric[0,1]>` (i.e., a numeric in the range `[0,1]`) will insert
#'   a background fill that inherits the main color mapping(s) from `col`, but
#'   with added alpha-transparency.
#'
#'   For both of these convenience arguments, note that the (grouped) `bg`
#'   mappings will persist even if the (grouped) `col` defaults are themselves
#'   overridden. This can be useful if you want to preserve the grouped palette
#'   mappings by background fill but not boundary color, e.g. filled points. See
#'   examples.
#'
#'   Finally, `bg` can be mapped to a variable of its own with a formula, e.g.
#'   `bg = ~z`; see the "Mapping aesthetics to variables" section. If it is
#'   `col` that is mapped to another variable than `by`, then `bg = "by"` refers
#'   to `by`, while `bg = <numeric[0,1]>` follows `col`.
#' @param fill alias for `bg`. If non-NULL values for both `bg` and `fill` are
#'   provided, then the latter will be ignored in favour of the former.
#' @param alpha a numeric in the range `[0,1]` for adjusting the alpha channel
#'   of the color palette, where 0 means transparent and 1 means opaque. Use
#'   fractional values, e.g. `0.5` for semi-transparency. Unlike the other
#'   aesthetics, it can't be mapped to a variable.
#' @param cex character expansion. A numerical vector (can be a single value)
#'   giving the amount by which plotting characters and symbols should be scaled
#'   relative to the default. Note that `NULL` is equivalent to 1.0, while `NA`
#'   renders the characters invisible. There are two additional considerations,
#'   specifically for points-alike plot types (e.g. `"p"`):
#'   
#'   - users can also supply a special `cex = "by"` convenience argument, in
#'     which case the character expansion will automatically adjust by group
#'     too. The range of this character expansion is controlled by the `clim`
#'     argument in the respective types; see [`type_points()`] for example.
#'   - mapping `cex` to a numeric variable with a formula, e.g. `cex = ~z`, will
#'     yield a "bubble" plot with its own dedicated legend. This can provide a
#'     useful way to visualize an extra dimension of the data; see Examples.
#'     (Superseded: a `cex` vector of equal length to the main `x` and `y`
#'     variables has the same effect.) Discrete variables give one size per
#'     category instead. See the "Mapping aesthetics to variables" section.
#' @param weights an optional numeric vector of observation weights, of the same
#'   length as the number of `x`,`y` coordinates. Can be passed as an unquoted
#'   (NSE) variable name when called from the `tinyplot.formula` method, e.g.
#'   `weights = varname` where `varname` is a variable in `data`. Weights are
#'   only consumed by the plot types that support them; specifically, the model
#'   fit and distribution types like [`type_lm()`] and [`type_spineplot()`].
#'   Because weights trigger a statistical transformation, a warning is emitted
#'   if this argument is supplied to a non-supported type (even though the
#'   actual weights will be ignored, regardless).
#' @param labels an optional vector of text labels for use with [`type_text()`],
#'   of length 1 or the same length as the number of `x`,`y` coordinates. Can be
#'   passed as an unquoted (NSE) variable name when called from the
#'   `tinyplot.formula` method, e.g. `labels = varname` where `varname` is a
#'   variable in `data`. Ignored by other plot types. Overrides the `labels`
#'   argument of [`type_text()`] if both are supplied.
#' @param subset,na.action,drop.unused.levels arguments passed to `model.frame`
#'   when extracting the data from `formula` and `data`.
#' @param add logical. If TRUE, then elements are added to the current plot rather
#'   than drawing a new plot window. Note that the automatic legend for the
#'   added elements will be turned off. See also [tinyplot_add], which provides
#'   a convenient wrapper around this functionality for layering on top of an
#'   existing plot without having to repeat arguments.
#' @param draw a function that draws directly on the plot canvas (before `x` and
#'   `y` are plotted). The `draw` argument is primarily useful for adding common
#'   elements to each facet of a faceted plot, e.g.
#'   \code{\link[graphics]{abline}} or \code{\link[graphics]{text}}. Note that
#'   _no_ internal checking is done for correctness; the provided argument is
#'   simply captured and evaluated as-is within `tinyplot()` and thus has
#'   access to the local definition of all variables such as `x`, `y`, etc.
#'   See Examples.
#' @param restore.par (Superseded) a logical value indicating whether the
#'   \code{\link[graphics]{par}} settings prior to calling `tinyplot` should be
#'   restored on exit. Defaults to FALSE. This is rarely needed now: `tinyplot`
#'   keeps its inner margins (`par("mar")`, e.g. with extra space for an outer
#'   legend) only until the next plot is started, which then gets the original
#'   margins back. In the meantime, annotations like
#'   \code{\link[graphics]{abline}} line up with the plot. Setting to TRUE
#'   restores the original settings on exit instead, so such annotations no
#'   longer line up. Kept for backwards compatibility, but may be deprecated in
#'   a future release. Either way, the device's window arrangement
#'   (`par("mfrow")`, \code{\link[graphics]{layout}}, outer margins) is left
#'   alone. See also [get_saved_par] to recover the original
#'   \code{\link[graphics]{par}} settings.
#' @param empty logical indicating whether the interior plot region should be
#'  left empty. The default is `FALSE`. Setting to `TRUE` has a similar effect
#'  to invoking `type = "n"` above, except that any legend artifacts owing to a
#'  particular plot type (e.g., lines for `type = "l"` or squares for
#'  `type = "area"`) will still be drawn correctly alongside the empty plot. In
#'  contrast,`type = "n"` implicitly assumes a scatterplot and so any legend
#'  will only depict points.
#' @param file character string giving the file path for writing a plot to disk.
#'   If specified, the plot will not be displayed interactively, but rather sent
#'   to the appropriate external graphics device (i.e.,
#'   \code{\link[grDevices]{png}}, \code{\link[grDevices]{jpeg}},
#'   \code{\link[grDevices]{pdf}}, or \code{\link[grDevices]{svg}}). As a point
#'   of convenience, note that any global parameters held in `(t)par` are
#'   automatically carried over to the external device and don't need to be
#'   reset (in contrast to the conventional base R approach that requires
#'   manually opening and closing the device). The device type is determined by
#'   the file extension at the end of the provided path, and must be one of
#'   ".png", ".jpg" (".jpeg"), ".pdf", or ".svg". (Other file types may be
#'   supported in the future.) The file dimensions can be controlled by the
#'   corresponding `width` and `height` arguments below, otherwise will fall
#'   back to the `"file.width"` and `"file.height"` values held in
#'   \code{\link[tinyplot]{tpar}} (i.e., both defaulting to 7 inches, and where
#'   the default resolution for bitmap files is also specified as 300
#'   DPI). Note that `file` writes a single plot: the device is closed again
#'   once the plot is drawn, so it cannot collect several plots (e.g. in a
#'   `par(mfrow = ...)` or \code{\link[graphics]{layout}} arrangement) or
#'   layers added later via [`tinyplot_add`]. For those, open and close the
#'   device yourself, e.g.
#'   `png("plots.png"); par(mfrow = c(1, 2)); plt(...); plt(...); dev.off()`.
#' @param width numeric giving the plot width in inches. Together with `height`,
#'  typically used in conjunction with the `file` argument above, overriding the
#'  default values held in `tpar("file.width", "file.height")`. If either `width`
#'  or `height` is specified, but a corresponding `file` argument is not
#'  provided as well, then a new interactive graphics device dimensions will be
#'  opened along the given dimensions. Note that this interactive resizing may
#'  not work consistently from within an IDE like RStudio that has an integrated
#'  graphics windows.
#' @param height numeric giving the plot height in inches. Same considerations as
#'  `width` (above) apply, e.g. will default to `tpar("file.height")` if not
#'  specified.
#' @param record (experimental) a logical value indicating whether the plot
#'   should be recorded and returned as a replayable
#'   \code{\link{recordedtinyplot}} object. Defaults to `FALSE`. Setting to
#'   `TRUE` allows for assignment and later recall, e.g.
#'   `myplot = tinyplot(...); myplot`. This behaviour can also be set globally
#'   via `tpar(record = TRUE)`; an explicit argument here takes precedence.
#' 
#'   Note that recording requires a device with an enabled display list (see
#'   \code{\link[grDevices]{dev.control}}). Most interactive devices enable this
#'   behaviour by default, whereas file-based devices do not. However `tinyplot`
#'   automatically enables it for any device that it opens itself via `file`,
#'   and further emits a warning if the current device is not recording.
#' @param asp the y/xy/x aspect ratio, see `plot.window`.
#' @param theme keyword string (e.g. `"clean"`) or list defining a theme. Passed
#'  on to [`tinytheme`], but reset upon exit so that the theme effect is only
#'  temporary. Useful for invoking ephemeral themes. 
#' @param ... other graphical parameters. If `type` is a character specification
#'   (such as `"hist"`) then any argument names that match those from the corresponding
#'   `type_*()` function (such as \code{\link{type_hist}}) are passed on to that.
#'   All remaining arguments from `...` can be further graphical parameters, see
#'   \code{\link[graphics]{par}}).
#'
#' @returns By default, no return value; called for the side effect of producing
#'   a plot. If `record = TRUE` (or globally via `tpar(record = TRUE)`), the
#'   plot is instead returned invisibly as a `"recordedtinyplot"` object, which
#'   can be replayed later; see \code{\link{recordedtinyplot}}.
#'
#' @details
#' Disregarding the enhancements that it supports, `tinyplot` tries as far as
#' possible to mimic the behaviour and syntax logic of the original base
#' \code{\link[graphics]{plot}} function. Users should therefore be able to swap
#' out existing `plot` calls for `tinyplot` (or its shorthand alias `plt`),
#' without causing unexpected changes to the output.
#'
#' @importFrom grDevices axisTicks adjustcolor cairo_pdf chull colorRampPalette dev.control dev.cur dev.list dev.off dev.new extendrange hcl.colors hcl.pals jpeg palette palette.colors palette.pals pdf png recordPlot svg xy.coords
#' @importFrom graphics abline arrows axis Axis axTicks box boxplot grconvertX grconvertY hist lines mtext par plot.default plot.new plot.window points polygon polypath segments rect text title
#' @importFrom utils modifyList head tail
#' @importFrom stats na.omit setNames var
#' @importFrom tools file_ext
#'
#' @examples
#' aq = transform(
#'   airquality,
#'   Month = factor(Month, labels = month.abb[unique(Month)])
#' )
#'
#' # In most cases, `tinyplot` should be a drop-in replacement for regular
#' # `plot` calls. For example:
#'
#' op = tpar(mfrow = c(1, 2))
#' plot(0:10, main = "plot")
#' tinyplot(0:10, main = "tinyplot")
#' tpar(op) # restore original layout
#'
#' # Aside: `tinyplot::tpar()` is a (near) drop-in replacement for `par()`
#'
#' # Unlike vanilla plot, however, tinyplot allows you to characterize groups
#' # using either the `by` argument or equivalent `|` formula syntax.
#'
#' with(aq, tinyplot(Day, Temp, by = Month)) ## atomic method
#' tinyplot(Temp ~ Day | Month, data = aq) ## formula method
#'
#' # (Notice that we also get an automatic legend.)
#'
#' # You can also use the equivalent shorthand `plt()` alias if you'd like to
#' # save on a few keystrokes
#'
#' plt(Temp ~ Day | Month, data = aq) ## shorthand alias
#'
#' # Use standard base plotting arguments to adjust features of your plot.
#' # For example, change `pch` (plot character) to get filled points and `cex`
#' # (character expansion) to increase their size.
#'
#' tinyplot(
#'   Temp ~ Day | Month,
#'   data = aq,
#'   pch = 16,
#'   cex = 2
#' )
#' 
#' # Use the special "by" convenience keyword if you would like to map these
#' # aesthetic features over groups too (i.e., in addition to the default
#' # colour grouping)
#' 
#' tinyplot(
#'   Temp ~ Day | Month,
#'   data = aq,
#'   pch = "by"
#' )
#' 
#' # Or, map different variables to different aesthetics via explicit formulas.
#' # For example, pass a formula to cex to create a "bubble" plot.
#' tinyplot(
#'   Temp ~ Day | Month,
#'   data = aq,
#'   cex = ~Wind # map character size to another feature in the data
#' )
#'
#' # We can add alpha transparency for overlapping points
#'
#' tinyplot(
#'   Temp ~ Day | Month,
#'   data = aq,
#'   pch = 16,
#'   cex = 2,
#'   alpha = 0.3
#' )
#'
#' # To get filled points with a common solid background color, use an
#' # appropriate plotting character (21:25) and combine with one of the special
#' # `bg`/`fill` convenience arguments.
#' tinyplot(
#'   Temp ~ Day | Month,
#'   data = aq,
#'   pch = 21,
#'   cex = ~Wind,
#'   bg = 0.3,     # a numeric in [0,1] gives a grouped fill with transparency
#'   col = "black" # override default colours; give all points a black border
#' )
#'
#' # Converting to a grouped line plot is a simple matter of adjusting the
#' # `type` argument.
#'
#' tinyplot(
#'   Temp ~ Day | Month,
#'   data = aq,
#'   type = "l"
#' )
#'
#' # Similarly for other plot types, including some additional ones provided
#' # directly by tinyplot, e.g. density plots or internal plots (ribbons,
#' # pointranges, etc.)
#'
#' tinyplot(
#'   ~ Temp | Month,
#'   data = aq,
#'   type = "density",
#'   fill = "by"
#' )
#'
#' # Facet plots are supported too. Facets can be drawn on their own...
#'
#' tinyplot(
#'   Temp ~ Day,
#'   facet = ~Month,
#'   data = aq,
#'   type = "area",
#'   main = "Temperatures by month"
#' )
#'
#' # ... or combined/contrasted with the by (colour) grouping.
#'
#' aq = transform(aq, Summer = Month %in% c("Jun", "Jul", "Aug"))
#' tinyplot(
#'   Temp ~ Day | Summer,
#'   facet = ~Month,
#'   data = aq,
#'   type = "area",
#'   palette = "dark2",
#'   main = "Temperatures by month and season"
#' )
#'
#' # Customize facets by passing a list of options to the companion `facet.args`
#' # argument. For example, here we arrange the facets in a single row and also
#' # turn off the inner axes labels to reduce redundancy.
#'
#' tinyplot(
#'   Temp ~ Day | Summer,
#'   facet = ~Month,
#'   facet.args = list(nrow = 1, axes = "outer"),
#'   data = aq,
#'   type = "area",
#'   palette = "dark2",
#'   main = "Temperatures by month and season"
#' )
#'
#' # Use a two-sided formula to arrange the facet windows in a fixed grid.
#' # LHS -> facet rows; RHS -> facet columns
#'
#' aq$hot = aq$Temp >= 75
#' aq$windy = aq$Wind >= 15
#' tinyplot(
#'   Temp ~ Day,
#'   facet = windy ~ hot,
#'   facet.args = list(prefix = TRUE), # optional
#'   data = aq
#' )
#' 
#' # (Note: The optional `prefix = TRUE` argument prepends the facet variable
#' #  names to the strip titles, making for a more informative display here.)
#'
#' # To add common elements to each facet, use the `draw` argument
#'
#' tinyplot(
#'   Temp ~ Day,
#'   facet = windy ~ hot,
#'   facet.args = list(prefix = TRUE),
#'   data = aq,
#'   draw = abline(h = 75, lty = 2, col = "hotpink")
#' )
#'
#' # The (automatic) legend position and look can be customized using
#' # appropriate arguments. Note the trailing "!" in the `legend` position
#' # argument below. This tells `tinyplot` to place the legend _outside_ the plot
#' # area.
#'
#' tinyplot(
#'   Temp ~ Day | Month,
#'   data = aq,
#'   type = "l",
#'   legend = list("bottom!", title = "Month of the year", bty = "o")
#' )
#'
#' # Use legend = "direct" to place text labels at the last point of each
#' # group's data, coloured to match. Best suited to line-based plots with
#' # x-sorted data, where "last" corresponds to "rightmost". The right
#' # margin is automatically expanded to fit the labels. Pairs well with
#' # dynamic themes for tighter margins overall.
#'
#' tinyplot(
#'   Temp ~ Day | Month,
#'   data = aq,
#'   type = "l",
#'   legend = "direct",
#'   theme = "clean2"
#' )
#'
#' # Use `nudge_x/y`` to manually adjust label positions, or `repel` to
#' # auto-separate overlapping labels:
#' tinyplot(
#'   Temp ~ Day | Month,
#'   data = aq,
#'   type = "l",
#'   legend = list("direct", nudge_y = c(May = -1, Jun = 2)),
#'   # legend = list("direct", repel = TRUE), # another option
#'   theme = "clean2"
#' )
#' 
#' # For multi-legends, you can adjust titles separately for each aesthetic.
#' tinyplot(
#'   Temp ~ Day | Month,
#'   data = aq,
#'   cex = ~Wind,
#'   legend = list(title = c(cex = "Wind (mph)"))
#' )
#'
#' # The default group colours are inherited from either the "R4" or "Viridis"
#' # palettes, depending on the number of groups. However, all palettes listed
#' # by `palette.pals()` and `hcl.pals()` are supported as convenience strings,
#' # or users can supply a valid palette-generating function for finer control
#'
#' tinyplot(
#'   Temp ~ Day | Month,
#'   data = aq,
#'   type = "l",
#'   palette = "tableau"
#' )
#'
#' # It's possible to customize the look of your plots by setting graphical
#' # parameters (e.g., via `(t)par`)... But a more convenient way is to just use
#' # built-in themes (see `?tinytheme`).
#'
#' tinyplot(
#'   Temp ~ Day | Month,
#'   data = aq,
#'   type = "b",
#'   alpha = 0.5,
#'   main = "Daily temperatures by month",
#'   sub = "Brought to you by tinyplot",
#'   cap = "Source: Base R airquality dataset",
#'   theme = "clean2"
#' )
#'
#' # For more examples and a detailed walkthrough, please see the introductory
#' # tinyplot tutorial available online:
#' # https://grantmcdermott.com/tinyplot/vignettes/introduction.html
#'
#' @rdname tinyplot
#' @export
tinyplot =
  function(x, ...) {
    UseMethod("tinyplot")
  }

#' @rdname tinyplot
#' @export
tinyplot.default = function(
    x = NULL,
    y = NULL,
    xmin = NULL,
    xmax = NULL,
    ymin = NULL,
    ymax = NULL,
    weights = NULL,
    labels = NULL,
    by = NULL,
    facet = NULL,
    facet.args = NULL,
    data = NULL,
    type = NULL,
    legend = NULL,
    main = NULL,
    sub = NULL,
    cap = NULL,
    xlab = NULL,
    ylab = NULL,
    ann = par("ann"),
    xlim = NULL,
    ylim = NULL,
    axes = TRUE,
    xaxt = NULL,
    yaxt = NULL,
    xaxs = NULL,
    xpad = NULL,
    yaxs = NULL,
    ypad = NULL,
    xaxb = NULL,
    yaxb = NULL,
    xaxl = NULL,
    yaxl = NULL,
    xaxr = NULL,
    yaxr = NULL,
    las = NULL,
    log = "",
    flip = FALSE,
    frame.plot = NULL,
    grid = NULL,
    palette = NULL,
    pch = NULL,
    lty = NULL,
    lwd = NULL,
    col = NULL,
    bg = NULL,
    fill = NULL,
    alpha = NULL,
    cex = NULL,
    add = FALSE,
    draw = NULL,
    empty = FALSE,
    restore.par = FALSE,
    file = NULL,
    width = NULL,
    height = NULL,
    record = NULL,
    asp = NA,
    theme = NULL,
    ...) {

  # Force evaluation of legend if it's a symbol to avoid downstream promise
  # issues. Let sanitize_legend handle it
  if (!missing(legend) && is.symbol(substitute(legend))) {
    legend = legend
  }

  ## A call like `grid()` must wait until the plot window is ready (#193), but
  ## should still find the user's own variables then.
  grid_expr = substitute(grid)
  if (is_plot_call(grid_expr)) {
    grid = structure(grid_expr, envir = parent.frame())
  }

  #
  ## save parameters and calls -----
  #
  par_first = get_saved_par("first")
  if (is.null(par_first)) set_saved_par("first", par())
  
  # Resolve `record`: an explicit argument wins over the tpar default.
  if (is.null(record)) record = get_tpar("record", default = FALSE)
  assert_flag(record, name = "record")

  # Validate grid only for simple values; skip for unevaluated calls like grid()
  # which are passed as language objects from tinyplot.formula via substitute(). (#193)
  if (!is.null(grid) && !is.call(grid)) {
    assert_grid(grid, null.ok = TRUE, name = "grid")
  }

  # Validate up front, rather than inside draw_facet_window(): the latter is
  # replayed by recordGraphics() on every device resize, so a warning there
  # would re-fire on each redraw.
  if (is.list(facet.args)) {
    assert_choice(
      facet.args[["axes"]],
      c("all", "outer", "none"),
      null.ok = TRUE,
      name = "facet.args$axes"
    )
    assert_labeller(facet.args[["labeller"]], name = "facet.args$labeller", list.ok = TRUE)
    assert_facet_prefix(facet.args[["prefix"]], name = "facet.args$prefix")
    assert_string(facet.args[["sep"]], null.ok = TRUE, name = "facet.args$sep")
    assert_logical(
      facet.args[["drop.levels"]],
      null.ok = TRUE, name = "facet.args$drop.levels"
    )
  }

  # save for tinyplot_add()
  assert_logical(add)
  if (!add) {
    calls = sys.calls()
    is_tinyplot_call = function(x) identical(tinyplot, try(eval(x[[1L]]), silent = TRUE))
    idx = which(vapply(calls, is_tinyplot_call, FALSE))
    if (length(idx) > 0) {
      set_environment_variable(.last_call = calls[[idx[1L]]])
    }
  }

  # A new plot starts from the margins the previous tinyplot found, not the
  # ones it left behind (e.g. with an outer legend's space). See arm_mar_reset().
  if (!add) reset_pending_mar()

  # Save current graphical parameters
  opar = par(no.readonly = TRUE)
  if (restore.par || !is.null(facet)) {
    if (!is.null(file) || !is.null(width) || !is.null(height)) {
      opar$new = FALSE # catch for some interfaces
    }
    # Restoring the window arrangement would break a user's mfrow/layout(), so
    # leave it alone (tinyplot never changes it, facets included).
    on.exit(par(par_safe(opar)), add = TRUE)
  }
  set_saved_par(when = "before", opar)

  # Catch for adding to existing facet plot: back to its panel text size etc.
  # (the panels themselves are recomputed by facet_focus() below)
  if (!is.null(facet) && add) {
    recordGraphics(
      par(par_safe(get_saved_par(when = "after"))),
      list = list(),
      env = getNamespace('tinyplot')
    )
  }

  # Ephemeral theme
  if (!is.null(theme)) {
    # Capture the outgoing theme before the ephemeral one replaces it. `opar`
    # carries base par values only, so the theme's *name* is not among them.
    ptheme = tinytheme_get()
    # tinytheme() calls init_tpar(), which wipes .tpar wholesale -- taking any
    # user tpar() settings with it. An ephemeral theme should leave no trace,
    # so snapshot the settings here and put them back on exit. (#739)
    ptpar = as.list(.tpar)
    if (is.character(theme) && length(theme) == 1) {
      tinytheme(theme)
    } else if (is.list(theme)) {
      do.call(tinytheme, theme)
    } else {
      warning('Argument `theme` must be a character of length 1 (e.g. "clean"), or a list. Ignoring.')
    }
    if (is.character(theme) && theme == "default") {
      # Reset mar to pre-theme value so legend margin adjustment isn't
      # clobbered. Only needed for "default" theme which uses hook = FALSE
      # and thus sets par(mar) immediately. (#557)
      par(mar = opar$mar)
      on.exit({
        init_tpar(rm_hook = TRUE)
        # init_tpar() wipes .tpar wholesale, so a persistent theme has to be
        # reset explicitly. (#739)
        if (!identical(ptheme, "default")) tinytheme(ptheme)
        reset_tpar(ptpar)
      }, add = TRUE)
    } else {
      dtheme = theme_default
      otheme = opar[names(dtheme)]
      # overrides that no theme sets by itself, e.g. list("clean", lty = 2)
      xtheme = if (is.list(theme)) setdiff(names(theme), names(dtheme))
      xtheme = par_safe(opar[intersect(xtheme, names(opar))])
      on.exit({
        if (length(xtheme) > 0) par(xtheme)
        if (identical(ptheme, "default")) {
          # No persistent theme was active. reset_tpar() below restores .tpar
          # wholesale, so all that is left here is to drop the ephemeral
          # theme's hooks and hand the user's own par settings back directly.
          init_tpar(rm_hook = TRUE)
          upar = otheme[!is.na(names(otheme))]
          if (length(upar) > 0) par(upar)
        } else {
          # A persistent theme *was* active, so restore it by name. We must
          # not splat `opar` on top: those are the theme's pre-hook par values,
          # so passing them back as overrides would clobber the very theme we
          # are restoring. (#739)
          tinytheme(ptheme)
        }
        reset_tpar(ptpar)
        # Keep the drawn-into region for later additions (#629) -- unless
        # restore.par = TRUE, which promises the caller's state on exit and
        # expects no additions.
        if (!restore.par) restore_plot_region(opar[["mar"]])
      }, add = TRUE)
    }
  }

  # restore.par = TRUE or facets (both restore par on exit) and an explicit
  # plot region on entry (par(plt = ...) or par(pin = ...)): par_safe() leaves
  # plt alone, so that a margin-derived region doesn't follow the user into
  # the next layout cell. An explicit one should come back, as base R keeps it
  # until mar is next set. Registered after the theme rollback above, which
  # resets mar, so that it runs after it.
  if ((restore.par || !is.null(facet)) && plt_is_explicit(opar)) {
    on.exit(par(plt = opar[["plt"]]), add = TRUE)
  }

  #
  ## settings container -----
  #

  dots = list(...)

  # resolve any axis-reversal keyword (e.g. xlim = "reverse") into a flag, and
  # reset the limit to NULL so the normal auto-range path runs (see lim.R)
  .revx = sanitize_lim_rev(xlim, "xlim")
  xlim = .revx[["lim"]]; rev_x = .revx[["rev"]]
  .revy = sanitize_lim_rev(ylim, "ylim")
  ylim = .revy[["lim"]]; rev_y = .revy[["rev"]]

  settings_list = list(
    # save call to check user input later
    call          = match.call(),

    # save to file & device dimensions
    file          = file,
    width         = width,
    height        = height,
    record        = record,

    # deparsed input for use in labels
    by_dep        = deparse1(substitute(by)),
    cex_dep       = if (!is.null(cex)) deparse1(substitute(cex)) else NULL,
    facet_dep     = deparse1(substitute(facet)),
    x_dep         = if (is.null(x))    NULL else deparse1(substitute(x)),
    xmax_dep      = if (is.null(xmax)) NULL else deparse1(substitute(xmax)),
    xmin_dep      = if (is.null(xmin)) NULL else deparse1(substitute(xmin)),
    y_dep         = if (is.null(y))    NULL else deparse1(substitute(y)),
    ymax_dep      = if (is.null(ymax)) NULL else deparse1(substitute(ymax)),
    ymin_dep      = if (is.null(ymin)) NULL else deparse1(substitute(ymin)),

    # types
    type          = type,
    type_data     = NULL,
    type_draw     = NULL,
    type_name     = NULL,

    # type-specific settings
    aes           = NULL,  # mapped aesthetics; see sanitize_aes()
    aes_vars      = NULL,
    legend_specs  = NULL,
    legend_titles = NULL,  # custom titles by aesthetic; see legend_title()
    bubble        = FALSE,
    bubble_pch    = NULL,
    bubble_alpha  = NULL,
    bubble_bg_alpha = NULL,
    ygroup        = NULL,  # for type_ridge()

    # data points and labels
    x             = x,
    xmax          = xmax,
    xmin          = xmin,
    xlab          = xlab,
    xlabs         = NULL,
    y             = y,
    ymax          = ymax,
    ymin          = ymin,
    ylab          = ylab,
    ylabs         = NULL,
    weights       = weights,
    labels        = labels,
    weights_used  = FALSE, # set TRUE by type_data() functions that consume weights

    # axes
    axes          = axes,
    xaxt          = xaxt,
    xaxb          = xaxb,
    xaxl          = xaxl,
    xaxr          = xaxr,
    xaxs          = xaxs,
    xpad          = xpad,
    yaxt          = yaxt,
    yaxb          = yaxb,
    yaxl          = yaxl,
    yaxr          = yaxr,
    yaxs          = yaxs,
    ypad          = ypad,
    las           = las,
    frame.plot    = frame.plot,
    xlim          = xlim,
    ylim          = ylim,
    rev_x         = rev_x,
    rev_y         = rev_y,

    # flags to check user input (useful later on)
    null_by       = is.null(by),
    null_xlim     = is.null(xlim),
    null_ylim     = is.null(ylim),
    # raw spec of a partial limit, for free facets to re-resolve per panel
    xlim_partial  = if (is_partial_lim(xlim)) xlim else NULL,
    ylim_partial  = if (is_partial_lim(ylim)) ylim else NULL,
    # per-panel categories under facet.args$drop.levels; see facet_relevel()
    facet_labs    = NULL,
    # when palette functions need pre-processing this check raises error
    null_palette  = tryCatch(is.null(palette), error = function(e) FALSE),
    x_by          = identical(x, by), # for "boxplot", "spineplot" and "ridge"

    # unevaluated expressions with side effects
    draw          = substitute(draw),
    data          = data, # for facet formulas passed to the default method
    facet         = facet,
    facet.args    = facet.args,
    palette       = substitute(palette),
    legend        = if (add) FALSE else substitute(legend),

    # aesthetics
    lty           = lty,
    lwd           = lwd,
    col           = col,
    bg            = bg,
    log           = log,
    fill          = fill,
    alpha         = alpha,
    cex           = cex,
    pch           = if (is.null(pch)) get_tpar("pch", default = NULL) else pch,

    # ribbon.alpha overwritten by some type_data() functions
    # sanitize_ribbon_alpha: returns default alpha transparency for ribbon-type plots
    ribbon.alpha  = sanitize_ribbon_alpha(NULL),

    # misc
    add           = add,
    by            = by,
    cap           = cap,
    dodge         = NULL,
    dots          = dots,
    flip          = flip,
    lighten       = TRUE, # area types may override via their type_data() fn
    group_offsets = NULL,
    offsets_axis  = NULL,
    sub           = sub,
    # Two distinct type-declared slots; keep them that way:
    #  - type_info:  rendering payload passed from type_data() to type_draw(),
    #                consumed per group inside draw_<type>() only.
    #  - type_hints: semantic behaviour properties that a type declares (in its
    #                type_data() fn) for the *generic* pipeline to read. Never
    #                read inside a draw_<type>().
    type_info     = list(),
    type_hints    = NULL
  )

  settings = new.env()
  list2env(settings_list, settings)

  #
  ## devices and files -----
  #
  # Write plot to output file or window with fixed dimensions
  setup_device(settings)
  if (!is.null(settings$file)) on.exit(dev.off(), add = TRUE)


  #
  ## sanitize arguments -----
  #

  # extract legend_args from dots
  if ("legend_args" %in% names(dots)) {
    settings$legend_args = settings$dots[["legend_args"]]
    settings$dots$legend_args = NULL # avoid passing both directly and via ...
  } else {
    settings$legend_args = list(x = NULL)
  }
  # ditto for the variables behind mapped aesthetics, e.g. pch = ~z
  if (length(dots[["aes_vars"]]) > 0L) settings$aes_vars = dots[["aes_vars"]]
  settings$dots$aes_vars = NULL
  # name of the `by` variable, regardless of any custom legend title
  settings$by_lab = settings$legend_args[["title"]] %||% settings$by_dep
  # normalize legend position up front so downstream code can read
  # legend_args[["x"]] directly (idempotent: guarded inside sanitize_legend).
  # Use settings$legend (captured via substitute()) rather than the raw
  # `legend` promise, since the latter may be an unevaluated call like
  # `legend("bottom!", ...)` that would error if forced by is.null() etc.
  # Skip when add=TRUE: no new legend is drawn in add-mode, and
  # settings$legend is coerced to FALSE which sanitize_legend would
  # spuriously normalize to the "right!" default.
  if (!isTRUE(add)) {
    settings$legend_args = sanitize_legend(settings$legend, settings$legend_args)
    # separate titles for several legends, e.g. title = c(by = "A", cex = "B")
    settings$legend_titles = get_legend_titles(settings$legend_args[["title"]])
  }

  # alias: bg = fill
  if (is.null(bg) && !is.null(fill)) settings$bg = fill

  # aesthetics mapped with a formula: `col = ~z` doubles as the main grouping
  # variable if there isn't one
  promote_aes_by(settings)

  # validate types and returns a list with name, data, and draw components
  sanitize_type(settings)
  
  # standardize axis arguments and returns consistent axes, xaxt, yaxt, frame.plot
  sanitize_axes(settings)

  # generate appropriate axis labels based on input data and plot type
  sanitize_xylab(settings)

  # palette default
  if (is.null(settings$palette)) {
    settings$palette = get_tpar("palette", default = NULL)
  }

  # by: coerce character groups to factor
  if (!settings$null_by && is.character(settings$by)) {
    settings$by = factor(settings$by)
  }

  # flag if x==by, currently only used for 
  # 


  # facet: parse facet formula and prepares variables when facet==by
  sanitize_facet(settings)

  # aesthetics mapped to variables other than `by`: from here on, `by` is the
  # combination of all the variables that split the data
  sanitize_aes(settings)

  # x / y processing
  # convert characters to factors
  # set x automatically when omitted (ex: rect)
  # set y automatically when omitted (ex: boxplots)
  # combine x, y, xmax, by, facet etc. into a single `datapoints` data.frame
  sanitize_datapoints(settings)


  #
  ## transform datapoints using type_data() -----
  #

  if (!is.null(settings$type_data)) {
    settings$type_data(settings, ...)
  }

  # Validate any hints the type just declared. Has to happen here rather than in
  # sanitize_type(), which runs before type_data() and so sees no hints yet.
  assert_type_hints(settings$type_hints)

  # Warn if weights were supplied but the plot type ignored them. This is a
  # deliberate exception to how other unconsumed top-level args (e.g.
  # xmin/xmax/ymin/ymax) are silently dropped: a missing ribbon is visually
  # obvious, but ignored weights produce a normal-looking yet statistically
  # wrong plot. Consuming types opt in by setting `weights_used`, so new
  # weight-aware types are covered automatically (#332).
  if (!is.null(settings$weights) && !isTRUE(settings$weights_used)) {
    warning(
      "`weights` were supplied but are ignored by this plot type.",
      call. = FALSE
    )
  }

  # ensure axis aligment of any added layers
  if (!add) {
    # cleared here and repopulated by facet_relevel() below, so that a layer
    # cannot inherit per-panel category maps from an earlier plot
    set_environment_variable(.facet_labs = NULL)
    assign("xlabs_orig", settings[["xlabs"]], envir = get(".tinyplot_env", envir = parent.env(environment())))
    assign(".group_offsets", settings[["group_offsets"]], envir = get(".tinyplot_env", envir = parent.env(environment())))
    set_environment_variable(.offset_groups = offset_groups(settings))
    assign(".offsets_axis", settings[["offsets_axis"]], envir = get(".tinyplot_env", envir = parent.env(environment())))
  } else {
    align_layer(settings)
  }

  # flip -> swap x and y after type_data, except for boxplots (which has its own bespoke flip logic)
  flip_datapoints(settings)


  #
  ## bubble plot -----
  #
  
  # Transform cex values for bubble charts. Handles size transformation, legend
  # gotchas, and aesthetic sanitization.
  # Currently limited to "p" and "text" types, but could expand to others.
  bubble(settings)


  #
  ## axis breaks and limits -----
  #
  
  # do this after computing yaxb because limits will depend on the previous calculations
  if (!add) {
    lim_args(settings)
  }

  #
  ## facets: count -----
  #

  # facet_layout processes facet simplification, attribute restoration, and layout
  facet_layout(settings)

  # free facets: optionally re-level each panel's categorical axis to the
  # categories it actually uses (facet.args$drop.levels). Runs after the layout,
  # so that `facet` has its final levels and the per-panel maps line up with the
  # panel indices.
  facet_relevel(settings)


  #
  ## aesthetics by group -----
  #
  
  by_aesthetics(settings)


  #
  ## legends -----
  #
  
  prepare_legend(settings)

  #
  ## make settings available in the environment directly -----
  #

  env2env(settings, environment())

  #
  ## per-call tick label orientation -----
  #
  # A theme sets its own las at plot.new(), so ours is appended after its hook
  # (last appended runs last). The direct par() covers add = TRUE, which fires
  # no plot.new(). Undone on exit, so the override stays per-call. (#353)
  #
  if (!is.null(las)) {
    .las_old = par("las")
    .las_hook = function() par(las = las)
    setHook("before.plot.new", .las_hook, action = "append")
    on.exit({
      .hks = getHook("before.plot.new")
      .keep = !vapply(.hks, identical, logical(1), .las_hook)
      setHook("before.plot.new", .hks[.keep], action = "replace")
      # par() would *open* a device if none is left (e.g. after `file=`)
      if (!is.null(dev.list())) par(las = .las_old)
    }, add = TRUE)
    par(las = las)
  }

  #
  ## dynmar: compute margins up front -----
  #
  # Under dynmar themes, compute the full margin once before any drawing.
  # theme_mar (from the theme) is the baseline padding; dynmar_side() adds
  # space for ticks, axis labels, main, and sub. whtsbp adds tick-label
  # width/height for horizontal y-labels or vertical x-labels.
  # For outer legends ("bottom!", "left!", etc.), the theme padding on the
  # legend's side is dropped; the legend adds its own space to that side's mar
  # once measured (see legend_mar()).
  #
  dynmar_computed = NULL
  .whtsbp = c(0, 0, 0, 0)
  if (!add && isTRUE(get_tpar("dynmar"))) {
    .side.sub = get_tpar("side.sub", default = 3)
    # Read the theme's intended mar. Also build a tpars list from the theme
    # definition so dynmar_side uses theme mgp/tcl/las (which aren't in
    # par() yet since the before.plot.new hook hasn't fired).
    .tinytheme = tinytheme_get()
    .theme_def = get_theme_def(.tinytheme)
    if (identical(.theme_def, theme_default)) .theme_def = NULL
    .theme_mar = if (!is.null(.theme_def[["mar"]])) .theme_def[["mar"]] else par("mar")
    .tpars = if (!is.null(.theme_def)) modifyList(.theme_def, tpar()) else tpar()
    # Merge pending before.plot.new hook values into .tpars so user
    # overrides passed via tinytheme(..., las = 2) (or tpar(...)) are
    # visible to dynmar_side()/whtsbp before plot.new fires. Without this,
    # user overrides for par-level values (las, cex.lab, mgp, tcl, etc.)
    # are queued in hook closures and unreachable from par() at this point.
    .pending_hooks = get_environment_variable(".tpar_hooks")
    for (.h in .pending_hooks) {
      .bp = environment(.h)[["base_par"]]
      if (is.list(.bp)) .tpars = modifyList(.tpars, .bp)
    }
    # runs before plot.new(), so the las hook hasn't fired and par() is stale
    if (!is.null(las)) .tpars[["las"]] = las
    if (!is.null(.tpars[["mar"]])) .theme_mar = .tpars[["mar"]]

    # Tick-label cex is per-side (cex.xaxs/cex.yaxs), each falling back to the
    # shared cex.axis. Measuring both axes with cex.axis alone clips the x
    # labels and leaves dead whitespace on the y when the two differ.
    .cex_xaxs = get_tpar(c("cex.xaxs", "cex.axis"), tpar_list = .tpars, default = 1)
    .cex_yaxs = get_tpar(c("cex.yaxs", "cex.axis"), tpar_list = .tpars, default = 1)
    .cex_lab = get_tpar(c("cex.ylab", "cex.lab"), tpar_list = .tpars, default = 1)
    .las = get_tpar("las", tpar_list = .tpars, default = par("las"))
    .ymgp_shift = if (.las %in% c(0L, 1L)) 0.5 * (.cex_yaxs - 1) else 0
    .ylab_cex_shift = 0.5 * (.cex_lab - 1)

    # Detect outer-legend sides (order: bottom, left, top, right).
    .lgnd_pos = settings$legend_args[["x"]]
    .outer_sides = c(
      grepl("bottom!$", .lgnd_pos),
      grepl("left!$",   .lgnd_pos),
      grepl("top!$",    .lgnd_pos),
      grepl("right!$",  .lgnd_pos)
    )

    # Types that suppress the standard axes (xaxt/yaxt = "n") only because they
    # draw their own in the same place (e.g. spineplot category + numeric labels
    # via spine_axis(); ridge y-axis category labels via tinyAxis()). Their
    # tick-row margin must still be reserved, else the self-drawn labels clip --
    # or, under las 0/1 where mar is further shifted, error -- when xlab/ylab = NA
    # makes label_extent = 0 (#635, #650). Types declare this via the
    # `draws_own_axes` hint (see type_spineplot(), type_ridge()).
    .draws_own_axes = isTRUE(type_hints[["draws_own_axes"]])

    .dyn = c(
      dynmar_side(1, xlab, main = main, sub = sub,
                  cap = if (.outer_sides[1]) NULL else cap,
                  side.sub = .side.sub,
                  axis_on = .draws_own_axes ||
                    (!identical(xaxt, "none") && !identical(xaxt, "n")),
                  tpars = .tpars),
      dynmar_side(2, ylab,
                  axis_on = .draws_own_axes ||
                    (!identical(yaxt, "none") && !identical(yaxt, "n")),
                  tpars = .tpars),
      dynmar_side(3, NULL, main = main, sub = sub, side.sub = .side.sub,
                  tpars = .tpars),
      dynmar_side(4, NULL, tpars = .tpars)
    )
    if (.ymgp_shift > 0) .dyn[2] = .dyn[2] - .ymgp_shift
    # Drop the theme's baseline padding on outer-legend sides so the plot
    # region meets the legend's space flush. Only .theme_mar is zeroed — the
    # axis-driven bumps in .dyn (tick rows, axis labels, main/sub) are kept
    # so that "left!" and "bottom!" legends don't collide with axis content.
    # The legend's own space is added to these sides once it has been
    # measured (see legend_mar() below). Exception: "top!" shares mar[3] with
    # the title, so keep the baseline padding there.
    .outer_sides_flush = .outer_sides & c(TRUE, TRUE, FALSE, TRUE)
    .theme_mar[.outer_sides_flush] = 0

    # whtsbp uses strwidth(units="figure") + grconvertX("nfc" → "lines"),
    # both of which give device-default font metrics without requiring
    # plot.new()/plot.window() first. A preparatory plot.new() here would
    # advance par("mfg") (breaking mfrow layouts) and create a blank page
    # in IDE plot panes (Positron). Left/bottom/top margin sizing for
    # title alignment is handled later by draw_legend or the no-legend
    # path's own plot.new(), after which the margins are reinstated
    # via dynmar_computed + .whtsbp before draw_title runs.

    # Compute whtsbp (tick-label width/height bump). Read `las` from .tpars
    # (the theme definition) rather than par() — par("las") isn't set to the
    # theme's intended value until the before.plot.new hook fires, but this
    # block runs before that. Pass the per-side cex to strwidth so measurements
    # reflect the intended text size (par("cex.axis") isn't set yet either).
    .whtsbp = c(0, 0, 0, 0)
    .whtsbp_y_raw = 0
    .whtsbp_x_raw = 0
    .las = get_tpar("las", tpar_list = .tpars, default = par("las"))
    # Same reasoning for the log state: par("xlog")/par("ylog") still describe
    # the previous plot on this device until plot.window() runs, which is after
    # this block. Read the user's `log` argument instead (#725).
    .xlog = grepl("x", log, fixed = TRUE)
    .ylog = grepl("y", log, fixed = TRUE)
    # A flipped boxplot draws the x variable up the side and the y variable
    # along the bottom, so a rotation has to be measured against the side its
    # labels actually land on. (The las branches below keep indexing 1/2
    # directly, as they always have; that asymmetry is pre-existing.)
    .xside = if (identical(type, "boxplot") && isTRUE(flip)) 2L else 1L
    .yside = if (identical(type, "boxplot") && isTRUE(flip)) 1L else 2L
    # A rotation always needs its own measurement, whatever `las` says: las
    # only reaches the perpendicular case, and that is srt = 90 (x) / 0 (y).
    if (!is.null(yaxr) || .las %in% 1:2) {
      yaxlabs = axis_tick_labels(
        y_axis_labels(type, y, ylabs, xlabs, flip),
        lim = ylim, axb = yaxb, axl = yaxl, log = .ylog,
        cex = .cex_yaxs
      )
      if (!is.null(yaxr)) {
        .whtsbp_y_raw = tick_label_extent(yaxlabs, cex = .cex_yaxs,
                                          srt = yaxr, side = .yside)
        .whtsbp[.yside] = .whtsbp_y_raw
      } else {
        .whtsbp_y_raw = tick_label_extent(yaxlabs, cex = .cex_yaxs)
        .whtsbp[2] = .whtsbp_y_raw
      }
    }
    if (!is.null(xaxr) || .las %in% 2:3) {
      xaxlabs = axis_tick_labels(
        x_axis_labels(xlabs),
        lim = xlim, axb = xaxb, axl = xaxl, log = .xlog,
        cex = .cex_xaxs
      )
      if (!is.null(xaxr)) {
        .whtsbp_x_raw = tick_label_extent(xaxlabs, cex = .cex_xaxs,
                                          srt = xaxr, side = .xside)
        .whtsbp[.xside] = .whtsbp_x_raw
      } else {
        .whtsbp_x_raw = tick_label_extent(xaxlabs, cex = .cex_xaxs)
        .whtsbp[1] = .whtsbp_x_raw
      }
    } else if (.xside == 1L && !identical(xaxt, "none") && !identical(xaxt, "n")) {
      # Horizontal multi-line x labels hang below the tick row (see tinyAxis()).
      # Reserve the extra lines in the base margin, so the facet branches of
      # draw_facet_window() inherit them via dynmar_computed, and push the xlab
      # down by the same amount via .whtsbp_x_raw (-> .side1_raw).
      # Only categories or a labeller can put a newline in a label, so plain
      # numeric ticks skip the measurement.
      if (!is.null(xlabs) || !is.null(xaxl)) {
        xaxlabs = axis_tick_labels(
          x_axis_labels(xlabs),
          lim = xlim, axb = xaxb, axl = xaxl, log = .xlog,
          cex = .cex_xaxs
        )
        .whtsbp_x_raw = tick_label_extra_lines(xaxlabs, cex = .cex_xaxs)
        .dyn[1] = .dyn[1] + .whtsbp_x_raw
      }
    }
    # A tilted label also leans along its axis, off the end of the plot region.
    # That lean lands in the *adjacent* margin, so widen whichever one it would
    # otherwise overrun. max() rather than +: the lean shares the margin with
    # the tick labels and axis title already sitting there.
    # The lean lands in the two margins flanking the labels' own side. It goes
    # into .dyn -- the base margin -- and deliberately not into .whtsbp, which
    # downstream reads as "how far the tick labels reach" when placing the axis
    # titles. Widening .whtsbp would push those titles out by the whole lean,
    # even though the lean sits at one end of the margin and the title is
    # centred, so the two never actually meet. Growing the base margin instead
    # moves the plot edge over and lets the title keep its own spacing.
    #
    # Only the shortfall is added: the tick labels and axis title already
    # reserve .dyn + .whtsbp on that side, and the lean can share it.
    .flank = function(side) if (side %in% c(1L, 3L)) c(2L, 4L) else c(1L, 3L)
    .add_lean = function(dyn, ovh, sides) {
      for (i in 1:2) {
        need = ovh[i] - (dyn[sides[i]] + .whtsbp[sides[i]])
        if (is.finite(need) && need > 0) dyn[sides[i]] = dyn[sides[i]] + need
      }
      dyn
    }
    # Panel extent in lines, from the margins settled so far, so the lean can be
    # measured against how far the end ticks actually sit from the edge.
    .span = function(axis) {
      fin = par("fin")[if (axis == "x") 1L else 2L]
      m = .theme_mar + .dyn
      pad = if (axis == "x") m[2L] + m[4L] + .whtsbp[2L] + .whtsbp[4L]
            else m[1L] + m[3L] + .whtsbp[1L] + .whtsbp[3L]
      max(0, fin / par("csi") - pad)
    }
    if (!is.null(xaxr)) {
      .u = axis_usr(xlim, log = .xlog, axb = xaxb, pad = xpad)
      .at = if (!is.null(xlabs)) as.numeric(xlabs) else
        axisTicks(usr = .u[["usr"]], log = .u[["log"]])
      # axisTicks() reports tick locations in data units, but the inset is a
      # visual fraction of the panel, so both sides of it live in usr space.
      if (.u[["log"]]) .at = log10(.at)
      .ins = axis_tick_inset(.at, .u[["usr"]], .span("x"))
      .ovh = tick_label_overhang(xaxlabs, cex = .cex_xaxs, srt = xaxr,
                                 side = .xside, inset = .ins)
      .dyn = .add_lean(.dyn, .ovh, .flank(.xside))
    }
    if (!is.null(yaxr)) {
      .u = axis_usr(ylim, log = .ylog, axb = yaxb, pad = ypad)
      .at = if (!is.null(ylabs)) as.numeric(ylabs) else
        axisTicks(usr = .u[["usr"]], log = .u[["log"]])
      # axisTicks() reports tick locations in data units, but the inset is a
      # visual fraction of the panel, so both sides of it live in usr space.
      if (.u[["log"]]) .at = log10(.at)
      .ins = axis_tick_inset(.at, .u[["usr"]], .span("y"))
      .ovh = tick_label_overhang(yaxlabs, cex = .cex_yaxs, srt = yaxr,
                                 side = .yside, inset = .ins)
      .dyn = .add_lean(.dyn, .ovh, .flank(.yside))
    }

    # Under facets, per-facet tick labels render smaller (scaled by
    # cex_fct_adj), so whtsbp — which is computed from device font metrics
    # — needs the same scaling to match the actual rendered margin used by
    # draw_facet_window. Without this, draw_title's mar reserves too much
    # space on the LHS and anchors the title too far right.
    if (cex_fct_adj != 1) {
      .whtsbp = .whtsbp * cex_fct_adj
      .whtsbp_y_raw = .whtsbp_y_raw * cex_fct_adj
      .whtsbp_x_raw = .whtsbp_x_raw * cex_fct_adj
    }

    # Each axis title has to clear the tick labels drawn on *its own* side, and
    # a flipped boxplot has the two variables trade sides -- so a measurement
    # taken from the x variable may belong to side 2, and vice versa.
    #
    # Side 1 normally takes the x measurement. Flipped, the x labels are no
    # longer down there at all (feeding it their extent pushes the title clean
    # off the canvas), so it takes the y measurement if that side is rotated and
    # nothing otherwise -- plain horizontal ticks need no allowance.
    .side1_raw = if (.xside == 1L) {
      .whtsbp_x_raw
    } else if (!is.null(yaxr)) {
      .whtsbp_y_raw
    } else {
      0
    }

    # The side-2 title has to clear whatever tick labels are drawn on side 2.
    # Normally that is whtsbp_y_raw, and under flip it still is: y_axis_labels()
    # is itself flip-aware and hands back the categorical labels that a flipped
    # boxplot puts there. The one case it cannot cover is those same labels
    # rotated -- it measures them lying flat -- so take the rotated measurement
    # instead exactly then, and leave every other case alone.
    .side2_raw = if (!is.null(xaxr) && .xside == 2L) {
      .whtsbp_x_raw
    } else {
      .whtsbp_y_raw
    }

    dynmar_computed = .theme_mar + .dyn
    par(mar = dynmar_computed + .whtsbp)
  }

  # A "legend_reversed" type reads bottom-up, so its key is flipped to match.
  # Under `flip = TRUE` the same groups run left-to-right instead, and a
  # vertical key has no height to concur with -- reading it top-down against
  # bands laid out left-to-right just runs it backwards. Drop the hint.
  if (isTRUE(flip)) type_hints[["legend_reversed"]] = NULL

  legend_env = NULL
  if (legend_draw_flag && !identical(legend_args[["x"]], "direct")) {
    if (length(legend_specs) > 0L) {
      ## mapped aesthetics: one legend per variable
      lg1 = list(has_cap = has_cap, cap_text = cap)
      if (!is.null(dynmar_computed) && .outer_sides[3] && text_line_count(main) >= 1L) {
        lg1[["dynmar_title_mar"]] = dynmar_computed[3]
      }
      legend_specs[[1]][names(lg1)] = lg1
      if (length(legend_specs) == 1L) {
        do.call(draw_legend, c(list(legend = legend), legend_specs[[1]]))
      } else {
        draw_multi_legend(legend_specs, position = legend_args[["x"]])
      }
    } else if (!multi_legend) {
      ## simple case: single legend only
      if (is.null(lgnd_cex)) lgnd_cex = cex * cex_fct_adj
      draw_legend(
        legend = legend,
        legend_args = legend_args,
        by_dep = by_dep,
        lgnd_labs = lgnd_labs,
        type = type,
        type_hints = type_hints,
        pch = pch,
        lty = lty,
        lwd = lwd,
        col = col,
        bg = bg,
        gradient = legend_gradient,
        cex = lgnd_cex,
        has_sub = has_sub,
        has_cap = has_cap,
        cap_text = cap,
        dynmar_title_mar = if (!is.null(dynmar_computed) && .outer_sides[3] && text_line_count(main) >= 1L) dynmar_computed[3] else NULL
      )
    } else {
      ## multi-legend case...
      prepare_legend_multi(settings)
      env2env(settings, environment(), c("legend_args", "lgby", "lgbub"))
      # The band's caption and title space go with its first legend.
      lgby[["has_cap"]] = has_cap
      lgby[["cap_text"]] = cap
      lgby[["dynmar_title_mar"]] = if (!is.null(dynmar_computed) && .outer_sides[3] && text_line_count(main) >= 1L) dynmar_computed[3]
      # draw multi-legend
      draw_multi_legend(list(lgby, lgbub), position = legend_args[["x"]])

    }

    has_legend = TRUE
    legend_env = get_environment_variable(".last_legend_env")
    } else if (legend_args[["x"]] %in% c("none", "direct") && !isTRUE(add)) {
    # Draw new plot
    plot.new()
  }


  #
  ## title and subtitle -----
  #

  direct_labels_flag = !isTRUE(add) && identical(legend_args[["x"]], "direct") &&
    !isTRUE(by_continuous) && !null_by
  if (identical(legend_args[["x"]], "direct") && !direct_labels_flag && !isTRUE(add)) {
    warning("legend=\"direct\" requires discrete groups via `by`. Falling back to no legend.")
  }
  # Direct labels bypass draw_legend(), so apply any user labeller here
  if (direct_labels_flag) {
    lgnd_labs = tinylabel(lgnd_labs, labeller = legend_args[["labeller"]])
  }

  if (!add) {
    # Reinstate dynmar margins and user coordinates after draw_legend
    # (which may have called plot.new and reset par via hooks).
    if (!is.null(dynmar_computed)) {
      if (has_legend && .outer_sides[3]) {
        dynmar_computed[3] = par("mar")[3] - .whtsbp[3]
      }
      # An outer legend on the bottom/left/right keeps its space in that
      # side's mar (see apply_legend_soma()), so add it back to the margins
      # reinstated here -- in recordGraphics(), since the legend re-measures
      # it on a resize. draw_facet_window() does the same.
      recordGraphics(
        par(mar = legend_mar(dynmar_computed, legend_env) + .whtsbp),
        list = list(dynmar_computed = dynmar_computed,
                    legend_env = legend_env, .whtsbp = .whtsbp),
        env = getNamespace("tinyplot")
      )
      if (!is.null(xlim) && !is.null(ylim)) {
        plot.window(xlim = xlim, ylim = ylim,
                  xaxs = if (is.null(xpad)) par("xaxs") else "i",
                  yaxs = if (is.null(ypad)) par("yaxs") else "i")
      }
    } else if (direct_labels_flag && !is.null(xlim) && !is.null(ylim)) {
      plot.window(xlim = xlim, ylim = ylim,
                  xaxs = if (is.null(xpad)) par("xaxs") else "i",
                  yaxs = if (is.null(ypad)) par("yaxs") else "i")
    }

    # Expand right margin for direct labels based on actual label overshoot
    if (direct_labels_flag && !is.null(xlim) && !is.null(ylim)) {
      usr_right = par("usr")[2]
      last_x = tapply(datapoints$x, datapoints$by, function(z) tail(z, 1))
      dl_nudge_x = legend_args[["nudge_x"]] %||% rep(0, length(last_x))
      dl_nudge_x = rep_len(dl_nudge_x, length(last_x))
      offset_usr = strwidth("m", units = "user") * 0.3
      label_widths = strwidth(lgnd_labs, units = "user")
      overshoots = (last_x + dl_nudge_x + offset_usr + label_widths) - usr_right
      max_overshoot = max(0, overshoots, na.rm = TRUE)
      if (max_overshoot > 0) {
        overshoot_lines = max_overshoot * par("pin")[1] / diff(par("usr")[1:2]) / par("csi")
        if (!is.null(dynmar_computed)) {
          dynmar_computed[4] = dynmar_computed[4] + overshoot_lines
          par(mar = dynmar_computed + .whtsbp)
        } else {
          cur_mar = par("mar")
          cur_mar[4] = cur_mar[4] + overshoot_lines
          par(mar = cur_mar)
        }
        plot.window(xlim = xlim, ylim = ylim,
                  xaxs = if (is.null(xpad)) par("xaxs") else "i",
                  yaxs = if (is.null(ypad)) par("yaxs") else "i")
      }
    }

    ann = as.logical(ann)
    if (ann) {
      title_args = list(
        main = main, sub = sub, cap = cap, xlab = xlab, ylab = ylab,
        legend = legend, legend_args = legend_args, opar = opar,
        xlab_line_offset = if (!is.null(dynmar_computed)) .side1_raw else 0,
        ylab_line_offset = if (!is.null(dynmar_computed)) .side2_raw - max(0, .ymgp_shift) - .ylab_cex_shift else 0
      )
      # A "top!" legend's band (which main sits above) is re-measured on a
      # resize, so the title must be redrawn from it then.
      if (has_legend && identical(legend_args[["x"]], "top!")) {
        recordGraphics(
          do.call(draw_title, title_args, quote = TRUE),
          list = list(title_args = title_args),
          env = getNamespace("tinyplot")
        )
      } else {
        do.call(draw_title, title_args, quote = TRUE)
      }
    }
  }


  #
  ## facets: draw -----
  #

  # Two-phase plotting logic: First determine and draw all exterior elements 
  # (facet windows, axes, grid, etc.), then circle back to each facet and 
  # draw the interior elements (grouped points, lines, etc.)

  omar = NULL # Placeholder variable for now, which we re-assign as part of facet margins

  # placeholders for facet_window_args() call
  facet_newlines = facet_text = facet_rect = facet_font = facet_col = facet_bg = facet_border = NULL

  if (!is.null(facet) && !add) {
    if (is.null(omar)) omar = par("mar")

    # Grab some of the customizable facet args that we'll be using later
    facet_rect = FALSE
    facet_text = .tpar[["facet.cex"]]
    facet_font = .tpar[["facet.font"]]
    facet_col = .tpar[["facet.col"]]
    facet_bg = .tpar[["facet.bg"]]
    facet_border = .tpar[["facet.border"]]
    if (!is.null(facet.args)) {
      if (!is.null(facet.args[["cex"]])) facet_text = facet.args[["cex"]]
      if (!is.null(facet.args[["col"]])) facet_col = facet.args[["col"]]
      if (!is.null(facet.args[["font"]])) facet_font = facet.args[["font"]]
      if (!is.null(facet.args[["bg"]])) facet_bg = facet.args[["bg"]]
      if (!is.null(facet.args[["border"]])) facet_border = facet.args[["border"]]
    }
    if (!is.null(facet_bg) || !is.null(facet_border)) facet_rect = TRUE

    # Need extra adjustment to top margin if facet titles have "\n" newline
    # separator. (Note that we'll also need to take account for this in the
    # individual facet margins / gaps further below.)
    facet_newlines = lengths(gregexpr("\n", grep("\\n", facets, value = TRUE)))
    # if (length(facet_newlines)==0) facet_newlines = 0
    # omar[3] = omar[3] + max(facet_newlines)
    facet_newlines = ifelse(length(facet_newlines) == 0, 0, max(facet_newlines))
    omar[3] = omar[3] + facet_newlines * facet_text
    # apply the changes
    par(mar = omar)
  }

  # Now draw the individual facet windows (incl. axes, grid lines, and facet titles)
  # Will be skipped if adding to an existing plot; see ?facet

  dl_overshoot = 0
  if (direct_labels_flag && nfacets > 1) {
    dl_label_lines = max(strwidth(lgnd_labs, "inches")) / par("csi")
    dl_overshoot = dl_label_lines * cex_fct_adj * 0.5
  }

  # A "right!" legend: facet grids indent their RHS strip titles past it.
  legend_right = has_legend && grepl("right!$", legend_args[["x"]] %||% "")

  facet_window_args = recordGraphics(
    draw_facet_window(
      add = add,
      # facet-specific args
      cex_fct_adj = cex_fct_adj,
      facet.args = facet.args,
      facet_newlines = facet_newlines, facet_font = facet_font,
      facet_rect = facet_rect, facet_text = facet_text,
      facet_col = facet_col, facet_bg = facet_bg, facet_border = facet_border,
      facet = facet,
      facets = facets, ifacet = ifacet,
      facet_blank = facet_blank,
      nfacets = nfacets, nfacet_cols = nfacet_cols, nfacet_rows = nfacet_rows,
      # axes args
      axes = axes, flip = flip, frame.plot = frame.plot,
      oxaxis = oxaxis, oyaxis = oyaxis,
      xlabs = xlabs, xlim = xlim, null_xlim = null_xlim, xaxt = xaxt, xaxs = xaxs, xaxb = xaxb, xaxl = xaxl, xaxr = xaxr, xpad = xpad, xpad_user = xpad_user,
      ylabs = ylabs, ylim = ylim, null_ylim = null_ylim, yaxt = yaxt, yaxs = yaxs, yaxb = yaxb, yaxl = yaxl, yaxr = yaxr, ypad = ypad, ypad_user = ypad_user,
      rev_x = rev_x, rev_y = rev_y,
      xlim_partial = xlim_partial, ylim_partial = ylim_partial,
      facet_labs = facet_labs,
      asp = asp, log = log,
      # other args (in approx. alphabetical + group ordering)
      dots = dots,
      draw = draw,
      grid = grid,
      has_legend = has_legend,
      legend_right = legend_right,
      legend_env = legend_env,
      main = main,
      sub = sub,
      cap = cap,
      type = type,
      type_hints = type_hints,
      type_info = type_info,
      xlab = xlab,
      x = x, xmax = xmax, xmin = xmin,
      ylab = ylab,
      y = y, ymax = ymax, ymin = ymin,
      tpars = tpars,
      dynmar_computed = dynmar_computed,
      dl_overshoot = dl_overshoot
    ),
    list = list(
      add = add,
      cex_fct_adj = cex_fct_adj,
      facet.args = facet.args,
      facet_newlines = facet_newlines, facet_font = facet_font,
      facet_rect = facet_rect, facet_text = facet_text,
      facet_col = facet_col, facet_bg = facet_bg, facet_border = facet_border,
      facet = datapoints$facet,
      facets = facets, ifacet = ifacet,
      facet_blank = facet_blank,
      nfacets = nfacets, nfacet_cols = nfacet_cols, nfacet_rows = nfacet_rows,
      axes = axes, flip = flip, frame.plot = frame.plot,
      oxaxis = oxaxis, oyaxis = oyaxis,
      xlabs = xlabs, xlim = xlim, null_xlim = null_xlim, xaxt = xaxt, xaxs = xaxs, xaxb = xaxb, xaxl = xaxl, xaxr = xaxr, xpad = xpad, xpad_user = xpad_user,
      ylabs = ylabs, ylim = ylim, null_ylim = null_ylim, yaxt = yaxt, yaxs = yaxs, yaxb = yaxb, yaxl = yaxl, yaxr = yaxr, ypad = ypad, ypad_user = ypad_user,
      rev_x = rev_x, rev_y = rev_y,
      xlim_partial = xlim_partial, ylim_partial = ylim_partial,
      facet_labs = facet_labs,
      asp = asp, log = log,
      dots = dots,
      draw = draw,
      grid = grid,
      has_legend = has_legend,
      legend_right = legend_right,
      legend_env = legend_env,
      main = main,
      sub = sub,
      cap = cap,
      type = type,
      type_hints = type_hints,
      type_info = type_info,
      xlab = xlab,
      x = datapoints$x, xmax = datapoints$xmax, xmin = datapoints$xmin,
      ylab = ylab,
      y = datapoints$y, ymax = datapoints$ymax, ymin = datapoints$ymin,
      tpars = tpar(), # https://github.com/grantmcdermott/tinyplot/issues/474
      dynmar_computed = dynmar_computed,
      dl_overshoot = dl_overshoot
    ),
    getNamespace("tinyplot")
  )
  list2env(facet_window_args, environment())

  #
  ## split and draw datapoints -----
  #

  # Finally, we can draw all of the plot elements (points, lines, etc.)
  # We'll do this via a nested loops:
  #  1) Outer loop over facets
  #  2) Inner loop over groups
  # One element per facet; with discrete `by` groups, each of those is in turn
  # a list of the facet's groups. See split_cells().
  split_data = split_cells(
    datapoints,
    split_by = !null_by && !isTRUE(by_continuous)
  )

  if (direct_labels_flag) .dl_info = lapply(seq_along(split_data), function(x) vector("list", ngrps))

  if (!null_by && isTRUE(by_continuous)) {
    by_range = finite_range(datapoints$by)
    col_na = na_color(col)
    bg_na = na_color(bg)
  }

  ## Outer loop over the facets
  for (i in seq_along(split_data)) {
    idata = split_data[[i]]
    if (!null_by) {
      if (isTRUE(by_continuous)) {
        idata[["col"]] = gradient_colors(col, idata$by, by_range, col_na)
        idata[["bg"]] = gradient_colors(bg, idata$by, by_range, bg_na)
        idata = list(idata)
      }
    } else {
      idata = list(idata)
      if (isTRUE(by_continuous)) {
        if (length(col) != 1) {
          idata[[1]][["col"]] = col[round(rescale_num(by, to = c(1, 100)))]
        } else {
          idata[[1]][["col"]] = col
        }
        if (length(bg) != 1) {
          idata[[1]][["bg"]] = bg[round(rescale_num(by, to = c(1, 100)))]
        } else {
          idata[[1]][["bg"]] = bg
        }
      }
    }
    
    # Set the facet "window" manually, incl. a free facet's own extent.
    if (nfacets > 1) {
      recordGraphics(
        facet_focus(i, free = isTRUE(facet.args[["free"]])),
        list = list(i = i, facet.args = facet.args),
        env = getNamespace("tinyplot")
      )
    }


    ## Inner loop over the "by" groupings
    for (ii in seq_along(idata)) {
      icol = col[ii]
      ibg = bg[ii]
      ipch = pch[ii]
      ilty = lty[ii]
      ilwd = lwd[ii]
      icex = if (bubble) idata[[ii]][["cex"]] else cex[[ii]]
      
      ix = idata[[ii]][["x"]]
      iy = idata[[ii]][["y"]]
      iz = idata[[ii]][["z"]]
      ixmin = idata[[ii]]$xmin
      ixmax = idata[[ii]]$xmax
      iymin = idata[[ii]]$ymin
      iymax = idata[[ii]]$ymax
      ilabels = idata[[ii]][["labels"]]

      if (isTRUE(by_continuous)) {
        icol = idata[[ii]]$col
        ibg = idata[[ii]]$bg
      }
      # gradient within a (discrete) group, e.g. `| id, col = ~z`
      if (!is.null(aes[["ramps"]][["col"]])) {
        icol = ramp_colors(aes[["ramps"]][["col"]], idata[[ii]])
      }
      if (!is.null(aes[["ramps"]][["bg"]])) {
        ibg = ramp_colors(aes[["ramps"]][["bg"]], idata[[ii]])
      }

      # empty plot flag. A group with no `x` is not necessarily empty: some types
      # (rect, segments, histogram, spineplot) place their horizontal geometry in
      # xmin/xmax instead, so there is still something to draw. Ask the data
      # rather than the type name. Note both xmin *and* xmax are required: types
      # that need `x` alongside a y-extent (errorbar, pointrange, ribbon) must
      # still count as empty when `x` is missing.
      empty_plot = FALSE
      has_data = length(ix) > 0 || (length(ixmin) > 0 && length(ixmax) > 0)
      if (isTRUE(empty) || isTRUE(type == "n") || !has_data) {
        empty_plot = TRUE
      }

      # Draw the individual plot elements...
      if (!isTRUE(empty_plot)) {
        if (is.null(type_draw)) {
          type_draw = switch(type,
            "ribbon" = type_ribbon()$draw,
            "polygon" = type_polygon()$draw,
            "rect" = type_rect()$draw,
            "p" = ,
            "points" = type_points()$draw,
            "l" = ,
            "o" = ,
            "b" = ,
            "c" = ,
            "h" = ,
            "s" = ,
            "S" = type_lines(type = type)$draw
          )
        }
        type_draw(
          ibg = ibg,
          icol = icol,
          ilty = ilty,
          ilwd = ilwd,
          ipch = ipch,
          ix = ix,
          ixmax = ixmax,
          ixmin = ixmin,
          iy = iy,
          iymax = iymax,
          iymin = iymin,
          ilabels = ilabels,
          iz = iz,
          # cex = cex,
          icex = icex,
          dots = dots,
          type = type,
          x_by = x_by,
          by_continuous = by_continuous || !is.null(aes[["ramps"]][["col"]]),
          iby = ii,
          ifacet = i,
          facet_by = facet_by,
          data_facet = idata,
          ngrps = ngrps,
          nfacets = nfacets,
          flip = flip,
          type_info = type_info,
          facet_window_args = facet_window_args
        )
      }
      if (direct_labels_flag && !empty_plot && length(ix) > 0) {
        .dl_info[[i]][[ii]] = list(x = tail(ix, 1), y = tail(iy, 1), col = icol)
      }
    }
  }

  if (direct_labels_flag) {
    repel = legend_args[["repel"]]
    has_nudge = !is.null(legend_args[["nudge_x"]]) || !is.null(legend_args[["nudge_y"]])
    if (has_nudge && !is.null(repel) && !isFALSE(repel)) {
      warning("Direct labels: both `nudge` and `repel` specified. Using `nudge`.", call. = FALSE)
      repel = FALSE
    }
    nudge_x = rep(0, ngrps)
    nudge_y = rep(0, ngrps)
    if (has_nudge) {
      nudge_x = legend_args[["nudge_x"]] %||% rep(0, ngrps)
      nudge_y = legend_args[["nudge_y"]] %||% rep(0, ngrps)
      if (!is.null(names(nudge_x))) {
        idx = match(lgnd_labs, names(nudge_x))
        nudge_x = ifelse(is.na(idx), 0, nudge_x[idx])
      }
      if (!is.null(names(nudge_y))) {
        idx = match(lgnd_labs, names(nudge_y))
        nudge_y = ifelse(is.na(idx), 0, nudge_y[idx])
      }
      nudge_x = rep_len(nudge_x, ngrps)
      nudge_y = rep_len(nudge_y, ngrps)
    }

    for (fi in seq_along(.dl_info)) {
      if (nfacets > 1) {
        recordGraphics(
          facet_focus(fi, free = isTRUE(facet.args[["free"]])),
          list = list(fi = fi, facet.args = facet.args),
          env = getNamespace("tinyplot")
        )
      }

      fi_info = .dl_info[[fi]]
      dl_x = vapply(fi_info, function(d) if (!is.null(d)) d$x else NA_real_, numeric(1))
      dl_y = vapply(fi_info, function(d) if (!is.null(d)) d$y else NA_real_, numeric(1))
      dl_x = dl_x + nudge_x
      dl_y = dl_y + nudge_y

      if (!is.null(repel) && !isFALSE(repel)) {
        min_gap = if (isTRUE(repel)) 0 else as.numeric(repel)
        dl_y = repel_text(
          x = rep(0, length(dl_y)), y = dl_y,
          widths = rep(0, length(dl_y)),
          heights = strheight(lgnd_labs, units = "user"),
          min_gap = min_gap, axis = "y"
        )[["y"]]
      }

      for (k in seq_along(fi_info)) {
        if (!is.null(fi_info[[k]])) {
          text(dl_x[k], dl_y[k], labels = lgnd_labs[k],
               col = fi_info[[k]]$col, pos = 4, offset = 0.3, xpd = NA)
        }
      }
    }
  }

  #
  ## save end pars for possible recall later -----
  #

  if (!add) {
    # Capture device and usr before recordGraphics (in current plot context)
    current_dev = dev.cur()
    current_usr = if (isTRUE(settings$flip)) par("usr")[c(3,4,1,2)] else par("usr")
    
    # Store usr and dev for validating layer alignment
    assign("usr_orig", current_usr, envir = get(".tinyplot_env", envir = parent.env(environment())))
    assign("dev_orig", current_dev, envir = get(".tinyplot_env", envir = parent.env(environment())))
    
    recordGraphics(
      {
        apar = par(no.readonly = TRUE)
        set_saved_par(when = "after", apar)
      },
      list = list(),
      env = getNamespace('tinyplot')
    )

    # Our margins stay in place for tinyplot_add() and friends; the next plot
    # gets the caller's back. (Not if par is restored on exit anyway, nor for a
    # `file` device, which is closed on exit.)
    if (!restore.par && is.null(facet) && is.null(file) &&
        !near_equal(par("mar"), opar[["mar"]])) {
      arm_mar_reset(opar[["mar"]])
      record_mar_refresh()
    }
  }
  
  if (isTRUE(record)) {
    rec = as_recordedtinyplot(recordPlot(), flip = isTRUE(settings$flip))
    # A device that is not recording still yields a well-formed recording,
    # just an empty one that replays blank. Say so rather than handing back
    # something that silently does nothing.
    if (length(rec[[1]]) == 0L) {
      warning(
        "`record = TRUE` but the current device is not recording, so the ",
        "returned plot is empty and will replay blank. Call ",
        "dev.control(displaylist = \"enable\") on the device first.",
        call. = FALSE
      )
    }
    return(invisible(rec))
  }

  return(invisible(NULL))

}




#' @rdname tinyplot
#' @importFrom stats as.formula model.frame na.pass terms
#' @export
tinyplot.formula = function(
    x = NULL,
    data = parent.frame(),
    facet = NULL,
    facet.args = NULL,
    type = NULL,
    xmin = NULL,
    xmax = NULL,
    ymin = NULL,
    ymax = NULL,
    weights = NULL,
    labels = NULL,
    xlim = NULL,
    ylim = NULL,
    # log = "",
    main = NULL,
    sub = NULL,
    cap = NULL,
    xlab = NULL,
    ylab = NULL,
    ann = par("ann"),
    axes = TRUE,
    frame.plot = NULL,
    asp = NA,
    grid = NULL,
    pch = NULL,
    col = NULL,
    lty = NULL,
    lwd = NULL,
    restore.par = FALSE,
    formula = NULL,
    subset = NULL,
    na.action = NULL,
    drop.unused.levels = TRUE,
    ...) {
  ## formula for variables must be specified through 'x' or 'formula' but not both
  if (is.null(x)) {
    if (missing(formula)) {
      stop("plot formula must be specified by either 'x' or 'formula' argument")
    }
  } else {
    if (missing(formula)) {
      formula = x
    } else {
      warning("only one of the arguments 'x' and 'formula' should be specified, defaulting to the 'formula' argument")
    }
  }

  ## a call like `grid()` must wait until the plot window is ready (#193), but
  ## should still find the user's own variables then
  grid_expr = substitute(grid)
  if (is_plot_call(grid_expr)) {
    grid = structure(grid_expr, envir = parent.frame())
  }

  ## placeholder for legend title
  legend_args = list(x = NULL)

  ## deparsed facet input, for optional "varname = value" facet titles (only
  ## used if `facet` is passed as data rather than as a formula, since the
  ## latter carries its variable names through the model frame below)
  facet_dep = if (is.null(substitute(facet))) NULL else deparse1(substitute(facet))

  ## turn facet into a formula if it does not evaluate successfully
  if (inherits(try(facet, silent = TRUE), "try-error")) {
    facet = as.formula(paste("~", deparse(substitute(facet))))
    environment(facet) = environment(formula)
  }

  ## process all formulas
  aes_fmls = get_aes_formulas(c(
    list(col = col, pch = pch, lty = lty, lwd = lwd),
    get_aes_dots(...)
  ))
  tf = tinyformula(formula, facet, aes = aes_fmls)

  ## set up model frame
  m = match.call(expand.dots = FALSE)
  m = m[c(1L, match(c("formula", "data", "subset", "na.action", "drop.unused.levels", "xmin", "xmax", "ymin", "ymax", "weights", "labels"), names(m), 0L))]
  m$formula = tf$full
  ## need stats:: for non-standard evaluation
  m[[1L]] = quote(stats::model.frame)
  mf = eval.parent(m)

  ## extract x (if any)
  x = tinyframe(tf$x, mf)
  if (!is.null(x) && ncol(x) > 0L) {
    xnam = names(x)[[1L]]
    if (length(names(x)) > 1L) warning(paste("formula should specify at most one x-variable, using:", xnam),
    "\nif you want to use arithmetic operators, make sure to wrap them inside I()")
    x = x[[xnam]]
  } else {
    x = NULL
    xnam = NULL
  }

  ## extract y (if any)
  y = tinyframe(tf$y, mf)
  if (!is.null(y) && ncol(y) > 0L) {
    ynam = names(y)[[1L]]
    if (length(names(y)) > 1L) warning(paste("formula should specify at most one y-variable, using:", ynam),
    "\nif you want to use arithmetic operators, make sure to wrap them inside I()")
    y = y[[ynam]]
  } else {
    y = NULL
    ynam = NULL
  }

  ## extract by (if any)
  by = tinyframe(tf$by, mf)
  if (!is.null(by) && ncol(by) > 0L) {
    bynam = names(by)
    by = if (length(bynam) == 1L) by[[bynam]] else interaction(by, sep = ":")
  } else {
    by = NULL
  }

  ## extract mapped aesthetics (if any), e.g. pch = ~z; see aesthetics_formula.R
  aes_vars = lapply(aes_fmls, function(f) as_aes_var(tinyframe(f, mf)))

  ## extract x/y facet (if formula)
  if (!is.null(tf$xfacet) || !is.null(tf$yfacet)) {
    ## xfacet/yfacet can be either:
    ## - no formula: NULL
    ## - formula without variables: empty (zero-column) data
    ## - formula with variable(s): data frame
    xfacet = tinyframe(tf$xfacet, mf)
    yfacet = tinyframe(tf$yfacet, mf)
    xtype = if (is.null(xfacet)) "none" else if (ncol(xfacet) == 0L) "empty" else "data"
    ytype = if (is.null(yfacet)) "none" else if (ncol(yfacet) == 0L) "empty" else "data"
    
    ## each facet variable's levels, keyed by its name; see facet_titles()
    xfacet_vars = if (xtype == "data") lapply(xfacet, facet_var_levels) else NULL
    yfacet_vars = if (ytype == "data") lapply(yfacet, facet_var_levels) else NULL

    ## turn data frame (if specified) into a single factor
    if (xtype == "data") xfacet = if (ncol(xfacet) == 1L) xfacet[[1L]] else interaction(xfacet, sep = ":")
    if (ytype == "data") yfacet = if (ncol(yfacet) == 1L) yfacet[[1L]] else interaction(yfacet, sep = ":")

    ## set up actual facet, potentially with grid information
    if (xtype %in% c("none", "empty") && ytype %in% c("none", "empty")) {
      facet = NULL
    } else {
      if (xtype %in% c("none", "empty")) {
        facet = yfacet
        attr(facet, "facet_vars") = list(x = yfacet_vars)
        if (xtype == "empty") {
          if (is.null(facet.args)) facet.args = list()
          if (is.null(facet.args[["nrow"]])) facet.args[["nrow"]] = length(unique(yfacet))
        }
      } else if (ytype %in% c("none", "empty")) {
        facet = xfacet
        attr(facet, "facet_vars") = list(x = xfacet_vars)
        if (ytype == "empty") {
          if (is.null(facet.args)) facet.args = list()
          if (is.null(facet.args[["nrow"]])) facet.args[["nrow"]] = 1L
        }
      } else {
        facet = facet_grid_factor(xfacet, yfacet, xfacet_vars, yfacet_vars)
      }
    }
  } else if (!is.null(facet) && !inherits(facet, "formula") &&
             is.null(attr(facet, "facet_vars")) && !identical(facet, "by")) {
    ## facet passed as data (rather than a formula), e.g. facet = dat$fvar
    attr(facet, "facet_vars") = list(x = facet_var_list(facet, facet_dep))
  }

  ## nice axis and legend labels
  dens_type = !is.null(type) && (is.atomic(type) && identical(type, "density")) || (!is.atomic(type) && identical(type$name, "density"))
  hist_type = !is.null(type) && (is.atomic(type) && type %in% c("hist", "histogram")) || (!is.atomic(type) && identical(type$name, "histogram"))
  barp_type = !is.null(type) && (is.atomic(type) && type %in% c("bar", "barplot")) || (!is.atomic(type) && identical(type$name, "barplot"))
  if (is.null(x) && is.null(y)) {
    # Exception: both x and y NULL (e.g., ~ 0 with type = "segments").
    # Build labels from xmin/xmax/ymin/ymax names in the original call (m),
    # since deparse(substitute()) in the default method would see mf[["..."]].
    if (is.null(xlab) && !is.null(m[["xmin"]]) && !is.null(m[["xmax"]])) {
      xlab = sprintf("[%s, %s]", deparse1(m[["xmin"]]), deparse1(m[["xmax"]]))
    }
    if (is.null(ylab) && !is.null(m[["ymin"]]) && !is.null(m[["ymax"]])) {
      ylab = sprintf("[%s, %s]", deparse1(m[["ymin"]]), deparse1(m[["ymax"]]))
    }
  } else if (is.null(x) && !is.null(y)) {
    # Exception: univariate y ~ 1 formulas. sanitize_type() will swap x/y and
    # infer the type (histogram or barplot). Set xlab from the variable name
    # and let sanitize_xylab() determine ylab after the type is known.
    if (is.null(xlab)) xlab = ynam
  } else if (dens_type) {
    # if (is.null(ylab)) ylab = "Density" ## rather assign ylab as part of internal type_density() logic
    if (is.null(xlab)) xlab = xnam
  } else if (hist_type) {
    # if (is.null(ylab)) ylab = "Frequency" ## rather assign ylab as part of internal type_histogram() logic
    if (is.null(xlab)) xlab = xnam
  } else if (is.null(y)) {
    if (is.factor(x) || is.character(x) || barp_type) {
      if (is.null(xlab)) xlab = xnam
    } else {
      if (is.null(ylab)) ylab = xnam
      if (is.null(xlab)) xlab = "Index"
    }
  } else {
    if (is.null(ylab)) ylab = ynam
    if (is.null(xlab)) xlab = xnam
  }
  if (!is.null(by)) {
    legend_args[["title"]] = if (length(bynam) == 1L) bynam else sprintf("interaction(%s)", paste(bynam, collapse = ", "))
  }

  tinyplot.default(
    x = x, y = y, by = by,
    facet = facet, facet.args = facet.args,
    data = data,
    type = type,
    xmin = mf[["(xmin)"]],
    xmax = mf[["(xmax)"]],
    ymin = mf[["(ymin)"]],
    ymax = mf[["(ymax)"]],
    weights = mf[["(weights)"]],
    labels = mf[["(labels)"]],
    xlim = xlim,
    ylim = ylim,
    # log = "",
    main = main,
    sub = sub,
    cap = cap,
    xlab = xlab,
    ylab = ylab,
    ann = ann,
    axes = axes,
    frame.plot = frame.plot,
    asp = asp,
    grid = grid,
    legend_args = legend_args,
    aes_vars = aes_vars,
    pch = pch,
    col = col,
    lty = lty,
    lwd = lwd,
    restore.par = restore.par,
    ...
  )
}

#' @rdname tinyplot
#' @export
tinyplot.density = function(
    x = NULL,
    type = c("l", "area"),
    ...) {
  
  dots = list(...)
  
  if (!is.null(dots[["by"]]) || !is.null(dots[["facet"]])) {
    stop(
      '\nGrouped and/or faceted plots are no longer supported with the tinyplot.density() method. ',
      '\nPlease use the dedicated type argument instead, e.g. `tinyplot(..., type = "density")`. See `?type_density` for details.',
      '\n\nThis breaking change was introduced in tinyplot v0.3.0.'
    )
  }
  
  type = match.arg(type)
  
  ## override if bg = "by"
  if (!is.null(dots[["bg"]]) || !is.null(dots[["fill"]])) type = "area"
  
  if (inherits(x, "density")) {
    object = x
    # legend_args = list(x = NULL)
    # # Grab by label to pass on legend title to tinyplot.default
    # legend_args[["title"]] = deparse(substitute(by))
  } else {
    ## An internal catch for non-density objects that were forcibly
    ## passed to tinyplot.density (e.g., via a one-side formula)
    if (anyNA(x)) {
      x = na.omit(x)
      x = as.numeric(x)
    }
    object = density(x)
  }
  
  x = object$x
  y = object$y
  
  if (type == "area") {
    ymin = rep(0, length(y))
    ymax = y
    # # set extra legend params to get bordered boxes with fill
    # legend_args[["x.intersp"]] = 1.25
    # legend_args[["lty"]] = 0
    # legend_args[["pt.lwd"]] = 1
  }
  
  # splice in change arguments
  dots[["x"]] = x
  dots[["y"]] = y
  dots[["type"]] = type
  
  ## axes range
  if (is.null(dots[["xlim"]])) dots[["xlim"]] = range(x)
  if (is.null(dots[["ylim"]])) dots[["ylim"]] = range(y)
  
  ## nice labels and titles
  if (is.null(dots[["ylab"]])) dots[["ylab"]] = "Density"
  if (is.null(dots[["xlab"]])) dots[["xlab"]] = paste0("N = ", object$n, "   Bandwidth = ", sprintf("%.4g", object$bw))
  if (is.null(dots[["main"]])) dots[["main"]] = paste0(paste(object$call, collapse = "(x = "), ")")
  
  do.call(tinyplot.default, args = dots)
  
}


#' @export
#' @name plt
#' @rdname tinyplot
plt = tinyplot
