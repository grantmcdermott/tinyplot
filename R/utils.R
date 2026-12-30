## Null coalescing operator
if (getRversion() <= "4.4.0") {
  `%||%` = function(x, y) if (is.null(x)) y else x
}

# Count text lines. Returns 0 for absent text and 1 for expression objects.
text_line_count = function(x) {
  if (is.null(x)) return(0L)
  if (identical(x, NA) || identical(x, NA_character_)) return(0L)
  if (!is.character(x)) return(1L)
  if (!length(x)) return(0L)
  keep = !is.na(x) & nzchar(x)
  if (!any(keep)) return(0L)
  x = x[which(keep)[1L]]
  as.integer(1L + nchar(gsub("[^\n]", "", x)))
}

# Compute additive margin "build" for a given side under dynmar.
# Starts from zero and adds only what the plot actually needs. The tick
# row and the axis-label row occupy overlapping vertical space (tick row
# ends at ~|tcl| + mgp[2] + descent, axis label baseline sits at mgp[1]),
# so the margin is the max of:
#   - tick-row height (|tcl| + mgp[2] + descent), when the axis is drawn
#   - axis-label extent (mgp[1] + (N - 1) * cex + descent), when present
# The descent term = 0.4*cex + 0.6: text at the mgp reference line extends
# ~0.4*cex lines below baseline (empirically measured character cell descent),
# plus 0.6 lines fixed buffer for descender characters and spacing.
# Main/sub sit above/below the plot box on the top/bottom side and add to the
# margin additively.
# Tick-label *width* for sides 2/4 (and *height* for 1/3 under las 2:3) is
# handled separately by tick_label_extent() in tinyAxis.R.
# The caller is expected to take max(theme_mar[side], dynmar_side(...)) so
# that the theme's starting `mar` acts as a baseline padding.
dynmar_side = function(side, label, main = NULL, sub = NULL, cap = NULL,
                      side.sub = 3, axis_on = TRUE, tpars = NULL) {
  mgp = get_tpar("mgp", tpar_list = tpars)
  tcl = get_tpar("tcl", tpar_list = tpars, default = par("tcl"))
  tick_extent = if (side %in% 1:2 && isTRUE(axis_on)) {
    # Per-side cex, falling back to the shared cex.axis (as for cex_lab below).
    cex_axis = get_tpar(
      if (side == 1L) c("cex.xaxs", "cex.axis") else c("cex.yaxs", "cex.axis"),
      tpar_list = tpars, default = 1
    )
    max(0, -tcl) + mgp[2] + 0.4 * cex_axis + 0.6
  } else 0
  label_extent = 0
  lines = text_line_count(label)
  if (side %in% 1:2 && lines >= 1L) {
    cex_lab = get_tpar(
      if (side == 1L) c("cex.xlab", "cex.lab") else c("cex.ylab", "cex.lab"),
      tpar_list = tpars, default = 1
    )
    # Side 2: rotated ylab baseline is shifted by ylab_cex_shift, so far edge
    # = mgp[1] + 0.1*cex_lab + 0.5; descent = 0.1*cex + 0.9 gives constant
    # 0.4-line buffer (and exactly 1.0 at cex=1, preserving existing behavior).
    # Side 1: horizontal xlab ink extends ~0.2*cex below center; +0.8 buffer.
    descent = if (side == 2L) 0.1 * cex_lab + 0.9 else 0.2 * cex_lab + 0.8
    label_extent = mgp[1] + (lines - 1) * cex_lab + descent
    # Expressions (e.g., ylab = expression(mm^{1/2})) can be taller than a
    # plain text line due to superscripts, subscripts, fractions, etc. Measure
    # the actual rendered height and add the excess over a normal text line.
    if (is.language(label)) {
      expr_lines = strheight(label, units = "inches", cex = cex_lab) / par("csi")
      text_lines = strheight("X", units = "inches", cex = cex_lab) / par("csi")
      excess = expr_lines - text_lines
      if (excess > 0) label_extent = label_extent + excess
    }
  }
  mar = max(tick_extent, label_extent)
  if (side == 3L) {
    mlines = text_line_count(main)
    if (mlines >= 1L) {
      cex_main = get_tpar("cex.main", tpar_list = tpars, default = 1.2)
      gap_main = get_tpar("gap.main", tpar_list = tpars, default = 0.7)
      mar = mar + gap_main + (mlines - 1 + 0.6) * cex_main
    }
  }
  slines = text_line_count(sub)
  if (slines >= 1L && side == side.sub && side %in% c(1L, 3L)) {
    cex_sub = get_tpar("cex.sub", tpar_list = tpars, default = 1.2)
    gap_sub = get_tpar("gap.sub", tpar_list = tpars, default = 0.7)
    has_main_here = side == 3L && text_line_count(main) >= 1L
    asc = if (has_main_here) 0 else 0.6 * cex_sub
    mar = mar + gap_sub + (slines - 1 + 0.6) * cex_sub + asc
  }
  clines = text_line_count(cap)
  if (clines >= 1L && side == 1L) {
    cex_cap = get_tpar("cex.cap", tpar_list = tpars, default = 1)
    mar = mar + (cex_cap + 0.2) + (clines - 1) * cex_cap
  }
  mar
}


## Function that computes an appropriate bandwidth kernel based on a string
## input
bw_fun = function(kernel, x) {
  kernel = tolower(kernel)
  switch(kernel,
    nrd0 = bw.nrd0(x),
    nrd  = bw.nrd(x),
    ucv  = bw.ucv(x),
    bcv  = bw.bcv(x),
    sj   = bw.SJ(x),
    stop("Invalid `bw` string. Choose from 'nrd0', 'nrd', 'ucv', 'bcv', or 'SJ'.")
  )
}


# Assign (inject) elements from one environment into another
env2env = function(source_env, target_env, keys = NULL) {
  if (is.null(keys)) {
    keys = ls(source_env, all.names = TRUE)
  }
  ## copy in one shot rather than one assign() per key: a single plot moves a
  ## few hundred keys across ~20 calls, where the loop is about 4x slower.
  ## ifnotfound preserves the old behaviour of writing NULL for an absent key,
  ## and mget()'s inherits = FALSE default matches `[[` on an environment.
  list2env(
    mget(keys, envir = source_env, ifnotfound = list(NULL)),
    envir = target_env
  )
  invisible(NULL)
}


## Function for efficiently checking whether a vector has more than n unique
## values (uses a hash set approach for large vectors to check sequentially)
more_than_n_unique = function(x, n, small_vec_len = 1e3L) {
  len_x = length(x)
  # For "small" vectors, just use direct length(unique(x)) approach
  if (len_x <= small_vec_len) {
    return(length(unique(x)) > n)
  } else {
    # For larger vectors, use the hash set approach
    env = new.env(hash = TRUE, size = n)
    count = 0
    for (val in x) {
      if (!exists(as.character(val), env)) {
        assign(as.character(val), TRUE, env)
        count = count + 1
        if (count > n) {
          return(TRUE)
        }
      }
    }
    return(FALSE)
  }
}


# Range of finite values, with a safe fallback for all-nonfinite inputs
finite_range = function(x, default = c(0, 1)) {
  x = x[is.finite(x)]
  if (length(x)) range(x) else default
}


# Look up the gradient colours (`vals`) of a numeric variable, with `na` (see
# na_color()) for missing values
gradient_colors = function(vals, z, range, na) {
  if (is.null(vals)) return(NULL)
  cols = vals[round(rescale_num(z, from = range, to = c(1, 100)))]
  cols[!is.finite(z)] = na
  cols
}


# Colour for missing values in a gradient: the theme's `col.na`, as transparent as
# the gradient itself. Fixed colours, e.g. `col = "red"`, stay the same.
na_color = function(vals) {
  if (length(unique(vals)) < 2L) return(vals[1L])
  alpha = col2rgb(vals[1L], alpha = TRUE)[4L] / 255
  adjustcolor(get_tpar("col.na", "grey50"), alpha.f = alpha)
}


# Rescale numeric (used for continuous legends, etc.)
rescale_num = function(x, from = NULL, to = NULL) {
  if (is.null(from)) from = range(x)
  if (is.null(to)) to = c(0, 1)
  # constant values go in the middle
  if (isTRUE(diff(from) == 0)) return(x * 0 + mean(to))
  (x - from[1]) / diff(from) * diff(to) + to[1]
}


## Row positions for every level of the factor `f`, identical to
## split(seq_along(f), f): empty levels give integer(0), NAs are dropped and
## rows keep their original order within each level. Up to a few thousand
## levels this is several times faster than split(), since it needs only one
## (stable) radix order() and then contiguous slices of it. With very many,
## very small groups the per-level slicing loses out, so hand those to split().
split_rows = function(f) {
  if (!is.factor(f)) f = as.factor(f)
  nlev = nlevels(f)
  if (nlev > 1e4L) return(split(seq_along(f), f))
  o = order(f, method = "radix")
  cnt = tabulate(f, nlev)
  start = cumsum(cnt) - cnt
  out = lapply(seq_len(nlev), function(k) o[start[k] + seq_len(cnt[k])])
  names(out) = levels(f)
  out
}

## Split the draw loop's data into one element per facet (a single element
## without facets). With `split_by = TRUE`, each facet's element is in turn a
## list with one element per `by` group, empty groups included, so that group
## `ii` lines up with its aesthetics everywhere. Each piece is a plain list of
## columns.
##
## Rather than splitting the data frame by facet and then every column again by
## group, this finds each cell's row positions once and subsets the columns by
## position. With a factor `by` every facet has the same groups, so a single
## split_rows() over the combined facet x by code covers them all.
split_cells = function(datapoints, split_by = FALSE) {
  cols = as.list(datapoints)
  # empty cells (e.g. groups absent from a facet) can all share one copy
  empty = lapply(cols, `[`, integer(0))
  take = function(rows) {
    if (is.null(rows)) return(cols) # NULL means all rows
    if (!length(rows)) return(empty)
    lapply(cols, `[`, rows)
  }
  by = cols[["by"]]
  facet = cols[["facet"]]

  if (split_by && is.factor(by) && (is.null(facet) || is.factor(facet))) {
    nby = nlevels(by)
    nfct = if (is.null(facet)) 1L else nlevels(facet)
    cell = as.integer(by)
    if (!is.null(facet)) cell = (as.integer(facet) - 1L) * nby + cell
    cell = structure(
      cell, levels = as.character(seq_len(nfct * nby)), class = "factor"
    )
    cells = lapply(split_rows(cell), take)
    return(lapply(seq_len(nfct), function(i) {
      out = cells[(i - 1L) * nby + seq_len(nby)]
      names(out) = levels(by)
      out
    }))
  }

  fct_rows = if (is.null(facet)) list(NULL) else split_rows(facet)
  if (!split_by) return(lapply(fct_rows, take))
  # A non-factor `by` (e.g. a numeric one reverted to discrete groups) takes its
  # groups from the values present in each facet, as split() always has.
  lapply(fct_rows, function(rows) {
    iby = if (is.null(rows)) by else by[rows]
    lapply(split(rows %||% seq_along(by), iby), take)
  })
}


# Is this expression a call that might draw something, e.g. `grid()`? If so, it
# must not be evaluated until the plot window is ready. Not the case for a
# function definition, which is a call as well.
is_plot_call = function(expr) {
  is.call(expr) && !identical(expr[[1L]], as.name("function"))
}


# Convenience function for swapping variables (e.g., use in flipped plots)
swap_variables = function(env, ...) {
  pairs = list(...)
  for (p in pairs) {
    tmp = get(p[1], envir = env)
    assign(p[1], get(p[2], envir = env), envir = env)
    assign(p[2], tmp, envir = env)
  }
}

# Convenience function for swapping columns (e.g., use in flipped plots)
swap_columns = function(dp, a, b) {
  va = dp[[a]]
  vb = dp[[b]]
  dp[[a]] = if (!is.null(vb)) vb else NULL
  dp[[b]] = if (!is.null(va)) va else NULL
  dp
}


# Graphical parameters that describe the device's window arrangement. Setting
# any of oma/omd/omi, even to its current value, makes R jump to the last figure
# of an mfrow/layout arrangement; setting mfrow/mfcol replaces a user's layout()
# outright; and setting fig/fin starts a single-figure page. The rest (mfg and
# the derived pin/plt) only make sense alongside those. So when restoring a
# saved par() list we leave all of them alone and let mar/mai carry the plot
# region. (#329, #426)
layout_pars = c("fig", "fin", "mfcol", "mfg", "mfrow", "oma", "omd", "omi",
                "pin", "plt")

#' Drop window-arrangement parameters from a saved par() list
#'
#' @param op A list of graphical parameters, e.g. from
#'   `par(no.readonly = TRUE)`.
#'
#' @returns `op` without the parameters in `layout_pars`, so that `par(op)`
#'   restores the plotting state without disturbing an `mfrow`/`layout()`
#'   arrangement.
#'
#' @keywords internal
par_safe = function(op) {
  op[setdiff(names(op), layout_pars)]
}


# Graphical parameter vectors that should count as unchanged: absolute
# tolerance, so floating-point noise from a display-list replay (~1e-15) does
# not read as a user change.
near_equal = function(x, y, tol = 1e-8) {
  length(x) == length(y) && all(abs(x - y) < tol)
}

# Was `op$plt` set explicitly, rather than derived from the margins? R does not
# say, but a derived plt equals mai/fin exactly. (A region set explicitly to
# its derived value is indistinguishable, and harmless to treat as derived.)
plt_is_explicit = function(op) {
  fin = op[["fin"]]
  mai = op[["mai"]]
  if (is.null(fin) || is.null(mai) || any(fin <= 0)) return(FALSE)
  derived = c(
    mai[2] / fin[1], 1 - mai[4] / fin[1],
    mai[1] / fin[2], 1 - mai[3] / fin[2]
  )
  !near_equal(op[["plt"]], derived)
}


#' Restore the original plot region
#'
#' @description A theme applies its margins through the `before.plot.new` hook,
#'   so they live in the current graphics state but never reach `par()`.
#'   Rolling an ephemeral theme back therefore leaves `par(plt)` describing a
#'   different region than the one we just drew into. Base R recomputes the
#'   device clipping rectangle from `par()`, but only when `xpd` changes, so
#'   anything added afterwards gets silently truncated to the wrong rectangle
#'   as soon as some intervening call touches `xpd` (e.g. `box()`, `mtext()`,
#'   or `type_text(xpd = NA)`). See #629.
#'
#'   Fix: put the original (drawn-into) region back, then hand `mar_before`
#'   back at the next `plot.new()` so the theme's margins don't leak into the
#'   following plot.
#'
#'   The region is put back inside `recordGraphics()`. A plain
#'   `par(plt = ...)` would be recorded on the display list with this size's
#'   values, so a replay at another size (e.g. a window resize) would end in
#'   the old region. The recorded version re-reads the region from
#'   `.saved_par_after`, which the replay has just re-recorded at the new size.
#'
#' @param mar_before Pre-theme inner margins (from par("mar"))
#'
#' @returns NULL (called for side effect of resetting par("plt"))
#'
#' @keywords internal
restore_plot_region = function(mar_before) {
  if (is.null(dev.list())) return(invisible(NULL))
  # read .saved_par_after directly: get_saved_par()'s match.arg() costs more
  # than everything else here put together
  dplt = .tinyplot_env[[".saved_par_after"]][["plt"]]
  if (is.null(dplt) || near_equal(par("plt"), dplt)) return(invisible(NULL))
  arm_mar_reset(mar_before)
  recordGraphics(
    reinstate_plot_region(),
    list = list(),
    env = getNamespace("tinyplot")
  )
  invisible(NULL)
}

# The recorded half of restore_plot_region(): runs now and on every replay.
reinstate_plot_region = function() {
  dplt = .tinyplot_env[[".saved_par_after"]][["plt"]]
  if (!is.null(dplt)) par(plt = dplt)
  refresh_pending_mar()
}


# Hand `mar` back at the next plot.new(). A tinyplot leaves its own margins in
# place on exit (they include e.g. an outer legend's space), so that
# tinyplot_add() and low-level calls like abline() still draw into the same
# region; the next plot then starts from `mar` again.
#
# Pending resets are kept per device (keyed by device number), so that drawing
# on another device in between doesn't lose this one's. Each entry holds the
# caller's `mar` plus sentinels describing the state we left behind (`mar`,
# `plt`); see reset_pending_mar() for how they are read.
# Arming stores the caller's `mar` only. Follow it with a recorded refresh
# (record_mar_refresh(), or reinstate_plot_region()), which fills in the
# sentinels now and again on every replay. (Until it does, the hand-back
# doesn't fire: the safe default.)
arm_mar_reset = function(mar) {
  dev = dev.cur()
  pending = .tinyplot_env[[".mar_pending"]]
  pending[[as.character(dev)]] = list(mar = mar, dev = dev)
  .tinyplot_env[[".mar_pending"]] = pending
  install_mar_reset_hook()
  invisible(NULL)
}

# Point the current device's pending reset (if it has one) at the current
# state. Recorded on the display list (record_mar_refresh()), so that it runs
# last on a replay: a resize re-measures the legend (its space can shift by
# ~0.02 lines) and changes `plt`, which would otherwise make the sentinels
# stale. Never creates an entry, so replaying onto another device (dev.copy(),
# a recorded plot) can't arm that device with this one's margins.
refresh_pending_mar = function() {
  pending = .tinyplot_env[[".mar_pending"]]
  key = as.character(dev.cur())
  this = pending[[key]]
  if (is.null(this) || !identical(dev.cur(), this[["dev"]])) {
    return(invisible(NULL))
  }
  cur = par(c("mar", "plt"))
  this[["mar_left"]] = cur[["mar"]]
  this[["plt"]] = cur[["plt"]]
  pending[[key]] = this
  .tinyplot_env[[".mar_pending"]] = pending
  invisible(NULL)
}

record_mar_refresh = function() {
  recordGraphics(
    refresh_pending_mar(),
    list = list(),
    env = getNamespace("tinyplot")
  )
}


# Apply a pending margin hand-back now. Called by the hook below, and directly
# at the start of each new tinyplot() so that everything it measures before its
# first plot.new() already sees the handed-back margins.
#
# - The user set `mar` since: theirs wins, do nothing.
# - Otherwise restore the caller's `mar`. That also recomputes `plt`, which is
#   right if nothing changed or if the user moved to another cell
#   (par(mfrow = ...), layout(), ...: plt moves, mar doesn't).
# - If the live `plt` is explicit (not derived from the margins) and differs
#   from the region we left behind, the user set it (par(plt = ...) or
#   par(pin = ...)), possibly after moving to another cell: put it back after
#   restoring `mar`. Both conditions are needed. Under an ephemeral theme our
#   own region is explicit too (restore_plot_region()), and an explicit plt
#   survives par(mfrow = ...), so "explicit" alone would hand the themed
#   region on to the next plot.
# Restoring `mar` regardless matters: skipping it would let the next tinyplot()
# start from our legend margins and add the legend's space again.
reset_pending_mar = function() {
  pending = .tinyplot_env[[".mar_pending"]]
  if (is.null(pending)) return(invisible(NULL))
  key = as.character(dev.cur())
  this = pending[[key]]
  if (is.null(this)) return(invisible(NULL))
  # Consume this device's reset. A closed device's reset stays until its number
  # is reused; identical() and the sentinels below then reject it.
  pending[[key]] = NULL
  .tinyplot_env[[".mar_pending"]] = if (length(pending)) pending
  # identical() also compares the device name, so a device of another type
  # that reused this number is ignored. (A same-type replacement passes; the
  # sentinels below then decide, and rarely match on a fresh device.)
  if (!identical(dev.cur(), this[["dev"]])) return(invisible(NULL))
  live = par(c("mar", "plt", "mai", "fin"))
  if (!near_equal(live[["mar"]], this[["mar_left"]])) return(invisible(NULL))
  user_plt = plt_is_explicit(live) && !near_equal(live[["plt"]], this[["plt"]])
  par(mar = this[["mar"]])
  if (user_plt) par(plt = live[["plt"]])
  invisible(NULL)
}


is_mar_reset_hook = function(h) isTRUE(attr(h, "tinyplot_mar"))

# Make sure the current mar_reset_hook is registered, first in line (so that a
# theme's own margin hook still has the last word), replacing any copy from an
# earlier load of the namespace. That copy reads the old namespace's state, so
# it can't serve resets armed by this one. (It is deliberately not removed on
# unload: until a new reset is armed it is what finishes one the old namespace
# armed.) Cheap when nothing needs doing, which matters because every
# tinyplot_add() layer under an ephemeral theme re-arms.
install_mar_reset_hook = function() {
  hks = getHook("before.plot.new")
  ours = vapply(hks, is_mar_reset_hook, logical(1))
  current = vapply(hks, identical, logical(1), mar_reset_hook)
  if (sum(current) == 1L && !any(ours & !current)) return(invisible(NULL))
  setHook(
    "before.plot.new",
    c(list(mar_reset_hook), hks[!ours]),
    action = "replace"
  )
  invisible(NULL)
}

# Left registered once installed, so that re-arming is a bare assignment. A
# no-op unless some plot has armed it.
mar_reset_hook = structure(
  function() reset_pending_mar(),
  tinyplot_mar = TRUE
)


# Convert colour(s) to HCL-like (Luv) coordinates, preserving alpha. Helper for
# seq_palette(). (Originally lived in type_spineplot.R.)
#' @importFrom grDevices col2rgb convertColor hcl
to_hcl = function(x) {
    x = t(col2rgb(x, alpha = TRUE)/255)
    alpha = x[, 4]
    x = x[, 1:3]
    x = convertColor(x, from = "sRGB", to = "Luv")
    x = cbind(H = atan2(x[, 3L], x[, 2L]) * 180/pi, C = sqrt(x[, 2L]^2 + x[, 3L]^2), L = x[, 1L])
    x[is.na(x[, 1L]), 1L] = 0
    x[x[, 1L] < 0, 1L] = x[x[, 1L] < 0, 1L] + 360
    attr(x, "alpha") = alpha
    return(x)
}

# Is a colour (effectively) neutral grey, i.e. has near-zero chroma? Used to
# decide when a single-group fill should fall back to a plain grey rather than a
# coloured tint (see by_bg() and draw_spineplot()). Black, white, and greys are
# all achromatic; any palette hue is not.
is_achromatic = function(x, tol = 1) {
  drop(to_hcl(x))[2L] < tol
}

# Build an n-step sequential ramp from colour `x` toward near-white, in HCL
# space (reduces chroma, increases lightness). Used for single-group fills
# (boxplot/violin/barplot/histogram), ridge fills, legend swatches, and
# spineplot shading. `seq_palette(col, 3)[3]` is thus a lighter-but-*opaque*
# tint of `col`. When `grayscale = TRUE`, returns a neutral grey ramp via
# gray.colors() instead (used by spineplot when no colour grouping is active).
#' @importFrom grDevices gray.colors
seq_palette = function(x, n, power = 1.5, grayscale = FALSE) {
    if (isTRUE(grayscale)) return(gray.colors(n))
    x = drop(to_hcl(x[1L]))
    alpha = attr(x, "alpha")
    hcl(
      h = x[1L],
      c = seq.int(from = x[2L]^(1/power), to = 0, length.out = n + 1)[1L:n]^power,
      l = 100 - seq.int(from = (100 - x[3L])^(1/power), to = pmin(8, (100 - x[3L])/2)^(1/power), length.out = n)^power,
      alpha = alpha
    )[1L:n]
}

# Equally-spaced prediction grid across the range of `x`, for model types that
# draw a fitted curve. The grid is built on the log scale if the x-axis is
# logarithmic, since a grid that is uniform in data space bunches into the
# right-hand decades and leaves the left of the plot as a few straight
# segments. `log` is the par-style string, i.e. "x", "xy", etc.
model_grid = function(x, n = 100, log = "") {
    rng = range(x, na.rm = TRUE)
    if (grepl("x", log %||% "", fixed = TRUE) && all(rng > 0)) {
        rng = log10(rng)
        return(10^seq(rng[1L], rng[2L], length.out = n))
    }
    seq(rng[1L], rng[2L], length.out = n)
}


## Row-bind a list of data frames, like do.call(rbind, lst) but much faster
## for many pieces: each column is combined in a single unlist() rather than
## by rbind.data.frame's per-piece assignments (which are particularly slow
## for factors). Row names are reset. NULL pieces are skipped and an empty
## list gives NULL, as with rbind. Pieces may also be plain lists of columns,
## which is much cheaper than data.frame() for many small pieces: they're
## treated as data.frame() would treat them, dropping NULL columns and
## recycling length-1 ones. Inputs the fast path can't reproduce 1:1
## (differing column names, factor/character mixes, differing classed
## attributes, list or matrix columns) fall back to rbind itself.
rbind_dfs = function(lst) {
  lst = lst[!vapply(lst, is.null, logical(1))]
  if (!length(lst)) return(NULL)
  lst = lapply(lst, function(d) {
    if (is.data.frame(d)) return(d)
    d = d[!vapply(d, is.null, logical(1))]
    n = if (length(d)) max(lengths(d)) else 0L
    d = lapply(d, function(v) if (length(v) == n) v else rep(v, length.out = n))
    structure(d, row.names = .set_row_names(n), class = "data.frame")
  })
  nms = names(lst[[1]])
  fast = length(nms) > 0 &&
    all(vapply(lst, function(d) identical(names(d), nms), logical(1)))
  if (fast) {
    # by position, as duplicated names would make `[[` pick the first match
    out = lapply(seq_along(nms), function(j) bind_vecs(lapply(lst, `[[`, j)))
    fast = !any(vapply(out, is.null, logical(1)))
  }
  if (fast) {
    names(out) = nms
    attr(out, "row.names") = .set_row_names(length(out[[1L]]))
    class(out) = "data.frame"
  } else {
    out = do.call(rbind, unname(lst))
    rownames(out) = NULL
  }
  out
}

## Combine one column's pieces for rbind_dfs(); NULL means "can't, fall back".
bind_vecs = function(vals) {
  # matrix (or array) columns would be flattened by unlist()
  plain = function(v) is.atomic(v) && is.null(dim(v))
  if (!all(vapply(vals, plain, logical(1)))) return(NULL)
  objs = vapply(vals, is.object, logical(1))
  # plain vectors coerce up the same hierarchy as rbind (logical < ... <
  # character); unordered factors union their levels in order, as rbind does
  if (!any(objs)) return(unlist(vals, use.names = FALSE))
  facs = vapply(vals, function(v) identical(class(v), "factor"), logical(1))
  if (all(facs)) return(unlist(vals, use.names = FALSE))
  if (!all(objs)) return(NULL)
  # other classed vectors (Date, POSIXct, ordered, ...) only when every piece
  # carries the same attributes, which then carry over unchanged
  attrs = lapply(vals, function(v) {
    a = attributes(v)
    a[names(a) != "names"]
  })
  if (!all(vapply(attrs, identical, logical(1), attrs[[1L]]))) return(NULL)
  out = unlist(lapply(vals, unclass), use.names = FALSE)
  attributes(out) = attrs[[1L]]
  out
}
