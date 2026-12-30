#
## Input Sanitization -----
#

#' Sanitize and normalize legend input
#'
#' @description Converts various legend input formats (NULL, character, list,
#'   call) into a standardized legend_args list with an "x" position element.
#'
#' @param legend Legend specification (NULL, character, list, or call)
#' @param legend_args Existing legend_args list to merge with
#'
#' @returns Normalized legend_args list with at least an "x" element
#'
#' @keywords internal
sanitize_legend = function(legend, legend_args) {
  if (is.null(legend_args[["x"]])) {

    # Normalize legend to a list
    largs = if (is.null(legend)) {
      list(x = "right!")
    } else if (is.character(legend)) {
      list(x = legend)
    } else if (is.list(legend)) {
      # Handle unnamed first element as position
      if (length(legend) >= 1 && is.character(legend[[1]]) &&
          (is.null(names(legend)) || names(legend)[1] == "")) {
        names(legend)[1] = "x"
      }
      legend
    } else if (inherits(legend, c("call", "name"))) {
      # Convert call to list and handle unnamed first arg as position
      new_legend = as.list(legend)[-1]  # Remove function name
      if (length(new_legend) >= 1 && (is.null(names(new_legend)) || names(new_legend)[1] == "")) {
        names(new_legend)[1] = "x"
      }
      # Evaluate language elements so e.g. c(0, 1, 2) becomes a real vector
      for (nm in names(new_legend)) {
        if (is.language(new_legend[[nm]])) {
          new_legend[[nm]] = eval(new_legend[[nm]])
        }
      }
      new_legend
    } else {
      list(x = "right!")  # Fallback
    }

    # Ensure position exists
    if (is.null(largs[["x"]])) largs[["x"]] = "right!"

    # Merge
    legend_args = modifyList(legend_args, largs, keep.null = TRUE)
  }

  legend_args
}


#
## Helper Functions -----
#

# Unit conversion helpers (used extensively throughout legend positioning)
lines_to_npc_x = function(val) {
  grconvertX(val, from = "lines", to = "npc") - grconvertX(0, from = "lines", to = "npc")
}

lines_to_user_x = function(val) {
  grconvertX(val, from = "lines", to = "user") - grconvertX(0, from = "lines", to = "user")
}

lines_to_npc_y = function(val) {
  grconvertY(val, from = "lines", to = "npc") - grconvertY(0, from = "lines", to = "npc")
}

lines_to_user_y = function(val) {
  grconvertY(val, from = "lines", to = "user") - grconvertY(0, from = "lines", to = "user")
}


# The outer legend's space ("soma") lives in the plot's own inner margin on the
# legend side, never in par("oma"). Setting oma (or omd), even to its current
# value, makes R jump to the last figure of an mfrow/layout arrangement, so
# touching it here would break any multi-figure layout. (#329)
#
# Write the soma onto `omar` (the legend's base margins) on the legend's side.
# Returns the soma added to each side, as c(bottom, left, top, right).
apply_legend_soma = function(legend_env, soma) {
  added = c(0, 0, 0, 0)
  if (legend_env$outer_side) {
    side = if (legend_env$outer_right) 4 else 2
    added[side] = soma
  } else if (legend_env$outer_end) {
    if (legend_env$outer_bottom) {
      added[1] = soma
      if (legend_env$has_cap) added[1] = added[1] + get_tpar("cex.cap", 1) + 0.2
    } else if (!is.null(legend_env$dynmar_title_mar)) {
      legend_env$omar[3] = legend_env$dynmar_title_mar
      added[3] = soma
    } else {
      added[3] = soma
    }
  }
  legend_env$omar = legend_env$omar + added
  # Kept on the env (not just a global) so that code replayed after the legend
  # on a resize reads the soma re-measured for the new size; see legend_mar().
  legend_env$mar_added = added
  # The "top!" band as first drawn, which dynmar_computed[3] has baked in.
  legend_env$top_added0 = legend_env$top_added0 %||% added[3]
  par(mar = legend_env$omar)
  if (added[3] > 0) set_environment_variable(.top_legend_soma = soma)
  invisible(added)
}


# Add an outer "right!"/"left!"/"bottom!" legend's space to margins `mar` that
# were computed without it (e.g. dynmar_computed). Call this inside
# recordGraphics(), with the legend env bound there too: the legend's soma is
# re-measured on every replay, and is not exactly size-invariant. "top!" has
# its own path (dynmar_title_mar), and `mar` already holds its band as first
# drawn, so side 3 only gets the change since then (a stack of "top!" legends
# can switch between one row and several on a resize).
legend_mar = function(mar, legend_env = NULL) {
  added = if (is.environment(legend_env)) legend_env$mar_added
  if (!is.null(added)) {
    mar[-3] = mar[-3] + added[-3]
    mar[3] = mar[3] + added[3] - legend_env$top_added0
  }
  mar
}


# Adjust margins for outer legend placement, measure, and apply soma
legend_outer_margins = function(legend_env, apply = TRUE) {
  omar = legend_env$omar
  lmar = legend_env$lmar

  # Step 1: Prepare margins before measuring
  if (legend_env$outer_side) {
    # Extra bump for types with a secondary (RHS) axis when an outer legend is
    # present, to accommodate that axis (e.g. spineplot).
    if (isTRUE(legend_env$type_hints[["has_rhs_axis"]])) {
      lmar[1] = lmar[1] + 1.1
    }

    # Set inner margins before fake legend is drawn
    if (legend_env$outer_right) {
      omar[4] = 0
    } else {
      # For outer left we have to account for the y-axis label too
      omar[2] = par("mgp")[1] + 1 * par("cex.lab")
    }
    par(mar = omar)

    if (legend_env$new_plot) {
      plot.new()
      # For themed + dynamic plots, reinstate adjusted plot margins
      if (legend_env$dynmar) {
        omar = par("mar")
        if (legend_env$outer_right) {
          omar[4] = 0
        } else {
          omar[2] = par("mgp")[1] + 1 * par("cex.lab")
        }
        par(mar = omar)
      }
    }

  } else if (legend_env$outer_end) {
    # Set inner margins before fake legend is drawn
    if (legend_env$outer_bottom) {
      omar[1] = par("mgp")[1] + 1 * par("cex.lab")
      if (legend_env$has_sub && (is.null(.tpar[["side.sub"]]) || .tpar[["side.sub"]] == 1)) {
        omar[1] = omar[1] + 1 * par("cex.sub")
      }
    }
    par(mar = omar)

    if (legend_env$new_plot) {
      plot.new()
      # For themed + dynamic plots, reinstate adjusted plot margins
      if (legend_env$dynmar) {
        omar = par("mar")
        if (legend_env$outer_bottom) {
          omar[1] = par("mgp")[1] + 1 * par("cex.lab")
          if (legend_env$has_sub && (is.null(.tpar[["side.sub"]]) || .tpar[["side.sub"]] == 1)) {
            omar[1] = omar[1] + 1 * par("cex.sub")
          }
        }
        par(mar = omar)
      }
    }
  } else {
    if (legend_env$new_plot) plot.new()
  }

  # Update legend environment with prepared margins
  legend_env$omar = omar
  legend_env$lmar = lmar

  # Without a fresh plot.new() (i.e. a second legend in a multi-legend), the
  # par(mar) above leaves R's character-size mapping stale until the
  # coordinate system is next set, so legend(plot = FALSE) would mis-measure
  # the width. Re-setting usr refreshes it, and is safe on log axes too.
  if (!legend_env$new_plot) par(usr = par("usr"))

  # Step 2: Measure legend dimensions
  legend_env$dims = measure_fake_legend(legend_env)

  # Step 3: Apply soma if drawing
  if (apply) apply_legend_soma(legend_env, legend_soma(legend_env))
}


# Space (in lines) an outer legend needs on its side: the legend box plus the
# inner and outer legend margins (lmar).
legend_soma = function(legend_env) {
  soma = if (legend_env$outer_side) {
    grconvertX(legend_env$dims$rect$w, to = "lines") - grconvertX(0, to = "lines")
  } else if (legend_env$outer_end) {
    grconvertY(legend_env$dims$rect$h, to = "lines") - grconvertY(0, to = "lines")
  } else {
    0
  }
  soma + sum(legend_env$lmar)
}


# Calculate legend inset for outer placement. The axis-label space between the
# plot and a "left!"/"bottom!" legend is the base margin on that side, i.e.
# before the legend's own soma was added to it.
measure_legend_inset = function(legend_env) {
  mar_base = legend_env$omar_base %||% par("mar")
  if (legend_env$outer_side) {
    inset_val = lines_to_npc_x(legend_env$lmar[1])
    # Extra space needed for "left!" because of lhs inner margin
    if (!legend_env$outer_right) {
      inset_val = inset_val + lines_to_npc_x(mar_base[2])
    }
    c(1 + inset_val, 0)

  } else if (legend_env$outer_end) {
    # Note: Y-direction uses grconvertY (not lines_to_npc_x which is X-only)
    inset_val = grconvertY(legend_env$lmar[1], from = "lines", to = "npc") -
                grconvertY(0, from = "lines", to = "npc")
    if (legend_env$outer_bottom) {
      # Extra space needed for "bottom!" because of lhs inner margin
      inset_bump = grconvertY(mar_base[1], from = "lines", to = "npc") -
                   grconvertY(0, from = "lines", to = "npc")
      inset_val = inset_val + inset_bump
    } else {
      epsilon_bump = grconvertY(legend_env$topmar_epsilon, from = "lines", to = "npc") -
                     grconvertY(0, from = "lines", to = "npc")
      inset_val = inset_val + epsilon_bump
    }
    c(0, 1 + inset_val)

  } else {
    0
  }
}


compute_ljust_text_width = function(legend_env) {
  if (!isTRUE(legend_env$ljust)) return(invisible(NULL))

  args_oh = modifyList(legend_env$args,
    list(plot = FALSE, title = NULL, text.width = 0), keep.null = TRUE)
  overhead = do.call("legend", args_oh)$rect$w

  args_nat = modifyList(legend_env$args,
    list(plot = FALSE, text.width = NULL), keep.null = TRUE)
  target_w = do.call("legend", args_nat)$rect$w

  tw_needed = target_w - overhead
  if (tw_needed > 0) {
    legend_env$args[["text.width"]] = tw_needed
  }
}


# Internal workhorse for legend rendering: draws all of a plot's legends.
# Called inside recordGraphics() (see render_legends()), so every
# coordinate-dependent step is re-run when the plot window is resized. Doing
# all the legends in one pass is what lets them stack: each one is placed
# against the plot region that the others' shared space leaves, which a
# legend drawn in its own recordGraphics() call could not see. (#472)
tinylegends = function(envs) {
  e1 = envs[[1]]

  for (legend_env in envs) {
    # Reset to base values (before soma/inset were applied). The envs are
    # passed by reference, so modifications persist across replays.
    legend_env$omar = legend_env$omar_base
    legend_env$args[["inset"]] = legend_env$inset_base

    # Clear stale text.width before measuring (measurement doesn't need it)
    if (isTRUE(legend_env$ljust)) {
      legend_env$args[["text.width"]] = NULL
    }

    # Re-measure legend dimensions, but only when the device has actually
    # changed. setup_legend() already measured on this device, so on the
    # initial draw the result is still current and a measuring pass costs
    # about as much as drawing the legend itself. A resize, or a replay onto a
    # different device, fails the key comparison and forces the re-measure.
    if (is.null(legend_env$dims) || !identical(legend_env$dims_dev, legend_dev_key())) {
      legend_env$dims = measure_fake_legend(legend_env)
    }
  }

  # Reserve one band in the margin for all the legends, and share it.
  apply_legend_soma(e1, legend_band_soma(envs))
  for (legend_env in envs) {
    legend_env$omar = e1$omar
    legend_env$mar_added = e1$mar_added
    # Calculate inset for legend positioning
    legend_env$inset = measure_legend_inset(legend_env)
  }

  # Refresh R's coordinate mapping for the plot region the band leaves, so
  # that the insets below are measured against it. par(mar) moves the region
  # but leaves the mapping (and the clipping region) stale; re-setting usr
  # refreshes the mapping, and clip() moves the clipping region, as a
  # plot.new() would. Not plot.new() itself: this runs on every replay, where
  # it would fire the before.plot.new hooks (and so the margin hand-back meant
  # for the user's next plot) part-way through redrawing this one.
  usr = par("usr")
  par(usr = usr)
  clip(usr[1], usr[2], usr[3], usr[4])

  for (legend_env in envs) {
    # Recompute text.width in the final coordinate context
    if (isTRUE(legend_env$ljust)) {
      compute_ljust_text_width(legend_env)
    }

    # Set the inset in legend args
    legend_env$args[["inset"]] = if (legend_env$user_inset) {
      legend_env$args[["inset"]] + legend_env$inset
    } else {
      legend_env$inset
    }
    legend_env$gradient_shift = c(0, 0)
  }

  # More than one legend, or one that is not centred, gets explicit offsets.
  if (length(envs) > 1 || e1$adj != 0.5) stack_legends(envs)

  for (legend_env in envs) draw_one_legend(legend_env)

  # Caption beneath a "bottom!" legend: last line of the figure region,
  # justified across the figure's width (not the plot's).
  if (e1$outer_bottom && e1$has_cap) {
    adj_cap = get_tpar(c("adj.cap", "adj")) %||% par("adj")
    mtext(
      e1$cap_text,
      side = 1,
      line = e1$omar[1] - 1,
      at = grconvertX(adj_cap, from = "nfc", to = "user"),
      adj = adj_cap,
      xpd = NA,
      cex = get_tpar("cex.cap", 1),
      col = get_tpar("col.cap", "black"),
      font = get_tpar("font.cap", 1),
      las = 1
    )
  }
}


# Draw one legend whose position (keyword and inset) is already settled.
draw_one_legend = function(legend_env) {
  if (legend_env$gradient) {
    # Ensure col is set correctly for gradients
    if (!more_than_n_unique(legend_env$args[["col"]], 1)) {
      if (!is.null(legend_env$args[["pt.bg"]]) && length(legend_env$args[["pt.bg"]]) == 100) {
        legend_env$args[["col"]] = legend_env$args[["pt.bg"]]
      }
    }

    draw_gradient_swatch(
      legend_args = legend_env$args,
      fklgnd = legend_env$dims,
      lmar = legend_env$lmar,
      outer_side = legend_env$outer_side,
      outer_end = legend_env$outer_end,
      outer_right = legend_env$outer_right,
      outer_bottom = legend_env$outer_bottom,
      user_inset = legend_env$user_inset,
      mar_base = legend_env$omar_base,
      shift = legend_env$gradient_shift
    )
  } else {
    do.call("legend", legend_env$args)
  }
}


# Measure legend dimensions using a fake (non-plotted) legend
# Identity of the device a legend measurement belongs to. Size alone is not
# enough: replaying or copying a display list onto a same-sized device with a
# different backend (dev.copy(), dev.print(), an IDE's plot export) yields
# different text metrics, so the device itself has to be part of the key.
# dev.cur() is a named integer, so this captures the backend as well as the
# device number.
legend_dev_key = function() {
  list(dev = dev.cur(), size = dev.size())
}


measure_fake_legend = function(legend_env) {
  fklgnd.args = modifyList(
    legend_env$args,
    list(plot = FALSE),
    keep.null = TRUE
  )

  if (legend_env$gradient) {
    lgnd_labs_tmp = na.omit(fklgnd.args[["legend"]])
    if (length(lgnd_labs_tmp) < 5L) {
      nmore = 5L - length(lgnd_labs_tmp)
      lgnd_labs_tmp = c(lgnd_labs_tmp, rep("", nmore))
    }
    fklgnd.args = modifyList(
      fklgnd.args,
      list(legend = lgnd_labs_tmp),
      keep.null = TRUE
    )
    if (legend_env$outer_end) {
      fklgnd.args = modifyList(
        fklgnd.args,
        list(title = NULL),
        keep.null = TRUE
      )
    }
  }

  # Record which device this measurement was taken on, so callers can tell
  # whether a cached result is still valid (see tinylegends()).
  legend_env$dims_dev = legend_dev_key()

  dims = do.call("legend", fklgnd.args)
  # The same size in inches, which (unlike user units) doesn't depend on the
  # plot region, so stack_legends() can reuse it after the band moves the
  # region instead of measuring again. legend() sizes the box from text and
  # character widths only.
  legend_env$dims_in = c(
    grconvertX(dims$rect$w, to = "inches") - grconvertX(0, to = "inches"),
    grconvertY(dims$rect$h, to = "inches") - grconvertY(0, to = "inches")
  )
  dims
}


## Stacking several legends -----
#
# All of a plot's outer legends share one band in the margin on their side
# (one `mar` entry, applied once). Side legends ("right!", "left!") stack top
# to bottom in the band; end legends ("bottom!", "top!") sit side by side, or,
# if that is wider than the plot, one row each. `align` (a legend arg, #663)
# places the whole block within the plot's extent along the band.

# Space between stacked legends, in lines.
legend_gap = 0.5

# Margin (in lines) the band needs for all of `envs`. Called before the band
# is applied, with each legend measured against the current plot region.
legend_band_soma = function(envs) {
  e1 = envs[[1]]
  e1$rows = FALSE
  if (length(envs) == 1L) return(e1$soma_target %||% legend_soma(e1))
  somas = vapply(envs, legend_soma, numeric(1))
  if (!e1$outer_end) return(max(somas))
  # End legends: side by side if they fit in the plot's width, else one row
  # each, so that the heights add up (sharing one lmar).
  w_in = vapply(envs, function(e) legend_extent(e)[1], numeric(1))
  gap_in = grconvertX(legend_gap, "lines", "inches") - grconvertX(0, "lines", "inches")
  d = plot_mar_shift(e1)
  room_in = par("pin")[1] -
    (grconvertX(d[2] + d[4], "lines", "inches") - grconvertX(0, "lines", "inches"))
  e1$rows = sum(w_in) + gap_in * (length(envs) - 1) > room_in
  if (!e1$rows) return(max(somas))
  sum(somas - sum(e1$lmar)) + legend_gap * (length(envs) - 1) + sum(e1$lmar)
}


# Width and height (inches) that a legend takes up. A gradient legend at the
# end is laid out by hand (title, then swatch; see draw_gradient_swatch()), so
# its width is that rather than its stand-in key's.
legend_extent = function(legend_env) {
  ext = legend_env$dims_in
  if (legend_env$gradient && legend_env$outer_end) {
    labs = legend_env$args[["legend"]]
    ext[1] = strwidth(paste0(legend_env$args[["title"]], " "), units = "inches") +
      grconvertX(5 + 1, "lines", "inches") - grconvertX(0, "lines", "inches") +
      strwidth(tail(labs, 1), units = "inches") / 2
  }
  ext
}


# How far (in lines, per side) the plot's own margins will exceed the current
# ones: nonzero only under a dynamic theme (see stack_legends()).
plot_mar_shift = function(legend_env) {
  if (is.null(legend_env$mar_plot)) return(numeric(4))
  legend_env$mar_plot - par("mar")
}


# Turn each legend's inset (as measure_legend_inset() set it, for a lone
# centred legend) into its place in the stack, and its keyword into the
# matching corner. Runs after the band is applied, in the final plot region.
stack_legends = function(envs) {
  e1 = envs[[1]]
  n = length(envs)
  usr = par("usr")
  dx = usr[2] - usr[1]
  dy = usr[4] - usr[3]
  # Extents in npc of the final plot region.
  pin = par("pin")
  ext = lapply(envs, function(e) legend_extent(e) / pin)
  w = vapply(ext, `[`, numeric(1), 1)
  h = vapply(ext, `[`, numeric(1), 2)
  adj = e1$adj

  # Where the plot will be along the band, in npc of the current region: from
  # `lo` to `hi`. Usually the whole region. But under a dynamic theme, the
  # legend is placed against the theme's margins (its hook reset them at
  # plot.new()), and tinyplot() reinstates its own afterwards, which moves the
  # plot. Aligning to the current region would then miss the plot.
  d = plot_mar_shift(e1)
  if (e1$outer_side) {
    lo = lines_to_npc_y(d[3])
    hi = 1 - lines_to_npc_y(d[1])
  } else {
    lo = lines_to_npc_x(d[2])
    hi = 1 - lines_to_npc_x(d[4])
  }
  room = hi - lo

  if (e1$outer_side) {
    gap = lines_to_npc_y(legend_gap)
    span = sum(h) + gap * (n - 1)
    top0 = lo + adj * (room - span)
    along = top0 + c(0, cumsum(h + gap))[seq_len(n)]
    # Across the band: left-justified legends share their left edge,
    # centred ones their centre. (A "left!" band is anchored on its right.)
    across = if (e1$ljust_mode == "center") {
      (max(w) - w) / 2
    } else if (e1$outer_right) {
      rep(0, n)
    } else {
      max(w) - w
    }
  } else {
    gap = lines_to_npc_x(legend_gap)
    if (isTRUE(e1$rows)) {
      along = lo + adj * (room - w)
      gapy = lines_to_npc_y(legend_gap)
      # Rows run away from the plot, with the first legend nearest to it for
      # "bottom!" and furthest from it for "top!", so they read top to bottom.
      step = h + gapy
      across = if (e1$outer_bottom) {
        c(0, cumsum(step))[seq_len(n)]
      } else {
        rev(c(0, cumsum(rev(step)))[seq_len(n)])
      }
    } else {
      span = sum(w) + gap * (n - 1)
      left0 = lo + adj * (room - span)
      along = left0 + c(0, cumsum(w + gap))[seq_len(n)]
      across = rep(0, n)
    }
  }

  for (i in seq_len(n)) {
    e = envs[[i]]
    inset = e$args[["inset"]]
    if (e$outer_side) {
      # Default: vertically centred, i.e. top at (1 - h) / 2 below the plot top.
      if (e$gradient) {
        # The shift is from the centred swatch, so drop any corner anchor
        # ("topright!" with `align`).
        e$args[["x"]] = sub("^(top|bottom)", "", e$args[["x"]])
        sgn = if (e$outer_right) 1 else -1
        e$gradient_shift = c(sgn * across[i] * dx, ((1 - h[i]) / 2 - along[i]) * dy)
      } else {
        e$args[["x"]] = if (e$outer_right) "topleft" else "topright"
        e$args[["inset"]] = c(inset[1] + across[i], inset[2] + along[i])
      }
    } else {
      if (e$gradient) {
        # Default: swatch centred, with its title hanging off to the left.
        ttl_w = strwidth(paste0(e$args[["title"]], " "))
        left_def = (dx - lines_to_user_x(5 + 1)) / 2 - ttl_w
        sgn = if (e$outer_bottom) -1 else 1
        e$gradient_shift = c(usr[1] + along[i] * dx - left_def, sgn * across[i] * dy)
      } else {
        e$args[["x"]] = if (e$outer_bottom) "topleft" else "bottomleft"
        e$args[["inset"]] = c(inset[1] + along[i], inset[2] + across[i])
      }
    }
  }
  invisible(NULL)
}




#
## Legend Context & Preparation -----
#

## Labels for a gradient legend: one per colour, all but a few of them NA
gradient_legend_labs = function(x, ncolors, nlabs = 5) {
  labs = rep(NA, times = ncolors)
  ux = unique(x[is.finite(x)])
  if (!length(ux)) return(NULL)
  xrange = range(ux)
  px = pretty(xrange, n = nlabs)
  px = px[px >= xrange[1] & px <= xrange[2]]
  if (length(ux) == 1) {
    px = ux
  } else if (length(ux) == 2 && all(ux %in% px)) {
    px = ux
  } else if (length(px) > nlabs) {
    px = px[seq_along(px) %% 2 == 0]
  }
  pidx = rescale_num(c(xrange, px), to = c(1, ncolors))[-c(1:2)]
  labs[round(pidx)] = px
  labs
}


## Custom titles for separate legends, named by aesthetic (or `by`), as a list.
## NULL for a regular title, which goes with the first legend.
get_legend_titles = function(title) {
  nms = names(title)
  known = c("by", "fill", aes_mappable)
  if (is.null(nms) || !any(nms %in% known)) return(NULL)
  if (!all(nms %in% known)) {
    stop(
      "Legend titles must be named by aesthetic: ",
      paste0("`", known, "`", collapse = ", "), ".",
      call. = FALSE
    )
  }
  names(title)[nms == "fill"] = "bg"
  # keep plotmath, e.g. expression(by = N[1]), from being evaluated later on
  lapply(as.list(title), function(x) if (is.language(x)) as.expression(x) else x)
}

## The custom title for a legend that shows these aesthetics, else its default
legend_title = function(titles, aes, default) {
  aes = intersect(aes, names(titles))
  if (length(aes) == 0L) return(default)
  ttl = titles[[aes[1]]]
  if (isFALSE(ttl)) NULL else ttl
}


#' Prepare legend context from settings
#'
#' @description Main orchestrator that determines:
#'   - Whether to draw legend
#'   - Legend labels and formatting
#'   - Whether multi-legend is needed (for bubble charts)
#'   - Gradient legend setup for continuous grouping
#'
#' @param settings Settings environment from tinyplot
#'
#' @returns NULL (modifies settings environment in-place)
#'
#' @keywords internal
prepare_legend = function(settings) {
  env2env(
    settings,
    environment(),
    c(
      "add",
      "bubble",
      "bubble_cex",
      "by",
      "by_continuous",
      "cap",
      "cex_dep",
      "cex_fct_adj",
      "col",
      "datapoints",
      "legend",
      "legend_args",
      "legend_titles",
      "ngrps",
      "null_by",
      "sub",
      "ylab"
    )
  )

  ncolors = length(col)
  lgnd_labs = rep(NA, times = ncolors)

  # Generate labels for continuous (gradient) legends
  empty_by_gradient = FALSE
  if (isTRUE(by_continuous)) {
    lgnd_labs = gradient_legend_labs(by, ncolors)
    empty_by_gradient = is.null(lgnd_labs)
    # any bubble legend then gets the colour for missing values, as in the plot
    if (empty_by_gradient) for (a in c("col", "bg")) {
      settings[[a]] = gradient_colors(settings[[a]], rep(NA_real_, ncolors), 0:1)
    }
  }
  legend_gradient = isTRUE(by_continuous) && !empty_by_gradient

  has_legend = FALSE
  multi_legend = bubble && !null_by && !empty_by_gradient && !isFALSE(legend)
  if (empty_by_gradient && !bubble && is.null(settings$aes)) legend = "none"
  lgnd_cex = NULL

  # Normalize legend argument
  if (isFALSE(legend)) {
    legend = "none"
  } else if (isTRUE(legend)) {
    legend = NULL
  }

  if (!is.null(legend) && is.character(legend) && legend == "none") {
    legend_args[["x"]] = "none"
    multi_legend = FALSE
  }

  # Handle bubble-only legend (no grouping or no observed gradient)
  if (null_by || empty_by_gradient) {
    if (bubble && !multi_legend) {
      legend_args["title"] = list(legend_title(legend_titles, "cex", cex_dep))
      lgnd_labs = names(bubble_cex)
      lgnd_cex = bubble_cex * cex_fct_adj
    } else if (is.null(legend) && is.null(settings$aes)) {
      # (a mapped gradient has a legend without any groups, e.g. fill = ~z)
      legend = "none"
      legend_args[["x"]] = "none"
    }
  }

  legend_draw_flag = (is.null(legend) || !is.character(legend) || legend != "none" || bubble) && !isTRUE(add)
  has_sub = text_line_count(sub) > 0L
  has_cap = text_line_count(cap) > 0L

  # Generate labels for discrete legends
  if (legend_draw_flag && isFALSE(by_continuous) && (!bubble || multi_legend)) {
    if (ngrps > 1) {
      lgnd_labs = levels(as.factor(datapoints$by)) # same order as the groups
    } else {
      lgnd_labs = ylab
    }
  }

  # Types that fill their legend swatch from `col` and draw a grouped (`y_by`)
  # variant do that fill inside their own draw_*() rather than via the shared
  # `bg` channel, so `settings$bg` is NULL and the legend has nothing to mirror.
  # Resolve the swatch fill here -- this has to happen after by_aesthetics(),
  # which is where `col` becomes the resolved group palette -- so that the rest
  # of the legend machinery treats it like any other area type. The fill tracks
  # `lighten`, matching the plotted tiles.
  if (isTRUE(settings$type_hints[["legend_fills_from_col"]]) &&
      isTRUE(settings$type_info[["y_by"]])) {
    settings$bg = if (isTRUE(settings$lighten)) lighten_fill(col) else col
  }

  # Custom title for the grouping legend, by any aesthetic that varies with it
  if (is.null(settings$aes) && !null_by && !is.null(legend_titles)) {
    varies = Filter(
      function(a) length(unique(settings[[a]])) > 1L,
      setdiff(aes_mappable, c("col", if (bubble) "cex"))
    )
    ttl_aes = c("by", "col", varies)
    # If none of the named aesthetics has a legend here, keep the user's
    # title as it was passed (e.g. a single named title on a simple plot).
    if (multi_legend ||
        length(intersect(ttl_aes, names(legend_titles))) > 0L) {
      legend_args["title"] = list(legend_title(
        legend_titles, ttl_aes, settings$by_lab %||% settings$by_dep
      ))
    }
  }

  # Mapped aesthetics: one legend per variable instead of the above
  if (!is.null(settings$aes)) {
    settings$has_sub = has_sub
    settings$legend_args = legend_args
    legend_specs = if (legend_draw_flag) aes_legend_specs(settings)
    if (length(legend_specs) == 0L && !identical(legend_args[["x"]], "direct")) {
      legend = "none"
      legend_args[["x"]] = "none"
      legend_draw_flag = FALSE
    }
    lgnd_labs = aes_group_labs(settings)
    multi_legend = FALSE
    settings$legend_specs = legend_specs
  }

  env2env(
    environment(),
    settings,
    c(
      "lgnd_labs",
      "has_legend",
      "multi_legend",
      "lgnd_cex",
      "legend",
      "legend_args",
      "legend_draw_flag",
      "legend_gradient",
      "has_sub",
      "has_cap"
    )
  )
}


#' Build legend arguments list
#'
#' @description Constructs and configures the legend_args list by:
#'   - Sanitizing legend input
#'   - Setting defaults for all legend parameters
#'   - Computing positioning flags from original position (before transformation)
#'   - Adjusting position anchors for outer legends
#'   - Adjusting for special cases (gradient, horizontal, multi-column)
#'   - Populating legend_env with args and positioning flags
#'
#' @param legend_env Legend environment to populate
#' @param legend Legend placement keyword or list
#' @param legend_args Additional legend arguments
#' @param by_dep The (deparsed) "by" grouping variable name
#' @param lgnd_labs The legend labels
#' @param labeller Function, character keyword, or dictionary (named vector or
#'   list) for formatting or relabelling the labels. See [`tinylabel`] for the
#'   accepted forms.
#' @param type Plot type
#' @param pch Plotting character(s)
#' @param lty Line type(s)
#' @param lwd Line width(s)
#' @param col Color(s)
#' @param bg Background fill color(s)
#' @param cex Character expansion(s)
#' @param gradient Logical indicating gradient legend
#'
#' @returns NULL (modifies legend_env in-place)
#'
#' @keywords internal
build_legend_args = function(
  legend_env,

  # Legend specification
  legend,
  legend_args,

  # Labels and grouping
  by_dep,
  lgnd_labs,
  labeller = NULL,

  # Visual aesthetics
  type,
  pch,
  lty,
  lwd,
  col,
  bg,
  cex,

  # Configuration
  gradient
) {
  # Ensure legend_args[["x"]] is populated. When called from the main
  # tinyplot pipeline, this is a no-op (sanitize_legend short-circuits on
  # the is.null guard); when called standalone via the public draw_legend
  # entry point, this normalizes the input.
  legend_args = sanitize_legend(legend, legend_args)

  # Block alignment of an outer legend in its margin (#663). Not a legend()
  # argument, so take it out before any legend() call; see stack_legends().
  legend_env$align = legend_args[["align"]]
  legend_args[["align"]] = NULL

  # Set defaults
  if (!exists("title", where = legend_args)) legend_args[["title"]] = by_dep
  # Treat title = FALSE the same as NULL, i.e. suppress the title (#652).
  if (isFALSE(legend_args[["title"]])) legend_args[["title"]] = NULL
  legend_args[["pch"]] = legend_args[["pch"]] %||% pch
  legend_args[["lty"]] = legend_args[["lty"]] %||% lty
  legend_args[["col"]] = legend_args[["col"]] %||% col
  legend_args[["bty"]] = legend_args[["bty"]] %||% "n"
  legend_args[["horiz"]] = legend_args[["horiz"]] %||% FALSE
  legend_args[["xpd"]] = legend_args[["xpd"]] %||% NA
  legend_args[["lwd"]] = legend_args[["lwd"]] %||% lwd

  # Special handling of pt.cex for bubble plots
  if (is.null(type) || type %in% c("p", "text")) {
    legend_args[["pt.cex"]] = legend_args[["pt.cex"]] %||% (cex %||% par("cex"))
  }

  # Gradient legend adjustments
  if (gradient) {
    legend_args[["pch"]] = 22
    legend_args[["pt.cex"]] = legend_args[["pt.cex"]] %||% 3.5
    legend_args[["y.intersp"]] = legend_args[["y.intersp"]] %||% 1.25
    legend_args[["seg.len"]] = legend_args[["seg.len"]] %||% 1.25
  }

  if (identical(type, "n") && isFALSE(gradient)) {
    legend_args[["pch"]] = legend_args[["pch"]] %||% par("pch")
  }

  # Special pt.bg handling for types that need color-based fills. Types declare
  # how their swatch fill is derived via hints, rather than being matched by name
  # here; see type_spineplot(), type_ridge(), type_hexbin().
  .hints = legend_env[["type_hints"]]
  if (isTRUE(.hints[["legend_fills_from_col"]])) {
    # Types that fill their swatch with the group colour itself. The fill comes
    # via `bg` (resolved in prepare_legend for the grouped `y_by` case; NULL
    # otherwise, falling back to the group colour).
    legend_args[["pt.bg"]] = legend_args[["pt.bg"]] %||% bg %||% legend_args[["col"]]
  } else if (isTRUE(.hints[["legend_fills_from_seq_palette"]]) && isFALSE(gradient)) {
    # Types whose fill is a lighter step of the group colour's sequential ramp,
    # matching how they shade the plotted area.
    legend_args[["pt.bg"]] = legend_args[["pt.bg"]] %||% sapply(legend_args[["col"]], function(ccol) seq_palette(ccol, n = 2)[2])
  } else {
    legend_args[["pt.bg"]] = legend_args[["pt.bg"]] %||% bg
  }
  # Independently of the fill: some types outline the swatch in the foreground
  # colour rather than the group colour (e.g. spineplot's abutting tiles).
  if (isTRUE(.hints[["legend_border_fg"]])) {
    legend_args[["col"]] = par("fg")
  }

  # Set legend labels
  legend_args[["legend"]] = legend_args[["legend"]] %||% lgnd_labs
  if (length(lgnd_labs) != length(eval(legend_args[["legend"]]))) {
    warning(
      "\nUser-supplied legend labels do not match the number of groups.\n",
      "Defaulting to automatic labels determined by the group splits in `by`,\n"
    )
    legend_args[["legend"]] = lgnd_labs
  }

  # Apply label formatter if provided
  if (!is.null(legend_args[["labeller"]])) {
    labeller = legend_args[["labeller"]]
    legend_args[["labeller"]] = NULL
    legend_args[["legend"]] = tinylabel(legend_args[["legend"]], labeller = labeller)
  }

  if (isTRUE(gradient)) {
    legend_args[["ncol"]] = NULL
  }

  # Determine positioning flags for anchor adjustment
  outer_side = outer_end = outer_right = outer_bottom = FALSE
  if (grepl("right!$|left!$", legend_args[["x"]])) {
    outer_side = TRUE
    outer_right = grepl("right!$", legend_args[["x"]])
  } else if (grepl("bottom!$|top!$", legend_args[["x"]])) {
    outer_end = TRUE
    outer_bottom = grepl("bottom!$", legend_args[["x"]])
  }

  # Adjust position anchor (we'll position relative to opposite side)
  if (outer_end) {
    if (outer_bottom) {
      legend_args[["x"]] = gsub("bottom!$", "top", legend_args[["x"]])
    } else {
      legend_args[["x"]] = gsub("top!$", "bottom", legend_args[["x"]])
    }
  } else if (outer_side) {
    if (outer_right) {
      legend_args[["x"]] = gsub("right!$", "left", legend_args[["x"]])
    } else {
      legend_args[["x"]] = gsub("left!$", "right", legend_args[["x"]])
    }
  }

  # Additional positioning adjustments
  if (outer_end) {
    # Enforce horizontal legend if user hasn't specified ncol arg
    if (is.null(legend_args[["ncol"]]) || gradient) legend_args[["horiz"]] = TRUE
  } else if (!outer_side) {
    legend_args[["inset"]] = 0
  }

  # legend() lists its first entry at the top, so a type whose groups read
  # bottom-up needs its key flipped or it runs backwards against the geometry it
  # labels. Gradient legends already run bottom-up, so they are exempt. (#632)
  if (isTRUE(legend_env[["type_hints"]][["legend_reversed"]]) && isFALSE(gradient)) {
    legend_args = reverse_legend_keys(legend_args, n = length(lgnd_labs))
  }

  # Additional tweaks for horizontal and/or multi-column legends
  mcol_flag = !is.null(legend_args[["ncol"]]) && legend_args[["ncol"]] > 1
  user_inset = !is.null(legend_args[["inset"]])

  if (isTRUE(legend_args[["horiz"]]) || mcol_flag) {
    # Tighter horizontal labelling
    if (!gradient) {
      legend_args[["text.width"]] = NA
      # Add a space to all labs except the outermost right ones
      nlabs = length(legend_args[["legend"]])
      nidx = nlabs
      if (mcol_flag) nidx = tail(1:nlabs, (nlabs %/% legend_args[["ncol"]]))
      legend_args[["legend"]][-nidx] = paste(legend_args[["legend"]][-nidx], " ")
    }
    # Catch for horizontal ribbon legend spacing
    if (type == "ribbon") {
      if (legend_args[["pt.lwd"]] == 1) {
        legend_args[["x.intersp"]] = 1
      } else {
        legend_args[["x.intersp"]] = 0.5
      }
    } else if (gradient) {
      legend_args[["x.intersp"]] = 0.5
    }
  }

  # Populate legend environment with args and flags
  legend_env$args = legend_args
  legend_env$mcol = mcol_flag
  legend_env$user_inset = user_inset
  legend_env$outer_side = outer_side
  legend_env$outer_end = outer_end
  legend_env$outer_right = outer_right
  legend_env$outer_bottom = outer_bottom
}


## Flip a discrete legend key end-for-end. Every element below is positionally
## aligned with the labels, so they all have to move together or the swatches
## detach from their text. An allowlist rather than "reverse anything of length
## n", because some non-grouped args are legitimately length 2 -- `inset` above
## all -- and would be corrupted on any two-group plot. Scalars are skipped (a
## recycled `lty`, or a `col` that legend_border_fg collapsed to par("fg")), as
## is a `legend` still held as an unevaluated expression.
reverse_legend_keys = function(legend_args, n) {
  if (n < 2L) return(legend_args)
  keys = c(
    "legend",                              # the labels themselves
    "col", "pch", "lty", "lwd",            # line/point key
    "pt.bg", "pt.cex", "pt.lwd",           # point key fill and sizing
    "fill", "border", "density", "angle",  # box key, only ever user-supplied
    "text.col"                             # label colour, ditto
  )
  for (key in keys) {
    val = legend_args[[key]]
    if (is.atomic(val) && length(val) == n) legend_args[[key]] = rev(val)
  }
  legend_args
}


#' Build legend environment
#'
#' @description Creates the legend environment by:
#'   - Initializing environment with metadata
#'   - Calling build_legend_args() to construct legend arguments
#'   - Populating environment with arguments and positioning flags
#'   - Initializing margins and dimensions
#'
#' @param legend Legend placement keyword or list
#' @param legend_args Additional legend arguments
#' @param by_dep The (deparsed) "by" grouping variable name
#' @param lgnd_labs The legend labels
#' @param labeller Function, character keyword, or dictionary (named vector or
#'   list) for formatting or relabelling the labels. See [`tinylabel`] for the
#'   accepted forms.
#' @param type Plot type
#' @param pch Plotting character(s)
#' @param lty Line type(s)
#' @param lwd Line width(s)
#' @param col Color(s)
#' @param bg Background fill color(s)
#' @param cex Character expansion(s)
#' @param gradient Logical indicating gradient legend
#' @param lmar Legend margins (inner, outer)
#' @param has_sub Logical indicating presence of sub-caption
#' @param new_plot Logical indicating if plot.new should be called
#'
#' @returns Environment with complete legend specification
#'
#' @keywords internal
build_legend_env = function(
  # Legend specification
  legend,
  legend_args,

  # Labels and grouping
  by_dep,
  lgnd_labs,
  labeller = NULL,

  # Visual aesthetics
  type,
  type_hints = NULL,
  pch,
  lty,
  lwd,
  col,
  bg,
  cex,

  # Configuration
  gradient,
  lmar,
  has_sub = FALSE,
  has_cap = FALSE,
  cap_text = NULL,
  new_plot = TRUE,
  dynmar_title_mar = NULL
) {
  # Create legend environment
  legend_env = new.env(parent = emptyenv())

  # Initialize metadata
  legend_env$gradient = gradient
  legend_env$type = type
  legend_env$type_hints = type_hints
  legend_env$has_sub = has_sub
  legend_env$has_cap = has_cap
  legend_env$cap_text = cap_text
  legend_env$new_plot = new_plot
  legend_env$dynmar = isTRUE(.tpar[["dynmar"]])
  legend_env$dynmar_title_mar = dynmar_title_mar
  legend_env$topmar_epsilon = 0.1

  # Build legend arguments (modifies legend_env in-place)
  build_legend_args(
    legend_env = legend_env,
    legend = legend,
    legend_args = legend_args,
    by_dep = by_dep,
    lgnd_labs = lgnd_labs,
    labeller = labeller,
    type = type,
    pch = pch,
    lty = lty,
    lwd = lwd,
    col = col,
    bg = bg,
    cex = cex,
    gradient = gradient
  )

  # Initialize margins
  legend_env$omar = par("mar")
  # Under a dynamic theme, the margins tinyplot() set for the plot, which the
  # theme's hook resets at the legend's plot.new(); see stack_legends().
  if (legend_env$dynmar) legend_env$mar_plot = par("mar")
  legend_env$lmar = lmar

  # Initialize dimensions and layout
  legend_env$dims = NULL
  legend_env$inset = NULL
  legend_env$rasterbox = NULL

  return(legend_env)
}


#
## Single Legend Rendering -----
#

#' Calculate placement and draw legend
#'
#' @description Main exported function for drawing legends. Supports:
#'   - Inner and outer positioning (with "!" suffix)
#'   - Discrete and continuous (gradient) legends
#'   - Automatic margin adjustment
#'
#' @md
#' @param legend Legend placement keyword or list, passed down from [tinyplot].
#' @param legend_args Additional legend arguments to be passed to
#'   \code{\link[graphics]{legend}}.
#' @param by_dep The (deparsed) "by" grouping variable name.
#' @param lgnd_labs The labels passed to `legend(legend = ...)`.
#' @param labeller Function, character keyword, or dictionary (named vector or
#'   list) for formatting or relabelling the labels (`lgnd_labs`). See
#'   [`tinylabel`] for the accepted forms. Passed down to [`tinylabel`].
#' @param type Plotting type(s), passed down from [tinyplot].
#' @param pch Plotting character(s), passed down from [tinyplot].
#' @param lty Plotting linetype(s), passed down from [tinyplot].
#' @param lwd Plotting line width(s), passed down from [tinyplot].
#' @param col Plotting colour(s), passed down from [tinyplot].
#' @param bg Plotting character background fill colour(s), passed down from [tinyplot].
#' @param cex Plotting character expansion(s), passed down from [tinyplot].
#' @param gradient Logical indicating whether a continuous gradient swatch
#'   should be used to represent the colors.
#' @param lmar Legend margins (in lines). Should be a numeric vector of the form
#'   `c(inner, outer)`, where the first number represents the "inner" margin
#'   between the legend and the plot, and the second number represents the
#'   "outer" margin between the legend and edge of the graphics device. If no
#'   explicit value is provided by the user, then reverts back to `tpar("lmar")`
#'   for which the default values are `c(1.0, 0.1)`.
#' @param has_sub Logical. Does the plot have a sub-caption. Only used if
#'   keyword position is "bottom!", in which case we need to bump the legend
#'   margin a bit further.
#' @param has_cap Logical. Does the plot have a caption. Only used if
#'   keyword position is "bottom!", in which case we need to bump the legend
#'   margin a bit further.
#' @param cap_text Character. The caption text to draw below the legend when
#'   position is "bottom!". Ignored otherwise.
#' @param new_plot Logical. Should we be calling plot.new internally?
#' @param draw Logical. If `FALSE`, no legend is drawn but the sizes are
#'   returned. Note that a new (blank) plot frame will still need to be started
#'   in order to perform the calculations.
#' @param soma_target Numeric. Shared legend margin target (in lines) for
#'   multi-legend alignment. If `NULL`, each legend computes its own margin.
#' @param dynmar_title_mar Numeric or `NULL`. The pre-computed `dynmar_computed[3]`
#'   value for "top!" legends under dynmar themes. When set, the legend margin
#'   formula uses this directly to ensure correct title positioning.
#' @param type_hints Optional named list of semantic behaviour properties that a
#'   plot type declares for itself (e.g. `has_rhs_axis` for a secondary
#'   right-hand axis, or `legend_fills_from_col` for a legend swatch fill taken
#'   from `col`). Passed down from [tinyplot]; defaults to `NULL`. Deliberately
#'   last, so that adding it did not shift the position of any pre-existing
#'   argument for positional callers.
#'
#' @returns No return value, called for side effect of producing a(n empty) plot
#'   with a legend in the margin.
#'
#' @importFrom graphics clip grconvertX grconvertY rasterImage strheight strwidth xinch
#' @importFrom grDevices as.raster dev.size recordGraphics
#' @importFrom utils modifyList
#'
#' @examples
#' oldmar = par("mar")
#'
#' draw_legend(
#'   legend = "right!", ## default (other options incl, "left(!)", ""bottom(!)", etc.)
#'   legend_args = list(title = "Key", bty = "o"),
#'   lgnd_labs = c("foo", "bar"),
#'   type = "p",
#'   pch = 21:22,
#'   col = 1:2
#' )
#'
#' # The legend is placed in the margin, next to the figure edge...
#' box("figure", col = "cyan", lty = 4)
#' # ... and the plot is proportionally adjusted against the edge of this
#' # margin.
#' box("plot")
#' # You can add regular plot objects per normal now
#' plot.window(xlim = c(1,10), ylim = c(1,10))
#' points(1:10)
#' points(10:1, pch = 22, col = "red")
#' axis(1); axis(2)
#' # etc.
#'
#' # Important: A side effect of draw_legend is that the inner margins have been
#' # adjusted to make room for the legend. (Here: The right margin, since we
#' # called "right!" above.) The outer margins (`par("oma")`) are left alone, so
#' # that this also works inside a `layout()` or `par(mfrow = ...)` arrangement.
#' par("mar")
#'
#' # To reset you should call `dev.off()` or just reset manually.
#' par(mar = oldmar)
#'
#' # Note that the inner and outer margin of the legend itself can be set via
#' # the `lmar` argument. (This can also be set globally via
#' # `tpar(lmar = c(inner, outer))`.)
#' draw_legend(
#'   legend_args = list(title = "Key", bty = "o"),
#'   lgnd_labs = c("foo", "bar"),
#'   type = "p",
#'   pch = 21:22,
#'   col = 1:2,
#'   lmar = c(0, 0.1) ## set inner margin to zero
#' )
#' box("figure", col = "cyan", lty = 4)
#'
#' par(mar = oldmar)
#'
#' # Continuous (gradient) legends are also supported
#' draw_legend(
#'   legend = "right!",
#'   legend_args = list(title = "Key"),
#'   lgnd_labs = LETTERS[1:5],
#'   col = hcl.colors(5),
#'   gradient = TRUE ## enable gradient legend
#' )
#'
#' par(mar = oldmar)
#'
#' @export
draw_legend = function(
  legend = NULL,
  legend_args = NULL,
  by_dep = NULL,
  lgnd_labs = NULL,
  labeller = NULL,
  type = NULL,
  pch = NULL,
  lty = NULL,
  lwd = NULL,
  col = NULL,
  bg = NULL,
  cex = NULL,
  gradient = FALSE,
  lmar = NULL,
  has_sub = FALSE,
  has_cap = FALSE,
  cap_text = NULL,
  new_plot = TRUE,
  draw = TRUE,
  soma_target = NULL,
  dynmar_title_mar = NULL,
  # New args go last, to keep positional callers of this exported function
  # working; always passed by name internally.
  type_hints = NULL
) {
  assert_logical(draw)

  # Margins left over from a previous plot are handed back by
  # reset_pending_mar() at the start of tinyplot(); see restore_plot_region().
  set_environment_variable(.top_legend_soma = NULL, .last_legend_env = NULL)

  legend_env = setup_legend(
    legend = legend, legend_args = legend_args, by_dep = by_dep,
    lgnd_labs = lgnd_labs, labeller = labeller, type = type,
    type_hints = type_hints, pch = pch, lty = lty, lwd = lwd, col = col,
    bg = bg, cex = cex, gradient = gradient, lmar = lmar, has_sub = has_sub,
    has_cap = has_cap, cap_text = cap_text, new_plot = new_plot,
    dynmar_title_mar = dynmar_title_mar
  )

  if (!draw) {
    return(legend_env$dims)
  }

  legend_env$soma_target = soma_target
  render_legends(list(legend_env))
}


# Build a legend's env and prepare the plot for it: adjust the margins, start
# the plot (if `new_plot`), measure the legend, and settle its justification.
# Nothing is drawn, and the legend's space is not reserved yet: that is
# tinylegends()' job, for all of a plot's legends at once.
setup_legend = function(
  legend = NULL,
  legend_args = NULL,
  by_dep = NULL,
  lgnd_labs = NULL,
  labeller = NULL,
  type = NULL,
  type_hints = NULL,
  pch = NULL,
  lty = NULL,
  lwd = NULL,
  col = NULL,
  bg = NULL,
  cex = NULL,
  gradient = FALSE,
  lmar = NULL,
  has_sub = FALSE,
  has_cap = FALSE,
  cap_text = NULL,
  new_plot = TRUE,
  dynmar_title_mar = NULL
) {
  if (is.null(lmar)) {
    lmar = get_tpar("lmar")
  } else {
    if (!is.numeric(lmar) || length(lmar) != 2) {
      stop("lmar must be a numeric of length 2.")
    }
  }

  assert_logical(gradient)
  assert_logical(has_sub)
  assert_logical(has_cap)
  assert_logical(new_plot)

  # Build legend environment
  legend_env = build_legend_env(
    # Legend specification
    legend = legend,
    legend_args = legend_args,

    # Labels and grouping
    by_dep = by_dep,
    lgnd_labs = lgnd_labs,
    labeller = labeller,

    # Visual aesthetics
    type = type,
    type_hints = type_hints,
    pch = pch,
    lty = lty,
    lwd = lwd,
    col = col,
    bg = bg,
    cex = cex,

    # Configuration
    gradient = gradient,
    lmar = lmar,
    has_sub = has_sub,
    has_cap = has_cap,
    cap_text = cap_text,
    new_plot = new_plot,
    dynmar_title_mar = dynmar_title_mar
  )

  # Extract and strip ljust before any legend() calls
  ljust_mode = legend_env$args[["ljust"]] %||% get_tpar("ljust") %||% "left"
  ljust_mode = match.arg(ljust_mode, c("left", "center", "l", "c"))
  if (ljust_mode == "l") ljust_mode = "left"
  if (ljust_mode == "c") ljust_mode = "center"
  legend_env$args[["ljust"]] = NULL
  legend_env$ljust_mode = ljust_mode

  # Where an outer legend sits along its margin, as a fraction from the start
  # of the band (0: left/top) to its end (1: right/bottom). A keyword `align`
  # in the legend args wins; else the theme's `adj.legend`; else centred. An
  # inner legend already has its own keyword, so both are ignored there.
  align = legend_env$align
  if (identical(align, "centre")) align = "center"
  keys = if (legend_env$outer_side) {
    c(top = 0, center = 0.5, bottom = 1)
  } else if (legend_env$outer_end) {
    c(left = 0, center = 0.5, right = 1)
  }
  if (!is.null(align) && !is.null(keys)) {
    assert_choice(align, names(keys), name = "align")
  }
  legend_env$adj = if (is.null(keys)) {
    0.5
  } else if (!is.null(align)) {
    keys[[align]]
  } else {
    get_tpar("adj.legend") %||% 0.5
  }

  # Initial setup: adjust margins, call plot.new, and measure (but don't apply soma yet)
  legend_outer_margins(legend_env, apply = FALSE)

  # Legend justification (vertical, non-gradient, side-positioned only)
  if (!legend_env$gradient && !isTRUE(legend_env$args[["horiz"]]) && !legend_env$outer_end) {

    if (ljust_mode == "left") {
      ttl = legend_env$args[["title"]]
      # Compute title.adj to give 0.5*xch of left padding. Base R places
      # the title at: left + title.adj * (box_w - strwidth(title)), so
      # we solve for title.adj = 0.5*xch / slack.
      if (is.null(legend_env$args[["title.adj"]]) && !is.null(ttl)) {
        xch = par("cex") * xinch(par("cin")[1])
        slack = legend_env$dims$rect$w - strwidth(ttl)
        legend_env$args[["title.adj"]] = if (slack > 0) {
          min(0.5 * xch / slack, 0.5)
        } else {
          0
        }
      } else {
        legend_env$args[["title.adj"]] = legend_env$args[["title.adj"]] %||% 0
      }
      if (is.null(legend_env$args[["text.width"]])) {
        ttl = legend_env$args[["title"]]
        if (!is.null(ttl)) {
          lab_tw = max(strwidth(legend_env$args[["legend"]]))
          ttl_tw = strwidth(ttl)
          if (ttl_tw > lab_tw) {
            legend_env$ljust = TRUE
          }
        }
      }
    } else {
      legend_env$args[["title.adj"]] = legend_env$args[["title.adj"]] %||% 0.5
    }
  }

  # An end legend aligned to one side takes its title there too, unless the
  # user set title.adj. (A gradient's title is drawn beside its swatch.)
  if (legend_env$outer_end && !legend_env$gradient && legend_env$adj != 0.5) {
    legend_env$args[["title.adj"]] = legend_env$args[["title.adj"]] %||% legend_env$adj
  }

  # Base values, before the soma and inset are applied, so that
  # tinylegends() can reset to them on each recordGraphics() replay.
  legend_env$omar_base = legend_env$omar
  legend_env$inset_base = legend_env$args[["inset"]]

  legend_env
}


# Draw a plot's legends (from setup_legend()) in one recordGraphics() call, so
# that everything recalculates together when the window is resized.
render_legends = function(envs) {
  # For tinyplot(), which has to replay the legends' space into the margins it
  # sets later; see legend_mar(). All the legends share the first one's.
  set_environment_variable(.last_legend_env = envs[[1]])
  recordGraphics(
    tinylegends(envs),
    list = list(envs = envs),
    env = getNamespace("tinyplot")
  )
}
