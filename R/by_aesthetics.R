#
## main orchestration function -----
#

by_aesthetics = function(settings) {
  # aesthetics mapped to several variables; see aesthetics_formula.R
  if (!is.null(settings$aes)) return(by_aesthetics_mapped(settings))

  env2env(
    settings,
    environment(),
    c(
      "datapoints", "by", "type", "null_by", "pch", "bg", "lty", "lwd",
      "bubble", "cex", "alpha", "col", "fill", "ribbon.alpha", "lighten"
    )
  )

  # Detect grouping characteristics
  by_ordered = FALSE
  by_continuous = !null_by && inherits(datapoints$by, c("numeric", "integer"))
  # The connected line types go through segmented_lines() instead. "b" is
  # still excluded pending its gap handling.
  if (isTRUE(by_continuous) && type %in% c("b", "ribbon", "polygon", "polypath", "boxplot", "chull", "violin")) {
    # Only warn if a legend would actually be drawn: the reversion to a discrete
    # legend still needs to happen for correct grouping, but it's not worth
    # flagging when the user has suppressed the legend anyway (#656).
    if (!isFALSE(settings$legend)) {
      warning("\nContinuous legends not supported for this plot type. Reverting to discrete legend.")
    }
    by_continuous = FALSE
  } else if (!null_by) {
    by_ordered = is.ordered(by)
  }

  ngrps = if (null_by) {
    1L
  } else if (is.factor(by)) {
    nlevels(by)
  } else if (by_continuous) {
    100L
  } else {
    length(unique(by))
  }

  pch = by_pch(ngrps = ngrps, type = type, pch = pch)
  lty = by_lty(ngrps = ngrps, type = type, lty = lty)
  lwd = by_lwd(ngrps = ngrps, type = type, lwd = lwd)
  cex = by_cex(ngrps = ngrps, type = type, bubble = bubble, cex = cex)

  col = by_col(
    col = col,
    palette = settings$palette, # must use unevaluated palette
    alpha = alpha,
    by_ordered = by_ordered,
    by_continuous = by_continuous,
    ngrps = ngrps,
    adjustcolor = adjustcolor
  )

  bg = by_bg(
    bg = bg,
    fill = fill,
    col = col,
    palette = settings$palette, # must use unevaluated palette
    alpha = alpha,
    by_ordered = by_ordered,
    by_continuous = by_continuous,
    ngrps = ngrps,
    type = type,
    by = by,
    ribbon.alpha = ribbon.alpha,
    lighten = lighten,
    adjustcolor = adjustcolor
  )

  # update settings
  env2env(
    environment(),
    settings,
    c("by_continuous", "by_ordered", "ngrps", "pch", "lty", "lwd", "cex", "col", "bg")
  )
}


#
## subsidiary functions -----
#

by_col = function(col, palette, alpha, by_ordered, by_continuous, ngrps, adjustcolor) {
  ordered = if (is.null(by_ordered)) FALSE else by_ordered
  gradient = if (is.null(by_continuous)) FALSE else by_continuous
  assert_logical(ordered)
  assert_logical(gradient)

  if (is.null(alpha)) alpha = 1
  if (gradient) ngrps = 100L

  if (is_by_keyword(col)) col = NULL

  pal_theme = if (ordered || gradient) {
    get_tpar("palette.sequential", default = NULL)
  } else {
    get_tpar("palette.qualitative", default = NULL)
  }

  # Resolve a (possibly relative) col.default against the qualitative palette.
  # A relative (negative) index also drops the chosen colour from the grouped
  # palette, so e.g. `col.default = -1` uses the palette's leading colour for
  # single-group displays and the palette-minus-that-colour for grouped ones
  # (see resolve_col_default). col.default only applies to qualitative displays.
  if (!ordered && !gradient) {
    cd = resolve_col_default(get_tpar("col.default", default = NULL), pal_theme)
    pal_theme = cd[["palette"]]
    # Single-group default colour (theme-settable via tpar). When NULL, defer to
    # the usual palette resolution below (first qualitative colour, or palette()[1]).
    if (is.null(col) && ngrps == 1L) {
      col = cd[["col_default"]]
    }
  }

  cols = resolve_manual_colors(col, ngrps, gradient, ordered, alpha, adjustcolor)
  if (!is.null(cols)) {
    return(cols)
  }

  cols = resolve_palette_colors(
    palette = palette,
    theme_palette = pal_theme,
    ngrps = ngrps,
    ordered = ordered,
    gradient = gradient,
    alpha = alpha,
    adjustcolor = adjustcolor
  )

  cols
}


by_bg = function(bg, fill, col, palette, alpha, by_ordered, by_continuous, ngrps, type, by, ribbon.alpha, lighten, adjustcolor) {
  lighten = if (is.null(lighten)) TRUE else isTRUE(lighten)
  if (is.null(bg) && !is.null(fill)) bg = fill

  # A numeric bg/fill in [0,1] is an alpha *request*, not a colour: remember it
  # as the transparency to layer on top of the resolved (and possibly lightened)
  # base fill, and defer to the "by" palette for the base colour itself. Applying
  # alpha last -- after lightening -- means a fill request blends a light tint
  # toward the background rather than darkening a saturated base (issue #646).
  bg_is_alpha = !is.null(bg) && length(bg) == 1 && is.numeric(bg) && bg >= 0 && bg <= 1
  if (bg_is_alpha) {
    alpha = bg
    bg = "by"
  }

  ordered = if (is.null(by_ordered)) FALSE else by_ordered
  gradient = if (is.null(by_continuous)) FALSE else by_continuous

  # Whether the base fill comes from palette resolution (the "by" keyword, incl.
  # a numeric fill request) or the single-group default, vs. an explicit colour
  # such as `fill = "bisque"`. Only the former are eligible for lightening; an
  # explicit colour is always honoured verbatim.
  bg_from_palette = !is.null(bg) && length(bg) == 1 && is_by_keyword(bg)
  palette_fill = bg_from_palette

  if (bg_from_palette) {
    pal_theme = if (ordered || gradient) {
      get_tpar("palette.sequential", default = NULL)
    } else {
      get_tpar("palette.qualitative", default = NULL)
    }
    # Mirror by_col(): a relative col.default trims the grouped palette, so
    # grouped fills stay in step with grouped line colours.
    col_default = NULL
    if (!ordered && !gradient) {
      cd = resolve_col_default(get_tpar("col.default", default = NULL), pal_theme)
      pal_theme = cd[["palette"]]
      if (ngrps == 1L && is.null(palette)) col_default = cd[["col_default"]]
    }
    # Resolve opaque (alpha = 1); any user alpha is layered on below.
    bg = col_default %||% resolve_palette_colors(
      palette = palette,
      theme_palette = pal_theme,
      ngrps = ngrps,
      ordered = ordered,
      gradient = gradient,
      alpha = 1,
      adjustcolor = adjustcolor
    )
  } else if (ngrps == 1L && is.null(bg) && type %in% c("boxplot", "violin", "barplot", "histogram")) {
    # Single-group fill tracks the theme's *default* colour (col.default ->
    # palette[1] -> black) so that themed box/violin/bar/histogram plots match
    # their own multi-group counterparts. We resolve this default independently
    # of `col` so that a user-supplied outline colour (e.g. `col = "white"`)
    # doesn't bleed into the fill.
    bg = by_col(
      col = NULL, palette = palette, alpha = 1, by_ordered = by_ordered,
      by_continuous = by_continuous, ngrps = 1L, adjustcolor = adjustcolor
    )
    palette_fill = TRUE
  } else if (length(bg) != ngrps) {
    bg = rep(bg, ngrps)
  }

  # The solid categorical area types take the lighter-but-opaque tint, but only
  # for qualitative groupings: lightening a sequential/continuous ramp would
  # crush the contrast between adjacent levels.
  area_light_types = c("barplot", "boxplot", "violin")
  light_ok = lighten && type %in% area_light_types && !ordered && !gradient

  if (palette_fill) {
    # For a *chromatic* base the fill is a lighter-but-opaque tint of that colour
    # (via seq_palette, the same HCL ramp used for ridge fills and legend
    # swatches), so it reads cleanly over grid lines unlike alpha blending. For
    # an *achromatic* base (typically black, e.g. the "bw"/"classic"/"ipsum"
    # themes and the plain default) seq_palette's light endpoint can't reach the
    # neutral "lightgray" used by the no-theme path and base R's hist()/boxplot()
    # -- so we fall back to that literal. Histograms only lighten in the
    # single-group case; grouped histograms keep their semi-transparent fill so
    # that overlapping distributions remain legible (issue #646).
    if (light_ok) {
      bg = lighten_fill(bg)
    } else if (type == "histogram" && ngrps == 1L) {
      bg = lighten_fill(bg)
    } else if (lighten && ngrps == 1L && !gradient && !bg_is_alpha &&
               type %in% c("rect", "polygon", "polypath")) {
      # A solid fill in the default colour would hide the borders
      bg = lighten_fill(bg)
    }
    # Layer any user-supplied transparency on top of the (lightened) base fill.
    if (!is.null(alpha)) bg = apply_alpha(bg, alpha, adjustcolor)
  }

  # Semi-transparent fill for ribbon-type plots (the default look for ribbons).
  # Other area types only become transparent if the user explicitly asks (e.g.
  # `fill = 0.3`), which is handled via the `alpha` layering above.
  if (type == "ribbon") {
    if (!is.null(bg)) {
      bg = adjustcolor(bg, ribbon.alpha)
    } else if (!is.null(col)) {
      bg = adjustcolor(col, ribbon.alpha)
    }
  }

  bg
}


by_pch = function(ngrps, type, pch = NULL) {
  no_pch = FALSE
  if (identical(type, "text")) {
    pch = rep(15, ngrps)
  } else if (!type %in% c("p", "b", "o", "pointrange", "errorbar", "boxplot", "qq")) {
    no_pch = TRUE
    pch = NULL

    # special "by" convenience keyword
  } else if (is_by_keyword(pch)) {
    no_pch = TRUE # skip checks below
    pch = get_pending_par("pch")
    if (length(pch) > 1L) {
      # several symbols, e.g. from a theme, are used as is
      pch = rep_len(pch, ngrps)
    } else {
      pch = 1:ngrps + pch - 1
      # correctly recycle if over max pch type
      if (max(pch) > 25L) {
        pch_below = pch[pch <= 25L]
        pch_above = pch[pch > 25L]
        pch_above = rep_len(0:25, length(pch_above))
        pch = c(pch_below, pch_above)
      }
    }

    # return NULL if not a valid point type
  } else if (is.null(pch)) {
    pch = get_pending_par("pch")
  }

  if (!no_pch) {
    # a theme can't know the number of groups, so recycle its symbols
    if (identical(pch, get_pending_par("pch"))) pch = rep_len(pch, ngrps)
    assert_len_1_or_ngrps(pch, ngrps, "pch", allow_character = TRUE)
    if (length(pch) == 1) pch = rep(pch, ngrps)
  }

  return(pch)
}


by_lty = function(ngrps, type, lty = NULL) {
  # We only care about line types, otherwise return NULL
  if (!type %in% c("l", "b", "o", "c", "h", "s", "S", "ribbon", "barplot", "boxplot", "rect", "spineplot", "segments", "qq", "abline", "hline", "vline")) {
    lty = NULL

    # special "by" convenience keyword
  } else if (is_by_keyword(lty)) {
    lty_dict = c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash")
    par_lty = get_pending_par("lty")
    # par() returns names, but a theme may hold the integer equivalent
    if (par_lty %in% 1:6) par_lty = lty_dict[as.integer(par_lty)]

    if (!par_lty %in% lty_dict) {
      warning(
        "\nBespoke lty specifications (i.e., using string combinations) are not ",
        "currently supported alongside the lty='by' keyword argument. ",
        "Defaulting to 1 and looping from there.\n"
      )
      par_lty = 1
    } else {
      par_lty = which(par_lty == lty_dict)
    }
    lty = 1:ngrps + par_lty - 1
    # correctly recycle if over max lty type
    if (max(lty) > 6L) {
      lty_below = lty[lty <= 6L]
      lty_above = lty[lty > 6L]
      lty_above = rep_len(1:6, length(lty_above))
      lty = c(lty_below, lty_above)
    }

    # NULL -> solid (or default) line
  } else if (is.null(lty)) {
    if (!identical(type, "boxplot")) {
      lty = rep(get_pending_par("lty"), ngrps)
    }

    # atomic vector: sanity check length
  } else if (is.atomic(lty) && is.vector(lty)) {
    assert_len_1_or_ngrps(lty, ngrps, "lty")
    if (length(lty) == 1) lty = rep(lty, ngrps)
  }

  lty
}


by_lwd = function(ngrps, type, lwd = NULL) {
  lwd_base = get_pending_par("lwd")
  lwd_floor = lwd_base / min(5, max((ngrps - 1), 1))
  lwd_ceiling = lwd_base * min(5, ngrps)

  no_lwd = FALSE
  # special "by" convenience keyword
  if (is_by_keyword(lwd)) {
    no_lwd = TRUE # skip checks below
    lwd = seq(lwd_floor, lwd_ceiling, length.out = ngrps)
  } else if (is.null(lwd)) {
    no_lwd = TRUE
    lwd = NULL
  }

  if (!no_lwd) {
    assert_len_1_or_ngrps(lwd, ngrps, "lwd")
    if (length(lwd) == 1) lwd = rep(lwd, ngrps)
  }

  return(lwd)
}


by_cex = function(ngrps, type, bubble = FALSE, cex = NULL) {
  no_cex = FALSE
  # special "by" convenience keyword
  if (is_by_keyword(cex)) {
    no_cex = TRUE # skip checks below
    cex = rescale_num(c(1:ngrps), to = c(1, 2.5))
  } else if (is.null(cex)) {
    no_cex = TRUE
    # cex = NULL
    # can't leave cex as NULL otherwise JIT cex_fct_adj adjustment in
    # draw_legend() won't work later
    cex = 1
    cex = rep(cex, ngrps)
  }

  # placehodler
  if (bubble) no_cex = TRUE

  if (!no_cex) {
    assert_len_1_or_ngrps(cex, ngrps, "cex")
    if (length(cex) == 1) cex = rep(cex, ngrps)
  }

  return(cex)
}


#
## helper functions -----
#

apply_alpha = function(cols, alpha, adjustcolor) {
  if (is.null(cols) || is.null(alpha) || identical(alpha, 0)) {
    return(cols)
  }
  adjustcolor(cols, alpha.f = alpha)
}

# Apply the lighter-but-opaque tint (PR #614) to each colour in a vector.
lighten_fill = function(cols) {
  if (is.null(cols)) return(cols)
  vapply(
    cols,
    function(cc) if (is_achromatic(cc)) "lightgray" else seq_palette(cc, n = 3)[3],
    character(1),
    USE.NAMES = FALSE
  )
}

is_by_keyword = function(x) {
  is.character(x) && length(x) == 1 && !is.na(x) && identical(x, "by")
}

warn_recycle_colors = function(ncols, ngrps) {
  warning(
    "\nFewer colours (", ncols, ") provided than there are groups (",
    ngrps, "). Recycling to make up the shortfall."
  )
}

expand_colors_to_ngrps = function(values, ngrps, gradient) {
  if (length(values) == 1) {
    return(rep(values, ngrps))
  }
  if (length(values) >= ngrps) {
    return(values[seq_len(ngrps)])
  }
  if (gradient) {
    return(colorRampPalette(colors = values, alpha = TRUE)(ngrps))
  }
  warn_recycle_colors(length(values), ngrps)
  rep_len(values, ngrps)
}

assert_len_1_or_ngrps = function(x, ngrps, name, allow_character = FALSE) {
  types = if (allow_character) "numeric or character" else "numeric"
  valid_type = is.numeric(x) || (allow_character && is.character(x))
  valid = is.atomic(x) && is.vector(x) && valid_type && (length(x) == 1 || length(x) == ngrps)
  if (!valid) {
    stop(sprintf("`%s` must be `NULL`, or a %s vector of length 1 or %s.", name, types, ngrps), call. = FALSE)
  }
}

match_palette_name = function(name, candidates) {
  normalize = function(x) tolower(gsub("[-, _, \\,, (, ), \\ , \\.]", "", x))
  charmatch(normalize(name), normalize(candidates))
}

## Resolve a palette spec to its full concrete colour vector (or NULL if it
## can't be resolved to a discrete set, e.g. a continuous hcl palette). Used to
## support relative `col.default` indices.
resolve_palette_to_colors = function(palette) {
  if (is.null(palette)) return(NULL)
  if (is.character(palette) && length(palette) > 1) return(unname(palette))
  if (is.character(palette) && length(palette) == 1) {
    discrete_pals = palette.pals()
    idx = match_palette_name(palette, discrete_pals)
    if (!is.na(idx) && idx >= 1L) {
      return(unname(palette.colors(palette = discrete_pals[idx])))
    }
  }
  NULL
}

## Resolve a (possibly relative) `col.default` against the qualitative palette.
## `col_default` may be NULL, a character colour, or a numeric index into the
## palette. A negative index additionally *drops* that colour from the palette
## returned for grouped displays. So `col.default = -1` with an "Okabe-Ito"
## palette uses black (the leading colour) for single-group plots and an
## Okabe-Ito-minus-black palette for grouped plots, avoiding the need to keep a
## separate "no-black" palette copy around (#598, #614). Returns a list with the
## resolved single-group `col_default` and the (possibly trimmed) `palette`.
resolve_col_default = function(col_default, palette_spec) {
  if (!is.numeric(col_default)) {
    return(list(col_default = col_default, palette = palette_spec))
  }
  full = resolve_palette_to_colors(palette_spec)
  if (is.null(full)) {
    return(list(col_default = NULL, palette = palette_spec))
  }
  i = as.integer(col_default)
  out_col = full[abs(i)]
  if (i < 0L) palette_spec = full[-abs(i)]
  list(col_default = out_col, palette = palette_spec)
}

## Handle direct color input via `col` arg. Returns colors or NULL if not applicable.
resolve_manual_colors = function(col, ngrps, gradient, ordered, alpha, adjustcolor) {
  if (is.null(col) || !is.atomic(col) || !is.vector(col)) {
    return(NULL)
  }

  cols = col
  if (length(cols) == 1) {
    cols = rep(cols, ngrps)
  } else if (length(cols) < ngrps) {
    cols = expand_colors_to_ngrps(cols, ngrps, gradient)
  }

  # Map numeric indices to palette colors (unless ordered)
  if (!ordered && is.numeric(cols)) {
    base_pal = palette()
    cols = if (ngrps <= length(base_pal)) {
      base_pal[cols]
    } else {
      hcl.colors(max(cols))[cols]
    }
  }

  if (gradient) cols = rev(cols)
  apply_alpha(cols, alpha, adjustcolor)
}

## High-level palette resolution: theme fallback, defaults, then delegate to resolve_palette_spec.
resolve_palette_colors = function(palette, theme_palette, ngrps, ordered, gradient, alpha, adjustcolor) {
  palette_choice = palette

  # Pick theme palette if no explicit palette provided
  if (is.null(palette_choice) && !is.null(theme_palette)) {
    palette_choice = theme_palette
    if (is.character(theme_palette) && length(theme_palette) == 1) {
      # Check if theme palette needs to switch to sequential
      use_sequential = FALSE
      idx = match_palette_name(theme_palette, palette.pals())
      if (!is.na(idx) && idx >= 1L) {
        max_colors = length(palette.colors(palette = palette.pals()[idx]))
        use_sequential = ngrps >= max_colors || ordered
      } else {
        idx = match_palette_name(theme_palette, hcl.pals())
        use_sequential = !is.na(idx) && idx >= 1L && gradient
      }
      if (use_sequential) {
        palette_choice = get_tpar("palette.sequential", default = NULL)
      }
    } else if (is.character(theme_palette) && ngrps > length(theme_palette) &&
               !ordered && !gradient) {
      # Likewise for a vector of colours, incl. a named palette that has lost its
      # leading colour to a negative `col.default`
      palette_choice = get_tpar("palette.sequential", default = NULL) %||% "Viridis"
    }
  }

  if (is.null(palette_choice)) {
    # Default palette selection (alpha applied at end)
    base_pal = palette()
    if (ngrps <= length(base_pal) && !ordered && !gradient) {
      cols = base_pal[seq_len(ngrps)]
    } else if (ngrps <= 8 && !ordered) {
      cols = palette.colors(n = ngrps, palette = "R4")
    } else if (!gradient && !ordered) {
      cols = hcl.colors(n = ngrps, palette = "Viridis")
    } else {
      # Restricted viridis for gradient/ordered (excludes extreme ends)
      cols = colorRampPalette(
        hcl.colors(n = 100, palette = "Viridis")[11:90],
        alpha = TRUE
      )(ngrps)
    }
    cols = apply_alpha(cols, alpha, adjustcolor)
  } else {
    cols = resolve_palette_spec(
      palette = palette_choice,
      ngrps = ngrps,
      gradient = gradient,
      ordered = ordered,
      alpha = alpha,
      adjustcolor = adjustcolor
    )
  }

  if (gradient || ordered) cols = rev(cols)
  cols
}

## Parse palette arg (vector, string, call, or function) into colors.
resolve_palette_spec = function(palette, ngrps, gradient, ordered, alpha, adjustcolor) {
  cols = NULL
  if (is.character(palette) && length(palette) > 1) {
    # Direct color vector
    cols = palette
  } else if (is.character(palette)) {
    # Named palette string - try palette.pals() then hcl.pals()
    discrete_pals = palette.pals()
    idx = match_palette_name(palette, discrete_pals)

    if (!is.na(idx)) {
      if (idx < 1L) stop("'palette' is ambiguous")
      matched_name = discrete_pals[idx]
      max_colors = length(palette.colors(palette = matched_name))

      if (gradient) {
        cols = colorRampPalette(palette.colors(palette = matched_name))(ngrps)
      } else if (ngrps >= max_colors) {
        warn_recycle_colors(max_colors, ngrps)
        cols = palette.colors(n = ngrps, palette = matched_name, recycle = TRUE)
      } else {
        cols = palette.colors(n = ngrps, palette = matched_name)
      }
    } else {
      hcl_pals = hcl.pals()
      idx = match_palette_name(palette, hcl_pals)
      if (!is.na(idx)) {
        if (idx < 1L) stop("'palette' is ambiguous")
        cols = hcl.colors(n = ngrps, palette = palette)
      } else {
        stop(
          "\nPalette string not recognized. Must be a value produced by either ",
          "`palette.pals()` or `hcl.pals()`.\n",
          call. = FALSE
        )
      }
    }
  } else if (inherits(palette, c("call", "name"))) {
    # Expression or symbol
    if (inherits(palette, "name")) {
      eval_palette = tryCatch(eval(palette), error = function(e) NULL)
      if (is.character(eval_palette)) {
        cols = eval_palette
      }
    }
    if (is.null(cols)) {
      args = as.list(palette)
      fun_name = paste(args[[1]])
      args[[1]] = NULL
      if (fun_name %in% c("c", "list")) {
        cols = unlist(args, recursive = TRUE, use.names = FALSE)
      } else {
        args[["n"]] = ngrps
        if (any(names(args) == "")) args[which(names(args) == "")] = NULL
        cols = tryCatch(
          do.call(fun_name, args),
          error = function(e) do.call(eval(palette), args)
        )
      }
    }
  } else if (inherits(palette, "function")) {
    cols = palette(ngrps)
  } else {
    stop(
      "\nInvalid palette argument. Must be a recognized keyword, or a ",
      "palette-generating function with named arguments.\n"
    )
  }

  # Uniform post-processing
  cols = expand_colors_to_ngrps(cols, ngrps, gradient)
  apply_alpha(cols, alpha, adjustcolor)
}

