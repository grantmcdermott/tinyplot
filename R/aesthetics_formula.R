## Formula-based aesthetic mappings, e.g. `col = ~species, pch = ~sex`.
##
## Each mapped aesthetic carries its own variable, separately from the main `by`
## grouping (the variable after the `|`). See context/aesthetics.md for the
## rules. In outline:
##
##   1. eval_aes_formulas()   formula -> variable (done by model.frame() in
##                            tinyplot.formula(), else against `data`)
##   2. promote_aes_by()      without a `by`, the `col` variable plays its role
##   3. sanitize_aes()        everything that boils down to a single grouping
##                            variable is handed to the regular code path. Else
##                            `by` becomes the combination ("cell") of all the
##                            variables that split the data
##   4. by_aesthetics_mapped() one value per cell, looked up from the levels of
##                            each aesthetic's own variable
##   5. aes_legend_specs()    one legend per variable

aes_mappable = c("col", "bg", "pch", "lty", "lwd", "cex")

# Types that can colour each observation separately (within a group)
gradient_types = c("p", "text", "l", "o", "s", "S")
# Types that compute their own fill or layout from a single `by` variable
single_by_types = c("tile", "hexbin", "spineplot", "ridge")

# Does the type draw this aesthetic? Its draw function says so, by naming the
# matching argument (`ipch` etc.), which goes for custom types too.
type_draws_aes = function(settings, aes) {
  if (aes == "col") return(TRUE)
  type = settings$type
  draw = settings$type_draw
  # Without a draw function of their own, types turn into a ribbon or line in
  # their data function (area, density)
  if (type == "n") return(FALSE)
  if (is.null(draw)) {
    type = "ribbon"
    draw = draw_ribbon()
  }
  if (!paste0("i", aes) %in% names(formals(draw))) return(FALSE)
  # All line types share a draw function, but these ones have no symbols
  if (type %in% c("l", "c", "h", "s", "S")) return(aes %in% c("lty", "lwd"))
  # by_pch() and by_lty() return NULL for types that they don't apply to
  switch(aes,
    pch = !is.null(by_pch(1L, type, 1)),
    lty = !is.null(by_lty(1L, type, 1)),
    TRUE
  )
}


#
## evaluating formulas -----
#

is_formula = function(x) inherits(x, "formula")

# The formulas among a list of aesthetic arguments, with `fill` as `bg`.
get_aes_formulas = function(args) {
  if (is_formula(args[["alpha"]])) {
    stop("`alpha` cannot be mapped to a variable with a formula.", call. = FALSE)
  }
  if (is.null(args[["bg"]])) args[["bg"]] = args[["fill"]]
  args = args[intersect(aes_mappable, names(args))]
  args = args[vapply(args, is_formula, logical(1))]
  for (a in names(args)) {
    if (length(args[[a]]) != 2L) {
      stop(sprintf(
        "`%s` must be a one-sided formula, e.g. `%s = ~z`.", a, a
      ), call. = FALSE)
    }
    if (length(all.vars(args[[a]])) == 0L) {
      stop(sprintf(
        "The formula for `%s` must contain a variable.", a
      ), call. = FALSE)
    }
  }
  args
}

# Pull the aesthetics that tinyplot.formula() has no formal argument for out of
# its dots. The other dots must not be forced (e.g. `palette`, `legend`).
get_aes_dots = function(..., bg = NULL, fill = NULL, cex = NULL, alpha = NULL) {
  list(bg = bg, fill = fill, cex = cex, alpha = alpha)
}

# A (sub-)model frame as a single variable plus its label
as_aes_var = function(frame) {
  nms = names(frame)
  if (length(nms) == 1L) {
    list(x = frame[[1L]], lab = nms)
  } else {
    list(
      x = interaction(frame, sep = ":"),
      lab = sprintf("interaction(%s)", paste(nms, collapse = ", "))
    )
  }
}

eval_aes_formulas = function(fmls, data = NULL) {
  lapply(fmls, function(f) {
    mf = if (is.null(data)) {
      model.frame(f, na.action = na.pass)
    } else {
      model.frame(f, data = data, na.action = na.pass)
    }
    as_aes_var(mf)
  })
}


#
## resolving mappings -----
#

# Without a `|` variable, the `col` variable plays its role, so that
# `col = ~z` is the same as `| z`. Runs before sanitize_facet(), so that
# `facet = "by"` works too.
promote_aes_by = function(settings) {
  fmls = get_aes_formulas(mget(
    c("col", "bg", "pch", "lty", "lwd", "cex", "alpha"), envir = settings
  ))
  if (length(fmls) == 0L) return(invisible(NULL))
  if (is_formula(settings$fill)) settings$fill = NULL # same as bg by now

  vars = settings$aes_vars
  if (is.null(vars)) vars = eval_aes_formulas(fmls, settings$data)
  vars = vars[names(fmls)]

  n = max(lengths(mget(
    c("x", "y", "xmin", "xmax", "ymin", "ymax"), envir = settings
  )))
  for (a in names(vars)) {
    if (n > 0L && length(vars[[a]][["x"]]) != n) {
      stop(sprintf(
        "The variable mapped to `%s` has length %d, but the data has length %d.",
        a, length(vars[[a]][["x"]]), n
      ), call. = FALSE)
    }
  }

  if (settings$null_by && !is.null(vars[["col"]])) {
    settings$by = vars[["col"]][["x"]]
    settings$by_dep = settings$by_lab = vars[["col"]][["lab"]]
    settings$null_by = FALSE
    settings$x_by = identical(settings$x, settings$by)
    if (!"title" %in% names(settings$legend_args)) {
      settings$legend_args[["title"]] = settings$by_dep
    }
    settings$col = NULL
    vars[["col"]] = NULL
  }
  settings$aes_vars = vars
  invisible(NULL)
}

# Do two mappings refer to the same variable, shown in the same way (i.e., both
# as categories or both as numbers)? Ignores a factor() wrapper, so that
# `| factor(cyl), pch = ~cyl` is one variable.
same_aes_var = function(v1, v2) {
  bare = function(lab) {
    lab = sub("^(as\\.)?(factor|ordered)\\((.*)\\)$", "\\3", lab)
    sub("^.*\\$", "", lab)
  }
  x1 = v1[["x"]]
  x2 = v2[["x"]]
  if (!identical(bare(v1[["lab"]]), bare(v2[["lab"]]))) return(FALSE)
  if (is.factor(x1) && is.factor(x2)) {
    # not as.character(), which is slow with many rows
    identical(levels(x1), levels(x2)) &&
      identical(as.integer(x1), as.integer(x2))
  } else {
    identical(x1, x2)
  }
}

# Combine several factors into one, whose levels are the observed combinations
# (first factor slowest). Returns the factor plus, for each combined level, the
# level codes of the original factors.
#
# Works on integer codes, as pasting labels row by row is slow with many rows.
# Renumbering the codes after each factor keeps them small.
combine_factors = function(fcts) {
  code = 1L
  used = 1L
  for (f in fcts) {
    ncode = as.numeric(length(used)) * nlevels(f)
    if (ncode <= 1e7) {
      code = (code - 1L) * nlevels(f) + as.integer(f)
      used = which(tabulate(code, ncode) > 0L)
    } else {
      # too many possible codes to count (and perhaps to fit in an integer)
      code = (code - 1) * nlevels(f) + as.integer(f)
      used = sort(unique(code)) # drops NAs
    }
    code = match(code, used)
  }
  first = match(seq_along(used), code) # one row per combination
  cells = as.data.frame(
    lapply(fcts, function(f) as.integer(f)[first]),
    optional = TRUE
  )
  labs = unname(lapply(fcts, function(f) as.character(f[first])))
  labs = make.unique(do.call(paste, c(labs, sep = ":")))
  rownames(cells) = labs
  list(by = structure(code, levels = labs, class = "factor"), cells = cells)
}

sanitize_aes = function(settings) {
  vars = settings$aes_vars
  if (is.null(vars)) return(invisible(NULL))
  type = settings$type

  ## the main grouping variable
  by_var = if (!settings$null_by) {
    by = settings$by
    if (!is.numeric(by)) by = as.factor(by)
    list(x = by, lab = settings$by_lab)
  }
  num_by = !is.null(by_var) && is.numeric(by_var[["x"]])

  ## drop whatever the type can't show; the rest is either numeric or a factor
  for (a in names(vars)) {
    x = vars[[a]][["x"]]
    gradient = a %in% c("col", "bg")
    keep = type_draws_aes(settings, a)
    if (keep && is.numeric(x) && (gradient || a == "cex")) {
      keep = type %in% if (gradient) {
        c(gradient_types, single_by_types)
      } else {
        c("p", "text")
      }
      if (!keep) {
        warning(sprintf(paste0(
          "\nMapping `%s` to a numeric variable is not supported for this plot ",
          "type. Ignoring. (Use `factor()` for discrete groups.)"
        ), a), call. = FALSE)
      }
    } else if (keep) {
      vars[[a]][["x"]] = as.factor(x)
    }
    if (!keep) {
      settings[[a]] = NULL
      vars[[a]] = NULL
    }
  }

  ## mappings to the main grouping variable are just the "by" keyword
  for (a in names(vars)) {
    # (numeric `cex` means bubbles, whatever the variable)
    if (is.null(by_var) || (a == "cex" && num_by)) next
    if (!same_aes_var(vars[[a]], by_var)) next
    settings[[a]] = if (a != "col") "by"
    vars[[a]] = NULL
  }

  ## bubbles: numeric `cex` gets its own column in datapoints, see bubble()
  bubble_var = NULL
  if (!is.null(vars[["cex"]]) && is.numeric(vars[["cex"]][["x"]])) {
    bubble_var = vars[["cex"]]
    settings$aes_cols = list(aes_cex = bubble_var[["x"]])
    settings$cex_dep = bubble_var[["lab"]]
    settings$cex = NULL
    vars[["cex"]] = NULL
  }

  ## a single grouping variable: nothing special from here on
  if (length(vars) == 0L) return(invisible(NULL))

  if (type %in% single_by_types) {
    stop(sprintf(paste0(
      "The \"%s\" plot type only supports a single grouping variable, so ",
      "aesthetics can't be mapped to others."
    ), type), call. = FALSE)
  }

  # the vector form of bubbles
  if (is.null(bubble_var) && type %in% c("p", "text") &&
      is.numeric(settings$cex) && length(settings$cex) > 1L &&
      length(settings$cex) == length(settings$x %||% settings$y)) {
    settings$aes_cols = list(aes_cex = settings$cex)
    settings$cex = NULL
  }

  ## which variable (by name) does each aesthetic follow?
  uvars = list()
  if (!is.null(by_var)) uvars[["by"]] = by_var
  follows = list()
  for (a in names(vars)) {
    same = vapply(uvars, same_aes_var, logical(1), vars[[a]])
    follows[[a]] = if (any(same)) names(uvars)[same][1] else a
    if (!any(same)) uvars[[a]] = vars[[a]]
    # Types only see that the aesthetic varies by group
    settings[[a]] = if (a != "col") "by"
  }
  by_key = if (!is.null(by_var)) "by"
  if (is.null(follows[["col"]]) &&
      (is_by_keyword(settings$col) || length(settings$col) != 1L)) {
    follows[["col"]] = by_key
  }
  # a gradient has no groups to recycle a theme's symbols over
  if (num_by && identical(settings$pch, get_pending_par("pch"))) {
    settings$pch = settings$pch[1]
  }
  for (a in c("pch", "lty", "lwd", "cex")) {
    val = settings[[a]]
    if (is.null(follows[[a]]) && (is_by_keyword(val) || length(val) > 1L)) {
      follows[[a]] = by_key
    }
  }
  # `bg` is settled in by_aesthetics_mapped(), since types may still set it
  if (is.null(follows[["bg"]]) &&
      (is_by_keyword(settings$bg) || length(settings$bg) > 1L)) {
    follows[["bg"]] = by_key
  } else if (is.null(follows[["bg"]]) && is_alpha_fill(settings$bg)) {
    # goes with the colours, or the `|` groups if `col` is fixed
    follows[["bg"]] = follows[["col"]] %||% by_key
  }

  ## numeric variables that are shown as a gradient don't split the data
  if (num_by && !identical(follows[["col"]], "by") &&
      !identical(follows[["bg"]], "by")) {
    uvars[["by"]][["x"]] = as.factor(uvars[["by"]][["x"]])
    num_by = FALSE
  }
  if (num_by) {
    # discrete aesthetics can't follow a gradient variable
    for (a in setdiff(names(follows), c("col", "bg"))) {
      if (!identical(follows[[a]], "by")) next
      if (is.null(uvars[["by_fct"]])) {
        uvars[["by_fct"]] = by_var
        uvars[["by_fct"]][["x"]] = as.factor(by_var[["x"]])
      }
      follows[[a]] = "by_fct"
    }
  }
  is_num = vapply(uvars, function(u) is.numeric(u[["x"]]), logical(1))
  for (k in names(uvars)[is_num]) {
    settings$aes_cols[[paste0("aes_", k)]] = uvars[[k]][["x"]]
  }

  ## the combined groups
  cells = NULL
  split_vars = lapply(uvars[!is_num], `[[`, "x")
  if (length(split_vars) > 0L) {
    combined = combine_factors(split_vars)
    settings$by = combined[["by"]]
    settings$null_by = FALSE
    cells = combined[["cells"]]
    if (!identical(names(split_vars), "by")) {
      settings$x_by = FALSE
      settings$facet_by = FALSE
    }
  } else {
    settings$by = NULL
    settings$null_by = TRUE
  }

  settings$aes = list(
    vars = uvars,
    follows = follows,
    cells = cells,
    main_lab = by_var[["lab"]]
  )
  invisible(NULL)
}


#
## aesthetics per observation -----
#

# `col`, `bg` and `pch` vectors with one value per point (#483). Like numeric
# mappings, they travel as `datapoints` columns. What is left in `settings` is a
# single value for everything else, e.g. the legend of a bubble plot.
sanitize_obs_aes = function(settings) {
  if (!settings$null_by || !is.null(settings$aes) || settings$type != "p") {
    return(invisible(NULL))
  }
  n = length(settings$x %||% settings$y)
  omit = settings$aes_omit
  obs = list()
  for (a in c("col", "bg", "pch")) {
    v = settings[[a]]
    # (several symbols from a theme are for groups)
    if (length(v) < 2L || identical(v, get_tpar(a))) next
    if (!is.null(omit) && length(v) == n + length(omit)) v = v[-omit]
    if (length(v) != n) next
    obs[[a]] = if (is.factor(v) || is.logical(v)) as.integer(v) else v
    settings[[a]] = if (a == "pch") v[1] else get_pending_par("fg")
  }
  if (!is.null(obs[["col"]])) {
    # fills that go with the colours
    bg = settings$bg
    if (is_by_keyword(bg) || is_alpha_fill(bg)) {
      alpha = if (is.numeric(bg)) bg else settings$alpha
      obs[["bg"]] = apply_alpha(obs[["col"]], alpha, adjustcolor)
    }
    obs[["col"]] = apply_alpha(obs[["col"]], settings$alpha, adjustcolor)
  }
  for (a in names(obs)) settings$aes_cols[[paste0("obs_", a)]] = obs[[a]]
  invisible(NULL)
}


#
## aesthetics by (combined) group -----
#

by_aesthetics_mapped = function(settings) {
  env2env(
    settings, environment(),
    c("aes", "datapoints", "by", "type", "null_by", "alpha", "bubble")
  )
  vars = aes[["vars"]]
  follows = aes[["follows"]]
  bg = settings$bg
  # Without a user-supplied fill, a type's own default ("by", a transparency,
  # or nothing) goes with the colours. If those are fixed, "by" and
  # transparencies go with the `|` groups instead.
  if (is.null(follows[["bg"]]) && length(bg) == 0L) {
    follows[["bg"]] = follows[["col"]]
  } else if (is.null(follows[["bg"]]) &&
             (is_by_keyword(bg) || is_alpha_fill(bg))) {
    follows[["bg"]] = follows[["col"]] %||%
      if (!is.null(vars[["by"]])) "by"
  }

  ngrps = if (null_by) 1L else nlevels(by)
  # rows of the lookup table that correspond to the current groups (by name,
  # in case the type dropped or reordered any)
  rows = if (!null_by) match(levels(by), rownames(aes[["cells"]]))
  expand = function(vals, key) {
    if (is.null(vals)) return(NULL)
    if (is.null(key) || is.numeric(vars[[key]][["x"]])) {
      return(rep_len(vals[1], ngrps))
    }
    vals[aes[["cells"]][[key]][rows]]
  }
  info = function(key) {
    x = if (!is.null(key)) vars[[key]][["x"]]
    gradient = is.numeric(x)
    list(
      ngrps = if (is.null(key)) 1L else if (gradient) 100L else nlevels(x),
      ordered = is.ordered(x),
      gradient = gradient
    )
  }

  # one value per level of each aesthetic's own variable (or NULL, if the type
  # has no use for it)
  vals = list()
  k = info(follows[["col"]])
  vals[["col"]] = by_col(
    col = settings$col, palette = settings$palette, alpha = alpha,
    by_ordered = k$ordered, by_continuous = k$gradient, ngrps = k$ngrps,
    adjustcolor = adjustcolor
  )
  k = info(follows[["bg"]])
  vals["bg"] = list(by_bg(
    bg = bg, fill = NULL, col = vals[["col"]],
    palette = settings$palette, alpha = alpha,
    by_ordered = k$ordered, by_continuous = k$gradient, ngrps = k$ngrps,
    type = type, by = NULL, ribbon.alpha = settings$ribbon.alpha,
    lighten = settings$lighten, adjustcolor = adjustcolor
  ))
  by_funs = list(pch = by_pch, lty = by_lty, lwd = by_lwd, cex = by_cex)
  for (a in names(by_funs)) {
    args = list(ngrps = info(follows[[a]])$ngrps, type = type)
    # (bubble sizes are set per observation instead)
    args[a] = list(if (a != "cex" || !bubble) settings[[a]])
    vals[a] = list(do.call(by_funs[[a]], args))
  }

  aes[["follows"]] = follows
  aes[["vals"]] = vals
  # per-observation colours, looked up in the drawing loop
  aes[["ramps"]] = list()
  for (a in c("col", "bg")) {
    key = follows[[a]]
    if (is.null(vals[[a]]) || is.null(key)) next
    x = vars[[key]][["x"]]
    if (!is.numeric(x)) next
    aes[["ramps"]][[a]] = list(
      column = paste0("aes_", key),
      range = range(x, na.rm = TRUE),
      vals = vals[[a]]
    )
  }

  for (a in names(vals)) {
    settings[[a]] = expand(vals[[a]], follows[[a]])
  }
  if (bubble) settings$cex = datapoints[["cex"]]
  settings$aes = aes
  settings$ngrps = ngrps
  settings$by_continuous = FALSE
  settings$by_ordered = FALSE
  invisible(NULL)
}

is_alpha_fill = function(x) {
  length(x) == 1L && is.numeric(x) && !is.na(x) && x >= 0 && x <= 1
}

ramp_colors = function(ramp, idata) {
  z = idata[[ramp[["column"]]]]
  ramp[["vals"]][round(rescale_num(z, from = ramp[["range"]], to = c(1, 100)))]
}


#
## legends -----
#

# One legend per mapped variable, each a list of arguments for draw_legend().
# Aesthetics that belong to another variable are shown at a neutral value.
aes_legend_specs = function(settings) {
  aes = settings$aes
  vars = aes[["vars"]]
  vals = aes[["vals"]]
  follows = aes[["follows"]]
  legend_args = settings$legend_args
  type = settings$type
  cex_fct_adj = settings$cex_fct_adj

  # An unnamed title set by the user goes with the first legend; NULL or
  # FALSE turns them all off. Named titles are resolved per legend below.
  ttl = legend_args[["title"]]
  no_ttl = "title" %in% names(legend_args) && (is.null(ttl) || isFALSE(ttl))
  user_ttl = is.null(settings$legend_titles) && !no_ttl &&
    !is.null(ttl) && !identical(ttl, aes[["main_lab"]])

  neutral = function(a) {
    if (is.null(vals[[a]])) return(NULL)
    # the same for all groups, so not specific to any variable
    if (is.null(follows[[a]])) return(vals[[a]][1])
    switch(a,
      col = get_pending_par("fg"),
      # filled symbols keep their fill, at the same transparency
      bg = if (!is.null(vals[["pch"]]) && !identical(type, "boxplot")) {
        adjustcolor(get_pending_par("fg"), col2rgb(vals[["bg"]][1], TRUE)[4] / 255)
      } else {
        NA
      },
      # the first symbol, i.e. one that is used in the plot
      pch = vals[["pch"]][1],
      lty = get_pending_par("lty"),
      lwd = get_pending_par("lwd"),
      cex = 1
    )
  }

  spec = function(lab, i, shows) {
    args = legend_args
    args["title"] = list(
      if (no_ttl) {
        NULL
      } else if (user_ttl && i == 1L) {
        ttl
      } else {
        legend_title(settings$legend_titles, shows, lab)
      }
    )
    if (i > 1L) args[["legend"]] = NULL
    if (!is.numeric(args[["pt.lwd"]])) args[["pt.lwd"]] = NULL
    # the key spacing set by bubble() is for the bubbles only
    if (isTRUE(settings$bubble)) args[["x.intersp"]] = args[["y.intersp"]] = 1
    list(
      legend_args = args, by_dep = lab, type = type,
      type_hints = settings$type_hints, gradient = FALSE,
      has_sub = settings$has_sub
    )
  }

  specs = list()
  keys = unique(unlist(follows[intersect(aes_mappable, names(follows))]))
  for (key in keys) {
    mine = names(follows)[vapply(follows, identical, logical(1), key)]
    mine = mine[!vapply(vals[mine], is.null, logical(1))]
    if (length(mine) == 0L) next
    x = vars[[key]][["x"]]
    s = spec(
      vars[[key]][["lab"]], length(specs) + 1L,
      # `| z` and `by = z` titles go by "by", whatever shows the variable
      c(if (key %in% c("by", "by_fct")) "by", mine)
    )
    for (a in names(vals)) {
      s[a] = list(if (a %in% mine) vals[[a]] else neutral(a))
    }
    if (is.numeric(x)) {
      s[["gradient"]] = TRUE
      if (!"col" %in% mine) s[["col"]] = s[["bg"]]
      s[["lgnd_labs"]] = gradient_legend_labs(x, length(s[["col"]]))
    } else {
      s[["lgnd_labs"]] = levels(x)
      n = nlevels(x)
      # spell out constants, so that legend() has one value per key
      for (a in setdiff(names(vals), mine)) {
        if (!is.null(s[[a]])) s[[a]] = rep_len(s[[a]], n)
      }
      # a fill only shows up in the filled plotting characters
      if ("bg" %in% mine && !"pch" %in% mine && !is.null(follows[["pch"]]) &&
          identical(type, "p")) {
        s[["pch"]] = rep(21, n)
      }
      # types may have set these for the legend as a whole
      if ("pch" %in% mine) s[["legend_args"]][["pch"]] = NULL
      if ("lty" %in% mine) s[["legend_args"]][["lty"]] = NULL
      # for points, `lwd` is the width of the symbol's own outline
      if ("lwd" %in% mine && identical(type, "p")) {
        s[["legend_args"]][["pt.lwd"]] = vals[["lwd"]]
      }
    }
    if (identical(type, "p") && "lwd" %in% names(follows)) s["lwd"] = list(NULL)
    s[["cex"]] = s[["cex"]] * cex_fct_adj
    # not just for points and text, as build_legend_args() would have it
    if ("cex" %in% mine) s[["legend_args"]][["pt.cex"]] = s[["cex"]]
    specs[[length(specs) + 1L]] = s
  }

  if (isTRUE(settings$bubble)) {
    s = spec(settings$cex_dep, length(specs) + 1L, "cex")
    for (a in c("pch", "lty", "lwd")) s[a] = list(neutral(a))
    if (identical(type, "p") && "lwd" %in% names(follows)) s["lwd"] = list(NULL)
    s[["col"]] = adjustcolor(get_pending_par("fg"), alpha.f = settings$bubble_alpha)
    s[["bg"]] = adjustcolor(get_pending_par("fg"), alpha.f = settings$bubble_bg_alpha)
    s[["lgnd_labs"]] = names(settings$bubble_cex)
    s[["cex"]] = settings$bubble_cex * cex_fct_adj
    for (a in c("x.intersp", "y.intersp")) {
      s[["legend_args"]][[a]] = legend_args[[a]]
    }
    if (length(specs) > 0L && grepl("right!$|left!$", legend_args[["x"]])) {
      s[["legend_args"]][["ncol"]] = 1
    }
    specs[[length(specs) + 1L]] = s
  }

  specs
}

# Text labels for the groups: those of the `|` variable, if it splits the data
aes_group_labs = function(settings) {
  aes = settings$aes
  labs = levels(settings$by)
  by_x = aes[["vars"]][["by"]][["x"]]
  if (!is.factor(by_x)) return(labs)
  levels(by_x)[aes[["cells"]][["by"]][match(labs, rownames(aes[["cells"]]))]]
}


#
## layers on dodged plots -----
#

# Labels of the current groups, plus the level of the `|` variable that each
# one belongs to. Saved by the base layer; see layer_offsets().
offset_groups = function(settings) {
  if (is.null(settings$group_offsets) || !is.factor(settings$by)) return(NULL)
  list(
    group = levels(settings$by),
    main = if (is.null(settings$aes)) levels(settings$by) else aes_group_labs(settings),
    mapped = !is.null(settings$aes)
  )
}

# The base layer's dodge offsets, one per group of the added layer. Mapped
# aesthetics can leave the two with different groups. (E.g., `| sex` boxplots
# plus points with `pch = ~island`.) Then, match on the combined groups if
# possible, else on the `|` variable. If that spans several of the base layer's
# groups, use the middle.
layer_offsets = function(settings, offsets) {
  base = get_environment_variable(".offset_groups")
  if (is.null(base) || (!base[["mapped"]] && is.null(settings$aes)) ||
      length(offsets) != length(base[["group"]])) {
    return(offsets)
  }
  by = settings$datapoints[["by"]]
  idx = match(levels(by), base[["group"]])
  if (!anyNA(idx)) return(offsets[idx])
  main = if (is.null(settings$aes)) {
    levels(by)
  } else {
    aes_group_labs(settings)
  }
  ret = vapply(main, function(m) {
    mean(offsets[base[["main"]] == m])
  }, numeric(1), USE.NAMES = FALSE)
  # no counterpart: centre on the tick, rather than dropping the points
  ret[is.nan(ret)] = 0
  ret
}
