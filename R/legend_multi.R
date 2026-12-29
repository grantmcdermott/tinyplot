#' Prepare multi-legend specifications
#'
#' @description Sets up multiple legend specifications for multi-legends
#'   (e.g., color grouping + bubble size). Creates `lgby` and `lgbub` objects
#'   that will be passed to draw_multi_legend().
#'
#' @param settings Settings environment from tinyplot
#'
#' @returns NULL (modifies settings environment in-place)
#'
#' @keywords internal
prepare_legend_multi = function(settings) {
  env2env(
    settings,
    environment(),
    c(
      "legend",
      "legend_args",
      "legend_titles",
      "by_dep",
      "lgnd_labs",
      "type",
      "type_hints",
      "pch",
      "lty",
      "lwd",
      "col",
      "bg",
      "by_continuous",
      "lgnd_cex",
      "cex_dep",
      "bubble_cex",
      "cex_fct_adj",
      "bubble_alpha",
      "bubble_bg_alpha",
      "has_sub"
    )
  )

  # Legend for grouping variable (by)
  lgby = list(
    legend_args = modifyList(
      legend_args,
      list(x.intersp = 1, y.intersp = 1),
      keep.null = TRUE
    ),
    by_dep = by_dep,
    lgnd_labs = lgnd_labs,
    type = type,
    type_hints = type_hints,
    pch = pch,
    lty = lty,
    lwd = lwd,
    col = col,
    bg = bg,
    gradient = by_continuous,
    cex = lgnd_cex,
    has_sub = has_sub
  )

  # Legend for bubble sizes (one column on the side; at the bottom or top it
  # runs in a row, like the grouping legend)
  lgbub = list(
    legend_args = modifyList(
      legend_args,
      c(
        list(title = legend_title(legend_titles, "cex", cex_dep)),
        if (grepl("right!$|left!$", legend_args[["x"]])) list(ncol = 1)
      ),
      keep.null = TRUE
    ),
    lgnd_labs = names(bubble_cex),
    type = type,
    type_hints = type_hints,
    pch = pch,
    lty = lty,
    lwd = lwd,
    col = adjustcolor(get_pending_par("fg"), alpha.f = bubble_alpha),
    bg = adjustcolor(get_pending_par("fg"), alpha.f = bubble_bg_alpha),
    cex = bubble_cex * cex_fct_adj,
    has_sub = has_sub,
    draw = FALSE
  )

  env2env(environment(), settings, c("legend_args", "lgby", "lgbub"))
}


#
## Multi-Legend Rendering -----
#

#' Draw multiple legends with automatic positioning
#'
#' @description Draws several legends (e.g., color grouping + bubble size)
#'   together in one outer margin. They share a single band of margin space,
#'   measured and placed in one pass, so that any number of them can stack:
#'   top to bottom for `"right!"` and `"left!"`, and side by side (or one row
#'   each, if they do not fit) for `"bottom!"` and `"top!"`.
#'
#' @md
#' @param legend_list A list of legend arguments, where each element is itself a
#'   list of arguments that can be passed on to [draw_legend]. Legends are
#'   placed in the order that they are provided.
#' @param position String indicating the base keyword position for the
#'   multi-legend: one of `"right!"`, `"left!"`, `"bottom!"` or `"top!"`. A
#'   corner such as `"bottomright!"` means `"right!"` with the legends aligned
#'   to the bottom.
#'
#' @returns No return value, called for side effect of drawing multiple legends.
#'
#' @seealso [draw_legend]
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' oldmar = par("mar")
#'
#' # Multi-legend example (color + bubble)
#'
#' l1 = list(
#'   lgnd_labs = c("Red", "Blue", "Green"),
#'   legend_args = list(title = "Colors"),
#'   pch = 16,
#'   col = c("red", "blue", "green"),
#'   type = "p"
#' )
#'
#' l2 = list(
#'   lgnd_labs = c("Tiny", "Small", "Medium", "Large", "Huge"),
#'   legend_args = list(title = "Size"),
#'   pch = 16,
#'   col = "black",
#'   cex = seq(0.5, 2.5, length.out = 5),
#'   type = "p"
#' )
#'
#' # Draw together
#' draw_multi_legend(list(l1, l2), position = "right!")
#'
#' par(mar = oldmar)
#' }
#'
#' @keywords internal
draw_multi_legend = function(
    legend_list,
    position = "right!"
) {

  # Validate inputs
  if (!is.list(legend_list) || length(legend_list) < 1) {
    stop("`legend_list` must be a list of one or more legends.")
  }

  # A corner keyword ("bottomright!" etc.) is its side, with the stack
  # aligned to that corner unless a legend says otherwise.
  corner = regmatches(position, regexec("^(top|bottom)(left|right)!$", position))[[1]]
  if (length(corner)) {
    position = paste0(corner[3], "!")
    for (ll in seq_along(legend_list)) {
      legend_list[[ll]][["legend_args"]][["align"]] =
        legend_list[[ll]][["legend_args"]][["align"]] %||% corner[2]
    }
  }

  if (!grepl("^(right|left|bottom|top)!$", position)) {
    warning(
      '\nMulti-legends only work with "right!", "left!", "bottom!" or "top!" keyword positioning.\n',
      'Reverting to "right!" default\n'
    )
    position = "right!"
  }

  # Margins left over from a previous plot are handed back by
  # reset_pending_mar() at the start of tinyplot(); see restore_plot_region().
  set_environment_variable(.top_legend_soma = NULL, .last_legend_env = NULL)

  # Set up each legend at the shared position. Only the first starts the plot.
  # Re-sanitize so the position populates legend_args[["x"]], which downstream
  # code (e.g. build_legend_args) reads without further normalization.
  setup_args = names(formals(setup_legend))
  envs = lapply(seq_along(legend_list), function(ll) {
    legend_ll = legend_list[[ll]]
    legend_ll[["legend"]] = position
    legend_ll[["legend_args"]][["x"]] = NULL
    legend_ll[["legend_args"]] = sanitize_legend(position, legend_ll[["legend_args"]])
    legend_ll[["new_plot"]] = ll == 1
    do.call(setup_legend, legend_ll[intersect(names(legend_ll), setup_args)])
  })

  render_legends(envs)
  invisible(NULL)
}
