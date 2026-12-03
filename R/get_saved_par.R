#' @title Retrieve the saved graphical parameters
#'   
#' @description Convenience function for retrieving the graphical parameters
#'   (i.e., the full list of `tag = value` pairs held in
#'   \code{\link[graphics]{par}}) from either immediately before or
#'   immediately after the most recent [tinyplot] call.
#'
#' @param when character. From when should the saved parameters be retrieved?
#'   Either "before" (the default) or "after" the preceding `tinyplot` call.
#'   
#' @details A potential side-effect of [tinyplot] is that it can change a user's
#'   \code{\link[graphics]{par}} settings. For example, it may enlarge the inner
#'   plot margins (`par("mar")`) to make space for an outer legend; see
#'   [draw_legend]. These adjusted settings stay in place after the plot is
#'   drawn, so that further graphical annotations (e.g.,
#'   \code{\link[graphics]{abline}}, \code{\link[graphics]{text}}, etc.) line
#'   up with it. The next plot then starts from the original margins again,
#'   whether it is drawn by [tinyplot] or by a base graphics function like
#'   \code{\link[graphics]{plot}}. Nevertheless, it may still prove useful to
#'   recall the original graphical parameters after the fact. That is the
#'   purpose of this [get_saved_par] function.
#'
#'   Note that restoring the full list, e.g. `par(get_saved_par("before"))`,
#'   also resets the device's window arrangement (`par("mfrow")`, the outer
#'   margins). This replaces any \code{\link[graphics]{layout}} and sends the
#'   next plot to a new page. To restore individual settings, select them
#'   first, e.g.
#'   `par(mar = get_saved_par("before")[["mar"]])`.
#'
#'   Of course, users may prefer to manually capture and reset graphical
#'   parameters, as per the standard method described in the
#'   \code{\link[graphics]{par}} documentation. For example:
#'   
#'   ```
#'   op = par(no.readonly = TRUE)  # save current par settings 
#'   # <do lots of (tiny)plotting>
#'   par(op)                       # reset original pars
#'   ```
#'   
#'   This standard manual approach may be safer than [get_saved_par] because it
#'   offers more precise control. Specifically, the value of [get_saved_par] 
#'   itself will be reset after ever new [tinyplot] call; i.e. it may inherit an
#'   already-changed set of parameters. Users should bear these trade-offs in
#'   mind when deciding which approach to use. As a general rule,
#'   [get_saved_par] offers the convenience of resetting the original
#'   \code{\link[graphics]{par}} settings even if a user forgot to save them
#'   beforehand. But one should avoid invoking it after a series of consecutive
#'   [tinyplot] calls.
#'   
#'   Finally, note that users can always call \code{\link[grDevices]{dev.off}}
#'   to reset all \code{\link[graphics]{par}} settings to their defaults.
#' 
#' @returns A list of \code{\link[graphics]{par}} settings.
#' 
#' @examples
#' #
#' # Contrived example where we draw a grouped scatterplot with a legend and
#' # manually add corresponding best fit lines for each group...
#' #
#' 
#' # First draw the grouped scatterplot
#' tinyplot(Sepal.Length ~ Petal.Length | Species, iris)
#'
#' # The adjusted par settings stay in place, so added elements line up
#' for (s in levels(iris$Species)) {
#'   abline(
#'     lm(Sepal.Length ~ Petal.Length, iris, subset = Species==s),
#'     col = which(levels(iris$Species)==s)
#'   )
#' }
#'
#' # Compare the right margin before and after the tinyplot call (the latter
#' # makes space for the legend)
#' get_saved_par("before")[["mar"]]
#' get_saved_par("after")[["mar"]]
#'
#' # The next plot gets the original margins back automatically
#' plot(1:10)
#' par("mar")
#'
#' @export
get_saved_par = function(when = c("before", "after", "first")) {
  when = match.arg(when)
  par_env_name = paste0(".saved_par_", when)
  return(get(par_env_name, envir = get(".tinyplot_env", envir = parent.env(environment()))))
}

# (non-exported) companion function(s) for setting the original pars
set_saved_par = function(when = c("before", "after", "first"), value) {
  when = match.arg(when)
  par_env_name = paste0(".saved_par_", when)
  assign(par_env_name, value, envir = get(".tinyplot_env", envir = parent.env(environment())))
}
