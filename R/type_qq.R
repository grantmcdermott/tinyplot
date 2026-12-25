#' Quantile-Quantile plot (QQ)
#'
#' @description Plots the theoretical quantiles of `x` on the horizontal axis
#' against observed values of `x` on the vertical axis.
#'
#' @param distribution Distribution function to use.
#' @examples
#' tinyplot(~mpg, data = mtcars, type = type_qq())
#'
#' # suppress the line
#' tinyplot(~mpg, data = mtcars, lty = 0, type = type_qq())
#' @importFrom stats qnorm ppoints quantile
#' @export
type_qq = function(distribution = qnorm) {
  data_qq = function(distribution) {
    fun = function(settings, ...) {
      env2env(settings, environment(), "datapoints")

      # Quantiles are specific to each facet and discrete group. A continuous
      # `by` only colours the points, see by_aesthetics().
      cells = list(datapoints$facet)
      if (!inherits(datapoints$by, c("numeric", "integer"))) {
        cells = c(list(datapoints$by), cells)
      }
      datapoints = split(datapoints, cells, drop = TRUE)
      datapoints = lapply(datapoints, function(dat) {
        dat = dat[order(dat$y, na.last = NA), ]
        dat$x = distribution(ppoints(nrow(dat)))
        dat
      })
      datapoints = rbind_dfs(datapoints)
      env2env(environment(), settings, "datapoints")
    }
  }

  draw_qq = function() {
    fun = function(ix, iy, icol, ibg, ipch, ilwd, ilty, icex, xlab, ...) {
      points(
        x = ix,
        y = iy,
        col = icol,
        bg = ibg,
        type = "p",
        pch = ipch,
        lwd = ilwd,
        cex = icex
      )

      if (!is.null(ilty)) {
        iy = quantile(iy, c(0.25, 0.75))
        ix = quantile(ix, c(0.25, 0.75))
        slope = diff(iy) / diff(ix)
        intercept = iy[1] - slope * ix[1]
        abline(a = intercept, b = slope, lty = ilty, col = icol, lwd = ilwd)
      }
    }
    return(fun)
  }

  out = list(
    draw = draw_qq(),
    data = data_qq(distribution = distribution),
    name = "qq"
  )
  class(out) = "tinyplot_type"
  return(out)
}
