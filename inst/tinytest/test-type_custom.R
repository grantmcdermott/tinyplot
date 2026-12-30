source("helpers.R")
using("tinysnapshot")

# type_log
f = function () {

  # based on the "redux" example in the types vignette
  type_log = function(base = exp(1)) {
    data_log = function() {
      fun = function(settings, ...) {
        datapoints = settings$datapoints
        datapoints$x = log(datapoints$x, base = base)
        datapoints$y = log(datapoints$y, base = base)
        datapoints = datapoints[order(datapoints$x), ]
        settings$datapoints = datapoints
        settings$type = "p"
      }
      return(fun)
    }
    out = list(
      data = data_log(),
      draw = NULL,
      name = "log"
    )
    class(out) = "tinyplot_type"
    return(out)
  }

  tinyplot(mpg ~ wt | factor(am), data = mtcars,
           pch = "by",
           type = type_log(),
           main = "Custom: type_log()")
}
expect_snapshot_plot(f, label = "custom_type_log")
# types named "rect" get gradients, i.e. one colour per observation. The sf method
# relies on this. As there, we have one row per polygon: `z` holds the row numbers,
# which draw() uses to look up the vertices
f = function() {
  hex = lapply(1:12, function(i) {
    a = seq(0, 2 * pi, length.out = 7)[-7]
    cbind(x = (i - 1) %% 4 + 0.5 * cos(a), y = (i - 1) %/% 4 + 0.5 * sin(a))
  })
  type_shapes = structure(
    list(
      data = function(settings, ...) {
        settings$datapoints$z = settings$datapoints$rowid
      },
      draw = function(iz, icol, ibg, ...) {
        ibg = rep_len(ibg, length(iz))
        for (i in seq_along(iz)) polygon(hex[[iz[i]]], border = icol, col = ibg[i])
      },
      name = "rect"
    ),
    class = "tinyplot_type"
  )
  ext = function(j, fun) vapply(hex, function(h) fun(h[, j]), numeric(1))
  dat = data.frame(
    x = ext(1, mean), y = ext(2, mean), z = c(NA, 2:12), w = rep(1:2, 6)
  )
  tinyplot(
    x = dat$x, y = dat$y, data = dat,
    xmin = ext(1, min), xmax = ext(1, max),
    ymin = ext(2, min), ymax = ext(2, max),
    fill = ~z, facet = ~w, type = type_shapes, xlab = "x", ylab = "y"
  )
}
expect_snapshot_plot(f, label = "custom_type_gradient")
