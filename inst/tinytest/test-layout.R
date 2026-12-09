source("helpers.R")
using("tinysnapshot")

# Outer legends must respect the user's window arrangement: each plot (legend
# and all) belongs in its own layout()/mfrow cell. Setting par(oma) would send
# every plot to the last cell instead. (#329)

op = par(no.readonly = TRUE)

# layout() with legends; restore.par = TRUE must not break the layout either
f = function() {
  layout(matrix(c(1, 1, 1, 1, 2, 2, 3, 3), nrow = 2, byrow = TRUE))
  tinyplot(Petal.Width ~ Sepal.Width | Species, data = iris, restore.par = TRUE)
  tinyplot(Sepal.Width ~ Petal.Length | Species, data = iris, legend = "bottom!")
  tinyplot(Petal.Width ~ Petal.Length | Species, data = iris, legend = "left!")
}
expect_snapshot_plot(f, label = "layout_legends")
par(op)

# mfrow with every outer legend position, incl. a layer on the last panel
f = function() {
  par(mfrow = c(2, 2))
  for (pos in c("right!", "left!", "bottom!", "top!")) {
    tinyplot(Petal.Width ~ Sepal.Width | Species, data = iris,
             legend = pos, main = pos)
  }
  tinyplot_add(type = "lm")
}
expect_snapshot_plot(f, label = "layout_mfrow_outer_legends")
par(op)

# Faceted plots too: the facet grid is laid out inside the current cell (via
# par(plt)), not with mfrow/oma, so it neither moves to the last cell nor
# replaces the user's arrangement on exit. (#329)
f = function() {
  layout(matrix(c(1, 1, 2, 3), nrow = 2, byrow = TRUE))
  tinyplot(mpg ~ wt | factor(gear), data = mtcars, facet = ~am)
  tinyplot(mpg ~ hp, data = mtcars, facet = ~vs, theme = "clean")
  tinyplot(hp ~ disp, data = mtcars)
}
expect_snapshot_plot(f, label = "layout_facets")
par(op)

# ... and within mfrow, whose own text shrink compounds with the facets'.
# Covers a layer on a faceted plot, free scales, a facet grid, and a base plot
# landing in the last cell afterwards.
f = function() {
  par(mfrow = c(2, 2))
  tinyplot(mpg ~ wt | factor(gear), data = mtcars, facet = ~am)
  tinyplot_add(type = "lm")
  tinyplot(mpg ~ hp, data = mtcars, facet = ~cyl,
           facet.args = list(free = TRUE))
  tinyplot(mpg ~ wt, data = mtcars, facet = am ~ vs)
  plot(1:10)
}
expect_snapshot_plot(f, label = "layout_mfrow_facets")
par(op)

# Resizing: a faceted plot in a layout, recorded at one size and redrawn at
# the snapshot's size, must match a fresh draw at that size. The facet panels
# are only recomputed on a redraw if they are selected inside recordGraphics()
# (see facet_focus()); a recorded par(plt = ...) would keep the old size's
# proportions. (Recorded on the snapshot's own device type, so that text
# measures the same.)
f = function() {
  snap = dev.cur()
  do.call(svglite::svglite, c(
    list(filename = tempfile(fileext = ".svg"), width = 9, height = 5),
    getOption("tinysnapshot_device_args")
  ))
  dev.control("enable")
  layout(matrix(c(1, 1, 2, 3), nrow = 2, byrow = TRUE))
  tinyplot(mpg ~ wt | factor(gear), data = mtcars, facet = ~am,
           legend = "bottom!")
  tinyplot_add(type = "lm")
  tinyplot(mpg ~ hp, data = mtcars, facet = ~cyl,
           facet.args = list(free = TRUE), theme = "clean")
  plot(1:10)
  rec = recordPlot()
  dev.off()
  dev.set(snap)
  replayPlot(rec)
}
expect_snapshot_plot(f, label = "layout_facets_resize")
par(op)

# A user's text size and margin-line scale: the facets shrink their text
# relative to the user's par(cex) (here 1.3 x 0.66 for three panels) and keep
# their par(mex), and both are back for the plot after. mfrow used to reset
# both. (Set after layout(), which resets them too.)
f = function() {
  layout(matrix(1:2, nrow = 2))
  par(cex = 1.3, mex = 1.2)
  tinyplot(mpg ~ wt, data = mtcars, facet = ~cyl)
  plot(1:10)
}
expect_snapshot_plot(f, label = "layout_facets_user_cex_mex")
par(op)
