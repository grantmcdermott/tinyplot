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
