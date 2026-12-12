source("helpers.R")
using("tinysnapshot")

#
## single (combined) legend -----
#

# no by groups & continuous cex
f = function() tinyplot(
  Sepal.Length ~ Petal.Length,
  data = iris,
  cex = iris$Petal.Width
)
expect_snapshot_plot(f, label = "bubble_simple")

# ditto, but legend at bottom
f = function() tinyplot(
  Sepal.Length ~ Petal.Length,
  data = iris,
  cex = iris$Petal.Width,
  legend = "bottom!"
)
expect_snapshot_plot(f, label = "bubble_simple_bottom")

# check custom expansion range and alpha
f = function() tinyplot(
  Sepal.Length ~ Petal.Length,
  data = iris,
  cex = iris$Petal.Width, clim = c(1, 6),
  pch = 19, alpha = 0.3
)
expect_snapshot_plot(f, label = "bubble_simple_clim")

# discrete by groups & cex = "by"
f = function() tinyplot(
  Sepal.Length ~ Petal.Length | Species,
  data = iris,
  cex = "by"
)
expect_snapshot_plot(f, label = "bubble_cex_by")

#
## dual legends -----
#

# discrete by groups & continuous cex
f = function() tinyplot(
  Sepal.Length ~ Petal.Length | Species,
  data = iris,
  cex = iris$Petal.Width
)
expect_snapshot_plot(f, label = "bubble_dual_discrete")

# continuous x continuous
f = function() tinyplot(
  Sepal.Length ~ Petal.Length | Sepal.Width,
  data = iris,
  cex = iris$Petal.Width
)
expect_snapshot_plot(f, label = "bubble_dual_continuous")

# fancy version with a bunch of customizations
f = function() tinyplot(
  Sepal.Length ~ Petal.Length | Sepal.Width,
  data = iris,
  cex = iris$Petal.Width, clim = c(1, 6),
  pch = 22, bg = 0.3,
  legend = "left!"
)
expect_snapshot_plot(f, label = "bubble_dual_fancy")

# dual legends at the end: side by side if they fit (here, with the caption
# below them), else one row each (the "top!" case)
f = function() tinyplot(
  Sepal.Length ~ Petal.Length | Sepal.Width,
  data = iris,
  cex = iris$Petal.Width,
  legend = "bottom!",
  cap = "Source: iris"
)
expect_snapshot_plot(f, label = "bubble_dual_bottom_continuous")

f = function() tinyplot(
  Sepal.Length ~ Petal.Length | Species,
  data = iris,
  cex = iris$Petal.Width,
  legend = "top!",
  main = "Dual legends on top"
)
expect_snapshot_plot(f, label = "bubble_dual_top")

# a corner keyword stacks the dual legends in that corner (no warning)
f = function() tinyplot(
  Sepal.Length ~ Petal.Length | Species,
  data = iris,
  cex = iris$Petal.Width,
  legend = "bottomright!"
)
expect_snapshot_plot(f, label = "bubble_dual_bottomright")
