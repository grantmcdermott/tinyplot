source("helpers.R")
using("tinysnapshot")

## error message cannot be tested in this suite
# expect_error(tinyplot_add(type = "p"), pattern = "No previous tinyplot")

f = function() {
  tinyplot(Sepal.Width ~ Sepal.Length | Species,
    facet = ~Species,
    data = iris,
    type = "p")
  tinyplot_add(type = type_lm())
}
expect_snapshot_plot(f, label = "tinyplot_add")


f = function() {
  k = seq(-3, 3, length.out = 100)
  tinyplot(x = k, type = type_function(dnorm))
  tinyplot_add(
    x = k[k < -1.96],
    ymax = dnorm(k[k < -1.96]),
    ymin = 0,
    type = "ribbon")
  tinyplot_add(
    x = k[k > 1],
    ymax = dnorm(k[k > 1]),
    ymin = 0,
    type = "ribbon")
}
expect_snapshot_plot(f, label = "tinyplot_add_multiple")


# allow first argument to be unnamed
f = function() {
  tinyplot(mpg ~ hp, type = "lm", data = mtcars)
  tinyplot_add(mpg ~ hp | factor(cyl), type = "p", pch = 16)
}
expect_snapshot_plot(f, label = "tinyplot_add_unnamed")

# type = "rug"
set.seed(48103)
f = function() {
  tinyplot(eruptions ~ waiting, data = faithful, type = "lm")
  tinyplot_add(type = "rug")
  tinyplot_add(type = type_rug(side = 2, jitter = TRUE, amount = 0.1))
}
expect_snapshot_plot(f, label = "tinyplot_add_rug")

# type = "rug" (adding to "density" should default to x variable)
f = function() {
  tinyplot(~eruptions, data = faithful, type = "density")
  tinyplot_add(type = "rug")
}
expect_snapshot_plot(f, label = "tinyplot_add_rug_density")


# type = "rug" (adding to "density" should default to x variable)
f = function() {
  tinyplot(~eruptions, data = faithful, type = "density")
  tinyplot_add(type = "rug")
}
expect_snapshot_plot(f, label = "tinyplot_add_rug_density")


# use tinyplot_add() inside a custom function with local variables
tinyplot_lollipop = function(x, y) {
  tinyplot(x, y, type = "h")
  tinyplot_add(type = "p", pch = 19)
  tinyplot_add(type = "hline")
}
f = function() {
  tinyplot_lollipop(1:5, sin(1:5))
}
expect_snapshot_plot(f, label = "tinyplot_lollipop")


# use tinyplot_add() after do.call(tinyplot)
f = function() {
  d = data.frame(x = 1:5, y = sin(1:5))
  do.call(tinyplot, list(y ~ x, data = d))
  do.call(tinyplot_add, list(type = "h"))
}
expect_snapshot_plot(f, label = "tinyplot_do_call")


# check that we are avoiding recursive margins for facets, by properly restoring
# the original state
f = function() {
  tinyplot(Sepal.Length ~ Petal.Length, facet = ~Species, data = iris)
  tinyplot_add(type = "lm")
  tinyplot(Sepal.Width ~ Sepal.Length, facet = ~Species, data = iris)
  tinyplot_add(type = "lm")
}
expect_snapshot_plot(f, label = "tinyplot_add_no_recursive_margins")


# jitter layer on top of violin (#559)
f = function() {
  set.seed(42)
  tinyplot(Sepal.Length ~ Species, data = iris, type = "violin")
  tinyplot_add(type = "jitter")
}
expect_snapshot_plot(f, label = "tinyplot_add_jitter_on_violin")

# jitter layer on top of grouped boxplot (#493)
f = function() {
  set.seed(42)
  tinyplot(len ~ dose | supp, data = ToothGrowth, type = "boxplot")
  tinyplot_add(type = "jitter")
}
expect_snapshot_plot(f, label = "tinyplot_add_jitter_on_grouped_boxplot")

# jitter layer on top of grouped violin (#493)
f = function() {
  set.seed(42)
  tinyplot(len ~ dose | supp, data = ToothGrowth, type = "violin")
  tinyplot_add(type = "jitter")
}
expect_snapshot_plot(f, label = "tinyplot_add_jitter_on_grouped_violin")

# subset NSE in tinyplot_add (#630)
f = function() {
  tinyplot(mpg ~ wt, data = mtcars)
  tinyplot_add(subset = cyl == 4, col = "red", pch = 16)
}
expect_snapshot_plot(f, label = "tinyplot_add_subset")

# Layer alignment follows the category each row belongs to, not the row's
# position, which is what the two layers disagreed on: the added rows were
# permuted rather than matched up by category. Both layers use the same type
# here, and the disagreement comes from the levels each data frame declares,
# so the test does not depend on how any given type orders its categories.
# The red points should sit directly above the black ones. (#679)
f = function() {
  d1 = data.frame(g = factor(c("a", "b", "c")), y = c(1, 2, 3))
  d2 = data.frame(
    g = factor(c("a", "b", "c"), levels = c("c", "b", "a")),
    y = c(1.5, 2.5, 3.5)
  )
  tinyplot(y ~ g, data = d1, type = "p", ylim = c(0.5, 4))
  tinyplot_add(y ~ g, data = d2, type = "p", col = "red", pch = 16)
}
expect_snapshot_plot(f, label = "tinyplot_add_layer_category_alignment")

# A base layer that coerces a numeric x to a factor itself (bars, violins, ...)
# leaves its categories named by the *labels*, while the added layer still
# carries the raw values. Those used to be plotted at their own coordinates,
# landing far outside a panel that spans the factor positions. (#691)
f = function() {
  tinyplot(demand ~ Time, data = BOD, type = "barplot")
  tinyplot_add(type = "text", pos = 3, xpd = NA)
}
expect_snapshot_plot(f, label = "tinyplot_add_numeric_x_barplot")

f = function() {
  tinyplot(len ~ dose, data = ToothGrowth, fill = 0.2, type = "violin")
  tinyplot_add(type = type_summary(median, type = "p"))
}
expect_snapshot_plot(f, label = "tinyplot_add_numeric_x_violin")

# Layers on faceted plots with a log axis. Selecting a facet panel re-sets
# par("usr"), which R follows by resetting the tick parameters as if the axis
# were linear; restoring those saved values for the layer used to fail. (#329)
f = function() {
  tinyplot(mpg ~ hp | factor(am), data = mtcars, facet = ~vs, log = "x")
  tinyplot_add(type = "lm")
}
expect_snapshot_plot(f, label = "tinyplot_add_facet_log")
