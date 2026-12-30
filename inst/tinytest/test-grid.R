source("helpers.R")
using("tinysnapshot")

set.seed(42)
dat = data.frame(
  y = cumsum(rnorm(120)),
  ds = seq(as.Date("2015-01-01"), as.Date("2024-12-01"), by = "month")
)

# Numeric axes

f = function() plt(wt ~ mpg, mtcars, grid = TRUE, main = "numeric: grid = TRUE")
expect_snapshot_plot(f, label = "grid_numeric_true")

f = function() plt(wt ~ mpg, mtcars, grid = "XY", main = "numeric: grid = \"XY\"")
expect_snapshot_plot(f, label = "grid_numeric_upper_xy")

f = function() plt(wt ~ mpg, mtcars, grid = "xy", main = "numeric: grid = \"xy\"")
expect_snapshot_plot(f, label = "grid_numeric_xy")

f = function() plt(wt ~ mpg, mtcars, grid = "x", main = "numeric: grid = \"x\"")
expect_snapshot_plot(f, label = "grid_numeric_x")

f = function() plt(wt ~ mpg, mtcars, grid = "Y", main = "numeric: grid = \"Y\"")
expect_snapshot_plot(f, label = "grid_numeric_Y")

f = function() plt(wt ~ mpg, mtcars, grid = FALSE, main = "numeric: grid = FALSE")
expect_snapshot_plot(f, label = "grid_numeric_false")

# Date axes

f = function() plt(y ~ ds, dat, grid = TRUE, main = "date: grid = TRUE")
expect_snapshot_plot(f, label = "grid_date_true")

f = function() plt(y ~ ds, dat, grid = "xy", main = "date: grid = \"xy\"")
expect_snapshot_plot(f, label = "grid_date_xy")

# Log axes

f = function() plt(1:100, log = "xy", grid = TRUE, main = "log: grid = TRUE")
expect_snapshot_plot(f, label = "grid_log_true")

f = function() plt(1:100, log = "xy", grid = "xy", main = "log: grid = \"xy\"")
expect_snapshot_plot(f, label = "grid_log_xy")

# Single axis on log

f = function() plt(1:100, log = "x", grid = "x", main = "log x: grid = \"x\"")
expect_snapshot_plot(f, label = "grid_logx_x")

# Faceted

f = function() {
  tinytheme("clean2", grid = "xy")
  plt(wt ~ mpg | factor(cyl), mtcars, main = "faceted: grid = \"xy\"")
  tinytheme()
}
expect_snapshot_plot(f, label = "grid_facet_xy")

# Via theme

f = function() {
  tinytheme("clean", grid = "xy")
  plt(wt ~ mpg, mtcars, main = "theme: grid = \"xy\"")
  tinytheme()
}
expect_snapshot_plot(f, label = "grid_theme_xy")

# grid = grid() with facets (issue #193)

f = function() {
  plt(
    Sepal.Length ~ Petal.Length | Sepal.Length, data = iris,
    facet = ~Species, pch = 19,
    grid = grid(),
    main = "grid = grid()"
  )
}
expect_snapshot_plot(f, label = "grid_func_facet")

# Input validation

expect_error(plt(wt ~ mpg, mtcars, grid = "zz"))
expect_error(plt(wt ~ mpg, mtcars, grid = "abc"))

# custom grid function: theme settings, facet index, and sides with an axis
f = function() {
  custom = function(col, lty, lwd, ifacet, sides) {
    abline(h = 20, col = col, lty = lty, lwd = lwd)
    usr = par("usr")
    text(usr[2], usr[4], paste0(ifacet, ": ", toString(sides)), adj = c(1.1, 1.5))
  }
  tinyplot(mpg ~ wt, data = mtcars, facet = ~gear, facet.args = list(ncol = 2),
           grid = custom, theme = "minimal")
}
expect_snapshot_plot(f, label = "grid_function_facets")

# base grid() as a function. (Same as TRUE, with the theme's settings)
f = function() tinyplot(mpg ~ wt, data = mtcars, grid = grid, theme = "clean")
expect_snapshot_plot(f, label = "grid_function_base")

# formula method: value stored in a variable
g = TRUE
f = function() tinyplot(mpg ~ wt, data = mtcars, grid = g)
expect_snapshot_plot(f, label = "grid_variable")

# ... or computed by a call
opts = list(grid = TRUE)
f = function() tinyplot(mpg ~ wt, data = mtcars, grid = opts$grid)
expect_snapshot_plot(f, label = "grid_variable")
expect_error(plt(mpg ~ wt, data = mtcars, grid = paste0("z", "z")), "grid")

# Call that returns a grid function. It must see the local variables (incl. ones
# with the same name as our internals, like `x`), and only gets the arguments that
# it names, i.e. no `col` for `colour`
f = function() {
  make_grid = function(h) function(colour = "red", ...) abline(h = h, col = colour)
  x = 20
  tinyplot(mpg ~ wt, data = mtcars, facet = ~am, grid = make_grid(x))
}
expect_snapshot_plot(f, label = "grid_function_local")

# free facets all have their own axes, even if the theme only has outer ones
sides_seen = list()
plt(
  mpg ~ wt, data = mtcars, facet = ~cyl, facet.args = list(free = TRUE),
  theme = "minimal",
  grid = function(ifacet, sides) sides_seen[[ifacet]] <<- sides
)
expect_equal(sides_seen, list(1:2, 1:2, 1:2))
