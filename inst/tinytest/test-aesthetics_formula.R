source("helpers.R")
using("tinysnapshot")

mt = transform(mtcars, cyl = factor(cyl), am = factor(am))

#
## several variables, one legend each -----
#

# no `|`: col defines the main grouping
f = function() plt(mpg ~ wt, data = mt, col = ~cyl, pch = ~am)
expect_snapshot_plot(f, label = "aes_col_pch")

# ... and is thus the same as using `|`
f = function() plt(mpg ~ wt | cyl, data = mt, pch = ~am)
expect_snapshot_plot(f, label = "aes_col_pch")

# three legends at the bottom, incl. bubbles and a custom title
f = function() plt(
  mpg ~ wt | cyl, data = mt, pch = ~am, cex = ~hp,
  legend = list("bottom!", title = "Cylinders")
)
expect_snapshot_plot(f, label = "aes_three_bottom")

# fill alone (both spellings), here on top of a type's own default
f = function() plt(~ mpg, data = mt, type = "density", fill = ~cyl)
expect_snapshot_plot(f, label = "aes_fill_density")
f = function() plt(~ mpg, data = mt, type = "density", bg = ~cyl)
expect_snapshot_plot(f, label = "aes_fill_density")

# facets and themes
f = function() plt(
  mpg ~ wt | cyl, data = mt, pch = ~am, facet = ~vs, theme = "clean"
)
expect_snapshot_plot(f, label = "aes_facet_theme")

#
## grouping and colour by different variables (#41) -----
#

f = function() plt(
  weight ~ Time | Chick, data = ChickWeight, type = "l", col = ~Diet
)
expect_snapshot_plot(f, label = "aes_group_vs_col")

# gradient within discrete groups
f = function() plt(
  Temp ~ Day, data = airquality, type = "o", col = ~Temp, lty = ~Month
)
expect_snapshot_plot(f, label = "aes_gradient_lines")

# transparent fill keeps the `|` groups if `col` is fixed
f = function() plt(
  mpg ~ wt | cyl, data = mt, col = "black", fill = 0.3, pch = 21, cex = 2,
  lwd = ~am
)
expect_snapshot_plot(f, label = "aes_fill_lwd")

# a theme's symbols are used as is, and keep their fill in the legend
f = function() plt(
  mpg ~ wt | cyl, data = mt, pch = ~am, fill = 0.4, cex = 2,
  theme = list("minimal", pch = c(21, 0))
)
expect_snapshot_plot(f, label = "aes_theme_pch_fill")

# ... and are recycled over the groups, unlike an explicit `pch`
f = function() plt(mpg ~ wt | cyl, data = mt, theme = list("minimal", pch = c(16, 1)))
expect_snapshot_plot(f, label = "aes_theme_pch_recycle")
expect_error(plt(mpg ~ wt | cyl, data = mt, pch = c(16, 1)), "length 1 or 3")

# ... but don't turn a gradient into discrete groups
f = function() plt(
  mpg ~ wt | hp, data = mt, cex = ~am, fill = 0.4,
  theme = list("minimal", pch = c(21, 24))
)
expect_snapshot_plot(f, label = "aes_theme_pch_gradient")

# neutral legend symbols use the theme's foreground
f = function() plt(
  mpg ~ wt | cyl, data = mt, pch = ~am, cex = ~hp, fill = 0.4,
  theme = list("dark", pch = c(21, 24))
)
expect_snapshot_plot(f, label = "aes_theme_dark_legend")

#
## layers -----
#

# lm doesn't draw pch, so one fit per cyl
f = function() {
  plt(mpg ~ wt | cyl, data = mt, pch = ~am)
  plt_add(type = "lm")
}
expect_snapshot_plot(f, label = "aes_add_lm")

# jittered points stay on their boxes, despite different groupings
f = function() {
  plt(mpg ~ cyl | am, data = mt, type = "boxplot", lty = ~vs)
  set.seed(1)
  plt_add(type = "jitter")
}
expect_snapshot_plot(f, label = "aes_add_jitter_coarser")
f = function() {
  plt(mpg ~ cyl | am, data = mt, type = "boxplot")
  set.seed(1)
  plt_add(type = "jitter", pch = ~vs)
}
expect_snapshot_plot(f, label = "aes_add_jitter_finer")

# likewise, boxplots don't draw lwd, so nothing to split
f = function() plt(mpg ~ cyl | am, data = mt, type = "boxplot")
expect_snapshot_plot(f, label = "aes_not_drawn")
f = function() plt(mpg ~ cyl | am, data = mt, type = "boxplot", lwd = ~vs)
expect_snapshot_plot(f, label = "aes_not_drawn")

# custom types: only the aesthetics that the draw function names are mapped
type_plus = function() {
  out = list(
    draw = function(ix, iy, icol, icex, ...) {
      points(ix, iy, col = icol, cex = icex, pch = 3)
    },
    data = function(settings, ...) settings$legend_args[["pch"]] = 3,
    name = "plus"
  )
  class(out) = "tinyplot_type"
  out
}
f = function() plt(
  mpg ~ wt | cyl, data = mt, type = type_plus(), cex = ~am, lwd = ~vs
)
expect_snapshot_plot(f, label = "aes_custom_type")

#
## equivalence with the simpler forms -----
#

f = function() plt(mpg ~ wt | cyl, data = mt, pch = "by")
expect_snapshot_plot(f, label = "aes_same_var")
f = function() plt(mpg ~ wt, data = mt, col = ~cyl, pch = ~cyl)
expect_snapshot_plot(f, label = "aes_same_var")

hp = mt[["hp"]] # same legend title for the vector form
f = function() plt(mpg ~ wt | cyl, data = mt, cex = hp)
expect_snapshot_plot(f, label = "aes_bubble")
f = function() plt(mpg ~ wt | cyl, data = mt, cex = ~hp)
expect_snapshot_plot(f, label = "aes_bubble")

# default method, with `data`
f = function() tinyplot(
  mt[["wt"]], mt[["mpg"]], by = mt[["cyl"]], data = mt, cex = ~hp,
  xlab = "wt", ylab = "mpg", legend = list(title = "cyl")
)
expect_snapshot_plot(f, label = "aes_bubble")

# a single observation is not a bubble plot
f = function() plt(y ~ x, data = data.frame(x = 1, y = 1), cex = 10)
expect_snapshot_plot(f, label = "aes_single_obs")

# dates are treated as they are for `|`
dt = transform(mt, date = as.Date("2026-01-01") + gear)
f = function() plt(mpg ~ wt | date, data = dt)
expect_snapshot_plot(f, label = "aes_date")
f = function() plt(mpg ~ wt, data = dt, col = ~date)
expect_snapshot_plot(f, label = "aes_date")

#
## legend titles -----
#

f = function() plt(
  mpg ~ wt | cyl, data = mt, pch = ~am, cex = ~hp,
  legend = list(title = c(cex = "Horsepower", by = "Cylinders"))
)
expect_snapshot_plot(f, label = "aes_titles")

# grouping plus bubbles, i.e. without any other mapped variable
f = function() plt(
  mpg ~ wt | cyl, data = mt, cex = ~hp,
  legend = list("bottom!", title = list(by = quote(N[cyl]), cex = FALSE))
)
expect_snapshot_plot(f, label = "aes_titles_bubble")

# a title named for bubbles must not replace the grouping legend's title
aq = transform(
  airquality,
  Month = factor(Month, labels = month.abb[unique(Month)])
)
f = function() plt(
  Temp ~ Day | Month, data = aq, cex = ~Wind,
  legend = list(title = c(cex = "Wind (mph)"))
)
expect_snapshot_plot(f, label = "aes_titles_bubble_cex_only")

expect_error(
  plt(mpg ~ wt | cyl, data = mt, legend = list(title = c(by = "a", foo = "b"))),
  "must be named by aesthetic"
)

# a numeric fill alone is a gradient without any groups, but still has a legend.
# Missing values are left unfilled
f = function() plt(
  Temp ~ Day, data = airquality, fill = ~Ozone, pch = 21, cex = 1.5,
  na.action = na.pass
)
expect_snapshot_plot(f, label = "aes_fill_gradient_na")

# missing values in the main (numeric) grouping variable
f = function() plt(Temp ~ Day | Ozone, data = airquality, na.action = na.pass)
expect_snapshot_plot(f, label = "aes_by_gradient_na")

# a constant gets the middle of the gradient
f = function() plt(mpg ~ wt | z, data = transform(mtcars, z = 3.7), pch = 19)
expect_snapshot_plot(f, label = "aes_by_gradient_constant")

# entirely missing gradients draw silently and do not create empty legends
all_na = transform(mtcars, z = NA_real_)
expect_silent(plt(mpg ~ wt | z, data = all_na, na.action = na.pass))
expect_silent(plt(
  mpg ~ wt | z, data = all_na,
  legend = "right!", na.action = na.pass
))
expect_silent(plt(
  mpg ~ wt, data = all_na,
  fill = ~z, pch = 21, na.action = na.pass
))
expect_silent(plt(
  mpg ~ wt | factor(cyl), data = all_na,
  fill = ~z, pch = 21, na.action = na.pass
))

# an empty colour gradient must not suppress a valid bubble-size legend
all_na[["s"]] = abs(all_na[["wt"]])
tinyplot:::set_environment_variable(.last_legend_env = NULL)
expect_silent(plt(
  mpg ~ wt | z, data = all_na, cex = ~s, na.action = na.pass
))
legend_env = tinyplot:::get_environment_variable(".last_legend_env")
expect_true(is.environment(legend_env))
expect_equal(legend_env[["args"]][["title"]], "s")

#
## errors and warnings -----
#

expect_error(plt(mpg ~ wt, data = mt, pch = c(1, 16) ~ am), "one-sided")
expect_error(plt(mpg ~ wt, data = mt, alpha = ~am), "alpha")
expect_error(plt(mpg ~ wt, data = mt, pch = ~1), "must contain a variable")
expect_error(
  plt(cyl ~ gear | hp, data = mt, type = "tile", lwd = ~am),
  "single grouping variable"
)
expect_warning(
  plt(mpg ~ wt | cyl, data = mt, type = "lm", col = ~hp),
  "not supported"
)
expect_warning(
  plt(Temp ~ Day, data = airquality, type = "area", fill = ~Month),
  "not supported"
)
