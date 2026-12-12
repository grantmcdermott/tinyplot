source("helpers.R")
using("tinysnapshot")

aq = airquality
aq$Month = as.factor(aq$Month)

op = par(no.readonly = TRUE)

# logical legend example

f = function() tinyplot(Temp ~ Day | Month, data = aq, legend = FALSE)
expect_snapshot_plot(f, label = "legend_false")

f = function() tinyplot(Temp ~ Day | Month, data = aq, legend = TRUE)
expect_snapshot_plot(f, label = "legend_true")

# position keyword examples 

f = function() with(aq, tinyplot(x = Day, y = Temp, by = Month, legend = "bottom!"))
expect_snapshot_plot(f, label = "legend_keyword_default")

f = function() tinyplot(Temp ~ Day | Month, data = aq, legend = "bottom!")
expect_snapshot_plot(f, label = "legend_keyword_formula")

# test other outer keywords

f = function() tinyplot(Temp ~ Day | Month, data = aq, legend = "left!")
expect_snapshot_plot(f, label = "legend_keyword_outerleft")
f = function() tinyplot(Temp ~ Day | Month, data = aq, legend = "bottom!")
expect_snapshot_plot(f, label = "legend_keyword_outerbottom")
f = function() tinyplot(Temp ~ Day | Month, data = aq, legend = "top!")
expect_snapshot_plot(f, label = "legend_keyword_outertop")
f = function() tinyplot(Temp ~ Day | Month, data = aq, legend = "topright!")
expect_snapshot_plot(f, label = "legend_keyword_outertopright")
f = function() tinyplot(Temp ~ Day | Month, data = aq, legend = "bottomleft!")
expect_snapshot_plot(f, label = "legend_keyword_outerbottomleft")

# Horizontal and/or multicolumn legend spacing

aq$Month2 = factor(month.name[aq$Month], levels = month.name[5:9])
f = function() tinyplot(Temp ~ Day | Month2, data = aq, legend = "bottom!")
expect_snapshot_plot(f, label = "legend_spacing_horiz_label_bottom")

f = function() tinyplot(
  weight ~ Time | Chick,
  data = ChickWeight,
  type = "ribbon", # not necessary for plot but helps to check some internal logic
  legend = list("right!", ncol = 3)
)
expect_snapshot_plot(f, label = "legend_spacing_ncol_right")

f = function() tinyplot(
  weight ~ Time | Chick,
  data = ChickWeight,
  type = "l",
  legend = list("bottom!", ncol = 5)
)
expect_snapshot_plot(f, label = "legend_spacing_ncol_bottom")

# Long legend titles

f = function() tinyplot(
  Temp ~ Day | Month, data = aq, main = "Long title",
  legend = list("right!", title = "What month of the year is it?", bty = "o")
)
expect_snapshot_plot(f, label = "legend_long_right")

f = function() tinyplot(
  Temp ~ Day | Month, data = aq, main = "Multiline title",
  legend = list("left!", title = "What month of the year is it?", bty = "o")
)
expect_snapshot_plot(f, label = "legend_long_left")

# multi-line legend titles

f = function() tinyplot(
  Temp ~ Day | Month, data = aq, main = "Multiline title",
  legend = list("top!", title = "Month\nof\nthe\nyear", bty = "o")
)
expect_snapshot_plot(f, label = "legend_multiline_top")

f = function() tinyplot(
  Temp ~ Day | Month, data = aq, main = "Multiline title",
  legend = list("bottom!", title = "Month\nof\nthe\nyear", bty = "o")
)
expect_snapshot_plot(f, label = "legend_multiline_bottom")

# legend function examples

f = function() with(
  aq,
  tinyplot(
    x = Day, y = Temp, by = Month,
    legend = legend("bottom!", title = "Month of the year", bty = "o")
  )
)
expect_snapshot_plot(f, label = "legend_default_legend")

if ((getRversion() <= "4.3.1")) {
  f = function() with(
    aq,
    tinyplot(
      x = density(Temp), by = Month,
      legend = legend("bottom!", title = "Month of the year", bty = "o")
    )
  )
  expect_snapshot_plot(f, label = "legend_density_legend")
}

f = function() tinyplot(
  Temp ~ Day | Month, data = aq,
  legend = legend("bottom!", title = "Month of the year", bty = "o")
)
expect_snapshot_plot(f, label = "legend_formula_legend")

f = function() tinyplot(
  Temp ~ Day | Month, data = aq,
  legend = legend(title = NULL)
)
expect_snapshot_plot(f, label = "legend_title_null")

# title = FALSE should suppress the title, just like title = NULL (#652)
f = function() tinyplot(
  Temp ~ Day | Month, data = aq,
  legend = list(title = FALSE)
)
expect_snapshot_plot(f, label = "legend_title_null")

f = function() tinyplot(
  Temp ~ Day | Month, data = aq,
  legend = legend(legend = month.abb[5:9])
)
expect_snapshot_plot(f, label = "legend_user_labs")

f = function() tinyplot(
  Temp ~ Day | Month, data = aq,
  legend = legend(legend = month.abb[5:10])
)
# the mismatch warning is only emitted when the plot is actually drawn
if (snapshots_run) {
  expect_warning(expect_snapshot_plot(f, label = "legend_user_labs_override"))
}


# override default legend margins with tpar("lmar")

f = function() {
  olmar = tpar("lmar")
  tpar(lmar = c(1.5, 0.5))
  tinyplot(Temp ~ Day | Month, data = aq, legend = list("right!", bty = "o"))
  box("figure", lty = 2, col = "blue")
  tpar(lmar = olmar)
}
expect_snapshot_plot(f, label = "legend_lmar_right")
f = function() {
  olmar = tpar("lmar")
  tpar(lmar = c(1.5, 0.5))
  tinyplot(Temp ~ Day | Month, data = aq, legend = list("left!", bty = "o"))
  box("figure", lty = 2, col = "blue")
  tpar(lmar = olmar)
}
expect_snapshot_plot(f, label = "legend_lmar_left")
f = function() {
  olmar = tpar("lmar")
  tpar(lmar = c(1.5, 0.5))
  tinyplot(Temp ~ Day | Month, data = aq, legend = list("bottom!", bty = "o"))
  box("figure", lty = 2, col = "blue")
  tpar(lmar = olmar)
}
expect_snapshot_plot(f, label = "legend_lmar_bottom")
f = function() {
  olmar = tpar("lmar")
  tpar(lmar = c(1.5, 0.5))
  tinyplot(Temp ~ Day | Month, data = aq, legend = list("top!", bty = "o"))
  box("figure", lty = 2, col = "blue")
  tpar(lmar = olmar)
}
expect_snapshot_plot(f, label = "legend_lmar_top")


# ljust parameter

d = iris
d$SpeciesVeryLongName = d$Species

f = function() tinyplot(
  Sepal.Length ~ Petal.Length | SpeciesVeryLongName, data = d,
  legend = list("right!", bty = "o")
)
expect_snapshot_plot(f, label = "legend_ljust_left_long")

f = function() tinyplot(
  Sepal.Length ~ Petal.Length | Species, data = d,
  legend = list("right!", bty = "o")
)
expect_snapshot_plot(f, label = "legend_ljust_left_short")

f = function() tinyplot(
  Sepal.Length ~ Petal.Length | SpeciesVeryLongName, data = d,
  legend = list("right!", bty = "o", ljust = "center")
)
expect_snapshot_plot(f, label = "legend_ljust_center_long")

f = function() tinyplot(
  Sepal.Length ~ Petal.Length | Species, data = d,
  legend = list("right!", bty = "o", ljust = "c")
)
expect_snapshot_plot(f, label = "legend_ljust_center_short")

f = function() {
  tpar(ljust = "center")
  tinyplot(
    Sepal.Length ~ Petal.Length | SpeciesVeryLongName, data = d,
    legend = list("right!", bty = "o")
  )
  tpar(ljust = "left")
}
expect_snapshot_plot(f, label = "legend_ljust_tpar_center")

f = function() tinyplot(
  Sepal.Length ~ Petal.Length | SpeciesVeryLongName, data = d,
  cex = d$Petal.Width, legend = list("right!", bty = "o")
)
expect_snapshot_plot(f, label = "legend_ljust_dual_left")

f = function() tinyplot(
  Sepal.Length ~ Petal.Length | SpeciesVeryLongName, data = d,
  cex = d$Petal.Width, legend = list("right!", bty = "o", ljust = "c")
)
expect_snapshot_plot(f, label = "legend_ljust_dual_center")

rm(d)

#
## align (#663) and stacked legends (#472) -----
#

# "bottom!" legend left-aligned with the facet panels
f = function() tinyplot(
  Sepal.Length ~ Petal.Length | Species, data = iris, facet = ~Species,
  legend = list("bottom!", align = "left")
)
expect_snapshot_plot(f, label = "legend_align_facet_bottom_left")

# three legends sharing one margin: stacked on the side, side by side below
f = function() {
  l1 = list(lgnd_labs = c("a", "b", "c"), legend_args = list(title = "Colours"),
            pch = 16, col = 2:4, type = "p")
  l2 = list(lgnd_labs = c("small", "large"), legend_args = list(title = "Size"),
            pch = 1, cex = c(1, 2), type = "p")
  l3 = list(lgnd_labs = c("x", "y"), legend_args = list(title = "Shape"),
            pch = c(0, 2), type = "p")
  op = par(mfrow = c(1, 2))
  on.exit(par(op))
  tinyplot:::draw_multi_legend(list(l1, l2, l3), position = "right!")
  box("plot")
  tinyplot:::draw_multi_legend(list(l1, l2, l3), position = "bottom!")
  box("plot")
}
expect_snapshot_plot(f, label = "legend_multi_three")


# reset par
par(op)


# custom legend for new tinyplot.foo s3 method
f = function() {
  foo = data.frame(x = 1:2, y = 1:2, grp = c("A", "B"))
  class(foo) = c("foo", "data.frame")
  tinyplot.foo = function(x, ...) {
    legend = list(title = 'New Title')
    plt(y ~ x | grp, data = x, legend = legend, ...)
  }
  plt(foo) 
}
expect_snapshot_plot(f, label = "legend_custom_s3")


# top! + dynmar: title above legend, legend above plot

f = function() {
  tinyplot(
    Sepal.Length ~ Petal.Length | Species, data = iris,
    main = "Hello", legend = list("top!", bty = "o"), theme = "dynamic"
  )
  box("outer", lty = 2)
}
expect_snapshot_plot(f, label = "legend_top_dynmar_title")

f = function() {
  tinyplot(
    Sepal.Length ~ Petal.Length | Species, data = iris,
    legend = list("top!", bty = "o"), theme = "dynamic"
  )
  box("outer", lty = 2)
}
expect_snapshot_plot(f, label = "legend_top_dynmar_notitle")

f = function() {
  tinyplot(
    Sepal.Length ~ Petal.Length | Species, data = iris,
    main = "Hello", sub = "Subtitle", legend = list("top!", bty = "o"),
    theme = "dynamic"
  )
  box("outer", lty = 2)
}
expect_snapshot_plot(f, label = "legend_top_dynmar_title_sub")

# top! + dynmar: margin reset between successive plots
f = function() {
  tinyplot(Sepal.Length ~ Petal.Length | Species, data = iris,
           legend = list("right!", bty = "o"), theme = "dynamic")
  tinyplot(Sepal.Length ~ Petal.Length | Species, data = iris,
           main = "Hello", legend = list("top!", bty = "o"), theme = "dynamic")
  box("outer", lty = 2)
}
expect_snapshot_plot(f, label = "legend_top_dynmar_after_right")

f = function() {
  tinyplot(Sepal.Length ~ Petal.Length | Species, data = iris,
           main = "Hello", legend = list("top!", bty = "o"), theme = "dynamic")
  tinyplot(Sepal.Length ~ Petal.Length | Species, data = iris,
           legend = list("right!", bty = "o"), theme = "dynamic")
  box("outer", lty = 2)
}
expect_snapshot_plot(f, label = "legend_right_dynmar_after_top")

# The "continuous legend not supported" warning still fires for a continuous
# `by` on an unsupported type ...
expect_warning(
  plt(mpg ~ wt | cyl, mtcars, type = "b"),
  "Continuous"
)
# ... but not when the legend is suppressed (#656): the internal reversion to
# discrete grouping still happens, so only the (moot) warning is skipped.
expect_silent(
  plt(mpg ~ wt | cyl, mtcars, type = "b", legend = FALSE)
)

# A labeller listed first in the legend list (rather than a position) must not
# break the check for a "top!" legend in draw_title()
f = function() {
  plt(mpg ~ wt | factor(cyl), mtcars,
      legend = list(labeller = c("4" = "four", "6" = "six", "8" = "eight")))
}
expect_snapshot_plot(f, label = "legend_labeller_first_dict")
# under a dynamic theme, align to the plot that tinyplot()'s margins leave,
# not the region the theme's margins gave at the legend's plot.new()
f = function() tinyplot(
  Sepal.Length ~ Petal.Length | Species, data = iris,
  legend = list("bottom!", align = "left"), main = "Aligned under a dynamic theme",
  theme = "clean"
)
expect_snapshot_plot(f, label = "legend_align_dynmar")

# a theme can set the default alignment via tpar(adj.legend)
f = function() {
  tinytheme("web", adj.legend = 0)
  on.exit(tinytheme())
  tinyplot(
    Sepal.Length ~ Petal.Length | Species, data = iris, cex = iris$Petal.Width,
    legend = "bottom!", main = "Themed: adj.legend = 0"
  )
}
expect_snapshot_plot(f, label = "legend_adj_legend_theme")

# under a dynamic theme, end legends that fit the theme's plot region but not
# the (narrower) plot that tinyplot()'s margins leave go one row each
f = function() tinyplot(
  Sepal.Length ~ Petal.Length | Species, data = iris, cex = iris$Petal.Width,
  legend = "bottom!", theme = "clean"
)
expect_snapshot_plot(f, label = "legend_rows_dynmar", width = 7, height = 5)

# an aligned corner gradient is shifted from the centred swatch, not from its
# corner (which would move it twice)
f = function() tinyplot(
  Sepal.Length ~ Petal.Length | Sepal.Width, data = iris,
  legend = list("topright!", align = "top")
)
expect_snapshot_plot(f, label = "legend_align_gradient_corner")
