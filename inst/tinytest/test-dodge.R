source("helpers.R")
using("tinysnapshot")

# Test data
models = list(
    "Model A" = lm(mpg ~ wt + cyl, data = mtcars),
    "Model B" = lm(mpg ~ wt + hp + cyl, data = mtcars),
    "Model C" = lm(mpg ~ wt, data = mtcars)
)
results = lapply(names(models), function(m) {
    data.frame(
        model = m,
        term = names(coef(models[[m]])),
        estimate = coef(models[[m]]),
        setNames(data.frame(confint(models[[m]])), c("conf.low", "conf.high"))
    )
})
results = do.call(rbind, results)


#
## Basic examples

# Pointrange dodge with numeric value
fun = function() {
  tinyplot(estimate ~ term | model,
    ymin = conf.low, ymax = conf.high,
    data = results,
    type = "pointrange",
    dodge = 0.1,
    theme = "basic")
  # tinyplot_add(type = "pointrange")
}
expect_snapshot_plot(fun, label = "dodge_pointrange")

# As above, but flipped
fun = function() {
  tinyplot(estimate ~ term | model,
    ymin = conf.low, ymax = conf.high,
    data = results,
    type = "pointrange",
    dodge = 0.1,
    flip = TRUE,
    theme = "basic")
}
expect_snapshot_plot(fun, label = "dodge_pointrange_flip")

# Pointrange dodge with logical TRUE (automatic calculation)
fun = function() {
  tinyplot(estimate ~ term | model,
    ymin = conf.low, ymax = conf.high,
    data = results,
    type = "pointrange",
    dodge = TRUE,
    theme = "basic")
}
expect_snapshot_plot(fun, label = "dodge_pointrange_true")

# Pointrange dodge with logical FALSE (no dodging)
fun = function() {
  tinyplot(estimate ~ term | model,
    ymin = conf.low, ymax = conf.high,
    data = results,
    type = "pointrange",
    dodge = FALSE,
    theme = "basic")
}
expect_snapshot_plot(fun, label = "dodge_pointrange_false")


#
## Dodge + layering

fun = function() {
  tinyplot(estimate ~ term | model,
    ymin = conf.low, ymax = conf.high,
    data = results,
    type = "errorbar",
    dodge = 0.1,
    theme = "basic")
  tinyplot_add(type = "ribbon")
}
expect_snapshot_plot(fun, label = "dodge_errorbar_add_ribbon")


fun = function() {
  tinyplot(estimate ~ term | model,
    ymin = conf.low, ymax = conf.high,
    data = results,
    type = "errorbar",
    dodge = 0.1,
    theme = "basic")
  tinyplot_add(type = "l", lty = 2)
}
expect_snapshot_plot(fun, label = "dodge_errorbar_add_lines")

#
## Dodge + facets

# group "b" is missing at x = 2 in the second facet
d = expand.grid(x = 1:2, g = c("a", "b"), f = c("u", "v"))[-8, ]
d$y = seq_len(nrow(d))

fun = function() {
  tinyplot(y ~ x | g,
    facet = ~f,
    ymin = y - 1, ymax = y + 1,
    data = d,
    type = "pointrange",
    dodge = 0.1,
    theme = "basic")
}
expect_snapshot_plot(fun, label = "dodge_pointrange_facet")

# the groups are centred on their x position within each facet
got = list()
p = type_pointrange(dodge = 0.1)
p$draw = function(ix, ...) got[[length(got) + 1L]] <<- ix
tinyplot(y ~ x | g, facet = ~f, ymin = y - 1, ymax = y + 1, data = d, type = p)
expect_equal(got, list(c(0.95, 1.95), c(1.05, 2.05), c(0.95, 2), 1.05))

#
## Dodge by group, not by row

# neither the row order nor repeated observations matter
fun = function() {
  d = data.frame(
    x = rep(c("A", "B", "C"), 4),
    g = rep(c("g1", "g2"), each = 3, times = 2),
    y = c(3, 4, 5, 3.5, 4.5, 5.5, 4, 5, 6, 4.5, 5.5, 6.5)
  )
  d = d[c(4, 2, 9, 1, 5, 12, 7, 11, 3, 10, 8, 6), ]
  tinyplot(y ~ x | g, data = d, type = "p", dodge = 0.1, theme = "basic")
}
expect_snapshot_plot(fun, label = "dodge_points_by_group")

#
## Warning and errors

# Warning when dodge > 0.5
expect_warning(
  tinyplot(estimate ~ term | model,
    ymin = conf.low, ymax = conf.high,
    data = results,
    type = type_pointrange(dodge = 0.6),
    theme = "basic"),
  pattern = "exceeds 0.5"
)

# Error when dodge >= 1
expect_error(
  tinyplot(estimate ~ term | model,
    ymin = conf.low, ymax = conf.high,
    data = results,
    type = type_pointrange(dodge = 1)),
  pattern = "must be in the range"
)


