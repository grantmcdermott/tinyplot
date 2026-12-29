source("helpers.R")
using("tinysnapshot")

f = function() {
  tinyplot(x = -1:6, type = type_function(
    fun = dnorm, args = list(mean = 3),
    col = "pink", type = "p", pch = 3
  ))
}
expect_snapshot_plot(f, "function-01")

# `args` are not part of the x range that sets the y limits
f = function() {
  tinyplot(x = 10:20, type = type_function(
    fun = dgamma, args = list(shape = 2, rate = 0.5)
  ))
}
expect_snapshot_plot(f, "function_args_ylim")

tinyplot(x = 0:1, type = type_function(function(x, a) a * x, args = list(a = 100)))
expect_equal(par("usr")[3:4], c(-4, 104))

# ... and can be of any type
tinyplot(x = 0:4, type = type_function(function(x, f) f(x), args = list(f = sqrt)))
expect_equal(par("usr")[3:4], c(-0.08, 2.08))
