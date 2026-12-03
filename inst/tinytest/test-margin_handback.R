source("helpers.R")

# Margin hand-back: a tinyplot leaves its margins (incl. an outer legend's
# space) in place for additions, and the next plot gets the caller's back. See
# context/window-layout.md. No snapshots: every check is a par() value.

# Start each case on a fresh device with no pending hand-back left over from
# an earlier one (device numbers are reused).
fresh_device = function(width = 7, height = 7) {
  tinyplot:::set_environment_variable(.mar_pending = NULL)
  pdf(NULL, width = width, height = height)
  dev.control(displaylist = "enable")
  par("mar")
}

pending = function() {
  p = tinyplot:::get_environment_variable(".mar_pending")
  !is.null(p[[as.character(dev.cur())]])
}

iris_plot = function(...) {
  tinyplot(Petal.Width ~ Sepal.Width | Species, data = iris, ...)
}

# The plot region base R derives from `mar` on the current device
plt_for_mar = function(mar) {
  op = par(mar = mar)
  on.exit(par(op))
  par("plt")
}


#
## Display-list replays -----

# A replay re-runs the legend's own (internal) plot.new(), which must not use
# up the hand-back: after it, the next plot still starts from the caller's
# margins and plot region.
for (theme in list(NULL, "clean")) {
  original = fresh_device()
  iris_plot(legend = "right!", theme = theme)
  replayPlot(recordPlot())
  expect_true(pending(), info = paste("replay keeps reset:", theme))
  plot(1:10)
  expect_equal(par("mar"), original, info = paste("replay mar:", theme))
  expect_equal(par("plt"), plt_for_mar(original),
               info = paste("replay plt:", theme))
  dev.off()
}

# Resize: replay onto a wider device that reuses the same device number, which
# is what a window resize looks like to the pending reset. The legend is
# re-measured, so the sentinels must be refreshed at the end of the replay.
for (theme in list(NULL, "clean")) {
  original = fresh_device()
  iris_plot(legend = "right!", theme = theme)
  rec = recordPlot()
  key = dev.cur()
  dev.off()
  fresh_wide = function() {
    pdf(NULL, width = 11.58, height = 7)
    dev.control(displaylist = "enable")
  }
  fresh_wide()
  expect_identical(dev.cur(), key)
  replayPlot(rec)
  replayed_plt = par("plt")
  expect_true(pending(), info = paste("resize keeps reset:", theme))
  plot(1:10)
  expect_equal(par("mar"), original, info = paste("resize mar:", theme))
  expect_equal(par("plt"), plt_for_mar(original),
               info = paste("resize plt:", theme))
  dev.off()

  # ... and the replayed plot itself ends in the region a fresh draw at the
  # new size uses, so that additions after a resize still line up
  fresh_wide()
  iris_plot(legend = "right!", theme = theme)
  expect_equal(replayed_plt, par("plt"),
               info = paste("resize region:", theme))
  dev.off()
}


#
## Explicit plot regions -----

# par(plt = ...) or par(pin = ...) after a plot is the user's, and survives
# the hand-back at the next plot.new()
fresh_device()
iris_plot(legend = "right!")
user_plt = c(0.2, 0.8, 0.2, 0.8)
par(plt = user_plt)
plot(1:10)
expect_equal(par("plt"), user_plt)
dev.off()

fresh_device()
iris_plot(legend = "right!")
par(pin = c(3, 3))
plot(1:10)
expect_equal(par("pin"), c(3, 3))
dev.off()

# ... but `mar` is still handed back, or the next tinyplot() would start from
# the legend's margins and add its space again
fresh_device()
tops = numeric()
for (i in 1:3) {
  iris_plot(legend = "top!")
  tops = c(tops, par("mar")[3])
  par(plt = user_plt)
}
expect_equal(tops, rep(tops[1], 3))
dev.off()

# ... also when set after moving to another cell, and for pin
arrangements = list(
  mfrow = function() par(mfrow = c(2, 2)),
  layout = function() layout(matrix(1:2, nrow = 1)),
  fig = function() par(fig = c(0.1, 0.9, 0.1, 0.9))
)
for (nm in names(arrangements)) {
  fresh_device()
  iris_plot(legend = "right!")
  arrangements[[nm]]()
  par(plt = user_plt)
  plot(1:10)
  expect_equal(par("plt"), user_plt, info = paste("explicit plt after", nm))
  dev.off()
}
fresh_device()
iris_plot(legend = "right!")
par(mfrow = c(2, 2))
par(pin = c(2, 2))
plot(1:10)
expect_equal(par("pin"), c(2, 2))
dev.off()

# Under an ephemeral theme our own region is explicit too. It must not be
# mistaken for the user's, with or without a new arrangement in between ...
for (nm in c("none", "mfrow")) {
  original = fresh_device()
  iris_plot(legend = "right!", theme = "clean")
  if (nm == "mfrow") par(mfrow = c(2, 2))
  plot(1:10)
  expect_equal(par("mar"), original, info = paste("themed mar:", nm))
  expect_equal(par("plt"), plt_for_mar(original),
               info = paste("themed region not handed on:", nm))
  dev.off()
}
# ... while a region the user sets after it is kept
fresh_device()
iris_plot(legend = "right!", theme = "clean")
par(plt = user_plt)
plot(1:10)
expect_equal(par("plt"), user_plt)
dev.off()

# An explicit mar after a plot wins outright
fresh_device()
iris_plot(legend = "right!")
par(mar = c(2, 2, 2, 2))
plot(1:10)
expect_equal(par("mar"), c(2, 2, 2, 2))
dev.off()


#
## Arrangements -----

# Moving to a new arrangement after a plot moves plt but not mar; the next
# plot still gets the caller's margins, in the right cell
original = fresh_device()
iris_plot(legend = "right!")
par(mfrow = c(2, 2))
plot(1:10)
expect_equal(par("mar"), original)
expect_equal(par("mfg"), c(1L, 1L, 2L, 2L))
dev.off()

original = fresh_device()
iris_plot(legend = "right!")
layout(matrix(1:2, nrow = 1))
plot(1:10)
expect_equal(par("mar"), original)
dev.off()


#
## Recorded plots -----

# Printing a recorded plot after another plot: print() resets the theme's
# par after the replay, and the next plot still gets the caller's margins
for (theme in list(NULL, "clean")) {
  original = fresh_device()
  rec = iris_plot(legend = "right!", theme = theme, record = TRUE)
  tinyplot(mpg ~ wt | factor(cyl), data = mtcars, legend = "right!")
  print(rec)
  plot(1:10)
  expect_equal(par("mar"), original, info = paste("print mar:", theme))
  expect_equal(par("plt"), plt_for_mar(original),
               info = paste("print plt:", theme))
  dev.off()
}


#
## restore.par = TRUE -----

# Restores the plot region immediately and arms no deferred hand-back, with
# or without an ephemeral theme
for (theme in list(NULL, "clean")) {
  fresh_device()
  before = par("plt")
  iris_plot(legend = "right!", theme = theme, restore.par = TRUE)
  expect_equal(par("plt"), before, info = paste("restore.par plt:", theme))
  expect_false(pending(), info = paste("restore.par no reset:", theme))
  dev.off()
}

# ... including an explicit region set before the call. Faceted plots also
# restore par on exit, so they put it back too, and it survives the next plot.
for (theme in list(NULL, "clean")) {
  fresh_device()
  par(plt = user_plt)
  iris_plot(legend = "right!", theme = theme, restore.par = TRUE)
  expect_equal(par("plt"), user_plt,
               info = paste("restore.par explicit plt:", theme))
  dev.off()

  fresh_device()
  par(plt = user_plt)
  iris_plot(facet = "by", theme = theme)
  expect_equal(par("plt"), user_plt, info = paste("facet explicit plt:", theme))
  plot(1:10)
  expect_equal(par("plt"), user_plt,
               info = paste("facet explicit plt, next plot:", theme))
  dev.off()
}


#
## Hook registration -----

# A hand-back hook left over from an earlier load of the namespace (it reads
# that namespace's state, so would do nothing) is replaced by the current one
is_ours = function(h) isTRUE(attr(h, "tinyplot_mar"))
stale = structure(function() NULL, tinyplot_mar = TRUE)
setHook("before.plot.new", stale, "prepend")
fresh_device()
iris_plot(legend = "right!")
hks = Filter(is_ours, getHook("before.plot.new"))
expect_equal(length(hks), 1L)
expect_identical(hks[[1]], tinyplot:::mar_reset_hook)
dev.off()

# The legend swaps the hook list around its internal plot.new(). If that
# fails, the list is still put back: hand-back hook in, temporary hooks out.
pdf(NULL, width = 4, height = 4)
iris_plot(legend = "right!")
lenv = tinyplot:::get_environment_variable(".last_legend_env")
lenv[["omar_base"]] = c(20, 20, 20, 20)  # figure margins too large
hooks_before = getHook("before.plot.new")
expect_error(tinyplot:::tinylegend(lenv))
expect_identical(getHook("before.plot.new"), hooks_before)
dev.off()

