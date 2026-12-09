source("helpers.R")
using("tinysnapshot")

# Unlike the other test files, this one manages devices explicitly: whether a
# device records is exactly what `record` depends on, so it is the fixture
# rather than incidental setup. pdf(NULL) is a sink that draws nowhere and
# writes no file, and like all file devices it starts with its display list
# inhibited -- which is what makes it useful for both cases below.
recording_device = function() {
  pdf(NULL)
  dev.control(displaylist = "enable") # as interactive devices do by default
}
nonrecording_device = function() {
  pdf(NULL) # as file-based devices are by default
}


# `record` is opt-in: the default return value is NULL, as before.
recording_device()
expect_null(tinyplot(Sepal.Length ~ Petal.Length | Species, data = iris))

# record = TRUE returns a replayable object with a non-empty display list.
# It is wrapped in our own class, but still inherits from "recordedplot" so
# that replayPlot() and friends keep working on it.
p = tinyplot(Sepal.Length ~ Petal.Length | Species, data = iris, record = TRUE)
expect_inherits(p, "recordedtinyplot")
expect_inherits(p, "recordedplot")
expect_true(length(p[[1]]) > 0L)
expect_silent(replayPlot(p))

# the wrapper carries the plot context, and str() reports it compactly rather
# than dumping the display list
expect_true(is.list(attr(p, "tinyplot_state")))
expect_inherits(attr(p, "tinyplot_state")[[".last_call"]], "call")
expect_true(length(capture.output(str(p))) < 10L)

# tpar() sets the default, and an explicit argument takes precedence over it
tpar(record = TRUE)
expect_inherits(tinyplot(Sepal.Length ~ Petal.Length, data = iris), "recordedplot")
expect_null(tinyplot(Sepal.Length ~ Petal.Length, data = iris, record = FALSE))
tpar(record = NULL)
expect_null(tinyplot(Sepal.Length ~ Petal.Length, data = iris))

# A theme switch must not clear tpar(record), including the ephemeral themes
# that tinyplot(theme=) applies and then undoes around a single plot.
tpar(record = TRUE)
tinytheme("clean")
expect_true(tpar("record"))
tinytheme()
expect_true(tpar("record"))
expect_inherits(
  tinyplot(Sepal.Length ~ Petal.Length, data = iris, theme = "clean"),
  "recordedtinyplot"
)
expect_true(tpar("record"))
tinyplot(Sepal.Length ~ Petal.Length, data = iris, theme = "default")
expect_true(tpar("record"))
tpar(record = NULL)
dev.off()

# A non-recording device yields an empty plot; warn rather than hand back
# something that silently replays blank.
nonrecording_device()
expect_warning(
  tinyplot(Sepal.Length ~ Petal.Length, data = iris, record = TRUE),
  pattern = "not recording"
)
dev.off()

# tinyplot enables the display list on devices it opens itself, so record = TRUE
# and file = must compose (no enclosing device here: `file` supplies its own).
tmp = tempfile(fileext = ".png")
q = tinyplot(Sepal.Length ~ Petal.Length | Species, data = iris,
             record = TRUE, file = tmp)
expect_inherits(q, "recordedplot")
expect_true(length(q[[1]]) > 0L)
expect_true(file.exists(tmp))
unlink(tmp)

# ... and without record, file = still returns NULL
tmp2 = tempfile(fileext = ".png")
expect_null(tinyplot(Sepal.Length ~ Petal.Length, data = iris, file = tmp2))
unlink(tmp2)

# invalid input
nonrecording_device()
expect_error(
  tinyplot(Sepal.Length ~ Petal.Length, data = iris, record = "yes"),
  pattern = "record"
)
dev.off()
expect_error(tpar(record = "yes"), pattern = "record")
# NB: tpar() assigns before it validates, so a rejected value sticks and would
# poison every later call in this file. Reset it explicitly.
tpar(record = NULL)

# A recorded plot replays to exactly the same output as the original draw.
# Deliberately not a snapshot test: replaying onto a *different* device than the
# one that recorded is not faithful (text metrics differ by backend), and the
# snapshot device is configured separately from whatever records here. Comparing
# two files produced in this session sidesteps that and tests the real property.
if (requireNamespace("svglite", quietly = TRUE)) {
  draw = function(f, record = FALSE) {
    svglite::svglite(f, width = 7, height = 7)
    on.exit(dev.off())
    if (record) dev.control(displaylist = "enable")
    tinyplot(Sepal.Length ~ Petal.Length | Species, data = iris, record = record)
  }
  f_native = tempfile(fileext = ".svg")
  f_replay = tempfile(fileext = ".svg")
  draw(f_native)
  rec = draw(tempfile(fileext = ".svg"), record = TRUE)
  svglite::svglite(f_replay, width = 7, height = 7)
  replayPlot(rec)
  dev.off()
  native = readLines(f_native, warn = FALSE)
  replay = readLines(f_replay, warn = FALSE)
  # guard against the comparison passing vacuously on two empty files
  expect_true(length(native) > 10L)
  expect_identical(replay, native)
  unlink(c(f_native, f_replay))
}

# The point of the wrapper: replaying restores plot context, so a following
# tinyplot_add() layers onto the replayed plot rather than whichever plot was
# drawn most recently. Reordered categories make this a strict test -- it also
# covers align_layer(), which validates against usr_orig/dev_orig and so needs
# those refreshed on replay rather than left describing the intervening plot.
if (requireNamespace("svglite", quietly = TRUE)) {
  d1 = data.frame(g = factor(c("a", "b", "c")), y = c(1, 2, 3))
  d2 = data.frame(
    g = factor(c("a", "b", "c"), levels = c("c", "b", "a")),
    y = c(1.5, 2.5, 3.5)
  )
  f_ref = tempfile(fileext = ".svg")
  f_rep = tempfile(fileext = ".svg")

  svglite::svglite(f_ref, width = 7, height = 7)
  tinyplot(y ~ g, data = d1)
  tinyplot_add(y ~ g, data = d2, col = "red")
  dev.off()

  svglite::svglite(tempfile(fileext = ".svg"), width = 7, height = 7)
  dev.control(displaylist = "enable")
  rec = tinyplot(y ~ g, data = d1, record = TRUE)
  tinyplot(1:10) # intervening plot: leaves usr_orig describing *this* plot
  dev.off()

  svglite::svglite(f_rep, width = 7, height = 7)
  print(rec)
  tinyplot_add(y ~ g, data = d2, col = "red")
  dev.off()

  ref = readLines(f_ref, warn = FALSE)
  expect_true(length(ref) > 10L)
  expect_identical(readLines(f_rep, warn = FALSE), ref)
  unlink(c(f_ref, f_rep))
}

tpar(record = NULL)

# Printing a recorded faceted plot leaves the window arrangement alone, so the
# next plot fills the page. Facets used to build their grid with
# par(mfrow = ...), which the replay re-applied, so the next plot landed in the
# first panel's slot. (#329)
f = function() {
  dev.control(displaylist = "enable")
  p = tinyplot(mpg ~ wt, data = mtcars, facet = ~am, record = TRUE)
  plot(1)
  print(p)
  plot(1:10, main = "Next plot after printing a recorded faceted plot")
}
expect_snapshot_plot(f, label = "record_facets_next_plot")
