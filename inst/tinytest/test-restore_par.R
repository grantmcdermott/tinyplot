source("helpers.R")
using("tinysnapshot")

# ## Avoid test fails on older R versions (pre 4.4.0) due to slight change in
# ## density grid value calculations.
# ## https://bugs.r-project.org/show_bug.cgi?id=18337
if (getRversion() < "4.4.0") exit_file("R < 4.4.0")


op = par(no.readonly = TRUE)

f1 = function() {
  tinyplot(
    Sepal.Width ~ Sepal.Length | Species, iris,
    grid = TRUE,
    legend = legend("bottom!", bty = "o")
  )
  points(6,3, pch = 17, col = "hotpink", cex = 1.5)
}
expect_snapshot_plot(f1, label = "restore_par_bottom")

# With restore.par = FALSE (the default), tinyplot's margins -- incl. the
# legend's space -- persist until the next plot, so that post-hoc additions
# line up with the plot region
f2 = function() {
  tinyplot(
    mpg ~ wt | cyl, mtcars,
    pch = 19,
    grid = grid(),
    legend = legend("right!", title = "How many cylinders do you have?")
  )
  lines(lowess(mtcars[["wt"]], mtcars[["mpg"]]))
}
expect_snapshot_plot(f2, label = "restore_par_FALSE")

# restore original par settings and then rerun with restore.par=TRUE
par(op)

f3 = function() {
  tinyplot(
    mpg ~ wt | cyl, mtcars,
    pch = 19,
    grid = grid(),
    legend = legend("right!", title = "How many cylinders do you have?"),
    restore.par = TRUE
  )
  lines(lowess(mtcars[["wt"]], mtcars[["mpg"]]))
  plot(1:10)
}
expect_snapshot_plot(f3, label = "restore_par_TRUE")

# A plot on another device in between doesn't lose the margin hand-back: the
# next plot on this device still starts from the original margins (#761)
f4 = function() {
  tinyplot(
    mpg ~ wt | cyl, mtcars,
    legend = legend("right!", title = "How many cylinders do you have?")
  )
  a = dev.cur()
  pdf(NULL)
  plot(1)
  dev.off()
  dev.set(a)
  plot(1:10)
}
expect_snapshot_plot(f4, label = "restore_par_other_device")
