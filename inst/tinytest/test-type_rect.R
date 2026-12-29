source("helpers.R")
using("tinysnapshot")

f = function() {
  i = 4*(0:10)
  plt(
    xmin = 100+i,
    ymin = 300+i,
    xmax = 150+i,
    ymax = 380+i,
    type = "rect"
  )
}
expect_snapshot_plot(f, label = "rect_simple")

f = function() {
  i = 4*(0:10)
  plt(
    xmin = 100+i,
    ymin = 300+i,
    xmax = 150+i,
    ymax = 380+i,
    by = i,
    type = "rect",
    fill = 0.2,
    palette = "agsunset"
  )
}
expect_snapshot_plot(f, label = "rect_by_fill")


# numeric fill: one colour per rectangle
f = function() {
  dat = data.frame(i = 1:6, z = c(3, 1, NA, 5, 2, 4))
  tinyplot(
    xmin = dat$i, xmax = dat$i + 0.8, ymin = 0, ymax = dat$i,
    data = dat, type = "rect", fill = ~z
  )
}
expect_snapshot_plot(f, label = "rect_gradient_fill")
