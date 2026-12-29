source("helpers.R")
using("tinysnapshot")

aq = airquality
aq$Month = as.factor(aq$Month)

op = par(no.readonly = TRUE)

#
# "Manual" versions first
#

# type="b" + aesthetics
f = function() tinyplot(Temp ~ Day | Month, data = aq, type = "b")
expect_snapshot_plot(f, label = "aesthetics_type_b")

f = function() tinyplot(Temp ~ Day | Month, data = aq, type = "b", lty = 1:5)
expect_snapshot_plot(f, label = "aesthetics_type_b_lty")

f = function() tinyplot(Temp ~ Day | Month, data = aq, type = "b", lwd = 1:5)
expect_snapshot_plot(f, label = "aesthetics_type_b_lwd")

f = function() tinyplot(Temp ~ Day | Month, data = aq, type = "b", col = "black", pch = 1:5)
expect_snapshot_plot(f, label = "aesthetics_type_b_col_pch")

# check that non-point types don't generate points accidentally
f = function() tinyplot(Temp ~ Day | Month, data = aq, type = "l")
expect_snapshot_plot(f, label = "aesthetics_type_l")


# manual colour index
f = function() tinyplot(Temp ~ Day | Month, data = aq, pch = 19, col = 2:6, alpha = 0.3)
expect_snapshot_plot(f, label = "aesthetics_col_index")

#
# Next, convenience versions using the "by" keyword
# 

f = function() tinyplot(Temp ~ Day | Month, data = aq, type = "b", pch = "by", lty = "by", lwd = "by")
expect_snapshot_plot(f, label = "aesthetics_by")

# check non-point types don't generate points in legend accidentally
f = function() tinyplot(Temp ~ Day | Month, data = aq, type = "l", pch = "by", lty = "by", lwd = "by")
expect_snapshot_plot(f, label = "aesthetics_by_type_l")

# no color version
f = function() tinyplot(Temp ~ Day | Month, data = aq, type = "b", pch = "by", lty = "by", lwd = "by", col = "black")
expect_snapshot_plot(f, label = "aesthetics_by_nocol")

# fill = "by" (with border colour override)
f = function() tinyplot(Temp ~ Day | Month, data = aq, pch = 21, cex = 2, fill = "by", col = "black")
expect_snapshot_plot(f, label = "aesthetics_by_fill")

# fill = "<numeric[0,1]>" (with border colour override)
f = function() tinyplot(Temp ~ Day | Month, data = aq, pch = 21, cex = 2, fill = 0.5, col = "black")
expect_snapshot_plot(f, label = "aesthetics_by_fill_alpha")

# inherit global par
f = function() {
  par(pch = 16)
  tinyplot(Temp ~ Day | Month, data = aq, type = "b", pch = "by", lty = "by", lwd = "by")
}
expect_snapshot_plot(f, label = "aesthetics_by_par")

# as above but check recycling
f = function() {
  par(pch = 25, lty = 6, lwd = 0.5)
  tinyplot(Temp ~ Day | Month, data = aq, type = "b", pch = "by", lty = "by", lwd = "by")
}
expect_snapshot_plot(f, label = "aesthetics_by_recycle")

#
# base values of grouped aesthetics (#778)
#

# theme overrides, incl. those set via a hook (lty, lwd)
f = function() tinyplot(
  Temp ~ Day | Month, data = aq, type = "b",
  pch = "by", lty = "by", lwd = "by",
  theme = list("clean", pch = 14, lty = 2, lwd = 0.5)
)
expect_snapshot_plot(f, label = "aesthetics_by_theme")

# tpar() has priority over par()
f = function() {
  par(pch = 5)
  tpar(pch = 14)
  tinyplot(Temp ~ Day | Month, data = aq, pch = "by")
  tinytheme()
}
expect_snapshot_plot(f, label = "aesthetics_by_tpar")

# reset par
# one value per observation, without any groups (#483)
f = function() plt(1:5, col = 1:5, pch = c(19, 21, 15, 21, 17), bg = 5:1, cex = 5)
expect_snapshot_plot(f, label = "aesthetics_per_obs")

# ... which stay with their observation in facets, and if others are missing
f = function() plt(
  Ozone ~ Temp, data = airquality, facet = ~Month,
  col = airquality$Month - 4, fill = 0.4, pch = 21
)
expect_snapshot_plot(f, label = "aesthetics_per_obs_facet")

par(op)
