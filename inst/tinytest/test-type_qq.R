source("helpers.R")
using("tinysnapshot")

f = function() {
  tinyplot(~hp, type = "qq", data = mtcars, lty = 3, pch = 1, col = "red")
}
expect_snapshot_plot(f, label = "qq_01")

f = function() {
  tinyplot(~hp, type = "qq", data = mtcars, lty = 0)
}
expect_snapshot_plot(f, label = "qq_02")

f = function() {
  tinyplot(~len | supp, facet = ~dose, type = "qq", data = ToothGrowth)
}
expect_snapshot_plot(f, label = "qq_groups_facets")

# no reference line for a group with a single observation
f = function() {
  tinyplot(~len | supp, type = "qq", data = ToothGrowth[1:31, ])
}
expect_snapshot_plot(f, label = "qq_single_obs")

# each group and facet has its own quantiles, as in stats::qqnorm()
got = list()
qq = type_qq()
qq$draw = function(ix, iy, ...) got[[length(got) + 1L]] <<- cbind(ix, iy)
ref = function(y) {
  q = qqnorm(y, plot.it = FALSE)
  cbind(ix = sort(q$x), iy = sort(q$y))
}
aq = transform(airquality, Month = factor(Month))
ref_month = unname(lapply(split(aq$Ozone, aq$Month), ref))

tinyplot(~Ozone | Month, data = aq, type = qq)
expect_equal(got, ref_month)

# the default method keeps missing values, unlike the formula method
got = list()
tinyplot(aq$Ozone, facet = aq$Month, type = qq)
expect_equal(got, ref_month)

# a continuous `by` colours the points of a single QQ plot
got = list()
tinyplot(~Ozone | Temp, data = aq, type = qq)
expect_equal(got, list(ref(aq$Ozone)))

# groups and facets whose combined labels coincide ("a.b" + "c", "a" + "b.c")
got = list()
d = data.frame(y = c(1:5, 11:15), g = rep(c("a", "a.b"), each = 5),
  f = rep(c("b.c", "c"), each = 5))
tinyplot(~y | g, facet = ~f, data = d, type = qq)
expect_equal(got, list(ref(1:5), ref(11:15)))
