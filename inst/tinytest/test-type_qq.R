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
