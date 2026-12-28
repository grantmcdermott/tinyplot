library(tinyplot)

plt(
  bill_len ~ bill_dep | sex, data = na.omit(penguins),
  facet = ~species,
  cex = ~body_mass, clim = c(0.5, 4.5),
  col = 'white', fill = 0.5, pch = 21,
  legend = list(labeller = ","),
  type = "p",
  main = "Palmer penguins",
  cap = "Source: Gorman et al. (2014)",
  theme = "clean2"
)
