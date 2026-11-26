library(ggplot2)
library(ggforma)

ggmosaic_pairs(HairEyeColor, upper = "pairwise", lower = "conditional") +
  labs(title = "Pairwise and conditional independence")
