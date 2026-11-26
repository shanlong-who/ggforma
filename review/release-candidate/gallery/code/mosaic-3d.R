library(ggplot2)
library(ggforma)

ggmosaic(HairEyeColor, shade = "category", category = "Sex", labeling = "border", label = NULL) +
  labs(title = "Hair colour, eye colour and sex", subtitle = "A three-way table of 592 students")
