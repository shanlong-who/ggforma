library(ggplot2)
library(ggforma)

ggmosaic(Titanic, shade = "category", category = "Survived", labeling = "border", label = NULL) +
  labs(title = "People aboard the Titanic", subtitle = "Class, sex, age and survival")
