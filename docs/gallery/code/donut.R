library(ggplot2)
library(ggforma)

trips <- data.frame(mode = c("Walk", "Cycle", "Rail"), n = c(24, 36, 40))
colours <- setNames(forma_palette(5)[2:4], trips$mode)
ggpie(trips, "mode", "n", label = "percent", hole = 0.56, center_label = "100 trips",
            palette = colours, .legend = TRUE) +
  labs(title = "One hundred trips", caption = "Illustrative counts")
