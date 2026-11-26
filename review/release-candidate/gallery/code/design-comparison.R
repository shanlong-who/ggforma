library(ggplot2)
library(ggforma)

library(grid)
cars <- transform(mtcars, cylinders = factor(cyl))
p <- ggplot(cars, aes(wt, mpg, colour = cylinders, shape = cylinders)) +
  geom_point(size = 2.4) + labs(x = "Weight (1,000 lb)", y = "Miles per gallon", colour = "Cylinders", shape = "Cylinders")
journal <- p + scale_colour_forma(medium = "greyscale") + theme_forma(preset = "journal") +
  labs(title = "Journal · greyscale")
slides <- p + scale_colour_forma(mode = "dark") + theme_forma(base_size = 12, preset = "presentation", mode = "dark") +
  labs(title = "Presentation · dark")
grid.newpage()
pushViewport(viewport(layout = grid.layout(1, 2)))
pushViewport(viewport(layout.pos.col = 1))
grid.draw(ggplotGrob(journal))
popViewport()
pushViewport(viewport(layout.pos.col = 2))
grid.draw(ggplotGrob(slides))
popViewport()
popViewport()
