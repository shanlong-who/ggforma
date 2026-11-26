library(ggplot2)
library(ggforma)

library(grid)
library(systemfonts)
fonts <- system_fonts()
candidates <- c("Microsoft YaHei", "Noto Sans CJK SC", "PingFang SC")
family <- intersect(candidates, fonts$family)[1]
if (is.na(family)) stop("Choose an installed family covering Simplified Chinese.")
trips <- data.frame(site = c("N", "S"), n = c(60, 40))
words <- data.frame(variable = "site", id = rep(c("N", "S"), 2),
                    lang = rep(c("en", "zh-CN"), each = 2),
                    label = c("North", "South", "北区", "南区"))
base <- ggpie(trips, "site", "n", hole = 0.50, label = "percent", .legend = TRUE,
              palette = c(N = "#56B4E9", S = "#E69F00"))
p.en <- base + locale_forma("en", dictionary = words) + labs(title = "Library visits")
p.zh <- base + locale_forma("zh-CN", dictionary = words, font_family = family) +
  labs(title = "图书馆访问量")
fields <- c("slice", "count", "prop", "start", "end", "fill")
stopifnot(identical(get_layer_data(p.en, 1)[fields], get_layer_data(p.zh, 1)[fields]))
grid.newpage()
pushViewport(viewport(layout = grid.layout(1, 2)))
pushViewport(viewport(layout.pos.col = 1))
grid.draw(ggplotGrob(p.en))
popViewport()
pushViewport(viewport(layout.pos.col = 2))
grid.draw(ggplotGrob(p.zh))
popViewport()
popViewport()
