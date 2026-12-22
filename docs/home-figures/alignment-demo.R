# Monthly international airline passengers, in thousands.
# Run draw_comparison() in an empty directory with ggforma 0.3.1 installed.
library(ggforma)
library(ggplot2)
library(lattice)
library(grid)

draw_comparison <- function(output = ".") {
  passengers <- data.frame(
    month = 1:12, first = as.numeric(AirPassengers[109:120]),
    middle = as.numeric(AirPassengers[121:132]), last = as.numeric(AirPassengers[133:144])
  )
  colours <- grDevices::palette.colors(palette = "Okabe-Ito", names = TRUE)
  green <- colours[["bluishgreen"]]
  blue <- colours[["blue"]]
  orange <- colours[["vermillion"]]
  ticks <- c(300, 450, 600)
  months <- c(1, 6, 12)
  ink <- "#28494F"
  axis.line <- "#D6E4E3"
  base <- function() {
    par(mar = c(1.9, 2.4, 2.4, .4), mgp = c(1, .45, 0), tcl = 0, fg = ink,
        col.axis = ink, col.main = ink, cex.axis = .84, cex.main = .97)
    plot(passengers$month, passengers$first, type = "n", ylim = c(250, 650),
         xlim = c(.5, 12.5), xaxs = "i", yaxs = "i", axes = FALSE, ann = FALSE)
    abline(h = ticks, col = axis.line)
    polygon(c(1, 1:12, 12), c(250, passengers$first, 250), col = "#D6F1E6", border = NA)
    lines(1:12, passengers$first, type = "o", col = green, lwd = 2.6, pch = 16, cex = .75)
    axis(1, at = months, col = NA)
    axis(2, at = ticks, col = NA, las = 1)
    title(main = "1958", line = .65)
  }
  trellis <- xyplot(middle ~ month, data = passengers, xlim = c(.5, 12.5),
    ylim = c(250, 650), xlab = NULL, ylab = NULL, main = list("1959", cex = .97, col = ink),
    scales = list(tck = 0, x = list(at = months), y = list(at = ticks), cex = .84, col = ink),
    par.settings = list(axis.line = list(col = "transparent"), background = list(col = "white")),
    panel = function(x, y, ...) {
      panel.abline(h = ticks, col = axis.line)
      panel.rect(x - .34, 250, x + .34, y, col = orange, border = NA)
    })
  gg <- ggplot(passengers, aes(month, last)) +
    geom_hline(yintercept = ticks, colour = axis.line, linewidth = .3) +
    geom_line(colour = blue, linewidth = .75) +
    geom_point(shape = 21, size = 2, stroke = .8, fill = "white", colour = blue) +
    scale_x_continuous(breaks = months, limits = c(.5, 12.5), expand = c(0, 0)) +
    scale_y_continuous(breaks = ticks, limits = c(250, 650), expand = c(0, 0)) +
    labs(title = "1960", x = NULL, y = NULL) + theme_minimal(base_size = 12) +
    theme(panel.grid = element_blank(), axis.text = element_text(colour = ink),
          plot.title = element_text(size = 11.6, face = "bold", hjust = .5, colour = ink))
  for (mode in c("cell", "panel")) {
    figure <- ggplus(base, trellis, gg, nrow = 1, gap = 2, align = mode)
    result <- save_forma(file.path(output, paste0(mode, ".svg")), figure,
                         width = 180, height = 84, details = TRUE)
  }
  panels <- forma_layout(result)
  stopifnot(nrow(panels) == 3L, diff(range(panels$top_mm)) <= .1,
            diff(range(panels$bottom_mm)) <= .1)
  invisible(panels)
}

if (sys.nframe() == 0L) print(draw_comparison())
