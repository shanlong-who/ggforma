# Run each staged package in a separate R process with identical libraries.
# Arguments: package directory, new output directory, timed repetitions.
library(ggplot2)
library(grid)
library(patchwork)
library(lattice)
library(svglite)

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L, !dir.exists(args[2]))
pkgload::load_all(args[1], export_all = FALSE)
dir.create(args[2])
setwd(args[2])
n <- as.integer(args[3])
stopifnot(n >= 3L)
version <- as.character(packageVersion("ggforma"))
base <- function() graphics::plot(women)
trellis <- xyplot(weight ~ height, data = women)
scatter <- ggplot(women, aes(height, weight)) + geom_point() + labs(title = "Height and weight")
inputs <- list(base, trellis, scatter)
layouts <- list(row_y = "y", row_both = "both", stack_x = "x", stack_both = "both")
records <- list()
for (backend in c("pdf", "cairo_pdf", "svg", "png")) {
  device <- switch(backend, pdf = grDevices::pdf, cairo_pdf = grDevices::cairo_pdf,
                   svg = svglite, png = function(file, width, height) {
                     ragg::agg_png(file, width = width, height = height, units = "in", res = 300)
                   })
  for (key in names(layouts)) {
    stack <- startsWith(key, "stack")
    slot <- if (stack) c(95, 70) else c(115, 85)
    plan <- align_forma(plots = inputs, slot = slot, axis = layouts[[key]], device = device)
    p <- plan$plots
    figure <- if (stack) p[[1]] / p[[2]] / p[[3]] else p[[1]] | p[[2]] | p[[3]]
    file <- paste(key, backend, if (backend == "cairo_pdf") "pdf" else backend, sep = ".")
    save_forma(file, figure, width = if (stack) 105 else 355, height = if (stack) 225 else 95,
               device = device)
    records[[length(records) + 1L]] <- data.frame(backend, key, input = 1:3, plan$after)
  }
}
write.csv(do.call(rbind, records), "geometry.csv", row.names = FALSE)
adaptive <- ggplus(inputs, nrow = 1, align = "panel")
make_plan <- function() align_forma(plots = inputs, slot = c(115, 85), axis = "both")
fixed <- make_plan()
picture <- fixed$plots[[1]] | fixed$plots[[2]] | fixed$plots[[3]]
cases <- list(plan = make_plan, fixed = function() check_forma(picture, 355, 95),
              adaptive = function() check_forma(adaptive, 355, 95))
if ("details" %in% names(formals(check_forma))) {
  cases$details <- function() check_forma(adaptive, 355, 95, details = TRUE)
}
timings <- lapply(names(cases), function(key) {
  run <- cases[[key]]
  run()
  elapsed <- replicate(n, unname(system.time(run(), gcFirst = TRUE)["elapsed"]))
  data.frame(version, case = key, seconds = elapsed, median = median(elapsed),
             bytes = as.numeric(object.size(run())))
})
timings <- do.call(rbind, timings)
write.csv(timings, "timings.csv", row.names = FALSE)
print(unique(timings[, c("version", "case", "median", "bytes")]))
writeLines(capture.output(sessionInfo()), "session.txt")
