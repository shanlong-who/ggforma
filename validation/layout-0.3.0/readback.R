# Arguments: staged package, new output directory, reviewed audit helpers.R.
library(ggplot2)
library(grid)
library(patchwork)

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L, !dir.exists(args[2]), file.exists(args[3]))
pkgload::load_all(args[1], export_all = FALSE)
audit_out <- args[2]
dir.create(audit_out)
source(args[3])
setwd(audit_out)

# Use the E1 audit fixtures with the checked exporter.
fills <- audit_fills[c("base_a", "lattice_a", "gg_a")]
inputs <- list(
  base = base_fixture(mar = c(3.2, 3.6, 1.5, 0.8), fill = fills[[1]]),
  lattice = lattice_fixture(main = "Lattice: weight against height", fill = fills[[2]]),
  ggplot = gg_fixture(title = "ggplot2: a title that\nruns over two lines",
                      ylab = "Weight of the women in the study (kg)", fill = fills[[3]])
)
extensions <- c(pdf = "pdf", cairo_pdf = "pdf", ragg = "png", svglite = "svg")
axes <- c(row_y = "y", row_both = "both", stack_x = "x", stack_both = "both")
detailed <- "details" %in% names(formals(save_forma))
check_case <- function(backend, key) {
  stack <- startsWith(key, "stack")
  slot <- if (stack) c(100, 70) else c(115, 85)
  page <- if (stack) c(108, 218) else c(353, 93)
  device <- audit_openers[[backend]]
  plan <- align_forma(plots = inputs, slot = slot, axis = axes[[key]], device = device)
  p <- plan$plots
  picture <- if (stack) p[[1]] / p[[2]] / p[[3]] else p[[1]] | p[[2]] | p[[3]]
  file <- file.path("figures", paste(key, backend, extensions[[backend]], sep = "."))
  if (detailed) {
    report <- save_forma(file, picture, page[1], page[2], device = device, details = TRUE)
  } else {
    save_forma(file, picture, page[1], page[2], device = device)
  }
  edges <- read_panel_edges(file, fills, backend)
  stopifnot(all(is.finite(edges)))
  write.csv(edges, paste0(file, ".csv"))
  constrained <- if (stack) c("left", "right") else c("bottom", "top")
  spread <- alignment_error(edges, constrained, axes[[key]] == "both")
  delta <- NA_real_
  if (detailed) {
    panels <- forma_layout(report)
    stopifnot(identical(panels$source_index, 1:3))
    delta <- max(abs(edges - as.matrix(panels[, paste0(edge_names, "_mm")])))
  }
  data.frame(backend, key, alignment_mm = spread, report_delta_mm = delta)
}
cases <- expand.grid(backend = names(extensions), key = names(axes), stringsAsFactors = FALSE)
results <- do.call(rbind, Map(check_case, cases$backend, cases$key))
write_table(results, "readback")
print(results)
vector <- results$backend != "ragg"
stopifnot(all(results$alignment_mm[vector] <= 0.02))
if (detailed) stopifnot(all(results$report_delta_mm[vector] <= 0.02))
