# Arguments: staged package, new output directory, reviewed audit helpers.R.
library(ggplot2)
library(grid)
library(patchwork)
library(svglite)
library(xml2)

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L, !dir.exists(args[2]), file.exists(args[3]))
pkgload::load_all(args[1], export_all = FALSE)
audit_out <- args[2]
dir.create(audit_out)
source(args[3])
setwd(audit_out)
print(sessionInfo())
stopifnot(packageVersion("ggforma") >= "0.3.0")

fills <- audit_fills[c("base_a", "lattice_a", "gg_a", "gg_b")]
base <- base_fixture(mar = c(3.2, 3.6, 1.5, 0.8), fill = fills[[1]])
trellis <- lattice_fixture(fill = fills[[2]])
scatter <- gg_fixture(title = "Two lines\nof title", fill = fills[[3]])
side <- gg_fixture(title = "A third plot", fill = fills[[4]])
devices <- list(
  pdf = grDevices::pdf, cairo_pdf = grDevices::cairo_pdf, svg = svglite::svglite,
  png = function(file, width, height) {
    ragg::agg_png(file, width = width, height = height, units = "in", res = 144)
  }
)
extensions <- c(pdf = "pdf", cairo_pdf = "pdf", svg = "svg", png = "png")
backends <- c(pdf = "pdf", cairo_pdf = "cairo_pdf", svg = "svglite", png = "ragg")

check_draw <- function(obj, from, to, w, h) {
  path <- file.path("figures", paste(from, to, w, h, extensions[[to]], sep = "."))
  warns <- character()
  error <- tryCatch(withCallingHandlers({
    report <- save_forma(path, obj, w, h, device = devices[[to]], details = TRUE)
    stopifnot(report$summary$rendered_panels == 3L, nrow(report$solver) == 3L)
    write.csv(forma_layout(report), paste0(path, ".csv"), row.names = FALSE)
    ""
  }, warning = function(w) {
    warns <<- c(warns, conditionMessage(w))
    invokeRestart("muffleWarning")
  }), error = function(e) {
    stopifnot(inherits(e, "ggforma_insufficient_space"), !e$report$summary$success)
    conditionMessage(e)
  })
  success <- file.exists(path)
  stopifnot(success == !nzchar(error))
  count <- NA_integer_
  if (success) {
    edges <- read_panel_edges(path, fills, backends[[to]], dpi = 144)
    count <- nrow(edges)
    stopifnot(count == 4L, all(is.finite(edges)),
              all(edges[, "right"] > edges[, "left"]),
              all(edges[, "top"] > edges[, "bottom"]))
    write.csv(edges, paste0(path, ".readback.csv"))
    if (to == "svg") {
      doc <- read_xml(path)
      stopifnot(length(xml_find_all(doc, "//*[local-name()='circle']")) == 60L)
    }
  }
  changed <- grepl("was measured on", warns)
  data.frame(from, to, w, h, success, count, error,
             mismatch = sum(changed), other = sum(!changed))
}

results <- list()
prior <- dev.list()
for (from in names(devices)) {
  plan <- align_forma(base, trellis, scatter, slot = c(115, 85), axis = "both",
                      device = devices[[from]])
  nested <- (plan$plots[[1]] | plan$plots[[2]] | plan$plots[[3]]) / side
  for (size in list(c(353, 186), c(353, 270), c(430, 186))) {
    results[[length(results) + 1L]] <- check_draw(nested, from, from, size[1], size[2])
  }
  for (to in names(devices)) {
    results[[length(results) + 1L]] <- check_draw(nested, from, to, 430, 270)
  }
}
out <- do.call(rbind, results)
write_table(out, "devices")
print(out[, c("from", "to", "w", "h", "success", "count", "mismatch", "other")])
stopifnot(identical(prior, dev.list()), all(out$success == (out$w == 430 & out$h == 270)),
          all(grepl("115 x 85 mm cell", out$error[!out$success])),
          all(out$mismatch == ifelse(out$from == out$to, 0, 3)), all(out$other == 0))
