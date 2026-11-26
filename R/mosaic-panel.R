# Custom artwork inherits a tile-local 0..1 viewport, as in a grid panel.
mosaic_panel_grobs <- function(data, display, panel_params, coord) {
  if (is.null(display$panel)) return(grid::nullGrob())
  rows <- which(data$xmax > data$xmin & data$ymax > data$ymin & !data$structural)
  if (!length(rows)) return(grid::nullGrob())
  a <- coord$transform(data.frame(x = data$xmin[rows], y = data$ymin[rows]), panel_params)
  b <- coord$transform(data.frame(x = data$xmax[rows], y = data$ymax[rows]), panel_params)
  marks <- lapply(seq_along(rows), function(i) {
    cell <- data[rows[i], , drop = FALSE]
    mark <- display$panel(cell)
    if (is.null(mark)) return(grid::nullGrob())
    if (!grid::is.grob(mark)) stop("The Mosaic panel function must return a grid grob or NULL.")
    vp <- grid::viewport(x = (a$x[i] + b$x[i]) / 2, y = (a$y[i] + b$y[i]) / 2,
                         width = abs(b$x[i] - a$x[i]), height = abs(b$y[i] - a$y[i]), clip = "on")
    grid::grobTree(mark, vp = vp)
  })
  grid::gTree(children = do.call(grid::gList, marks))
}
