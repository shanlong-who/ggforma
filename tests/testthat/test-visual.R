test_that("the Cartesian sector and ring outlines retain their geometry", {
  shape <- data.frame(site = rep(c(1, 3), each = 2), category = rep(c("A","B"), 2),
                      n = c(2, 1, 1, 3), hole = rep(c(0, 0.42), each = 2))
  p <- ggplot2::ggplot(shape) +
    geom_pie(ggplot2::aes(slice = category, fill = category, x0 = site,
                          weight = n, r0 = hole), r = 0.8, colour = "black") +
    ggplot2::coord_fixed() + ggplot2::theme_void() +
    ggplot2::theme(legend.position = "none")
  vdiffr::expect_doppelganger("Cartesian pie and ring outlines", p, cran = TRUE)
})
