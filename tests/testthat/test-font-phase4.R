test_that("physical font identities include the file and collection face", {
  result <- font_check("Series 1", "sans", warn = FALSE)
  faces <- unique(result[c("path", "index", "resolved_family")])
  actual <- systemfonts::font_info(path = faces$path, index = faces$index)$family
  expect_identical(faces$resolved_family, actual)
  primary <- systemfonts::match_fonts("sans")
  expect_true(all(result$primary_index == primary$index))
  expect_true(all(result$family_available & !result$missing))
})

test_that("a local alias can differ from its physical family", {
  alias <- "ggforma phase four alias"
  testthat::local_mocked_bindings(registry_fonts = function() data.frame(family = alias),
                                  .package = "systemfonts")
  # The stand-in registry never modifies the user's system or live registry.
  expect_true(all(font_check("A", alias)$family_available))
  expect_false(any(font_check("A", toupper(alias), warn = FALSE)$family_available))
  expect_no_warning(markup_grob("A", family = alias))
})
