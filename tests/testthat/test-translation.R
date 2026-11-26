test_that("the seed glossary has stable contextual keys and visible provenance", {
  d <- forma_dictionary()
  expect_identical(names(d), c("variable", "id", "lang", "label", "source", "review_status"))
  expect_setequal(d$lang, c("en", "zh", "ja", "ko", "ar"))
  expect_setequal(d$id, c("count", "percentage", "observed", "expected", "residual",
                          "total", "source", "pearson_residual"))
  expect_equal(nrow(d), 40L)
  expect_equal(anyDuplicated(d[c("variable", "id", "lang")]), 0L)
  expect_true(all(d$variable == "stat" & d$review_status == "provisional" & nzchar(d$source)))
  expect_equal(forma_dictionary(d), d)
  expect_equal(forma_translate(c("count", "percentage", "source"), "en"),
               c("Count", "Percentage", "Source"))
  expect_equal(forma_translate("observed", "zh-Hans-CN"), "\u89c2\u6d4b\u503c")
  expect_equal(forma_translate("pearson_residual", "ja"), "\u30d4\u30a2\u30bd\u30f3\u6b8b\u5dee")
  expect_equal(forma_translate("count", "ko"), "\ube48\ub3c4")
  expect_equal(forma_translate("total", "ar-EG"), "\u0627\u0644\u0645\u062c\u0645\u0648\u0639")
  expect_equal(forma_translate("count", "ar", context = "visit"), "count")
})

test_that("overrides resolve by whole key, context and language specificity", {
  custom <- rbind(
    forma_dictionary(c(count = "Local count", total = "Publication total"), "en", "stat",
                     source = "Editorial review", review_status = "approved"),
    forma_dictionary(c(count = "Regional count"), "en-GB", "stat"),
    forma_dictionary(c(count = "Third visit"), "en", "visit"),
    forma_dictionary(c(count = "Compte"), "fr", "stat")
  )
  lookup <- forma_translate(c("count", "count", "total", "source", "missing", NA_character_),
                            "EN-gb", context = c("stat", "visit", "stat", "stat", "visit", "stat"),
                            dictionary = custom, diagnostics = TRUE)
  expect_equal(lookup$label, c("Regional count", "Third visit", "Publication total",
                               "Source", "missing", NA_character_))
  expect_equal(lookup$status, c("exact", "fallback", "fallback", "fallback", "missing", "missing_input"))
  expect_equal(lookup$matched_lang, c("en-gb", "en", "en", "en", NA, NA))
  expect_equal(lookup$origin, c("user", "user", "user", "builtin", NA, NA))
  expect_equal(lookup$source[3L], "Editorial review")
  expect_equal(lookup$review_status[3L], "approved")
  expect_equal(forma_translate("count", "fr-CA", dictionary = custom), "Compte")
  expect_equal(forma_translate("count", NULL, dictionary = custom), "count")
  expect_equal(forma_translate(character(0), "ja", diagnostics = TRUE)$label, character())
  labels <- forma_translate(c(first = "total", last = "count"), "en")
  expect_identical(names(labels), c("first", "last"))
  ids <- factor(c("A", "B"), levels = c("B", "A"))
  equal.words <- forma_dictionary(c(A = "Same", B = "Same"), "en", "site")
  expect_equal(forma_translate(ids, "en", "site", equal.words), rep("Same", 2))
  expect_equal(forma_labels(ids, "site", "en", equal.words), rep("Same", 2))
  expect_identical(forma_translate(ids, "en", "site", equal.words, diagnostics = TRUE)$id,
                   c("A", "B"))
})

test_that("dictionary input validation and UTF-8 CSV keep IDs and metadata", {
  local <- data.frame(context = "code", id = c("0002", "NA"), lang = "en",
                      label = c("\u9ed1\u8272, \u9ed2", "A\n\"B\""), source = "Registry 1",
                      review_status = c("approved", "draft"))
  d <- forma_dictionary(local)
  expect_equal(d$variable, local$context)
  expect_equal(d$id, local$id)
  csv <- tempfile(fileext = ".csv")
  utils::write.csv(d, csv, row.names = FALSE, fileEncoding = "UTF-8")
  restored <- utils::read.csv(csv, fileEncoding = "UTF-8", colClasses = "character",
                              na.strings = character())
  expect_identical(forma_dictionary(restored), d)
  expect_error(forma_dictionary(rbind(d, transform(d, lang = "EN"))), "Duplicate")
  expect_error(forma_dictionary(transform(d, id = c("", "a"))), "empty")
  expect_error(forma_dictionary(transform(d, lang = "invalid tag")), "language tag")
  expect_error(forma_dictionary(transform(d, source = NA_character_)), "source")
  expect_error(forma_dictionary(transform(d, review_status = " ")), "review_status")
  expect_error(forma_dictionary(transform(local, variable = "other")), "disagree")
  expect_error(forma_dictionary(c("label"), "en"), "named")
  expect_error(forma_dictionary(c(v = "value")), "language")
  expect_error(forma_dictionary(transform(d, id = 1L)), "non-missing text")
  expect_error(forma_dictionary(d["id"]), "needs")
  expect_equal(forma_dictionary(c(id = ""), "en", "region")$label, "")
})

test_that("only designated text keys participate in lookup", {
  custom <- forma_dictionary(c("a + b" = "bad", "<b>count</b>" = "wrong", count = "OK"),
                             "en", "example")
  input <- c("a + b", "<b>count</b>", "count", "Count is printed here")
  kinds <- c("code", "markup", "text", "text")
  result <- forma_translate(input, "en", "example", custom, diagnostics = TRUE, type = kinds)
  expect_equal(result$label, c("a + b", "<b>count</b>", "OK", "Count is printed here"))
  expect_equal(result$status, c("protected", "protected", "exact", "missing"))
  for (item in list(expression(sqrt(x), alpha), ~ treatment + age, quote(x/y), quote(count),
                    I(c("count", "source")))) {
    expect_identical(forma_translate(item, "en", missing = "error"), item)
    expect_true(all(forma_translate(item, "en", diagnostics = TRUE)$status == "protected"))
  }
  expect_error(forma_translate("count", "en", type = "invalid"), "type")
  expect_error(forma_translate("count", "en", context = character()), "context")
  expect_error(forma_translate(1L, "en"), "display IDs")
})

test_that("missing policies are per key and preserve source values", {
  req <- c("known", "unknown", NA_character_)
  d <- forma_dictionary(c(known = "Found"), "en", "field")
  expect_equal(forma_translate(req, "en", "field", d), c("Found", "unknown", NA_character_))
  expect_equal(forma_translate(req, "en", "field", d, missing = "NA"),
               c("Found", NA_character_, NA_character_))
  expect_warning(kept <- forma_translate(req, "en", "field", d, missing = "warn"), "field/unknown")
  expect_equal(kept, c("Found", "unknown", NA_character_))
  expect_error(forma_translate(req, "en", "field", d, missing = "error"), "field/unknown")
  expect_equal(forma_translate(req, NULL, "field", d, missing = "error"), req)
  expect_equal(forma_translate(c("one", "two"), "en", missing = "error", type = "formula"),
               c("one", "two"))
})
