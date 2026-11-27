test_that("chart language is separate from regional and typographic choices", {
  info <- locale_info("ZH-hAnt", region = "de-DE", date_locale = "en-GB",
                      font_family = "serif", break_locale = "ja")
  expect_s3_class(info, "forma_locale_info")
  expect_identical(info$lang, "zh-Hant")
  expect_identical(info$region, "DE")
  expect_identical(info$script, "Hant")
  expect_identical(info$number_locale, "de-DE")
  expect_identical(info$percent_locale, "de-DE")
  expect_identical(info$date_locale, "en-GB")
  expect_identical(info$icu_date_locale, "en_GB")
  expect_identical(info$break_locale, "ja")
  expect_identical(info$font_family, "serif")
  expect_identical(locale_info("en-US", region = "gb")$date_locale, "en-GB")
  expect_identical(locale_info("zh", region = "TW")$lang, "zh")
  expect_identical(locale_info("en-IN-u-nu-deva", region = "US")$number_locale,
                   "en-US-u-nu-deva")
  expect_identical(locale_info("en", percent_locale = "ar-EG")$number_locale, "en")
})

test_that("likely and explicit scripts resolve reading direction and resources", {
  expect_identical(locale_info("az-Arab")$text_direction, "rtl")
  expect_identical(locale_info("ar-Latn")$text_direction, "ltr")
  expect_identical(locale_info("he-IL")$text_direction, "rtl")
  expect_identical(locale_info("zh-TW")$script, "Hant")
  expect_identical(locale_info("zh-Hant-TW")$lang, "zh-Hant-TW")
  expect_identical(locale_info("zh-Hant-TW")$region, "TW")
  expect_identical(locale_info("zh-Hant")$script, "Hant")
  expect_identical(locale_info("zh-CN")$script, "Hans")
  expect_identical(locale_info("he", text_direction = "ltr")$text_direction, "ltr")
  expect_identical(locale_info("qaa")$number_resource, "en")
  expect_identical(locale_info("qaa")$icu_date_locale, "en")
  expect_identical(locale_info("de-CH")$number_resource, "de-CH")
  for (tag in c("", "en_US", "en-u", "ar-u-nu", "en--GB", "en-a-foo-a-bar",
                "sl-rozaj-rozaj", "de-u-ca-gregory-ca-buddhist", "en-GB-US")) {
    expect_error(locale_info(tag), "language tag")
  }
  expect_error(locale_info("en", region = "de-Latn"), "territory")
  expect_error(locale_info("en", text_direction = "vertical"), "text_direction")
})

test_that("regional decimal and percent labels use the bundled profiles", {
  before <- Sys.getlocale()
  expect_identical(forma_format(c(1234.5, -1234.5), lang = "de-CH"), c("1'234.5", "-1'234.5"))
  expect_identical(forma_format(1234.5, lang = "de-DE"), "1.234,5")
  expect_identical(forma_format(1234.5, lang = "fr-CA"), "1\u00a0234,5")
  expect_identical(forma_format(1234.5, lang = "fr-FR"), "1\u202f234,5")
  expect_identical(forma_format(1234.5, lang = "ar-MA"), "1.234,5")
  expect_identical(forma_format(1234.5, lang = "ar-EG"), "\u0661\u066c\u0662\u0663\u0664\u066b\u0665")
  expect_identical(forma_format(1234567, lang = "en-IN"), "12,34,567")
  expect_identical(forma_format(1234567, lang = "en-US"), "1,234,567")
  fmt <- locale_info("zh", number_locale = "de-DE", percent_locale = "tr-TR")
  expect_identical(forma_format(1234.5, locale = fmt), "1.234,5")
  expect_identical(forma_format(0.275, "percent", locale = fmt), "%27,5")
  expect_identical(forma_format(0.275, "percent", "de-CH"), "27.5%")
  expect_identical(forma_format(0.275, "percent", "de-DE"), "27,5\u00a0%")
  expect_identical(forma_format(c(1, NA), lang = "th-u-nu-thai"), c("\u0e51", NA_character_))
  expect_identical(forma_format(20, lang = "zh-u-nu-hanidec"), "\u4e8c\u3007")
  expect_identical(forma_format(numeric(), lang = "ar"), character())
  expect_error(forma_format(1, lang = "en-u-nu-roman"), "numbering system")
  expect_error(forma_format(1, lang = "en", locale = fmt), "either")
  expect_identical(Sys.getlocale(), before)
})

test_that("regional dates use explicit ICU patterns and local calendar dates", {
  day <- as.Date(c("2026-11-26", NA))
  # ICU versions may choose a two- or four-digit year. Month/day order is stable.
  us <- forma_format(day, "date", "en-US", date_format = "date_short")
  gb <- forma_format(day, "date", "en-GB", date_format = "date_short")
  expect_match(us[1L], "^11/26/")
  expect_match(gb[1L], "^26/11/")
  expect_identical(gb[2L], NA_character_)
  fmt <- locale_info("zh", region = "DE", date_locale = "en-GB-u-ca-gregory")
  expect_identical(forma_format(day, "date", locale = fmt, date_format = "date_short"), gb)
  expect_identical(forma_format(day, "date", "en", date_format = "yyyy-MM-dd",
                              tz = "America/Los_Angeles"), c("2026-11-26", NA_character_))
  instant <- as.POSIXct("2026-11-26 02:00:00", tz = "UTC")
  expect_identical(forma_format(instant, "date", "en", date_format = "yyyy-MM-dd",
                              tz = "America/Los_Angeles"), "2026-11-25")
})

test_that("all bundled positional digits preserve complete Unicode code points", {
  mapped <- vapply(names(cldr_forma$digits), function(system) {
    paste0(forma_format(0:9, lang = paste0("en-u-nu-", system)), collapse = "")
  }, character(1))
  expect_identical(mapped, cldr_forma$digits)
  expect_identical(forma_format(123.5, lang = "ff-Adlm"),
                   "\U0001e951\U0001e952\U0001e953.\U0001e955")
})
