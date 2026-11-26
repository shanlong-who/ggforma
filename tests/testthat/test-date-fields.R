test_that("date labels retain calendar years, requested digits and literal text", {
  day <- as.Date("2024-02-29")
  expect_identical(forma_format(day, "date", "en-US-u-ca-buddhist",
                               date_format = "yyyy-MM-dd"), "2567-02-29")
  expect_identical(forma_format(day, "date", "en-u-nu-arab",
                               date_format = "yyyy-MM-dd"),
                   "\u0662\u0660\u0662\u0664-\u0660\u0662-\u0662\u0669")
  expect_identical(forma_format(day, "date", "fr", date_format = "d MMMM yyyy"),
                   "29 f\u00e9vrier 2024")
  expect_identical(forma_format(day, "date", "en",
                               date_format = "'Day' dd 'of' MM, yyyy"), "Day 29 of 02, 2024")
})

test_that("date labels follow offset changes and preserve missing values", {
  instants <- as.POSIXct(c("2024-03-10 06:59:00", "2024-03-10 07:00:00", NA),
                         tz = "UTC")
  expect_identical(forma_format(instants, "date", "en", date_format = "HH:mm XXX",
                                tz = "America/New_York"),
                   c("01:59 -05:00", "03:00 -04:00", NA_character_))
  expect_identical(forma_format(as.Date(character()), "date"), character())
})
