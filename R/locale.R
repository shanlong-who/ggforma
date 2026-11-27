# Parse the BCP 47 language-script-region form used by ICU. Keep formatting
# extensions in the requested tag and away from language/dictionary keys.
locale_tag_parts <- function(tag) {
  invalid <- function() {
    stop("Use a BCP 47 language tag such as 'en-GB', 'zh-Hant' or 'ar-u-nu-latn'.",
         call. = FALSE)
  }
  if (!is_scalar_string(tag) || !grepl("^[A-Za-z]{2,8}(-[A-Za-z0-9]{1,8})*$", tag)) invalid()
  parts <- strsplit(tolower(tag), "-", fixed = TRUE)[[1L]]
  language <- parts[1L]
  script <- region <- numbering <- NULL
  at <- 2L
  if (at <= length(parts) && grepl("^[a-z]{4}$", parts[at])) {
    script <- paste0(toupper(substr(parts[at], 1L, 1L)), substr(parts[at], 2L, 4L))
    at <- at + 1L
  }
  if (at <= length(parts) && grepl("^([a-z]{2}|[0-9]{3})$", parts[at])) {
    region <- toupper(parts[at])
    at <- at + 1L
  }
  suffix <- parts[seq_along(parts) >= at]
  variants <- character()
  while (at <= length(parts) && grepl("^([0-9][a-z0-9]{3}|[a-z0-9]{5,8})$", parts[at])) {
    variants <- c(variants, parts[at])
    at <- at + 1L
  }
  if (anyDuplicated(variants)) invalid()
  seen <- character()
  while (at <= length(parts)) {
    key <- parts[at]
    if (nchar(key) != 1L || key %in% seen || at == length(parts)) invalid()
    if (key == "x") break
    seen <- c(seen, key)
    start <- at + 1L
    at <- start
    while (at <= length(parts) && nchar(parts[at]) > 1L) at <- at + 1L
    if (at == start) invalid()
    if (key == "u") {
      fields <- parts[start:(at - 1L)]
      keys <- which(nchar(fields) == 2L)
      if (anyDuplicated(fields[keys])) invalid()
      nu <- match("nu", fields)
      if (!is.na(nu)) {
        if (nu == length(fields) || nchar(fields[nu + 1L]) < 3L) invalid()
        numbering <- fields[nu + 1L]
      }
    }
  }
  core <- paste(c(language, script, region), collapse = "-")
  list(tag = paste(c(core, suffix), collapse = "-"), core = core,
       base = paste(c(core, variants), collapse = "-"), language = language,
       script = script, region = region, suffix = suffix, numbering = numbering)
}

# Likely subtags supply defaults only where the author omitted script/region.
locale_likely <- function(parts) {
  combine <- function(...) paste(c(...), collapse = "-")
  keys <- c(parts$core, combine(parts$language, parts$script),
            combine(parts$language, parts$region), parts$language,
            combine("und", parts$script), combine("und", parts$region), "und")
  values <- unname(cldr_forma$likely[keys])
  likely <- strsplit(values[which(!is.na(values))[1L]], "-", fixed = TRUE)[[1L]]
  list(script = if (is.null(parts$script)) likely[2L] else parts$script,
       region = if (is.null(parts$region)) likely[3L] else parts$region)
}

locale_number_resource <- function(parts) {
  likely <- locale_likely(parts)
  keys <- unique(c(parts$base, parts$core, paste(parts$language, likely$script, likely$region, sep = "-"),
                   paste(parts$language, likely$region, sep = "-"),
                   paste(parts$language, likely$script, sep = "-"), parts$language, "en"))
  keys[match(TRUE, keys %in% names(cldr_forma$default))]
}

locale_numeric_profile <- function(parts) {
  resource <- locale_number_resource(parts)
  system <- parts$numbering
  legacy_ar <- parts$core == "ar"
  if (is.null(system)) system <- if (legacy_ar) "arab" else cldr_forma$default[[resource]]
  if (!system %in% names(cldr_forma$digits)) {
    stop("Unsupported numbering system '", system, "'. Use a positional decimal system.")
  }
  # A requested digit set can be used with a locale whose CLDR record only
  # lists Latin symbols. For arab/arabext, use their standard number symbols.
  keys <- paste(resource, c(system, cldr_forma$default[[resource]]), sep = "/")
  match_id <- unname(cldr_forma$profile_id[keys])
  profile <- cldr_forma$profiles[match_id[which(!is.na(match_id))[1L]], , drop = FALSE]
  if (is.na(match_id[1L]) && system %in% c("arab", "arabext")) {
    profile$group <- "\u066c"
    profile$decimal <- "\u066b"
    profile$percent <- "\u066a"
  }
  # The original bare Arabic chart profile used Arabic-Indic digits and
  # unmarked punctuation. Region-specific Arabic profiles keep CLDR marks.
  if (legacy_ar) {
    profile$percent <- gsub("[\u061c\u200e\u200f]", "", profile$percent)
    profile$minus <- gsub("[\u061c\u200e\u200f]", "", profile$minus)
  }
  list(profile = profile, digits = cldr_forma$digits[[system]])
}

locale_group_integer <- function(x, pattern, group, minimum) {
  blocks <- strsplit(pattern, ",", fixed = TRUE)[[1L]]
  if (length(blocks) == 1L) return(x)
  primary <- nchar(blocks[length(blocks)])
  secondary <- if (length(blocks) > 2L) nchar(blocks[length(blocks) - 1L]) else primary
  use <- nchar(x) >= primary + minimum
  if (!any(use)) return(x)
  last <- nchar(x[use]) - primary
  head <- substr(x[use], 1L, last)
  tail <- substr(x[use], last + 1L, nchar(x[use]))
  separator <- paste0("(?<=[0-9])(?=([0-9]{", secondary, "})+$)")
  x[use] <- paste0(gsub(separator, group, head, perl = TRUE), group, tail)
  x
}

#' Format chart values without changing the session locale
#'
#' Use [locale_info()] to set independent number, percent and date conventions.
#' Digit grouping, separators, percent sign placement and decimal digit sets
#' use offline Unicode CLDR 48.0.0 data. A Unicode `u-nu` extension requests a
#' positional digit set. The bare `"ar"` chart profile retains its Arabic-Indic
#' digits and unmarked punctuation. Regional Arabic tags use CLDR conventions.
#' @param x Numeric vector, or a Date/POSIXt vector for dates.
#' @param type Either `"number"`, `"percent"` or `"date"`. Percent input is a proportion.
#' @param lang Optional formatting tag such as `"de-CH"`. Supply either `lang`
#'   or `locale`. The default is English.
#' @param digits Decimal places from zero to 15. Numbers show up to two decimal
#'   places by default and percentages up to one. Explicit digits keep trailing zeros.
#' @param date_format ICU date pattern or style for [stringi::stri_datetime_format()].
#' @param tz Time zone for Date/POSIXt formatting.
#' @param locale Configuration returned by [locale_info()].
#' @return A character vector. Missing inputs remain missing.
#' @seealso [locale_info()], [locale_forma()].
#' @examples
#' forma_format(c(0.25, 0.875), "percent", "ar", digits = 1)
#' forma_format(as.Date("2026-11-26"), "date", "en-GB", date_format = "date_short")
#' fmt <- locale_info("zh", number_locale = "de-CH", percent_locale = "tr")
#' forma_format(c(1234.5, 2345), locale = fmt)
#' @export
forma_format <- function(x, type = c("number", "percent", "date"), lang = NULL,
                         digits = NULL, date_format = "date_medium", tz = "UTC", locale = NULL) {
  type <- match.arg(type)
  if (!is.null(locale)) {
    if (!inherits(locale, "forma_locale_info")) stop("locale must come from locale_info().")
    if (!is.null(lang)) stop("Specify either lang or locale.")
    lang <- locale[[paste0(type, "_locale")]]
  }
  parts <- locale_tag_parts(if (is.null(lang)) "en" else lang)
  if (type == "date") {
    if (!inherits(x, c("Date", "POSIXt"))) stop("Use Date or POSIXt values for dates.")
    if (!is_scalar_string(tz) || !nzchar(tz)) stop("Specify a time zone in tz.")
    time <- if (inherits(x, "Date")) {
      as.POSIXct(format.Date(x, "%Y-%m-%d"), format = "%Y-%m-%d", tz = tz)
    } else x
    icu_locale <- locale_date_icu(parts)
    if (Sys.info()[["sysname"]] == "Darwin") {
      probe <- stringi::stri_datetime_format(.POSIXct(0, "UTC"), "yyyy-MM-dd",
                                             tz = "UTC", locale = "en_US")
      if (!identical(probe, "1970-01-01")) {
        return(mac_date_format(time, date_format, tz, icu_locale))
      }
    }
    return(stringi::stri_datetime_format(time, date_format, tz = tz, locale = icu_locale))
  }
  if (!is.numeric(x) || any(is.infinite(x))) stop("Use finite numeric values or NA.")
  fixed <- !is.null(digits)
  if (!fixed) digits <- if (type == "percent") 1L else 2L
  if (!is_finite_scalar(digits) || digits != floor(digits) || digits < 0 || digits > 15) {
    stop("digits must be an integer from 0 to 15.")
  }
  if (type == "percent") x <- x * 100
  if (any(is.infinite(x))) stop("Percentage exceeds the numeric range.")
  result <- rep(NA_character_, length(x))
  use <- which(!is.na(x))
  settings <- locale_numeric_profile(parts)
  if (!length(use)) return(result)
  profile <- settings$profile
  pattern <- if (type == "number") profile$decimal_pattern else profile$percent_pattern
  patterns <- strsplit(pattern, ";", fixed = TRUE)[[1L]]
  decimal_token <- "[#0,]+(\\.[#0]+)?"
  token <- regmatches(patterns[1L], regexpr(decimal_token, patterns[1L]))
  raw <- formatC(abs(x[use]), format = "f", width = 1L, digits = digits, decimal.mark = ".")
  integer <- sub("\\..*$", "", raw)
  integer <- locale_group_integer(integer, sub("\\..*$", "", token), profile$group,
                                  profile$grouping_min)
  fraction <- if (digits > 0L) sub("^[0-9]+\\.", "", raw) else rep("", length(raw))
  if (!fixed) fraction <- sub("0+$", "", fraction)
  value <- paste0(integer, ifelse(nzchar(fraction), profile$decimal, ""), fraction)
  value <- stringi::stri_trans_char(value, "0123456789", settings$digits)
  affix <- function(pattern, value) {
    pattern <- gsub("%", profile$percent, pattern, fixed = TRUE)
    pattern <- gsub("-", profile$minus, pattern, fixed = TRUE)
    token <- regexpr(decimal_token, pattern)
    paste0(substr(pattern, 1L, token - 1L), value,
           substring(pattern, token + attr(token, "match.length")))
  }
  labels <- affix(patterns[1L], value)
  neg <- x[use] < 0
  if (any(neg)) {
    labels[neg] <- if (length(patterns) > 1L) affix(patterns[2L], value[neg]) else
      paste0(profile$minus, labels[neg])
  }
  result[use] <- labels
  result
}

locale_date_icu <- function(parts) {
  languages <- sub("_.*$", "", stringi::stri_locale_list())
  # Avoid a fallback to the machine's default locale for unknown languages.
  tag <- if (parts$language %in% languages) parts$tag else "en"
  stringi::stri_locale_info(tag)$Name
}

#' Inspect a chart's display language and regional settings
#'
#' A chart can display Chinese text, format numbers in German and use British
#' English dates. All settings are local to the chart. The language chosen
#' for a paragraph guides shaping and wrapping. It leaves axes, ordering and
#' statistical calculations under the author's control.
#'
#' @param lang Display language in BCP 47 form. Language, optional script,
#'   region, variants and extensions are accepted. Use Unicode locale IDs,
#'   e.g. `"zh-Hant"` or `"en-Latn-GB"`. Legacy grandfathered, extlang and private-only
#'   forms need their modern language equivalent.
#' @param region Optional territory such as `"GB"` or `"419"` to substitute in
#'   the language's formatting tag. A full tag such as `"de-DE"` selects both
#'   the formatting language and the region. The display tag stays unchanged.
#' @param number_locale,date_locale Independent formatting tags. Each defaults
#'   to the regional tag derived from `lang` and `region`.
#' @param font_family Requested local font or generic family. Use [font_check()]
#'   to inspect actual glyph coverage and fallback on the rendering host.
#' @param text_direction One of `"auto"`, `"ltr"` and `"rtl"`. Auto resolves a
#'   paragraph base direction from its explicit or likely script.
#' @param break_locale Locale for ICU line breaking. Defaults to `lang`.
#' @param percent_locale Percentage formatting tag. Defaults to `number_locale`.
#' @return A named `forma_locale_info` list containing the display tag,
#'   resolved script, formatting region, formatting and line-break tags, font
#'   request and paragraph direction. `number_resource` and `percent_resource`
#'   identify the chosen CLDR data. `icu_date_locale` is the locale passed to
#'   ICU's date formatter. It can internally inherit region patterns.
#' @details Number and script metadata use bundled Unicode CLDR 48.0.0 data.
#'   For a missing number resource, the resolver tries the likely script and
#'   territory, then the same language, then English. ICU handles date patterns
#'   and calendars. For an unknown date language ggforma explicitly uses English.
#' @references [Unicode CLDR JSON 48.0.0](https://github.com/unicode-org/cldr-json/tree/48.0.0),
#'   [stringi locale identifiers](https://stringi.gagolewski.com/rapi/about_locale.html).
#' @seealso [forma_format()], [locale_forma()].
#' @examples
#' loc <- locale_info("zh-Hans", number_locale = "de-DE", date_locale = "en-GB")
#' forma_format(12345.5, locale = loc)
#' locale_info("az-Arab")$text_direction
#' @export
locale_info <- function(lang = "en", region = NULL, number_locale = NULL,
                        date_locale = NULL, font_family = "sans", text_direction = "auto",
                        break_locale = NULL, percent_locale = NULL) {
  display <- locale_tag_parts(if (is.null(lang)) "en" else lang)
  likely <- locale_likely(display)
  regional <- display
  if (!is.null(region)) {
    if (!is_scalar_string(region)) stop("region must be a territory or language-region tag.")
    if (grepl("^([A-Za-z]{2}|[0-9]{3})$", region)) {
      regional <- locale_tag_parts(paste(c(display$language, display$script, toupper(region),
                                           display$suffix), collapse = "-"))
    } else {
      regional <- locale_tag_parts(region)
      if (is.null(regional$region)) stop("The regional tag must include a territory.")
    }
  }
  num <- if (is.null(number_locale)) regional else locale_tag_parts(number_locale)
  pct <- if (is.null(percent_locale)) num else locale_tag_parts(percent_locale)
  date <- if (is.null(date_locale)) regional else locale_tag_parts(date_locale)
  brk <- if (is.null(break_locale)) display else locale_tag_parts(break_locale)
  if (!is_scalar_string(font_family) || !nzchar(font_family)) stop("Specify a font_family.")
  if (!is_scalar_string(text_direction) || !text_direction %in% c("auto", "ltr", "rtl")) {
    stop("text_direction must be auto, ltr or rtl.")
  }
  if (text_direction == "auto") {
    text_direction <- if (likely$script %in% cldr_forma$rtl_scripts) "rtl" else "ltr"
  }
  structure(list(lang = display$tag, language = display$language, script = likely$script,
                 region = locale_likely(regional)$region, number_locale = num$tag,
                 percent_locale = pct$tag, date_locale = date$tag, font_family = font_family,
                 text_direction = text_direction, break_locale = brk$tag,
                 number_resource = locale_number_resource(num),
                 percent_resource = locale_number_resource(pct),
                 icu_date_locale = locale_date_icu(date)),
            class = "forma_locale_info")
}
