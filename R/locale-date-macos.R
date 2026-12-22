# Select the backend before formatting even a probe date. An abort in
# the ICU date call cannot be handled by an R error handler.
date_formatter <- function(os = Sys.info()[["sysname"]]) {
  if (identical(os, "Darwin")) mac_date_format else stringi::stri_datetime_format
}

# Native macOS date formatting.
# Use Core Foundation's public formatter, including its locale and calendar
# rules. CFAbsoluteTime counts seconds from 2001-01-01T00:00:00Z.
mac_date_format <- function(time, format, tz, locale) {
  time <- as.numeric(as.POSIXct(time))
  format <- as.character(format)
  if (!length(time) || !length(format)) return(character())
  n <- max(length(time), length(format))
  if (n %% length(time) || n %% length(format)) {
    warning("Longer object length is not a multiple of shorter object length.")
  }
  patterns <- rep_len(format, n)
  seconds <- rep_len(time, n) - 978307200
  output <- rep(NA_character_, n)
  valid <- is.finite(seconds) & !is.na(patterns)
  if (!any(valid)) return(output)

  lib <- rdyncall::dynload("/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation")
  if (is.null(lib)) stop("Could not open Apple's Core Foundation date formatter.")
  symbol <- function(name) {
    addr <- rdyncall::dynsym(lib, name)
    if (is.null(addr)) stop("Core Foundation symbol unavailable: ", name)
    addr
  }
  call_cf <- function(name, signature, ...) rdyncall::dyncall(symbol(name), signature, ...)
  constant <- function(name) rdyncall::unpack(symbol(name), 0L, "p")
  release <- function(ref) call_cf("CFRelease", "p)v", ref)
  checked <- function(ref, what) {
    if (rdyncall::is.nullptr(ref)) stop("Core Foundation could not create ", what, ".")
    ref
  }
  utf8 <- 134217984L # kCFStringEncodingUTF8
  cf_string <- function(value) {
    checked(call_cf("CFStringCreateWithCString", "pZI)p", NULL, enc2utf8(value), utf8), "text")
  }
  read_string <- function(ref) {
    len <- call_cf("CFStringGetLength", "p)j", ref)
    buf <- raw(4 * len + 1)
    ok <- call_cf("CFStringGetCString", "ppjI)C", ref, buf, length(buf), utf8)
    if (ok == 0L) stop("Could not decode a formatted date.")
    end <- match(as.raw(0), buf)
    out <- rawToChar(buf[seq_len(end - 1L)])
    Encoding(out) <- "UTF-8"
    out
  }
  name <- cf_string(locale)
  on.exit(release(name), add = TRUE)
  loc <- checked(call_cf("CFLocaleCreate", "pp)p", NULL, name), "the requested locale")
  on.exit(release(loc), add = TRUE)
  zone_name <- cf_string(tz)
  on.exit(release(zone_name), add = TRUE)
  zone <- checked(call_cf("CFTimeZoneCreateWithName", "ppC)p", NULL, zone_name, 0L),
                  paste("time zone", tz))
  on.exit(release(zone), add = TRUE)

  format_group <- function(pattern, times) {
    style <- grepl("^(date|time|datetime)_(relative_)?(short|medium|long|full)$", pattern)
    fields <- strsplit(pattern, "_", fixed = TRUE)[[1L]]
    date_style <- time_style <- 0L
    if (style) {
      level <- match(fields[length(fields)], c("short", "medium", "long", "full"))
      if (fields[1L] != "time") date_style <- level
      if (fields[1L] != "date") time_style <- level
    }
    fmt <- checked(call_cf("CFDateFormatterCreate", "ppjj)p", NULL, loc, date_style,
                           time_style), "the date formatter")
    on.exit(release(fmt), add = TRUE)
    call_cf("CFDateFormatterSetProperty", "ppp)v", fmt, constant("kCFDateFormatterTimeZone"), zone)
    if (style && date_style > 0L && "relative" %in% fields) {
      call_cf("CFDateFormatterSetProperty", "ppp)v", fmt,
              constant("kCFDateFormatterDoesRelativeDateFormattingKey"), constant("kCFBooleanTrue"))
    } else if (!style) {
      spec <- cf_string(pattern)
      on.exit(release(spec), add = TRUE)
      call_cf("CFDateFormatterSetFormat", "pp)v", fmt, spec)
    }
    vapply(times, function(t) {
      ref <- checked(call_cf("CFDateFormatterCreateStringWithAbsoluteTime", "ppd)p",
                             NULL, fmt, t), "the formatted date")
      on.exit(release(ref))
      read_string(ref)
    }, character(1), USE.NAMES = FALSE)
  }
  for (pattern in unique(patterns[valid])) {
    at <- which(valid & patterns == pattern)
    output[at] <- format_group(pattern, seconds[at])
  }
  output
}
