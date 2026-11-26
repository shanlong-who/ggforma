# Language selection and numeric formatting operate after statistical computation.
forma_language <- function(lang) {
  if (is.null(lang)) return(NULL)
  tolower(locale_tag_parts(lang)$tag)
}

# ICU selects complex-context dictionaries by script. Use its root rules for
# these four languages and locale-specific tailoring elsewhere.
i18n_line_boundaries <- function(text, lang) {
  if (tolower(sub("[-_].*$", "", lang)) %in% c("lo", "th", "km", "my")) lang <- "root"
  stringi::stri_locate_all_boundaries(text, type = "line", locale = lang,
                                      omit_no_match = TRUE)[[1L]]
}

#' Resolve local display labels for stable category IDs
#'
#' The exact tag takes precedence over its parent tags. Unmatched IDs retain
#' their source text. A null language leaves the source text unchanged. Two IDs
#' can have the same displayed text. Only the original IDs belong in a data join
#' or a fill mapping.
#' @param ids A vector of category identifiers.
#' @param variable Single variable name to look up.
#' @param lang Optional language tag such as \code{"zh-Hans"}.
#' @param dictionary Optional data frame with character columns \code{variable},
#'   \code{id}, \code{lang} and \code{label}, unique by variable, ID and language.
#' @return A character vector in the input order.
#' @seealso [forma_translate()], [locale_forma()].
#' @examples
#' dict <- data.frame(variable = "site", id = "N", lang = "en", label = "North")
#' forma_labels(c("N", "S"), "site", "en-US", dict)
#' @export
forma_labels <- function(ids, variable, lang = NULL, dictionary = NULL) {
  keys <- as.character(ids)
  lang <- forma_language(lang)
  if (is.null(dictionary) || is.null(lang)) return(keys)
  if (!is_scalar_string(variable)) {
    stop("variable must be one column name.", call. = FALSE)
  }
  # A data column can itself be called "stat". Its IDs only use entries the
  # author supplied for that column, even when they resemble glossary terms.
  translation_lookup(keys, variable, lang, dictionary, builtins = FALSE)$label
}

# A facet labeller receives one column per strip variable and one row per
# panel. Replace only the strip text after ggplot2 has assigned the panel IDs.
i18n_facet_wrap <- function(variables, lang, dictionary) {
  labeller <- function(labels) {
    for (variable in names(labels)) {
      labels[[variable]] <- forma_labels(labels[[variable]], variable, lang, dictionary)
    }
    ggplot2::label_value(labels)
  }
  class(labeller) <- c("labeller", "function")
  ggplot2::facet_wrap(ggplot2::vars(!!!rlang::syms(variables)), labeller = labeller)
}

# Local aliases can refer to a font whose own family name is different.
font_family_available <- function(family, info) {
  name <- tolower(family)
  generic <- c("", "sans", "serif", "mono", "symbol")
  registered <- systemfonts::registry_fonts()$family
  family %in% c(generic, registered) | name == tolower(info$family) | name == tolower(info$name)
}

#' Inspect the actual fonts and glyphs selected for a label
#'
#' Shapes each complete string with the installed textshaping backend. Compare
#' the selected file and collection index for each glyph with the primary
#' matched face. Glyph ID zero indicates an unresolved glyph. A result concerns
#' this host and shaping backend. Device support and reading quality require a
#' rendered sample.
#' @param text Non-missing character strings.
#' @param family Requested local font family, or a generic family such as sans.
#' @param warn Issue an actionable warning for an absent family or missing glyph.
#' @return A data frame with glyph IDs, source clusters, actual font path and face
#'   index, primary font, family availability, fallback and missing-glyph flags.
#'   `resolved_family` names the physical family that supplied each glyph and
#'   `primary_index` identifies the primary face in a font collection. A
#'   registered family alias can select a face with a different physical name.
#'   Query installed faces with `systemfonts::system_fonts()` and registered
#'   families with `systemfonts::registry_fonts()`.
#' @seealso [forma_device_info()], [markup_grob()].
#' @examples
#' font_check("Quarter 1", "sans")
#' @export
font_check <- function(text, family = "sans", warn = TRUE) {
  if (!is.character(text) || !length(text) || anyNA(text) || any(!nzchar(text))) {
    stop("text must contain one or more non-empty strings.")
  }
  if (!is.character(family) || length(family) != 1L || is.na(family) ||
      !is.logical(warn) || length(warn) != 1L || is.na(warn)) stop("Check family and warn.")
  if (tolower(family) == "monospace") family <- "mono"
  if (tolower(family) == "sans-serif") family <- "sans"
  primary <- systemfonts::match_fonts(family)
  info <- systemfonts::font_info(path = primary$path, index = primary$index)
  available <- font_family_available(family, info)
  glyphs <- textshaping::shape_text(text, family = family)$shape
  normalize <- function(path) {
    path <- normalizePath(path, winslash = "/", mustWork = FALSE)
    if (.Platform$OS.type == "windows") tolower(path) else path
  }
  used <- normalize(glyphs$font_path)
  main <- normalize(primary$path[1L])
  result <- data.frame(label = text[glyphs$string_id], cluster = glyphs$glyph,
                       glyph = glyphs$index, path = glyphs$font_path,
                       index = glyphs$font_index, primary = rep(primary$path[1L], length(used)),
                       family_available = rep(available, length(used)),
                       fallback = used != main | glyphs$font_index != primary$index[1L],
                       missing = glyphs$index == 0)
  result$primary_index <- rep(primary$index[1L], nrow(result))
  result$resolved_family <- rep(info$family[1L], nrow(result))
  if (any(result$fallback)) {
    faces <- unique(result[result$fallback, c("path", "index")])
    for (i in seq_len(nrow(faces))) {
      face <- faces[i, ]
      selected <- result$path == face$path & result$index == face$index
      result$resolved_family[selected] <- systemfonts::font_info(path = face$path, index = face$index)$family
    }
  }
  if (warn && (!available || any(result$missing))) {
    warning("Requested family or glyph unavailable. Inspect path and missing; ",
            "choose an installed family covering the label or install a suitable local font.",
            call. = FALSE)
  }
  result
}
