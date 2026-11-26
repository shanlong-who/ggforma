#' Build an offline display dictionary
#'
#' Each row identifies one label by its context, stable ID and language.
#' The column named \code{variable} holds the context for compatibility with
#' [forma_labels()]. A data frame may use \code{context} as an alias.
#' Different keys may share a display label. Metadata describes who supplied
#' the wording and its review status. These fields accept project-specific,
#' non-empty text. Supplying a dictionary never changes the built-in table.
#'
#' @param x A table with \code{variable}, \code{id}, \code{lang} and
#'   \code{label}, or a named character vector of labels keyed by ID. Omit
#'   this argument to retrieve the built-in statistical terms.
#' @param lang Language tag for a named vector, e.g. \code{"zh-Hans"}.
#' @param context Context for a named vector, e.g. a variable name, a plot
#'   component or \code{"stat"} for ggforma statistical terms.
#' @param source Source of the wording when the input lacks this column.
#' @param review_status Review status when the input lacks this column.
#' @details The seed dictionary contains eight IDs in the \code{stat} context:
#'   count, percentage, observed, expected, residual, total, source and pearson_residual. Its
#'   English, Chinese, Japanese, Korean and Arabic rows are AI-assisted
#'   drafts pending editorial and fluent-reader review.
#'   Supply reviewed entries to override individual terms.
#'
#'   For CSV exchange, use \code{utils::write.csv(d, path, row.names = FALSE,
#'   fileEncoding = "UTF-8")}. Read with \code{utils::read.csv(path,
#'   fileEncoding = "UTF-8", colClasses = "character", na.strings = character())}
#'   and call \code{forma_dictionary()} to validate. These options preserve
#'   leading zeros, literal "NA" keys, metadata and multilingual labels.
#' @return A data frame with character columns \code{variable}, \code{id},
#'   \code{lang}, \code{label}, \code{source} and \code{review_status}.
#' @seealso [forma_translate()], [locale_forma()].
#' @examples
#' terms <- forma_dictionary()
#' sites <- forma_dictionary(c(N = "North", S = "South"),
#'                           lang = "en", context = "site",
#'                           source = "Site registry", review_status = "reviewed")
#' forma_translate(c("N", "S"), "en-GB", "site", sites)
#' @export
forma_dictionary <- function(x = NULL, lang = NULL, context = "stat",
                             source = "user", review_status = "unreviewed") {
  if (is.null(x)) return(translation_terms)
  if (is.character(x) && !is.object(x) && !is.matrix(x)) {
    if (is.null(names(x)) || is.null(lang) || !is_scalar_string(context) || !nzchar(context)) {
      stop("A named label vector requires ID names, one context and one language tag.", call. = FALSE)
    }
    code <- forma_language(lang)
    x <- data.frame(variable = rep(context, length(x)), id = names(x),
                    lang = rep(code, length(x)), label = unname(x))
  }
  if (!is.data.frame(x) || anyDuplicated(names(x))) {
    stop("Use a dictionary data frame with unique column names or a named character vector.", call. = FALSE)
  }
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  if ("context" %in% names(x)) {
    if ("variable" %in% names(x) && !identical(as.character(x$variable), as.character(x$context))) {
      stop("Dictionary context and variable columns disagree.", call. = FALSE)
    }
    x$variable <- x$context
  }
  required <- c("variable", "id", "lang", "label")
  if (!all(required %in% names(x))) {
    stop("Dictionary needs variable (or context), id, lang and label columns.", call. = FALSE)
  }
  for (field in c("source", "review_status")) {
    if (!field %in% names(x)) {
      fallback <- if (field == "source") source else review_status
      if (!is_scalar_string(fallback) || !nzchar(trimws(fallback))) {
        stop("Supply a non-empty ", field, " value.", call. = FALSE)
      }
      x[[field]] <- rep(fallback, nrow(x))
    }
  }
  fields <- c(required, "source", "review_status")
  rows <- x[fields]
  for (field in fields) {
    value <- rows[[field]]
    if (!(is.character(value) || is.factor(value)) || anyNA(value)) {
      stop("Dictionary field '", field, "' must contain non-missing text.", call. = FALSE)
    }
    rows[[field]] <- as.character(value)
    if (field != "label" && any(!nzchar(trimws(rows[[field]])))) {
      stop("Dictionary field '", field, "' contains an empty value.", call. = FALSE)
    }
  }
  tags <- unique(rows$lang)
  rows$lang <- vapply(tags, forma_language, character(1), USE.NAMES = FALSE)[match(rows$lang, tags)]
  if (anyDuplicated(rows[c("variable", "id", "lang")])) {
    stop("Duplicate dictionary entries for a context, ID and language.", call. = FALSE)
  }
  rownames(rows) <- NULL
  rows
}

translation_terms <- local({
  ids <- c("count", "percentage", "observed", "expected", "residual", "total", "source",
           "pearson_residual")
  labels <- list(
    en = c("Count", "Percentage", "Observed", "Expected", "Residual", "Total", "Source", "Pearson residual"),
    zh = c("\u8ba1\u6570", "\u767e\u5206\u6bd4", "\u89c2\u6d4b\u503c", "\u671f\u671b\u503c", "\u6b8b\u5dee", "\u5408\u8ba1", "\u6765\u6e90", "\u76ae\u5c14\u900a\u6b8b\u5dee"),
    ja = c("\u5ea6\u6570", "\u767e\u5206\u7387", "\u89b3\u6e2c\u5024", "\u671f\u5f85\u5024", "\u6b8b\u5dee", "\u5408\u8a08", "\u51fa\u5178", "\u30d4\u30a2\u30bd\u30f3\u6b8b\u5dee"),
    ko = c("\ube48\ub3c4", "\ubc31\ubd84\uc728", "\uad00\uce21\uac12", "\uae30\ub313\uac12", "\uc794\ucc28", "\ud569\uacc4", "\ucd9c\ucc98", "\ud53c\uc5b4\uc2a8 \uc794\ucc28"),
    ar = c("\u0627\u0644\u0639\u062f\u062f", "\u0627\u0644\u0646\u0633\u0628\u0629 \u0627\u0644\u0645\u0626\u0648\u064a\u0629", "\u0627\u0644\u0642\u064a\u0645\u0629 \u0627\u0644\u0645\u0634\u0627\u0647\u062f\u0629", "\u0627\u0644\u0642\u064a\u0645\u0629 \u0627\u0644\u0645\u062a\u0648\u0642\u0639\u0629",
           "\u0627\u0644\u0628\u0627\u0642\u064a", "\u0627\u0644\u0645\u062c\u0645\u0648\u0639", "\u0627\u0644\u0645\u0635\u062f\u0631", "\u0628\u0627\u0642\u064a \u0628\u064a\u0631\u0633\u0648\u0646")
  )
  data.frame(variable = "stat", id = rep(ids, times = length(labels)),
             lang = rep(names(labels), each = length(ids)), label = unlist(labels, use.names = FALSE),
             source = "ggforma AI-assisted seed glossary", review_status = "provisional")
})

translation_lookup <- function(keys, context, lang, dictionary, builtins = TRUE) {
  rows <- if (is.null(dictionary)) translation_terms[FALSE, ] else forma_dictionary(dictionary)
  rows$origin <- rep("user", nrow(rows))
  if (builtins) {
    builtin <- translation_terms
    builtin$origin <- "builtin"
    rows <- rbind(rows, builtin)
  }
  n <- length(keys)
  context <- rep_len(context, n)
  blank <- rep(NA_character_, n)
  result <- data.frame(id = keys, context = context, lang = rep(if (is.null(lang)) NA_character_ else lang, n),
                       matched_lang = blank, label = keys, origin = blank, source = blank,
                       review_status = blank, status = rep("missing", n))
  if (is.null(lang)) result$status[] <- "disabled"
  result$status[is.na(keys)] <- "missing_input"
  if (is.null(lang) || !n || !nrow(rows)) return(result)
  parts <- strsplit(lang, "-", fixed = TRUE)[[1L]]
  tags <- vapply(rev(seq_along(parts)), function(i) paste(parts[seq_len(i)], collapse = "-"), character(1))
  for (scope in unique(context)) {
    for (tag in tags) {
      open <- which(context == scope & result$status == "missing")
      if (!length(open)) break
      candidates <- rows[rows$variable == scope & rows$lang == tag, , drop = FALSE]
      found <- match(keys[open], candidates$id)
      use <- !is.na(found)
      take <- open[use]
      if (!length(take)) next
      result[take, c("label", "origin", "source", "review_status")] <-
        candidates[found[use], c("label", "origin", "source", "review_status"), drop = FALSE]
      result$matched_lang[take] <- tag
      result$status[take] <- if (tag == lang) "exact" else "fallback"
    }
  }
  result
}

#' Translate display keys offline
#'
#' Resolve whole keys after computing chart statistics. This function never
#' searches and replaces words inside free text, code, formulas or markup.
#' Contexts separate categories, axis labels, titles and statistical terms.
#' The exact language is tried first, followed by each parent tag. At each
#' tag, user entries take precedence over built-in entries for the same key.
#'
#' @param x Stable character IDs or a factor. Formula, expression, symbol and
#'   call objects are returned verbatim when diagnostics are off. An
#'   \code{I()} character vector is also protected. For character input that
#'   contains source code, a formula or markup, set \code{type} explicitly.
#' @param lang One language tag, or \code{NULL} to keep the input labels.
#' @param context One context, or one per ID. The default \code{"stat"}
#'   selects the built-in statistical terms.
#' @param dictionary An optional local table accepted by [forma_dictionary()].
#' @param missing What to do with an unmatched text key: keep the ID, warn and
#'   keep the ID, raise an error, or return a missing label (\code{"NA"}).
#'   An input \code{NA} stays missing.
#' @param diagnostics Return a row per key with the requested and matched tag,
#'   label, origin, source, review status and match status. For protected R
#'   expressions the diagnostic label is a printable representation.
#' @param type One of \code{"text"}, \code{"formula"}, \code{"code"} or
#'   \code{"markup"}, or one per input. Only text keys are looked up.
#' @return A character vector in input order, the original protected object,
#'   or a diagnostic data frame. Match statuses are \code{exact},
#'   \code{fallback}, \code{missing}, \code{missing_input},
#'   \code{protected} and \code{disabled}.
#' @seealso [forma_dictionary()], [forma_labels()].
#' @examples
#' forma_translate(c("observed", "expected"), "ja")
#' forma_translate(c("count", "absent"), "ar-EG", diagnostics = TRUE)
#' forma_translate(expression(sqrt(x)), "ar")
#' @export
forma_translate <- function(x, lang = NULL, context = "stat", dictionary = NULL,
                            missing = c("keep", "warn", "error", "NA"),
                            diagnostics = FALSE, type = "text") {
  missing <- match.arg(missing)
  lang <- forma_language(lang)
  if (!is.logical(diagnostics) || length(diagnostics) != 1L || is.na(diagnostics)) {
    stop("diagnostics must be TRUE or FALSE.", call. = FALSE)
  }
  object <- is.expression(x) || is.language(x) || inherits(x, "AsIs")
  if (object && !diagnostics) return(x)
  if (is.expression(x)) {
    keys <- vapply(as.list(x), deparse1, character(1), USE.NAMES = FALSE)
  } else if (is.language(x)) {
    keys <- deparse1(x)
  } else {
    if (!(is.character(x) || is.factor(x)) || !is.null(dim(x))) {
      stop("Provide character or factor display IDs, or a protected expression.", call. = FALSE)
    }
    keys <- as.character(x)
  }
  n <- length(keys)
  if (!is.character(context) || !length(context) %in% c(1L, n) ||
      anyNA(context) || any(!nzchar(trimws(context)))) {
    stop("Supply one non-empty context per key or one shared context.", call. = FALSE)
  }
  if (!is.character(type) || !length(type) %in% c(1L, n) ||
      any(!type %in% c("text", "formula", "code", "markup"))) {
    stop("Supply a valid text, formula, code or markup type for each key.", call. = FALSE)
  }
  skip <- rep_len(if (object) "code" else type, n) != "text"
  lookups <- keys
  lookups[skip] <- NA_character_
  info <- translation_lookup(lookups, context, lang, dictionary)
  info$id[skip] <- keys[skip]
  info$label[skip] <- keys[skip]
  info$status[skip & !is.na(keys)] <- "protected"
  absent <- info$status == "missing"
  if (any(absent)) {
    if (missing == "NA") info$label[absent] <- NA_character_
    if (missing %in% c("warn", "error")) {
      examples <- unique(paste0(info$context[absent], "/", info$id[absent]))
      message <- paste0("Missing translation for ", lang, ": ", paste(examples, collapse = ", "), ".")
      if (missing == "error") stop(message, call. = FALSE)
      warning(message, call. = FALSE)
    }
  }
  if (diagnostics) return(info)
  labels <- info$label
  names(labels) <- names(x)
  labels
}
