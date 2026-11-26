# Protect formulas before CommonMark handles characters such as * and <.
# Temporary tokens are enclosed in spans, so the markup parser gives each its
# own run with the correct inherited style. No expression is evaluated.
type_math_runs <- function(label, style) {
  if (!is.character(label) || length(label) != 1L || is.na(label)) {
    stop("Supply one non-missing character label.", call. = FALSE)
  }
  label <- gsub("\r\n?", "\n", enc2utf8(label))
  prefix <- "FormaInlineMath"
  repeat {
    objects <- list()
    protect <- function(source) {
      if (!nzchar(trimws(source))) stop("A math delimiter needs an expression.")
      objects[[length(objects) + 1L]] <<- type_formula(source)
      paste0("<span>", prefix, length(objects), "Q</span>")
    }
    runs <- type_runs(type_math_tokenize(label, protect), style, "markdown")
    runs$math <- vector("list", nrow(runs))
    if (!length(objects)) return(runs)
    tokens <- paste0(prefix, seq_along(objects), "Q")
    ids <- match(runs$text, tokens)
    found <- !is.na(ids)
    if (identical(ids[found], seq_along(objects))) {
      runs$text[found] <- "\uFFFC"
      runs$math[found] <- objects
      return(runs)
    }
    # An author can supply a token literally, even via a numeric entity.
    if (anyDuplicated(ids[found])) {
      prefix <- paste0(prefix, "Q")
    } else {
      stop("Place math only in the text content of supported markup elements.")
    }
  }
}

type_math_tokenize <- function(label, protect) {
  if (!grepl("$", label, fixed = TRUE)) return(label)
  # PCRE skips escaped punctuation, code spans and quoted HTML attributes.
  # Start a new prose scan after each formula so '<' inside math stays math.
  code.tag <- "(?s:<code[[:space:]]*>.*?</code[[:space:]]*>)"
  # CommonMark allows newlines inside a code span but closes a paragraph at a
  # blank line. Backticks on opposite sides of that boundary stay literal.
  code.span <- "(?s:(?<!`)(`+)(?!`)(?:(?!\n[ \t]*\n).)*?(?<!`)\\1(?!`))"
  tag <- "</?[A-Za-z][A-Za-z0-9-]*(?:[[:space:]]+(?:[^>\"']|\"[^\"]*\"|'[^']*')*)?/?>"
  prose <- paste0("(?:\\\\.|", code.tag, "|", code.span, "|", tag,
                  ")(*SKIP)(*F)|\\$")
  cursor <- 1L
  parts <- character()
  repeat {
    found <- regexpr(prose, substring(label, cursor), perl = TRUE, ignore.case = TRUE)
    if (found[1L] < 0L) break
    start <- cursor + as.integer(found) - 1L
    parts <- c(parts, substr(label, cursor, start - 1L))
    if (substr(label, start + 1L, start + 1L) == "$") {
      if (!grepl("(?:^|\n)[ \t]*\\z", substr(label, 1L, start - 1L), perl = TRUE)) {
        stop("Put a block math expression on its own line.", call. = FALSE)
      }
      tail <- substring(label, start + 2L)
      first <- sub("\n(?s:.*)\\z", "", tail, perl = TRUE)
      if (!nzchar(trimws(first))) {
        remaining <- substring(tail, nchar(first) + 2L)
        closing <- regexpr("(?m)^[ \t]*\\$\\$[ \t]*$", remaining, perl = TRUE)
        if (closing < 0L) stop("Unclosed block math delimiter ($$).", call. = FALSE)
        source <- substr(remaining, 1L, closing - 1L)
        consumed <- nchar(first) + as.integer(closing) + attr(closing, "match.length")
      } else {
        if (!endsWith(trimws(first), "$$")) stop("Put block math delimiters on their own line.")
        source <- sub("\\$\\$[ \t]*$", "", first)
        consumed <- nchar(first)
      }
      parts <- c(parts, protect(source))
      cursor <- start + 2L + consumed
      next
    }
    tail <- sub("\n(?s:.*)\\z", "", substring(label, start + 1L), perl = TRUE)
    # A quoted string is one R token and can contain a literal dollar.
    end <- regexpr("^(?:[^$\"'\\\\]|\"(?:[^\"\\\\]|\\\\.)*\"|'(?:[^'\\\\]|\\\\.)*'|\\\\.)*\\$",
                   tail, perl = TRUE)
    if (end[1L] < 0L) {
      stop("Unclosed inline math delimiter ($). Escape literal dollars with a backslash.")
    }
    consumed <- attr(end, "match.length")
    parts <- c(parts, protect(substr(tail, 1L, consumed - 1L)))
    cursor <- start + consumed + 1L
  }
  paste0(c(parts, substring(label, cursor)), collapse = "")
}

# Use the same bottom-justified grob for device measurement and drawing.
# The baseline in the paragraph sits exactly 'descent' big points above it.
type_math_box <- function(expr, style) {
  face <- 1L + as.integer(style$bold) + 2L * as.integer(style$italic)
  if (face > 1L) {
    # plotmath applies these operators to identifiers. Some devices ignore
    # gpar(fontface=...) when interpreting a mathematical expression.
    wrapper <- c("plain", "bold", "italic", "bolditalic")[face]
    expr <- as.expression(list(call(wrapper, expr[[1L]])))
  }
  origin <- grid::unit(0, "bigpts")
  gp <- grid::gpar(fontfamily = style$family, fontsize = style$size,
                   fontface = face, col = style$colour)
  grob <- grid::textGrob(expr, x = origin, y = origin, hjust = 0, vjust = 0, gp = gp)
  list(grob = grob,
       width = grid::convertWidth(grid::grobWidth(grob), "bigpts", valueOnly = TRUE),
       ascent = grid::convertHeight(grid::grobAscent(grob), "bigpts", valueOnly = TRUE),
       descent = grid::convertHeight(grid::grobDescent(grob), "bigpts", valueOnly = TRUE))
}
