# Each row is a piece of logical text with inherited display attributes.
# Character indices throughout the pipeline refer to Unicode code points.
type_face <- function(face) {
  faces <- c("plain", "bold", "italic", "bold.italic")
  if (is.numeric(face) && length(face) == 1L && face %in% 1:4) face <- faces[face]
  match.arg(face, faces)
}

type_style <- function(family, size, colour, face) {
  face <- type_face(face)
  data.frame(text = "", family = family, size = size, colour = colour,
             bold = face %in% c("bold", "bold.italic"),
             italic = face %in% c("italic", "bold.italic"),
             underline = FALSE, strike = FALSE, shift = 0, stringsAsFactors = FALSE)
}

type_css <- function(style, css) {
  for (rule in trimws(strsplit(css, ";", fixed = TRUE)[[1L]])) {
    if (!nzchar(rule)) next
    pair <- trimws(strsplit(rule, ":", fixed = TRUE)[[1L]])
    if (length(pair) != 2L) stop("Malformed inline style: ", rule, call. = FALSE)
    value <- pair[2L]
    switch(pair[1L],
      color = {
        if (!grepl("^#[[:xdigit:]]{6}([[:xdigit:]]{2})?$", value)) {
          stop("Use a six- or eight-digit hex colour in markup.", call. = FALSE)
        }
        style$colour <- value
      },
      "font-size" = {
        if (!grepl("^[0-9]+(\\.[0-9]+)?pt$", value)) {
          stop("Use a positive size in pt.", call. = FALSE)
        }
        style$size <- as.numeric(sub("pt$", "", value))
        if (!is.finite(style$size) || style$size <= 0) stop("Font size must be positive.")
      },
      "font-family" = {
        style$family <- sub("^(['\"])(.*)\\1$", "\\2", value)
        if (!nzchar(style$family) || grepl("[,()<>]", style$family)) {
          stop("Specify one local font family.", call. = FALSE)
        }
      },
      "font-weight" = {
        if (!value %in% c("normal", "bold", "400", "700")) {
          stop("Supported font weights are normal (400) and bold (700).", call. = FALSE)
        }
        style$bold <- value %in% c("bold", "700")
      },
      "font-style" = {
        if (!value %in% c("normal", "italic")) stop("Use normal or italic font-style.")
        style$italic <- value == "italic"
      },
      "text-decoration" = {
        decorations <- strsplit(value, "[[:space:]]+")[[1L]]
        if (!all(decorations %in% c("none", "underline", "line-through")) ||
            ("none" %in% decorations && length(decorations) > 1L)) {
          stop("Use none, underline, line-through or both line decorations.")
        }
        style$underline <- "underline" %in% decorations
        style$strike <- "line-through" %in% decorations
      },
      stop("Unsupported inline style: ", pair[1L], call. = FALSE)
    )
  }
  style
}

type_runs <- function(label, style, format) {
  if (!is.character(label) || length(label) != 1L || is.na(label)) {
    stop("Supply one non-missing character label.", call. = FALSE)
  }
  label <- gsub("\r\n?", "\n", enc2utf8(label))
  if (format == "plain") {
    style$text <- label
    return(style)
  }
  html <- commonmark::markdown_html(label, hardbreaks = TRUE)
  html <- gsub("<br\\s*/?>\\n?", "<br/>", html, perl = TRUE, ignore.case = TRUE)
  tree <- xml2::read_xml(charToRaw(enc2utf8(paste0("<forma>", html, "</forma>"))),
                         options = "NONET")
  if (length(xml2::xml_ns(tree))) stop("Namespaces are outside the markup grammar.")
  chunks <- list()
  append_text <- function(text, style) {
    if (!nzchar(text)) return()
    style$text <- text
    chunks[[length(chunks) + 1L]] <<- style
  }
  visit <- function(node, style) {
    kind <- xml2::xml_type(node)
    if (kind == "text") return(append_text(xml2::xml_text(node), style))
    if (kind != "element") stop("Only text and inline elements are supported.")
    tag <- tolower(xml2::xml_name(node))
    attributes <- xml2::xml_attrs(node)
    if (length(attributes) && !(tag == "span" && identical(names(attributes), "style"))) {
      stop("Only the style attribute on a span is supported.", call. = FALSE)
    }
    if (tag == "br") return(append_text("\n", style))
    if (!tag %in% c("p", "span", "b", "strong", "i", "em", "u", "s", "del",
                    "code", "sup", "sub")) {
      stop("Unsupported markup tag <", tag, ">.", call. = FALSE)
    }
    if (length(attributes)) style <- type_css(style, unname(attributes))
    if (tag %in% c("strong", "b")) style$bold <- TRUE
    if (tag %in% c("em", "i")) style$italic <- TRUE
    if (tag == "u") style$underline <- TRUE
    if (tag %in% c("s", "del")) style$strike <- TRUE
    if (tag == "code") style$family <- "mono"
    if (tag %in% c("sup", "sub")) {
      style$shift <- style$shift + style$size * if (tag == "sup") 0.38 else -0.2
      style$size <- style$size * 0.72
    }
    for (child in xml2::xml_contents(node)) visit(child, style)
  }
  top <- xml2::xml_contents(tree)
  paragraph.count <- 0L
  for (node in top) {
    if (xml2::xml_type(node) == "text" && !nzchar(trimws(xml2::xml_text(node)))) next
    if (xml2::xml_type(node) == "element" && xml2::xml_name(node) == "p") {
      if (paragraph.count > 0L) append_text("\n\n", style)
      paragraph.count <- paragraph.count + 1L
    }
    visit(node, style)
  }
  if (!length(chunks)) return(style)
  do.call(rbind, chunks)
}

type_formula <- function(label) {
  if (is.character(label) && length(label) == 1L && !is.na(label)) {
    label <- parse(text = label, keep.source = FALSE)
  }
  if (!is.expression(label) || length(label) != 1L) stop("Supply one plotmath expression.")
  binary <- c("[", "^", "*", "/", "==", "!=", "<", ">", "<=", ">=",
              "%+-%", "%*%", "%.%", "%/%", "%~~%", "%~%", "%in%", "%->%",
              "frac", "over", "atop", "lim")
  unary <- c("(", "{", "hat", "bar", "dot", "tilde", "widehat", "widetilde",
             "plain", "bold", "italic", "bolditalic", "underline", "abs",
             "sin", "cos", "log", "exp", "P", "Pr", "E", "Var", "f", "F")
  arities <- c(stats::setNames(rep(list(2L), length(binary)), binary),
               stats::setNames(rep(list(1L), length(unary)), unary),
               list("+" = 1:2, "-" = 1:2, sum = 3L, integral = 3L, prod = 3L,
                    sqrt = 1:2, Cov = 2L))
  valid <- function(x) {
    if (is.symbol(x)) return(nzchar(as.character(x)))
    if (is.character(x)) return(length(x) == 1L && !is.na(x))
    if (is.numeric(x)) return(length(x) == 1L && is.finite(x))
    if (!is.call(x) || !is.symbol(x[[1L]])) return(FALSE)
    args <- as.list(x)[-1L]
    op <- as.character(x[[1L]])
    arity <- if (op %in% c("list", "paste")) length(args) > 0L else length(args) %in% arities[[op]]
    arity && is.null(names(args)) &&
      all(vapply(args, valid, logical(1)))
  }
  if (!valid(label[[1L]])) stop("Expression outside the supported plotmath grammar.")
  label
}
