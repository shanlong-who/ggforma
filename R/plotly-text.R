# Browser hover and text strings permit a small HTML subset. Escape literal
# input before adding the line break syntax understood by Plotly.js.
plotly_forma_escape <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&#34;", x, fixed = TRUE)
  gsub("'", "&#39;", x, fixed = TRUE)
}

plotly_forma_label <- function(x, format = "plain") {
  if (identical(format, "formula")) {
    return(vapply(x, plotly_forma_math, character(1), USE.NAMES = FALSE))
  }
  if (format %in% c("markdown", "mixed")) {
    style <- type_style("sans", 12, "black", "plain")
    return(vapply(x, function(label) {
      if (is.na(label)) return(NA_character_)
      runs <- if (format == "mixed") type_math_runs(as.character(label), style) else
        type_runs(as.character(label), style, "markdown")
      if (!nrow(runs)) return("")
      # Adjacent runs whose only changes are unsupported paints or fonts stay
      # in one logical browser string; Arabic letters can join across them.
      script <- sign(runs$shift)
      atom <- integer(nrow(runs))
      if (!is.null(runs$math)) {
        formulas <- lengths(runs$math) > 0L
        atom[formulas] <- which(formulas)
      }
      classes <- paste(runs$bold, runs$italic, runs$underline, runs$strike, script, atom)
      groups <- cumsum(c(TRUE, utils::tail(classes, -1L) != utils::head(classes, -1L)))
      pieces <- lapply(split(seq_len(nrow(runs)), groups), function(i) {
        at <- i[1L]
        text <- if (atom[at] > 0L) plotly_forma_math(runs$math[[at]]) else
          plotly_forma_label(paste0(runs$text[i], collapse = ""))
        tags <- c(if (runs$bold[at]) "b", if (runs$italic[at]) "i",
                  if (script[at] > 0) "sup",
                  if (script[at] < 0) "sub")
        for (tag in tags) text <- paste0("<", tag, ">", text, "</", tag, ">")
        if (runs$underline[at]) text <- paste0("<span style='text-decoration:underline'>", text, "</span>")
        if (runs$strike[at]) text <- paste0("<span style='text-decoration:line-through'>", text, "</span>")
        text
      })
      paste0(unlist(pieces, use.names = FALSE), collapse = "")
    }, character(1), USE.NAMES = FALSE))
  }
  gsub("\r\n?|\n", "<br>", plotly_forma_escape(x))
}

# Plotly expects at least one trace to assemble axes, even when every item in
# a layer is intentionally hidden. Its public blank geom draws an empty trace.
plotly_forma_blank <- function(data) {
  blank <- unique(as.data.frame(data)["PANEL"])
  class(blank) <- c("GeomBlank", "data.frame")
  blank
}

# Plotly uses a discrete guide's visible string as its legend toggle key. Keep
# duplicate translations distinguishable before Plotly builds its trace groups.
plotly_forma_fill_domain <- function(data, p) {
  domain <- data$fill_plotlyDomain
  if (is.null(domain)) return(data)
  scale <- p$scales$get_scales("fill")
  if (is.null(scale) || !scale$is_discrete()) return(data)
  ids <- if (is.factor(domain)) levels(domain) else unique(as.character(domain))
  labels <- as.character(scale$get_labels(ids))
  if (length(labels) != length(ids)) return(data)
  duplicate <- duplicated(labels) | duplicated(labels, fromLast = TRUE)
  labels[duplicate] <- paste0(labels[duplicate], " [", ids[duplicate], "]")
  data$fill_plotlyDomain <- factor(as.character(domain), levels = ids,
                                   labels = make.unique(plotly_forma_escape(labels)))
  data
}
