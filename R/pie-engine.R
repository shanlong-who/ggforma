# All pie layers use radians measured clockwise from the positive y axis.
pie_scalar <- function(x, name, lower = -Inf, upper = Inf) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
      x < lower || x > upper) {
    stop(name, " must be one finite number in the supported range.", call. = FALSE)
  }
  x
}

pie_check_weights <- function(weight) {
  if (!is.numeric(weight) || !is.null(dim(weight)) ||
      any(!is.finite(weight)) || any(weight < 0)) {
    stop("Pie weights must be finite, non-negative numbers, including zero.", call. = FALSE)
  }
}

pie_settings <- function(start, direction, order, x0, y0, r, r0, explode, gap,
                         label_radius, lang, dictionary = NULL, variable = "slice",
                         label = "percent", min_fraction = 0, label_format = "plain") {
  pie_scalar(start, "start")
  if (!is.numeric(direction) || length(direction) != 1L || !direction %in% c(-1, 1)) {
    stop("direction must be 1 (clockwise) or -1 (counterclockwise).", call. = FALSE)
  }
  if (abs(abs((start + direction * 2 * pi) - start) - 2 * pi) > 1e-10) {
    stop("Starting angle loses a full turn to rounding. Reduce start modulo 2*pi.",
         call. = FALSE)
  }
  if (!is.character(order) || !length(order) || anyNA(order) || anyDuplicated(order)) {
    stop("order must be a sorting policy or a vector of distinct category IDs.", call. = FALSE)
  }
  defaults <- list(x0 = x0, y0 = y0, r = r, r0 = r0, explode = explode)
  for (name in names(defaults)) pie_scalar(defaults[[name]], name)
  pie_scalar(gap, "gap", 0, 2 * pi)
  pie_scalar(label_radius, "label_radius", 0)
  pie_scalar(min_fraction, "min_fraction", 0, 1)
  list(start = start, direction = direction, order = order, defaults = defaults,
       gap = gap, label_radius = label_radius, lang = lang, dictionary = dictionary,
       variable = variable, label = label, min_fraction = min_fraction,
       label_format = label_format)
}

pie_positions <- function(d, settings) {
  for (name in names(settings$defaults)) {
    if (is.null(d[[name]])) d[[name]] <- rep(settings$defaults[[name]], nrow(d))
    if (!is.numeric(d[[name]]) || any(!is.finite(d[[name]]))) {
      stop("Pie ", name, " must be numeric and finite.", call. = FALSE)
    }
  }
  if (any(d$r <= 0 | d$r0 < 0 | d$r0 >= d$r)) {
    stop("Each pie must have 0 <= r0 < r.", call. = FALSE)
  }
  if (any(d$explode < 0)) stop("explode must be non-negative.", call. = FALSE)
  d
}

pie_levels <- function(slice, policy) {
  observed <- unique(as.character(slice))
  levels <- if (is.factor(slice)) levels(slice) else observed
  levels <- levels[levels %in% observed]
  if (identical(policy, "levels")) return(levels)
  if (identical(policy, "data")) return(observed)
  if (identical(policy, "legacy")) {
    if (!is.factor(slice)) levels <- sort(observed)
    return(rev(levels))
  }
  if (!all(observed %in% policy)) {
    stop("Explicit order must include every observed category ID.", call. = FALSE)
  }
  policy[policy %in% observed]
}

pie_sector_table <- function(d, settings) {
  if (any(vapply(d[c("x0", "y0", "r", "r0")], function(x) length(unique(x)) != 1L,
                 logical(1)))) {
    stop("Each pie_id must have one centre and one pair of radii per panel.", call. = FALSE)
  }
  ids <- pie_levels(d$slice, settings$order)
  slices <- factor(as.character(d$slice), levels = ids)
  index <- split(seq_len(nrow(d)), slices, drop = TRUE)
  # Preserve mapped aesthetics only when they identify a single value per sector.
  styles <- c("fill", "colour", "alpha", "linewidth", "linetype", "explode")
  if (isTRUE(settings$text_layer)) {
    styles <- c(styles, "size", "fontface", "family", "angle", "label", "hjust", "vjust", "lineheight")
  }
  styles <- intersect(names(d), styles)
  for (name in styles) {
    varying <- vapply(index, function(i) length(unique(d[[name]][i])) > 1L, logical(1))
    if (any(varying)) {
      stop("Mapped ", name, " varies within pie slice '", ids[which(varying)[1L]],
           "'. Supply a separate slice ID or a single aesthetic value.", call. = FALSE)
    }
  }
  first <- vapply(index, `[`, integer(1), 1L)
  out <- d[first, , drop = FALSE]
  out$count <- vapply(index, function(i) sum(d$weight[i]), numeric(1))
  total <- sum(out$count)
  if (!is.finite(total) || total <= 0) {
    stop("Each pie must have a finite, positive total weight (check panel and pie_id).",
         call. = FALSE)
  }
  out$total <- total
  out$prop <- out$count / total
  out$percent <- 100 * out$prop
  ends <- cumsum(out$count) / total
  last_positive <- max(which(out$count > 0))
  ends[last_positive:length(ends)] <- 1
  edges <- settings$start + settings$direction * 2 * pi * c(0, ends)
  out$start <- utils::head(edges, -1L)
  out$end <- utils::tail(edges, -1L)
  if (any(out$count > 0 & out$end == out$start)) {
    stop("A positive pie slice is too small for these angle coordinates. ",
         "Use a smaller start angle or place the smallest slice first.", call. = FALSE)
  }
  out$full_turn <- out$count > 0 & sum(out$count > 0) == 1L
  out$mid <- out$start + (out$end - out$start) / 2
  radius <- if (is.null(settings$label_radius)) {
    # Outside distance scales with the outer radius, including mapped radii.
    1.14 * out$r
  } else {
    out$r0 + settings$label_radius * (out$r - out$r0)
  }
  offset <- out$explode + radius
  out$label_x <- out$x0 + offset * sin(out$mid)
  out$label_y <- out$y0 + offset * cos(out$mid)
  out$x <- out$label_x
  out$y <- out$label_y
  percent.locale <- if (is.null(settings$percent_locale)) settings$lang else settings$percent_locale
  number.locale <- if (is.null(settings$number_locale)) settings$lang else settings$number_locale
  out$percent_label <- forma_format(out$prop, type = "percent", lang = percent.locale, digits = 1)
  out$count_label <- forma_format(out$count, type = "number", lang = number.locale)
  out$total_label <- forma_format(total, type = "number", lang = number.locale)
  out$category_label <- forma_labels(as.character(out$slice), variable = settings$variable,
                                     lang = settings$lang, dictionary = settings$dictionary)
  if (is.null(settings$center_label)) {
    out$display_label <- pie_label(out, settings)
  } else {
    label <- settings$center_label
    if (is.function(label)) {
      language <- if (is.null(settings$lang)) "en" else settings$lang
      out$total_term <- forma_translate("total", lang = language, context = "stat",
                                         dictionary = settings$dictionary)
    }
    text <- if (is.function(label)) label(out) else if (identical(label, "total")) {
      out$total_label[[1L]]
    } else label
    if (!is.character(text) || length(text) != 1L || is.na(text)) {
      stop("A center label must return one non-missing string per pie.", call. = FALSE)
    }
    fields <- intersect(c("PANEL", "pie_id", "group", "x0", "y0", "r", "r0",
                          "total", "total_label"), names(out))
    style <- intersect(c("label", "colour", "alpha", "size", "angle", "family", "fontface",
                         "hjust", "vjust", "lineheight"), names(out))
    if (any(vapply(out[style], function(x) length(unique(x)) > 1L, logical(1)))) {
      stop("Mapped center text aesthetics must be constant within each pie.", call. = FALSE)
    }
    fields <- c(fields, style)
    out <- out[1L, fields, drop = FALSE]
    out$x <- out$x0
    out$y <- out$y0
    out$display_label <- text
  }
  rownames(out) <- NULL
  out
}

pie_label <- function(d, settings) {
  label <- settings$label
  if (is.function(label)) {
    result <- label(d)
  } else {
    category <- d$category_label
    if (identical(settings$label_format, "markdown")) {
      category <- gsub("&", "&amp;", category, fixed = TRUE)
      category <- gsub("<", "&lt;", category, fixed = TRUE)
      category <- gsub(">", "&gt;", category, fixed = TRUE)
      # Encode formatting punctuation in category values for literal display.
      for (symbol in c("*", "_", "[", "]", "`", "\\", "!", "~", "#")) {
        category <- gsub(symbol, paste0("&#", utf8ToInt(symbol), ";"), category, fixed = TRUE)
      }
    }
    percent <- if (is.null(settings$lang) && identical(label, "legacy")) {
      paste0(round(d$percent, 1), "%")
    } else d$percent_label
    result <- switch(label, legacy = paste0(category, "\n(", percent, ")"),
                     count = d$count_label, percent = d$percent_label,
                     category = category, stop("Unknown pie label mode.", call. = FALSE))
  }
  if (!is.character(result) || length(result) != nrow(d) || anyNA(result)) {
    stop("The pie label function must return one non-missing character value per sector.",
         call. = FALSE)
  }
  hidden <- d$prop < settings$min_fraction | d$count == 0 |
    abs(d$end - d$start) <= settings$gap
  result[hidden] <- ""
  result
}

pie_panel <- function(d, settings) {
  if (is.null(d$slice)) d$slice <- d$fill
  if (is.null(d$slice) || !is.atomic(d$slice) || !is.null(dim(d$slice)) || anyNA(d$slice)) {
    stop("Map a non-missing category to slice (or fill).", call. = FALSE)
  }
  if (is.null(d$weight)) d$weight <- rep(1, nrow(d))
  pie_check_weights(d$weight)
  d <- pie_positions(d, settings)
  if (is.null(d$pie_id)) {
    keys <- interaction(match(d$x0, unique(d$x0)), match(d$y0, unique(d$y0)), drop = TRUE)
  } else {
    if (!is.atomic(d$pie_id) || !is.null(dim(d$pie_id)) || anyNA(d$pie_id)) {
      stop("pie_id must contain non-missing scalar IDs.", call. = FALSE)
    }
    keys <- match(d$pie_id, unique(d$pie_id))
  }
  groups <- split(seq_len(nrow(d)), keys, drop = TRUE)
  tables <- lapply(groups, function(i) pie_sector_table(d[i, , drop = FALSE], settings))
  do.call(rbind, unname(tables))
}
