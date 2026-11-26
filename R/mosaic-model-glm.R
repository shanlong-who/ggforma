# Limit symbolic expansion before terms() constructs all interactions.
mosaic_formula_size <- function(expr, keys) {
  if (is.symbol(expr) && as.character(expr) %in% keys) return(1)
  if (identical(expr, 1) || identical(expr, 1L)) return(0)
  if (is.call(expr) && identical(expr[[1L]], as.name("("))) {
    return(mosaic_formula_size(expr[[2L]], keys))
  }
  if (!is.call(expr) || length(expr) != 3L ||
      !as.character(expr[[1L]])[1L] %in% c("+", "*", ":")) {
    stop("Use a one-sided hierarchical log-linear formula with dimension names, +, *, : and an intercept.")
  }
  left <- mosaic_formula_size(expr[[2L]], keys)
  right <- mosaic_formula_size(expr[[3L]], keys)
  n <- switch(as.character(expr[[1L]]), `+` = left + right, `*` = left + right + left * right,
              `:` = left * right)
  if (n > 4096) stop("The log-linear formula exceeds the interaction budget.")
  n
}

mosaic_glm_budget <- function(n, p) {
  if (as.double(n) * p > 5e6) {
    stop("Dense Poisson fitting exceeds the 5 million design-entry budget. ",
         "Use the product model, a smaller model or aligned expected counts.")
  }
}

mosaic_fit_formula <- function(formula, frame, y) {
  if (length(formula) != 2L) stop("Supply a one-sided log-linear model formula.")
  mosaic_formula_size(formula[[2L]], names(frame))
  terms <- stats::terms(formula)
  factors <- attr(terms, "factors")
  if (length(factors)) {
    variables <- vapply(as.list(attr(terms, "variables"))[-1L], as.character, character(1))
    members <- lapply(seq_len(ncol(factors)), function(i) which(factors[, i] > 0))
    signature <- function(indices) paste(sort(indices), collapse = ",")
    present <- vapply(members, signature, character(1))
    # Every immediate marginal effect of an interaction must also be present.
    for (term in members[lengths(members) > 1L]) {
      if (!all(vapply(term, function(i) signature(setdiff(term, i)), character(1)) %in% present)) {
        stop("The log-linear formula must be hierarchical. Include lower-order terms with *.")
      }
    }
    levels <- vapply(frame[variables], function(x) nlevels(droplevels(x)), integer(1))
    if (any(levels < 2)) stop("A formula dimension has fewer than two possible levels; remove that term.")
    terms_size <- vapply(members, function(term) prod(levels[term] - 1), numeric(1))
    mosaic_glm_budget(nrow(frame), 1 + sum(terms_size))
  }
  response <- utils::tail(make.unique(c(names(frame), ".ggforma_count")), 1L)
  frame[[response]] <- y
  fit_formula <- stats::as.formula(call("~", as.name(response), formula[[2L]]),
                                  env = environment(formula))
  # Requiring a full-rank design also diagnoses unsupported interactions on
  # masked tables. The caller can supply a reduced model or an aligned array.
  stats::glm(fit_formula, data = frame, family = stats::poisson(), x = TRUE,
             control = stats::glm.control(epsilon = 1e-11, maxit = 100L))
}

# Fit observations may be shuffled. Rebuild their original array indices
# using each dimension independently, including labels that contain delimiters.
mosaic_match_glm <- function(fit, counts, structural) {
  if (!identical(fit$family$family, "poisson") || !identical(fit$family$link, "log") ||
      is.null(fit$model) || !all(names(dimnames(counts)) %in% names(fit$model)) ||
      any(stats::weights(fit, type = "prior") != 1) || !is.null(fit$na.action)) {
    stop("Supply a Poisson log-link GLM with unit prior weights and stored model-frame keys for every dimension.")
  }
  frame <- fit$model
  index <- rep(1, nrow(frame))
  stride <- 1
  for (key in names(dimnames(counts))) {
    level <- match(as.character(frame[[key]]), dimnames(counts)[[key]])
    if (anyNA(level)) stop("Fitted GLM contains cells outside the supplied dimension keys.")
    index <- index + (level - 1) * stride
    stride <- stride * length(dimnames(counts)[[key]])
  }
  allowed <- which(!structural)
  if (anyDuplicated(index) || !setequal(index, allowed)) {
    stop("The fitted GLM must have exactly one row per possible cell.")
  }
  y <- stats::model.response(frame)
  if (!is.numeric(y) || !is.null(dim(y)) || !all(y == counts[index])) {
    stop("Fitted GLM responses must equal the observations at the original dimension keys.")
  }
  match(allowed, index)
}

mosaic_glm_fit <- function(counts, structural, model, need_hat) {
  support <- which(!structural)
  y <- as.double(counts[support])
  if (inherits(model, "glm")) {
    fit <- model
    order <- mosaic_match_glm(fit, counts, structural)
    method <- "supplied Poisson GLM"
  } else {
    keys <- expand.grid(dimnames(counts), KEEP.OUT.ATTRS = FALSE, stringsAsFactors = TRUE)
    fit <- mosaic_fit_formula(model, keys[support, , drop = FALSE], y)
    order <- seq_along(y)
    method <- "Poisson log-linear GLM"
  }
  if (!isTRUE(fit$converged) || isTRUE(fit$boundary)) {
    stop("Poisson model did not converge to a finite interior fit.")
  }
  if (anyNA(stats::coef(fit)) || fit$rank != length(stats::coef(fit))) {
    stop("Poisson model is not identifiable on the supplied support (rank-deficient design).")
  }
  mu <- as.double(stats::fitted(fit))[order]
  if (any(!is.finite(mu)) || any(mu <= 0)) stop("Poisson model has invalid fitted means.")
  if (need_hat || any(y == 0)) {
    mosaic_glm_budget(length(mu), fit$rank)
    design <- stats::model.matrix(fit)[order, , drop = FALSE]
  }
  if (any(y == 0)) {
    # A strictly positive table with the observed sufficient statistics is
    # a certificate for an interior MLE. Project out the numerical score
    # error before checking positivity. IRLS convergence alone is insufficient.
    if (qr(design[y > 0, , drop = FALSE])$rank < fit$rank) {
      correction <- qr.fitted(qr(design), y - mu)
      numerical_error <- 64 * .Machine$double.eps * max(1, abs(y - mu)) *
        max(1, sqrt(nrow(design)))
      if (any(mu + correction <= numerical_error)) {
        stop("No numerically verified interior log-linear fit on this support. ",
             "Check zero margins or boundary estimates, simplify the model, or supply custom expected counts.")
      }
    }
  }
  expected <- numeric(length(counts))
  expected[support] <- mu
  hat <- NULL
  if (need_hat) {
    hat <- rep(NA_real_, length(counts))
    # The stored IRLS QR may use the preceding iterate's working weights.
    # Compute the diagonal projection using the actual final fitted means.
    weighted <- qr(design * sqrt(mu))
    if (weighted$rank != fit$rank) stop("Numerically singular Poisson information matrix.")
    hat[support] <- rowSums(qr.Q(weighted)^2)
  }
  list(expected = expected, hat = hat, method = method, rank = fit$rank,
       iterations = fit$iter, converged = fit$converged)
}
