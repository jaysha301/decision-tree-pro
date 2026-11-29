# Decision Tree Pro: JMP-like prediction profiler on the Tab 6 model.

profiler_defaults <- function(tv) {
  d <- tv$data
  out <- list()
  for (v in tv$xnames) {
    x <- d[[v]]
    out[[v]] <- if (is.factor(x)) names(which.max(table(x))) else if (all(x == round(x)) && length(unique(x)) <= 10) stats::median(x) else mean(x)
  }
  out
}

settings_frame <- function(tv, settings, n = 1) {
  d <- tv$data
  nd <- d[rep(1, n), tv$xnames, drop = FALSE]
  for (v in tv$xnames) nd[[v]] <- if (is.factor(d[[v]])) factor(rep(settings[[v]], n), levels = levels(d[[v]])) else rep(as.numeric(settings[[v]]), n)
  rownames(nd) <- NULL
  nd
}

# Predictions with bands for a new data frame. Returns a data.frame:
# OLS: fit, ci_lo, ci_hi, pi_lo, pi_hi. Logistic: fit (= Prob[event]), ci_lo, ci_hi.
# Multinomial / ordinal: one column per class (probabilities), no bands.
profiler_predict <- function(tv, nd, level = 0.95) {
  m <- tv$model
  if (tv$kind == "OLS") {
    ci <- stats::predict(m, newdata = nd, interval = "confidence", level = level)
    pi <- stats::predict(m, newdata = nd, interval = "prediction", level = level)
    data.frame(fit = ci[, 1], ci_lo = ci[, 2], ci_hi = ci[, 3], pi_lo = pi[, 2], pi_hi = pi[, 3])
  } else if (tv$kind == "Logistic") {
    pr <- stats::predict(m, newdata = nd, type = "link", se.fit = TRUE)
    z <- stats::qnorm(1 - (1 - level) / 2)
    data.frame(fit = stats::plogis(pr$fit), ci_lo = stats::plogis(pr$fit - z * pr$se.fit), ci_hi = stats::plogis(pr$fit + z * pr$se.fit))
  } else {
    as.data.frame(predict_probs(tv$kind, m, nd), check.names = FALSE)
  }
}

profile_grid <- function(tv, v, npts = 40) {
  x <- tv$data[[v]]
  if (is.factor(x)) levels(x)
  else if (all(x == round(x)) && length(unique(x)) <= 10) sort(unique(x))
  else seq(min(x), max(x), length.out = npts)
}

profile_trace <- function(tv, settings, v) {
  g <- profile_grid(tv, v)
  nd <- settings_frame(tv, settings, length(g))
  nd[[v]] <- if (is.factor(tv$data[[v]])) factor(g, levels = levels(tv$data[[v]])) else g
  cbind(x = if (is.factor(tv$data[[v]])) g else as.numeric(g), profiler_predict(tv, nd), stringsAsFactors = FALSE)
}

# Leverage of the current setting (OLS): h = x0' (X'X)^-1 x0. Warn when h > 3p/n.
leverage_check <- function(tv, settings) {
  if (tv$kind != "OLS") return(NULL)
  m <- tv$model
  X <- stats::model.matrix(m)
  x0 <- stats::model.matrix(stats::delete.response(stats::terms(m)), settings_frame(tv, settings), xlev = m$xlevels)
  XtXi <- tryCatch(solve(crossprod(X)), error = function(e) NULL)
  if (is.null(XtXi)) return(NULL)
  h <- as.numeric(x0 %*% XtXi %*% t(x0))
  list(h = h, limit = 3 * ncol(X) / nrow(X), warn = h > 3 * ncol(X) / nrow(X))
}

settings_from_row <- function(tv, i, current, locked = character(0)) {
  r <- tv$data[i, , drop = FALSE]
  for (v in tv$xnames) if (!(v %in% locked)) current[[v]] <- if (is.factor(r[[v]])) as.character(r[[v]]) else as.numeric(r[[v]])
  current
}
