# Decision Tree Pro: the tree-variables model (Tab 6).
# Continuous Y: OLS + relaimpo LMG. Binary Y: logistic. Nominal 3+: multinomial.
# Ordinal Y: proportional odds (MASS::polr), falling back to multinomial with a notice.
# Ordinal X enter as numeric scores 1..k; nominal / binary X are dummy-coded.

WEIGHT_CAP_OLS <- 12L
WEIGHT_CAP_MULTI <- 10L

# Build the model frame for the chosen variables on given rows.
model_frame_tv <- function(prep, rows, vars, event = NULL) {
  d <- prep$data[rows, c(prep$y, vars), drop = FALSE]
  for (v in vars) {
    t <- prep$types[[v]]
    if (t == "Ordinal") d[[v]] <- as.numeric(as.integer(d[[v]]))
    else if (t %in% c("Nominal", "Binary")) d[[v]] <- droplevels(factor(d[[v]], levels = prep$levels[[v]]))
  }
  yv <- d[[prep$y]]
  if (prep$y_type == "Binary") {
    ev <- event %||% default_event(yv)
    d[[prep$y]] <- factor(as.character(yv), levels = c(setdiff(levels(yv), ev), ev))
  }
  d <- d[stats::complete.cases(d), , drop = FALSE]
  names(d) <- make.names(names(d), unique = TRUE)
  attr(d, "orig_names") <- c(prep$y, vars)
  d
}

model_kind <- function(prep) {
  if (prep$y_type == "Continuous") "OLS"
  else if (prep$y_type == "Binary" || length(prep$levels[[prep$y]]) == 2L) "Logistic"
  else if (prep$y_type == "Ordinal") "Proportional odds"
  else "Multinomial"
}

fit_one <- function(kind, d, yname, xnames) {
  rhs <- if (length(xnames)) paste(xnames, collapse = " + ") else "1"
  f <- stats::as.formula(paste(yname, "~", rhs))
  if (kind == "OLS") stats::lm(f, data = d)
  else if (kind == "Logistic") stats::glm(f, data = d, family = stats::binomial())
  else if (kind == "Multinomial") {
    m <- nnet::multinom(f, data = d, trace = FALSE, maxit = 1000, reltol = 1e-12, abstol = 1e-12)
    if (m$convergence != 0) m <- nnet::multinom(f, data = d, trace = FALSE, maxit = 10000, reltol = 1e-12, abstol = 1e-12)  # one longer retry
    m
  }
  else MASS::polr(f, data = d, Hess = TRUE, method = "logistic", control = list(reltol = 1e-12, maxit = 1000))
}

null_loglik <- function(y) { tab <- table(y); tab <- tab[tab > 0]; sum(tab * log(tab / sum(tab))) }

fit_stat <- function(kind, m, d, yname) {
  if (kind == "OLS") return(summary(m)$r.squared)
  1 - as.numeric(stats::logLik(m)) / null_loglik(d[[yname]])
}

nagelkerke <- function(ll1, ll0, n) (1 - exp((2 / n) * (ll0 - ll1))) / (1 - exp((2 / n) * ll0))

# Fit the full model with notices. Returns a list describing everything Tab 6 needs.
fit_tree_vars_model <- function(prep, train_rows, vars, event = NULL, other_sets = list(), contrib_order = NULL, progress = NULL) {
  notices <- character(0)
  kind <- model_kind(prep)
  cap <- if (kind %in% c("OLS", "Logistic")) WEIGHT_CAP_OLS else WEIGHT_CAP_MULTI
  if (length(vars) > cap) {
    ord <- if (!is.null(contrib_order)) intersect(contrib_order, vars) else vars
    vars <- utils::head(c(ord, setdiff(vars, ord)), cap)
    notices <- c(notices, sprintf("More than %d variables: the model uses the top %d by tree Column Contribution.", cap, cap))
  }
  if (!length(vars)) stop("The tree has no splits yet. Split the tree, or add variables, then Refit.")
  d <- model_frame_tv(prep, train_rows, vars, event)
  n_drop <- length(train_rows) - nrow(d)
  if (n_drop > 0) notices <- c(notices, sprintf("%s Training row(s) with missing values in the model variables were left out (model n = %s).", format(n_drop, big.mark = ","), format(nrow(d), big.mark = ",")))
  yname <- names(d)[1]; xn <- names(d)[-1]
  if (nrow(d) < length(xn) + 5) stop("Too few complete Training rows for this model.")
  warn <- character(0)
  fit_w <- function(k) withCallingHandlers(fit_one(k, d, yname, xn), warning = function(w) { warn <<- c(warn, conditionMessage(w)); invokeRestart("muffleWarning") })
  m <- tryCatch(fit_w(kind), error = function(e) e)
  if (kind == "Proportional odds") {
    bad <- inherits(m, "error") || any(grepl("converge|design appears", warn))
    lr_p <- NA_real_
    mm <- tryCatch(fit_one("Multinomial", d, yname, xn), error = function(e) NULL)
    if (!bad && !is.null(mm)) {
      lr <- 2 * (as.numeric(stats::logLik(mm)) - as.numeric(stats::logLik(m)))
      dfd <- attr(stats::logLik(mm), "df") - attr(stats::logLik(m), "df")
      lr_p <- stats::pchisq(max(lr, 0), max(dfd, 1), lower.tail = FALSE)
    }
    if (bad || (!is.na(lr_p) && lr_p < 0.001)) {
      notices <- c(notices, if (bad) "Proportional odds did not converge, so the model fell back to multinomial logistic."
                   else sprintf("The proportional-odds assumption is violated (LR test p = %.2g), so the model fell back to multinomial logistic.", lr_p))
      kind <- "Multinomial"; m <- mm; warn <- character(0)
    } else if (!is.na(lr_p)) notices <- c(notices, sprintf("Proportional-odds check against multinomial: LR test p = %.3g (kept proportional odds).", lr_p))
  }
  if (inherits(m, "error")) stop("The model could not be fitted: ", conditionMessage(m))
  if (kind == "Logistic") {
    if (!m$converged || any(grepl("converge", warn))) notices <- c(notices, "Logistic regression did not converge; the coefficients are unreliable.")
    if (any(grepl("fitted probabilities numerically 0 or 1", warn)) || any(m$fitted.values < 1e-8 | m$fitted.values > 1 - 1e-8))
      notices <- c(notices, "Possible separation: some groups are perfectly predicted, so some coefficients and odds ratios are extreme.")
  }
  if (kind %in% c("Multinomial", "Proportional odds")) {
    if (!is.null(m$convergence) && m$convergence != 0) notices <- c(notices, paste(kind, "fit did not fully converge; the coefficients may be unreliable."))
    fv <- as.matrix(stats::fitted(m))
    if (any(apply(fv, 1, max) > 1 - 1e-6)) notices <- c(notices, sprintf("Possible separation: %d Training row(s) are predicted with probability above 0.999999, so some coefficients and odds ratios are extreme.", sum(apply(fv, 1, max) > 1 - 1e-6)))
  }
  stat_name <- if (kind == "OLS") "R-square" else "McFadden pseudo-R-square"
  n <- nrow(d)
  ll1 <- if (kind == "OLS") NA else as.numeric(stats::logLik(m))
  ll0 <- if (kind == "OLS") NA else null_loglik(d[[yname]])
  fit <- list(N = n)
  if (kind == "OLS") {
    s <- summary(m); fit$RSquare <- s$r.squared; fit$AdjRSquare <- s$adj.r.squared; fit$RMSE <- sqrt(mean(stats::residuals(m)^2))
  } else {
    fit$McFadden <- 1 - ll1 / ll0; fit$Nagelkerke <- nagelkerke(ll1, ll0, n)
  }
  # Relative weights
  stat_fun <- function(sub) {
    if (!length(sub)) return(0)
    mm <- tryCatch(suppressWarnings(fit_one(kind, d, yname, sub)), error = function(e) NULL)
    if (is.null(mm)) stop("A subset model failed to fit during the weights.")
    fit_stat(kind, mm, d, yname)
  }
  gd <- general_dominance(xn, stat_fun, progress = progress)
  approx_weights <- any(grepl("separation", notices))
  if (approx_weights) notices <- c(notices, WEIGHTS_APPROX_NOTE)
  lmg <- NULL
  if (kind == "OLS" && length(xn) >= 2 && requireNamespace("relaimpo", quietly = TRUE)) {
    lmg <- tryCatch(relaimpo::calc.relimp(m, type = "lmg", rela = TRUE)@lmg, error = function(e) NULL)
  }
  total <- sum(gd)
  w <- data.frame(Variable = attr(d, "orig_names")[-1], raw = as.numeric(gd), stringsAsFactors = FALSE)
  w$pct <- if (total > 0) 100 * w$raw / total else 0
  if (!is.null(lmg)) w$pct_lmg <- 100 * as.numeric(lmg[xn])
  w <- w[order(-w$pct), , drop = FALSE]
  # Held-out fit
  set_fit <- list()
  for (s in names(other_sets)) {
    rr <- other_sets[[s]]
    if (!length(rr)) next
    ds <- model_frame_tv(prep, rr, vars, event)
    if (!nrow(ds)) next
    set_fit[[s]] <- heldout_fit(kind, m, ds, yname, d)
  }
  list(model = m, kind = kind, stat_name = stat_name, vars = attr(d, "orig_names")[-1], xnames = xn,
       yname = yname, data = d, fit = fit, set_fit = set_fit, weights = w, total = total,
       notices = notices, approx_weights = approx_weights, coef = coef_table(kind, m), vif = vif_table(d, yname), y_orig = prep$y,
       levels = if (kind == "OLS") NULL else levels(d[[yname]]))
}

heldout_fit <- function(kind, m, ds, yname, dtrain) {
  n <- nrow(ds)
  if (kind == "OLS") {
    pr <- stats::predict(m, newdata = ds); y <- ds[[yname]]
    list(N = n, RSquare = 1 - sum((y - pr)^2) / sum((y - mean(y))^2), RMSE = sqrt(mean((y - pr)^2)))
  } else {
    P <- predict_probs(kind, m, ds)
    yi <- match(as.character(ds[[yname]]), colnames(P))
    ll1 <- sum(log(pmax(P[cbind(seq_len(n), yi)], 1e-12)))
    prior <- table(factor(dtrain[[yname]], levels = colnames(P))) / nrow(dtrain)
    ll0 <- sum(log(pmax(as.numeric(prior)[yi], 1e-12)))
    list(N = n, McFadden = 1 - ll1 / ll0, Nagelkerke = nagelkerke(ll1, ll0, n))
  }
}

# Probability matrix (columns = Y levels) for categorical models.
predict_probs <- function(kind, m, newdata) {
  if (kind == "Logistic") {
    p <- stats::predict(m, newdata = newdata, type = "response")
    lv <- levels(m$model[[1]])
    P <- cbind(1 - p, p); colnames(P) <- lv; P
  } else {
    P <- stats::predict(m, newdata = newdata, type = "probs")
    if (is.null(dim(P))) P <- matrix(P, nrow = 1, dimnames = list(NULL, names(P)))
    if (ncol(P) == 1 || is.null(colnames(P))) { lv <- m$lev %||% m$lev; P <- cbind(1 - P, P); colnames(P) <- lv }
    P
  }
}

coef_table <- function(kind, m) {
  if (kind %in% c("OLS", "Logistic")) {
    s <- stats::coef(summary(m))
    out <- data.frame(Term = rownames(s), Estimate = s[, 1], SE = s[, 2], p = s[, 4], stringsAsFactors = FALSE)
    if (kind == "Logistic") out$OddsRatio <- exp(out$Estimate)
  } else if (kind == "Multinomial") {
    cf <- stats::coef(m); se <- summary(m)$standard.errors
    if (is.null(dim(cf))) { cf <- matrix(cf, 1, dimnames = list(m$lev[2], names(cf))); se <- matrix(se, 1, dimnames = dimnames(cf)) }
    out <- do.call(rbind, lapply(rownames(cf), function(r) data.frame(Term = paste0(r, ": ", colnames(cf)), Estimate = cf[r, ], SE = se[r, ],
      p = 2 * stats::pnorm(-abs(cf[r, ] / se[r, ])), stringsAsFactors = FALSE)))
    out$OddsRatio <- exp(out$Estimate)
  } else {
    s <- stats::coef(summary(m))
    out <- data.frame(Term = rownames(s), Estimate = s[, 1], SE = s[, 2], p = 2 * stats::pnorm(-abs(s[, 3])), stringsAsFactors = FALSE)
    out$OddsRatio <- exp(out$Estimate)
  }
  rownames(out) <- NULL
  out
}

vif_table <- function(d, yname) {
  X <- stats::model.matrix(stats::as.formula(paste("~", paste(setdiff(names(d), yname), collapse = "+"))), d)[, -1, drop = FALSE]
  if (ncol(X) < 2) return(data.frame(Term = colnames(X), VIF = rep(1, ncol(X))))
  v <- vapply(seq_len(ncol(X)), function(j) {
    r2 <- tryCatch(summary(stats::lm(X[, j] ~ X[, -j]))$r.squared, error = function(e) NA)
    if (is.na(r2) || r2 >= 1) Inf else 1 / (1 - r2)
  }, numeric(1))
  data.frame(Term = colnames(X), VIF = v, stringsAsFactors = FALSE)
}

WEIGHTS_APPROX_NOTE <- "The relative weights are approximate: treat differences of less than about 1 percentage point between bars as noise."
