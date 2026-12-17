# Decision Tree Pro v2.0: Predictive Modeling Studio engine (AT42).
# Four model families on the app's shared Training / Validation / Test partition: random forest (ranger),
# XGBoost (xgboost, optional), a decision tree (rpart) and regression (logistic glm for a two-class Y,
# multinomial nnet::multinom for more classes, linear lm for a number).
# Every fitted model is one self-contained bundle: its preprocessing (predictor list, factor levels, median or
# most-common fill-ins for missing values, the exact design-matrix columns for XGBoost) travels with it, so the
# Validation and Test rows and any new file are prepared exactly the same way. Metrics are pure R (ROC / AUC,
# confusion matrix, log-loss, Brier, RMSE, MAE, R-square); no extra metric package is needed.

PM_ALGOS <- c(rf = "Random forest", xgb = "XGBoost", tree = "Decision tree", reg = "Regression")
PM_PREFIX <- c(rf = "pred_rf", xgb = "pred_xgb", tree = "pred_tree", reg = "pred_reg")
PM_SETS <- c("Training", "Validation", "Test")
PM_ACCENT <- "#1D4ED8"; PM_ACCENT2 <- "#2563EB"; PM_GREY <- "#9AA0A6"; PM_LIGHT <- "#CBD5E1"; PM_DARK <- "#475569"; PM_INK <- "#0F172A"
PM_SMALL_MSG <- "Very small group, results unreliable"
PM_THR_RANGE <- c(0.05, 0.95)

pm_task <- function(y) if (is.factor(y)) (if (nlevels(y) == 2L) "binary" else "multiclass") else "regression"
pm_algo_label <- function(algo, task) {
  if (algo != "reg") return(unname(PM_ALGOS[[algo]]))
  switch(task, regression = "Linear regression", multiclass = "Multinomial logistic regression", "Logistic regression")
}
pm_lc <- function(x) if (grepl("^[A-Z][a-z]", x)) paste0(tolower(substr(x, 1, 1)), substring(x, 2)) else x
pm_first <- function(x, alt) if (length(x)) x[1] else alt
pm_fmt <- function(x, d = 3) ifelse(is.finite(x), formatC(x, format = "f", digits = d), "n/a")
pm_fmt_big <- function(x) ifelse(is.finite(x), formatC(x, format = "fg", digits = 4, big.mark = ","), "n/a")

# Default settings of each model (the app's controls start here).
pm_defaults <- function(algo) switch(algo,
  rf = list(num_trees = 500L, mtry = NULL, min_node_size = NULL, importance = "permutation", seed = 2026L),
  xgb = list(nrounds = 150L, max_depth = 4L, eta = 0.1, subsample = 1, colsample = 1, min_child_weight = 1, seed = 2026L),
  tree = list(cp = 0.01, maxdepth = 5L, minbucket = 10L),
  reg = list())
pm_params <- function(algo, params = list()) { d <- pm_defaults(algo); for (k in names(params)) d[k] <- list(params[[k]]); d }

# ---------- preprocessing kept inside every model ----------
# Learned on the Training rows only: numbers get the Training median for missing values; categories keep the
# Training levels and get the most common level for missing values. A level never seen in Training goes to
# "Other" when Training has an "Other" level (rare levels lumped), otherwise to the most common level.
pm_prep_fit <- function(d, x_vars) {
  info <- lapply(x_vars, function(v) {
    x <- d[[v]]
    if (is.numeric(x) || is.logical(x)) { x <- as.numeric(x); m <- suppressWarnings(stats::median(x[is.finite(x)])); if (!is.finite(m)) m <- 0
      return(list(type = "num", fill = m)) }
    xc <- as.character(x); ok <- !is.na(xc) & nzchar(xc); tb <- table(xc[ok])
    lv <- if (is.factor(x)) intersect(levels(x), names(tb)) else sort(names(tb))
    if (!length(lv)) lv <- "(missing)"
    list(type = "cat", levels = lv, fill = pm_first(names(tb)[which.max(tb)], lv[1]), other = if ("Other" %in% lv) "Other" else NULL)
  })
  names(info) <- x_vars
  cols <- unlist(lapply(x_vars, function(v) { i <- info[[v]]; if (i$type == "num") v else paste0(v, "=", i$levels) }), use.names = FALSE)
  list(x_vars = x_vars, info = info, mm_cols = cols)
}
# Prepares any data frame (Training, Validation, Test or a new file) with the stored rules.
# attr "imputed": missing values filled per column; attr "unseen": values not seen in Training per column.
pm_prep_apply <- function(pp, df) {
  miss <- setdiff(pp$x_vars, names(df))
  if (length(miss)) stop(sprintf("The data is missing %d required predictor column%s: %s.", length(miss), if (length(miss) == 1L) "" else "s", paste(miss, collapse = ", ")))
  out <- vector("list", length(pp$x_vars)); names(out) <- pp$x_vars; imputed <- integer(0); unseen <- integer(0)
  for (v in pp$x_vars) {
    i <- pp$info[[v]]; x <- df[[v]]
    if (i$type == "num") {
      if (is.factor(x) || is.character(x)) x <- suppressWarnings(as.numeric(as.character(x)))
      x <- as.numeric(x); bad <- !is.finite(x)
      if (any(bad)) { x[bad] <- i$fill; imputed[v] <- sum(bad) }
      out[[v]] <- x
    } else {
      x <- as.character(x); na <- is.na(x) | !nzchar(x); new <- !na & !(x %in% i$levels)
      if (any(na)) { x[na] <- i$fill; imputed[v] <- sum(na) }
      if (any(new)) { x[new] <- if (!is.null(i$other)) i$other else i$fill; unseen[v] <- sum(new) }
      out[[v]] <- factor(x, levels = i$levels)
    }
  }
  X <- data.frame(out, check.names = FALSE, stringsAsFactors = FALSE)
  attr(X, "imputed") <- imputed; attr(X, "unseen") <- unseen
  X
}
# The numeric design matrix for XGBoost: one column per number and one 0/1 column per category level,
# always the same columns in the same order (pp$mm_cols), whatever levels the new rows hold.
pm_matrix <- function(pp, X) {
  m <- matrix(0, nrow(X), length(pp$mm_cols), dimnames = list(NULL, pp$mm_cols))
  for (v in pp$x_vars) {
    i <- pp$info[[v]]
    if (i$type == "num") m[, v] <- X[[v]]
    else if (nrow(X)) { j <- match(paste0(v, "=", as.character(X[[v]])), pp$mm_cols); ok <- !is.na(j); m[cbind(which(ok), j[ok])] <- 1 }
  }
  colnames(m) <- paste0("f", seq_len(ncol(m)))   # plain feature names (level names may hold characters XGBoost rejects)
  m
}
pm_xgb_major <- function() tryCatch(as.integer(strsplit(as.character(utils::packageVersion("xgboost")), ".", fixed = TRUE)[[1]][1]), error = function(e) NA_integer_)
pm_has_xgb <- function() requireNamespace("xgboost", quietly = TRUE)

# ---------- fitting ----------
pm_fit_core <- function(algo, task, X, y, p, pp, ylev, event) {
  if (algo == "rf") {
    dd <- X; dd$.y <- y; nx <- ncol(X)
    mtry <- if (is.null(p$mtry) || !is.finite(p$mtry)) NULL else max(1L, min(nx, as.integer(p$mtry)))
    mns <- if (is.null(p$min_node_size) || !is.finite(p$min_node_size)) NULL else max(1L, as.integer(p$min_node_size))
    return(ranger::ranger(dependent.variable.name = ".y", data = dd, num.trees = as.integer(p$num_trees), mtry = mtry, min.node.size = mns,
      importance = p$importance %||% "permutation", probability = task != "regression", seed = as.integer(p$seed), num.threads = 1L))
  }
  if (algo == "xgb") {
    if (!pm_has_xgb()) stop("XGBoost needs the xgboost package. Install it with install.packages(\"xgboost\").")
    M <- pm_matrix(pp, X)
    lab <- switch(task, binary = as.numeric(y == event), multiclass = as.numeric(as.integer(y) - 1L), as.numeric(y))
    prm <- list(objective = switch(task, binary = "binary:logistic", multiclass = "multi:softprob", "reg:squarederror"),
      max_depth = as.integer(p$max_depth), eta = as.numeric(p$eta), subsample = as.numeric(p$subsample), colsample_bytree = as.numeric(p$colsample),
      min_child_weight = as.numeric(p$min_child_weight), nthread = 1L, seed = as.integer(p$seed))
    if (task == "multiclass") prm$num_class <- length(ylev)
    set.seed(as.integer(p$seed))
    fit <- xgboost::xgb.train(params = prm, data = xgboost::xgb.DMatrix(M, label = lab), nrounds = as.integer(p$nrounds), verbose = 0)
    return(fit)
  }
  if (algo == "tree") {
    dd <- X; dd$.y <- y; mb <- max(1L, as.integer(p$minbucket))
    return(rpart::rpart(.y ~ ., data = dd, method = if (task == "regression") "anova" else "class",
      control = rpart::rpart.control(cp = as.numeric(p$cp), maxdepth = min(30L, as.integer(p$maxdepth)), minbucket = mb, minsplit = 2L * mb, xval = 0L)))
  }
  # regression family: predictors constant on these rows are left out (they cannot be estimated)
  keep <- names(X)[vapply(X, function(x) length(unique(x)) > 1L, logical(1))]
  if (!length(keep)) stop("Every predictor is constant on the Training rows, so a regression cannot be fitted.")
  dd <- X[, keep, drop = FALSE]
  if (task == "regression") { dd$.y <- y; fit <- stats::lm(.y ~ ., data = dd) }
  else if (task == "multiclass") { dd$.y <- y; fit <- nnet::multinom(.y ~ ., data = dd, trace = FALSE, MaxNWts = 100000L, maxit = 300L) }
  else {
    dd$.y <- as.integer(y == event); w <- character(0)
    fit <- withCallingHandlers(stats::glm(.y ~ ., data = dd, family = stats::binomial()),
      warning = function(wn) { w <<- c(w, conditionMessage(wn)); invokeRestart("muffleWarning") })
    # Separation: a coefficient runs off to a huge value with a huge standard error (a predictor value predicts Y exactly).
    cf <- stats::coef(summary(fit)); cf <- cf[rownames(cf) != "(Intercept)", , drop = FALSE]
    blown <- rownames(cf)[abs(cf[, 1]) > 10 & cf[, 2] > 100]
    nonconv <- !isTRUE(fit$converged) || any(grepl("did not converge", w))
    bv <- unique(vapply(gsub("\u0060", "", blown), function(t) { h <- keep[startsWith(t, keep)]; pm_first(h[order(-nchar(h))], t) }, ""))
    fv <- stats::fitted(fit); complete <- length(fv) > 0 && all(fv < 1e-6 | fv > 1 - 1e-6)
    if (complete) stop(sprintf("Logistic regression hit perfect separation%s: the predictors split the Training rows into events and non-events exactly, so the estimates are not reliable. Set %s to Ignore, lump rare levels, or use another model.",
      if (length(bv)) paste0(" on ", paste(bv, collapse = ", ")) else "", if (length(bv) == 1L) "it" else if (length(bv)) "them" else "the strongest predictor"))
    if (length(bv)) attr(fit, "pm_sep") <- sprintf("Some values of %s predict the outcome exactly on the Training rows (quasi-separation), so their coefficients are unstable. Predictions still work; lumping rare levels or setting %s to Ignore gives steadier estimates.", paste(bv, collapse = ", "), if (length(bv) == 1L) "it" else "them")
    if (nonconv) stop("Logistic regression did not converge. Try fewer predictors (set some to Ignore) or another model such as the random forest.")
    if (any(grepl("fitted probabilities numerically 0 or 1", w))) attr(fit, "pm_note") <- "A few rows get predicted probabilities of almost exactly 0 or 1; the model is very sure about them, which can mean it overfits."
  }
  attr(fit, "pm_vars") <- keep
  fit
}
# Class probabilities (matrix with one column per Y level) or predicted numbers.
pm_predict_core <- function(algo, task, fit, X, pp, ylev, event) {
  n <- nrow(X)
  to_mat <- function(P) { if (is.null(dim(P))) P <- matrix(P, nrow = n); out <- matrix(0, n, length(ylev), dimnames = list(NULL, ylev))
    cn <- colnames(P); if (is.null(cn)) cn <- ylev[seq_len(ncol(P))]; for (k in intersect(cn, ylev)) out[, k] <- P[, k]; out }
  bin_mat <- function(p1) { out <- matrix(0, n, 2L, dimnames = list(NULL, ylev)); out[, event] <- p1; out[, setdiff(ylev, event)] <- 1 - p1; out }
  if (algo == "rf") { P <- stats::predict(fit, data = X, num.threads = 1L)$predictions; return(if (task == "regression") as.numeric(P) else to_mat(P)) }
  if (algo == "xgb") {
    P <- stats::predict(fit, xgboost::xgb.DMatrix(pm_matrix(pp, X)))
    if (task == "regression") return(as.numeric(P)); if (task == "binary") return(bin_mat(as.numeric(P)))
    if (is.null(dim(P))) P <- matrix(P, nrow = n, byrow = TRUE)   # xgboost 1.x returns one long vector
    colnames(P) <- ylev; return(to_mat(P))
  }
  if (algo == "tree") return(if (task == "regression") as.numeric(stats::predict(fit, X)) else to_mat(stats::predict(fit, X, type = "prob")))
  Xk <- X[, attr(fit, "pm_vars"), drop = FALSE]
  if (task == "regression") return(as.numeric(suppressWarnings(stats::predict(fit, Xk))))
  if (task == "binary") return(bin_mat(as.numeric(suppressWarnings(stats::predict(fit, Xk, type = "response")))))
  P <- stats::predict(fit, Xk, type = "probs"); if (is.null(dim(P))) P <- matrix(P, nrow = n, dimnames = list(NULL, ylev)); to_mat(P)
}
# Variable importance, one row per predictor (categories summed over their levels), scaled so the top one is 100.
pm_importance <- function(algo, task, fit, pp) {
  vv <- pp$x_vars; raw <- stats::setNames(rep(0, length(vv)), vv); what <- ""
  if (algo == "rf") { im <- ranger::importance(fit); im <- im[names(im) %in% vv]; raw[names(im)] <- pmax(0, im); what <- paste0(if (identical(fit$importance.mode, "impurity")) "Impurity" else "Permutation", " importance (ranger)") }
  else if (algo == "xgb") {
    im <- tryCatch(xgboost::xgb.importance(model = fit), error = function(e) NULL); what <- "Gain (xgboost)"
    if (!is.null(im) && nrow(im)) { f <- as.integer(sub("^f", "", as.character(im$Feature))); col <- pp$mm_cols[f]
      var <- vapply(col, function(cn) { hit <- vv[cn == vv | startsWith(cn, paste0(vv, "="))]; pm_first(hit[order(-nchar(hit))], NA_character_) }, "")
      g <- tapply(as.numeric(im$Gain), var, sum); raw[names(g)] <- g }
  } else if (algo == "tree") { im <- fit$variable.importance; what <- "Split improvement (rpart)"; if (length(im)) { im <- im[names(im) %in% vv]; raw[names(im)] <- im } }
  else {
    if (inherits(fit, "multinom")) { s <- summary(fit); z <- abs(s$coefficients / s$standard.errors); zz <- apply(z, 2, max, na.rm = TRUE); what <- "Largest |z| (Wald)" }
    else { cf <- stats::coef(summary(fit)); zz <- abs(cf[, 3]); names(zz) <- rownames(cf); what <- if (inherits(fit, "glm")) "Largest |z| (Wald)" else "Largest |t|" }
    zz <- zz[names(zz) != "(Intercept)"]; tn <- gsub("\u0060", "", names(zz))
    var <- vapply(tn, function(t) { hit <- vv[t == vv | startsWith(t, vv)]; pm_first(hit[order(-nchar(hit))], NA_character_) }, "")
    ok <- !is.na(var) & is.finite(zz); if (any(ok)) { g <- tapply(zz[ok], var[ok], max); raw[names(g)] <- g }
  }
  df <- data.frame(Variable = names(raw), Importance = as.numeric(raw), stringsAsFactors = FALSE)
  df <- df[order(-df$Importance, df$Variable), , drop = FALSE]; mx <- max(df$Importance, 0)
  df$Scaled <- if (mx > 0) 100 * df$Importance / mx else 0
  rownames(df) <- NULL; attr(df, "what") <- what; df
}

# Fits one model on sets$Training of prep (the app's modeling frame) and predicts every row.
#   algo: "rf", "xgb", "tree" or "reg"; params: see pm_defaults(); event: the event level of a two-class Y;
#   cv_k: 0 (off) or 3 to 10 for a k-fold cross-validation summary on the Training rows.
fit_predictive_model <- function(prep, sets, algo = c("rf", "xgb", "tree", "reg"), params = list(), event = NULL, cv_k = 0L) {
  algo <- match.arg(algo); t0 <- proc.time()[["elapsed"]]
  d <- prep$data; y <- d[[prep$y]]; task <- pm_task(y); x_vars <- prep$x_vars
  if (!length(x_vars)) stop("Choose at least one predictor (X) on the Data tab first.")
  tr <- sets$Training; p <- pm_params(algo, params)
  if (length(tr) < 10L) stop("The Training set has fewer than 10 rows; a model cannot be fitted.")
  ylev <- if (task == "regression") NULL else levels(y)
  if (task == "binary") { if (is.null(event) || !(event %in% ylev)) event <- ylev[2]
    if (length(unique(y[tr])) < 2L) stop("The Training rows hold only one class of Y, so a classifier cannot be fitted.") } else event <- NULL
  warn <- character(0)
  if (task == "binary") { ne <- sum(y[tr] == event); nn <- sum(y[tr] != event)
    if (min(ne, nn) < 20L) warn <- c(warn, sprintf("Only %d Training rows are in the smaller class; every estimate is shaky.", min(ne, nn)))
    if (algo == "reg" && ne < 10L * length(x_vars)) warn <- c(warn, sprintf("Fewer than 10 events per predictor (%d events, %d predictors): logistic regression may overfit.", ne, length(x_vars))) }
  pp <- pm_prep_fit(d[tr, , drop = FALSE], x_vars)
  Xtr <- pm_prep_apply(pp, d[tr, x_vars, drop = FALSE])
  ytr <- y[tr]
  fit <- pm_fit_core(algo, task, Xtr, ytr, p, pp, ylev, event)
  Xall <- pm_prep_apply(pp, d[, x_vars, drop = FALSE])
  pred <- pm_predict_core(algo, task, fit, Xall, pp, ylev, event)
  if (!is.null(attr(fit, "pm_sep"))) warn <- c(warn, attr(fit, "pm_sep"))
  if (!is.null(attr(fit, "pm_note"))) warn <- c(warn, attr(fit, "pm_note"))
  im <- attr(Xall, "imputed"); if (length(im)) warn <- c(warn, sprintf("Missing predictor values were filled in (Training median or most common level): %s.", paste(sprintf("%s %d", names(im), im), collapse = ", ")))
  un <- attr(Xall, "unseen"); if (length(un)) warn <- c(warn, sprintf("Category levels not seen in Training were mapped to a known level: %s.", paste(sprintf("%s %d", names(un), un), collapse = ", ")))
  cv <- NULL; k <- suppressWarnings(as.integer(cv_k %||% 0L)); if (length(k) && is.finite(k) && k >= 2L) cv <- pm_cv(algo, task, Xtr, ytr, p, pp, ylev, event, min(10L, k), p$seed %||% 2026L)
  np <- if (inherits(fit, "lm")) max(0L, sum(!is.na(stats::coef(fit))) - 1L) else length(pp$mm_cols)
  pm <- list(algo = algo, label = pm_algo_label(algo, task), task = task, y = prep$y, x_vars = x_vars, ylev = ylev, event = event, pp = pp, fit = fit,
    params = p, pred = pred, y_obs = y, sets = sets[PM_SETS], n = vapply(sets[PM_SETS], length, integer(1)), n_par = np,
    importance = pm_importance(algo, task, fit, pp), warnings = warn, cv = cv, xgb_version = if (algo == "xgb") as.character(utils::packageVersion("xgboost")) else NULL,
    seconds = round(proc.time()[["elapsed"]] - t0, 2))
  class(pm) <- "dtp_pm"
  pm
}
print.dtp_pm <- function(x, ...) { cat(sprintf("%s for %s (%s); n Training %d, Validation %d, Test %d\n", x$label, x$y, x$task, x$n[1], x$n[2], x$n[3])); invisible(x) }

# k-fold cross-validation on the Training rows (stratified by class): the primary metric per fold.
pm_cv <- function(algo, task, X, y, p, pp, ylev, event, k, seed) {
  n <- nrow(X); set.seed(seed); fold <- integer(n)
  if (task == "regression") fold <- sample(rep_len(seq_len(k), n)) else for (lv in levels(y)) { ix <- which(y == lv); fold[ix] <- sample(rep_len(seq_len(k), length(ix))) }
  vals <- vapply(seq_len(k), function(f) {
    te <- fold == f; if (!any(te) || all(te)) return(NA_real_)
    pp2 <- pm_prep_fit(X[!te, , drop = FALSE], pp$x_vars); X1 <- pm_prep_apply(pp2, X[!te, , drop = FALSE]); X2 <- pm_prep_apply(pp2, X[te, , drop = FALSE])
    fit <- tryCatch(pm_fit_core(algo, task, X1, y[!te], p, pp2, ylev, event), error = function(e) NULL); if (is.null(fit)) return(NA_real_)
    pr <- pm_predict_core(algo, task, fit, X2, pp2, ylev, event)
    if (task == "binary") pm_auc(as.integer(y[te] == event), pr[, event]) else if (task == "multiclass") pm_multi_metrics(y[te], pr)$macro_f1 else sqrt(mean((y[te] - pr)^2))
  }, numeric(1))
  list(k = k, metric = switch(task, binary = "AUC", multiclass = "Macro-F1", "RMSE"), values = vals, mean = mean(vals, na.rm = TRUE), sd = stats::sd(vals, na.rm = TRUE))
}

# ---------- metrics (pure R) ----------
pm_auc <- function(y1, p) { n1 <- sum(y1 == 1); n0 <- sum(y1 == 0); if (!n1 || !n0) return(NA_real_); r <- rank(p); (sum(r[y1 == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }
pm_roc <- function(y1, p) {
  n1 <- sum(y1 == 1); n0 <- sum(y1 == 0); if (!n1 || !n0) return(data.frame(fpr = numeric(0), tpr = numeric(0), thr = numeric(0)))
  o <- order(-p); ps <- p[o]; yy <- y1[o]; tp <- cumsum(yy == 1); fp <- cumsum(yy == 0); idx <- c(which(diff(ps) != 0), length(ps))
  data.frame(fpr = c(0, fp[idx] / n0), tpr = c(0, tp[idx] / n1), thr = c(Inf, ps[idx]))
}
pm_bin_metrics <- function(y1, p, threshold = 0.5) {
  pr <- p >= threshold; tp <- sum(pr & y1 == 1); fp <- sum(pr & y1 == 0); fn <- sum(!pr & y1 == 1); tn <- sum(!pr & y1 == 0)
  prec <- if (tp + fp) tp / (tp + fp) else NA_real_; rec <- if (tp + fn) tp / (tp + fn) else NA_real_
  f1 <- if (is.finite(prec) && is.finite(rec) && prec + rec > 0) 2 * prec * rec / (prec + rec) else NA_real_
  pc <- pmin(pmax(p, 1e-15), 1 - 1e-15)
  list(n = length(y1), events = sum(y1 == 1), auc = pm_auc(y1, p), accuracy = (tp + tn) / length(y1), precision = prec, recall = rec, f1 = f1,
       specificity = if (tn + fp) tn / (tn + fp) else NA_real_, logloss = -mean(y1 * log(pc) + (1 - y1) * log(1 - pc)), brier = mean((p - y1)^2),
       tp = tp, fp = fp, fn = fn, tn = tn)
}
pm_multi_metrics <- function(y, P) {
  lv <- colnames(P); pc <- lv[max.col(P, ties.method = "first")]; ya <- as.character(y)
  f1s <- vapply(lv, function(l) { tp <- sum(pc == l & ya == l); fp <- sum(pc == l & ya != l); fn <- sum(pc != l & ya == l)
    if (tp + fp + fn == 0) NA_real_ else 2 * tp / (2 * tp + fp + fn) }, numeric(1))
  pr <- P[cbind(seq_along(ya), match(ya, lv))]
  list(n = length(ya), accuracy = mean(pc == ya), macro_f1 = mean(f1s, na.rm = TRUE), logloss = -mean(log(pmin(pmax(pr, 1e-15), 1))),
       cm = table(Actual = factor(ya, levels = lv), Predicted = factor(pc, levels = lv)))
}
pm_reg_metrics <- function(y, pr, n_par) {
  e <- y - pr; n <- length(y); sst <- sum((y - mean(y))^2); r2 <- if (sst > 0) 1 - sum(e^2) / sst else NA_real_
  adj <- if (is.finite(r2) && n - n_par - 1 > 0) 1 - (1 - r2) * (n - 1) / (n - n_par - 1) else NA_real_
  list(n = n, rmse = sqrt(mean(e^2)), mae = mean(abs(e)), r2 = r2, adj_r2 = adj)
}
# The set the app judges a model on: Validation when there is one, else Test, else Training.
pm_eval_set <- function(n) { n <- n[PM_SETS]; n[is.na(n)] <- 0L; if (n[["Validation"]] > 0) "Validation" else if (n[["Test"]] > 0) "Test" else "Training" }

# Metrics on Training, Validation and Test side by side (sets with no rows are left out).
eval_predictive_model <- function(pm, threshold = 0.5, sets = pm$sets) {
  threshold <- min(max(as.numeric(threshold %||% 0.5), PM_THR_RANGE[1]), PM_THR_RANGE[2])
  rows <- list(); roc <- list(); cm <- list(); mets <- list()
  for (s in PM_SETS) {
    ix <- sets[[s]]; if (!length(ix)) next
    if (pm$task == "binary") {
      y1 <- as.integer(pm$y_obs[ix] == pm$event); p1 <- pm$pred[ix, pm$event]; m <- pm_bin_metrics(y1, p1, threshold)
      rows[[s]] <- data.frame(Set = s, n = m$n, Events = m$events, AUC = m$auc, Accuracy = m$accuracy, Precision = m$precision, Recall = m$recall, F1 = m$f1, "Log-loss" = m$logloss, Brier = m$brier, check.names = FALSE)
      r <- pm_roc(y1, p1); if (nrow(r)) roc[[s]] <- cbind(Set = s, r, stringsAsFactors = FALSE)
      other <- setdiff(pm$ylev, pm$event)
      cm[[s]] <- matrix(c(m$tn, m$fn, m$fp, m$tp), 2, dimnames = list(Actual = c(other, pm$event), Predicted = c(other, pm$event)))
    } else if (pm$task == "multiclass") {
      m <- pm_multi_metrics(pm$y_obs[ix], pm$pred[ix, , drop = FALSE])
      rows[[s]] <- data.frame(Set = s, n = m$n, Accuracy = m$accuracy, "Macro-F1" = m$macro_f1, "Log-loss" = m$logloss, check.names = FALSE)
      cm[[s]] <- unclass(m$cm)
    } else {
      m <- pm_reg_metrics(pm$y_obs[ix], pm$pred[ix], pm$n_par)
      rows[[s]] <- data.frame(Set = s, n = m$n, RMSE = m$rmse, MAE = m$mae, "R-square" = m$r2, "Adj. R-square" = m$adj_r2, check.names = FALSE)
    }
    mets[[s]] <- m
  }
  tab <- do.call(rbind, unname(rows)); rownames(tab) <- NULL
  structure(list(task = pm$task, table = tab, roc = if (length(roc)) do.call(rbind, unname(roc)) else NULL, cm = cm, metrics = mets, threshold = threshold,
    eval_set = pm_eval_set(pm$n), primary = switch(pm$task, binary = "AUC", multiclass = "Macro-F1", "RMSE"), label = pm$label, name = pm$name %||% pm$label), class = "dtp_pm_eval")
}
print.dtp_pm_eval <- function(x, ...) { print(x$table, row.names = FALSE, digits = 4); invisible(x) }

# The threshold with the best F1 or Youden's J (recall + specificity - 1) on Validation (Training when there is
# no Validation set). Never chosen on Test: Test stays an honest final check.
pm_best_threshold <- function(pm, criterion = c("f1", "youden"), set = NULL) {
  criterion <- match.arg(criterion); if (pm$task != "binary") stop("A threshold applies to a two-class Y only.")
  if (is.null(set)) set <- if (pm$n[["Validation"]] > 0) "Validation" else "Training"
  if (identical(set, "Test")) stop("The threshold is never tuned on the Test set.")
  ix <- pm$sets[[set]]; y1 <- as.integer(pm$y_obs[ix] == pm$event); p1 <- pm$pred[ix, pm$event]
  grid <- seq(PM_THR_RANGE[1], PM_THR_RANGE[2], by = 0.01)
  val <- vapply(grid, function(t) { m <- pm_bin_metrics(y1, p1, t); if (criterion == "f1") m$f1 else m$recall + m$specificity - 1 }, numeric(1))
  if (all(!is.finite(val))) return(list(threshold = 0.5, value = NA_real_, set = set, criterion = criterion))
  i <- which.max(replace(val, !is.finite(val), -Inf)); list(threshold = round(grid[i], 2), value = val[i], set = set, criterion = criterion)
}

# ---------- leaderboard ----------
# Every fitted model side by side, ranked on the Validation set (Test when there is no Validation set).
# Binary Y: AUC (higher is better); more classes: Macro-F1; a number: RMSE (lower is better).
build_predictive_leaderboard <- function(models, threshold = 0.5) {
  models <- Filter(function(m) inherits(m, "dtp_pm"), models)
  if (!length(models)) return(NULL)
  task <- models[[1]]$task; rank_set <- pm_eval_set(models[[1]]$n)
  prim <- switch(task, binary = "AUC", multiclass = "Macro-F1", "RMSE"); lower <- task == "regression"
  sec <- switch(task, binary = c("Accuracy", "F1", "Log-loss"), multiclass = c("Accuracy", "Log-loss"), c("MAE", "R-square"))
  rows <- lapply(seq_along(models), function(i) {
    m <- models[[i]]; ev <- eval_predictive_model(m, threshold); t <- ev$table
    g <- function(s, col) { v <- t[t$Set == s, col]; if (length(v)) v[1] else NA_real_ }
    r <- data.frame(Model = m$name %||% names(models)[i] %||% m$label, Method = m$label, check.names = FALSE, stringsAsFactors = FALSE)
    for (s in PM_SETS) r[[paste(s, prim)]] <- g(s, prim)
    for (c0 in sec) r[[paste(rank_set, c0)]] <- g(rank_set, c0)
    r[["n Training"]] <- m$n[["Training"]]; r[["n Validation"]] <- m$n[["Validation"]]; r[["n Test"]] <- m$n[["Test"]]
    r[["Seconds"]] <- m$seconds
    r
  })
  lb <- do.call(rbind, rows); key <- lb[[paste(rank_set, prim)]]
  o <- order(if (lower) key else -key, na.last = TRUE); lb <- lb[o, , drop = FALSE]
  lb <- cbind(Rank = seq_len(nrow(lb)), lb); rownames(lb) <- NULL
  structure(lb, rank_set = rank_set, primary = prim, lower_better = lower, task = task)
}

# ---------- score a new dataset ----------
# newdata: a data frame (for example clean_columns(read_data_file("new.csv")) or an Excel sheet).
# Returns newdata with .pred_class and .pred_prob_<level> (classification) or .pred_value (a number) appended,
# plus attr "score_info": n rows scored, values filled in, unseen levels, extra columns ignored.
score_predictive_new_data <- function(pm, newdata, threshold = 0.5) {
  if (!inherits(pm, "dtp_pm")) stop("Choose a fitted predictive model first.")
  if (!is.data.frame(newdata) || !nrow(newdata)) stop("The new file has no rows to score.")
  miss <- setdiff(pm$x_vars, names(newdata))
  if (length(miss)) stop(sprintf("The new file is missing %d required predictor column%s: %s. Add %s with the same names as in the training data.",
    length(miss), if (length(miss) == 1L) "" else "s", paste(miss, collapse = ", "), if (length(miss) == 1L) "it" else "them"))
  X <- pm_prep_apply(pm$pp, newdata); pr <- pm_predict_core(pm$algo, pm$task, pm$fit, X, pm$pp, pm$ylev, pm$event)
  out <- newdata; drop <- grepl("^[.]pred_", names(out)); if (any(drop)) out <- out[, !drop, drop = FALSE]
  if (pm$task == "regression") out$.pred_value <- pr
  else if (pm$task == "binary") {
    thr <- min(max(as.numeric(threshold %||% 0.5), PM_THR_RANGE[1]), PM_THR_RANGE[2]); p1 <- pr[, pm$event]
    out$.pred_class <- ifelse(p1 >= thr, pm$event, setdiff(pm$ylev, pm$event)); out[[paste0(".pred_prob_", pm$event)]] <- p1
  } else {
    out$.pred_class <- pm$ylev[max.col(pr, ties.method = "first")]
    for (l in pm$ylev) out[[paste0(".pred_prob_", l)]] <- pr[, l]
  }
  info <- list(n = nrow(out), model = pm$name %||% pm$label, method = pm$label, imputed = attr(X, "imputed"), unseen = attr(X, "unseen"),
    extra = setdiff(names(newdata), c(pm$x_vars, pm$y)), has_y = pm$y %in% names(newdata), threshold = if (pm$task == "binary") thr else NULL)
  attr(out, "score_info") <- info
  out
}

# ---------- charts (Storytelling with Data: mostly grey, one cobalt accent, direct labels, takeaway titles) ----------
pm_theme <- function(compact = FALSE) {
  b <- if (compact) 11 else 13
  ggplot2::theme_minimal(base_size = b) + ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(), panel.grid.major = ggplot2::element_line(colour = "#EEF2F7", linewidth = 0.4),
    plot.title = ggplot2::element_text(face = "bold", colour = PM_INK, size = b + 1, hjust = 0), plot.title.position = "plot",
    plot.subtitle = ggplot2::element_text(colour = PM_DARK, size = b - 1), plot.caption = ggplot2::element_text(colour = "#64748B", hjust = 0, size = b - 3),
    plot.caption.position = "plot", axis.text = ggplot2::element_text(colour = "#64748B"), axis.title = ggplot2::element_text(colour = PM_DARK, size = b - 1),
    legend.position = "none", plot.background = ggplot2::element_rect(fill = "#FFFFFF", colour = NA), plot.margin = ggplot2::margin(8, 14, 8, 8))
}
pm_wrap <- function(s, k) paste(strwrap(s, k), collapse = "\n")
pm_set_cols <- function(eval_set) { cl <- c(Training = PM_LIGHT, Validation = PM_GREY, Test = PM_GREY); cl[[eval_set]] <- PM_ACCENT; cl }
pm_n_caption <- function(n) paste0("n: ", paste(sprintf("%s %s", names(n)[n > 0], fmt_n(n[n > 0])), collapse = " \u00b7 "))

# ROC curves of one model on Training, Validation and Test; the set it is judged on is the accent.
pm_plot_roc <- function(ev, compact = FALSE) {
  r <- ev$roc; if (is.null(r) || !nrow(r)) return(NULL)
  es <- ev$eval_set; cl <- pm_set_cols(es); t <- ev$table; sets <- intersect(PM_SETS, unique(r$Set))
  r$Set <- factor(r$Set, levels = sets); auc <- stats::setNames(t$AUC, t$Set)
  lab <- data.frame(Set = factor(rev(sets), levels = sets), x = 0.98, y = 0.06 + 0.085 * (seq_along(sets) - 1), stringsAsFactors = FALSE)
  lab$txt <- if (compact) sprintf("%s  AUC %s", lab$Set, pm_fmt(auc[as.character(lab$Set)], 2)) else sprintf("%s  AUC %s  (n = %s)", lab$Set, pm_fmt(auc[as.character(lab$Set)], 2), fmt_n(t$n[match(as.character(lab$Set), t$Set)]))
  g <- ggplot2::ggplot(r, ggplot2::aes(fpr, tpr, colour = Set, group = Set)) +
    ggplot2::geom_abline(intercept = 0, slope = 1, linetype = "dashed", colour = "#CBD5E1") +
    ggplot2::annotate("text", x = 0.62, y = 0.55, label = "coin flip", colour = "#94A3B8", size = if (compact) 3 else 3.4, angle = 0, hjust = 0) +
    ggplot2::geom_step(ggplot2::aes(linewidth = Set), direction = "vh") +
    ggplot2::geom_text(data = lab, ggplot2::aes(x = x, y = y, label = txt, colour = Set), inherit.aes = FALSE, hjust = 1, fontface = "bold", size = if (compact) 3.1 else 3.6) +
    ggplot2::scale_colour_manual(values = cl) + ggplot2::scale_linewidth_manual(values = stats::setNames(ifelse(sets == es, 1.5, 0.8), sets)) +
    ggplot2::scale_x_continuous("Non-events flagged (false positive rate)", limits = c(0, 1), breaks = c(0, 0.5, 1), expand = c(0.01, 0.01)) +
    ggplot2::scale_y_continuous("Events caught (true positive rate)", limits = c(0, 1), breaks = c(0, 0.5, 1), expand = c(0.01, 0.01)) +
    ggplot2::labs(title = pm_wrap(sprintf("%s: AUC %s on %s rows", ev$label, pm_fmt(auc[[es]], 2), es), if (compact) 40 else 70),
      subtitle = if (!compact) "Higher and further left is better; the dashed line is a coin flip.", caption = pm_n_caption(stats::setNames(t$n, t$Set))) +
    pm_theme(compact) + ggplot2::coord_equal()
  g
}
# Top predictors (up to 15) as horizontal bars; the top three are the accent.
pm_plot_importance <- function(pm, top = 15L, compact = FALSE) {
  im <- pm$importance; im <- im[im$Importance > 0, , drop = FALSE]
  if (!nrow(im)) return(NULL)
  im <- utils::head(im, top); im$Variable <- factor(im$Variable, levels = rev(im$Variable)); im$hl <- seq_len(nrow(im)) <= 3L
  ggplot2::ggplot(im, ggplot2::aes(x = Scaled, y = Variable, fill = hl)) + ggplot2::geom_col(width = 0.68) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.0f", Scaled), colour = hl), hjust = -0.25, size = if (compact) 3 else 3.5, fontface = "bold") +
    ggplot2::scale_fill_manual(values = c("TRUE" = PM_ACCENT, "FALSE" = "#C3CCD8")) + ggplot2::scale_colour_manual(values = c("TRUE" = PM_ACCENT, "FALSE" = PM_DARK)) +
    ggplot2::scale_x_continuous(NULL, limits = c(0, 112), breaks = NULL, expand = c(0, 0)) + ggplot2::scale_y_discrete(NULL) +
    ggplot2::labs(title = pm_wrap(sprintf("%s matters most to the %s", as.character(im$Variable[1]), pm_lc(pm$label)), if (compact) 40 else 70),
      subtitle = paste0(attr(pm$importance, "what"), "; scaled so the top predictor = 100"),
      caption = sprintf("Learned on the Training rows (n = %s). Importance shows what the model leans on, not cause and effect.", fmt_n(pm$n[["Training"]]))) +
    pm_theme(compact) + ggplot2::theme(panel.grid.major = ggplot2::element_blank(), axis.text.y = ggplot2::element_text(colour = PM_INK))
}
pm_reg_rows <- function(pm, set) { ix <- pm$sets[[set]]; data.frame(actual = pm$y_obs[ix], pred = pm$pred[ix]) }
pm_plot_pred_actual <- function(pm, set = pm_eval_set(pm$n), compact = FALSE) {
  d <- pm_reg_rows(pm, set); if (!nrow(d)) return(NULL); m <- pm_reg_metrics(d$actual, d$pred, pm$n_par)
  lim <- range(c(d$actual, d$pred), finite = TRUE)
  ggplot2::ggplot(d, ggplot2::aes(pred, actual)) + ggplot2::geom_abline(intercept = 0, slope = 1, colour = PM_ACCENT, linewidth = 1) +
    ggplot2::geom_point(colour = "#64748B", alpha = 0.45, size = if (compact) 1.4 else 1.9) +
    ggplot2::annotate("text", x = lim[2], y = lim[2], label = "perfect prediction", colour = PM_ACCENT, hjust = 1, vjust = -0.6, size = if (compact) 3 else 3.4, fontface = "bold") +
    ggplot2::scale_x_continuous(paste("Predicted", pm$y), limits = lim) + ggplot2::scale_y_continuous(paste("Actual", pm$y), limits = lim) +
    ggplot2::labs(title = pm_wrap(sprintf("On %s rows the %s explains %.0f%% of %s", set, pm_lc(pm$label), 100 * max(0, m$r2), pm$y), if (compact) 40 else 70),
      subtitle = if (!compact) sprintf("RMSE %s, MAE %s. Points on the line are perfect predictions.", pm_fmt_big(m$rmse), pm_fmt_big(m$mae)), caption = sprintf("n = %s %s rows", fmt_n(nrow(d)), set)) + pm_theme(compact)
}
pm_plot_residuals <- function(pm, set = pm_eval_set(pm$n), compact = FALSE) {
  d <- pm_reg_rows(pm, set); if (!nrow(d)) return(NULL); d$res <- d$actual - d$pred
  big <- mean(abs(d$res) > 2 * stats::sd(d$res))
  ggplot2::ggplot(d, ggplot2::aes(pred, res)) + ggplot2::geom_hline(yintercept = 0, colour = PM_ACCENT, linewidth = 1) +
    ggplot2::geom_point(colour = "#64748B", alpha = 0.45, size = if (compact) 1.4 else 1.9) +
    ggplot2::scale_x_continuous(paste("Predicted", pm$y)) + ggplot2::scale_y_continuous("Actual minus predicted") +
    ggplot2::labs(title = pm_wrap(sprintf("Residuals on %s rows: %.0f%% miss by more than 2 SD", set, 100 * big), if (compact) 40 else 70),
      subtitle = if (!compact) "A good model scatters evenly around the zero line; a curve or funnel means it misses a pattern.", caption = sprintf("n = %s %s rows", fmt_n(nrow(d)), set)) + pm_theme(compact)
}
# Leaderboard chart: each model's primary metric on every set; the ranking set is the accent.
pm_plot_leaderboard <- function(lb, compact = FALSE) {
  if (is.null(lb) || !nrow(lb)) return(NULL)
  prim <- attr(lb, "primary"); rs <- attr(lb, "rank_set"); cols <- paste(PM_SETS, prim)
  lbl <- paste0(lb$Model, if (compact) "" else paste0(" \u00b7 ", lb$Method))
  d <- do.call(rbind, lapply(PM_SETS, function(s) { v <- lb[[paste(s, prim)]]; data.frame(Model = lbl, Set = s, v = v, stringsAsFactors = FALSE) }))
  d <- d[is.finite(d$v), , drop = FALSE]; d$Model <- factor(d$Model, levels = rev(lbl)); cl <- pm_set_cols(rs)
  dl <- d[d$Set == rs, , drop = FALSE]
  ggplot2::ggplot(d, ggplot2::aes(v, Model)) + ggplot2::geom_line(ggplot2::aes(group = Model), colour = "#E2E8F0", linewidth = 1.6) +
    ggplot2::geom_point(ggplot2::aes(colour = Set), size = if (compact) 3 else 3.8) +
    ggplot2::geom_text(data = dl, ggplot2::aes(label = pm_fmt(v, if (prim == "RMSE") 0 else 3)), colour = PM_ACCENT, vjust = -1.1, size = if (compact) 3 else 3.5, fontface = "bold") +
    ggplot2::scale_colour_manual(values = cl) + ggplot2::scale_x_continuous(prim, expand = ggplot2::expansion(mult = 0.12)) + ggplot2::scale_y_discrete(NULL) +
    ggplot2::labs(title = pm_wrap(sprintf("%s leads on %s %s", lb$Model[1], rs, prim), if (compact) 40 else 70),
      subtitle = sprintf("Blue dot = %s (ranking set); grey = %s.", rs, paste(setdiff(PM_SETS, rs), collapse = " / ")),
      caption = paste0(if (prim == "RMSE") "Lower RMSE is better. " else "Higher is better. ", pm_n_caption(c(Training = lb[["n Training"]][1], Validation = lb[["n Validation"]][1], Test = lb[["n Test"]][1])))) +
    pm_theme(compact) + ggplot2::theme(axis.text.y = ggplot2::element_text(colour = PM_INK))
}
# ROC curves of every fitted two-class model on one set; the best is the accent.
pm_plot_roc_models <- function(models, set, compact = FALSE) {
  models <- Filter(function(m) inherits(m, "dtp_pm") && m$task == "binary", models); if (length(models) < 1L) return(NULL)
  cur <- lapply(models, function(m) { ix <- m$sets[[set]]; y1 <- as.integer(m$y_obs[ix] == m$event); r <- pm_roc(y1, m$pred[ix, m$event]); if (!nrow(r)) return(NULL)
    r$Model <- m$name %||% m$label; attr(r, "auc") <- pm_auc(y1, m$pred[ix, m$event]); r })
  cur <- Filter(Negate(is.null), cur); if (!length(cur)) return(NULL)
  auc <- vapply(cur, function(r) attr(r, "auc"), 0); nms <- vapply(cur, function(r) r$Model[1], ""); best <- nms[which.max(auc)]
  d <- do.call(rbind, cur); d$Model <- factor(d$Model, levels = nms[order(auc)])
  cl <- stats::setNames(rep(PM_GREY, length(nms)), nms); cl[[best]] <- PM_ACCENT
  o <- order(auc); lab <- data.frame(Model = factor(nms[o], levels = nms[order(auc)]), x = 0.98, y = 0.06 + 0.075 * (seq_along(o) - 1), txt = sprintf("%s  AUC %s", nms[o], pm_fmt(auc[o], 2)))
  ggplot2::ggplot(d, ggplot2::aes(fpr, tpr, colour = Model, group = Model)) + ggplot2::geom_abline(intercept = 0, slope = 1, linetype = "dashed", colour = "#CBD5E1") +
    ggplot2::geom_step(ggplot2::aes(linewidth = Model == best), direction = "vh") +
    ggplot2::geom_text(data = lab, ggplot2::aes(x = x, y = y, label = txt, colour = Model), inherit.aes = FALSE, hjust = 1, fontface = "bold", size = if (compact) 3 else 3.5) +
    ggplot2::scale_colour_manual(values = cl) + ggplot2::scale_linewidth_manual(values = c("TRUE" = 1.5, "FALSE" = 0.8)) +
    ggplot2::scale_x_continuous("Non-events flagged (false positive rate)", limits = c(0, 1), breaks = c(0, 0.5, 1)) + ggplot2::scale_y_continuous("Events caught (true positive rate)", limits = c(0, 1), breaks = c(0, 0.5, 1)) +
    ggplot2::labs(title = pm_wrap(sprintf("%s ranks %s rows best: AUC %s", best, set, pm_fmt(max(auc), 2)), if (compact) 40 else 70),
      caption = sprintf("n = %s %s rows; every model uses the same rows.", fmt_n(length(models[[1]]$sets[[set]])), set)) + pm_theme(compact) + ggplot2::coord_equal()
}
