# Decision Tree Pro: fit metrics for each set (Training / Validation / Test).

auc_binary <- function(score, pos) {
  pos <- as.logical(pos); n1 <- sum(pos); n0 <- sum(!pos)
  if (n1 == 0 || n0 == 0) return(NA_real_)
  r <- rank(score)
  (sum(r[pos]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

roc_points <- function(score, pos) {
  pos <- as.logical(pos)
  th <- sort(unique(c(Inf, score, -Inf)), decreasing = TRUE)
  data.frame(threshold = th,
             tpr = vapply(th, function(t) mean(score[pos] >= t), numeric(1)),
             fpr = vapply(th, function(t) mean(score[!pos] >= t), numeric(1)))
}

lift_points <- function(score, pos) {
  pos <- as.logical(pos); n <- length(pos); base <- mean(pos)
  o <- order(-score); cp <- cumsum(pos[o])
  frac <- seq_len(n) / n
  data.frame(portion = frac, lift = (cp / seq_len(n)) / base)
}

# Class predictions: binary uses Prob[event] >= threshold; 3+ classes use the largest probability.
predict_class <- function(probs, ctx, event_idx = NULL, threshold = 0.5) {
  if (ctx$K == 2L && !is.null(event_idx)) {
    other <- setdiff(1:2, event_idx)
    ifelse(probs[, event_idx] >= threshold, event_idx, other)
  } else max.col(probs, ties.method = "first")
}

# Metrics for one set. Returns a named list; NULL if rows is empty.
set_metrics <- function(tree, ctx, rows, event_idx = NULL, threshold = 0.5, is_training = FALSE) {
  if (!length(rows)) return(NULL)
  y <- ctx$y[rows]; n <- length(rows)
  p <- predict_tree(tree, ctx, rows)
  ns <- n_splits(tree)
  if (ctx$tree_type == "regression") {
    e <- y - p$pred
    sst <- sum((y - mean(y))^2)
    out <- list(N = n, RSquare = if (sst > 0) 1 - sum(e^2) / sst else NA_real_,
                RMSE = sqrt(mean(e^2)), MAE = mean(abs(e)), Splits = ns)
    if (is_training) {
      k <- length(leaf_ids(tree)) + 1
      out$AICc <- n * log(sum(e^2) / n) + 2 * k + if (n - k - 1 > 0) 2 * k * (k + 1) / (n - k - 1) else NA
    }
    out
  } else {
    P <- p$probs
    py <- pmax(P[cbind(seq_len(n), y)], 1e-12)
    ll <- sum(log(py)); ll0 <- sum(log(pmax(tree$prior[y], 1e-12)))
    cls <- predict_class(P, ctx, event_idx, threshold)
    acc <- mean(cls == y)
    rec <- vapply(seq_len(ctx$K), function(k) if (any(y == k)) mean(cls[y == k] == k) else NA_real_, numeric(1))
    auc <- if (ctx$K == 2L) auc_binary(P[, event_idx %||% 2L], y == (event_idx %||% 2L))
           else mean(vapply(seq_len(ctx$K), function(k) auc_binary(P[, k], y == k), numeric(1)), na.rm = TRUE)
    list(N = n, RSquare = 1 - ll / ll0, Misclassification = 1 - acc, Accuracy = acc,
         BalancedAccuracy = mean(rec, na.rm = TRUE), LogLoss = -ll / n, AUC = auc, Splits = ns)
  }
}

`%||%` <- function(a, b) if (is.null(a)) b else a

confusion <- function(tree, ctx, rows, event_idx = NULL, threshold = 0.5) {
  p <- predict_tree(tree, ctx, rows)
  cls <- predict_class(p$probs, ctx, event_idx, threshold)
  tab <- table(Actual = factor(ctx$ylev[ctx$y[rows]], levels = ctx$ylev), Predicted = factor(ctx$ylev[cls], levels = ctx$ylev))
  tab
}

# Metrics table: one column per set present, rows = metrics, with N first.
metrics_table <- function(tree, ctx, sets, event_idx = NULL, threshold = 0.5) {
  ml <- list()
  for (s in names(sets)) if (length(sets[[s]])) ml[[s]] <- set_metrics(tree, ctx, sets[[s]], event_idx, threshold, is_training = s == "Training")
  keys <- unique(unlist(lapply(ml, names)))
  tab <- data.frame(Metric = keys, stringsAsFactors = FALSE)
  for (s in names(ml)) tab[[s]] <- vapply(keys, function(k) { v <- ml[[s]][[k]]; if (is.null(v)) NA_real_ else as.numeric(v) }, numeric(1))
  tab
}
