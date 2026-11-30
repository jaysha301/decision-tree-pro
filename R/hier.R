# Decision Tree Pro: hierarchical (blockwise) regression on the full data.
# Continuous Y: OLS with R-square change and F-change. Binary Y: logistic; Nominal/Ordinal Y with
# 3+ classes: multinomial. Categorical steps report McFadden change, the LR test and Nagelkerke.
# Every step uses the same rows: the complete cases on Y and all variables in all blocks.

hier_kind <- function(prep) {
  if (prep$y_type == "Continuous") "OLS" else if (length(prep$levels[[prep$y]]) == 2L) "Logistic" else "Multinomial"
}

# Clean the blocks: keep known X variables, drop repeats of a variable already in an earlier block,
# drop empty blocks. Returns list(blocks, notes).
hier_clean_blocks <- function(blocks, x_vars) {
  notes <- character(0); seen <- character(0); out <- list()
  for (b in seq_along(blocks)) {
    v <- intersect(as.character(blocks[[b]]), x_vars)
    dup <- intersect(v, seen)
    if (length(dup)) notes <- c(notes, sprintf("Block %d: %s already entered in an earlier block, so it was left out here.", b, paste(dup, collapse = ", ")))
    v <- setdiff(v, seen)
    if (length(v)) { out[[length(out) + 1]] <- v; seen <- c(seen, v) }
    else if (length(blocks[[b]])) notes <- c(notes, sprintf("Block %d has no new variables and was skipped.", b))
  }
  list(blocks = out, notes = notes)
}

hier_fit_one <- function(kind, d, yname, xn) {
  f <- stats::as.formula(paste(yname, "~", if (length(xn)) paste(xn, collapse = " + ") else "1"))
  if (kind == "OLS") stats::lm(f, data = d)
  else if (kind == "Logistic") suppressWarnings(stats::glm(f, data = d, family = stats::binomial()))
  else {
    m <- nnet::multinom(f, data = d, trace = FALSE, maxit = 1000, reltol = 1e-12, abstol = 1e-12)
    if (m$convergence != 0) m <- nnet::multinom(f, data = d, trace = FALSE, maxit = 10000, reltol = 1e-12, abstol = 1e-12)
    m
  }
}
hier_df <- function(kind, m) if (kind == "OLS") m$rank else if (kind == "Logistic") m$rank else length(stats::coef(m))
hier_ll <- function(kind, m) as.numeric(stats::logLik(m))

fmt_p <- function(p) if (is.na(p)) "" else if (p < 0.001) "< 0.001" else sprintf("%.3f", p)

hier_fit <- function(prep, blocks, event = NULL, alpha = 0.05) {
  cb <- hier_clean_blocks(blocks, prep$x_vars); blocks <- cb$blocks; notes <- cb$notes
  if (!length(blocks)) stop("Put at least one variable in Block 1.")
  kind <- hier_kind(prep); all_v <- unlist(blocks)
  full <- model_frame_tv(prep, seq_len(nrow(prep$data)), all_v, event)   # common complete-case set
  dn <- attr(full, "orig_names"); xn_of <- stats::setNames(names(full)[-1], dn[-1]); yname <- names(full)[1]
  n_all <- nrow(prep$data); n <- nrow(full)
  if (n < n_all) notes <- c(notes, sprintf("%s of %s rows have a missing value in Y or a block variable, so every step uses the same %s complete rows.", fmt_n(n_all - n), fmt_n(n_all), fmt_n(n)))
  if (n < 30) notes <- c(notes, sprintf("Very small group, results unreliable: only %s complete rows.", fmt_n(n)))
  if (kind == "Multinomial" && prep$y_type == "Ordinal") notes <- c(notes, "Y is ordinal; the hierarchical steps use multinomial logistic models (order not used).")
  ev_min <- if (kind != "OLS") min(table(full[[yname]])) else NA
  m0 <- hier_fit_one(kind, full, yname, character(0)); ll0 <- if (kind == "OLS") NA else hier_ll(kind, m0)
  prev <- m0; steps <- list(); coefs <- list(); verdicts <- character(0); warn <- character(0)
  for (k in seq_along(blocks)) {
    xn <- unname(xn_of[unlist(blocks[seq_len(k)])])
    m <- hier_fit_one(kind, full, yname, xn)
    cc <- sum(stats::complete.cases(prep$data[, c(prep$y, unlist(blocks[seq_len(k)])), drop = FALSE]))
    added <- paste(blocks[[k]], collapse = ", ")
    row <- data.frame(Step = k, `Added terms` = added, `n used` = n, `Complete cases` = cc, check.names = FALSE, stringsAsFactors = FALSE)
    if (kind == "OLS") {
      s <- summary(m); s0 <- summary(prev)
      r2 <- s$r.squared; r2p <- if (k == 1) 0 else s0$r.squared
      df1 <- m$rank - prev$rank; df2 <- m$df.residual
      rss <- sum(stats::residuals(m)^2); rssp <- sum(stats::residuals(prev)^2)
      Fc <- if (df1 > 0) ((rssp - rss) / df1) / (rss / df2) else NA
      pv <- if (df1 > 0) stats::pf(Fc, df1, df2, lower.tail = FALSE) else NA
      row <- cbind(row, data.frame(`R-square` = r2, `Adj. R-square` = s$adj.r.squared, `R-square change` = r2 - r2p, `F change` = Fc, df1 = df1, df2 = df2, `p (change)` = pv, check.names = FALSE))
      verdicts <- c(verdicts, sprintf("Step %d: adding %s explains %.1f%%%s of the variation in %s and %s (F change(%d, %d) = %.2f, p %s).",
        k, added, 100 * (r2 - r2p), if (k > 1) " more" else "", prep$y, if (!is.na(pv) && pv < alpha) "is statistically significant" else "is not statistically significant", df1, df2, Fc,
        if (is.na(pv)) "n/a" else if (pv < 0.001) "< 0.001" else paste("=", sprintf("%.3f", pv))))
      if (n / max(1, m$rank - 1) < 10) warn <- c(warn, sprintf("Step %d: fewer than 10 rows per term (%s rows, %d terms); estimates may be unstable.", k, fmt_n(n), m$rank - 1))
      ct <- stats::coef(s); coefs[[k]] <- data.frame(Term = rownames(ct), Estimate = ct[, 1], SE = ct[, 2], p = ct[, 4], stringsAsFactors = FALSE)
    } else {
      ll <- hier_ll(kind, m); llp <- hier_ll(kind, prev)
      mcf <- 1 - ll / ll0; mcfp <- 1 - llp / ll0
      lr <- 2 * (ll - llp); df <- hier_df(kind, m) - hier_df(kind, prev)
      pv <- if (df > 0) stats::pchisq(lr, df, lower.tail = FALSE) else NA
      row <- cbind(row, data.frame(McFadden = mcf, `McFadden change` = mcf - mcfp, `LR chi-square` = lr, df = df, `p (change)` = pv, Nagelkerke = nagelkerke(ll, ll0, n), check.names = FALSE))
      verdicts <- c(verdicts, sprintf("Step %d: adding %s explains %.1f%%%s (McFadden pseudo-R-square%s) and %s (LR chi-square(%d) = %.2f, p %s).",
        k, added, 100 * (mcf - mcfp), if (k > 1) " more" else "", if (k > 1) " change" else "", if (!is.na(pv) && pv < alpha) "is statistically significant" else "is not statistically significant", df, lr,
        if (is.na(pv)) "n/a" else if (pv < 0.001) "< 0.001" else paste("=", sprintf("%.3f", pv))))
      npar <- if (kind == "Logistic") m$rank - 1 else ncol(as.matrix(stats::coef(m))) - 1
      epv <- ev_min / max(1, npar)
      if (epv < 10) warn <- c(warn, sprintf("Step %d: about %.1f events per variable (smallest class n = %s, %d terms); below 10, estimates may be biased.", k, epv, fmt_n(ev_min), npar))
      coefs[[k]] <- coef_table(kind, m)
      fv <- as.matrix(stats::fitted(m)); if (kind == "Logistic") fv <- cbind(fv, 1 - fv)
      if (any(apply(fv, 1, max) > 1 - 1e-6)) warn <- c(warn, sprintf("Step %d: possible separation (some rows predicted with probability near 1); coefficients may be extreme.", k))
    }
    if (any(is.na(stats::coef(m)))) warn <- c(warn, sprintf("Step %d: some terms are redundant (perfectly predicted by others) and were dropped.", k))
    steps[[k]] <- row; prev <- m
  }
  list(kind = kind, steps = do.call(rbind, steps), coefs = coefs, verdicts = verdicts, warnings = warn, notes = notes,
       blocks = blocks, n = n, n_all = n_all, y = prep$y, data = full, xn_of = xn_of)
}
