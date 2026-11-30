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
      verdicts <- c(verdicts, if (df1 == 0) sprintf("Step %d: adding %s adds no new information (its terms are redundant with earlier blocks).", k, added)
        else sprintf("Step %d: adding %s explains %s%s of the variation in %s and %s (F change(%d, %d) = %.2f, p %s).",
        k, added, fmt_pct_gain(r2 - r2p), if (k > 1) " more" else "", prep$y, if (!is.na(pv) && pv < alpha) "is statistically significant" else "is not statistically significant", df1, df2, Fc,
        if (is.na(pv)) "n/a" else if (pv < 0.001) "< 0.001" else paste("=", sprintf("%.3f", pv))))
      if (n / max(1, m$rank - 1) < 10) warn <- c(warn, sprintf("Step %d: fewer than 10 rows per term (%s rows, %d terms); estimates may be unstable.", k, fmt_n(n), m$rank - 1))
      ct <- stats::coef(s); coefs[[k]] <- data.frame(Term = rownames(ct), Estimate = ct[, 1], SE = ct[, 2], p = ct[, 4], stringsAsFactors = FALSE)
    } else {
      ll <- hier_ll(kind, m); llp <- hier_ll(kind, prev)
      mcf <- 1 - ll / ll0; mcfp <- 1 - llp / ll0
      lr <- 2 * (ll - llp); df <- hier_df(kind, m) - hier_df(kind, prev)
      pv <- if (df > 0) stats::pchisq(lr, df, lower.tail = FALSE) else NA
      row <- cbind(row, data.frame(McFadden = mcf, `McFadden change` = mcf - mcfp, `LR chi-square` = lr, df = df, `p (change)` = pv, Nagelkerke = nagelkerke(ll, ll0, n), check.names = FALSE))
      verdicts <- c(verdicts, if (df == 0) sprintf("Step %d: adding %s adds no new information (its terms are redundant with earlier blocks).", k, added)
        else sprintf("Step %d: adding %s raises McFadden pseudo-R-square by %s and %s (LR chi-square(%d) = %.2f, p %s).",
        k, added, fmt_gain3(mcf - mcfp), if (!is.na(pv) && pv < alpha) "is statistically significant" else "is not statistically significant", df, lr,
        if (is.na(pv)) "n/a" else if (pv < 0.001) "< 0.001" else paste("=", sprintf("%.3f", pv))))
      npar <- if (kind == "Logistic") m$rank - 1 else ncol(as.matrix(stats::coef(m))) - 1
      epv <- ev_min / max(1, npar)
      if (epv < 10) warn <- c(warn, sprintf("Step %d: about %.1f events per variable (smallest class n = %s, %d terms); below 10, estimates may be biased.", k, epv, fmt_n(ev_min), npar))
      ct <- coef_table(kind, m)
      fv <- as.matrix(stats::fitted(m)); if (kind == "Logistic") fv <- cbind(fv, 1 - fv)
      sep <- any(apply(fv, 1, max) > 1 - 1e-6)
      fl <- if (sep) separation_flags(ct, kind, full, yname, xn) else rep("", nrow(ct))
      ct$Unreliable <- nzchar(fl); ct$FlagNote <- fl
      coefs[[k]] <- ct
      if (sep) warn <- c(warn, sprintf("Step %d: some rows are predicted with probability near 1 (possible separation, or a very strong predictor).%s", k,
        if (any(ct$Unreliable)) sprintf(" %d coefficient row(s) are flagged in the coefficient table.", sum(ct$Unreliable)) else ""))
    }
    if (sum(is.na(stats::coef(m))) > sum(is.na(stats::coef(prev)))) warn <- c(warn, sprintf("Step %d: some terms are redundant (perfectly predicted by others) and were dropped.", k))
    steps[[k]] <- row; prev <- m
  }
  if (length(steps) >= 3) notes <- c(notes, MULTI_TEST_NOTE)
  list(kind = kind, steps = do.call(rbind, steps), coefs = coefs, verdicts = verdicts, warnings = warn, notes = notes,
       blocks = blocks, n = n, n_all = n_all, y = prep$y, data = full, xn_of = xn_of)
}

SEPARATED_NOTE <- "Unreliable: groups perfectly separated"
UNSTABLE_NOTE <- "Unstable: SE inflated by separation elsewhere in the model"
# Scale-free separation flags for a step where separation fired (intercepts are never flagged).
# Category dummies: separated when the level, or the reference level, has a zero cell in the level x outcome-class
#   table for the classes the coefficient compares (binary: either class; multinomial: its class or the base class).
# Numeric terms: separated when the standardized estimate |estimate x SD(x)| > 10 together with a weak Wald statistic
#   (|z| < 2 or standardized SE > 1), or when the SE is not finite.
# Other rows whose standardized SE (SE x SD(x); SE for 0/1 dummies) exceeds 10 are marked unstable, not separated.
separation_flags <- function(ct, kind, full, yname, xn) {
  out <- rep("", nrow(ct)); if (!length(xn)) return(out)
  X <- stats::model.matrix(stats::as.formula(paste("~", paste(xn, collapse = " + "))), data = full)
  asg <- attr(X, "assign"); y <- as.character(full[[yname]])
  if (length(y) != nrow(X)) return(out); yy <- y
  base <- if (kind == "Multinomial") levels(factor(full[[yname]]))[1] else NA
  for (i in seq_len(nrow(ct))) {
    tm <- ct$Term[i]; cls <- NA
    if (kind == "Multinomial") { cls <- sub(": .*$", "", tm); tm <- sub("^[^:]*: ", "", tm) }
    if (tm == "(Intercept)" || !tm %in% colnames(X)) next
    x <- X[, tm]; j <- asg[match(tm, colnames(X))]
    dummy <- all(x %in% c(0, 1)) && !is.numeric(full[[xn[j]]])
    if (dummy) {
      ref <- rowSums(X[, asg == j, drop = FALSE]) == 0
      classes <- if (kind == "Multinomial") c(cls, base) else unique(yy)
      zero <- any(vapply(classes, function(cc) sum(x == 1 & yy == cc) == 0 || sum(ref & yy == cc) == 0, logical(1)))
      if (zero) out[i] <- SEPARATED_NOTE else if (!is.finite(ct$SE[i]) || ct$SE[i] > 10) out[i] <- UNSTABLE_NOTE
    } else {
      sdx <- stats::sd(x)
      z <- ct$Estimate[i] / ct$SE[i]
      # separation shows as a huge standardized estimate whose Wald statistic collapses; a strong, well-estimated effect is not flagged
      if (!is.finite(ct$SE[i]) || (abs(ct$Estimate[i] * sdx) > 10 && (abs(z) < 2 || ct$SE[i] * sdx > 1))) out[i] <- SEPARATED_NOTE
      else if (ct$SE[i] * sdx > 10) out[i] <- UNSTABLE_NOTE
    }
  }
  out
}

# Shared number formatting for the new tabs: never e-notation.
fmt_est <- function(x) vapply(x, function(z) {
  if (is.na(z)) return("")
  if (!is.finite(z)) return(if (z > 0) "Inf" else "-Inf")
  if (z == 0) return("0")
  if (abs(z) < 1e-9) return(if (z > 0) "< 0.000000001" else "> -0.000000001")
  d <- max(0, min(12, 3 - floor(log10(abs(z))) - 1))   # 3 significant digits, fixed notation
  formatC(round(z, d), format = "f", digits = d, big.mark = ",")
}, "")
fmt_fix <- function(x, d = 3) vapply(x, function(z) if (is.na(z)) "" else formatC(z, format = "f", digits = d, big.mark = ","), "")
fmt_pv <- function(x) vapply(x, fmt_p, "")
MULTI_TEST_NOTE <- "Each step is tested at 0.05; with many steps, some 'significant' gains can arise by chance. Judge gains by the R-square change as well as p."
# A gain is never shown as 0 when it is not 0 (no "0.0000" next to a significant p).
fmt_chg <- function(x, d = 4) vapply(x, function(z) if (is.na(z)) "" else if (z > 0 && z < 0.5 * 10^-d) paste0("< ", formatC(10^-d, format = "f", digits = d))
  else if (z < 0 && z > -0.5 * 10^-d) formatC(0, format = "f", digits = d) else formatC(z, format = "f", digits = d), "")   # tiny negative (rounding) -> 0
fmt_pct_gain <- function(x) if (is.na(x)) "n/a" else if (x > 0 && 100 * x < 0.05) "less than 0.1%" else sprintf("%.1f%%", 100 * x)
fmt_gain3 <- function(x) if (is.na(x)) "n/a" else if (x > 0 && x < 0.0005) "less than 0.001" else sprintf("%.3f", x)
# Odds ratios keep enough digits to show how far they are from 1 (e.g. 0.99997 is not shown as 1.00).
fmt_or <- function(x) vapply(x, function(z) { if (is.na(z)) return(""); if (z < 0.001) return("< 0.001"); if (z > 1000) return("> 1000")
  if (abs(z - 1) < 5e-9) return("1.00")
  if (abs(z - 1) >= 0.005) return(fmt_est(z))
  d <- max(2, min(10, ceiling(-log10(abs(z - 1))) + 2)); if (abs(z) >= 1000) return(fmt_est(z)); formatC(round(z, d), format = "f", digits = d) }, "")

hier_steps_display <- function(r) {
  df <- r$steps
  for (k in names(df)) {
    if (!is.numeric(df[[k]])) next
    df[[k]] <- if (k == "p (change)") fmt_pv(df[[k]]) else if (k %in% c("n used", "Complete cases")) fmt_n(df[[k]])
      else if (k %in% c("Step", "df1", "df2", "df")) as.character(df[[k]]) else if (k %in% c("F change", "LR chi-square")) fmt_fix(df[[k]], 2) else fmt_chg(df[[k]])
  }
  df
}
hier_coef_display <- function(r, k) {
  ct <- r$coefs[[k]]; un <- if (is.null(ct$Unreliable)) rep(FALSE, nrow(ct)) else ct$Unreliable
  out <- data.frame(Term = ct$Term, Estimate = fmt_est(ct$Estimate), SE = fmt_est(ct$SE), p = fmt_pv(ct$p), stringsAsFactors = FALSE)
  if (!is.null(ct$OddsRatio)) out$`Odds ratio` <- fmt_or(ct$OddsRatio)
  if (any(un)) out$Note <- if (!is.null(ct$FlagNote)) ct$FlagNote else ifelse(un, SEPARATED_NOTE, "")
  out
}
