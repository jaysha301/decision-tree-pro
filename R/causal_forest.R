# Decision Tree Pro v2.1: Causal Forest (AT44) using grf::causal_forest().
# Estimates overall Average Treatment Effect (ATE) and heterogeneous Conditional Average Treatment Effects (CATE).
# R 4.0 compatible (no |> or \(x) syntax).

CF_ACCENT <- "#1D4ED8"
CF_GREY   <- "#64748B"
CF_LIGHT  <- "#CBD5E1"
CF_INK    <- "#16243B"

cf_has_grf <- function() requireNamespace("grf", quietly = TRUE)

cf_missing_msg <- function() "Install the grf package from CRAN to run Causal Forest: install.packages('grf')."

# Columns with exactly 2 distinct non-NA values (valid binary treatment W).
cf_binary_candidates <- function(df, exclude = character(0)) {
  if (is.null(df) || !ncol(df)) return(character(0))
  nms <- setdiff(names(df), exclude)
  keep <- vapply(nms, function(cn) {
    v <- df[[cn]]
    v <- v[!is.na(v)]
    length(unique(v)) == 2L
  }, logical(1))
  nms[keep]
}

# Columns valid as outcome Y: numeric/integer with >= 2 unique values, or binary (2 unique non-NA values).
cf_outcome_candidates <- function(df, exclude = character(0)) {
  if (is.null(df) || !ncol(df)) return(character(0))
  nms <- setdiff(names(df), exclude)
  keep <- vapply(nms, function(cn) {
    v <- df[[cn]]
    v <- v[!is.na(v)]
    u <- unique(v)
    if (length(u) < 2L) return(FALSE)
    is.numeric(v) || is.integer(v) || length(u) == 2L
  }, logical(1))
  nms[keep]
}

# Levels of a binary column in stable display order.
cf_binary_levels <- function(vec) {
  if (is.factor(vec)) {
    lv <- levels(droplevels(vec[!is.na(vec)]))
    return(as.character(lv))
  }
  if (is.logical(vec)) return(c("FALSE", "TRUE"))
  u <- sort(unique(vec[!is.na(vec)]))
  as.character(u)
}

# Encode a 2-level vector as numeric 0/1.
cf_encode_binary <- function(vec, treated_level = NULL) {
  lvs <- cf_binary_levels(vec)
  if (length(lvs) != 2L) stop("Binary variable must have exactly 2 distinct non-missing values.")
  if (is.null(treated_level) || !(as.character(treated_level) %in% lvs)) {
    if (all(lvs %in% c("0", "1"))) treated_level <- "1"
    else if (all(tolower(lvs) %in% c("no", "yes"))) treated_level <- lvs[tolower(lvs) == "yes"][1]
    else if (all(tolower(lvs) %in% c("false", "true"))) treated_level <- lvs[tolower(lvs) == "true"][1]
    else treated_level <- lvs[2]
  }
  treated_level <- as.character(treated_level)
  control_level <- setdiff(lvs, treated_level)[1]
  val <- as.numeric(as.character(vec) == treated_level)
  list(val = val, treated = treated_level, control = control_level, levels = lvs)
}

# Encode covariates X into a numeric matrix with a column-to-original-variable map.
cf_encode_x <- function(df, x_cols, rare_min = 5L, max_levels = 30L) {
  mats <- list()
  col_map <- character(0)
  dropped <- character(0)
  for (cn in x_cols) {
    v <- df[[cn]]
    if (is.logical(v)) v <- as.numeric(v)
    if (is.numeric(v) || is.integer(v)) {
      num <- as.numeric(v)
      if (length(unique(num[is.finite(num)])) < 2L) { dropped <- c(dropped, cn); next }
      m <- matrix(num, ncol = 1L)
      colnames(m) <- cn
      mats[[length(mats) + 1L]] <- m
      col_map <- c(col_map, stats::setNames(cn, cn))
    } else {
      f <- as.character(v)
      tb <- sort(table(f), decreasing = TRUE)
      if (length(tb) < 2L) { dropped <- c(dropped, cn); next }
      keep_lv <- names(tb)[tb >= rare_min]
      if (length(keep_lv) > max_levels) keep_lv <- keep_lv[seq_len(max_levels)]
      if (length(keep_lv) < 2L) keep_lv <- names(tb)[seq_len(min(2L, length(tb)))]
      if (length(keep_lv) < length(tb)) {
        f[!(f %in% keep_lv)] <- "Other"
        f <- factor(f, levels = c(keep_lv, "Other"))
      } else {
        f <- factor(f, levels = keep_lv)
      }
      if (nlevels(droplevels(f)) < 2L) { dropped <- c(dropped, cn); next }
      mm <- stats::model.matrix(~ f - 1, data = data.frame(f = droplevels(f)))
      colnames(mm) <- paste0(cn, "=", sub("^f", "", colnames(mm)))
      keep_c <- apply(mm, 2, function(z) length(unique(z)) >= 2L)
      if (!any(keep_c)) { dropped <- c(dropped, cn); next }
      mm <- mm[, keep_c, drop = FALSE]
      mats[[length(mats) + 1L]] <- mm
      col_map <- c(col_map, stats::setNames(rep(cn, ncol(mm)), colnames(mm)))
    }
  }
  if (!length(mats)) stop("No usable covariates with variation remain after encoding.")
  X <- do.call(cbind, mats)
  list(X = X, col_map = col_map, dropped = dropped)
}

# Build subgroup responsiveness profile by predicted CATE quantiles.
cf_subgroup_profile <- function(cate, y_num, w_num, small_n = 30L) {
  n <- length(cate)
  k <- if (n >= 80L) 4L else if (n >= 45L) 3L else 2L
  probs <- seq(0, 1, length.out = k + 1L)
  brks <- unique(stats::quantile(cate, probs = probs, na.rm = TRUE, names = FALSE))
  if (length(brks) < 3L) {
    # Tied predictions: split by rank
    rk <- rank(cate, ties.method = "first")
    grp <- cut(rk, breaks = seq(0, n, length.out = k + 1L), include.lowest = TRUE, labels = FALSE)
  } else {
    grp <- cut(cate, breaks = brks, include.lowest = TRUE, labels = FALSE)
  }
  g_actual <- sort(unique(grp))
  ng <- length(g_actual)
  lbls <- if (ng == 4L) {
    c("Q1 (Lowest responders)", "Q2 (Below-average)", "Q3 (Above-average)", "Q4 (Highest responders)")
  } else if (ng == 3L) {
    c("Low responders", "Middle responders", "High responders")
  } else if (ng == 2L) {
    c("Lower responders", "Higher responders")
  } else {
    "All rows"
  }
  rows <- lapply(seq_along(g_actual), function(i) {
    ix <- which(grp == g_actual[i])
    n_g <- length(ix)
    ix1 <- ix[w_num[ix] == 1]
    ix0 <- ix[w_num[ix] == 0]
    m1 <- if (length(ix1)) mean(y_num[ix1]) else NA_real_
    m0 <- if (length(ix0)) mean(y_num[ix0]) else NA_real_
    data.frame(
      Group = lbls[i],
      n = as.integer(n_g),
      n_treated = as.integer(length(ix1)),
      n_control = as.integer(length(ix0)),
      Mean_CATE = mean(cate[ix]),
      Observed_Treated = m1,
      Observed_Control = m0,
      Observed_Diff = if (is.finite(m1) && is.finite(m0)) m1 - m0 else NA_real_,
      Small_Group = (n_g < small_n) || (length(ix1) < 10L) || (length(ix0) < 10L),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# Fit grf::causal_forest on complete cases of df.
fit_causal_forest <- function(df, y_col, w_col, x_cols, treated_level = NULL, y_event_level = NULL,
                              num_trees = 1000L, seed = 42L, small_n = 30L) {
  if (!cf_has_grf()) stop(cf_missing_msg())
  if (is.null(df) || !is.data.frame(df) || !nrow(df)) stop("Load a dataset first.")
  if (is.null(y_col) || !(y_col %in% names(df))) stop("Choose a valid outcome column (Y).")
  if (is.null(w_col) || !(w_col %in% names(df))) stop("Choose a valid binary treatment column (W).")
  if (identical(y_col, w_col)) stop("Outcome (Y) and treatment (W) must be different columns.")
  x_cols <- setdiff(intersect(as.character(x_cols), names(df)), c(y_col, w_col))
  if (!length(x_cols)) stop("Choose at least one covariate (X) different from Y and W.")

  t0 <- proc.time()[["elapsed"]]
  num_trees <- as.integer(min(4000L, max(100L, round(as.numeric(num_trees %||% 1000L)))))
  seed <- as.integer(max(1L, round(as.numeric(seed %||% 42L))))
  small_n <- as.integer(max(5L, round(as.numeric(small_n %||% 30L))))

  cols_used <- c(y_col, w_col, x_cols)
  sub_df <- df[, cols_used, drop = FALSE]
  n_total <- nrow(sub_df)
  cc <- stats::complete.cases(sub_df)
  sub_df <- sub_df[cc, , drop = FALSE]
  n_complete <- nrow(sub_df)
  n_dropped <- n_total - n_complete
  if (n_complete < 10L) stop(sprintf("Only %d complete rows remain after dropping missing values (need at least 10).", n_complete))

  w_enc <- cf_encode_binary(sub_df[[w_col]], treated_level = treated_level)
  W <- w_enc$val
  n_treated <- as.integer(sum(W == 1))
  n_control <- as.integer(sum(W == 0))
  if (n_treated < 2L || n_control < 2L) {
    stop(sprintf("Both treatment arms need at least 2 complete rows (got %d treated, %d control).", n_treated, n_control))
  }

  y_raw <- sub_df[[y_col]]
  if (is.numeric(y_raw) || is.integer(y_raw)) {
    u_y <- unique(y_raw[!is.na(y_raw)])
    if (length(u_y) < 2L) stop("Outcome (Y) has only one unique value on complete rows.")
    Y <- as.numeric(y_raw)
    y_type <- if (all(u_y %in% c(0, 1))) "binary" else "numeric"
    y_event <- if (y_type == "binary") "1" else NULL
  } else {
    y_enc <- cf_encode_binary(y_raw, treated_level = y_event_level)
    Y <- y_enc$val
    y_type <- "binary"
    y_event <- y_enc$treated
  }

  x_enc <- cf_encode_x(sub_df, x_cols)
  X <- x_enc$X

  cf <- grf::causal_forest(X = X, Y = Y, W = W, num.trees = num_trees, seed = seed, num.threads = 1L)

  # Overlap / positivity check on estimated propensity scores (W.hat)
  w_hat <- as.numeric(cf$W.hat)
  n_extreme_propensity <- as.integer(sum(is.finite(w_hat) & (w_hat < 0.05 | w_hat > 0.95)))
  pct_extreme_propensity <- if (n_complete > 0L) 100 * n_extreme_propensity / n_complete else 0
  overlap_warning <- if (n_extreme_propensity > 0L) {
    sprintf("Overlap warning: %s of %s rows (%.1f%%) have extreme estimated propensity scores (W.hat < 0.05 or > 0.95). Treatment assignment is strongly predictable from covariates for those rows, so causal effects rely on extrapolation.",
            fmt_n(n_extreme_propensity), fmt_n(n_complete), pct_extreme_propensity)
  } else NULL

  ate_all <- tryCatch(
    grf::average_treatment_effect(cf, target.sample = "all"),
    error = function(e) c(estimate = NA_real_, std.err = NA_real_)
  )
  ate_target <- "all"
  ate_raw <- ate_all
  if (!is.finite(ate_all[["estimate"]]) || !is.finite(ate_all[["std.err"]])) {
    ate_raw <- tryCatch(
      grf::average_treatment_effect(cf, target.sample = "overlap"),
      error = function(e) c(estimate = NA_real_, std.err = NA_real_)
    )
    ate_target <- "overlap"
    fb_note <- "Standard overall ATE (target.sample = 'all') was non-finite due to poor propensity overlap, so the app fell back to the Overlap-weighted ATE (ATO, target.sample = 'overlap')."
    overlap_warning <- if (is.null(overlap_warning)) paste0("Overlap warning: ", fb_note) else paste(overlap_warning, fb_note)
  }
  ate <- as.numeric(ate_raw[["estimate"]])
  se <- as.numeric(ate_raw[["std.err"]])
  ci_lo <- ate - 1.96 * se
  ci_hi <- ate + 1.96 * se
  p_val <- if (is.finite(se) && se > 0) 2 * stats::pnorm(-abs(ate / se)) else NA_real_

  # Omnibus heterogeneity calibration test (grf::test_calibration)
  cal <- tryCatch(grf::test_calibration(cf), error = function(e) NULL)
  het_p <- NA_real_
  if (!is.null(cal) && is.matrix(cal) && "differential.forest.prediction" %in% rownames(cal) && ncol(cal) >= 4L) {
    hp <- suppressWarnings(as.numeric(cal["differential.forest.prediction", 4L]))
    if (is.finite(hp)) het_p <- hp
  }
  het_warning <- if (is.finite(het_p) && het_p >= 0.05) {
    sprintf("Weak evidence of treatment-effect heterogeneity (grf::test_calibration differential p = %.3f >= 0.05): estimated subgroup differences may reflect sampling noise.", het_p)
  } else NULL

  cate <- as.numeric(stats::predict(cf)$predictions)
  subgroups <- cf_subgroup_profile(cate, Y, W, small_n = small_n)

  vi_raw <- as.numeric(grf::variable_importance(cf))
  names(vi_raw) <- colnames(X)
  agg_map <- x_enc$col_map[names(vi_raw)]
  agg <- tapply(vi_raw, agg_map, sum, na.rm = TRUE)
  imp_df <- data.frame(
    Variable = names(agg),
    Importance = as.numeric(agg),
    stringsAsFactors = FALSE
  )
  imp_df <- imp_df[order(-imp_df$Importance, imp_df$Variable), , drop = FALSE]
  mx <- max(imp_df$Importance, 0)
  imp_df$Scaled <- if (mx > 0) 100 * imp_df$Importance / mx else 0
  rownames(imp_df) <- NULL

  small_flags <- character(0)
  if (n_complete < small_n) small_flags <- c(small_flags, sprintf("Complete-case n = %d is below %d", n_complete, small_n))
  if (n_treated < small_n) small_flags <- c(small_flags, sprintf("Treated arm (%s) has n = %d (< %d)", w_enc$treated, n_treated, small_n))
  if (n_control < small_n) small_flags <- c(small_flags, sprintf("Control arm (%s) has n = %d (< %d)", w_enc$control, n_control, small_n))

  valid_sub <- subgroups[!subgroups$Small_Group, , drop = FALSE]
  top_valid <- if (nrow(valid_sub)) valid_sub[which.max(valid_sub$Mean_CATE), , drop = FALSE] else NULL
  bot_valid <- if (nrow(valid_sub)) valid_sub[which.min(valid_sub$Mean_CATE), , drop = FALSE] else NULL

  res <- list(
    y_col = y_col,
    y_type = y_type,
    y_event = y_event,
    w_col = w_col,
    w_treated = w_enc$treated,
    w_control = w_enc$control,
    x_cols = x_cols,
    x_dropped = x_enc$dropped,
    num_trees = num_trees,
    seed = seed,
    small_n = small_n,
    n_total = as.integer(n_total),
    n_complete = as.integer(n_complete),
    n_dropped = as.integer(n_dropped),
    n_treated = n_treated,
    n_control = n_control,
    ate = ate,
    ate_target = ate_target,
    se = se,
    ci_lo = ci_lo,
    ci_hi = ci_hi,
    p_val = p_val,
    n_extreme_propensity = n_extreme_propensity,
    pct_extreme_propensity = pct_extreme_propensity,
    overlap_warning = overlap_warning,
    het_p = het_p,
    het_warning = het_warning,
    cate = cate,
    subgroups = subgroups,
    top_valid = top_valid,
    bot_valid = bot_valid,
    importance = imp_df,
    small_flags = small_flags,
    seconds = round(proc.time()[["elapsed"]] - t0, 2)
  )
  class(res) <- "dtp_cf"
  res
}

print.dtp_cf <- function(x, ...) {
  u <- if (x$y_type == "binary") "pp" else "units"
  mult <- if (x$y_type == "binary") 100 else 1
  ate_lbl <- if (identical(x$ate_target, "overlap")) "Overlap-weighted ATE (ATO)" else "ATE"
  cat(sprintf(
    "Causal Forest (grf): %s (%s vs %s) -> %s | n = %d (%d treated, %d control)
  %s = %+.3f %s (95%% CI: [%+.3f, %+.3f], SE = %.3f)
",
    x$w_col, x$w_treated, x$w_control, x$y_col, x$n_complete, x$n_treated, x$n_control,
    ate_lbl, x$ate * mult, u, x$ci_lo * mult, x$ci_hi * mult, x$se * mult
  ))
  if (!is.null(x$overlap_warning)) cat("  ", x$overlap_warning, "
", sep = "")
  if (is.finite(x$het_p %||% NA_real_)) cat(sprintf("  Heterogeneity calibration p = %.3f
", x$het_p))
  invisible(x)
}

cf_fmt_eff <- function(val, y_type) {
  if (!is.finite(val)) return("n/a")
  if (identical(y_type, "binary")) sprintf("%+.1f pp", 100 * val)
  else sprintf("%+.3g", val)
}

cf_fmt_lvl <- function(val, y_type) {
  if (!is.finite(val)) return("n/a")
  if (identical(y_type, "binary")) sprintf("%.1f%%", 100 * val)
  else formatC(val, format = "fg", digits = 4, big.mark = ",")
}

# CATE distribution plot (Storytelling with Data light-blue Guided Studio style).
cf_plot_cate <- function(cf_res, compact = FALSE) {
  mult <- if (identical(cf_res$y_type, "binary")) 100 else 1
  unit_lbl <- if (identical(cf_res$y_type, "binary")) "Estimated effect (percentage points)" else paste0("Estimated effect on ", cf_res$y_col)
  df <- data.frame(cate = cf_res$cate * mult)
  ate_v <- cf_res$ate * mult
  is_ov <- identical(cf_res$ate_target, "overlap")
  ate_lbl <- if (is_ov) "Overlap-weighted ATE (ATO)" else "Overall ATE"
  ate_txt <- if (identical(cf_res$y_type, "binary")) sprintf("%s: %+.1f pp", ate_lbl, ate_v) else sprintf("%s: %+.3g", ate_lbl, ate_v)
  ttl <- sprintf("Estimated treatment effect across rows (%s %s)", if (is_ov) "Overlap-weighted ATE (ATO)" else "ATE", cf_fmt_eff(cf_res$ate, cf_res$y_type))
  sub <- sprintf("W = %s (%s vs %s) · Y = %s · n = %s complete cases (%s treated, %s control)",
                 cf_res$w_col, cf_res$w_treated, cf_res$w_control, cf_res$y_col,
                 fmt_n(cf_res$n_complete), fmt_n(cf_res$n_treated), fmt_n(cf_res$n_control))
  bins <- min(35L, max(12L, round(sqrt(length(cf_res$cate)))))
  p <- ggplot2::ggplot(df, ggplot2::aes(x = cate)) +
    ggplot2::geom_histogram(bins = bins, fill = "#CBD5E1", color = "#FFFFFF", linewidth = 0.35) +
    ggplot2::geom_vline(xintercept = 0, linetype = "solid", color = "#64748B", linewidth = 0.6) +
    ggplot2::geom_vline(xintercept = ate_v, linetype = "dashed", color = CF_ACCENT, linewidth = 1.0) +
    ggplot2::annotate("label", x = ate_v, y = Inf, label = ate_txt, vjust = 1.35,
                      fill = "#EFF6FF", color = CF_ACCENT, fontface = "bold", size = if (compact) 3.1 else 3.5) +
    ggplot2::labs(title = pm_wrap(ttl, if (compact) 32 else 62), subtitle = pm_wrap(sub, if (compact) 42 else 78), x = unit_lbl, y = "Rows (count)",
                  caption = pm_wrap(sprintf("Out-of-bag CATE predictions from grf::causal_forest (%d trees, seed %d).", cf_res$num_trees, cf_res$seed), if (compact) 46 else 86)) +
    pm_theme(compact)
  p
}

# Heterogeneity variable importance horizontal bar chart.
cf_plot_importance <- function(cf_res, top = 12L, compact = FALSE) {
  d <- utils::head(cf_res$importance, top)
  if (!nrow(d)) return(ggplot2::ggplot() + ggplot2::theme_void())
  d$Variable <- factor(d$Variable, levels = rev(d$Variable))
  d$hi <- seq_len(nrow(d)) == 1L
  d$lbl <- sprintf("%.0f", d$Scaled)
  ttl <- sprintf("%s drives the most treatment-effect heterogeneity", as.character(d$Variable[1]))
  ggplot2::ggplot(d, ggplot2::aes(x = Scaled, y = Variable, fill = hi)) +
    ggplot2::geom_col(width = 0.68, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(label = lbl), hjust = -0.18, size = if (compact) 3.1 else 3.4, color = CF_INK, fontface = "bold") +
    ggplot2::scale_fill_manual(values = c("TRUE" = CF_ACCENT, "FALSE" = "#94A3B8")) +
    ggplot2::scale_x_continuous(limits = c(0, 114), expand = c(0, 0)) +
    ggplot2::labs(title = ttl,
                  subtitle = "Heterogeneity split importance (grf::variable_importance, aggregated by predictor, top = 100)",
                  x = "Relative heterogeneity importance (top = 100)", y = NULL,
                  caption = sprintf("n = %s complete cases.", fmt_n(cf_res$n_complete))) +
    pm_theme(compact) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

# Reproducible R Code lines for AT40 append-only session log.
cf_rcode_lines <- function(y_col, w_col, x_cols, treated_level = NULL, y_event_level = NULL,
                           num_trees = 1000L, seed = 42L, small_n = 30L, ate_target = "all") {
  ov_note <- if (identical(ate_target, "overlap")) {
    "# Note: poor propensity overlap; result uses Overlap-weighted ATE (ATO, target.sample = 'overlap')"
  } else NULL
  c(
    ov_note,
    sprintf("cf <- fit_causal_forest(prep$data, y_col = %s, w_col = %s, x_cols = %s, treated_level = %s, y_event_level = %s, num_trees = %s, seed = %s, small_n = %s)",
            rc_lit(y_col), rc_lit(w_col), rc_lit(as.character(x_cols)),
            if (is.null(treated_level)) "NULL" else rc_lit(as.character(treated_level)),
            if (is.null(y_event_level)) "NULL" else rc_lit(as.character(y_event_level)),
            rc_lit(as.integer(num_trees)), rc_lit(as.integer(seed)), rc_lit(as.integer(small_n))),
    "print(cf)",
    "print(cf$subgroups, row.names = FALSE)   # subgroup responsiveness profile",
    "print(utils::head(cf$importance[, c('Variable', 'Scaled')], 12), row.names = FALSE)   # heterogeneity importance"
  )
}
