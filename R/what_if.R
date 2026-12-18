# Decision Tree Pro v2.1: Interactive What-If Simulator (AT45).
# Works with any fitted Predictive Modeling Studio model (RF, XGBoost, Decision Tree, Logistic/Linear Regression).
# R 4.0 compatible (no |> or \(x) syntax).

WI_ACCENT <- "#1D4ED8"
WI_BASE   <- "#94A3B8"
WI_INK    <- "#16243B"

# Compute Training typical baseline profile (median for numeric, mode for categorical).
wi_typical_baseline <- function(pm, df) {
  tr <- pm$sets$Training
  sub <- df[tr, pm$x_vars, drop = FALSE]
  row <- list()
  for (v in pm$x_vars) {
    x <- sub[[v]]
    ok <- x[!is.na(x)]
    if (is.numeric(x) || is.integer(x)) {
      val <- if (length(ok)) stats::median(as.numeric(ok)) else 0
      if (is.integer(x)) val <- as.integer(round(val))
      row[[v]] <- val
    } else if (is.factor(x)) {
      tb <- sort(table(ok), decreasing = TRUE)
      lv <- if (length(tb)) names(tb)[1] else levels(x)[1]
      row[[v]] <- factor(lv, levels = levels(x))
    } else if (is.logical(x)) {
      tb <- sort(table(ok), decreasing = TRUE)
      row[[v]] <- if (length(tb)) as.logical(names(tb)[1]) else FALSE
    } else {
      tb <- sort(table(ok), decreasing = TRUE)
      row[[v]] <- if (length(tb)) names(tb)[1] else ""
    }
  }
  as.data.frame(row, stringsAsFactors = FALSE, check.names = FALSE)
}

# Extract a specific row from df as a 1-row baseline, filling missing X values with typical Training values.
wi_row_baseline <- function(pm, df, row_idx) {
  idx <- suppressWarnings(as.integer(row_idx))
  if (!length(idx) || is.na(idx) || idx < 1L || idx > nrow(df)) stop("Row index is out of range.")
  typ <- wi_typical_baseline(pm, df)
  row <- df[idx, pm$x_vars, drop = FALSE]
  imputed <- character(0)
  for (v in pm$x_vars) {
    if (is.na(row[[v]][1])) {
      row[[v]][1] <- typ[[v]][1]
      imputed <- c(imputed, v)
    }
  }
  rownames(row) <- NULL
  attr(row, "row_idx") <- idx
  attr(row, "imputed") <- imputed
  row
}

# Searchable labels for picking an existing row by index/ID.
wi_row_choices <- function(df, max_rows = 2000L) {
  if (is.null(df) || !nrow(df)) return(character(0))
  n <- min(nrow(df), as.integer(max_rows))
  nms <- names(df)
  id_cols <- nms[grepl("(^id$|_id$|number$|emp|name|code)", tolower(nms))]
  show_cols <- unique(c(utils::head(id_cols, 1L), utils::head(setdiff(nms, id_cols), 2L)))
  show_cols <- utils::head(show_cols, 2L)
  idx <- seq_len(n)
  if (length(show_cols)) {
    desc <- apply(df[idx, show_cols, drop = FALSE], 1, function(r) {
      paste(sprintf("%s=%s", show_cols, trimws(as.character(r))), collapse = ", ")
    })
    lbls <- sprintf("Row %d · %s", idx, desc)
  } else {
    lbls <- sprintf("Row %d", idx)
  }
  stats::setNames(as.character(idx), lbls)
}

# Per-predictor Training stats for sliders, dropdowns, and sparse/out-of-range warnings.
wi_predictor_stats <- function(pm, df) {
  tr <- pm$sets$Training
  sub <- df[tr, pm$x_vars, drop = FALSE]
  out <- list()
  for (v in pm$x_vars) {
    x <- sub[[v]]
    ok <- x[!is.na(x)]
    if (is.numeric(x) || is.integer(x)) {
      num <- as.numeric(ok)
      mn <- if (length(num)) min(num) else 0
      mx <- if (length(num)) max(num) else 1
      p01 <- if (length(num)) as.numeric(stats::quantile(num, 0.01, names = FALSE)) else mn
      p99 <- if (length(num)) as.numeric(stats::quantile(num, 0.99, names = FALSE)) else mx
      med <- if (length(num)) stats::median(num) else mn
      is_int <- is.integer(x) || (length(num) > 0 && all(abs(num - round(num)) < 1e-8))
      rng <- mx - mn
      step <- if (is_int && rng <= 200) 1 else if (rng > 0) signif(rng / 100, 2) else 1
      if (!is.finite(step) || step <= 0) step <- 1
      out[[v]] <- list(type = "numeric", min = mn, max = mx, p01 = p01, p99 = p99, median = med, is_int = is_int, step = step, n = length(num))
    } else {
      ch <- as.character(ok)
      tb <- sort(table(ch), decreasing = TRUE)
      lvs <- if (is.factor(x)) levels(x) else names(tb)
      cnts <- stats::setNames(integer(length(lvs)), lvs)
      if (length(tb)) cnts[intersect(names(tb), lvs)] <- as.integer(tb[intersect(names(tb), lvs)])
      out[[v]] <- list(type = "categorical", levels = lvs, counts = cnts, mode = if (length(tb)) names(tb)[1] else lvs[1], n = length(ch))
    }
  }
  out
}

# Check adjusted predictor values for out-of-range numeric values or sparse/unseen categorical levels.
wi_check_sparse <- function(row_df, stats, small_n = 30L) {
  flags <- list()
  for (v in names(stats)) {
    if (!(v %in% names(row_df))) next
    st <- stats[[v]]
    val <- row_df[[v]][1]
    if (is.na(val)) next
    if (identical(st$type, "numeric")) {
      nv <- suppressWarnings(as.numeric(val))
      if (!is.finite(nv)) next
      if (nv < st$min || nv > st$max) {
        flags[[length(flags) + 1L]] <- list(variable = v, kind = "out_of_range",
          message = sprintf("%s = %s is outside the Training range [%s, %s].", v, formatC(nv, format = "fg", digits = 4), formatC(st$min, format = "fg", digits = 4), formatC(st$max, format = "fg", digits = 4)))
      } else if (st$p99 > st$p01 && (nv < st$p01 || nv > st$p99)) {
        flags[[length(flags) + 1L]] <- list(variable = v, kind = "extreme",
          message = sprintf("%s = %s is in the extreme tail (outside 1st-99th percentile [%s, %s]) of Training.", v, formatC(nv, format = "fg", digits = 4), formatC(st$p01, format = "fg", digits = 4), formatC(st$p99, format = "fg", digits = 4)))
      }
    } else {
      cv <- as.character(val)
      cnt <- if (cv %in% names(st$counts)) as.integer(st$counts[[cv]]) else 0L
      if (cnt == 0L) {
        flags[[length(flags) + 1L]] <- list(variable = v, kind = "unseen",
          message = sprintf("%s = '%s' has 0 rows in Training (unseen level).", v, cv))
      } else if (cnt < small_n) {
        flags[[length(flags) + 1L]] <- list(variable = v, kind = "sparse",
          message = sprintf("%s = '%s' is sparse in Training (n = %d, below %d).", v, cv, cnt, small_n))
      }
    }
  }
  flags
}

# Predict a single 1-row data.frame using a fitted dtp_pm model.
wi_predict_one <- function(pm, row_df) {
  X <- pm_prep_apply(pm$pp, row_df[, pm$x_vars, drop = FALSE])
  pr <- pm_predict_core(pm$algo, pm$task, pm$fit, X, pm$pp, pm$ylev, pm$event)
  if (identical(pm$task, "binary")) {
    p <- as.numeric(pr[1, pm$event])
    probs <- as.numeric(pr[1, ])
    names(probs) <- colnames(pr)
    return(list(value = p, probs = probs, top_class = colnames(pr)[which.max(probs)], label = sprintf("%.1f%%", 100 * p), unit = "prob"))
  }
  if (identical(pm$task, "multiclass")) {
    probs <- as.numeric(pr[1, ])
    names(probs) <- colnames(pr)
    k <- which.max(probs)
    return(list(value = probs[k], probs = probs, top_class = names(probs)[k], label = sprintf("%s (%.1f%%)", names(probs)[k], 100 * probs[k]), unit = "multiclass"))
  }
  val <- as.numeric(pr[1])
  list(value = val, probs = NULL, top_class = NULL, label = pm_fmt_big(val), unit = "num")
}

# Apply named overrides onto a 1-row baseline data.frame, preserving column types.
wi_apply_overrides <- function(baseline_row, overrides = list()) {
  sim_row <- baseline_row
  if (!length(overrides)) return(sim_row)
  for (v in intersect(names(overrides), names(sim_row))) {
    ov <- overrides[[v]]
    if (is.null(ov) || !length(ov) || is.na(ov[1])) next
    col <- sim_row[[v]]
    if (is.numeric(col) || is.integer(col)) {
      nv <- suppressWarnings(as.numeric(ov[1]))
      if (is.finite(nv)) sim_row[[v]][1] <- if (is.integer(col)) as.integer(round(nv)) else nv
    } else if (is.factor(col)) {
      cv <- as.character(ov[1])
      if (!(cv %in% levels(col))) sim_row[[v]] <- factor(cv, levels = c(levels(col), cv))
      else sim_row[[v]][1] <- factor(cv, levels = levels(col))
    } else if (is.logical(col)) {
      sim_row[[v]][1] <- as.logical(ov[1])
    } else {
      sim_row[[v]][1] <- as.character(ov[1])
    }
  }
  sim_row
}

# Format a delta nicely based on task.
wi_fmt_delta <- function(delta, task) {
  if (!is.finite(delta)) return("n/a")
  if (identical(task, "binary")) sprintf("%+.1f pp", 100 * delta)
  else if (identical(task, "multiclass")) sprintf("%+.1f pp", 100 * delta)
  else sprintf("%+.3g", delta)
}

# Run a What-If simulation across one or more fitted dtp_pm models.
wi_simulate <- function(models, baseline_row, overrides = list(), df = NULL, small_n = 30L) {
  if (inherits(models, "dtp_pm")) {
    nm <- models$name %||% paste0("pred_", models$algo, "_1")
    models <- stats::setNames(list(models), nm)
  }
  if (!length(models)) stop("Fit at least one model in Predictive Modeling Studio first.")
  primary <- models[[1]]
  sim_row <- wi_apply_overrides(baseline_row, overrides)

  # Track which predictors actually changed
  chg_rows <- list()
  for (v in primary$x_vars) {
    b_chr <- as.character(baseline_row[[v]][1])
    s_chr <- as.character(sim_row[[v]][1])
    diff_v <- if (is.numeric(baseline_row[[v]])) abs(as.numeric(baseline_row[[v]][1]) - as.numeric(sim_row[[v]][1])) > 1e-9 else !identical(b_chr, s_chr)
    if (isTRUE(diff_v)) {
      chg_rows[[length(chg_rows) + 1L]] <- data.frame(Variable = v, Baseline = b_chr, Simulated = s_chr, stringsAsFactors = FALSE)
    }
  }
  changed <- if (length(chg_rows)) do.call(rbind, chg_rows) else data.frame(Variable = character(0), Baseline = character(0), Simulated = character(0), stringsAsFactors = FALSE)

  comp_rows <- lapply(names(models), function(nm) {
    m <- models[[nm]]
    pb <- wi_predict_one(m, baseline_row)
    ps <- wi_predict_one(m, sim_row)
    # For multiclass, compute delta on the simulated top class probability vs its baseline probability
    delta <- if (identical(m$task, "multiclass")) {
      as.numeric(ps$probs[[ps$top_class]] - pb$probs[[ps$top_class]])
    } else {
      ps$value - pb$value
    }
    data.frame(
      Model = nm,
      Label = m$label,
      Baseline = pb$value,
      Simulated = ps$value,
      Delta = delta,
      Baseline_Label = pb$label,
      Simulated_Label = ps$label,
      Delta_Label = wi_fmt_delta(delta, m$task),
      n_train = as.integer(m$n[["Training"]]),
      stringsAsFactors = FALSE
    )
  })
  comparison <- do.call(rbind, comp_rows)
  rownames(comparison) <- NULL

  flags <- if (!is.null(df)) wi_check_sparse(sim_row, wi_predictor_stats(primary, df), small_n = small_n) else list()

  out <- list(
    task = primary$task,
    y = primary$y,
    event = primary$event,
    n_train = as.integer(primary$n[["Training"]]),
    baseline_row = baseline_row,
    sim_row = sim_row,
    changed = changed,
    comparison = comparison,
    flags = flags
  )
  class(out) <- "dtp_whatif"
  out
}

print.dtp_whatif <- function(x, ...) {
  cat(sprintf("What-If Simulation for %s (%s, Training n = %d, %d changed predictor%s)
",
              x$y, x$task, x$n_train, nrow(x$changed), if (nrow(x$changed) == 1L) "" else "s"))
  print(x$comparison[, c("Model", "Label", "Baseline_Label", "Simulated_Label", "Delta_Label")], row.names = FALSE)
  invisible(x)
}

# Side-by-side comparison plot across all fitted models (Baseline vs Simulated).
wi_plot_comparison <- function(sim, compact = FALSE) {
  d <- sim$comparison
  if (is.null(d) || !nrow(d)) return(ggplot2::ggplot() + ggplot2::theme_void())
  is_prob <- identical(sim$task, "binary") || identical(sim$task, "multiclass")
  mult <- if (is_prob) 100 else 1
  long <- rbind(
    data.frame(Model = paste0(d$Label, "
(", d$Model, ")"), State = "Baseline", Value = d$Baseline * mult, Lbl = d$Baseline_Label, stringsAsFactors = FALSE),
    data.frame(Model = paste0(d$Label, "
(", d$Model, ")"), State = "Simulated", Value = d$Simulated * mult, Lbl = d$Simulated_Label, stringsAsFactors = FALSE)
  )
  lvls <- rev(unique(long$Model))
  long$Model <- factor(long$Model, levels = lvls)
  long$State <- factor(long$State, levels = c("Baseline", "Simulated"))
  xlab <- if (identical(sim$task, "binary")) sprintf("Predicted probability of %s = %s (%%)", sim$y, sim$event)
          else if (identical(sim$task, "multiclass")) sprintf("Top predicted class probability for %s (%%)", sim$y)
          else sprintf("Predicted %s", sim$y)
  ttl <- if (nrow(sim$changed) == 0L) "Baseline prediction across fitted models (adjust inputs to simulate)"
         else sprintf("What-If comparison: %d input%s changed", nrow(sim$changed), if (nrow(sim$changed) == 1L) "" else "s")
  mx <- max(long$Value, if (is_prob) 100 else 0, na.rm = TRUE)
  mn <- min(0, long$Value, na.rm = TRUE)
  pad <- if (mx > mn) (mx - mn) * 0.16 else 1
  ggplot2::ggplot(long, ggplot2::aes(x = Value, y = Model, fill = State)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.68), width = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = Lbl), position = ggplot2::position_dodge(width = 0.68),
                       hjust = -0.14, size = if (compact) 3.1 else 3.4, color = WI_INK, fontface = "bold") +
    ggplot2::scale_fill_manual(values = c("Baseline" = WI_BASE, "Simulated" = WI_ACCENT)) +
    ggplot2::scale_x_continuous(limits = c(mn, mx + pad), expand = c(0, 0)) +
    ggplot2::labs(title = pm_wrap(ttl, if (compact) 30 else 62), subtitle = pm_wrap(sprintf("Training n = %s \u00b7 Grey = Baseline, Blue = Simulated", fmt_n(sim$n_train)), if (compact) 42 else 76),
                  x = pm_wrap(xlab, if (compact) 32 else 60), y = NULL, fill = NULL) +
    pm_theme(compact) +
    ggplot2::theme(legend.position = "top", panel.grid.major.y = ggplot2::element_blank())
}

# Reproducible R Code lines for AT40 append-only session log.
wi_rcode_lines <- function(model_names, baseline_mode = "typical", row_idx = NULL, overrides = list(), small_n = 30L) {
  m_expr <- sprintf("list(%s)", paste(sprintf("%s = %s", model_names, model_names), collapse = ", "))
  base_line <- if (identical(baseline_mode, "row") && !is.null(row_idx)) {
    sprintf("wi_base <- wi_row_baseline(%s, prep$data, row_idx = %s)", model_names[1], rc_lit(as.integer(row_idx)))
  } else {
    sprintf("wi_base <- wi_typical_baseline(%s, prep$data)", model_names[1])
  }
  c(
    base_line,
    sprintf("wi_overrides <- %s", rc_lit(overrides)),
    sprintf("wi <- wi_simulate(%s, wi_base, overrides = wi_overrides, df = prep$data, small_n = %s)", m_expr, rc_lit(as.integer(small_n))),
    "print(wi)"
  )
}
