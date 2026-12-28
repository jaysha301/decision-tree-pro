# Decision Tree Pro v2.2: AI Summary (AT46) — I/O Psychology Executive Report.
# Automatically collects aggregated summaries from every completed analysis in the session,
# calls ellmer::chat_openai() with an I/O psychology executive prompt, and exports to
# Markdown (.md), standalone HTML (.html), and Microsoft Word (.docx via CRAN zip OOXML).
# R 4.0 syntax compatible (no |> or \(x)); NEVER persists, logs, or exports API keys.

AIS_MODELS <- c(
  "gpt-4.1 (Recommended)" = "gpt-4.1",
  "gpt-4.1-mini (Fast & Economical)" = "gpt-4.1-mini",
  "gpt-4o" = "gpt-4o",
  "Custom model..." = "__custom__"
)

AIS_LENGTHS <- c(
  "1 page — Brief" = "1",
  "2 pages — Standard" = "2",
  "3 pages — Comprehensive" = "3"
)

AIS_SECTION_META <- data.frame(
  id = c("data", "eda", "tree", "hier", "tv", "indirect", "predictive", "causal", "whatif", "othermethods", "autodash"),
  label = c(
    "Data & Setup",
    "Exploratory Data Analysis",
    "Interactive Decision Trees",
    "Hierarchical Regression",
    "Tree-Variables Model (LMG)",
    "Indirect Effects & Mediation",
    "Predictive Modeling Studio",
    "Causal Forest",
    "What-If Simulator",
    "Discovery & Rules",
    "Auto Dashboard"
  ),
  stringsAsFactors = FALSE
)

# ---------- key & model resolution (security-first: never echo, log, or save keys) ----------
ais_resolve_model <- function(model_choice = "gpt-4.1", custom_model = "") {
  mc <- trimws(as.character(model_choice %||% "gpt-4.1"))
  if (identical(mc, "__custom__")) {
    cm <- trimws(as.character(custom_model %||% ""))
    if (nzchar(cm)) return(cm)
    return("gpt-4.1")
  }
  if (!nzchar(mc)) return("gpt-4.1")
  mc
}

ais_resolve_openai_key <- function(ais_key = "", studio_creds = list(), studio_provider = "openai") {
  env_key <- trimws(Sys.getenv("OPENAI_API_KEY", ""))
  if (nzchar(env_key)) {
    return(list(ready = TRUE, source = "env", has_key = TRUE,
                label = "Using server environment key (OPENAI_API_KEY)"))
  }
  k_ais <- trimws(as.character(ais_key %||% ""))
  if (nzchar(k_ais)) {
    return(list(ready = TRUE, source = "ais_session", has_key = TRUE,
                label = "Using session-only OpenAI key (AI Summary, in-memory)"))
  }
  sc <- studio_creds %||% list()
  k_st <- trimws(as.character(sc$api_key %||% ""))
  if (identical(as.character(studio_provider %||% ""), "openai") && nzchar(k_st)) {
    return(list(ready = TRUE, source = "studio_session", has_key = TRUE,
                label = "Reusing session-only OpenAI key from AI Studio (in-memory)"))
  }
  list(ready = FALSE, source = "none", has_key = FALSE,
       label = "No OpenAI API key configured yet")
}

ais_get_active_key <- function(ais_key = "", studio_creds = list(), studio_provider = "openai") {
  st <- ais_resolve_openai_key(ais_key = ais_key, studio_creds = studio_creds, studio_provider = studio_provider)
  if (identical(st$source, "env")) return(NULL)
  if (identical(st$source, "ais_session")) return(trimws(as.character(ais_key %||% "")))
  if (identical(st$source, "studio_session")) return(trimws(as.character((studio_creds %||% list())$api_key %||% "")))
  ""
}

# ---------- automatic session analysis collector (aggregated summaries only; zero raw PII) ----------
ais_make_section <- function(id, label, completed = FALSE, n = NA_integer_, small_n_flag = FALSE,
                             small_n_notes = character(0), lines = character(0)) {
  list(
    id = id,
    label = label,
    completed = isTRUE(completed),
    n = if (is.null(n) || !length(n) || is.na(n[1])) NA_integer_ else as.integer(n[1]),
    small_n_flag = isTRUE(small_n_flag),
    small_n_notes = as.character(small_n_notes),
    lines = as.character(lines)
  )
}

# Formatting helpers: never print "NA" numbers; say "not reported" instead.
ais_num <- function(x, digits = 3) {
  x <- suppressWarnings(as.numeric(x %||% NA_real_))
  if (length(x) != 1L || !is.finite(x)) return("not reported")
  formatC(x, format = "f", digits = digits)
}
ais_pval <- function(x) {
  x <- suppressWarnings(as.numeric(x %||% NA_real_))
  if (length(x) != 1L || !is.finite(x)) return("not reported")
  if (x < 0.001) return("< 0.001")
  formatC(x, format = "f", digits = 3)
}
ais_int <- function(x) {
  x <- suppressWarnings(as.integer(x %||% NA_integer_))
  if (length(x) != 1L || is.na(x)) NA_integer_ else x
}

ais_collect_session <- function(prep = NULL, sets = NULL, tree = NULL, ctx = NULL,
                                tv = NULL, hier = NULL, indirect = NULL,
                                pm_models = NULL, cf_res = NULL, wi_res = NULL, shap_res = NULL,
                                om_rules = NULL, om_si = NULL, om_er = NULL, om_cmp = NULL,
                                autodash = NULL, eda_df = NULL, eda_visited = FALSE,
                                dataset_name = NULL, small_n = 30L) {
  small_n <- as.integer(small_n %||% 30L)
  ds_label <- as.character(dataset_name %||% "Active dataset")
  secs <- list()

  # 1. Data & Setup
  if (!is.null(prep) && !inherits(prep, "prep_error") && is.data.frame(prep$data) && nrow(prep$data) > 0L) {
    df <- prep$data
    n_tot <- nrow(df)
    lines <- c(
      sprintf("Dataset: %s | Total rows n = %d | Columns = %d | Target Y = %s (%s)",
              ds_label, n_tot, ncol(df), prep$y %||% "n/a", prep$tree_type %||% "n/a"),
      sprintf("Active predictors (X): %d (%s%s)", length(prep$x_vars),
              paste(utils::head(prep$x_vars, 12L), collapse = ", "),
              if (length(prep$x_vars) > 12L) sprintf(", +%d more", length(prep$x_vars) - 12L) else "")
    )
    sm_flag <- n_tot < small_n
    sm_notes <- if (sm_flag) sprintf("Total dataset n = %d is below small-group threshold (%d).", n_tot, small_n) else character(0)
    y_col <- df[[prep$y]]
    if (!is.null(y_col)) {
      if (is.factor(y_col) || is.character(y_col)) {
        tb <- table(y_col)
        pcts <- round(100 * as.numeric(tb) / sum(tb), 1)
        lines <- c(lines, paste("Outcome distribution:",
                                paste(sprintf("%s: n=%d (%.1f%%)", names(tb), as.integer(tb), pcts), collapse = ", ")))
        sm_cls <- names(tb)[as.integer(tb) < small_n]
        if (length(sm_cls)) {
          sm_flag <- TRUE
          sm_notes <- c(sm_notes, sprintf("Outcome class(es) with n < %d: %s.", small_n,
                                          paste(sprintf("%s (n=%d)", sm_cls, as.integer(tb[sm_cls])), collapse = ", ")))
        }
      } else if (is.numeric(y_col)) {
        lines <- c(lines, sprintf("Outcome summary: mean = %.3f, SD = %.3f, median = %.3f, range = [%.3f, %.3f]",
                                  mean(y_col, na.rm = TRUE), stats::sd(y_col, na.rm = TRUE),
                                  stats::median(y_col, na.rm = TRUE), min(y_col, na.rm = TRUE), max(y_col, na.rm = TRUE)))
      }
    }
    if (!is.null(sets) && is.list(sets)) {
      s_txt <- paste(vapply(names(sets), function(nm) sprintf("%s n=%d", nm, length(sets[[nm]])), character(1)), collapse = ", ")
      lines <- c(lines, paste("Data partition:", s_txt))
      for (nm in names(sets)) {
        sn_i <- length(sets[[nm]])
        if (sn_i > 0L && sn_i < small_n) {
          sm_flag <- TRUE
          sm_notes <- c(sm_notes, sprintf("%s partition has n = %d (< %d).", nm, sn_i, small_n))
        }
      }
    }
    secs$data <- ais_make_section("data", "Data & Setup", TRUE, n_tot, sm_flag, sm_notes, lines)
  } else {
    secs$data <- ais_make_section("data", "Data & Setup", FALSE)
  }

  # 2. Exploratory Data Analysis
  if (isTRUE(eda_visited) && is.data.frame(eda_df) && nrow(eda_df) > 0L) {
    n_eda <- nrow(eda_df)
    num_cols <- names(eda_df)[vapply(eda_df, is.numeric, logical(1))]
    fac_cols <- names(eda_df)[vapply(eda_df, function(z) is.factor(z) || is.character(z), logical(1))]
    lines <- c(sprintf("Exploratory slice: n = %d rows, %d numeric and %d categorical variables.",
                       n_eda, length(num_cols), length(fac_cols)))
    sm_flag <- n_eda < small_n
    sm_notes <- if (sm_flag) sprintf("Filtered EDA slice n = %d (< %d).", n_eda, small_n) else character(0)
    if (length(num_cols) >= 2L) {
      cm <- tryCatch(stats::cor(eda_df[, num_cols, drop = FALSE], use = "pairwise.complete.obs"), error = function(e) NULL)
      if (!is.null(cm) && nrow(cm) >= 2L) {
        ut <- which(upper.tri(cm), arr.ind = TRUE)
        vals <- cm[ut]
        ok <- !is.na(vals)
        if (any(ok)) {
          ut <- ut[ok, , drop = FALSE]; vals <- vals[ok]
          ord <- order(abs(vals), decreasing = TRUE)
          top_k <- utils::head(ord, 5L)
          pair_txt <- vapply(top_k, function(idx) {
            v1 <- rownames(cm)[ut[idx, 1]]; v2 <- colnames(cm)[ut[idx, 2]]
            n_pair <- sum(stats::complete.cases(eda_df[, c(v1, v2), drop = FALSE]))
            sprintf("%s vs %s: r=%.3f (n=%d)", v1, v2, vals[idx], n_pair)
          }, character(1))
          lines <- c(lines, paste("Strongest numeric correlations:", paste(pair_txt, collapse = "; ")))
        }
      }
    }
    miss_ct <- vapply(eda_df, function(z) sum(is.na(z)), integer(1))
    miss_any <- miss_ct[miss_ct > 0L]
    if (length(miss_any)) {
      top_m <- utils::head(sort(miss_any, decreasing = TRUE), 5L)
      lines <- c(lines, paste("Variables with missing values:",
                              paste(sprintf("%s (%d missing)", names(top_m), as.integer(top_m)), collapse = ", ")))
    } else {
      lines <- c(lines, "Missingness: 0 missing values across active EDA columns.")
    }
    secs$eda <- ais_make_section("eda", "Exploratory Data Analysis", TRUE, n_eda, sm_flag, sm_notes, lines)
  } else {
    secs$eda <- ais_make_section("eda", "Exploratory Data Analysis", FALSE)
  }

  # 3. Interactive Decision Trees
  if (!is.null(tree) && !is.null(ctx) && is.function(n_splits) && n_splits(tree) > 0L) {
    ns <- n_splits(tree)
    lvs <- tryCatch(leaf_ids(tree), error = function(e) character(0))
    n_tr <- length(tree$nodes[["1"]]$rows)
    algo_nm <- tree$algorithm %||% "partition"
    lines <- c(sprintf("Algorithm: %s | Splits = %d | Leaves = %d | Training n = %d", algo_nm, ns, length(lvs), n_tr))
    sm_flag <- n_tr < small_n
    sm_notes <- character(0)
    sp_vars <- character(0)
    for (nid in names(tree$nodes)) {
      sp <- tree$nodes[[nid]]$split
      if (!is.null(sp) && !is.null(sp$var)) sp_vars <- c(sp_vars, sp$var)
    }
    if (length(sp_vars)) {
      tv_sp <- sort(table(sp_vars), decreasing = TRUE)
      lines <- c(lines, paste("Split variables used:",
                              paste(sprintf("%s (%d split%s)", names(tv_sp), as.integer(tv_sp), ifelse(as.integer(tv_sp) == 1L, "", "s")), collapse = ", ")))
    }
    lr <- tryCatch(leaf_report(tree, ctx), error = function(e) NULL)
    if (is.data.frame(lr) && nrow(lr) > 0L) {
      sm_lvs <- sum(lr$n < small_n, na.rm = TRUE)
      if (sm_lvs > 0L) {
        sm_flag <- TRUE
        sm_notes <- c(sm_notes, sprintf("%d of %d tree leaves have n < %d (flagged as small/unreliable; do not headline).", sm_lvs, nrow(lr), small_n))
      }
      ok_lr <- lr[lr$n >= small_n, , drop = FALSE]
      ev_col <- NA_character_
      if (!is.null(ctx$ylev) && length(ctx$ylev)) {
        ei <- if (!is.null(ctx$event_idx) && length(ctx$event_idx) == 1L) ctx$event_idx else length(ctx$ylev)
        ev_col <- paste0("Prob[", ctx$ylev[ei], "]")
        if (!(ev_col %in% names(ok_lr))) {
          pc <- grep("^Prob\\[", names(ok_lr), value = TRUE)
          ev_col <- if (length(pc)) pc[length(pc)] else NA_character_
        }
      }
      if (nrow(ok_lr) > 0L && !is.na(ev_col)) ok_lr$prob <- ok_lr[[ev_col]]
      if (nrow(ok_lr) > 0L) {
        if ("prob" %in% names(ok_lr) && is.numeric(ok_lr$prob)) {
          ord_lr <- order(ok_lr$prob, decreasing = TRUE)
          hi <- ok_lr[ord_lr[1], , drop = FALSE]
          lo <- ok_lr[ord_lr[nrow(ok_lr)], , drop = FALSE]
          lines <- c(lines,
            sprintf("Highest-rate reliable leaf (n>=%d): %s | n=%d | rate=%.1f%%", small_n, hi$Rule[1], hi$n[1], 100 * hi$prob[1]),
            sprintf("Lowest-rate reliable leaf (n>=%d): %s | n=%d | rate=%.1f%%", small_n, lo$Rule[1], lo$n[1], 100 * lo$prob[1]))
        } else if ("Mean" %in% names(ok_lr) && is.numeric(ok_lr$Mean)) {
          ok_lr$mean <- ok_lr$Mean
          ord_lr <- order(ok_lr$mean, decreasing = TRUE)
          hi <- ok_lr[ord_lr[1], , drop = FALSE]
          lo <- ok_lr[ord_lr[nrow(ok_lr)], , drop = FALSE]
          lines <- c(lines,
            sprintf("Highest-mean reliable leaf (n>=%d): %s | n=%d | mean=%.3f", small_n, hi$Rule[1], hi$n[1], hi$mean[1]),
            sprintf("Lowest-mean reliable leaf (n>=%d): %s | n=%d | mean=%.3f", small_n, lo$Rule[1], lo$n[1], lo$mean[1]))
        }
      }
    }
    if (!is.null(sets) && is.list(sets)) {
      for (snm in intersect(c("Training", "Validation", "Test"), names(sets))) {
        ridx <- sets[[snm]]
        if (length(ridx) > 0L) {
          em <- tryCatch(set_metrics(tree, ctx, ridx, event_idx = ctx$event_idx), error = function(e) NULL)
          if (!is.null(em)) {
            if (!is.null(em$AUC) && !is.na(em$AUC)) {
              lines <- c(lines, sprintf("%s metrics (n=%d): AUC=%.3f, Accuracy=%.1f%%, LogLoss=%.3f",
                                        snm, length(ridx), em$AUC, 100 * (em$Accuracy %||% NA_real_), em$LogLoss %||% NA_real_))
            } else if (!is.null(em$RSquare) && !is.na(em$RSquare)) {
              lines <- c(lines, sprintf("%s metrics (n=%d): R2=%.3f, RMSE=%.3f, MAE=%.3f",
                                        snm, length(ridx), em$RSquare, em$RMSE %||% NA_real_, em$MAE %||% NA_real_))
            }
          }
        }
      }
    }
    secs$tree <- ais_make_section("tree", "Interactive Decision Trees", TRUE, n_tr, sm_flag, sm_notes, lines)
  } else {
    secs$tree <- ais_make_section("tree", "Interactive Decision Trees", FALSE)
  }

  # 4. Hierarchical Regression
  if (!is.null(hier) && !inherits(hier, "hier_err") && is.data.frame(hier$steps) && nrow(hier$steps) > 0L) {
    n_h <- as.integer(hier$n %||% hier$steps$N[1] %||% NA_integer_)
    sm_flag <- !is.na(n_h) && n_h < small_n
    sm_notes <- if (sm_flag) sprintf("Hierarchical regression complete-case n = %d (< %d).", n_h, small_n) else character(0)
    lines <- c(sprintf("Model type: %s | Complete-case n = %s | Blocks = %d",
                       hier$kind %||% "n/a", if (is.na(n_h)) "n/a" else as.character(n_h), nrow(hier$steps)))
    for (i in seq_len(nrow(hier$steps))) {
      st <- hier$steps[i, , drop = FALSE]
      v_txt <- if (length(hier$verdicts) >= i) hier$verdicts[i] else ""
      g1 <- function(col) if (col %in% names(st)) suppressWarnings(as.numeric(st[[col]][1])) else NA_real_
      pch <- g1("p (change)")
      if ("R-square" %in% names(st)) {
        lines <- c(lines, sprintf("  Block %d: R2=%s, R2 change=%s, p (change)=%s | %s",
                                  i, ais_num(g1("R-square"), 3), ais_num(g1("R-square change"), 3), ais_pval(pch), v_txt))
      } else if ("McFadden" %in% names(st)) {
        lines <- c(lines, sprintf("  Block %d: McFadden=%s, McFadden change=%s, LR p (change)=%s | %s",
                                  i, ais_num(g1("McFadden"), 3), ais_num(g1("McFadden change"), 3), ais_pval(pch), v_txt))
      } else {
        lines <- c(lines, sprintf("  Block %d: %s", i, v_txt))
      }
    }
    if (length(hier$warnings)) {
      sm_notes <- c(sm_notes, hier$warnings)
      lines <- c(lines, paste("Warnings:", paste(hier$warnings, collapse = "; ")))
    }
    secs$hier <- ais_make_section("hier", "Hierarchical Regression", TRUE, n_h, sm_flag, sm_notes, lines)
  } else {
    secs$hier <- ais_make_section("hier", "Hierarchical Regression", FALSE)
  }

  # 5. Tree-Variables Model (LMG / Relative Importance)
  if (!is.null(tv) && !inherits(tv, "tv_err") && is.list(tv$fit)) {
    n_tv <- as.integer(tv$fit$N %||% NA_integer_)
    sm_flag <- !is.na(n_tv) && n_tv < small_n
    sm_notes <- if (sm_flag) sprintf("Tree-variables model n = %d (< %d).", n_tv, small_n) else character(0)
    fit_parts <- character(0)
    if (!is.null(tv$fit$RSquare)) fit_parts <- c(fit_parts, sprintf("R2=%.3f", tv$fit$RSquare))
    if (!is.null(tv$fit$AdjRSquare)) fit_parts <- c(fit_parts, sprintf("AdjR2=%.3f", tv$fit$AdjRSquare))
    if (!is.null(tv$fit$McFadden)) fit_parts <- c(fit_parts, sprintf("McFadden=%.3f", tv$fit$McFadden))
    if (!is.null(tv$fit$Nagelkerke)) fit_parts <- c(fit_parts, sprintf("Nagelkerke=%.3f", tv$fit$Nagelkerke))
    lines <- c(sprintf("Model: %s | Training n = %s | %s",
                       tv$kind %||% "n/a", if (is.na(n_tv)) "n/a" else as.character(n_tv),
                       paste(fit_parts, collapse = ", ")))
    if (is.data.frame(tv$weights) && nrow(tv$weights) > 0L) {
      ord_w <- order(tv$weights$pct, decreasing = TRUE)
      top_w <- utils::head(tv$weights[ord_w, , drop = FALSE], 6L)
      lines <- c(lines, paste("Relative importance (LMG / dominance):",
                              paste(sprintf("%s=%.1f%%", top_w$Variable, top_w$pct), collapse = ", ")))
    }
    secs$tv <- ais_make_section("tv", "Tree-Variables Model (LMG)", TRUE, n_tv, sm_flag, sm_notes, lines)
  } else {
    secs$tv <- ais_make_section("tv", "Tree-Variables Model (LMG)", FALSE)
  }

  # 6. Indirect Effects & Mediation
  if (!is.null(indirect) && !inherits(indirect, "ie_err") && is.list(indirect)) {
    n_ie <- as.integer(indirect$n_complete %||% NA_integer_)
    sm_flag <- !is.na(n_ie) && n_ie < small_n
    sm_notes <- if (sm_flag) sprintf("Indirect effects complete-case n = %d (< %d).", n_ie, small_n) else character(0)
    labs <- indirect$labels %||% list()
    m_lbl <- labs$m %||% labs$mediators %||% indirect$mediators %||% "n/a"
    lines <- c(sprintf("Method: %s | Complete-case n = %s | X = %s -> M = %s -> Y = %s",
                       indirect$method %||% "n/a",
                       if (is.na(n_ie)) "n/a" else as.character(n_ie),
                       labs$x %||% "n/a",
                       paste(as.character(m_lbl), collapse = ", "),
                       labs$y %||% "n/a"))
    if (is.data.frame(indirect$decomp) && nrow(indirect$decomp) > 0L) {
      for (i in seq_len(min(nrow(indirect$decomp), 8L))) {
        r <- indirect$decomp[i, , drop = FALSE]
        est <- if ("estimate" %in% names(r)) r$estimate[1] else if ("est" %in% names(r)) r$est[1] else NA_real_
        se_i <- if ("se" %in% names(r)) r$se[1] else NA_real_
        p_i <- if ("p" %in% names(r)) r$p[1] else NA_real_
        # decomp$pct is already on the 0-100 percent scale (do not multiply by 100)
        pct_txt <- if ("pct" %in% names(r) && !is.na(r$pct[1])) sprintf(" (%.1f%% of total effect)", r$pct[1]) else ""
        lines <- c(lines, sprintf("  %s: estimate=%s, SE=%s, p=%s%s",
                                  as.character(r$effect[1] %||% r$label[1] %||% "effect"), ais_num(est, 4), ais_num(se_i, 4), ais_pval(p_i), pct_txt))
      }
    }
    if (length(indirect$warnings)) {
      sm_notes <- c(sm_notes, indirect$warnings)
      lines <- c(lines, paste("Warnings:", paste(indirect$warnings, collapse = "; ")))
    }
    secs$indirect <- ais_make_section("indirect", "Indirect Effects & Mediation", TRUE, n_ie, sm_flag, sm_notes, lines)
  } else {
    secs$indirect <- ais_make_section("indirect", "Indirect Effects & Mediation", FALSE)
  }

  # 7. Predictive Modeling Studio
  if (!is.null(pm_models) && is.list(pm_models) && length(pm_models) > 0L) {
    pm_models <- Filter(function(m) is.list(m) && inherits(m, "dtp_pm"), pm_models)
  }
  if (!is.null(pm_models) && is.list(pm_models) && length(pm_models) > 0L) {
    m1 <- pm_models[[1]]
    n_pm <- ais_int(m1$n[["Training"]])
    sm_flag <- !is.na(n_pm) && n_pm < small_n
    sm_notes <- if (sm_flag) sprintf("Predictive Modeling training n = %d (< %d).", n_pm, small_n) else character(0)
    mdl_names <- vapply(seq_along(pm_models), function(i) as.character(pm_models[[i]]$label %||% names(pm_models)[i] %||% "model"), character(1))
    lines <- c(sprintf("Fitted models: %d (%s) | Task: %s | Training n = %s",
                       length(pm_models), paste(mdl_names, collapse = ", "),
                       m1$task %||% "n/a", if (is.na(n_pm)) "not reported" else format(n_pm, big.mark = ",")))
    for (snm in c("Validation", "Test")) {
      sn_i <- ais_int(m1$n[[snm]])
      if (!is.na(sn_i) && sn_i > 0L && sn_i < small_n) {
        sm_flag <- TRUE
        sm_notes <- c(sm_notes, sprintf("%s split has n = %d (< %d).", snm, sn_i, small_n))
      }
    }
    lb <- tryCatch(build_predictive_leaderboard(pm_models), error = function(e) NULL)
    if (is.data.frame(lb) && nrow(lb) > 0L) {
      rank_set <- attr(lb, "rank_set") %||% "Validation"
      lines <- c(lines, sprintf("Leaderboard (ranked on %s):", rank_set))
      skip_c <- c("Rank", "Model", "Method", "Seconds")
      for (i in seq_len(min(nrow(lb), 12L))) {
        r <- lb[i, , drop = FALSE]
        cols <- setdiff(names(lb), skip_c)
        vals <- vapply(cols, function(k) {
          v <- r[[k]][1]
          if (is.numeric(v)) {
            if (!is.finite(v)) return(NA_character_)
            if (startsWith(k, "n ")) sprintf("%s=%s", k, format(as.integer(v), big.mark = ",")) else sprintf("%s=%s", k, ais_num(v, 3))
          } else sprintf("%s=%s", k, as.character(v))
        }, character(1))
        vals <- vals[!is.na(vals)]
        nm_i <- as.character(r$Method[1] %||% r$Model[1])
        lines <- c(lines, paste0("  ", as.character(r$Rank[1] %||% i), ". ", nm_i, ": ", paste(vals, collapse = " | ")))
      }
    }
    if (is.data.frame(m1$importance) && nrow(m1$importance) > 0L && all(c("Variable", "Importance") %in% names(m1$importance))) {
      imp <- m1$importance[order(-m1$importance$Importance), , drop = FALSE]
      imp <- imp[imp$Importance > 0, , drop = FALSE]
      top_imp <- utils::head(imp, 6L)
      if (nrow(top_imp) > 0L) {
        what <- attr(m1$importance, "what")
        use_scaled <- "Scaled" %in% names(top_imp)
        txt <- vapply(seq_len(nrow(top_imp)), function(j) sprintf("%s (%s)", top_imp$Variable[j], ais_num(if (use_scaled) top_imp$Scaled[j] else top_imp$Importance[j], 1)), character(1))
        lines <- c(lines, sprintf("Top predictors for %s%s: %s", mdl_names[1],
                                  if (use_scaled) " (importance, top = 100)" else "",
                                  paste(txt, collapse = ", ")))
        if (!is.null(what) && nzchar(what)) lines[length(lines)] <- paste0(lines[length(lines)], " [", what, "]")
      }
    }
    if (!is.null(shap_res) && is.matrix(shap_res$contributions)) {
      top <- utils::head(pm_shap_importance(shap_res), 6L)
      lines <- c(lines, sprintf("SHAP mean absolute contributions for %s (%s, explained n = %d, background n = %d, scale %s): %s", shap_res$model, shap_res$split, length(shap_res$rows), length(shap_res$background_rows), shap_res$scale, paste(sprintf("%s (%.3f)", names(top), top), collapse = ", ")))
    }
    secs$predictive <- ais_make_section("predictive", "Predictive Modeling Studio", TRUE, n_pm, sm_flag, sm_notes, lines)
  } else {
    secs$predictive <- ais_make_section("predictive", "Predictive Modeling Studio", FALSE)
  }

  # 8. Causal Forest (grf)
  if (!is.null(cf_res) && inherits(cf_res, "dtp_cf")) {
    n_cf <- ais_int(cf_res$n_complete)
    sm_flag <- (!is.na(n_cf) && n_cf < small_n) || length(cf_res$small_flags) > 0L
    sm_notes <- as.character(cf_res$small_flags %||% character(0))
    fmt_eff <- function(v) {
      v <- suppressWarnings(as.numeric(v %||% NA_real_))
      if (length(v) != 1L) return("not reported")
      tryCatch(cf_fmt_eff(v, cf_res$y_type), error = function(e) "not reported")
    }
    is_ov <- identical(cf_res$ate_target, "overlap")
    ate_lbl <- if (is_ov) "Overlap-weighted ATE (ATO)" else "Overall ATE"
    pv <- suppressWarnings(as.numeric(cf_res$p_val %||% NA_real_))
    lines <- c(
      sprintf("Treatment W = %s (%s vs %s) -> Outcome Y = %s | Complete-case n = %s (%s treated, %s control)",
              cf_res$w_col %||% "n/a", cf_res$w_treated %||% "treated", cf_res$w_control %||% "control", cf_res$y_col %||% "n/a",
              if (is.na(n_cf)) "not reported" else format(n_cf, big.mark = ","),
              format(cf_res$n_treated %||% NA, big.mark = ","), format(cf_res$n_control %||% NA, big.mark = ",")),
      sprintf("%s = %s (95%% CI [%s, %s]%s)", ate_lbl,
              fmt_eff(cf_res$ate), fmt_eff(cf_res$ci_lo), fmt_eff(cf_res$ci_hi),
              if (length(pv) == 1L && is.finite(pv)) sprintf(", p %s %s", if (pv < 0.001) "<" else "=", sub("^< ", "", ais_pval(pv))) else "")
    )
    if (!is.null(cf_res$overlap_warning) && nzchar(paste(cf_res$overlap_warning, collapse = " "))) {
      lines <- c(lines, paste("Overlap caveat:", paste(cf_res$overlap_warning, collapse = " ")))
    }
    if (!is.null(cf_res$het_warning) && nzchar(paste(cf_res$het_warning, collapse = " "))) {
      lines <- c(lines, paste("Heterogeneity caveat:", paste(cf_res$het_warning, collapse = " ")))
    }
    imp <- cf_res$importance
    if (is.data.frame(imp) && nrow(imp) > 0L && all(c("Variable", "Importance") %in% names(imp))) {
      top_vi <- utils::head(imp, 5L)
      sc <- if ("Scaled" %in% names(top_vi)) top_vi$Scaled else {
        mx <- max(imp$Importance, 0, na.rm = TRUE); if (mx > 0) 100 * top_vi$Importance / mx else top_vi$Importance
      }
      lines <- c(lines, paste("Top heterogeneity drivers (split importance, top = 100):",
                              paste(sprintf("%s (%.1f)", top_vi$Variable, sc), collapse = ", ")))
    }
    if (is.data.frame(cf_res$subgroups) && nrow(cf_res$subgroups) > 0L) {
      sg <- cf_res$subgroups
      mc_col <- if ("Mean_CATE" %in% names(sg)) "Mean_CATE" else if ("mean_cate" %in% names(sg)) "mean_cate" else NULL
      for (i in seq_len(min(nrow(sg), 4L))) {
        small_g <- isTRUE(sg$n[i] < small_n) || isTRUE(sg$Small_Group[i])
        flag_txt <- if (small_g) " [SMALL GROUP: DO NOT HEADLINE]" else ""
        mc <- if (!is.null(mc_col)) sg[[mc_col]][i] else NA_real_
        lines <- c(lines, sprintf("  Subgroup %s: n=%d (treated=%d, control=%d), mean CATE=%s%s",
                                  sg$Group[i], sg$n[i], sg$n_treated[i], sg$n_control[i],
                                  fmt_eff(mc), flag_txt))
      }
    }
    if (length(sm_notes)) lines <- c(lines, paste("Small-sample warnings:", paste(sm_notes, collapse = "; ")))
    secs$causal <- ais_make_section("causal", "Causal Forest", TRUE, n_cf, sm_flag, sm_notes, lines)
  } else {
    secs$causal <- ais_make_section("causal", "Causal Forest", FALSE)
  }

  # 9. What-If Simulator
  if (!is.null(wi_res) && is.list(wi_res) && (is.data.frame(wi_res$comparison) || !is.null(wi_res$n_train))) {
    n_wi <- ais_int(wi_res$n_train)
    sm_flag <- !is.na(n_wi) && n_wi < small_n
    sm_notes <- if (sm_flag) sprintf("What-If model training n = %d (< %d).", n_wi, small_n) else character(0)
    cmp <- wi_res$comparison
    lines <- sprintf("Outcome Y = %s | Task: %s | Training n = %s", wi_res$y %||% "n/a", wi_res$task %||% "n/a",
                     if (is.na(n_wi)) "not reported" else format(n_wi, big.mark = ","))
    if (is.data.frame(cmp) && nrow(cmp) > 0L) {
      for (i in seq_len(nrow(cmp))) {
        lines <- c(lines, sprintf("  %s%s: baseline %s -> scenario %s (change: %s)",
                                  as.character(cmp$Label[i] %||% cmp$Model[i]),
                                  if (i == 1L) " (active model)" else "",
                                  as.character(cmp$Baseline_Label[i]), as.character(cmp$Simulated_Label[i]),
                                  as.character(cmp$Delta_Label[i])))
      }
    }
    ch <- wi_res$changed
    if (is.data.frame(ch) && nrow(ch) > 0L) {
      lines <- c(lines, paste("Changed inputs:", paste(sprintf("%s: %s -> %s", ch$Variable, ch$Baseline, ch$Simulated), collapse = "; ")))
    } else {
      lines <- c(lines, "Changed inputs: none (baseline scenario).")
    }
    fl <- wi_res$flags
    if (length(fl)) {
      msgs <- vapply(fl, function(f) as.character(f$message %||% paste(f$variable, f$kind)), character(1))
      sm_notes <- c(sm_notes, msgs)
      lines <- c(lines, paste("Extrapolation / sparse-support flags:", paste(msgs, collapse = " ")))
    }
    secs$whatif <- ais_make_section("whatif", "What-If Simulator", TRUE, n_wi, sm_flag, sm_notes, lines)
  } else {
    secs$whatif <- ais_make_section("whatif", "What-If Simulator", FALSE)
  }

  # 10. Discovery & Rules (Other Methods)
  has_om <- !is.null(om_rules) || !is.null(om_si) || !is.null(om_er) || !is.null(om_cmp)
  if (has_om) {
    lines <- character(0)
    n_om <- if (!is.null(prep) && is.data.frame(prep$data)) nrow(prep$data) else NA_integer_
    om_info <- if (!is.null(om_rules)) attr(om_rules, "info") else NULL
    if (!is.null(om_info$N)) n_om <- as.integer(om_info$N)
    sm_flag <- FALSE
    sm_notes <- character(0)
    if (!is.null(om_rules) && is.list(om_rules)) {
      rt <- tryCatch(om_table(om_rules), error = function(e) NULL)
      if (is.data.frame(rt) && nrow(rt) > 0L) {
        lines <- c(lines, sprintf("Rule discovery: %d rules found.", nrow(rt)))
        if ("n" %in% names(rt)) {
          n_sm <- sum(rt$n < small_n, na.rm = TRUE)
          if (n_sm > 0L) {
            sm_flag <- TRUE
            sm_notes <- c(sm_notes, sprintf("%d discovered rule(s) have n < %d.", n_sm, small_n))
          }
          ok_rt <- rt[rt$n >= small_n, , drop = FALSE]
          if (nrow(ok_rt) > 0L) {
            for (i in seq_len(min(nrow(ok_rt), 3L))) {
              lines <- c(lines, sprintf("  Top rule %d: %s (n=%d)", i, as.character(ok_rt[[1]][i]), as.integer(ok_rt$n[i])))
            }
          }
        }
      }
    }
    if (!is.null(om_si)) lines <- c(lines, "Subgroup interaction scan completed.")
    if (!is.null(om_er)) lines <- c(lines, "Error slicing analysis completed.")
    if (!is.null(om_cmp)) lines <- c(lines, "Multi-algorithm tree comparison completed.")
    if (!length(lines)) lines <- "Discovery & Rules analyses completed."
    secs$othermethods <- ais_make_section("othermethods", "Discovery & Rules", TRUE, n_om, sm_flag, sm_notes, lines)
  } else {
    secs$othermethods <- ais_make_section("othermethods", "Discovery & Rules", FALSE)
  }

  # 11. Auto Dashboard (DALEX / modelStudio)
  ad <- autodash
  if (is.list(ad) && is.list(ad$ad) && is.null(ad$n_fit)) ad <- ad$ad   # server wraps the object as list(ad = ..., url = ...)
  if (!is.null(ad) && is.list(ad) && (!is.null(ad$n_fit) || !is.null(ad$y))) {
    ad_n <- ais_int(ad$n_fit %||% ad$N %||% ad$n)
    sm_flag <- !is.na(ad_n) && ad_n < small_n
    sm_notes <- if (sm_flag) sprintf("Auto Dashboard training n = %d (< %d).", ad_n, small_n) else character(0)
    perf <- ad$perf %||% list()
    p_txt <- if (!is.null(perf$auc) && is.finite(perf$auc)) sprintf("Out-of-bag AUC=%s", ais_num(perf$auc, 3))
             else if (!is.null(perf$r2) && is.finite(perf$r2)) sprintf("Out-of-bag R-square=%s", ais_num(perf$r2, 3))
             else "performance metrics computed"
    y_txt <- as.character(ad$y %||% "n/a")
    if (!is.null(ad$class) && nzchar(as.character(ad$class))) y_txt <- sprintf("%s = %s", y_txt, ad$class)
    lines <- c(sprintf("Auto Dashboard (DALEX / modelStudio): target Y = %s | Training rows used n = %s | %s",
                       y_txt, if (is.na(ad_n)) "not reported" else format(ad_n, big.mark = ","), p_txt))
    if (!is.null(ad$top) && length(ad$top) == 1L && !is.na(ad$top)) lines <- c(lines, paste("Most important predictor:", ad$top))
    if (isTRUE(ad$sampled)) lines <- c(lines, sprintf("Note: fitted on a random sample of %s Training rows.", format(ad$n_pool %||% NA, big.mark = ",")))
    secs$autodash <- ais_make_section("autodash", "Auto Dashboard", TRUE, ad_n, sm_flag, sm_notes, lines)
  } else {
    secs$autodash <- ais_make_section("autodash", "Auto Dashboard", FALSE)
  }

  ordered_secs <- secs[AIS_SECTION_META$id]
  comp_ids <- AIS_SECTION_META$id[vapply(ordered_secs, function(s) isTRUE(s$completed), logical(1))]

  structure(list(
    sections = ordered_secs,
    completed_ids = comp_ids,
    dataset_name = ds_label,
    small_n = small_n,
    total_n = if (isTRUE(ordered_secs$data$completed)) ordered_secs$data$n else NA_integer_
  ), class = "ais_session")
}

# Format the auditable aggregated session digest sent to OpenAI
ais_format_digest <- function(sess, include_ids = NULL) {
  if (is.null(sess) || !inherits(sess, "ais_session")) return("No active session data available.")
  ids <- if (is.null(include_ids)) sess$completed_ids else intersect(as.character(include_ids), sess$completed_ids)
  if (!length(ids)) {
    return("No completed sections selected. Check at least one completed analysis section above.")
  }
  unrun <- setdiff(AIS_SECTION_META$id, sess$completed_ids)
  out <- c(
    sprintf("=== DECISION TREE PRO v%s — AGGREGATED SESSION DIGEST ===", if (exists("APP_VERSION", inherits = TRUE)) APP_VERSION else "2.2.2"),
    sprintf("Dataset: %s | Small-group warning threshold: n < %d", sess$dataset_name, sess$small_n),
    sprintf("Completed & included sections (%d): %s", length(ids),
            paste(vapply(ids, function(k) sess$sections[[k]]$label, character(1)), collapse = ", ")),
    if (length(unrun)) sprintf("Unrun sections (DO NOT INVENT RESULTS FOR THESE): %s",
                               paste(vapply(unrun, function(k) sess$sections[[k]]$label, character(1)), collapse = ", ")) else NULL
  )
  for (id in ids) {
    s <- sess$sections[[id]]
    nb <- if (!is.na(s$n)) sprintf(" (n=%d%s)", s$n, if (isTRUE(s$small_n_flag)) ", SMALL-N WARNING" else "") else ""
    out <- c(out, "", sprintf("--- %s%s ---", s$label, nb), s$lines)
  }
  out <- c(out, "", "[Privacy audit: aggregated session metrics and summaries only; zero raw row-level records or PII included.]")
  paste(out, collapse = "\n")
}

# ---------- I/O Psychology Executive System & User Prompts ----------
ais_system_prompt <- function(length_pages = "2", org_context = "", small_n = 30L) {
  lp <- as.character(length_pages %||% "2")
  word_guide <- switch(lp,
    "1" = "Target length: ~1 page (450-650 words). Crisp, high-signal executive brief.",
    "3" = "Target length: ~3 pages (1,400-1,950 words). Comprehensive executive report with rich section-by-section synthesis.",
    "Target length: ~2 pages (900-1,300 words). Balanced standard executive report."
  )
  ctx_note <- trimws(as.character(org_context %||% ""))
  ctx_block <- if (nzchar(ctx_note)) {
    paste0("\nORGANIZATION / AUDIENCE CONTEXT (tailor tone & framing accordingly):\n", ctx_note, "\n")
  } else ""

  paste0(
    "You are a senior Industrial-Organizational (I/O) Psychologist and People Analytics Advisor writing an executive summary for senior leaders.\n\n",
    "PERSPECTIVE & VOICE:\n",
    "- Ground every interpretation and recommendation in established I/O psychology principles—such as Job Demands-Resources (JD-R), ",
    "organizational justice (distributive, procedural, interactional), person-job and person-organization fit, work design and job autonomy, ",
    "motivation and retention theory, turnover contagion / job embeddedness, and measurement validity.\n",
    "- Translate all I/O psychology and statistical concepts into plain, user-friendly executive language. Avoid academic jargon and dense statistical notation.\n",
    "- ", word_guide, "\n",
    ctx_block, "\n",
    "STRICT ANTI-HALLUCINATION & SAMPLE-SIZE RULES:\n",
    "1. Cite ONLY numbers, metrics, variable names, splits, and n counts that appear verbatim in the Session Digest below. NEVER invent metrics, p-values, sample sizes, or dollar estimates.\n",
    "2. Cover ONLY the completed & included sections in the Session Digest. NEVER fabricate or speculate on findings for unrun sections.\n",
    sprintf("3. Always report exact sample sizes (n). NEVER headline or recommend action solely from small subgroups with n < %d; explicitly note them as unreliable/exploratory.\n", as.integer(small_n)),
    "4. Clearly distinguish observational/predictive associations from causal effects (even for Causal Forest, note overlap/unconfoundedness assumptions).\n\n",
    "REQUIRED EXECUTIVE REPORT STRUCTURE (use these exact four Markdown level-2 headings in order):\n",
    "## 1. Executive Summary & Prioritized Recommendations\n",
    "- Start with a 2-3 sentence top-line story for busy executives.\n",
    "- Present 3-5 **Prioritized Recommendations** up front as a numbered list. For each recommendation, clearly state:\n",
    "  * **Issue found** (citing exact metric and n from the digest)\n",
    "  * **I/O psychology principle** (named simply and explained in plain business terms)\n",
    "  * **Practical business impact** (operational/retention/productivity framing; NEVER fabricate dollar amounts)\n\n",
    "## 2. Overall Key Findings\n",
    "- Synthesize converging patterns across the completed analyses, citing exact n and metrics, and never headlining groups with n < ", as.integer(small_n), ".\n\n",
    "## 3. Section-by-Section Findings\n",
    "- Include one level-3 subsection ('### <Section Name>') for EACH completed & included section in the digest (and skip unrun sections completely).\n",
    "- Structure EVERY subsection cleanly as:\n",
    "  * **What (Descriptive):** What the data/model showed (with exact n and numbers).\n",
    "  * **So What (Diagnostic):** What it means through an I/O psychology & organizational lens.\n",
    "  * **Now What (Prescriptive):** Concrete, practical next step for leaders.\n\n",
    "## 4. Keep in mind\n",
    "- Observational/predictive associations vs. causation caveats.\n",
    sprintf("- Small-sample warnings wherever n < %d.\n", as.integer(small_n)),
    "- Data privacy reminder: only aggregated session summaries (no raw row-level PII) were sent to OpenAI.\n",
    "- Verification reminder: always verify narrative figures against the live numbers in Decision Tree Pro before sharing externally."
  )
}

ais_user_prompt <- function(digest_text, included_labels = character(0), org_context = "") {
  paste0(
    "Please write the I/O psychology executive summary report based strictly on the aggregated Decision Tree Pro session digest below.\n",
    if (length(included_labels)) paste0("Included sections to cover: ", paste(included_labels, collapse = ", "), ".\n") else "",
    "\n", digest_text
  )
}

# ---------- OpenAI generation via ellmer::chat_openai() (injectable chat_fn for unit tests) ----------
ais_generate_report <- function(digest_text, included_labels = character(0),
                                model = "gpt-4.1", length_pages = "2",
                                org_context = "", small_n = 30L,
                                api_key = NULL, key_source = "env",
                                chat_fn = NULL) {
  sys_p <- ais_system_prompt(length_pages = length_pages, org_context = org_context, small_n = small_n)
  usr_p <- ais_user_prompt(digest_text = digest_text, included_labels = included_labels, org_context = org_context)
  mdl <- ais_resolve_model(model)

  if (is.function(chat_fn)) {
    md <- chat_fn(system_prompt = sys_p, user_prompt = usr_p, model = mdl)
    return(list(markdown = as.character(md)[1], model = mdl, length_pages = as.character(length_pages),
                system_prompt = sys_p, generated_at = Sys.time()))
  }

  if (!requireNamespace("ellmer", quietly = TRUE)) {
    stop("Install the ellmer package from CRAN (R >= 4.1) to generate AI summaries: install.packages('ellmer').")
  }
  ch <- if (identical(key_source, "env")) {
    ellmer::chat_openai(system_prompt = sys_p, model = mdl, echo = "none")
  } else {
    k <- trimws(as.character(api_key %||% ""))
    if (!nzchar(k)) stop("Enter an OpenAI API key or set OPENAI_API_KEY first.")
    ellmer::chat_openai(system_prompt = sys_p, model = mdl, credentials = function() k, echo = "none")
  }
  md <- ch$chat(usr_p)
  list(markdown = as.character(md)[1], model = mdl, length_pages = as.character(length_pages),
       system_prompt = sys_p, generated_at = Sys.time())
}

# ---------- Markdown -> HTML & standalone executive HTML document ----------
ais_html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x
}

ais_markdown_to_html <- function(md_text) {
  txt <- paste(as.character(md_text %||% ""), collapse = "\n")
  if (!nzchar(trimws(txt))) return("")
  if (requireNamespace("commonmark", quietly = TRUE)) {
    return(commonmark::markdown_html(txt, extensions = TRUE))
  }
  ls <- strsplit(txt, "\r?\n")[[1]]
  out <- vapply(ls, function(l) {
    if (grepl("^###\\s+", l)) paste0("<h3>", ais_html_escape(sub("^###\\s+", "", l)), "</h3>")
    else if (grepl("^##\\s+", l)) paste0("<h2>", ais_html_escape(sub("^##\\s+", "", l)), "</h2>")
    else if (grepl("^#\\s+", l)) paste0("<h1>", ais_html_escape(sub("^#\\s+", "", l)), "</h1>")
    else if (nzchar(trimws(l))) paste0("<p>", ais_html_escape(l), "</p>")
    else ""
  }, character(1))
  paste(out, collapse = "\n")
}

ais_build_html_doc <- function(md_text, title = "Decision Tree Pro — Executive AI Summary", subtitle = "") {
  body_html <- ais_markdown_to_html(md_text)
  paste0(
    "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n",
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n",
    "<title>", ais_html_escape(title), "</title>\n",
    "<style>\n",
    "body{font-family:Inter,-apple-system,Segoe UI,Roboto,Helvetica Neue,Arial,sans-serif;background:#F4F8FD;color:#16243B;margin:0;padding:24px;line-height:1.6;}\n",
    ".doc{max-width:860px;margin:0 auto;background:#FFFFFF;border:1px solid #DCE6F2;border-radius:12px;padding:32px 36px;box-shadow:0 4px 18px rgba(22,36,59,0.06);}\n",
    ".doc-head{border-bottom:2px solid #1D4ED8;padding-bottom:12px;margin-bottom:22px;}\n",
    ".doc-title{margin:0;font-size:1.55rem;color:#16243B;}\n",
    ".doc-sub{margin:6px 0 0;font-size:0.9rem;color:#5B6B82;}\n",
    "h1,h2{color:#1D4ED8;margin-top:24px;margin-bottom:10px;}\n",
    "h2{font-size:1.2rem;border-bottom:1px solid #E6EEF8;padding-bottom:4px;}\n",
    "h3{color:#16243B;font-size:1.05rem;margin-top:16px;margin-bottom:6px;}\n",
    "ul,ol{padding-left:22px;} li{margin-bottom:6px;}\n",
    "strong{color:#0F1E36;} blockquote{border-left:3px solid #1D4ED8;margin:12px 0;padding:6px 14px;background:#F4F8FD;color:#334155;}\n",
    "@media print{body{background:#fff;padding:0;}.doc{border:none;box-shadow:none;padding:0;}}\n",
    "</style>\n</head>\n<body>\n<main class=\"doc\">\n",
    "<header class=\"doc-head\"><h1 class=\"doc-title\">", ais_html_escape(title), "</h1>",
    if (nzchar(trimws(subtitle))) paste0("<p class=\"doc-sub\">", ais_html_escape(subtitle), "</p>") else "",
    "</header>\n", body_html, "\n</main>\n</body>\n</html>\n"
  )
}

# ---------- Pure-R standards-compliant OpenXML Word (.docx) writer (CRAN zip; zero system-lib risk) ----------
ais_xml_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x <- gsub("'", "&apos;", x, fixed = TRUE)
  x
}

ais_inline_runs_xml <- function(text) {
  s <- as.character(text %||% "")
  if (!nzchar(s)) return("<w:r><w:t></w:t></w:r>")
  parts <- character(0)
  pos <- 1L
  n <- nchar(s)
  m <- gregexpr("\\*\\*[^*]+\\*\\*|\\*[^*]+\\*", s, perl = TRUE)[[1]]
  lens <- attr(m, "match.length")
  if (length(m) == 1L && m[1] == -1L) {
    return(sprintf("<w:r><w:t xml:space=\"preserve\">%s</w:t></w:r>", ais_xml_escape(s)))
  }
  for (i in seq_along(m)) {
    st <- m[i]; ln <- lens[i]
    if (st > pos) {
      seg <- substr(s, pos, st - 1L)
      parts <- c(parts, sprintf("<w:r><w:t xml:space=\"preserve\">%s</w:t></w:r>", ais_xml_escape(seg)))
    }
    tok <- substr(s, st, st + ln - 1L)
    if (startsWith(tok, "**") && endsWith(tok, "**")) {
      inner <- substr(tok, 3L, nchar(tok) - 2L)
      parts <- c(parts, sprintf("<w:r><w:rPr><w:b/></w:rPr><w:t xml:space=\"preserve\">%s</w:t></w:r>", ais_xml_escape(inner)))
    } else {
      inner <- substr(tok, 2L, nchar(tok) - 1L)
      parts <- c(parts, sprintf("<w:r><w:rPr><w:i/></w:rPr><w:t xml:space=\"preserve\">%s</w:t></w:r>", ais_xml_escape(inner)))
    }
    pos <- st + ln
  }
  if (pos <= n) {
    seg <- substr(s, pos, n)
    parts <- c(parts, sprintf("<w:r><w:t xml:space=\"preserve\">%s</w:t></w:r>", ais_xml_escape(seg)))
  }
  paste(parts, collapse = "")
}

ais_docx_para <- function(text, style = NULL, bullet = FALSE) {
  ppr <- character(0)
  if (!is.null(style) && nzchar(style)) ppr <- c(ppr, sprintf("<w:pStyle w:val=\"%s\"/>", style))
  if (isTRUE(bullet)) {
    ppr <- c(ppr, "<w:ind w:left=\"360\" w:hanging=\"180\"/>")
    runs <- paste0("<w:r><w:t xml:space=\"preserve\">\u2022 </w:t></w:r>", ais_inline_runs_xml(text))
  } else {
    runs <- ais_inline_runs_xml(text)
  }
  ppr_xml <- if (length(ppr)) paste0("<w:pPr>", paste(ppr, collapse = ""), "</w:pPr>") else ""
  paste0("<w:p>", ppr_xml, runs, "</w:p>")
}

ais_write_docx <- function(md_text, path, title = "Decision Tree Pro — Executive AI Summary", subtitle = "") {
  lines <- strsplit(paste(as.character(md_text %||% ""), collapse = "\n"), "\r?\n")[[1]]
  paras <- c(ais_docx_para(title, style = "Title"))
  if (nzchar(trimws(subtitle))) paras <- c(paras, ais_docx_para(subtitle, style = "Subtitle"))

  for (ln in lines) {
    tr <- trimws(ln)
    if (!nzchar(tr) || grepl("^---+$", tr)) next
    if (grepl("^###\\s+", tr)) {
      paras <- c(paras, ais_docx_para(sub("^###\\s+", "", tr), style = "Heading3"))
    } else if (grepl("^##\\s+", tr)) {
      paras <- c(paras, ais_docx_para(sub("^##\\s+", "", tr), style = "Heading2"))
    } else if (grepl("^#\\s+", tr)) {
      paras <- c(paras, ais_docx_para(sub("^#\\s+", "", tr), style = "Heading1"))
    } else if (grepl("^[-*]\\s+", tr)) {
      paras <- c(paras, ais_docx_para(sub("^[-*]\\s+", "", tr), style = "Normal", bullet = TRUE))
    } else if (grepl("^>\\s*", tr)) {
      paras <- c(paras, ais_docx_para(sub("^>\\s*", "", tr), style = "Subtitle"))
    } else {
      paras <- c(paras, ais_docx_para(tr, style = "Normal"))
    }
  }

  doc_xml <- paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>",
    "<w:document xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:body>", paste(paras, collapse = ""),
    "<w:sectPr><w:pgSz w:w=\"12240\" w:h=\"15840\"/><w:pgMar w:top=\"1080\" w:right=\"1080\" w:bottom=\"1080\" w:left=\"1080\"/></w:sectPr>",
    "</w:body></w:document>"
  )

  styles_xml <- paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>",
    "<w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:style w:type=\"paragraph\" w:default=\"1\" w:styleId=\"Normal\"><w:name w:val=\"Normal\"/>",
    "<w:pPr><w:spacing w:after=\"120\" w:line=\"276\" w:lineRule=\"auto\"/></w:pPr>",
    "<w:rPr><w:rFonts w:ascii=\"Calibri\" w:hAnsi=\"Calibri\"/><w:color w:val=\"16243B\"/><w:sz w:val=\"21\"/></w:rPr></w:style>",
    "<w:style w:type=\"paragraph\" w:styleId=\"Title\"><w:name w:val=\"Title\"/>",
    "<w:pPr><w:spacing w:after=\"80\"/></w:pPr>",
    "<w:rPr><w:rFonts w:ascii=\"Calibri\" w:hAnsi=\"Calibri\"/><w:b/><w:color w:val=\"1D4ED8\"/><w:sz w:val=\"34\"/></w:rPr></w:style>",
    "<w:style w:type=\"paragraph\" w:styleId=\"Subtitle\"><w:name w:val=\"Subtitle\"/>",
    "<w:pPr><w:spacing w:after=\"180\"/></w:pPr>",
    "<w:rPr><w:rFonts w:ascii=\"Calibri\" w:hAnsi=\"Calibri\"/><w:color w:val=\"5B6B82\"/><w:sz w:val=\"19\"/></w:rPr></w:style>",
    "<w:style w:type=\"paragraph\" w:styleId=\"Heading1\"><w:name w:val=\"heading 1\"/>",
    "<w:pPr><w:spacing w:before=\"240\" w:after=\"100\"/></w:pPr>",
    "<w:rPr><w:rFonts w:ascii=\"Calibri\" w:hAnsi=\"Calibri\"/><w:b/><w:color w:val=\"1D4ED8\"/><w:sz w:val=\"28\"/></w:rPr></w:style>",
    "<w:style w:type=\"paragraph\" w:styleId=\"Heading2\"><w:name w:val=\"heading 2\"/>",
    "<w:pPr><w:spacing w:before=\"220\" w:after=\"80\"/></w:pPr>",
    "<w:rPr><w:rFonts w:ascii=\"Calibri\" w:hAnsi=\"Calibri\"/><w:b/><w:color w:val=\"1D4ED8\"/><w:sz w:val=\"24\"/></w:rPr></w:style>",
    "<w:style w:type=\"paragraph\" w:styleId=\"Heading3\"><w:name w:val=\"heading 3\"/>",
    "<w:pPr><w:spacing w:before=\"160\" w:after=\"60\"/></w:pPr>",
    "<w:rPr><w:rFonts w:ascii=\"Calibri\" w:hAnsi=\"Calibri\"/><w:b/><w:color w:val=\"16243B\"/><w:sz w:val=\"22\"/></w:rPr></w:style>",
    "</w:styles>"
  )

  ct_xml <- paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>",
    "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">",
    "<Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>",
    "<Default Extension=\"xml\" ContentType=\"application/xml\"/>",
    "<Override PartName=\"/word/document.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml\"/>",
    "<Override PartName=\"/word/styles.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml\"/>",
    "</Types>"
  )

  rels_xml <- paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>",
    "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">",
    "<Relationship Id=\"rId1\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument\" Target=\"word/document.xml\"/>",
    "</Relationships>"
  )

  doc_rels_xml <- paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>",
    "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">",
    "<Relationship Id=\"rId1\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles\" Target=\"styles.xml\"/>",
    "</Relationships>"
  )

  td <- tempfile("ais_docx_")
  dir.create(file.path(td, "_rels"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(td, "word", "_rels"), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  writeLines(ct_xml, file.path(td, "[Content_Types].xml"), useBytes = TRUE)
  writeLines(rels_xml, file.path(td, "_rels", ".rels"), useBytes = TRUE)
  writeLines(doc_rels_xml, file.path(td, "word", "_rels", "document.xml.rels"), useBytes = TRUE)
  writeLines(doc_xml, file.path(td, "word", "document.xml"), useBytes = TRUE)
  writeLines(styles_xml, file.path(td, "word", "styles.xml"), useBytes = TRUE)

  out_abs <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (file.exists(out_abs)) unlink(out_abs)
  if (requireNamespace("zip", quietly = TRUE)) {
    zip::zipr(out_abs, files = c("[Content_Types].xml", "_rels", "word"), root = td)
  } else {
    owd <- getwd(); on.exit(setwd(owd), add = TRUE); setwd(td)
    utils::zip(out_abs, files = c("[Content_Types].xml", "_rels/.rels", "word/document.xml", "word/styles.xml", "word/_rels/document.xml.rels"), flags = "-q")
  }
  invisible(out_abs)
}

# ---------- Reproducible, key-free R Code snippet for AT40 ----------
ais_rcode_snippet <- function(var_name = "ai_summary_<<N>>", model = "gpt-4.1", length_pages = "2",
                              included_ids = character(0), org_context = "") {
  mdl <- ais_resolve_model(model)
  inc_vec <- if (length(included_ids)) paste0("c(", paste(sprintf("\"%s\"", included_ids), collapse = ", "), ")") else "character(0)"
  oc <- as.character(org_context %||% "")
  if (length(oc) != 1L || is.na(oc)) oc <- ""
  ctx_lit <- rc_lit(if (nzchar(trimws(oc))) oc else "")
  paste(c(
    "# Requires OPENAI_API_KEY in your environment (never hard-code API keys in scripts).",
    "if (!nzchar(Sys.getenv(\"OPENAI_API_KEY\"))) stop(\"Set Sys.setenv(OPENAI_API_KEY = '...') before running.\")",
    "library(ellmer)",
    sprintf("# Included sections: %s", if (length(included_ids)) paste(included_ids, collapse = ", ") else "all completed"),
    sprintf("%s_sys <- ais_system_prompt(length_pages = \"%s\", org_context = %s)", var_name, as.character(length_pages), ctx_lit),
    sprintf("%s_chat <- ellmer::chat_openai(system_prompt = %s_sys, model = \"%s\", echo = \"none\")", var_name, var_name, mdl),
    sprintf("# Pass your aggregated session digest (from %s) to generate the executive report:", inc_vec),
    sprintf("# %s <- %s_chat$chat(session_digest)", var_name, var_name)
  ), collapse = "\n")
}
