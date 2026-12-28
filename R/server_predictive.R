# Decision Tree Pro v2.0: Predictive Modeling Studio server (AT42). All statistics come from R/predictive.R.
# Models use the app's shared partition (sets()): fitted on Training, compared on Validation, reported on Test.
# Every fit and every scoring run is appended to the R Code session log (AT40) as its own numbered object:
# pred_rf_1, pred_xgb_1, pred_tree_1, pred_reg_1, ... and pred_score_1, ... Fitted models are cleared (and their
# log entries dropped) when the data, Y, the event level or the partition changes, so the script always matches.

pm_rcode_lines <- function(algo, prm, cvk) c(
  sprintf("pm <- fit_predictive_model(prep, sets, algo = %s, params = %s, event = event_level, cv_k = %s)", rc_lit(algo), rc_lit(prm), rc_lit(as.integer(cvk))),
  "print(pm)", "pm_eval <- eval_predictive_model(pm, threshold = 0.5)",
  "print(pm_eval)   # Training, Validation and Test side by side",
  "print(utils::head(pm$importance[, c(\"Variable\", \"Scaled\")], 15), row.names = FALSE)   # variable importance (top = 100)")
pm_score_rcode_lines <- function(model_nm, file, thr) c(
  sprintf("new_df <- clean_columns(read_data_file(Sys.getenv(\"DTP_PRED_SCORE_FILE\", %s)))   # put the new file next to this script", rc_lit(file)),
  sprintf("sc <- score_predictive_new_data(%s, new_df, threshold = %s)", model_nm, rc_lit(thr)),
  "print(utils::head(sc[, grep(\"^[.]pred_\", names(sc)), drop = FALSE]))",
  "# utils::write.csv(sc, \"scored.csv\", row.names = FALSE)")
pm_param_words <- function(algo, p, cvk) {
  w <- switch(algo,
    rf = sprintf("%d trees, mtry %s, seed %d", p$num_trees, if (is.null(p$mtry)) "auto" else p$mtry, p$seed),
    xgb = sprintf("%d rounds, depth %d, eta %s, seed %d", p$nrounds, p$max_depth, format(p$eta), p$seed),
    tree = sprintf("cp %s, depth %d, min leaf %d", format(p$cp), p$maxdepth, p$minbucket), "")
  paste0(w, if (cvk > 0) sprintf("%s%d-fold CV", if (nzchar(w)) ", " else "", cvk) else "")
}
pm_html_table <- function(id, df, keys, row_class = NULL) {
  htmltools::tags$div(class = "pm-table-wrap", htmltools::tags$table(class = "table table-sm pm-table", id = id,
    htmltools::tags$thead(htmltools::tags$tr(unname(Map(function(h, k) htmltools::tags$th(class = "gtip", tabindex = "0", "data-gloss" = k, "data-bs-title" = gloss(k), h), names(df), keys)))),
    htmltools::tags$tbody(lapply(seq_len(nrow(df)), function(i) htmltools::tags$tr(class = if (!is.null(row_class)) row_class[i],
      lapply(names(df), function(cn) { v <- df[[cn]][[i]]; htmltools::tags$td(if (inherits(v, "shiny.tag") || inherits(v, "shiny.tag.list")) v else as.character(v)) }))))))
}
PM_COL_KEYS <- c(Set = "partition", n = "n", Events = "pm_events", AUC = "auc", Accuracy = "accuracy", Precision = "pm_precision", Recall = "pm_recall", F1 = "pm_f1",
  "Log-loss" = "logloss", Brier = "pm_brier", "Macro-F1" = "pm_macro_f1", RMSE = "rmse", MAE = "mae", "R-square" = "rsquare", "Adj. R-square" = "pm_adj_r2")
pm_metrics_display <- function(t) {
  out <- t; for (c0 in setdiff(names(t), c("Set", "n", "Events"))) out[[c0]] <- if (c0 %in% c("RMSE", "MAE")) pm_fmt_big(t[[c0]]) else pm_fmt(t[[c0]], 3)
  out$n <- fmt_n(t$n); if (!is.null(t$Events)) out$Events <- fmt_n(t$Events); out
}
# Confusion matrix as a shaded table: correct cells in cobalt, errors in grey, darker = larger share of the actual row.
pm_cm_html <- function(cm, set) {
  rs <- rowSums(cm); lv <- colnames(cm)
  cell <- function(i, j) { v <- cm[i, j]; sh <- if (rs[i] > 0) v / rs[i] else 0; diag <- rownames(cm)[i] == lv[j]
    bg <- if (diag) sprintf("rgba(29, 78, 216, %.2f)", 0.08 + 0.8 * sh) else sprintf("rgba(100, 116, 139, %.2f)", 0.06 + 0.5 * sh)
    htmltools::tags$td(class = paste("pm-cm-cell", if (diag) "pm-cm-ok" else "pm-cm-err"), "data-count" = v, style = paste0("background:", bg, if ((diag && sh > 0.5) || (!diag && sh > 0.75)) ";color:#FFFFFF" else ""),
      htmltools::tags$b(fmt_n(v)), htmltools::tags$span(class = "pm-cm-pct", sprintf("%.0f%% of row", 100 * sh))) }
  htmltools::tags$div(class = "pm-table-wrap", htmltools::tags$table(class = "table pm-cm", id = "pm_cm_table", "data-set" = set,
    htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th(class = "pm-cm-corner", "Actual \u2193 / Predicted \u2192"), lapply(lv, function(l) htmltools::tags$th(l)))),
    htmltools::tags$tbody(lapply(seq_len(nrow(cm)), function(i) htmltools::tags$tr(htmltools::tags$th(rownames(cm)[i], htmltools::tags$span(class = "pm-cm-n", paste0("n = ", fmt_n(rs[i])))), lapply(seq_along(lv), function(j) cell(i, j)))))))
}
pm_qual_auc <- function(a) if (!is.finite(a)) "cannot be judged" else if (a >= 0.8) "well" else if (a >= 0.7) "fairly well" else if (a >= 0.6) "only modestly" else "barely better than chance"
pm_small_sets <- function(n, cut) { n <- n[n > 0]; names(n)[n < cut] }

predictive_server <- function(input, output, session, rv, prep_ok, sets, sn, event_level) {
  pv <- shiny::reactiveValues(models = list(), sel = NULL, err = NULL, score = NULL, score_err = NULL, score_file = NULL)
  res <- shiny::reactiveVal(NULL)
  p_safe <- shiny::reactive(tryCatch(prep_ok(), error = function(e) NULL))
  clear <- function() { pv$models <- list(); pv$sel <- NULL; pv$err <- NULL; pv$score <- NULL; pv$score_err <- NULL; res(NULL) }
  shiny::observeEvent(sets(), { if (!isTRUE(rv$project_loading)) clear() }, ignoreInit = TRUE)
  shiny::observeEvent(event_level(), { if (!isTRUE(rv$project_loading) && length(shiny::isolate(pv$models))) { clear(); rl_drop(rv, RL_PRED_KINDS) } }, ignoreInit = TRUE)

  pm_inputs <- function(algo) {
    nz <- function(v, d) { v <- suppressWarnings(as.numeric(v)); if (length(v) == 1L && is.finite(v)) v else d }
    seed <- as.integer(max(1, round(nz(input$pm_seed, 2026))))
    switch(algo,
      rf = list(num_trees = as.integer(min(3000, max(10, round(nz(input$pm_rf_trees, 500))))),
        mtry = { m <- round(nz(input$pm_rf_mtry, 0)); if (m >= 1) as.integer(m) else NULL },
        min_node_size = { m <- round(nz(input$pm_rf_min_node, 0)); if (m >= 1) as.integer(m) else NULL },
        importance = if (identical(input$pm_rf_imp, "impurity")) "impurity" else "permutation", seed = seed),
      xgb = list(nrounds = as.integer(min(3000, max(1, round(nz(input$pm_xgb_nrounds, 150))))), max_depth = as.integer(min(15, max(1, round(nz(input$pm_xgb_depth, 4))))),
        eta = min(1, max(0.001, nz(input$pm_xgb_eta, 0.1))), subsample = min(1, max(0.1, nz(input$pm_xgb_subsample, 1))), colsample = 1, min_child_weight = 1, seed = seed),
      tree = list(cp = min(1, max(0, nz(input$pm_tree_cp, 0.01))), maxdepth = as.integer(min(30, max(1, round(nz(input$pm_tree_depth, 5))))),
        minbucket = as.integer(max(1, round(nz(input$pm_tree_minbucket, 10))))),
      reg = list())
  }
  # One fit: returns NULL or an error message. Appends the run to the R Code log and keeps the model by its run name.
  fit_algo <- function(algo) {
    p <- prep_ok(); s <- sets(); task <- pm_task(p$data[[p$y]]); prm <- pm_inputs(algo)
    cvk <- if (isTRUE(input$pm_cv)) as.integer(min(10, max(3, round(as.numeric(input$pm_cv_k %||% 5))))) else 0L
    pm <- tryCatch(fit_predictive_model(p, s, algo, prm, event = if (task == "binary") event_level() else NULL, cv_k = cvk),
      error = function(e) structure(list(msg = conditionMessage(e)), class = "pm_err"))
    if (inherits(pm, "pm_err")) return(paste0(pm_algo_label(algo, task), ": ", pm$msg))
    kind <- PM_PREFIX[[algo]]; code <- pm_rcode_lines(algo, prm, cvk)
    lg <- Filter(function(e) e$kind %in% RL_PRED_KINDS, rv$runlog %||% list()); last <- if (length(lg)) lg[[length(lg)]] else NULL
    dup <- !is.null(last) && identical(last$kind, kind) && identical(last$code, code)   # an immediate double click: no new run
    if (!dup) rl_add(rv, kind, "Predictive model", { pw <- pm_param_words(algo, prm, cvk); if (nzchar(pw)) sprintf("%s: %s", pm$label, pw) else pm$label }, code, "pm", sub = paste0("run", (rv$run_seq %||% 0L) + 1L))
    k <- sum(vapply(rv$runlog %||% list(), function(e) identical(e$kind, kind), logical(1)))
    pm$name <- sprintf("%s_%d", kind, max(1L, k)); ms <- pv$models; ms[[pm$name]] <- pm; pv$models <- ms; pv$sel <- pm$name
    NULL
  }
  after_fit <- function(errs) { pv$err <- if (length(errs)) errs else NULL; if (length(pv$models)) res(pv$models) }
  shiny::observeEvent(input$pm_fit, {
    a <- input$pm_algo %||% "rf"; e <- NULL
    shiny::withProgress(message = paste("Fitting", pm_algo_label(a, pm_task(prep_ok()$data[[prep_ok()$y]]))), value = 0.3, { e <- fit_algo(a) })
    after_fit(e)
  })
  shiny::observeEvent(input$pm_fit_all, {
    errs <- character(0)
    shiny::withProgress(message = "Fitting all 4 models", value = 0, {
      for (a in names(PM_ALGOS)) { shiny::incProgress(0.25, detail = PM_ALGOS[[a]]); e <- fit_algo(a); if (!is.null(e)) errs <- c(errs, e) } })
    lb <- build_predictive_leaderboard(pv$models); if (!is.null(lb)) pv$sel <- lb$Model[1]
    after_fit(errs)
  })
  cur <- shiny::reactive({ ms <- pv$models; if (!length(ms)) return(NULL); v <- pv$sel; if (!is.null(v) && v %in% names(ms)) ms[[v]] else ms[[length(ms)]] })
  shiny::observeEvent(input$pm_view, { if (input$pm_view %in% names(pv$models)) pv$sel <- input$pm_view })
  thr <- shiny::reactive({ t <- suppressWarnings(as.numeric(input$pm_threshold)); if (length(t) == 1L && is.finite(t)) t else 0.5 })
  ev <- shiny::reactive({ m <- cur(); shiny::req(m); eval_predictive_model(m, thr()) })
  model_choices <- function(ms) stats::setNames(names(ms), vapply(ms, function(m) sprintf("%s \u00b7 %s", m$name, m$label), ""))

  # ---- header: Y, task and n per set ----
  output$pred_studio <- shiny::renderUI({
    p <- p_safe()
    if (is.null(p)) return(htmltools::tags$div(class = "card gcard studio-card pm-head", "data-gloss" = "tab_predictive", htmltools::tags$div(class = "card-body",
      htmltools::tags$p(class = "headline", "Compare predictive models on the same Training, Validation and Test rows."), htmltools::tags$p(class = "note", "Load a dataset in 1. Data & Setup first."))))
    s <- sets(); n <- vapply(s[PM_SETS], length, integer(1)); task <- pm_task(p$data[[p$y]]); small <- pm_small_sets(n, sn())
    chip <- function(set, key) htmltools::tags$span(class = paste("pm-nchip gtip", if (n[[set]] == 0) "pm-nchip-off" else if (set %in% small) "pm-nchip-small"), id = paste0("pm_n_", tolower(set)),
      tabindex = "0", "data-gloss" = key, "data-bs-title" = gloss(key), htmltools::tags$span(class = "pm-nchip-k", set), htmltools::tags$b(paste0("n = ", fmt_n(n[[set]]))))
    htmltools::tags$div(class = "card gcard studio-card pm-head", "data-gloss" = "tab_predictive",
      htmltools::tags$div(class = "card-body",
        htmltools::tags$div(class = "pm-head-row",
          htmltools::tags$div(class = "pm-head-text", htmltools::tags$h3(class = "pm-h", "Predictive Modeling Studio ", info("tab_predictive")),
            htmltools::tags$p(class = "note pm-ytask", sprintf("Y = %s: %s", p$y, switch(task, binary = sprintf("two classes, event level %s (classification)", event_level() %||% p$levels[[p$y]][2]),
              multiclass = sprintf("%d classes (classification)", nlevels(p$data[[p$y]])), "a number (regression)")), sprintf(" \u00b7 %d predictors", length(p$x_vars)))),
          htmltools::tags$div(class = "pm-nstrip", id = "pm_nstrip", chip("Training", "training"), chip("Validation", "validation"), chip("Test", "test"), info("pm_nstrip"))),
        if (length(small)) htmltools::tags$div(class = "alert alert-warning pm-small-n", id = "pm_small_n", role = "alert", htmltools::tags$strong("Very small group, results unreliable. "),
          sprintf("%s %s fewer than %d rows; treat its metrics as a hint, not a finding.", paste(small, collapse = " and "), if (length(small) == 1L) "has" else "have", sn())),
        if (n[["Validation"]] == 0) htmltools::tags$p(class = "note pm-noval", id = "pm_noval", "No Validation set: models are compared on Test. Add a Validation set on the Partition tab to keep Test as an untouched final check.")))
  })
  output$pm_xgb_note <- shiny::renderUI(if (!pm_has_xgb()) htmltools::tags$p(class = "warn", "The xgboost package is not installed, so XGBoost cannot run here: install.packages(\"xgboost\")."))
  output$pm_reg_note <- shiny::renderUI({ p <- p_safe(); task <- if (is.null(p)) "binary" else pm_task(p$data[[p$y]])
    htmltools::tags$p(class = "note pm-reg-note", info("pm_reg_info"), switch(task, regression = " Linear regression (lm) for a number Y.", multiclass = " Multinomial logistic regression (nnet) for a Y with 3 or more classes.",
      " Logistic regression (glm, binomial) for a two-class Y, with a check for separation and convergence."), " No settings to tune.") })
  output$pm_fit_msg <- shiny::renderUI(if (length(pv$err)) htmltools::tags$div(class = "alert alert-warning pm-err", id = "pm_error", role = "alert", lapply(pv$err, htmltools::tags$p)))
  output$pm_view_ui <- shiny::renderUI({
    ms <- pv$models; if (!length(ms)) return(NULL)
    htmltools::tags$div(class = "pm-view", tinput(shiny::selectInput("pm_view", lab(sprintf("Model to inspect (%d fitted)", length(ms)), "pm_view"), choices = model_choices(ms), selected = pv$sel, width = "100%", selectize = FALSE), "pm_view"))
  })

  # ---- takeaway, metrics, diagnostics ----
  output$pm_takeaway <- shiny::renderUI({
    m <- cur()
    if (is.null(m)) return(htmltools::tags$div(class = "card gcard pm-empty", htmltools::tags$div(class = "card-body", htmltools::tags$p(class = "note", id = "pm_empty",
      "Pick a technique and click Fit model, or Fit all 4 models to compare them on the same rows."))))
    e <- ev(); es <- e$eval_set; t <- e$table; g <- function(set, col) { v <- t[t$Set == set, col]; if (length(v)) v[1] else NA_real_ }
    ne <- fmt_n(m$n[[es]])
    hl <- switch(m$task,
      binary = sprintf("The %s ranks %s = %s %s on %s rows: AUC %s (n = %s).", pm_lc(m$label), m$y, m$event, pm_qual_auc(g(es, "AUC")), es, pm_fmt(g(es, "AUC"), 2), ne),
      multiclass = sprintf("The %s puts %.0f%% of %s rows in the right %s class (Macro-F1 %s, n = %s).", pm_lc(m$label), 100 * g(es, "Accuracy"), es, m$y, pm_fmt(g(es, "Macro-F1"), 2), ne),
      sprintf("The %s explains %.0f%% of the variation in %s on %s rows; a typical error is %s (RMSE, n = %s).", pm_lc(m$label), 100 * max(0, g(es, "R-square")), m$y, es, pm_fmt_big(g(es, "RMSE")), ne))
    gap <- switch(m$task, binary = g("Training", "AUC") - g(es, "AUC"), multiclass = g("Training", "Accuracy") - g(es, "Accuracy"), g("Training", "R-square") - g(es, "R-square"))
    judge_str <- if (es == "Validation" && m$n[["Test"]] > 0) "Validation and Test" else es
    summ <- if (es != "Training" && is.finite(gap) && gap > 0.1) sprintf("Training scores much higher than %s (a gap of %s): the model memorises Training rows, so judge it on %s.", es, pm_fmt(gap, 2), judge_str)
      else if (es != "Training") sprintf("Training and %s agree closely, so the model is not just memorising its Training rows.", es) else "There are no held-out rows, so these scores are optimistic."
    if (es == "Validation" && m$n[["Test"]] > 0) summ <- paste(summ, sprintf("On Test (n = %s): %s %s.", fmt_n(m$n[["Test"]]), e$primary, if (e$primary == "RMSE") pm_fmt_big(g("Test", e$primary)) else pm_fmt(g("Test", e$primary), 3)))
    cvl <- if (!is.null(m$cv)) sprintf("%d-fold cross-validation on Training: %s %s \u00b1 %s (mean \u00b1 SD over folds).", m$cv$k, m$cv$metric, if (m$cv$metric == "RMSE") pm_fmt_big(m$cv$mean) else pm_fmt(m$cv$mean, 3), if (m$cv$metric == "RMSE") pm_fmt_big(m$cv$sd) else pm_fmt(m$cv$sd, 3))
    small <- pm_small_sets(m$n, sn())
    keep <- c("A model finds patterns that predict, not causes: changing a top predictor will not necessarily change the outcome.",
      "Training scores are always flattering; judge a model on Validation or Test rows it never saw.",
      switch(m$task, binary = "AUC is about ranking rows; the threshold decides how many are flagged. Moving it trades precision for recall.",
        multiclass = "Accuracy can hide a small class that is always missed; check Macro-F1 and the confusion matrix.",
        "R-square and RMSE describe the average row; check the residual plot for groups the model keeps missing."),
      "Small differences between models (for example 0.01 AUC) are usually noise; prefer the simpler model when scores are close.")
    htmltools::tags$div(class = "card gcard pm-takeaway", id = "pm_takeaway_card", "data-gloss" = "pm_takeaway",
      htmltools::tags$div(class = "card-header", htmltools::tags$span(class = "card-title-text", sprintf("Takeaway \u00b7 %s", m$name)), info("pm_takeaway"),
        htmltools::tags$span(class = "pm-nbadges", n_badge(m$n[[es]], sn()))),
      htmltools::tags$div(class = "card-body",
        if (length(small)) htmltools::tags$div(class = "alert alert-warning pm-small-n", role = "alert", htmltools::tags$strong("Very small group, results unreliable. "),
          sprintf("%s %s fewer than %d rows.", paste(small, collapse = " and "), if (length(small) == 1L) "has" else "have", sn())),
        htmltools::tags$p(class = "pm-headline", id = "pm_headline", hl),
        htmltools::tags$p(class = "pm-summary", id = "pm_summary", summ, if (!is.null(cvl)) htmltools::tags$span(class = "pm-cv-line", id = "pm_cv_line", " ", cvl)),
        if (length(m$warnings)) htmltools::tags$div(class = "alert alert-secondary pm-warn", id = "pm_warnings", lapply(m$warnings, htmltools::tags$p)),
        htmltools::tags$div(class = "pm-keep", id = "pm_keep", htmltools::tags$div(class = "pm-keep-title", "Keep in mind", info("pm_keep")), htmltools::tags$ul(lapply(keep, htmltools::tags$li)))))
  })
  output$pm_metrics <- shiny::renderUI({
    m <- cur(); if (is.null(m)) return(htmltools::tags$p(class = "note", "Metrics appear after a fit."))
    e <- ev(); t <- e$table; d <- pm_metrics_display(t)
    htmltools::tagList(pm_html_table("pm_metrics_table", d, unname(PM_COL_KEYS[names(d)]), row_class = ifelse(t$Set == e$eval_set, "pm-eval-row", "")),
      htmltools::tags$p(class = "note pm-tnote", sprintf("Highlighted: %s, the set models are judged on.%s", e$eval_set, if (m$task == "binary") sprintf(" Accuracy, precision, recall and F1 use the threshold %.2f.", e$threshold) else "")))
  })
  cw <- function(id) { w <- session$clientData[[paste0("output_", id, "_width")]]; if (is.null(w) || !is.finite(w) || w <= 0) 600 else w }
  output$pm_diag <- shiny::renderUI({
    m <- cur(); if (is.null(m)) return(NULL)
    if (m$task == "regression") return(bslib::layout_columns(col_widths = c(6, 6),
      gcard("Predicted vs actual", "actual_vs_pred", shiny::plotOutput("pm_pva_plot", height = "auto")),
      gcard("Residuals vs predicted", "residuals", shiny::plotOutput("pm_resid_plot", height = "auto"))))
    shown <- PM_SETS[m$n[PM_SETS] > 0]; sel <- shiny::isolate(input$pm_cm_set); if (is.null(sel) || !(sel %in% shown)) sel <- pm_eval_set(m$n)
    setsel <- tinput(shiny::radioButtons("pm_cm_set", lab("Rows", "pm_cm_set"), choices = shown, selected = sel, inline = TRUE), "pm_cm_set")
    if (m$task == "multiclass") return(gcard("Confusion matrix", "confusion", setsel, shiny::uiOutput("pm_cm")))
    tset <- if (m$n[["Validation"]] > 0) "Validation" else "Training"
    bslib::layout_columns(col_widths = c(6, 6),
      gcard("ROC curve", "roc", shiny::plotOutput("pm_roc_plot", height = "auto")),
      gcard("Threshold and confusion matrix", "pm_cm",
        tinput(shiny::sliderInput("pm_threshold", lab(sprintf("Threshold for Prob[%s]", m$event), "threshold"), PM_THR_RANGE[1], PM_THR_RANGE[2], shiny::isolate(thr()), 0.01, width = "100%"), "threshold"),
        htmltools::tags$div(class = "pm-thr-btns", sbtn("pm_thr_f1", sprintf("Best F1 (%s)", tset), "pm_thr_f1"), sbtn("pm_thr_youden", sprintf("Best Youden J (%s)", tset), "pm_thr_youden")),
        setsel, shiny::uiOutput("pm_kpi"), shiny::uiOutput("pm_cm")))
  })
  shiny::observeEvent(input$pm_thr_f1, { m <- cur(); shiny::req(m, m$task == "binary"); b <- pm_best_threshold(m, "f1"); shiny::updateSliderInput(session, "pm_threshold", value = b$threshold) })
  shiny::observeEvent(input$pm_thr_youden, { m <- cur(); shiny::req(m, m$task == "binary"); b <- pm_best_threshold(m, "youden"); shiny::updateSliderInput(session, "pm_threshold", value = b$threshold) })
  cm_set <- shiny::reactive({ m <- cur(); shiny::req(m); s <- input$pm_cm_set; if (!is.null(s) && s %in% names(ev()$cm)) s else pm_eval_set(m$n) })
  output$pm_kpi <- shiny::renderUI({
    m <- cur(); shiny::req(m, m$task == "binary"); s <- cm_set(); mt <- ev()$metrics[[s]]
    k <- function(label, v, key) htmltools::tags$div(class = "pm-kpi-item gtip", tabindex = "0", "data-gloss" = key, "data-bs-title" = gloss(key), htmltools::tags$span(class = "pm-kpi-k", label), htmltools::tags$b(v))
    htmltools::tags$div(class = "pm-kpi", id = "pm_kpi_strip", "data-threshold" = sprintf("%.2f", ev()$threshold),
      k("Flagged", htmltools::tagList(fmt_n(mt$tp + mt$fp), htmltools::tags$small(paste0(" of ", fmt_n(mt$n)))), "threshold"), k("Accuracy", pm_fmt(mt$accuracy, 3), "accuracy"),
      k("Precision", pm_fmt(mt$precision, 3), "pm_precision"), k("Recall", pm_fmt(mt$recall, 3), "pm_recall"), k("F1", pm_fmt(mt$f1, 3), "pm_f1"))
  })
  output$pm_cm <- shiny::renderUI({ m <- cur(); shiny::req(m, m$task != "regression"); s <- cm_set(); cm <- ev()$cm[[s]]; shiny::req(cm)
    htmltools::tagList(pm_cm_html(cm, s), htmltools::tags$p(class = "note", sprintf("%s rows (n = %s)%s.", s, fmt_n(sum(cm)), if (m$task == "binary") sprintf(", threshold %.2f", ev()$threshold) else ""))) })
  plot_h <- function(id, ratio, lo, hi) function() max(lo, min(hi, round(cw(id) * ratio)))
  output$pm_roc_plot <- shiny::renderPlot({ m <- cur(); shiny::req(m, m$task == "binary"); pm_plot_roc(ev(), compact = cw("pm_roc_plot") < 520) }, height = plot_h("pm_roc_plot", 1.02, 320, 520), res = 96)
  output$pm_imp_plot <- shiny::renderPlot({ m <- cur(); shiny::req(m); g <- pm_plot_importance(m, compact = cw("pm_imp_plot") < 520); shiny::validate(shiny::need(!is.null(g), "This model uses no predictor (for example a tree with no split).")); g },
    height = function() { m <- shiny::isolate(cur()); k <- if (is.null(m)) 10 else min(15, max(3, sum(m$importance$Importance > 0))); 120 + 26 * k }, res = 96)
  output$pm_pva_plot <- shiny::renderPlot({ m <- cur(); shiny::req(m, m$task == "regression"); pm_plot_pred_actual(m, compact = cw("pm_pva_plot") < 520) }, height = plot_h("pm_pva_plot", 0.95, 300, 480), res = 96)
  output$pm_resid_plot <- shiny::renderPlot({ m <- cur(); shiny::req(m, m$task == "regression"); pm_plot_residuals(m, compact = cw("pm_resid_plot") < 520) }, height = plot_h("pm_resid_plot", 0.95, 300, 480), res = 96)

  # ---- model comparison ----
  board <- shiny::reactive({ build_predictive_leaderboard(pv$models, thr()) })
  output$pm_board <- shiny::renderUI({
    lb <- board(); if (is.null(lb)) return(htmltools::tags$p(class = "note", id = "pm_board_empty", "Fit models in Train & evaluate (or click Fit all 4 models) to compare them here."))
    prim <- attr(lb, "primary"); rs <- attr(lb, "rank_set"); show <- lb
    for (c0 in names(show)) if (is.numeric(show[[c0]]) && !(c0 %in% c("Rank", "n Training", "n Validation", "n Test", "Seconds"))) show[[c0]] <- if (grepl("RMSE|MAE", c0)) pm_fmt_big(show[[c0]]) else pm_fmt(show[[c0]], 3)
    for (c0 in c("n Training", "n Validation", "n Test")) show[[c0]] <- fmt_n(show[[c0]])
    show$Inspect <- lapply(lb$Model, function(nm) htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-primary pm-inspect gtip", "data-model" = nm, "data-gloss" = "pm_inspect", "data-bs-title" = gloss("pm_inspect"),
      onclick = sprintf("Shiny.setInputValue('pm_inspect', '%s', {priority: 'event'})", nm), "Inspect"))
    keyof <- function(c0) { b <- sub("^(Training|Validation|Test) ", "", c0); if (c0 %in% c("n Training", "n Validation", "n Test")) "n" else if (c0 == "Rank") "pm_board" else if (c0 %in% c("Model", "Method")) "pm_algo" else if (c0 == "Seconds") "pm_board" else if (c0 == "Inspect") "pm_inspect" else unname(PM_COL_KEYS[b] %||% "pm_board") }
    keys <- vapply(names(show), function(c0) { k <- keyof(c0); if (is.na(k)) "pm_board" else k }, "")
    htmltools::tagList(
      htmltools::tags$p(class = "pm-headline", id = "pm_board_headline", sprintf("%s (%s) leads on %s %s: %s, across %d fitted model%s.", lb$Model[1], lb$Method[1], rs, prim,
        if (prim == "RMSE") pm_fmt_big(lb[[paste(rs, prim)]][1]) else pm_fmt(lb[[paste(rs, prim)]][1], 3), nrow(lb), if (nrow(lb) == 1L) "" else "s")),
      pm_html_table("pm_board_table", show, keys, row_class = ifelse(seq_len(nrow(lb)) == 1L, "pm-best", "")),
      htmltools::tags$p(class = "note", sprintf("Ranked on %s %s (%s is better). Every model uses the same rows: n Training %s, Validation %s, Test %s.%s", rs, prim,
        if (attr(lb, "lower_better")) "lower" else "higher", fmt_n(lb[["n Training"]][1]), fmt_n(lb[["n Validation"]][1]), fmt_n(lb[["n Test"]][1]),
        if (rs == "Test") " There is no Validation set, so models are ranked on Test; add a Validation set on the Partition tab to keep Test as an untouched final check." else "")))
  })
  shiny::observeEvent(input$pm_inspect, { nm <- input$pm_inspect; if (nm %in% names(pv$models)) { pv$sel <- nm; shiny::updateSelectInput(session, "pm_view", selected = nm); shiny::updateRadioButtons(session, "pm_section", selected = "train") } })
  output$pm_board_plot <- shiny::renderPlot({ lb <- board(); shiny::validate(shiny::need(!is.null(lb), "Fit models to compare them.")); pm_plot_leaderboard(lb, compact = cw("pm_board_plot") < 520) },
    height = function() { lb <- shiny::isolate(board()); 150 + 46 * (if (is.null(lb)) 3 else nrow(lb)) }, res = 96)
  output$pm_roc_models_ui <- shiny::renderUI({
    lb <- board(); if (is.null(lb)) return(htmltools::tags$p(class = "note", "Appears after a fit."))
    if (attr(lb, "task") != "binary") return(htmltools::tags$p(class = "note", "ROC curves apply to a two-class Y. Use the leaderboard and the chart beside it."))
    shiny::plotOutput("pm_roc_models_plot", height = "auto")
  })
  output$pm_roc_models_plot <- shiny::renderPlot({ lb <- board(); shiny::req(lb); pm_plot_roc_models(pv$models, attr(lb, "rank_set"), compact = cw("pm_roc_models_plot") < 520) },
    height = plot_h("pm_roc_models_plot", 1.02, 300, 480), res = 96)

  # ---- score a new dataset ----
  shiny::observe({ ms <- pv$models; ch <- if (length(ms)) model_choices(ms) else character(0); cur_sel <- shiny::isolate(input$pm_score_model)
    sel <- if (!is.null(cur_sel) && cur_sel %in% names(ms)) cur_sel else if (length(ms)) { lb <- build_predictive_leaderboard(ms); lb$Model[1] } else character(0)
    shiny::updateSelectInput(session, "pm_score_model", choices = ch, selected = sel) })
  new_df <- shiny::reactive({ f <- input$pm_new_file; shiny::req(f)
    tryCatch(clean_columns(read_data_file(f$datapath, f$name)), error = function(e) structure(list(msg = friendly_msg(e)), class = "pm_err")) })
  shiny::observeEvent(input$pm_new_file, { pv$score <- NULL; pv$score_err <- NULL })
  output$pm_score_hint <- shiny::renderUI(if (!length(pv$models)) htmltools::tags$p(class = "note", id = "pm_score_nomodel", "Fit a model in Train & evaluate first; every fitted model can score a file."))
  output$pm_schema <- shiny::renderUI({
    f <- input$pm_new_file; m <- pv$models[[input$pm_score_model %||% ""]]
    if (is.null(f)) return(htmltools::tags$div(class = "card gcard pm-schema", htmltools::tags$div(class = "card-body", htmltools::tags$p(class = "note", "Upload a CSV or Excel file with the same predictor columns as the training data."))))
    d <- new_df()
    body <- if (inherits(d, "pm_err")) htmltools::tags$p(class = "warn", d$msg) else {
      need <- if (!is.null(m)) m$x_vars else character(0); miss <- setdiff(need, names(d)); extra <- setdiff(names(d), c(need, if (!is.null(m)) m$y))
      htmltools::tagList(
        htmltools::tags$p(htmltools::tags$b(f$name), ": ", n_badge(nrow(d), sn()), sprintf(" rows, %d columns.", ncol(d))),
        if (is.null(m)) htmltools::tags$p(class = "note", "Choose a fitted model to check the columns.")
        else if (length(miss)) htmltools::tags$div(class = "alert alert-danger pm-missing", id = "pm_missing", role = "alert", htmltools::tags$strong(sprintf("Missing %d of %d required predictor column%s: ", length(miss), length(need), if (length(need) == 1L) "" else "s")), paste(miss, collapse = ", "),
          htmltools::tags$p("Add them with the same names as in the training data, or choose a model that does not need them."))
        else htmltools::tags$p(class = "pm-ok", id = "pm_schema_ok", sprintf("\u2713 All %d predictor columns of %s are present.", length(need), m$name)),
        if (length(extra)) htmltools::tags$p(class = "note", sprintf("%d extra column%s kept in the output but not used: %s.", length(extra), if (length(extra) == 1L) "" else "s", paste0(paste(utils::head(extra, 8), collapse = ", "), if (length(extra) > 8) ", \u2026" else ""))),
        if (!is.null(m) && m$y %in% names(d)) htmltools::tags$p(class = "note", sprintf("The file also has %s; it is kept so you can compare.", m$y)))
    }
    htmltools::tags$div(class = "card gcard pm-schema", id = "pm_schema_card", "data-gloss" = "pm_schema",
      htmltools::tags$div(class = "card-header", htmltools::tags$span(class = "card-title-text", "Column check"), info("pm_schema")), htmltools::tags$div(class = "card-body", body))
  })
  shiny::observeEvent(input$pm_score_run, {
    pv$score <- NULL; pv$score_err <- NULL
    f <- input$pm_new_file; m <- pv$models[[input$pm_score_model %||% ""]]
    if (is.null(m)) { pv$score_err <- "Fit a model first, then choose it under Model for scoring."; return() }
    if (is.null(f)) { pv$score_err <- "Upload a CSV or Excel file first."; return() }
    d <- new_df(); if (inherits(d, "pm_err")) { pv$score_err <- d$msg; return() }
    t <- if (m$task == "binary") thr() else 0.5
    sc <- tryCatch(score_predictive_new_data(m, d, t), error = function(e) structure(list(msg = conditionMessage(e)), class = "pm_err"))
    if (inherits(sc, "pm_err")) { pv$score_err <- sc$msg; return() }
    pv$score <- sc; pv$score_file <- f$name
    rl_add(rv, "pred_score", "Predictive scoring", sprintf("%s with %s", f$name, m$name), pm_score_rcode_lines(m$name, f$name, if (m$task == "binary") t else 0.5), "sc", sub = paste0("run", (rv$run_seq %||% 0L) + 1L))
  })
  output$pm_scored_head <- shiny::renderUI({
    if (!is.null(pv$score_err)) return(htmltools::tags$div(class = "alert alert-danger pm-score-err", id = "pm_score_error", role = "alert", pv$score_err))
    sc <- pv$score; if (is.null(sc)) return(htmltools::tags$p(class = "note", "Scored rows appear here after you click Score the file."))
    i <- attr(sc, "score_info")
    cls <- if (!is.null(sc$.pred_class)) { tb <- sort(table(sc$.pred_class), decreasing = TRUE); paste(sprintf("%s %s (%.0f%%)", names(tb), fmt_n(as.integer(tb)), 100 * as.integer(tb) / i$n), collapse = ", ") }
    htmltools::tagList(
      htmltools::tags$p(class = "pm-headline", id = "pm_score_summary", sprintf("Scored %s rows of %s with %s (%s).", fmt_n(i$n), pv$score_file, i$model, i$method), " ", n_badge(i$n, sn())),
      if (i$n < sn()) htmltools::tags$div(class = "alert alert-warning", role = "alert", htmltools::tags$strong("Very small group, results unreliable. "), sprintf("Only %s rows were scored.", fmt_n(i$n))),
      if (!is.null(cls)) htmltools::tags$p(class = "note", sprintf("Predicted classes: %s%s.", cls, if (!is.null(i$threshold)) sprintf(" at threshold %.2f", i$threshold) else "")),
      if (length(i$imputed)) htmltools::tags$p(class = "note", sprintf("Missing values filled in: %s.", paste(sprintf("%s %d", names(i$imputed), i$imputed), collapse = ", "))),
      if (length(i$unseen)) htmltools::tags$p(class = "note", sprintf("Levels the model has not seen, mapped to a known level: %s.", paste(sprintf("%s %d", names(i$unseen), i$unseen), collapse = ", "))))
  })
  output$pm_scored_tbl <- DT::renderDT({ sc <- pv$score; shiny::req(sc); pc <- grep("^[.]pred_", names(sc), value = TRUE); d <- utils::head(sc[, c(pc, setdiff(names(sc), pc)), drop = FALSE], 200)
    for (c0 in grep("^[.]pred_(prob|value)", names(d), value = TRUE)) d[[c0]] <- round(d[[c0]], 4)
    dt_opts(d, 8, data_cols = setdiff(names(d), pc)) })
  output$pm_dl_scored <- shiny::downloadHandler(filename = function() paste0(sub("[.][A-Za-z]+$", "", pv$score_file %||% "new"), "_scored.csv"),
    content = function(file) { sc <- pv$score; if (is.null(sc)) sc <- data.frame(note = "Score a file first."); attr(sc, "score_info") <- NULL; utils::write.csv(sc, file, row.names = FALSE) })
  shiny::outputOptions(output, "pm_dl_scored", suspendWhenHidden = FALSE)
  # Phone: html outputs are display:contents, so returning to Train & evaluate after Inspect
  # can leave the client reporting them hidden. Keep these results live so Inspect shows the chosen model.
  for (o in c("pm_takeaway", "pm_metrics", "pm_diag", "pm_view_ui")) shiny::outputOptions(output, o, suspendWhenHidden = FALSE)
  shap <- pm_shap_server(input, output, session, rv, pv, prep_ok)
  list(res = res, shap = shap, snapshot = function() list(models = pv$models, selected = pv$sel, leaderboard = board(), shap_cache = shap$cache(), shap_result = shap$result()), restore = function(x) { pv$models <- dtp_project_unpack_models(x$models); pv$sel <- x$selected; res(if (length(pv$models)) pv$models else NULL); shap$cache(x$shap_cache); shap$result(x$shap_result) }, fit_default = function(algo = "rf") { e <- NULL; shiny::withProgress(message = "Fitting default model", value = 0.3, { e <- fit_algo(algo) }); after_fit(e); e })
}
