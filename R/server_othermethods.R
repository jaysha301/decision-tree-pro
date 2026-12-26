# Decision Tree Pro v1.4: server for the Other methods tab (AT36). All computations come from R/othermethods.R.

othermethods_server <- function(input, output, session, rv, prep_ok, sets, sn, event_level) {
  om <- shiny::reactiveValues(rules = NULL, err = NULL, si = NULL, si_err = NULL, cmp = NULL, cmp_err = NULL, er = NULL, er_g = NULL, er_err = NULL, ex = NULL, ex_err = NULL)
  is_phone <- function(id) { w <- session$clientData[[paste0("output_", id, "_width")]]; is.numeric(w) && length(w) == 1 && w < 600 }

  shiny::observeEvent(list(prep_ok(), sets()), { om$rules <- NULL; om$err <- NULL; om$si <- NULL; om$si_err <- NULL; om$cmp <- NULL; om$cmp_err <- NULL; om$er <- NULL; om$er_g <- NULL; om$er_err <- NULL; om$ex <- NULL; om$ex_err <- NULL
    rv$om_code <- NULL; rv$om_si_code <- NULL; rv$om_cmp_code <- NULL; rv$om_er_code <- NULL; rv$om_ex_code <- NULL })
  shiny::observeEvent(sn(), { shiny::updateNumericInput(session, "om_min_n", value = sn()) })
  output$om_focus_ui <- shiny::renderUI({
    p <- prep_ok(); if (!identical(p$tree_type, "classification")) return(htmltools::tags$p(class = "note", id = "om_numeric_note", sprintf("Numeric Y (%s): groups are ranked by how far their mean is from the overall mean.", p$y)))
    lv <- levels(factor(p$data[[p$y]])); ev <- event_level(); if (is.null(ev) || !ev %in% lv) ev <- lv[length(lv)]
    tinput(shiny::selectInput("om_focus", lab("Focus class", "om_focus"), choices = lv, selected = ev, width = "100%"), "om_focus")
  })
  output$om_n_label <- shiny::renderUI({ tr <- sets()$Training; htmltools::tagList(htmltools::tags$span(class = "nlab", sprintf("Uses the %s Training rows of %s (Test rows are never used)", fmt_n(length(tr)), fmt_n(nrow(prep_ok()$data)))), if (length(tr) < sn()) small_badge(sn())) })

  # ---- (a) rule mining ----
  shiny::observeEvent(input$om_run, {
    om$err <- NULL; p <- prep_ok(); s <- sets()
    min_n <- suppressWarnings(as.integer(input$om_min_n)); if (!length(min_n) || is.na(min_n)) min_n <- sn(); min_n <- max(5L, min_n)
    max_len <- as.integer(input$om_max_len %||% 2L); focus <- if (identical(p$tree_type, "classification")) (input$om_focus %||% event_level()) else NULL
    res <- tryCatch(shiny::withProgress(message = "Searching for groups", value = 0.2, {
      shiny::incProgress(0.3, detail = "Combining conditions and testing each group")
      om_rules(p$data, p$y, p$x_vars, rows = s$Training, focus = focus, min_n = min_n, max_len = max_len, small_n = sn())
    }), error = function(e) e)
    if (inherits(res, "error")) { om$rules <- NULL; om$err <- friendly_msg(res); return() }
    om$rules <- res
    rv$om_code <- list(focus = attr(res, "info")$focus, min_n = min_n, max_len = max_len, small_n = sn(), sort = input$om_sort %||% "lift_high", top = as.integer(input$om_top %||% 8L))
    rl_add(rv, "other", "Other methods", "rule mining", rc_om_lines(rv$om_code), "om", sub = "rules")
  })
  sorted <- shiny::reactive({ r <- om$rules; shiny::req(r); by <- input$om_sort %||% "lift_high"
    om_sort(r, by = sub("_(high|low)$", "", by), direction = if (grepl("_low$", by)) "low" else "high") })
  chart_sorted <- shiny::reactive({ r <- om$rules; shiny::req(r); by <- input$om_sort %||% "lift_high"
    om_sort(r, by = sub("_(high|low)$", "", by), direction = if (grepl("_low$", by)) "low" else "high", small_last = FALSE) })
  shiny::observeEvent(list(input$om_sort, input$om_top), { if (!is.null(rv$om_code)) { cd <- rv$om_code; cd$sort <- input$om_sort; cd$top <- as.integer(input$om_top %||% 8L); rv$om_code <- cd; rl_update_last(rv, "other", "rules", rc_om_lines(cd)) } })
  output$om_status <- shiny::renderUI({
    miss <- om_note_missing()
    htmltools::tagList(if (!is.null(om$err)) htmltools::tags$p(class = "explore-missing", id = "om_error", om$err),
                       if (length(miss)) htmltools::tags$p(class = "note", id = "om_missing", paste(miss, collapse = " ")))
  })
  output$om_head <- shiny::renderUI({
    if (is.null(om$rules)) return(htmltools::tags$div(class = "ad-empty", id = "om_empty", htmltools::tags$h5(class = "explore-title", "Set the group size, then press Find groups"),
      htmltools::tags$p(class = "note", "The search tries every combination of up to 1, 2 or 3 conditions (a category level, or a low / middle / high range of a number) and ranks the groups by how far their outcome is from the baseline. Unlike tree nodes, groups can overlap.")))
    d <- sorted(); htmltools::tagList(htmltools::tags$h5(class = "explore-title", id = "om_title", om_title(d)), htmltools::tags$div(class = "explore-note", id = "om_note", lapply(om_note(d), htmltools::tags$p)))
  })
  top_k <- shiny::reactive(max(3L, min(15L, as.integer(input$om_top %||% 8L))))
  output$om_anatomy <- shiny::renderPlot({ d <- chart_sorted(); om_anatomy(d, top = top_k(), phone = is_phone("om_anatomy"), show_title = FALSE) }, res = 96,
    height = function() { if (is.null(om$rules)) 10 else { k <- min(top_k(), nrow(om$rules)); (if (is_phone("om_anatomy")) 220 else 230) + k * (if (is_phone("om_anatomy")) 30 else 40) } })
  output$om_upset <- shiny::renderPlot({ d <- chart_sorted(); shiny::validate(shiny::need(om_has_upset(), "The overlap view needs the ComplexUpset package: install.packages(\"ComplexUpset\").")); om_upset(d, top = top_k(), phone = is_phone("om_upset")) },
    res = 96, height = function() if (is.null(om$rules)) 10 else if (is_phone("om_upset")) 460 else 520)
  output$om_table <- DT::renderDT({
    d <- sorted(); tb <- om_table(d)
    om_grey_small(DT::datatable(tb, rownames = FALSE, selection = "single", class = "compact stripe", options = list(pageLength = 10, scrollX = TRUE, dom = "tip", order = list())))
  })
  output$om_detail <- shiny::renderUI({
    i <- input$om_table_rows_selected; if (!length(i) || is.null(om$rules)) return(htmltools::tags$p(class = "note", "Tap a row of the table to see that group."))
    d <- sorted(); info <- attr(d, "info"); r <- d[i, ]
    htmltools::tags$div(class = "explore-note", id = "om_detail_box",
      htmltools::tags$p(htmltools::tags$b(r$rule)),
      htmltools::tags$p(n_badge(r$n, sn()), sprintf(" rows (%.1f%% of %s Training rows). ", 100 * r$share, fmt_n(info$N)),
        if (info$numeric) sprintf("Mean %s = %s against %s overall (difference %+.3g).", info$y, om_fmt(r$value), om_fmt(info$base), r$diff)
        else sprintf("%.1f%% are %s = %s against %.1f%% overall (lift %.2f).", 100 * r$value, info$y, info$focus, 100 * info$base, r$lift),
        sprintf(" Adjusted p = %s.", format(signif(r$p_adj, 2))), if (r$small) htmltools::tags$span(class = "coef-note", " Small group: not a finding.")))
  })
  output$dl_om_png <- shiny::downloadHandler(filename = "decision_tree_pro_rule_anatomy.png", content = function(file) {
    d <- shiny::isolate(chart_sorted()); k <- min(shiny::isolate(top_k()), nrow(d)); grDevices::png(file, width = 1800, height = 520 + 90 * k, res = 200); print(om_anatomy(d, top = k)); grDevices::dev.off() })
  output$dl_om_csv <- shiny::downloadHandler(filename = "decision_tree_pro_rules.csv", content = function(file) utils::write.csv(om_table(shiny::isolate(sorted())), file, row.names = FALSE))

  # ---- (b) SIRUS-style rules ----
  shiny::observeEvent(input$om_si_run, {
    om$si_err <- NULL; p <- prep_ok(); s <- sets()
    min_n <- suppressWarnings(as.integer(input$om_min_n)); if (!length(min_n) || is.na(min_n)) min_n <- sn(); min_n <- max(5L, min_n)
    trees <- max(100L, min(1000L, as.integer(input$om_si_trees %||% 300L))); p0 <- as.numeric(input$om_si_p0 %||% 0.04); seed <- max(1L, as.integer(input$om_si_seed %||% 1L))
    focus <- if (identical(p$tree_type, "classification")) (input$om_focus %||% event_level()) else NULL
    res <- tryCatch(shiny::withProgress(message = "Reading stable rules from the forest", value = 0.3,
      om_sirus(p$data, p$y, p$x_vars, rows = s$Training, focus = focus, trees = trees, p0 = p0, min_n = min_n, small_n = sn(), seed = seed)), error = function(e) e)
    if (inherits(res, "error")) { om$si <- NULL; om$si_err <- friendly_msg(res); return() }
    om$si <- res; rv$om_si_code <- list(focus = attr(res, "info")$focus, trees = trees, p0 = p0, min_n = min_n, seed = seed, small_n = sn())
    rl_add(rv, "other", "Other methods", "SIRUS-style stable rules", rc_si_lines(rv$om_si_code), "si", sub = "sirus")
  })
  output$om_si_head <- shiny::renderUI({
    if (!is.null(om$si_err)) return(htmltools::tags$p(class = "explore-missing", id = "om_si_error", om$si_err))
    if (is.null(om$si)) return(htmltools::tags$p(class = "note", id = "om_si_empty", "Press Find stable rules. Many small trees are grown on resampled Training rows; splits that keep coming back become short rules you can trust more than one tree's splits."))
    htmltools::tags$div(class = "explore-note", id = "om_si_note", htmltools::tags$p(om_sirus_note(om$si)))
  })
  output$om_si_table <- DT::renderDT({ s <- om$si; shiny::req(s); om_grey_small(DT::datatable(om_sirus_table(s), rownames = FALSE, selection = "none", class = "compact stripe", options = list(pageLength = 12, scrollX = TRUE, dom = "tip", order = list()))) })

  # ---- (b2) rules against a single tree ----
  shiny::observeEvent(input$om_cmp_run, {
    om$cmp_err <- NULL; p <- prep_ok(); s <- sets()
    min_n <- suppressWarnings(as.integer(input$om_min_n)); if (!length(min_n) || is.na(min_n)) min_n <- sn(); min_n <- max(5L, min_n)
    trees <- max(100L, min(1000L, as.integer(input$om_si_trees %||% 300L))); p0 <- as.numeric(input$om_si_p0 %||% 0.04); seed <- max(1L, as.integer(input$om_si_seed %||% 1L))
    focus <- if (identical(p$tree_type, "classification")) (input$om_focus %||% event_level()) else NULL
    res <- tryCatch(shiny::withProgress(message = "Cross-validating the rules and the tree", value = 0.3,
      om_compare(p$data, p$y, p$x_vars, rows = s$Training, focus = focus, folds = 5L, trees = min(trees, 200L), p0 = p0, min_n = min_n, seed = seed)), error = function(e) e)
    if (inherits(res, "error")) { om$cmp <- NULL; om$cmp_err <- friendly_msg(res); return() }
    om$cmp <- res; rv$om_cmp_code <- list(focus = attr(res, "info")$focus, trees = min(trees, 200L), p0 = p0, min_n = min_n, seed = seed)
    rl_add(rv, "other", "Other methods", "rules vs a tree", rc_cmp_lines(rv$om_cmp_code), "cmp", sub = "compare")
  })
  output$om_cmp_head <- shiny::renderUI({
    if (!is.null(om$cmp_err)) return(htmltools::tags$p(class = "explore-missing", id = "om_cmp_error", om$cmp_err))
    if (is.null(om$cmp)) return(NULL)
    htmltools::tags$div(class = "explore-note", id = "om_cmp_note", htmltools::tags$p(om_compare_note(om$cmp)))
  })
  output$om_cmp_table <- DT::renderDT({ s <- om$cmp; shiny::req(s); DT::datatable(om_compare_table(s), rownames = FALSE, selection = "none", class = "compact stripe", options = list(dom = "t", scrollX = TRUE, ordering = FALSE)) })

  # ---- (c) model error slicing ----
  output$om_er_thr_ui <- shiny::renderUI({
    p <- prep_ok()
    if (identical(p$tree_type, "classification")) tinput(shiny::selectInput("om_er_thr", lab("Confident miss when the probability is", "om_er_thr"), c("under 10% or over 90%" = 0.1, "under 20% or over 80%" = 0.2, "under 30% or over 70%" = 0.3), selected = 0.2, width = "100%"), "om_er_thr")
    else tinput(shiny::selectInput("om_er_thr", lab("Large miss = the largest residuals, top", "om_er_thr"), c("5%" = 0.05, "10%" = 0.1, "20%" = 0.2), selected = 0.1, width = "100%"), "om_er_thr")
  })
  shiny::observeEvent(input$om_er_run, {
    om$er_err <- NULL; om$ex <- NULL; p <- prep_ok(); s <- sets()
    folds <- as.integer(input$om_er_folds %||% 5L); trees <- max(50L, min(1000L, as.integer(input$om_er_trees %||% 200L))); seed <- max(1L, as.integer(input$om_er_seed %||% 1L))
    thr <- as.numeric(input$om_er_thr %||% (if (identical(p$tree_type, "classification")) 0.2 else 0.1)); if (!length(thr) || is.na(thr)) thr <- 0.2
    min_n <- suppressWarnings(as.integer(input$om_min_n)); if (!length(min_n) || is.na(min_n)) min_n <- sn(); min_n <- max(5L, min_n)
    focus <- if (identical(p$tree_type, "classification")) (input$om_focus %||% event_level()) else NULL
    res <- tryCatch(shiny::withProgress(message = "Cross-validating a random forest", value = 0.2, {
      e <- om_errors(p$data, p$y, p$x_vars, rows = s$Training, focus = focus, folds = folds, trees = trees, seed = seed, lo = thr, hi = 1 - thr, big = thr)
      shiny::incProgress(0.5, detail = "Searching for groups where the misses concentrate")
      g <- tryCatch(om_error_groups(p$data, e, min_n = min_n, max_len = 2L, small_n = sn()), error = function(z) z)
      list(e = e, g = g)
    }), error = function(e) e)
    if (inherits(res, "error")) { om$er <- NULL; om$er_g <- NULL; om$er_err <- friendly_msg(res); return() }
    om$er <- res$e; om$er_g <- res$g
    rv$om_er_code <- list(focus = attr(res$e, "info")$focus, folds = folds, trees = trees, seed = seed, thr = thr, min_n = min_n, small_n = sn())
    rl_add(rv, "other", "Other methods", "model error slicing", rc_er_lines(rv$om_er_code), "er", sub = "errors")
  })
  output$om_er_head <- shiny::renderUI({
    if (!is.null(om$er_err)) return(htmltools::tags$p(class = "explore-missing", id = "om_er_error", om$er_err))
    if (is.null(om$er)) return(htmltools::tags$p(class = "note", id = "om_er_empty", "Press Find model errors. A random forest is cross-validated on the Training rows, so each row is predicted by a forest that never saw it; rows the model got confidently wrong are highlighted, and the rule search then looks for groups where the misses concentrate."))
    htmltools::tagList(htmltools::tags$h5(class = "explore-title", id = "om_er_title", om_err_title(om$er)), htmltools::tags$div(class = "explore-note", id = "om_er_note", lapply(om_err_note(om$er), htmltools::tags$p)))
  })
  output$om_exc <- shiny::renderPlot({ e <- om$er; shiny::req(e); om_exception_plot(e, phone = is_phone("om_exc"), show_title = FALSE) }, res = 96,
    height = function() if (is.null(om$er)) 10 else if (is_phone("om_exc")) 340 else 420)
  output$om_er_rows_head <- shiny::renderUI({ e <- om$er; if (is.null(e)) return(NULL); htmltools::tags$h6(class = "explore-sub", id = "om_er_rows_title", sprintf("The %d rows the model gets most wrong (of %s misses)", min(20L, sum(e$miss)), fmt_n(sum(e$miss)))) })
  output$om_er_rows <- DT::renderDT({ e <- om$er; shiny::req(e); DT::datatable(om_err_table(e, prep_ok()$data), rownames = FALSE, selection = "none", class = "compact stripe", options = list(pageLength = 5, scrollX = TRUE, dom = "tip", order = list())) })
  output$om_er_groups_head <- shiny::renderUI({
    g <- om$er_g; if (is.null(om$er)) return(NULL)
    if (inherits(g, "error")) return(htmltools::tags$p(class = "note", id = "om_er_groups_none", friendly_msg(g)))
    htmltools::tagList(htmltools::tags$h6(class = "explore-sub", id = "om_er_groups_title", om_error_groups_title(g)), htmltools::tags$p(class = "note", om_note(g)[3]))
  })
  output$om_er_groups <- DT::renderDT({ g <- om$er_g; shiny::req(g, !inherits(g, "error")); om_grey_small(DT::datatable(om_table(g), rownames = FALSE, selection = "none", class = "compact stripe", options = list(pageLength = 5, scrollX = TRUE, dom = "tip", order = list()))) })
  output$dl_om_er_csv <- shiny::downloadHandler(filename = "decision_tree_pro_model_errors.csv", content = function(file) { e <- shiny::isolate(om$er); shiny::req(e); utils::write.csv(e, file, row.names = FALSE) })

  shiny::observeEvent(input$om_ex_run, {
    om$ex_err <- NULL; p <- prep_ok(); e <- om$er
    if (is.null(e)) { om$ex_err <- "Press Find model errors first: the explanation uses the same rows and forest settings."; return() }
    i <- attr(e, "info")
    res <- tryCatch(shiny::withProgress(message = "Explaining the forest", value = 0.2, detail = "Permutation importance and SHAP values on a sample",
      om_explain(p$data, e, trees = i$trees, seed = i$seed)), error = function(z) z)
    if (inherits(res, "error")) { om$ex <- NULL; om$ex_err <- friendly_msg(res); return() }
    om$ex <- res; rv$om_ex_code <- list(n_shap = OM_SHAP_CAP, n_bg = OM_SHAP_BG)
    rl_add(rv, "other", "Other methods", "explain the forest", rc_ex_lines(), "ex", sub = "explain")
  })
  output$om_ex_head <- shiny::renderUI({
    miss <- c(if (!om_has_dalex()) "Permutation importance needs the DALEX package: install.packages(\"DALEX\").", if (!om_has_shap()) "SHAP values need the shapviz, kernelshap and xgboost packages (shapviz loads xgboost): install.packages(c(\"shapviz\", \"kernelshap\", \"xgboost\")).")
    htmltools::tagList(if (!is.null(om$ex_err)) htmltools::tags$p(class = "explore-missing", id = "om_ex_error", om$ex_err), if (length(miss)) htmltools::tags$p(class = "note", id = "om_ex_missing", paste(miss, collapse = " ")),
      if (!is.null(om$ex)) htmltools::tags$p(class = "note", id = "om_ex_note", sprintf("n = %s Training rows for the forest and permutation importance; SHAP for a random sample of n = %d rows (seed %d).", fmt_n(om$ex$info$N), om$ex$n_shap, om$ex$info$seed)))
  })
  output$om_dalex <- shiny::renderPlot({ x <- om$ex; shiny::req(x, x$dalex); om_dalex_plot(x, phone = is_phone("om_dalex")) }, res = 96, height = function() if (is.null(om$ex) || is.null(om$ex$dalex)) 10 else if (is_phone("om_dalex")) 320 else 380)
  output$om_shap <- shiny::renderPlot({ x <- om$ex; shiny::req(x, x$sv); om_shap_plot(x, phone = is_phone("om_shap")) }, res = 96, height = function() if (is.null(om$ex) || is.null(om$ex$sv)) 10 else if (is_phone("om_shap")) 420 else 420)
  invisible(list(rules = shiny::reactive(om$rules), si = shiny::reactive(om$si), er = shiny::reactive(om$er), cmp = shiny::reactive(om$cmp)))
}
