# Decision Tree Pro v2.1: Causal Forest server (AT44).
# Uses grf::causal_forest() on complete cases and appends every run to the R Code log (cf_1, cf_2, ...).

causal_forest_server <- function(input, output, session, rv, prep_ok, sn) {
  cv <- shiny::reactiveValues(res = NULL, err = NULL)
  res <- shiny::reactiveVal(NULL)
  p_safe <- shiny::reactive(tryCatch(prep_ok(), error = function(e) NULL))

  # Clear when a new dataset is loaded
  shiny::observeEvent(rv$raw, { cv$res <- NULL; cv$err <- NULL; res(NULL) }, ignoreInit = TRUE)

  # Keep W, Y, and X choices in sync with active dataset
  shiny::observe({
    p <- p_safe(); if (is.null(p)) return()
    df <- p$data
    w_cands <- cf_binary_candidates(df)
    y_cands <- cf_outcome_candidates(df)
    cur_y <- shiny::isolate(input$cf_y)
    sel_y <- if (!is.null(cur_y) && cur_y %in% y_cands) cur_y else if (p$y %in% y_cands) p$y else if (length(y_cands)) y_cands[1] else ""
    w_no_y <- setdiff(w_cands, sel_y)
    cur_w <- shiny::isolate(input$cf_w)
    sel_w <- if (!is.null(cur_w) && cur_w %in% w_cands && !identical(cur_w, sel_y)) cur_w else if (length(w_no_y)) w_no_y[1] else if (length(w_cands)) w_cands[1] else ""
    shiny::updateSelectInput(session, "cf_w", choices = w_cands, selected = sel_w)
    shiny::updateSelectInput(session, "cf_y", choices = y_cands, selected = sel_y)
    x_all <- setdiff(p$x_vars, c(sel_y, sel_w))
    if (!length(x_all)) x_all <- setdiff(names(df), c(sel_y, sel_w))
    shiny::updateSelectizeInput(session, "cf_x", choices = x_all, selected = x_all, server = FALSE)
  })

  # Update X when W or Y changes
  shiny::observeEvent(list(input$cf_w, input$cf_y), {
    p <- p_safe(); if (is.null(p)) return()
    sel_w <- input$cf_w; sel_y <- input$cf_y
    x_all <- setdiff(p$x_vars, c(sel_y, sel_w))
    if (!length(x_all)) x_all <- setdiff(names(p$data), c(sel_y, sel_w))
    cur_x <- intersect(shiny::isolate(input$cf_x), x_all)
    if (!length(cur_x)) cur_x <- x_all
    shiny::updateSelectizeInput(session, "cf_x", choices = x_all, selected = cur_x, server = FALSE)
  }, ignoreInit = TRUE)

  output$cf_grf_note <- shiny::renderUI({
    if (!cf_has_grf()) htmltools::tags$div(class = "alert alert-warning", role = "alert", cf_missing_msg())
  })

  output$cf_w_treated_ui <- shiny::renderUI({
    p <- p_safe(); w <- input$cf_w; if (is.null(p) || is.null(w) || !(w %in% names(p$data))) return(NULL)
    lvs <- cf_binary_levels(p$data[[w]])
    if (length(lvs) != 2L) return(NULL)
    def <- cf_encode_binary(p$data[[w]])$treated
    tinput(shiny::selectInput("cf_w_treated", lab("Treated level (coded as 1)", "cf_w_treated"), choices = lvs, selected = def, width = "100%", selectize = FALSE), "cf_w_treated")
  })

  output$cf_y_event_ui <- shiny::renderUI({
    p <- p_safe(); y <- input$cf_y; if (is.null(p) || is.null(y) || !(y %in% names(p$data))) return(NULL)
    v <- p$data[[y]]
    if (is.numeric(v) || is.integer(v)) return(NULL)
    lvs <- cf_binary_levels(v)
    if (length(lvs) != 2L) return(NULL)
    def <- cf_encode_binary(v)$treated
    tinput(shiny::selectInput("cf_y_event", lab("Outcome event level (coded as 1)", "cf_y_event"), choices = lvs, selected = def, width = "100%", selectize = FALSE), "cf_y_event")
  })

  shiny::observeEvent(input$cf_run, {
    p <- p_safe(); if (is.null(p)) { cv$err <- "Load a dataset first."; return() }
    y_col <- input$cf_y; w_col <- input$cf_w; x_cols <- input$cf_x
    tr_lv <- input$cf_w_treated; ye_lv <- input$cf_y_event
    nt <- suppressWarnings(as.integer(input$cf_trees %||% 1000L))
    sd <- suppressWarnings(as.integer(input$cf_seed %||% 42L))
    out <- NULL
    shiny::withProgress(message = "Fitting Causal Forest (grf)", value = 0.35, {
      out <- tryCatch(
        fit_causal_forest(p$data, y_col = y_col, w_col = w_col, x_cols = x_cols,
                          treated_level = tr_lv, y_event_level = ye_lv,
                          num_trees = nt, seed = sd, small_n = sn()),
        error = function(e) structure(list(msg = conditionMessage(e)), class = "cf_err")
      )
    })
    if (inherits(out, "cf_err")) {
      cv$err <- out$msg
    } else {
      cv$err <- NULL
      cv$res <- out
      res(out)
      code <- cf_rcode_lines(y_col, w_col, x_cols, treated_level = out$w_treated, y_event_level = out$y_event,
                             num_trees = out$num_trees, seed = out$seed, small_n = sn(), ate_target = out$ate_target %||% "all")
      lbl <- sprintf("%s (%s vs %s) -> %s, %d trees, seed %d", out$w_col, out$w_treated, out$w_control, out$y_col, out$num_trees, out$seed)
      rl_add(rv, "cf", "Causal Forest", lbl, code, "cf", sub = paste0("run", (rv$run_seq %||% 0L) + 1L))
    }
  })

  output$cf_msg <- shiny::renderUI({
    if (!is.null(cv$err)) return(htmltools::tags$div(class = "alert alert-warning pm-msg", role = "alert", cv$err))
    m <- cv$res; if (is.null(m)) return(NULL)
    htmltools::tags$p(class = "note ok pm-msg", sprintf("Fitted %d trees on n = %s complete cases in %.1f s.", m$num_trees, fmt_n(m$n_complete), m$seconds))
  })

  output$cf_header <- shiny::renderUI({
    p <- p_safe()
    if (is.null(p)) {
      return(htmltools::tags$div(class = "card gcard studio-card pm-head", "data-gloss" = "tab_causal",
        htmltools::tags$div(class = "card-body",
          htmltools::tags$p(class = "headline", "Estimate how a binary treatment affects an outcome across subgroups (Causal Forest)."),
          htmltools::tags$p(class = "note", "Load a dataset in 1. Data & Setup first."))))
    }
    m <- cv$res
    chips <- if (!is.null(m)) {
      htmltools::tags$div(class = "pm-nstrip",
        htmltools::tags$span(class = paste("pm-nchip", if (m$n_complete < sn()) "pm-nchip-small"), htmltools::tags$span(class = "pm-nchip-k", "Complete"), htmltools::tags$b(paste0("n = ", fmt_n(m$n_complete)))),
        htmltools::tags$span(class = paste("pm-nchip", if (m$n_treated < sn()) "pm-nchip-small"), htmltools::tags$span(class = "pm-nchip-k", paste0("Treated (", m$w_treated, ")")), htmltools::tags$b(paste0("n = ", fmt_n(m$n_treated)))),
        htmltools::tags$span(class = paste("pm-nchip", if (m$n_control < sn()) "pm-nchip-small"), htmltools::tags$span(class = "pm-nchip-k", paste0("Control (", m$w_control, ")")), htmltools::tags$b(paste0("n = ", fmt_n(m$n_control)))))
    } else NULL
    htmltools::tags$div(class = "card gcard studio-card pm-head", "data-gloss" = "tab_causal",
      htmltools::tags$div(class = "card-body",
        htmltools::tags$div(class = "pm-head-row",
          htmltools::tags$div(class = "pm-head-text",
            htmltools::tags$h3(class = "pm-h", "Causal Forest ", info("tab_causal")),
            htmltools::tags$p(class = "note pm-ytask",
              if (is.null(m)) "Choose a binary treatment (W), an outcome (Y), and covariates (X), then click Run Causal Forest."
              else sprintf("W = %s (%s vs %s) · Y = %s (%s) · %d covariates", m$w_col, m$w_treated, m$w_control, m$y_col,
                           if (m$y_type == "binary") paste0("binary, event = ", m$y_event) else "numeric", length(m$x_cols)))),
          chips)))
  })

  output$cf_takeaway <- shiny::renderUI({
    m <- cv$res
    if (is.null(m)) {
      return(htmltools::tags$div(class = "card gcard pm-takeaway", "data-gloss" = "cf_takeaway",
        htmltools::tags$div(class = "card-body",
          htmltools::tags$p(class = "pm-headline", "No Causal Forest fitted yet."),
          htmltools::tags$p(class = "note", "Pick a binary treatment column W (such as OverTime), an outcome Y, and covariates X on the left, then click Run Causal Forest."))))
    }
    ate_s <- cf_fmt_eff(m$ate, m$y_type)
    ci_s <- sprintf("[%s, %s]", cf_fmt_eff(m$ci_lo, m$y_type), cf_fmt_eff(m$ci_hi, m$y_type))
    sig_txt <- if (is.finite(m$ci_lo) && is.finite(m$ci_hi) && (m$ci_lo > 0 || m$ci_hi < 0)) {
      "The 95% confidence interval does not cross zero."
    } else {
      "The 95% confidence interval crosses zero, so the overall average effect is statistically uncertain."
    }
    sub_note <- if (!is.null(m$top_valid) && !is.null(m$bot_valid) && !identical(m$top_valid$Group, m$bot_valid$Group)) {
      sprintf("Among subgroups with at least %d rows, %s shows the largest estimated effect (%s, n = %s) vs. %s (%s, n = %s).",
              sn(), m$top_valid$Group, cf_fmt_eff(m$top_valid$Mean_CATE, m$y_type), fmt_n(m$top_valid$n),
              m$bot_valid$Group, cf_fmt_eff(m$bot_valid$Mean_CATE, m$y_type), fmt_n(m$bot_valid$n))
    } else {
      sprintf("No subgroup meets the minimum size threshold (n >= %d with >= 10 in each arm), so subgroup differences are not headlined.", sn())
    }
    is_ov <- identical(m$ate_target, "overlap")
    ate_head_lbl <- if (is_ov) "Overlap-weighted ATE (ATO)" else "Overall ATE"
    htmltools::tags$div(class = "card gcard pm-takeaway", "data-gloss" = "cf_takeaway",
      htmltools::tags$div(class = "card-body",
        htmltools::tags$p(class = "pm-headline", id = "cf_ate_headline",
          sprintf("%s of %s (%s vs %s) on %s: %s (95%% CI %s)", ate_head_lbl, m$w_col, m$w_treated, m$w_control, m$y_col, ate_s, ci_s),
          if (is_ov) htmltools::tagList(" ", htmltools::tags$span(class = "badge-small", "Overlap-weighted (ATO)")),
          " ", n_badge(m$n_complete, sn())),
        htmltools::tags$p(class = "note", sig_txt, " ", sub_note),
        if (m$n_dropped > 0L) htmltools::tags$p(class = "note", sprintf("Complete-case analysis used %s of %s rows (%s dropped for missing values).", fmt_n(m$n_complete), fmt_n(m$n_total), fmt_n(m$n_dropped))),
        if (!is.null(m$overlap_warning)) htmltools::tags$div(class = "alert alert-warning", role = "alert", m$overlap_warning),
        if (!is.null(m$het_warning)) htmltools::tags$div(class = "alert alert-warning", role = "alert", m$het_warning),
        if (length(m$small_flags)) htmltools::tags$div(class = "alert alert-warning", role = "alert",
          htmltools::tags$strong("Very small group, results unreliable. "), paste(m$small_flags, collapse = "; "), ".")))
  })

  output$cf_cate_plot <- shiny::renderPlot({
    m <- cv$res; shiny::req(m)
    cf_plot_cate(m, compact = (session$clientData$output_cf_cate_plot_width %||% 600) < 460)
  }, res = 110)

  output$cf_imp_plot <- shiny::renderPlot({
    m <- cv$res; shiny::req(m)
    cf_plot_importance(m, top = 12L, compact = (session$clientData$output_cf_imp_plot_width %||% 600) < 460)
  }, res = 110)

  output$cf_subgroups_ui <- shiny::renderUI({
    m <- cv$res
    if (is.null(m)) return(htmltools::tags$p(class = "note", "Run Causal Forest to view the subgroup responsiveness profile."))
    sg <- m$subgroups
    top_idx <- if (!is.null(m$top_valid)) which(sg$Group == m$top_valid$Group)[1] else NA_integer_
    rows <- lapply(seq_len(nrow(sg)), function(i) {
      r <- sg[i, , drop = FALSE]
      is_accent <- !is.na(top_idx) && i == top_idx && !isTRUE(r$Small_Group)
      rc <- if (isTRUE(r$Small_Group)) "cf-row-small" else if (is_accent) "cf-row-accent" else ""
      badge <- if (isTRUE(r$Small_Group)) htmltools::tags$span(class = "badge-small", "Very small group, results unreliable") else NULL
      htmltools::tags$tr(class = rc,
        htmltools::tags$td(htmltools::tags$b(r$Group), if (!is.null(badge)) htmltools::tagList(" ", badge)),
        htmltools::tags$td(fmt_n(r$n)),
        htmltools::tags$td(fmt_n(r$n_treated)),
        htmltools::tags$td(fmt_n(r$n_control)),
        htmltools::tags$td(htmltools::tags$b(cf_fmt_eff(r$Mean_CATE, m$y_type))),
        htmltools::tags$td(cf_fmt_lvl(r$Observed_Treated, m$y_type)),
        htmltools::tags$td(cf_fmt_lvl(r$Observed_Control, m$y_type)),
        htmltools::tags$td(cf_fmt_eff(r$Observed_Diff, m$y_type)))
    })
    htmltools::tags$div(class = "pm-table-wrap",
      htmltools::tags$table(class = "table table-sm pm-table", id = "cf_subgroups_tbl",
        htmltools::tags$thead(htmltools::tags$tr(
          htmltools::tags$th("Subgroup (predicted CATE)"),
          htmltools::tags$th("n"),
          htmltools::tags$th("Treated n"),
          htmltools::tags$th("Control n"),
          htmltools::tags$th("Mean CATE"),
          htmltools::tags$th("Obs. Treated"),
          htmltools::tags$th("Obs. Control"),
          htmltools::tags$th("Obs. Diff"))),
        htmltools::tags$tbody(rows)))
  })

  list(res = res)
}
