# Decision Tree Pro v2.1: Interactive What-If Simulator server (AT45).
# Reads fitted Predictive Modeling Studio models from pdx$res(), updates predictions live,
# compares all fitted models side-by-side, flags sparse/out-of-range inputs, and logs scenarios (whatif_1, ...).

what_if_server <- function(input, output, session, rv, prep_ok, pdx, sn) {
  wv <- shiny::reactiveValues(saved = NULL, msg = NULL, reset_tick = 0L)
  res <- shiny::reactiveVal(NULL)
  p_safe <- shiny::reactive(tryCatch(prep_ok(), error = function(e) NULL))
  models <- shiny::reactive({ ms <- pdx$res(); if (is.null(ms) || !length(ms)) list() else ms })

  shiny::observeEvent(rv$raw, { wv$saved <- NULL; wv$msg <- NULL; res(NULL) }, ignoreInit = TRUE)

  # One-click fit default model when no Predictive Modeling Studio model exists yet
  shiny::observeEvent(input$wi_fit_default, {
    if (!is.null(pdx$fit_default)) {
      err <- pdx$fit_default("rf")
      if (!is.null(err)) wv$msg <- err else wv$msg <- "Fitted default Random Forest model. Adjust inputs below to simulate."
    }
  })

  shiny::observeEvent(input$wi_go_pm, {
    shiny::updateNavbarPage(session, "tabs", selected = "predictive")
  })

  shiny::observeEvent(input$wi_reset, {
    wv$reset_tick <- (wv$reset_tick %||% 0L) + 1L
    wv$msg <- "Inputs reset to baseline."
  })

  primary_model <- shiny::reactive({
    ms <- models(); if (!length(ms)) return(NULL)
    sel <- input$wi_model
    if (!is.null(sel) && sel %in% names(ms)) ms[[sel]] else ms[[1]]
  })

  pstats <- shiny::reactive({
    m <- primary_model(); p <- p_safe()
    if (is.null(m) || is.null(p)) return(NULL)
    wi_predictor_stats(m, p$data)
  })

  baseline_row <- shiny::reactive({
    m <- primary_model(); p <- p_safe()
    if (is.null(m) || is.null(p)) return(NULL)
    mode <- input$wi_base_mode %||% "typical"
    if (identical(mode, "row")) {
      idx <- suppressWarnings(as.integer(input$wi_row_idx %||% 1L))
      if (!length(idx) || is.na(idx) || idx < 1L || idx > nrow(p$data)) idx <- 1L
      wi_row_baseline(m, p$data, idx)
    } else {
      wi_typical_baseline(m, p$data)
    }
  })

  # Active predictors shown as sliders/dropdowns: top 6 by importance + any extra selected by user
  active_vars <- shiny::reactive({
    m <- primary_model(); if (is.null(m)) return(character(0))
    imp_v <- if (!is.null(m$importance) && nrow(m$importance)) as.character(m$importance$Variable) else m$x_vars
    top_v <- utils::head(intersect(imp_v, m$x_vars), 6L)
    if (!length(top_v)) top_v <- utils::head(m$x_vars, 6L)
    extra <- intersect(input$wi_extra_vars %||% character(0), m$x_vars)
    unique(c(top_v, extra))
  })

  # Collect current overrides from dynamic inputs wi_in_1, wi_in_2, ...
  current_overrides <- shiny::reactive({
    vars <- active_vars(); base <- baseline_row()
    if (!length(vars) || is.null(base)) return(list())
    ov <- list()
    for (i in seq_along(vars)) {
      v <- vars[i]
      val <- input[[paste0("wi_in_", i)]]
      if (!is.null(val) && length(val) && !is.na(val[1])) ov[[v]] <- val[1]
    }
    ov
  })

  sim_res <- shiny::reactive({
    ms <- models(); base <- baseline_row(); p <- p_safe()
    if (!length(ms) || is.null(base) || is.null(p)) return(NULL)
    # Reorder so primary model is first
    pm <- primary_model()
    ord <- unique(c(pm$name, names(ms)))
    ms_ord <- ms[ord]
    wi_simulate(ms_ord, base, overrides = current_overrides(), df = p$data, small_n = sn())
  })

  # Save scenario to append-only R Code log (AT40)
  shiny::observeEvent(input$wi_save_code, {
    s <- sim_res(); ms <- models()
    if (is.null(s) || !length(ms)) return()
    pm <- primary_model()
    ord <- unique(c(pm$name, names(ms)))
    mode <- input$wi_base_mode %||% "typical"
    ridx <- if (identical(mode, "row")) suppressWarnings(as.integer(input$wi_row_idx %||% 1L)) else NULL
    ov <- list()
    if (nrow(s$changed)) {
      for (v in s$changed$Variable) ov[[v]] <- s$sim_row[[v]][1]
    }
    code <- wi_rcode_lines(ord, baseline_mode = mode, row_idx = ridx, overrides = ov, small_n = sn())
    lbl <- if (nrow(s$changed)) {
      paste(sprintf("%s=%s", s$changed$Variable, s$changed$Simulated), collapse = ", ")
    } else {
      "Baseline profile (no changes)"
    }
    rl_add(rv, "whatif", "What-If Scenario", lbl, code, "wi", sub = paste0("run", (rv$run_seq %||% 0L) + 1L))
    wv$saved <- s
    res(s)
    wv$msg <- "Scenario saved to the R Code tab."
  })

  output$wi_header <- shiny::renderUI({
    p <- p_safe(); ms <- models()
    if (is.null(p)) {
      return(htmltools::tags$div(class = "card gcard studio-card pm-head", "data-gloss" = "tab_whatif",
        htmltools::tags$div(class = "card-body",
          htmltools::tags$p(class = "headline", "Test What-If scenarios against your fitted Predictive Modeling Studio models."),
          htmltools::tags$p(class = "note", "Load a dataset in 1. Data & Setup first."))))
    }
    m <- if (length(ms)) primary_model() else NULL
    chips <- if (!is.null(m)) {
      n_tr <- m$n[["Training"]]
      htmltools::tags$div(class = "pm-nstrip",
        htmltools::tags$span(class = paste("pm-nchip", if (n_tr < sn()) "pm-nchip-small"),
          htmltools::tags$span(class = "pm-nchip-k", "Training"), htmltools::tags$b(paste0("n = ", fmt_n(n_tr)))),
        htmltools::tags$span(class = "pm-nchip",
          htmltools::tags$span(class = "pm-nchip-k", "Models"), htmltools::tags$b(length(ms))))
    } else NULL
    htmltools::tags$div(class = "card gcard studio-card pm-head", "data-gloss" = "tab_whatif",
      htmltools::tags$div(class = "card-body",
        htmltools::tags$div(class = "pm-head-row",
          htmltools::tags$div(class = "pm-head-text",
            htmltools::tags$h3(class = "pm-h", "Interactive What-If Simulator ", info("tab_whatif")),
            htmltools::tags$p(class = "note pm-ytask",
              if (is.null(m)) sprintf("Y = %s · Fit a model to start simulating scenarios.", p$y)
              else sprintf("Y = %s (%s) · Comparing %d fitted model%s live", m$y,
                           if (m$task == "binary") paste0("event = ", m$event) else m$task,
                           length(ms), if (length(ms) == 1L) "" else "s"))),
          chips)))
  })

  output$wi_empty_state <- shiny::renderUI({
    p <- p_safe(); ms <- models()
    if (is.null(p) || length(ms)) return(NULL)
    htmltools::tags$div(class = "card gcard pm-takeaway", "data-gloss" = "wi_empty",
      htmltools::tags$div(class = "card-body",
        htmltools::tags$p(class = "pm-headline", "Fit a Predictive Modeling Studio model first to unlock the What-If Simulator."),
        htmltools::tags$p(class = "note", "You can fit a default Random Forest right now with one click, or open Predictive Modeling Studio to fit Random Forest, XGBoost, Decision Tree, and Logistic/Linear Regression."),
        htmltools::tags$div(class = "pm-fit-btns",
          pbtn("wi_fit_default", "Fit Default Model (Random Forest)", "wi_fit_default", "▶"),
          sbtn("wi_go_pm", "Open Predictive Modeling Studio", "wi_go_pm")),
        if (!is.null(wv$msg)) htmltools::tags$p(class = "note", wv$msg)))
  })

  output$wi_body_wrap <- shiny::renderUI({
    p <- p_safe(); ms <- models()
    if (is.null(p) || !length(ms)) return(NULL)
    m_ch <- stats::setNames(names(ms), vapply(ms, function(m) sprintf("%s · %s", m$name, m$label), ""))
    sel_m <- shiny::isolate(input$wi_model)
    if (is.null(sel_m) || !(sel_m %in% names(ms))) sel_m <- names(ms)[1]
    row_ch <- wi_row_choices(p$data, max_rows = 1500L)
    m0 <- ms[[sel_m]]
    imp_v <- if (!is.null(m0$importance) && nrow(m0$importance)) as.character(m0$importance$Variable) else m0$x_vars
    top_v <- utils::head(intersect(imp_v, m0$x_vars), 6L)
    other_v <- setdiff(m0$x_vars, top_v)

    bslib::layout_columns(col_widths = c(5, 7), class = "pm-train wi-layout",
      htmltools::tags$div(class = "wi-left",
        gcard("Baseline profile", "wi_baseline", class = "pm-controls-card",
          tinput(shiny::selectInput("wi_model", lab("Primary model", "wi_model"), choices = m_ch, selected = sel_m, width = "100%", selectize = FALSE), "wi_model"),
          tinput(shiny::radioButtons("wi_base_mode", lab("Start from", "wi_base_mode"),
            choices = c("Typical profile (Training median / mode)" = "typical", "Existing row (by ID / search)" = "row"),
            selected = shiny::isolate(input$wi_base_mode %||% "typical"), width = "100%"), "wi_base_mode"),
          shiny::conditionalPanel("input.wi_base_mode == 'row'",
            tinput(shiny::selectizeInput("wi_row_idx", lab("Pick a row", "wi_row_idx"), choices = row_ch, selected = names(row_ch)[1], width = "100%",
              options = list(placeholder = "Search by row # or ID")), "wi_row_idx")),
          htmltools::tags$div(class = "pm-fit-btns",
            sbtn("wi_reset", "Reset to baseline", "wi_reset"),
            pbtn("wi_save_code", "Save scenario to R Code", "wi_save_code")),
          shiny::uiOutput("wi_save_msg")),
        gcard("Adjust predictors (live)", "wi_controls", class = "pm-controls-card",
          shiny::uiOutput("wi_controls_ui"),
          if (length(other_v)) tinput(shiny::selectizeInput("wi_extra_vars", lab("Add other predictors to adjust", "wi_extra_vars"),
            choices = other_v, selected = shiny::isolate(input$wi_extra_vars), multiple = TRUE, width = "100%",
            options = list(plugins = list("remove_button"), placeholder = "Add more predictors")), "wi_extra_vars"))),
      htmltools::tags$div(class = "pm-results wi-results",
        shiny::uiOutput("wi_takeaway"),
        shiny::uiOutput("wi_flags_ui"),
        gcard("Side-by-side model comparison", "wi_compare",
          shiny::uiOutput("wi_compare_tbl"),
          shiny::plotOutput("wi_compare_plot", height = "300px")),
        gcard("Keep in mind", "wi_caveats",
          htmltools::tags$ul(class = "note cf-caveat-list",
            htmltools::tags$li(htmltools::tags$b("Associations, not guaranteed causes: "), "Model predictions reflect historical patterns in the Training data. Changing a slider shows what the model predicts for rows with that profile, not a guaranteed causal effect of intervening on one variable."),
            htmltools::tags$li(htmltools::tags$b("Check sparse combinations: "), "Moving inputs into rare or out-of-range regions forces the model to extrapolate. Watch for amber sparse/out-of-range warnings above."),
            htmltools::tags$li(htmltools::tags$b("Typical profile vs. Existing row: "), "\"Typical profile\" picks each column's median or most common category independently, which can combine structurally linked categories that never co-occur (for example, Department = R&D with JobRole = Sales Executive). Choose \"Existing row\" when categorical predictors are structurally linked.")))))
  })

  output$wi_save_msg <- shiny::renderUI({
    if (!is.null(wv$msg)) htmltools::tags$p(class = "note ok pm-msg", wv$msg)
  })

  output$wi_controls_ui <- shiny::renderUI({
    wv$reset_tick
    vars <- active_vars(); base <- baseline_row(); sts <- pstats()
    if (!length(vars) || is.null(base) || is.null(sts)) return(NULL)
    ctrls <- lapply(seq_along(vars), function(i) {
      v <- vars[i]; st <- sts[[v]]; bval <- base[[v]][1]
      id <- paste0("wi_in_", i)
      if (identical(st$type, "numeric")) {
        nv <- as.numeric(bval)
        mn <- min(st$min, nv, na.rm = TRUE)
        mx <- max(st$max, nv, na.rm = TRUE)
        if (mx <= mn) mx <- mn + 1
        htmltools::tags$div(class = "wi-ctrl",
          shiny::sliderInput(id, label = sprintf("%s (baseline: %s)", v, formatC(nv, format = "fg", digits = 4)),
            min = mn, max = mx, value = nv, step = st$step, width = "100%"))
      } else {
        ch <- st$levels
        cv <- as.character(bval)
        if (!(cv %in% ch)) ch <- c(cv, ch)
        htmltools::tags$div(class = "wi-ctrl",
          shiny::selectInput(id, label = sprintf("%s (baseline: %s)", v, cv),
            choices = ch, selected = cv, width = "100%", selectize = FALSE))
      }
    })
    htmltools::tagList(ctrls)
  })

  output$wi_takeaway <- shiny::renderUI({
    s <- sim_res(); if (is.null(s)) return(NULL)
    r1 <- s$comparison[1, , drop = FALSE]
    n_chg <- nrow(s$changed)
    chg_txt <- if (n_chg == 0L) "No predictors changed yet — move a slider or dropdown on the left to simulate."
               else paste("Changed:", paste(sprintf("%s: %s → %s", s$changed$Variable, s$changed$Baseline, s$changed$Simulated), collapse = " · "))
    htmltools::tags$div(class = "card gcard pm-takeaway", "data-gloss" = "wi_takeaway",
      htmltools::tags$div(class = "card-body",
        htmltools::tags$p(class = "pm-headline", id = "wi_live_headline",
          sprintf("%s: %s → %s (%s vs. baseline)", r1$Label, r1$Baseline_Label, r1$Simulated_Label, r1$Delta_Label),
          " ", n_badge(s$n_train, sn())),
        htmltools::tags$p(class = "note", chg_txt),
        if (s$n_train < sn()) htmltools::tags$div(class = "alert alert-warning", role = "alert",
          htmltools::tags$strong("Very small group, results unreliable. "),
          sprintf("Training set has only %s rows (below %d).", fmt_n(s$n_train), sn()))))
  })

  output$wi_flags_ui <- shiny::renderUI({
    s <- sim_res(); if (is.null(s) || !length(s$flags)) return(NULL)
    htmltools::tags$div(class = "alert alert-warning", id = "wi_sparse_warn", role = "alert",
      htmltools::tags$strong("Sparse or out-of-range input detected: "),
      htmltools::tags$ul(style = "margin:4px 0 0 18px;padding:0;",
        lapply(s$flags, function(f) htmltools::tags$li(f$message))))
  })

  output$wi_compare_tbl <- shiny::renderUI({
    s <- sim_res(); if (is.null(s)) return(NULL)
    d <- s$comparison
    rows <- lapply(seq_len(nrow(d)), function(i) {
      r <- d[i, , drop = FALSE]
      htmltools::tags$tr(
        htmltools::tags$td(htmltools::tags$b(r$Label), htmltools::tags$span(class = "note", paste0(" (", r$Model, ")"))),
        htmltools::tags$td(r$Baseline_Label),
        htmltools::tags$td(htmltools::tags$b(r$Simulated_Label)),
        htmltools::tags$td(r$Delta_Label),
        htmltools::tags$td(fmt_n(r$n_train)))
    })
    htmltools::tags$div(class = "pm-table-wrap",
      htmltools::tags$table(class = "table table-sm pm-table", id = "wi_compare_table",
        htmltools::tags$thead(htmltools::tags$tr(
          htmltools::tags$th("Model"), htmltools::tags$th("Baseline"), htmltools::tags$th("Simulated"), htmltools::tags$th("Delta"), htmltools::tags$th("Training n"))),
        htmltools::tags$tbody(rows)))
  })

  output$wi_compare_plot <- shiny::renderPlot({
    s <- sim_res(); shiny::req(s)
    wi_plot_comparison(s, compact = (session$clientData$output_wi_compare_plot_width %||% 600) < 460)
  }, res = 110)

  list(res = res)
}
