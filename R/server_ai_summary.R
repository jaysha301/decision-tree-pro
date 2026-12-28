# Decision Tree Pro v2.2: server for AI Summary Tab (AT46 — I/O Psychology Executive Report).

ai_summary_server <- function(input, output, session, rv, prep_ok, sets, ctx,
                              hx, ixs, pdx, wix, cfx, omx, adx, aix, sn) {
  av <- shiny::reactiveValues(
    ais_key = "",
    key_msg = NULL,
    gen_msg = NULL,
    report_md = NULL,
    report_meta = NULL,
    used = FALSE
  )
  res <- shiny::reactiveVal(NULL)

  p_safe <- shiny::reactive({
    tryCatch(prep_ok(), error = function(e) NULL)
  })

  # Resolve OpenAI key: env var -> AI Summary session key -> AI Studio OpenAI session key
  key_state <- shiny::reactive({
    st_creds <- tryCatch(aix$creds(), error = function(e) list())
    st_prov  <- tryCatch(input$ai_provider %||% "openai", error = function(e) "openai")
    ais_resolve_openai_key(ais_key = av$ais_key, studio_creds = st_creds, studio_provider = st_prov)
  })

  active_key_val <- function() {
    st_creds <- tryCatch(aix$creds(), error = function(e) list())
    st_prov  <- tryCatch(input$ai_provider %||% "openai", error = function(e) "openai")
    ais_get_active_key(ais_key = av$ais_key, studio_creds = st_creds, studio_provider = st_prov)
  }

  # Live automatic session collector across all 11 analysis sections
  session_data <- shiny::reactive({
    p <- p_safe()
    s <- tryCatch(sets(), error = function(e) NULL)
    cx <- tryCatch(ctx(), error = function(e) NULL)
    h_res <- tryCatch(hx$hv$res, error = function(e) NULL)
    e_df  <- tryCatch(hx$edf(), error = function(e) NULL)
    ie_r  <- tryCatch(ixs$res(), error = function(e) NULL)
    pm_r  <- tryCatch(pdx$res(), error = function(e) NULL)
    wi_r  <- tryCatch(wix$res(), error = function(e) NULL)
    cf_r  <- tryCatch(cfx$res(), error = function(e) NULL)
    om_ru <- tryCatch(omx$rules(), error = function(e) NULL)
    om_si <- tryCatch(omx$si(), error = function(e) NULL)
    om_er <- tryCatch(omx$er(), error = function(e) NULL)
    om_cm <- tryCatch(omx$cmp(), error = function(e) NULL)
    ad_r  <- tryCatch(adx$res(), error = function(e) NULL)
    ais_collect_session(
      prep = p, sets = s, tree = rv$tree, ctx = cx,
      tv = rv$tv, hier = h_res, indirect = ie_r,
      pm_models = pm_r, cf_res = cf_r, wi_res = wi_r, shap_res = tryCatch(pdx$shap$result(), error = function(e) NULL),
      om_rules = om_ru, om_si = om_si, om_er = om_er, om_cmp = om_cm,
      autodash = ad_r, eda_df = e_df, eda_visited = isTRUE((rv$visited %||% list())[["eda"]]),
      dataset_name = rv$file_name %||% rv$sample_label, small_n = sn()
    )
  })

  # Header card
  output$ais_header <- shiny::renderUI({
    sd <- session_data()
    st <- key_state()
    n_comp <- length(sd$completed_ids)
    tot_n <- sd$total_n
    htmltools::tags$div(class = "card gcard studio-card pm-head", "data-gloss" = "tab_ai_summary",
      htmltools::tags$div(class = "card-body pm-head-body",
        htmltools::tags$div(
          htmltools::tags$h3(class = "pm-h", "AI Summary ", info("tab_ai_summary")),
          htmltools::tags$p(class = "note pm-sub",
            "Generate a 1\u20133 page executive report grounded in Industrial-Organizational (I/O) psychology across every completed analysis in your session.")),
        htmltools::tags$div(class = "pm-badges",
          htmltools::tags$span(class = "badge text-bg-primary", sprintf("%d of %d sections ready", n_comp, nrow(AIS_SECTION_META))),
          if (!is.na(tot_n)) n_badge(tot_n, sn()),
          htmltools::tags$span(class = if (isTRUE(st$ready)) "badge text-bg-success" else "badge text-bg-secondary",
            if (isTRUE(st$ready)) "OpenAI Ready" else "No Key Yet"))))
  })

  # Key status + session-only input
  output$ais_key_status <- shiny::renderUI({
    st <- key_state()
    cls <- if (isTRUE(st$ready)) "note ok" else "note"
    htmltools::tags$p(class = cls, id = "ais_key_status_txt",
      htmltools::tags$strong("OpenAI Status: "), st$label)
  })

  output$ais_key_inputs <- shiny::renderUI({
    st <- key_state()
    if (identical(st$source, "env")) return(NULL)
    htmltools::tags$div(class = "ai-cred-row",
      tinput(shiny::passwordInput("ais_api_key", lab("OpenAI API Key (password-masked, session only)", "ais_api_key"),
        value = "", placeholder = "sk-... (never saved, logged, or exported)", width = "100%"), "ais_api_key"),
      htmltools::tags$div(class = "pm-fit-btns ai-cred-btns",
        pbtn("ais_key_apply", "Apply (session only)", "ais_key_apply"),
        sbtn("ais_key_clear", "Clear key", "ais_key_clear")))
  })

  shiny::observeEvent(input$ais_key_apply, {
    k <- trimws(input$ais_api_key %||% "")
    if (!nzchar(k)) {
      av$key_msg <- "Enter an OpenAI API key before clicking Apply."
      return()
    }
    av$ais_key <- k
    shiny::updateTextInput(session, "ais_api_key", value = "")
    av$key_msg <- "Session-only OpenAI key applied in memory (never saved, logged, or exported)."
  })

  shiny::observeEvent(input$ais_key_clear, {
    av$ais_key <- ""
    shiny::updateTextInput(session, "ais_api_key", value = "")
    st <- key_state()
    av$key_msg <- if (identical(st$source, "studio_session")) {
      "AI Summary session key cleared. AI Summary is still ready because it reuses the session-only OpenAI key entered in AI Studio. To stop using that key, clear it in AI Studio."
    } else if (identical(st$source, "env")) {
      "AI Summary session key cleared. AI Summary is still ready because a server environment key (OPENAI_API_KEY) is configured."
    } else {
      "AI Summary session key cleared from memory."
    }
  })

  output$ais_key_msg <- shiny::renderUI({
    if (!is.null(av$key_msg)) htmltools::tags$p(class = "note ok pm-msg", av$key_msg)
  })

  # Included Completed Sections checklist with n badges and small-n warnings
  output$ais_sections_ui <- shiny::renderUI({
    sd <- session_data()
    comp <- sd$completed_ids
    if (!length(comp)) {
      return(htmltools::tags$div(class = "alert alert-info mb-2", role = "alert",
        "Load a dataset and run one or more analyses (Explore, Tree, Regression, Predictive Studio, Causal Forest, etc.) to populate your session checklist."))
    }
    prev_sel <- shiny::isolate(input$ais_sections)
    sel_ids <- if (!is.null(prev_sel)) intersect(prev_sel, comp) else comp
    if (!length(sel_ids)) sel_ids <- comp

    choice_names <- lapply(comp, function(id) {
      s <- sd$sections[[id]]
      n_txt <- if (!is.na(s$n)) sprintf("n = %s", fmt_n(s$n)) else "ready"
      htmltools::tags$span(class = "ais-sec-row",
        htmltools::tags$span(class = "ais-sec-lbl", s$label),
        htmltools::tags$span(class = if (isTRUE(s$small_n_flag)) "badge text-bg-warning ms-1" else "badge text-bg-light border text-dark ms-1",
          n_txt, if (isTRUE(s$small_n_flag)) sprintf(" (n<%d flag)", sd$small_n) else ""))
    })

    unrun <- setdiff(AIS_SECTION_META$id, comp)
    unrun_lbls <- vapply(unrun, function(id) sd$sections[[id]]$label, character(1))

    htmltools::tagList(
      tinput(shiny::checkboxGroupInput("ais_sections", lab("Select completed sections to include", "ais_sections"),
        choiceNames = choice_names, choiceValues = comp, selected = sel_ids), "ais_sections"),
      if (length(unrun_lbls)) htmltools::tags$p(class = "note ais-unrun-note",
        htmltools::tags$strong("Skipped (not run yet): "), paste0(paste(unrun_lbls, collapse = ", "), "."))
    )
  })

  active_digest <- shiny::reactive({
    sd <- session_data()
    inc <- input$ais_sections
    if (is.null(inc)) inc <- sd$completed_ids
    ais_format_digest(sd, include_ids = inc)
  })

  output$ais_digest_preview_txt <- shiny::renderText(active_digest())

  # Setup guide card shown gracefully when no OpenAI key is configured yet
  output$ais_setup_card <- shiny::renderUI({
    st <- key_state()
    if (isTRUE(st$ready)) return(NULL)
    has_el <- requireNamespace("ellmer", quietly = TRUE)
    htmltools::tags$div(class = "card gcard ai-guide-card ais-setup-card", "data-gloss" = "ais_setup_card",
      htmltools::tags$div(class = "card-body",
        htmltools::tags$p(class = "pm-headline", "Ready to draft your I/O Psychology Executive Summary"),
        htmltools::tags$p(class = "note",
          "Review your completed sections and open 'Preview data sent to OpenAI' on the left to inspect the exact aggregated numbers. ",
          "When you're ready, paste a session-only OpenAI API key on the left (or set OPENAI_API_KEY on Posit/RStudio, or configure OpenAI in AI Studio) and click Generate."),
        if (!has_el) htmltools::tags$div(class = "alert alert-warning mb-0", role = "alert",
          "Install ellmer from CRAN (R >= 4.1) to call OpenAI: install.packages('ellmer').")))
  })

  # Generate AI Summary via ellmer::chat_openai()
  shiny::observeEvent(input$ais_generate, {
    sd <- session_data()
    inc <- input$ais_sections
    if (is.null(inc) || !length(inc)) inc <- sd$completed_ids
    inc <- intersect(inc, sd$completed_ids)
    if (!length(inc)) {
      av$gen_msg <- "Select at least one completed analysis section first."
      return()
    }
    st <- key_state()
    if (!isTRUE(st$ready)) {
      av$gen_msg <- "Configure an OpenAI API key first (env var, AI Studio OpenAI key, or session key above)."
      return()
    }
    mdl <- ais_resolve_model(input$ais_model %||% "gpt-4.1", input$ais_custom_model %||% "")
    len_p <- as.character(input$ais_length %||% "2")
    org_c <- trimws(input$ais_org_context %||% "")
    dig <- ais_format_digest(sd, include_ids = inc)
    inc_lbls <- vapply(inc, function(id) sd$sections[[id]]$label, character(1))

    av$gen_msg <- NULL
    out <- NULL
    shiny::withProgress(message = sprintf("Drafting %s-page executive summary with %s", len_p, mdl), value = 0.35, {
      out <- tryCatch(
        ais_generate_report(
          digest_text = dig,
          included_labels = inc_lbls,
          model = mdl,
          length_pages = len_p,
          org_context = org_c,
          small_n = sd$small_n,
          api_key = active_key_val(),
          key_source = st$source
        ),
        error = function(e) structure(list(msg = conditionMessage(e)), class = "ais_err")
      )
      shiny::incProgress(0.6)
    })

    if (inherits(out, "ais_err")) {
      av$gen_msg <- paste("Could not generate summary:", out$msg)
      return()
    }

    av$report_md <- out$markdown
    av$report_meta <- list(
      model = out$model,
      length_pages = out$length_pages,
      n_sections = length(inc),
      section_labels = inc_lbls,
      dataset_name = sd$dataset_name,
      generated_at = format(out$generated_at, "%Y-%m-%d %H:%M")
    )
    av$used <- TRUE
    res(av$report_meta)
    av$gen_msg <- sprintf("Generated %s-page executive summary using %s (%d section%s).",
                          out$length_pages, out$model, length(inc), if (length(inc) == 1L) "" else "s")

    # Append reproducible, key-free snippet to R Code tab (AT40)
    # Numbered per AI Summary run (ai_summary_1, ai_summary_2, ...) by the R Code log via the <<N>> placeholder.
    run_idx <- sum(vapply(shiny::isolate(rv$runlog) %||% list(), function(e) identical(e$kind, "ai_summary"), logical(1))) + 1L
    code <- ais_rcode_snippet(model = out$model, length_pages = out$length_pages,
                              included_ids = inc, org_context = org_c)
    lbl <- sprintf("%s (%s-page, %d sections)", out$model, out$length_pages, length(inc))
    rl_add(rv, "ai_summary", "AI Summary (I/O Psychology Executive Report)", lbl, code, NULL, sub = paste0("run", run_idx))
  })

  output$ais_gen_msg <- shiny::renderUI({
    if (!is.null(av$gen_msg)) htmltools::tags$p(class = "note pm-msg", id = "ais_gen_msg_txt", av$gen_msg)
  })

  # Export bar (Copy, Word .docx, HTML .html, Markdown .md)
  output$ais_export_bar <- shiny::renderUI({
    if (is.null(av$report_md) || !nzchar(trimws(av$report_md))) return(NULL)
    m <- av$report_meta %||% list()
    htmltools::tags$div(class = "ais-export-bar",
      htmltools::tags$div(class = "ais-meta-chips",
        htmltools::tags$span(class = "badge text-bg-primary", m$model %||% "OpenAI"),
        htmltools::tags$span(class = "badge text-bg-light border text-dark", paste0(m$length_pages %||% "2", " page")),
        htmltools::tags$span(class = "badge text-bg-light border text-dark", sprintf("%d sections", m$n_sections %||% 0L))),
      htmltools::tags$div(class = "ais-export-btns",
        tip(htmltools::tags$button(type = "button", id = "ais_copy", class = "btn btn-outline-primary btn-sm", "Copy"), "ais_copy"),
        tip(shiny::downloadButton("ais_dl_docx", "Word (.docx)", class = "btn-outline-primary btn-sm"), "ais_dl_docx"),
        tip(shiny::downloadButton("ais_dl_html", "HTML (.html)", class = "btn-outline-primary btn-sm"), "ais_dl_html"),
        tip(shiny::downloadButton("ais_dl_md", "Markdown (.md)", class = "btn-outline-primary btn-sm"), "ais_dl_md")))
  })

  # Rendered executive document card + hidden raw markdown textarea for one-click Copy
  output$ais_report_body <- shiny::renderUI({
    md <- av$report_md
    if (is.null(md) || !nzchar(trimws(md))) {
      return(htmltools::tags$div(class = "ais-empty-state",
        htmltools::tags$p(class = "pm-headline", "Your executive summary will appear here."),
        htmltools::tags$p(class = "note",
          "The report follows an executive I/O psychology structure: ",
          htmltools::tags$strong("1. Executive Summary & Prioritized Recommendations"), " \u2192 ",
          htmltools::tags$strong("2. Overall Key Findings"), " \u2192 ",
          htmltools::tags$strong("3. Section-by-Section Findings (What / So What / Now What)"), " \u2192 ",
          htmltools::tags$strong("4. Keep in mind"), ".")))
    }
    htmltools::tagList(
      htmltools::tags$textarea(id = "ais_raw_md", class = "visually-hidden", readonly = "readonly", md),
      htmltools::tags$div(class = "ais-doc-body", id = "ais_doc_body", htmltools::HTML(ais_markdown_to_html(md)))
    )
  })

  # Download handlers (.docx, .html, .md)
  doc_subtitle <- function() {
    m <- av$report_meta %||% list()
    sprintf("Dataset: %s | Model: %s | Generated: %s",
            m$dataset_name %||% "Active dataset", m$model %||% "OpenAI", m$generated_at %||% format(Sys.time(), "%Y-%m-%d %H:%M"))
  }

  output$ais_dl_docx <- shiny::downloadHandler(
    filename = function() "decision_tree_pro_ai_summary.docx",
    contentType = "application/vnd.openxmlformats-officedocument.wordprocessingml.document",
    content = function(file) {
      md <- av$report_md %||% "Generate an AI Summary first."
      ais_write_docx(md, file, title = "Decision Tree Pro — Executive AI Summary", subtitle = doc_subtitle())
    }
  )

  output$ais_dl_html <- shiny::downloadHandler(
    filename = function() "decision_tree_pro_ai_summary.html",
    contentType = "text/html",
    content = function(file) {
      md <- av$report_md %||% "Generate an AI Summary first."
      writeLines(ais_build_html_doc(md, title = "Decision Tree Pro — Executive AI Summary", subtitle = doc_subtitle()), file, useBytes = TRUE)
    }
  )

  output$ais_dl_md <- shiny::downloadHandler(
    filename = function() "decision_tree_pro_ai_summary.md",
    contentType = "text/markdown",
    content = function(file) {
      md <- av$report_md %||% "Generate an AI Summary first."
      writeLines(md, file, useBytes = TRUE)
    }
  )

  shiny::outputOptions(output, "ais_dl_docx", suspendWhenHidden = FALSE)
  shiny::outputOptions(output, "ais_dl_html", suspendWhenHidden = FALSE)
  shiny::outputOptions(output, "ais_dl_md", suspendWhenHidden = FALSE)

  list(res = res, session_data = session_data, key_state = key_state)
}
