# Decision Tree Pro v2.1: AI Studio server (AT43).
# Session-only credential storage (in-memory reactiveVal only; never saved, logged, or exported).
# Talk to Your Data (querychat::DBISource + RSQLite, SELECT-only guard, AT40 ai_query_1/2 logging)
# and In-App AI Analyst (ellmer + shinychat streaming).

ai_studio_server <- function(input, output, session, rv, prep_ok, sets, ctx, pdx, cfx, sn) {
  creds <- shiny::reactiveVal(list(api_key = "", sf_account = ""))
  av <- shiny::reactiveValues(
    cred_msg = NULL,
    nl_msg = NULL,
    sql_err = NULL,
    query_res = NULL,
    analyst_msg = NULL,
    used = FALSE
  )
  res <- shiny::reactiveVal(NULL)
  p_safe <- shiny::reactive(tryCatch(prep_ok(), error = function(e) NULL))

  shiny::observeEvent(rv$raw, {
    av$query_res <- NULL; av$sql_err <- NULL; av$nl_msg <- NULL; av$analyst_msg <- NULL
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$ai_provider, {
    prov <- input$ai_provider %||% "openai"
    def_m <- AI_DEFAULT_MODELS[[prov]] %||% ""
    shiny::updateTextInput(session, "ai_model", value = def_m)
    creds(list(api_key = "", sf_account = ""))
    shiny::updateTextInput(session, "ai_api_key", value = "")
    shiny::updateTextInput(session, "ai_sf_account", value = "")
    av$cred_msg <- NULL
  }, ignoreInit = TRUE)

  prov_state <- shiny::reactive({
    prov <- input$ai_provider %||% "openai"
    ai_provider_ready(prov, creds())
  })

  output$ai_header <- shiny::renderUI({
    p <- p_safe(); st <- prov_state()
    ds_txt <- if (is.null(p)) "Load a dataset in 1. Data & Setup to query or analyze it with AI."
              else sprintf("Active dataset: n = %s rows, %d columns, Y = %s", fmt_n(nrow(p$data)), ncol(p$data), p$y)
    htmltools::tags$div(class = "card gcard studio-card pm-head", "data-gloss" = "tab_ai_studio",
      htmltools::tags$div(class = "card-body",
        htmltools::tags$div(class = "pm-head-row",
          htmltools::tags$div(class = "pm-head-text",
            htmltools::tags$h3(class = "pm-h", "AI Studio ", info("tab_ai_studio")),
            htmltools::tags$p(class = "note pm-ytask", ds_txt)),
          htmltools::tags$div(class = "pm-nstrip",
            htmltools::tags$span(class = paste("pm-nchip", if (!isTRUE(st$ready)) "pm-nchip-off"),
              htmltools::tags$span(class = "pm-nchip-k", "AI Status"),
              htmltools::tags$b(if (isTRUE(st$ready)) "Ready" else "Setup / SQL mode"))))))
  })

  output$ai_cred_status <- shiny::renderUI({
    st <- prov_state()
    cls <- if (isTRUE(st$ready)) "ai-pill ai-pill-ok" else "ai-pill ai-pill-idle"
    htmltools::tags$div(
      htmltools::tags$label(class = "control-label", "Connection status"),
      htmltools::tags$div(class = cls, st$label))
  })

  output$ai_cred_inputs <- shiny::renderUI({
    prov <- input$ai_provider %||% "openai"
    env <- ai_env_status(prov)
    if (isTRUE(env$has_env)) return(NULL)
    key_lbl <- if (prov == "snowflake") "Snowflake PAT / Bearer token (session only)" else "API Key (password-masked, session only)"
    htmltools::tags$div(class = "ai-cred-row",
      if (prov == "snowflake") tinput(shiny::textInput("ai_sf_account", lab("Snowflake Account", "ai_sf_account"),
        value = shiny::isolate(creds()$sf_account %||% ""), placeholder = "e.g. xy12345.us-east-1", width = "100%"), "ai_sf_account"),
      tinput(shiny::passwordInput("ai_api_key", lab(key_lbl, "ai_api_key"), value = "", placeholder = "Paste key for this session only", width = "100%"), "ai_api_key"),
      htmltools::tags$div(class = "pm-fit-btns ai-cred-btns",
        pbtn("ai_cred_apply", "Apply (session only)", "ai_cred_apply"),
        sbtn("ai_cred_clear", "Clear key", "ai_cred_clear")))
  })

  shiny::observeEvent(input$ai_cred_apply, {
    k <- trimws(input$ai_api_key %||% "")
    acct <- trimws(input$ai_sf_account %||% "")
    prov <- input$ai_provider %||% "openai"
    if (prov == "snowflake" && (!nzchar(acct) || !nzchar(k))) {
      av$cred_msg <- "Enter both a Snowflake account identifier and a PAT/token."
      return()
    }
    if (!nzchar(k)) {
      av$cred_msg <- "Enter a key before clicking Apply."
      return()
    }
    creds(list(api_key = k, sf_account = acct))
    shiny::updateTextInput(session, "ai_api_key", value = "")
    av$cred_msg <- "Session-only credentials applied in memory (never saved or exported)."
  })

  shiny::observeEvent(input$ai_cred_clear, {
    creds(list(api_key = "", sf_account = ""))
    shiny::updateTextInput(session, "ai_api_key", value = "")
    shiny::updateTextInput(session, "ai_sf_account", value = "")
    av$cred_msg <- "Session credentials cleared from memory."
  })

  output$ai_cred_msg <- shiny::renderUI({
    if (!is.null(av$cred_msg)) htmltools::tags$p(class = "note ok pm-msg", av$cred_msg)
  })

  output$ai_setup_guide <- shiny::renderUI({
    st <- prov_state()
    if (isTRUE(st$ready)) return(NULL)
    pk <- ai_pkg_status()
    htmltools::tags$div(class = "card gcard ai-guide-card", "data-gloss" = "ai_setup_guide",
      htmltools::tags$div(class = "card-body",
        htmltools::tags$p(class = "pm-headline", "Getting started with AI Studio (no key configured yet)"),
        htmltools::tags$p(class = "note", "You can run preset or custom read-only SQL queries in Talk to Your Data right away. To enable plain-English chat and the streaming AI Analyst, configure one of the three supported providers above:"),
        if (!pk$ready) htmltools::tags$div(class = "alert alert-warning", role = "alert",
          "Optional AI packages (ellmer, shinychat, querychat) require R >= 4.1. Install from CRAN: install.packages(c('ellmer', 'shinychat', 'querychat', 'DBI', 'RSQLite'))."),
        bslib::layout_columns(col_widths = c(4, 4, 4),
          htmltools::tags$div(class = "ai-guide-box",
            htmltools::tags$b("OpenAI"),
            htmltools::tags$p(class = "note", "Set OPENAI_API_KEY on Posit / RStudio, or paste a session-only key above. Best for public or non-confidential demo datasets.")),
          htmltools::tags$div(class = "ai-guide-box",
            htmltools::tags$b("Claude (Anthropic)"),
            htmltools::tags$p(class = "note", "Set ANTHROPIC_API_KEY on Posit / RStudio, or paste a session-only key above. Great for clear executive summaries.")),
          htmltools::tags$div(class = "ai-guide-box",
            htmltools::tags$b("Snowflake Cortex (Recommended for internal data)"),
            htmltools::tags$p(class = "note", "Uses ellmer::chat_snowflake(). Auto-detects SNOWFLAKE_ACCOUNT on private Posit / RStudio, or accepts session-only account + PAT above.")))))
  })

  presets <- shiny::reactive({
    p <- p_safe(); if (is.null(p)) return(list())
    ai_preset_queries(p$data, y_col = p$y, table_name = "active_data")
  })

  output$ai_preset_btns <- shiny::renderUI({
    ps <- presets(); if (!length(ps)) return(NULL)
    htmltools::tags$div(class = "ai-preset-row",
      lapply(seq_along(ps), function(i) {
        shiny::actionButton(paste0("ai_preset_", i), ps[[i]]$label, class = "btn btn-sm btn-outline-primary")
      }))
  })

  run_and_log_sql <- function(sql_txt, label_txt = NULL) {
    p <- p_safe()
    if (is.null(p)) { av$sql_err <- "Load a dataset first."; return(invisible(NULL)) }
    out <- tryCatch(
      ai_run_sql(p$data, sql_txt, table_name = "active_data", small_n = sn()),
      error = function(e) structure(list(msg = conditionMessage(e)), class = "ai_err")
    )
    if (inherits(out, "ai_err")) {
      av$sql_err <- out$msg
      return(invisible(NULL))
    }
    av$sql_err <- NULL
    av$query_res <- out
    av$used <- TRUE
    res(out)
    code <- ai_query_rcode_lines(out$sql, table_name = "active_data", small_n = sn())
    lbl <- label_txt %||% substr(gsub("\\s+", " ", out$sql), 1, 60)
    rl_add(rv, "ai_query", "AI Studio SQL Query", lbl, code, "aiq", sub = paste0("run", (rv$run_seq %||% 0L) + 1L))
    invisible(out)
  }

  for (idx in 1:3) {
    local({
      i <- idx
      shiny::observeEvent(input[[paste0("ai_preset_", i)]], {
        ps <- presets()
        if (i <= length(ps)) {
          shiny::updateTextAreaInput(session, "ai_sql_text", value = ps[[i]]$sql)
          run_and_log_sql(ps[[i]]$sql, label_txt = ps[[i]]$label)
        }
      }, ignoreInit = TRUE)
    })
  }

  shiny::observeEvent(input$ai_sql_run, {
    run_and_log_sql(input$ai_sql_text %||% "")
  })

  shiny::observeEvent(input$ai_nl_run, {
    p <- p_safe()
    if (is.null(p)) { av$nl_msg <- "Load a dataset first."; return() }
    q <- trimws(input$ai_nl_question %||% "")
    if (!nzchar(q)) { av$nl_msg <- "Type a plain-English question first."; return() }
    st <- prov_state()
    if (!isTRUE(st$ready)) {
      av$nl_msg <- "Configure an LLM provider key above to translate plain-English questions into SQL (or use a preset SQL query below)."
      return()
    }
    sql_gen <- NULL
    shiny::withProgress(message = "Translating question to SQL", value = 0.4, {
      sql_gen <- tryCatch({
        ch <- ai_create_chat(input$ai_provider %||% "openai", model = input$ai_model,
                             system_prompt = ai_sql_system_prompt(p$data, "active_data"),
                             session_creds = creds())
        resp <- ch$chat(q)
        ai_extract_sql(resp)
      }, error = function(e) structure(list(msg = conditionMessage(e)), class = "ai_err"))
    })
    if (inherits(sql_gen, "ai_err")) {
      av$nl_msg <- paste("Could not generate SQL:", sql_gen$msg)
      return()
    }
    if (!nzchar(sql_gen)) { av$nl_msg <- "The model did not return a SQL query."; return() }
    shiny::updateTextAreaInput(session, "ai_sql_text", value = sql_gen)
    av$nl_msg <- "Generated SQL from your question and ran it against active_data."
    run_and_log_sql(sql_gen, label_txt = substr(q, 1, 60))
  })

  output$ai_nl_msg <- shiny::renderUI({
    if (!is.null(av$nl_msg)) htmltools::tags$p(class = "note pm-msg", av$nl_msg)
  })

  output$ai_sql_err <- shiny::renderUI({
    if (!is.null(av$sql_err)) htmltools::tags$div(class = "alert alert-warning pm-msg", role = "alert", av$sql_err)
  })

  output$ai_result_head <- shiny::renderUI({
    qr <- av$query_res
    if (is.null(qr)) return(htmltools::tags$p(class = "note", "Run a question or SQL query on the left to inspect results here."))
    if (isTRUE(qr$is_agg_summary)) {
      head_txt <- sprintf("%s summary group%s (total n = %s, %d column%s)",
                          fmt_n(qr$n), if (qr$n == 1L) "" else "s", fmt_n(qr$total_group_n),
                          length(qr$cols), if (length(qr$cols) == 1L) "" else "s")
      bdg_n <- if (isTRUE(qr$is_small)) qr$min_group_n else qr$total_group_n
      warn_ui <- if (isTRUE(qr$is_small)) {
        htmltools::tags$div(class = "alert alert-warning", role = "alert",
          htmltools::tags$strong("Very small group, results unreliable. "),
          sprintf("%d summary group%s %s fewer than %d rows (smallest group n = %s).",
                  qr$n_small_groups, if (qr$n_small_groups == 1L) "" else "s",
                  if (qr$n_small_groups == 1L) "has" else "have", sn(), fmt_n(qr$min_group_n)))
      } else NULL
    } else {
      head_txt <- sprintf("Returned %s row%s (%d column%s)",
                          fmt_n(qr$n), if (qr$n == 1L) "" else "s",
                          length(qr$cols), if (length(qr$cols) == 1L) "" else "s")
      bdg_n <- qr$n
      warn_ui <- if (isTRUE(qr$is_small)) {
        htmltools::tags$div(class = "alert alert-warning", role = "alert",
          htmltools::tags$strong("Very small group, results unreliable. "),
          sprintf("This query returned only %s row%s (below %d).", fmt_n(qr$n), if (qr$n == 1L) "" else "s", sn()))
      } else NULL
    }
    htmltools::tagList(
      htmltools::tags$p(class = "pm-headline", id = "ai_query_summary", head_txt, " ", n_badge(bdg_n, sn())),
      warn_ui,
      if (isTRUE(qr$truncated)) htmltools::tags$p(class = "note", sprintf("Showing the first %s of %s rows.", fmt_n(qr$n_shown), fmt_n(qr$n))))
  })

  output$ai_result_tbl <- DT::renderDT({
    qr <- av$query_res; shiny::req(qr)
    dt_opts(utils::head(qr$data, 500L), 10, data_cols = names(qr$data))
  })

  output$ai_dl_csv <- shiny::downloadHandler(
    filename = function() "ai_studio_query_result.csv",
    content = function(file) {
      qr <- av$query_res
      d <- if (!is.null(qr)) qr$data else data.frame(note = "Run a query first.")
      utils::write.csv(d, file, row.names = FALSE)
    }
  )
  shiny::outputOptions(output, "ai_dl_csv", suspendWhenHidden = FALSE)

  shiny::observeEvent(p_safe(), {
    p <- p_safe()
    ch <- if (is.null(p)) character(0) else wi_row_choices(p$data, max_rows = 1000L)
    sel <- if (length(ch)) unname(ch[1]) else character(0)
    shiny::updateSelectizeInput(session, "ai_row_idx", choices = ch, selected = sel, server = TRUE)
  }, ignoreNULL = FALSE)

  active_context <- shiny::reactive({
    p <- p_safe()
    s <- tryCatch(sets(), error = function(e) NULL)
    cx <- tryCatch(ctx(), error = function(e) NULL)
    ms <- tryCatch(pdx$res(), error = function(e) NULL)
    cf <- tryCatch(cfx$res(), error = function(e) NULL)
    ridx <- suppressWarnings(as.integer(input$ai_row_idx %||% 1L))
    ai_build_context(prep = p, sets = s, tree = rv$tree, ctx = cx, pm_models = ms, cf_res = cf,
                     row_idx = ridx, dataset_name = rv$file_name %||% rv$sample_label, small_n = sn())
  })

  output$ai_context_preview <- shiny::renderText(active_context())

  send_analyst_prompt <- function(prompt_text) {
    if (!ai_has_shinychat() || !ai_has_ellmer()) {
      av$analyst_msg <- "Install ellmer and shinychat from CRAN (R >= 4.1) to use the AI Analyst."
      return(invisible(NULL))
    }
    st <- prov_state()
    if (!isTRUE(st$ready)) {
      av$analyst_msg <- "Configure an LLM provider key above to chat with the AI Analyst."
      return(invisible(NULL))
    }
    av$analyst_msg <- NULL
    ctx_txt <- active_context()
    tryCatch({
      ch <- ai_create_chat(input$ai_provider %||% "openai", model = input$ai_model,
                           system_prompt = ai_analyst_system_prompt(ctx_txt),
                           session_creds = creds())
      stream <- ch$stream_async(prompt_text)
      shinychat::chat_append("ai_chat", stream, session = session)
      av$used <- TRUE
      res(list(at = Sys.time()))
    }, error = function(e) {
      av$analyst_msg <- paste("AI Analyst error:", conditionMessage(e))
    })
  }

  shiny::observeEvent(input$ai_chat_user_input, {
    q <- trimws(input$ai_chat_user_input %||% "")
    if (nzchar(q)) send_analyst_prompt(q)
  })

  shiny::observeEvent(input$ai_chip_exec, {
    pr <- ai_prompt_chip("exec_takeaway")
    if (ai_has_shinychat()) shinychat::chat_append_message("ai_chat", list(role = "user", content = "Draft an Executive Takeaway (Executive Summary -> What / So What / Now What)"), session = session)
    send_analyst_prompt(pr)
  })

  shiny::observeEvent(input$ai_chip_models, {
    pr <- ai_prompt_chip("compare_models")
    if (ai_has_shinychat()) shinychat::chat_append_message("ai_chat", list(role = "user", content = "Compare fitted models & caveats"), session = session)
    send_analyst_prompt(pr)
  })

  shiny::observeEvent(input$ai_chip_next, {
    pr <- ai_prompt_chip("next_steps")
    if (ai_has_shinychat()) shinychat::chat_append_message("ai_chat", list(role = "user", content = "Suggest next analysis steps"), session = session)
    send_analyst_prompt(pr)
  })

  shiny::observeEvent(input$ai_chip_row, {
    ridx <- suppressWarnings(as.integer(input$ai_row_idx %||% 1L))
    pr <- ai_prompt_chip("explain_row", row_idx = ridx)
    if (ai_has_shinychat()) shinychat::chat_append_message("ai_chat", list(role = "user", content = sprintf("Explain prediction for Row #%d", ridx)), session = session)
    send_analyst_prompt(pr)
  })

  output$ai_analyst_msg <- shiny::renderUI({
    if (!is.null(av$analyst_msg)) htmltools::tags$div(class = "alert alert-warning pm-msg", role = "alert", av$analyst_msg)
  })

  list(res = res, creds = creds, prov_state = prov_state)
}
