# Decision Tree Pro v2.1: UI of Group 6 — AI Studio (AT43).
# Computations in R/ai_studio.R, server in R/server_ai_studio.R. Every control carries a glossary tooltip.

AI_SECTIONS <- c("Talk to Your Data (SQL)" = "talk", "In-App AI Analyst" = "analyst")

ai_studio_ui <- function() {
  cp <- function(cond, ...) shiny::conditionalPanel(cond, ...)
  chat_widget <- if (ai_has_shinychat()) {
    shinychat::chat_ui("ai_chat", placeholder = "Ask the AI Analyst about your dataset, tree, or models...", height = "430px")
  } else {
    htmltools::tags$div(class = "alert alert-warning", role = "alert",
      "Install shinychat and ellmer from CRAN (R >= 4.1) to enable streaming chat: install.packages(c('ellmer', 'shinychat')).")
  }

  htmltools::tagList(
    shiny::uiOutput("ai_header"),
    gcard("LLM Provider & Session Credentials", "ai_provider_card", class = "ai-prov-card",
      bslib::layout_columns(col_widths = c(4, 4, 4),
        tinput(shiny::selectInput("ai_provider", lab("Provider", "ai_provider"), choices = AI_PROVIDERS, selected = "openai", width = "100%", selectize = FALSE), "ai_provider"),
        tinput(shiny::textInput("ai_model", lab("Model name (optional)", "ai_model"), value = AI_DEFAULT_MODELS[["openai"]], width = "100%"), "ai_model"),
        htmltools::tags$div(class = "ai-status-box", shiny::uiOutput("ai_cred_status"))),
      shiny::uiOutput("ai_cred_inputs"),
      shiny::uiOutput("ai_cred_msg")),

    shiny::uiOutput("ai_setup_guide"),

    htmltools::tags$div(class = "pm-seg-wrap", role = "tablist",
      tinput(shiny::radioButtons("ai_section", NULL, choices = AI_SECTIONS, selected = "talk", inline = TRUE), "ai_section")),

    cp("input.ai_section == 'talk'",
      bslib::layout_columns(col_widths = c(5, 7), class = "pm-train ai-layout",
        htmltools::tags$div(class = "ai-left",
          gcard("Ask your data in plain English", "ai_talk_ask", class = "pm-controls-card",
            tinput(shiny::textAreaInput("ai_nl_question", lab("Question", "ai_nl_question"), value = "", rows = 3, width = "100%",
              placeholder = "e.g. What is the attrition rate and count by Department and OverTime?"), "ai_nl_question"),
            htmltools::tags$div(class = "pm-fit-btns",
              pbtn("ai_nl_run", "Ask & Query Data", "ai_nl_run", "▶")),
            shiny::uiOutput("ai_nl_msg"),
            htmltools::tags$hr(class = "ai-hr"),
            htmltools::tags$p(class = "note", htmltools::tags$b("Try a preset SQL query (works even without an API key):")),
            shiny::uiOutput("ai_preset_btns")),
          gcard("Generated SQL (read-only SELECT)", "ai_sql_card", class = "pm-controls-card",
            tinput(shiny::textAreaInput("ai_sql_text", lab("SQL query on table active_data", "ai_sql_text"), value = "SELECT * FROM active_data LIMIT 15", rows = 4, width = "100%"), "ai_sql_text"),
            htmltools::tags$div(class = "pm-fit-btns",
              sbtn("ai_sql_run", "Run SQL", "ai_sql_run")),
            shiny::uiOutput("ai_sql_err"))),
        htmltools::tags$div(class = "pm-results ai-results",
          gcard("Query result", "ai_sql_result",
            shiny::uiOutput("ai_result_head"),
            DT::DTOutput("ai_result_tbl"),
            htmltools::tags$div(class = "pm-dl",
              tinput(shiny::downloadButton("ai_dl_csv", "Download result CSV", class = "btn-primary btn-lg-touch"), "ai_dl_csv"))),
          gcard("Keep in mind (Privacy & Verification)", "ai_privacy",
            htmltools::tags$ul(class = "note cf-caveat-list",
              htmltools::tags$li(htmltools::tags$b("Data privacy: "), "Plain-English prompts and schema summaries are sent to your chosen LLM provider. Do not send confidential data to public APIs; use Snowflake Cortex or a private Posit deployment for internal data."),
              htmltools::tags$li(htmltools::tags$b("Session-only keys: "), "Keys typed here live in memory for this session only — never saved to disk, never logged, and never exported to R Code."),
              htmltools::tags$li(htmltools::tags$b("Verify results: "), "Always inspect the generated SQL and verify counts (n) before acting on a query.")))))),

    cp("input.ai_section == 'analyst'",
      bslib::layout_columns(col_widths = c(4, 8), class = "pm-train ai-layout",
        htmltools::tags$div(class = "ai-left",
          gcard("One-click prompt chips", "ai_chips", class = "pm-controls-card",
            htmltools::tags$div(class = "ai-chip-stack",
              pbtn("ai_chip_exec", "Draft Executive Takeaway", "ai_chip_exec"),
              sbtn("ai_chip_models", "Compare Fitted Models & Caveats", "ai_chip_models"),
              sbtn("ai_chip_next", "Suggest Next Analysis Steps", "ai_chip_next")),
            htmltools::tags$hr(class = "ai-hr"),
            tinput(shiny::selectizeInput("ai_row_idx", lab("Row to explain", "ai_row_idx"), choices = NULL, width = "100%",
              options = list(placeholder = "Search by row # or ID")), "ai_row_idx"),
            htmltools::tags$div(class = "pm-fit-btns",
              sbtn("ai_chip_row", "Explain Selected Row's Prediction", "ai_chip_row")),
            shiny::uiOutput("ai_analyst_msg")),
          gcard("Active context sent to AI", "ai_context_card",
            htmltools::tags$details(
              htmltools::tags$summary(class = "note", "Inspect exact summary sent (never includes secrets)"),
              htmltools::tags$pre(class = "ai-ctx-pre", shiny::textOutput("ai_context_preview"))))),
        htmltools::tags$div(class = "pm-results ai-results",
          gcard("AI Analyst chat (streaming)", "ai_chat_card",
            chat_widget),
          gcard("Keep in mind (Privacy & Verification)", "ai_privacy_analyst",
            htmltools::tags$ul(class = "note cf-caveat-list",
              htmltools::tags$li(htmltools::tags$b("Data privacy: "), "Prompts, selected context summaries, plus the currently selected row are sent to your chosen LLM provider. Use Snowflake Cortex or a private Posit server for confidential internal data."),
              htmltools::tags$li(htmltools::tags$b("Always verify AI text: "), "Treat AI narratives as a first draft and verify every metric, percentage, and sample size (n) against the app's own tables and charts."))))))
  )
}
