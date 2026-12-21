# Decision Tree Pro v2.2: UI of AI Summary Tab (AT46 — under Group 6: AI Studio).
# Computations in R/ai_summary.R, server in R/server_ai_summary.R. Every control carries a glossary tooltip.

ai_summary_ui <- function() {
  htmltools::tagList(
    shiny::uiOutput("ais_header"),

    bslib::layout_columns(
      col_widths = c(5, 7),

      # Left column: OpenAI key & report options + Included Completed Sections checklist + Digest preview
      htmltools::tagList(
        gcard("OpenAI Configuration & Report Options", "ais_key_card",
          shiny::uiOutput("ais_key_status"),
          shiny::uiOutput("ais_key_inputs"),
          shiny::uiOutput("ais_key_msg"),
          bslib::layout_columns(
            col_widths = c(6, 6),
            tinput(shiny::selectInput("ais_model", lab("OpenAI Model", "ais_model"), AIS_MODELS, selected = "gpt-4.1", width = "100%"), "ais_model"),
            tinput(shiny::selectInput("ais_length", lab("Target Report Length", "ais_length"), AIS_LENGTHS, selected = "2", width = "100%"), "ais_length")
          ),
          shiny::conditionalPanel(
            "input.ais_model == '__custom__'",
            tinput(shiny::textInput("ais_custom_model", lab("Custom OpenAI Model ID", "ais_custom_model"), value = "", placeholder = "e.g. gpt-4.1-nano or o4-mini", width = "100%"), "ais_custom_model")
          ),
          tinput(shiny::textAreaInput("ais_org_context", lab("Organization / Audience Context (optional)", "ais_org_context"),
            value = "", rows = 2, width = "100%",
            placeholder = "e.g. Executive HR & Operations leadership reviewing Q4 retention drivers"), "ais_org_context"),
          htmltools::tags$div(class = "ais-gen-row",
            pbtn("ais_generate", "Generate Executive AI Summary", "ais_generate", "\u2728"),
            shiny::uiOutput("ais_gen_msg"))
        ),

        gcard("Included Completed Sections", "ais_sections_card",
          shiny::uiOutput("ais_sections_ui"),
          htmltools::tags$details(class = "ais-digest-details", id = "ais-digest-details",
            htmltools::tags$summary(lab("Preview data sent to OpenAI (aggregated summaries only — zero raw PII)", "ais_digest_preview")),
            shiny::verbatimTextOutput("ais_digest_preview_txt"))
        )
      ),

      # Right column: Setup guide (when no key) or Executive Report Card + Export actions
      htmltools::tagList(
        shiny::uiOutput("ais_setup_card"),
        gcard("Executive AI Summary (I/O Psychology Perspective)", "ais_report_card",
          shiny::uiOutput("ais_export_bar"),
          shiny::uiOutput("ais_report_body"),
          htmltools::tags$div(class = "ais-privacy-note", "data-gloss" = "ais_privacy",
            htmltools::tags$b("Keep in mind: "),
            "Only aggregated session metrics and summaries (never raw row-level records or PII) are sent to OpenAI. ",
            "API keys live only in memory for this session and are never saved to disk, logged, or exported. ",
            "Always verify narrative takeaways against the live numbers in Decision Tree Pro before sharing externally.")
        )
      )
    )
  )
}
