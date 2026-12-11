# Decision Tree Pro v1.5: UI for the Indirect Effects tab (AT39). Computations live in R/indirect_effects.R,
# the server in R/server_indirect.R. Every control carries a glossary tooltip.

IE_METHODS <- c("Classic regression + Sobel test" = "sobel", "Bootstrap causal mediation (mediation)" = "mediation", "Path analysis / SEM (lavaan)" = "lavaan")

ie_dl_btn <- function(id, fmt, key) htmltools::tags$button(type = "button", id = id, class = "btn btn-sm btn-outline-primary gtip ie-dl", "data-fmt" = fmt, "data-gloss" = key, "data-bs-title" = gloss(key), toupper(fmt))

tab_indirect <- function() {
  sel <- function(id, label, key, multiple = FALSE) tinput(shiny::selectizeInput(id, lab(label, key), choices = NULL, multiple = multiple, width = "100%",
    options = if (multiple) list(plugins = list("remove_button")) else list()), key)
  bslib::nav_panel(step_title(tab_no("indirect"), "Indirect effects", "Indirect", icon = "mediation", gloss_key = "tab_indirect"), value = "indirect",
    htmltools::tags$div(class = "full-data-label", shiny::uiOutput("ie_n_label", inline = TRUE)),
    bslib::layout_columns(col_widths = c(4, 8),
      gcard("Model", "ie_controls", class = "ie-controls-card",
        tinput(shiny::radioButtons("ie_method", lab("Method", "ie_method"), choices = IE_METHODS, selected = "sobel", width = "100%"), "ie_method"),
        sel("ie_x", "Predictor (X)", "ie_x"),
        shiny::conditionalPanel("input.ie_method != 'lavaan'", sel("ie_m", "Mediator (M)", "ie_m")),
        shiny::conditionalPanel("input.ie_method == 'lavaan'", sel("ie_ms", "Mediators (M, one or more)", "ie_ms", multiple = TRUE),
          shiny::conditionalPanel("input.ie_ms && input.ie_ms.length > 1",
            tinput(shiny::radioButtons("ie_mode", lab("Mediator structure", "ie_mode"), choices = c(Parallel = "parallel", Serial = "serial"), selected = "parallel", inline = TRUE), "ie_mode"))),
        sel("ie_y", "Outcome (Y)", "ie_y"),
        sel("ie_covs", "Control variables (optional)", "ie_covs", multiple = TRUE),
        shiny::uiOutput("ie_events_ui"),
        shiny::conditionalPanel("input.ie_method == 'mediation'",
          htmltools::tags$div(class = "inline-ctrls",
            tinput(shiny::numericInput("ie_sims", lab("Bootstrap sims", "ie_sims"), value = 500, min = 50, max = IE_MAX_SIMS, step = 50, width = "150px"), "ie_sims"),
            tinput(shiny::numericInput("ie_seed", lab("Seed", "ie_seed"), value = 2026, min = 1, step = 1, width = "130px"), "ie_seed"))),
        shiny::conditionalPanel("input.ie_method == 'lavaan'",
          tinput(shiny::radioButtons("ie_ci", lab("CI method", "ie_ci"), choices = c(Standard = "standard", Bootstrap = "bootstrap"), selected = "standard", inline = TRUE), "ie_ci"),
          shiny::conditionalPanel("input.ie_ci == 'bootstrap'",
            htmltools::tags$div(class = "inline-ctrls",
              tinput(shiny::numericInput("ie_boot", lab("Bootstrap sims", "ie_boot"), value = 200, min = 50, max = IE_MAX_BOOT_LAVAAN, step = 50, width = "150px"), "ie_boot"),
              tinput(shiny::numericInput("ie_seed2", lab("Seed", "ie_seed"), value = 2026, min = 1, step = 1, width = "130px"), "ie_seed")))),
        pbtn("ie_run", "Run indirect effects", "ie_run", "\u25B6"),
        shiny::uiOutput("ie_sample_hint")),
      htmltools::tags$div(class = "ie-results",
        shiny::uiOutput("ie_takeaway"),
        htmltools::tags$div(class = "card gcard ie-diagram-card", "data-gloss" = "ie_diagram",
          htmltools::tags$div(class = "card-header ie-card-head", htmltools::tags$span(class = "card-title-text", "Path diagram"), info("ie_diagram"),
            htmltools::tags$span(class = "ie-dl-btns", ie_dl_btn("ie_dl_svg", "svg", "ie_dl_svg"), ie_dl_btn("ie_dl_png", "png", "ie_dl_png"))),
          htmltools::tags$div(class = "card-body", shiny::uiOutput("ie_diagram"))),
        gcard("Effect decomposition", "ie_decomp", shiny::plotOutput("ie_decomp_plot", height = "auto")),
        gcard("Tables and fit", "ie_tables", shiny::uiOutput("ie_tables")))))
}
