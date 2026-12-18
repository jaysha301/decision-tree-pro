# Decision Tree Pro v2.1: UI of Causal Forest (AT44), under "5. Predictive & Discovery".
# Computations live in R/causal_forest.R, server in R/server_causal_forest.R. Every control carries a glossary tooltip.

cf_studio_ui <- function() {
  htmltools::tagList(
    shiny::uiOutput("cf_header"),
    bslib::layout_columns(col_widths = c(4, 8), class = "pm-train cf-layout",
      gcard("Causal Forest setup", "cf_controls", class = "pm-controls-card",
        shiny::uiOutput("cf_grf_note"),
        tinput(shiny::selectInput("cf_w", lab("Binary treatment (W)", "cf_w"), choices = character(0), width = "100%", selectize = FALSE), "cf_w"),
        shiny::uiOutput("cf_w_treated_ui"),
        tinput(shiny::selectInput("cf_y", lab("Outcome (Y)", "cf_y"), choices = character(0), width = "100%", selectize = FALSE), "cf_y"),
        shiny::uiOutput("cf_y_event_ui"),
        tinput(shiny::selectizeInput("cf_x", lab("Covariates to control for (X)", "cf_x"), choices = character(0), multiple = TRUE, width = "100%",
          options = list(plugins = list("remove_button"), placeholder = "Select covariates")), "cf_x"),
        htmltools::tags$div(class = "pm-grid",
          tinput(shiny::numericInput("cf_trees", lab("Number of trees", "cf_trees"), value = 1000, min = 200, max = 4000, step = 100, width = "100%"), "cf_trees"),
          tinput(shiny::numericInput("cf_seed", lab("Random seed", "cf_seed"), value = 42, min = 1, max = 1e6, step = 1, width = "100%"), "cf_seed")),
        htmltools::tags$div(class = "pm-fit-btns", pbtn("cf_run", "Run Causal Forest", "cf_run", "▶")),
        shiny::uiOutput("cf_msg")),
      htmltools::tags$div(class = "pm-results cf-results",
        shiny::uiOutput("cf_takeaway"),
        gcard("Estimated treatment effect (CATE) distribution", "cf_cate_plot", shiny::plotOutput("cf_cate_plot", height = "340px")),
        gcard("Subgroup responsiveness profile", "cf_subgroups", shiny::uiOutput("cf_subgroups_ui")),
        gcard("Heterogeneity variable importance", "cf_importance", shiny::plotOutput("cf_imp_plot", height = "340px")),
        gcard("Keep in mind (causal assumptions)", "cf_caveats",
          htmltools::tags$ul(class = "note cf-caveat-list",
            htmltools::tags$li(htmltools::tags$b("Unconfoundedness: "), "An observational causal forest assumes all important confounders that affect both treatment (W) and outcome (Y) are included in covariates (X). Unmeasured confounders can bias both ATE and subgroup effects."),
            htmltools::tags$li(htmltools::tags$b("Overlap (positivity): "), "Treated and control rows must overlap in their covariate profiles. If some types of rows are almost always treated or never treated, estimates for those profiles are extrapolations."),
            htmltools::tags$li(htmltools::tags$b("Exploratory subgroups: "), "High- and low-responder quartiles show where treatment effects appear largest in this dataset; validate key subgroups in a controlled experiment before making high-stakes decisions."))))))
}
