# Decision Tree Pro v2.1: UI of the Interactive What-If Simulator (AT45), under "5. Predictive & Discovery".
# Computations live in R/what_if.R, server in R/server_what_if.R. Every control carries a glossary tooltip.

wi_studio_ui <- function() {
  htmltools::tagList(
    shiny::uiOutput("wi_header"),
    shiny::uiOutput("wi_empty_state"),
    shiny::uiOutput("wi_body_wrap")
  )
}
