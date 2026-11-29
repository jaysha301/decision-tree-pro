# Decision Tree Pro v1.0: JMP-style classification and regression trees for any Y.
# Run with shiny::runApp(). Packages: see install.R.
library(shiny)
library(magrittr)
for (f in c("glossary.R", "data_prep.R", "partition_sets.R", "engine.R", "metrics.R", "dominance.R",
            "regression_lmg.R", "profiler.R", "export.R", "samples.R", "ui_helpers.R", "ui_main.R", "server.R")) {
  source(file.path("R", f), local = TRUE)
}
options(shiny.maxRequestSize = 50 * 1024^2)
shinyApp(ui = app_ui(), server = app_server)
