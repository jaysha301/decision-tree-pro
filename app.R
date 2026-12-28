# Decision Tree Pro v1.1: JMP-style classification and regression trees for any Y.
# Run with shiny::runApp(). Packages: see install.R.
library(shiny)
library(magrittr)
for (f in c("glossary.R", "data_prep.R", "partition_sets.R", "engine.R", "algos.R", "metrics.R", "dominance.R",
            "regression_lmg.R", "hier.R", "indirect_effects.R", "predictive.R", "shap_explain.R", "project_io.R", "causal_forest.R", "what_if.R", "ai_studio.R", "ai_summary.R", "eda.R", "explore_plots.R", "autodash.R", "othermethods.R", "profiler.R", "export.R", "samples.R", "rcode.R", "ui_helpers.R", "ui_indirect.R", "ui_predictive.R", "ui_causal_forest.R", "ui_what_if.R", "ui_ai_studio.R", "ui_ai_summary.R", "ui_main.R", "server.R", "server_hier_eda.R", "server_autodash.R", "server_othermethods.R", "server_indirect.R", "server_predictive.R", "server_causal_forest.R", "server_what_if.R", "server_ai_studio.R", "server_ai_summary.R")) {
  source(file.path("R", f), local = TRUE)
}
options(shiny.maxRequestSize = 50 * 1024^2)
shinyApp(ui = app_ui(), server = app_server)
