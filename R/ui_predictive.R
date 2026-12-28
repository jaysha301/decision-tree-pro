# Decision Tree Pro v2.0: UI of the Predictive Modeling Studio (AT42), in "5. Predictive & Discovery".
# Computations live in R/predictive.R, the server in R/server_predictive.R. Every control carries a glossary tooltip.

PM_ALGO_CHOICES <- c("Random forest" = "rf", "XGBoost" = "xgb", "Decision tree" = "tree", "Logistic / linear regression" = "reg")
PM_SECTIONS <- c("Train & evaluate" = "train", "Model comparison" = "compare", "Score a new dataset" = "score", "Explainability (SHAP)" = "shap")

pm_studio_ui <- function() {
  num <- function(id, label, key, value, min, max, step) tinput(shiny::numericInput(id, lab(label, key), value = value, min = min, max = max, step = step, width = "100%"), key)
  cp <- function(cond, ...) shiny::conditionalPanel(cond, ...)
  htmltools::tagList(
    htmltools::tags$div(class = "pm-seg-wrap", role = "tablist", tinput(shiny::radioButtons("pm_section", NULL, choices = PM_SECTIONS, selected = "train", inline = TRUE), "pm_section")),
    cp("input.pm_section == 'train'",
      bslib::layout_columns(col_widths = c(4, 8), class = "pm-train",
        gcard("Model", "pm_controls", class = "pm-controls-card",
          tinput(shiny::radioButtons("pm_algo", lab("Technique", "pm_algo"), choices = PM_ALGO_CHOICES, selected = "rf", width = "100%"), "pm_algo"),
          cp("input.pm_algo == 'rf'", htmltools::tags$div(class = "pm-grid",
            num("pm_rf_trees", "Number of trees", "pm_rf_trees", 500, 50, 3000, 50),
            num("pm_rf_mtry", "Predictors per split (0 = auto)", "pm_rf_mtry", 0, 0, 500, 1),
            num("pm_rf_min_node", "Minimum leaf size (0 = auto)", "pm_rf_min_node", 0, 0, 500, 1),
            tinput(shiny::selectInput("pm_rf_imp", lab("Importance type", "pm_rf_imp"), choices = c(Permutation = "permutation", Impurity = "impurity"), width = "100%"), "pm_rf_imp"))),
          cp("input.pm_algo == 'xgb'", htmltools::tags$div(class = "pm-grid",
            num("pm_xgb_nrounds", "Boosting rounds", "pm_xgb_nrounds", 150, 10, 3000, 10),
            num("pm_xgb_depth", "Maximum tree depth", "pm_xgb_depth", 4, 1, 15, 1),
            num("pm_xgb_eta", "Learning rate (eta)", "pm_xgb_eta", 0.1, 0.01, 1, 0.01),
            num("pm_xgb_subsample", "Row sample per tree", "pm_xgb_subsample", 1, 0.3, 1, 0.05)),
            shiny::uiOutput("pm_xgb_note")),
          cp("input.pm_algo == 'tree'", htmltools::tags$div(class = "pm-grid",
            num("pm_tree_cp", "Complexity (cp)", "pm_tree_cp", 0.01, 0, 0.5, 0.001),
            num("pm_tree_depth", "Maximum depth", "pm_tree_depth", 5, 1, 30, 1),
            num("pm_tree_minbucket", "Minimum leaf size", "pm_tree_minbucket", 10, 1, 500, 1))),
          cp("input.pm_algo == 'reg'", shiny::uiOutput("pm_reg_note")),
          cp("input.pm_algo == 'rf' || input.pm_algo == 'xgb'", num("pm_seed", "Random seed", "pm_seed", 2026, 1, 1e6, 1)),
          htmltools::tags$div(class = "pm-cv",
            tinput(shiny::checkboxInput("pm_cv", lab("Add k-fold cross-validation on Training", "pm_cv"), FALSE), "pm_cv"),
            cp("input.pm_cv", num("pm_cv_k", "Number of folds (k)", "pm_cv_k", 5, 3, 10, 1))),
          htmltools::tags$div(class = "pm-fit-btns", pbtn("pm_fit", "Fit model", "pm_fit", "\u25B6"), sbtn("pm_fit_all", "Fit all 4 models", "pm_fit_all")),
          shiny::uiOutput("pm_fit_msg")),
        htmltools::tags$div(class = "pm-results",
          shiny::uiOutput("pm_view_ui"),
          shiny::uiOutput("pm_takeaway"),
          gcard("Metrics: Training, Validation and Test", "pm_metrics", shiny::uiOutput("pm_metrics")),
          shiny::uiOutput("pm_diag"),
          gcard("Variable importance", "pm_importance", shiny::plotOutput("pm_imp_plot", height = "auto"))))),
    cp("input.pm_section == 'compare'",
      htmltools::tags$div(class = "pm-compare",
        gcard("Model comparison leaderboard", "pm_board", shiny::uiOutput("pm_board")),
        bslib::layout_columns(col_widths = c(7, 5),
          gcard("Metric comparison", "pm_board_plot", shiny::plotOutput("pm_board_plot", height = "auto")),
          gcard("ROC curves of all models", "pm_roc_models", shiny::uiOutput("pm_roc_models_ui"))))),
    cp("input.pm_section == 'shap'", pm_shap_ui()),
    cp("input.pm_section == 'score'",
      bslib::layout_columns(col_widths = c(4, 8), class = "pm-score",
        gcard("New data", "pm_new_data", class = "pm-score-card",
          tinput(shiny::fileInput("pm_new_file", lab("New file (CSV or Excel)", "pm_new_file"), accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls"), width = "100%",
            buttonLabel = "Browse", placeholder = "No file chosen"), "pm_new_file"),
          tinput(shiny::selectInput("pm_score_model", lab("Model for scoring", "pm_score_model"), choices = character(0), width = "100%", selectize = FALSE), "pm_score_model"),
          pbtn("pm_score_run", "Score the file", "pm_score_run", "\u25B6"),
          shiny::uiOutput("pm_score_hint")),
        htmltools::tags$div(class = "pm-score-results",
          shiny::uiOutput("pm_schema"),
          gcard("Scored rows", "pm_scored", shiny::uiOutput("pm_scored_head"), DT::DTOutput("pm_scored_tbl"),
            htmltools::tags$div(class = "pm-dl", tinput(shiny::downloadButton("pm_dl_scored", "Download scored CSV", class = "btn-primary btn-lg-touch"), "pm_dl_scored")))))))
}
