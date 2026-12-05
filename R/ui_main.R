# Decision Tree Pro: page layout. Every control carries a glossary tooltip.

app_theme <- function() {
  # v1.3 premium light theme: warm white canvas, navy accent, system UI type (no web-font download).
  bslib::bs_theme(version = 5, bg = "#FFFFFF", fg = "#1E2A38", primary = "#1F3A5F", secondary = "#5F6368",
                  success = "#1F3A5F", info = "#1F3A5F", warning = "#8A5A00", danger = "#A4262C",
                  base_font = bslib::font_collection("Inter", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
                  heading_font = bslib::font_collection("Inter", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
                  "border-color" = "#E3E7EC", "body-secondary-color" = "#5F6368", "font-size-base" = "0.94rem",
                  "border-radius" = "0.6rem", "border-radius-sm" = "0.45rem", "border-radius-lg" = "0.9rem", "body-bg" = "#F6F7F9")
}

asset_tags <- function() {
  if (exists("INLINE_CSS", inherits = TRUE)) htmltools::tagList(htmltools::tags$style(htmltools::HTML(INLINE_CSS)), htmltools::tags$script(htmltools::HTML(INLINE_JS)))
  else htmltools::tagList(htmltools::tags$link(rel = "stylesheet", href = "app.css"), htmltools::tags$script(src = "app.js"))
}

# Step-bar icons are Bootstrap Icons v1.11.3 (MIT). Bundled source and the license are in www/icons/.
# They are inlined here so the single-file build does not need that folder at run time.
STEP_ICONS <- list(
  "table" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M0 2a2 2 0 0 1 2-2h12a2 2 0 0 1 2 2v12a2 2 0 0 1-2 2H2a2 2 0 0 1-2-2zm15 2h-4v3h4zm0 4h-4v3h4zm0 4h-4v3h3a1 1 0 0 0 1-1zm-5 3v-3H6v3zm-5 0v-3H1v2a1 1 0 0 0 1 1zm-4-4h4V8H1zm0-4h4V4H1zm5-3v3h4V4zm4 4H6v3h4z\"/></svg>",
  "layout-split" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M0 3a2 2 0 0 1 2-2h12a2 2 0 0 1 2 2v10a2 2 0 0 1-2 2H2a2 2 0 0 1-2-2zm8.5-1v12H14a1 1 0 0 0 1-1V3a1 1 0 0 0-1-1zm-1 0H2a1 1 0 0 0-1 1v10a1 1 0 0 0 1 1h5.5z\"/></svg>",
  "diagram-3" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path fill-rule=\"evenodd\" d=\"M6 3.5A1.5 1.5 0 0 1 7.5 2h1A1.5 1.5 0 0 1 10 3.5v1A1.5 1.5 0 0 1 8.5 6v1H14a.5.5 0 0 1 .5.5v1a.5.5 0 0 1-1 0V8h-5v.5a.5.5 0 0 1-1 0V8h-5v.5a.5.5 0 0 1-1 0v-1A.5.5 0 0 1 2 7h5.5V6A1.5 1.5 0 0 1 6 4.5zM8.5 5a.5.5 0 0 0 .5-.5v-1a.5.5 0 0 0-.5-.5h-1a.5.5 0 0 0-.5.5v1a.5.5 0 0 0 .5.5zM0 11.5A1.5 1.5 0 0 1 1.5 10h1A1.5 1.5 0 0 1 4 11.5v1A1.5 1.5 0 0 1 2.5 14h-1A1.5 1.5 0 0 1 0 12.5zm1.5-.5a.5.5 0 0 0-.5.5v1a.5.5 0 0 0 .5.5h1a.5.5 0 0 0 .5-.5v-1a.5.5 0 0 0-.5-.5zm4.5.5A1.5 1.5 0 0 1 7.5 10h1a1.5 1.5 0 0 1 1.5 1.5v1A1.5 1.5 0 0 1 8.5 14h-1A1.5 1.5 0 0 1 6 12.5zm1.5-.5a.5.5 0 0 0-.5.5v1a.5.5 0 0 0 .5.5h1a.5.5 0 0 0 .5-.5v-1a.5.5 0 0 0-.5-.5zm4.5.5a1.5 1.5 0 0 1 1.5-1.5h1a1.5 1.5 0 0 1 1.5 1.5v1a1.5 1.5 0 0 1-1.5 1.5h-1a1.5 1.5 0 0 1-1.5-1.5zm1.5-.5a.5.5 0 0 0-.5.5v1a.5.5 0 0 0 .5.5h1a.5.5 0 0 0 .5-.5v-1a.5.5 0 0 0-.5-.5z\"/></svg>",
  "graph-up" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path fill-rule=\"evenodd\" d=\"M0 0h1v15h15v1H0zm14.817 3.113a.5.5 0 0 1 .07.704l-4.5 5.5a.5.5 0 0 1-.74.037L7.06 6.767l-3.656 5.027a.5.5 0 0 1-.808-.588l4-5.5a.5.5 0 0 1 .758-.06l2.609 2.61 4.15-5.073a.5.5 0 0 1 .704-.07\"/></svg>",
  "bullseye" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M8 15A7 7 0 1 1 8 1a7 7 0 0 1 0 14m0 1A8 8 0 1 0 8 0a8 8 0 0 0 0 16\"/><path d=\"M8 13A5 5 0 1 1 8 3a5 5 0 0 1 0 10m0 1A6 6 0 1 0 8 2a6 6 0 0 0 0 12\"/><path d=\"M8 11a3 3 0 1 1 0-6 3 3 0 0 1 0 6m0 1a4 4 0 1 0 0-8 4 4 0 0 0 0 8\"/><path d=\"M9.5 8a1.5 1.5 0 1 1-3 0 1.5 1.5 0 0 1 3 0\"/></svg>",
  "bar-chart" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M4 11H2v3h2zm5-4H7v7h2zm5-5v12h-2V2zm-2-1a1 1 0 0 0-1 1v12a1 1 0 0 0 1 1h2a1 1 0 0 0 1-1V2a1 1 0 0 0-1-1zM6 7a1 1 0 0 1 1-1h2a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H7a1 1 0 0 1-1-1zm-5 4a1 1 0 0 1 1-1h2a1 1 0 0 1 1 1v3a1 1 0 0 1-1 1H2a1 1 0 0 1-1-1z\"/></svg>",
  "layers" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M8.235 1.559a.5.5 0 0 0-.47 0l-7.5 4a.5.5 0 0 0 0 .882L3.188 8 .264 9.559a.5.5 0 0 0 0 .882l7.5 4a.5.5 0 0 0 .47 0l7.5-4a.5.5 0 0 0 0-.882L12.813 8l2.922-1.559a.5.5 0 0 0 0-.882zm3.515 7.008L14.438 10 8 13.433 1.562 10 4.25 8.567l3.515 1.874a.5.5 0 0 0 .47 0zM8 9.433 1.562 6 8 2.567 14.438 6z\"/></svg>",
  "search" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M11.742 10.344a6.5 6.5 0 1 0-1.397 1.398h-.001q.044.06.098.115l3.85 3.85a1 1 0 0 0 1.415-1.414l-3.85-3.85a1 1 0 0 0-.115-.1zM12 6.5a5.5 5.5 0 1 1-11 0 5.5 5.5 0 0 1 11 0\"/></svg>",
  "code-slash" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M10.478 1.647a.5.5 0 1 0-.956-.294l-4 13a.5.5 0 0 0 .956.294zM4.854 4.146a.5.5 0 0 1 0 .708L1.707 8l3.147 3.146a.5.5 0 0 1-.708.708l-3.5-3.5a.5.5 0 0 1 0-.708l3.5-3.5a.5.5 0 0 1 .708 0m6.292 0a.5.5 0 0 0 0 .708L14.293 8l-3.147 3.146a.5.5 0 0 0 .708.708l3.5-3.5a.5.5 0 0 0 0-.708l-3.5-3.5a.5.5 0 0 0-.708 0\"/></svg>",
  "question-circle" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M8 15A7 7 0 1 1 8 1a7 7 0 0 1 0 14m0 1A8 8 0 1 0 8 0a8 8 0 0 0 0 16\"/><path d=\"M5.255 5.786a.237.237 0 0 0 .241.247h.825c.138 0 .248-.113.266-.25.09-.656.54-1.134 1.342-1.134.686 0 1.314.343 1.314 1.168 0 .635-.374.927-.965 1.371-.673.489-1.206 1.06-1.168 1.987l.003.217a.25.25 0 0 0 .25.246h.811a.25.25 0 0 0 .25-.25v-.105c0-.718.273-.927 1.01-1.486.609-.463 1.244-.977 1.244-2.056 0-1.511-1.276-2.241-2.673-2.241-1.267 0-2.655.59-2.75 2.286m1.557 5.763c0 .533.425.927 1.01.927.609 0 1.028-.394 1.028-.927 0-.552-.42-.94-1.029-.94-.584 0-1.009.388-1.009.94\"/></svg>"
)
step_icon_html <- function(name) {
  svg <- STEP_ICONS[[name]]
  if (is.null(svg)) stop("Unknown step icon: ", name)
  htmltools::HTML(svg)
}
# Step navigation title: icon, numbered label and a tick once the step is done (set by app.js).
step_title <- function(n, label, short = label, icon, gloss_key) htmltools::tags$span(
  class = "step gtip", `data-step` = n, `data-icon` = icon, `data-gloss` = gloss_key, `data-bs-title` = gloss(gloss_key),
  htmltools::tags$span(class = "step-icon", `aria-hidden` = "true",
    step_icon_html(icon),
    htmltools::tags$span(class = "step-check", `aria-hidden` = "true", htmltools::HTML('<svg viewBox="0 0 12 12" width="10" height="10"><path d="M2.5 6.3l2.3 2.3 4.7-5" fill="none" stroke="currentColor" stroke-width="1.9" stroke-linecap="round" stroke-linejoin="round"/></svg>'))),
  htmltools::tags$span(class = "step-meta",
    htmltools::tags$span(class = "step-num", `aria-hidden` = "true", n),
    htmltools::tags$span(class = "step-label", htmltools::tags$span(class = "lbl-full", label), htmltools::tags$span(class = "lbl-short", short))))

bulk_bar <- function() {
  sel <- function(cls, key, label, choices) htmltools::tags$select(class = paste("form-select form-select-sm gtip", cls), `data-gloss` = key, `data-bs-title` = gloss(key), `aria-label` = label,
    lapply(choices, function(ch) htmltools::tags$option(value = ch, ch)))
  btn <- function(id, label, key, cls = "btn-outline-primary") htmltools::tags$button(id = id, type = "button", class = paste("btn btn-sm gtip", cls), `data-gloss` = key, `data-bs-title` = gloss(key),
    disabled = if (grepl("bulk-go", cls)) NA, label)   # Set role / Set type start disabled until a row is selected
  htmltools::tags$div(class = "bulk-bar", id = "bulk-bar", role = "toolbar", `aria-label` = "Bulk edit selected columns",
    htmltools::tags$div(class = "bulk-sel",
      htmltools::tags$span(class = "bulk-count gtip", id = "bulk-count", tabindex = "0", `aria-live` = "polite", `data-gloss` = "bulk_count", `data-bs-title` = gloss("bulk_count"), htmltools::tags$b("0"), " selected"),
      btn("bulk_all", "Select all", "bulk_select_all"), btn("bulk_none", "Select none", "bulk_select_none")),
    htmltools::tags$div(class = "bulk-group", sel("bulk-role", "bulk_role", "Role for the selected columns", c("X", "Validation", "Ignore")), btn("bulk_role_btn", "Set role", "bulk_apply", "btn-primary bulk-go")),
    htmltools::tags$div(class = "bulk-group", sel("bulk-type", "bulk_type", "Modeling type for the selected columns", c(MODEL_TYPES, "Excluded")), btn("bulk_type_btn", "Set type", "bulk_apply", "btn-primary bulk-go")),
    shiny::uiOutput("bulk_undo_ui", inline = TRUE))
}

tab_data <- function() {
  bslib::nav_panel(step_title(1, "Data", icon = "table", gloss_key = "tab_data"), value = "data",
    bslib::layout_columns(col_widths = c(4, 8),
      htmltools::tags$div(
        gcard("Load data", "upload",
          tinput(shiny::fileInput("upload", lab("Upload a CSV", "upload"), accept = c(".csv", ".txt", "text/csv"), buttonLabel = "Upload CSV", placeholder = "No file yet"), "upload"),
          tinput(shiny::selectInput("sample", lab("Or pick a sample dataset", "sample"), choices = sample_choices()), "sample"),
          pbtn("load_sample", "Load sample", "sample", "\u21e9"),
          shiny::uiOutput("data_notes")),
        gcard("Outcome", "y_var",
          tinput(shiny::selectInput("y_var", lab("Dependent variable (Y)", "y_var"), choices = NULL), "y_var"),
          shiny::uiOutput("y_type_line"),
          tinput(shiny::selectInput("event_level", lab("Event level", "event_level"), choices = NULL), "event_level"),
          tinput(shiny::checkboxInput("lump", lab("Lump rare levels of 50+ level predictors into Other", "lump"), TRUE), "lump")),
        htmltools::tags$div(class = "tip-card", htmltools::tags$b("Tip: "), "Ordinal columns get a ", htmltools::tags$em("Set order"), " button right in the Column roles table. Tick rows to change many columns at once.")),
      htmltools::tags$div(
        gcard("Column roles and modeling types", "modeling_type", bulk_bar(), shiny::uiOutput("spec_table"), class = "spec-card"),
        gcard("Preview (first 100 rows)", "data_column", DT::DTOutput("preview")))))
}

tab_partition <- function() {
  bslib::nav_panel(step_title(2, "Partition", icon = "layout-split", gloss_key = "tab_partition"), value = "partition",
    bslib::layout_columns(col_widths = c(4, 8),
      gcard("Partition settings", "partition",
        tinput(shiny::radioButtons("part_mode", lab("Method", "partition_mode"), c("Random split" = "random", "Use a column in my file" = "column", "No partition (in-sample only)" = "off")), "partition_mode"),
        shiny::conditionalPanel("input.part_mode == 'random'",
          tinput(shiny::sliderInput("test_pct", lab("Test %", "test_pct"), min = 10, max = 50, value = 30, step = 5), "test_pct"),
          tinput(shiny::checkboxInput("add_valid", lab("Add a Validation set", "add_validation"), FALSE), "add_validation"),
          shiny::conditionalPanel("input.add_valid", tinput(shiny::sliderInput("valid_pct", lab("Validation %", "valid_pct"), min = 10, max = 40, value = 20, step = 5), "valid_pct")),
          tinput(shiny::checkboxInput("stratify", lab("Stratify by Y", "stratify"), TRUE), "stratify"),
          tinput(shiny::numericInput("seed", lab("Seed", "seed"), value = 1, min = 1, step = 1), "seed")),
        shiny::conditionalPanel("input.part_mode == 'column'", tinput(shiny::selectInput("part_col", lab("Validation column (0/1/2)", "partition_mode"), choices = NULL), "partition_mode")),
        tinput(shiny::numericInput("kfold", lab("K for cross-validation (Go without Validation)", "kfold"), value = 5, min = 3, max = 10, step = 1), "kfold"),
        pbtn("apply_part", "Apply partition", "apply_partition", "\u21bb"),
        shiny::uiOutput("part_status")),
      htmltools::tags$div(
        shiny::uiOutput("set_cards"),
        gcard("Predictor distributions by set", "partition", DT::DTOutput("x_by_set")),
        gcard("Rows by set", "set_col",
          htmltools::tags$div(class = "row-actions",
            tinput(shiny::selectInput("set_filter", lab("Show set", "set_col"), c("All", SET_NAMES)), "set_col"),
            tip(shiny::downloadButton("dl_train", "Training.csv", class = "btn-outline-primary btn-lg-touch"), "set_download"),
            tip(shiny::downloadButton("dl_valid", "Validation.csv", class = "btn-outline-primary btn-lg-touch"), "set_download"),
            tip(shiny::downloadButton("dl_test", "Test.csv", class = "btn-outline-primary btn-lg-touch"), "set_download"),
            tip(shiny::downloadButton("dl_all", "All rows + Set", class = "btn-outline-primary btn-lg-touch"), "set_download")),
          DT::DTOutput("set_rows")))))
}

tab_tree <- function() {
  bslib::nav_panel(step_title(3, "Tree", icon = "diagram-3", gloss_key = "tab_tree"), value = "tree",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(width = 300, open = "desktop", title = "Tree settings",
        tinput(shiny::selectInput("criterion", lab("Split criterion", "criterion"), c("LogWorth" = "logworth")), "criterion"),
        tinput(shiny::numericInput("min_size", lab("Minimum size split", "min_size"), 5, min = 1, step = 1), "min_size"),
        tinput(shiny::numericInput("max_depth", lab("Maximum depth", "max_depth"), 6, min = 1, max = 15, step = 1), "max_depth"),
        tinput(shiny::numericInput("min_logworth", lab("Minimum LogWorth", "min_logworth"), 2, min = 0, step = 0.5), "min_logworth"),
        tinput(shiny::textInput("search_var", lab("Find a variable", "search"), placeholder = "e.g. age"), "search")),
      htmltools::tags$div(class = "action-bar",
        pbtn("btn_split", "Split", "split", split_svg()), pbtn("btn_prune", "Prune", "prune", "\u2702"),
        pbtn("btn_go", "Go", "go", "\u25b6"),
        sbtn("btn_undo", "Undo", "undo"), sbtn("btn_redo", "Redo", "redo"), sbtn("btn_reset", "Reset", "reset"),
        tip(htmltools::tags$button(id = "btn_drawer", type = "button", class = "btn btn-outline-primary btn-lg-touch", `aria-controls` = "node-drawer", `aria-expanded` = "false", "Node panel"), "node_drawer")),
      shiny::uiOutput("go_status"),
      gcard("Leaf graph", "leaf_graph", shiny::uiOutput("leaf_sort_ui"), plotly::plotlyOutput("leaf_plot", height = "360px"),
        htmltools::tags$p(class = "leaf-legend", tip(htmltools::tags$span("Column width = n"), "column_width_n"), " \u00b7 ", tip(htmltools::tags$span("Mosaic plot"), "mosaic_plot"), " \u00b7 ", tip(htmltools::tags$span("Jittered plot"), "jittered_plot"), " \u00b7 ", tip(htmltools::tags$span("Mean line"), "mean_line"), " \u00b7 ", tip(htmltools::tags$span("* = n<30 in any shown set"), "small_n"))),
      gcard("Tree", "node",
        htmltools::tags$div(class = "tree-tools",
          shiny::uiOutput("focus_ui", inline = TRUE),
          htmltools::tags$span(id = "node-hint", class = "node-hint pulse gtip", tabindex = "0", `data-gloss` = "node_menu", `data-bs-title` = gloss("node_menu"),
            htmltools::tags$span(class = "hint-mouse", "Right-click any node"), htmltools::tags$span(class = "hint-touch", "Long-press any node")),
          htmltools::tags$span(class = "branch-legend gtip", tabindex = "0", `data-gloss` = "branch_width", `data-bs-title` = gloss("branch_width"),
            htmltools::HTML('<svg width="44" height="14" aria-hidden="true"><line x1="2" y1="4" x2="42" y2="4" stroke="#9AA5B1" stroke-width="1.5"/><line x1="2" y1="11" x2="42" y2="11" stroke="#9AA5B1" stroke-width="5"/></svg>'), " Branch width = n"),
          tip(htmltools::tags$button(id = "btn_reset_layout", type = "button", class = "btn btn-outline-primary btn-sm", "Reset layout"), "reset_layout"),
          tip(htmltools::tags$button(id = "btn_fit_tree", type = "button", class = "btn btn-outline-primary btn-sm", `aria-pressed` = "false", "Fit tree"), "fit_tree")),
        htmltools::tags$div(class = "tree-scroll", shiny::uiOutput("tree_html"))),
      # Node context menu (filled by the server, positioned at the node by app.js)
      htmltools::tags$div(id = "node-menu", class = "node-menu", role = "dialog", `aria-label` = "Node menu", `aria-hidden` = "true", shiny::uiOutput("node_menu_ui"),
        htmltools::tags$span(class = "menu-resize gtip", `data-gloss` = "resize_menu", `data-bs-title` = gloss("resize_menu"), `aria-hidden` = "true")),
      # Collapsible drawer (a bottom sheet on phones): selected-node details and the candidate table
      htmltools::tags$aside(id = "node-drawer", class = "node-drawer", `aria-label` = "Node panel", `aria-hidden` = "true",
        htmltools::tags$div(class = "drawer-head", htmltools::tags$span(class = "drawer-grip", `aria-hidden` = "true"),
          shiny::uiOutput("sel_label", inline = TRUE),
          tip(htmltools::tags$button(type = "button", class = "btn btn-outline-primary btn-sm drawer-close", `aria-label` = "Close the node panel", "\u00d7"), "node_drawer")),
        htmltools::tags$div(class = "drawer-body",
          htmltools::tags$div(class = "node-bar",
            sbtn("btn_split_here", "Split Best", "split_best"), sbtn("btn_split_specific", "Custom split\u2026", "split_specific"),
            sbtn("btn_prune_below", "Prune Below", "prune_below"), sbtn("btn_lock", "Lock / Unlock", "lock")),
          gcard("Selected node", "rule", shiny::uiOutput("node_readout")),
          gcard("Candidates at the selected node", "candidates", DT::DTOutput("cand_table"),
                tip(shiny::downloadButton("dl_cand", "Candidates CSV", class = "btn-outline-primary btn-lg-touch"), "candidates"))))))
}

tab_report <- function() {
  bslib::nav_panel(step_title(4, "Model report", "Report", icon = "graph-up", gloss_key = "tab_report"), value = "report",
    shiny::uiOutput("summary_card"),
    bslib::layout_columns(col_widths = c(6, 6),
      gcard("Fit by set (in-sample next to held-out)", "metric", DT::DTOutput("metrics_table")),
      gcard("Split history", "split_history", plotly::plotlyOutput("hist_plot", height = "300px"))),
    shiny::uiOutput("report_body"),
    bslib::layout_columns(col_widths = c(6, 6),
      gcard("Column contributions", "column_contrib", plotly::plotlyOutput("contrib_plot", height = "300px")),
      gcard("Leaf report", "leaf_report", DT::DTOutput("leaf_table"))),
    gcard("Exports", "export_rules", htmltools::tags$div(class = "row-actions",
      tip(shiny::downloadButton("dl_leaves", "Leaf report CSV", class = "btn-outline-primary btn-lg-touch"), "leaf_report"),
      tip(shiny::downloadButton("dl_nodes", "Node rules CSV", class = "btn-outline-primary btn-lg-touch"), "rule"),
      tip(shiny::downloadButton("dl_preds", "Predictions CSV", class = "btn-outline-primary btn-lg-touch"), "predictions_download"),
      tip(shiny::downloadButton("dl_rcode", "Rules as R code", class = "btn-outline-primary btn-lg-touch"), "export_rules"),
      tip(shiny::downloadButton("dl_sql", "Rules as SQL", class = "btn-outline-primary btn-lg-touch"), "export_rules"))))
}

tab_score <- function() {
  bslib::nav_panel(step_title(5, "Score", icon = "bullseye", gloss_key = "tab_score"), value = "score",
    bslib::layout_columns(col_widths = c(4, 8),
      gcard("Score a new file", "score_upload",
        tinput(shiny::fileInput("score_file", lab("Upload rows to score", "score_upload"), accept = c(".csv", ".txt"), buttonLabel = "Upload CSV"), "score_upload"),
        shiny::uiOutput("score_required"),
        shiny::uiOutput("score_map"),
        tinput(shiny::checkboxInput("include_probs", lab("Include probabilities", "include_probs"), TRUE), "include_probs"),
        pbtn("btn_score", "Score", "score_upload", "\u2713"),
        tip(shiny::downloadButton("dl_scored", "Download scored CSV", class = "btn-primary btn-lg-touch"), "score_download")),
      htmltools::tags$div(shiny::uiOutput("score_summary"),
        gcard("Scored rows", "predicted", DT::DTOutput("score_table")))))
}

tab_model <- function() {
  bslib::nav_panel(step_title(6, "Tree-variables model", "Model", icon = "bar-chart", gloss_key = "tab_model"), value = "model",
    bslib::layout_columns(col_widths = c(3, 9),
      gcard("Model variables", "tv_vars",
        tinput(shiny::checkboxGroupInput("tv_vars", lab("Variables (default: the tree's split variables)", "tv_vars"), choices = NULL), "tv_vars"),
        pbtn("btn_refit", "Refit", "refit", "\u21bb"),
        shiny::uiOutput("tv_badge")),
      htmltools::tags$div(
        shiny::uiOutput("tv_notices"),
        bslib::layout_columns(col_widths = c(5, 7),
          gcard("Fit by set", "tv_model", DT::DTOutput("tv_fit")),
          gcard("Relative weights (% of total)", "weights", plotly::plotlyOutput("weights_plot", height = "300px"), shiny::uiOutput("weights_readout"))))),
    gcard("Prediction profiler", "profiler",
      htmltools::tags$div(class = "prof-controls",
        tinput(shiny::checkboxInput("prof_ci", lab("Confidence band", "ci_band"), TRUE), "ci_band"),
        tinput(shiny::checkboxInput("prof_pi", lab("Prediction band", "pi_band"), FALSE), "pi_band"),
        tinput(shiny::checkboxInput("prof_points", lab("Data points", "data_points"), FALSE), "data_points"),
        tinput(shiny::checkboxInput("prof_color", lab("Colorize by importance", "colorize"), TRUE), "colorize"),
        sbtn("prof_reset", "Reset", "profiler_reset"),
        tinput(shiny::numericInput("prof_row", lab("Row", "set_row"), 1, min = 1, step = 1, width = "110px"), "set_row"),
        sbtn("prof_setrow", "Set to row", "set_row"),
        tinput(shiny::textInput("scen_name", lab("Scenario name", "remember"), "Scenario 1", width = "160px"), "remember"),
        sbtn("prof_remember", "Remember settings", "remember")),
      tinput(shiny::checkboxGroupInput("prof_lock", lab("Lock factors", "profiler_lock"), choices = NULL, inline = TRUE), "profiler_lock"),
      shiny::uiOutput("prof_prediction"),
      shiny::uiOutput("prof_grid")),
    bslib::layout_columns(col_widths = c(6, 6),
      gcard("Scenarios", "scenarios", DT::DTOutput("scen_table"),
            tip(shiny::downloadButton("dl_scen", "Scenarios CSV", class = "btn-outline-primary btn-lg-touch"), "scenarios")),
      gcard("Coefficients and VIF", "coef", DT::DTOutput("coef_table"), DT::DTOutput("vif_table"))))
}

tab_hier <- function() {
  bslib::nav_panel(step_title(7, "Hierarchical", "Hier", icon = "layers", gloss_key = "tab_hier"), value = "hier",
    htmltools::tags$div(class = "full-data-label", shiny::uiOutput("hier_n_label", inline = TRUE)),
    bslib::layout_columns(col_widths = c(4, 8),
      gcard("Blocks", "hier_blocks",
        shiny::uiOutput("hier_blocks_ui"),
        htmltools::tags$div(class = "hier-btns", sbtn("hier_add", "+ Add block", "hier_add_block"), sbtn("hier_remove", "Remove last block", "hier_remove_block")),
        pbtn("hier_fit", "Fit steps", "hier_fit", "\u25B6"),
        shiny::uiOutput("hier_kind_label")),
      htmltools::tags$div(
        shiny::uiOutput("hier_msgs"),
        gcard("Plain-language verdict", "hier_verdict", shiny::uiOutput("hier_verdicts")),
        gcard("Model fit by step", "hier_steps", DT::DTOutput("hier_steps")),
        gcard("Fit by step (chart)", "hier_plot", plotly::plotlyOutput("hier_plot", height = "260px")))),
    gcard("Coefficients by step", "hier_coef",
      tinput(shiny::selectInput("hier_coef_step", lab("Step", "hier_step"), choices = NULL, width = "200px"), "hier_step"),
      DT::DTOutput("hier_coef_table"), shiny::uiOutput("hier_coef_note")))
}

tab_eda <- function() {
  bslib::nav_panel(step_title(8, "Explore data", "Explore", icon = "search", gloss_key = "tab_eda"), value = "eda",
    htmltools::tags$div(class = "full-data-label", shiny::uiOutput("eda_n_label", inline = TRUE)),
    bslib::layout_columns(col_widths = c(4, 8),
      gcard("Variables and filter", "eda_vars",
        tinput(shiny::selectizeInput("eda_vars", lab("Variables", "eda_vars"), choices = NULL, multiple = TRUE, width = "100%"), "eda_vars"),
        tinput(shiny::selectInput("eda_filter_var", lab("Filter rows by", "eda_filter"), choices = c("(no filter)" = ""), width = "100%"), "eda_filter"),
        shiny::uiOutput("eda_filter_ui")),
      gcard("Correlation heatmap", "corr_heatmap",
        htmltools::tags$div(class = "inline-ctrls",
          tinput(shiny::radioButtons("eda_cor_method", lab("Method", "cor_method"), c("Pearson" = "pearson", "Spearman" = "spearman"), inline = TRUE), "cor_method"),
          tinput(shiny::radioButtons("eda_cor_order", lab("Order", "cor_order"), c("Sorted" = "sorted", "Clustered" = "clustered"), inline = TRUE), "cor_order")),
        plotly::plotlyOutput("eda_cor_plot", height = "380px"))),
    bslib::layout_columns(col_widths = c(6, 6),
      gcard("Distribution", "distribution",
        htmltools::tags$div(class = "inline-ctrls",
          tinput(shiny::selectInput("eda_dist_var", lab("Variable", "eda_dist_var"), choices = NULL, width = "220px"), "eda_dist_var"),
          tinput(shiny::radioButtons("eda_dist_type", lab("Numeric view", "dist_type"), c("Histogram" = "hist", "Density" = "density"), inline = TRUE), "dist_type")),
        plotly::plotlyOutput("eda_dist_plot", height = "300px"), shiny::uiOutput("eda_dist_note")),
      gcard("Pairwise view", "pairwise",
        htmltools::tags$div(class = "inline-ctrls",
          tinput(shiny::selectInput("eda_pair_x", lab("X", "pair_x"), choices = NULL, width = "180px"), "pair_x"),
          tinput(shiny::selectInput("eda_pair_y", lab("Y", "pair_y"), choices = NULL, width = "180px"), "pair_y"),
          tinput(shiny::radioButtons("eda_box_type", lab("Number by group", "box_violin"), c("Box" = "box", "Violin" = "violin"), inline = TRUE), "box_violin")),
        plotly::plotlyOutput("eda_pair_plot", height = "300px"), shiny::uiOutput("eda_pair_stat"))),
    bslib::layout_columns(col_widths = c(6, 6),
      gcard("Missing-data summary", "missing_summary", shiny::uiOutput("eda_missing_note"), DT::DTOutput("eda_missing_table")),
      gcard("Cramer's V (category pairs)", "cramers_v", DT::DTOutput("eda_cramers_table"))))
}

tab_rcode <- function() {
  bslib::nav_panel(step_title(9, "R Code", "Code", icon = "code-slash", gloss_key = "tab_rcode"), value = "rcode",
    htmltools::tags$div(class = "rc-head card gcard", `data-gloss` = "rcode_tab",
      htmltools::tags$div(class = "card-body rc-head-body",
        htmltools::tags$div(class = "rc-title", htmltools::tags$h3("Reproducible R script ", info("rcode_tab")),
          htmltools::tags$p(class = "note", "Every action you take is written here as you go: data, column types and roles, ordinal orders, partition and seed, the tree (Go, manual and custom splits, prunes, locks), the model, scoring, hierarchical blocks and EDA. Run it on the same file to get the same tree and statistics; it needs CRAN packages only."),
          shiny::uiOutput("rcode_summary")),
        htmltools::tags$div(class = "rc-actions",
          tip(htmltools::tags$button(id = "rc_copy", type = "button", class = "btn btn-primary btn-lg-touch", htmltools::tags$span(class = "bico", `aria-hidden` = "true", "\u2398"), "Copy"), "rcode_copy"),
          tip(shiny::downloadButton("dl_session_r", "Download .R", class = "btn-primary btn-lg-touch"), "rcode_download"),
          tip(shiny::downloadButton("dl_session_rmd", "Download .Rmd", class = "btn-outline-primary btn-lg-touch"), "rcode_rmd"),
          htmltools::tags$span(id = "rc_copied", class = "rc-copied", role = "status", `aria-live` = "polite")))),
    htmltools::tags$div(class = "rc-layout", shiny::uiOutput("rcode_view")))
}

tab_help <- function() {
  bslib::nav_panel(step_title(10, "Help", icon = "question-circle", gloss_key = "tab_help"), value = "help",
    htmltools::tags$div(class = "help-wrap",
      htmltools::tags$h3("Decision Tree Pro ", htmltools::tags$small(paste0("v", APP_VERSION))),
      htmltools::tags$p("Grow JMP-style classification and regression trees on any CSV, check them honestly on held-out rows, score new files, and see the tree's variables in a regression with relative weights and a prediction profiler."),
      htmltools::tags$h4("How to use each tab"),
      htmltools::tags$ol(
        htmltools::tags$li(htmltools::tags$b("Data: "), "upload a CSV or load a sample, choose Y, and check each column's modeling type. Your type choice decides the tree: Continuous Y gives a regression tree, any other type a classification tree. Tick rows (shift-click for a range) to set the role or type of many columns at once, with Undo; an Ordinal column has a Set order button in its row (drag the levels or use the arrows)."),
        htmltools::tags$li(htmltools::tags$b("Partition: "), "by default 70% Training and 30% Test, stratified, seed 1. Add a Validation set if you want Go to use it."),
        htmltools::tags$li(htmltools::tags$b("Tree: "), "Split, Prune and Go. Right-click a node (long-press on a phone) for its menu: candidate splits from most to least significant (click any to split on it), a custom split with a live preview, Prune below, Lock and node details. Go keeps your manual splits (tagged manual) fixed and grows below them. Pick a Focus class to highlight it in every node; drag nodes to rearrange the picture (Reset layout restores it); branch widths show n. The Node panel button opens the selected node details and candidate table (a bottom sheet on a phone). Each node shows n for Training and, in grey, the other sets."),
        htmltools::tags$li(htmltools::tags$b("Model report: "), "every metric for Training next to Validation/Test, with n."),
        htmltools::tags$li(htmltools::tags$b("Score: "), "upload new rows and download predictions."),
        htmltools::tags$li(htmltools::tags$b("Tree-variables model: "), "a regression on the tree's variables, the relative weights and the prediction profiler."),
        htmltools::tags$li(htmltools::tags$b("Hierarchical regression: "), "enter variables in blocks (Block 1 starts with the tree's variables; add as many blocks as you need) and see how much each block adds, on the full data."),
        htmltools::tags$li(htmltools::tags$b("Explore data: "), "correlations, distributions, pairwise views and missing values on the full data, with an optional filter."),
        htmltools::tags$li(htmltools::tags$b("R Code: "), "a live R script of every step you took, with Copy, Download .R and Download .Rmd. Running it on the same file reproduces the same tree, node counts and statistics.")),
      htmltools::tags$h4("Method notes"),
      htmltools::tags$ul(
        htmltools::tags$li("LogWorth = -log10(m x p), where p is the F-test (regression) or chi-square G^2 test (classification) p-value of the split and m is the number of cuts or level groupings possible for that variable at that node. For a category variable with L levels m = 2^(L-1) - 1, also above 12 levels where only the L-1 cuts of the outcome-ordered levels are scored, so noise in many-level columns is not reported as significant. This is JMP-like, not identical to JMP."),
        htmltools::tags$li("Missing predictor values go to the child that gives the better split, shown as (or missing, n = k). Unseen categories when scoring go down the larger branch and are flagged."),
        htmltools::tags$li("Go grows the tree on Training, then picks the number of splits with the best Validation R-square, or the best mean 5-fold cross-validated R-square on Training when there is no Validation set. The Test set is never used to choose anything."),
        htmltools::tags$li("Classification Prob values are (count + overall share) / (n + 1), as in JMP, so they are never exactly 0 or 1."),
        htmltools::tags$li("Relative weights: LMG (relaimpo) for OLS; general dominance of McFadden pseudo-R-square for logistic, multinomial and proportional-odds models. Nominal predictors count as one variable. Ordinal predictors enter as scores 1..k."),
        htmltools::tags$li("Hierarchical regression: every step uses the same rows (complete cases on Y and every block variable), on the full data. Continuous Y: OLS with R-square change and the F-change test. Binary Y: logistic; 3+ classes (nominal or ordinal): multinomial; both report the McFadden change, the likelihood-ratio test and Nagelkerke. Main effects only, no interaction terms."),
        htmltools::tags$li("Explore data: Pearson or Spearman correlations use pairwise complete rows (hover shows n). Cramer's V uses the chi-square test on complete pairs."),
        htmltools::tags$li("Profiler bands: OLS has confidence and prediction bands; binary logistic has a confidence band computed on the log-odds scale; multinomial and ordinal models have no bands in v1.0.")),
      htmltools::tags$h4("Known limitations"),
      htmltools::tags$ul(id = "known_limits", lapply(KNOWN_LIMITS, htmltools::tags$li)),
      htmltools::tags$h4("Privacy"),
      htmltools::tags$p("Uploaded data stays in your browser session on the server running the app and is discarded when you close it. Nothing is saved or sent elsewhere."),
      htmltools::tags$h4("Sample data"),
      htmltools::tags$ul(
        htmltools::tags$li("IBM HR Analytics Employee Attrition: a fictional (synthetic) sample published by IBM; ODbL 1.0 (database) / DbCL 1.0 (contents), as listed on Kaggle."),
        htmltools::tags$li("Palmer penguins: Horst, Hill & Gorman (2020), CC0."),
        htmltools::tags$li("Concrete Compressive Strength: Yeh (1998), UCI Machine Learning Repository, CC BY 4.0."),
        htmltools::tags$li("Wine Quality (red): Cortez et al. (2009), UCI Machine Learning Repository, CC BY 4.0."),
        htmltools::tags$li("Diamonds: a 5,000-row random sample (seed 1) of ggplot2::diamonds, MIT license."),
        htmltools::tags$li("Edge-case file: synthetic, generated for testing.")),
      htmltools::tags$h4("Glossary"),
      htmltools::tags$p("These are the same definitions shown in the tooltips throughout the app."),
      glossary_ui(),
      htmltools::tags$h4("Changelog"),
      htmltools::tags$p(paste0("v", APP_VERSION, " (2026-11-29): first release."))))
}

app_ui <- function() {
  nav_opts <- if ("navbar_options" %in% getNamespaceExports("bslib")) list(navbar_options = bslib::navbar_options(collapsible = FALSE)) else list(collapsible = FALSE)
  do.call(bslib::page_navbar, c(list(
    title = htmltools::tags$span(class = "brand", htmltools::HTML('<svg class="brand-mark" viewBox="0 0 24 24" width="22" height="22" aria-hidden="true"><rect x="9" y="2" width="6" height="5" rx="1.5" fill="#1F3A5F"/><rect x="2.5" y="16" width="6" height="5" rx="1.5" fill="#9AA0A6"/><rect x="15.5" y="16" width="6" height="5" rx="1.5" fill="#1F3A5F"/><path d="M12 7v4.5M5.5 16v-2.5h13V16" fill="none" stroke="#9AA0A6" stroke-width="1.8" stroke-linecap="round"/></svg>'),
      htmltools::tags$span(class = "brand-name", "Decision Tree ", htmltools::tags$b("Pro")), htmltools::tags$span(class = "brand-ver", paste0("v", APP_VERSION))),
    id = "tabs", theme = app_theme(), fillable = FALSE, lang = "en", window_title = "Decision Tree Pro",
    header = htmltools::tagList(plotly_static_deps(), htmltools::tags$head(htmltools::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"), glossary_script(), asset_tags()),
                                htmltools::tags$div(class = "badge-row", shiny::uiOutput("type_badge", inline = TRUE), htmltools::tags$div(class = "step-progress gtip", id = "step-progress", tabindex = "0", `data-gloss` = "step_nav", `data-bs-title` = gloss("step_nav"),
                                  htmltools::tags$span(class = "sp-text", "0 of 9 steps done"), htmltools::tags$span(class = "sp-track", htmltools::tags$span(class = "sp-fill")))))),
    nav_opts, list(tab_data(), tab_partition(), tab_tree(), tab_report(), tab_score(), tab_model(), tab_hier(), tab_eda(), tab_rcode(), tab_help())))
}

# Load plotly's scripts once at startup. Its typedarray polyfill throws in modern
# browsers, so a no-op dependency with the same name and version takes its place.
plotly_static_deps <- function() {
  deps <- htmltools::findDependencies(plotly::plot_ly(type = "scatter", mode = "markers"))
  ta <- Filter(function(d) d$name == "typedarray", deps)
  deps <- Filter(function(d) d$name != "typedarray", deps)
  ver <- if (length(ta)) ta[[1]]$version else "0.1"
  noop <- htmltools::htmlDependency("typedarray", ver, src = c(href = "empty"), script = "typedarray.js")
  if (exists("INLINE_CSS", inherits = TRUE)) noop <- htmltools::htmlDependency("typedarray", ver, src = c(file = tempdir()), head = "<script>/* no-op */</script>")
  htmltools::attachDependencies(htmltools::tags$span(), c(list(noop), deps))
}

KNOWN_LIMITS <- c(
  "Accepted deviation: the picture of the tree itself cannot yet be exported as PNG/SVG (every Plotly chart can, from its toolbar).",
  "Accepted deviation: missing values in a nominal predictor are not offered as their own group; they go to the better child, and the rule says (or missing, n = k).",
  "Bulk edits set Role to X, Validation or Ignore and any modeling type. Freq and Weight roles are not offered: the tree has no frequency or weight column yet. Y is changed on its own row, never in bulk; shift-click ranges need a keyboard (on a phone use Select all / Select none and taps).",
  "R Code: the script carries the app's own tree engine (about 100 functions) so it runs without the app and gives the same numbers; it is long by design (the engine block is folded on the page). For an uploaded file, set the file path at the top of the script; a built-in sample is downloaded from the public repository.",
  "Node menu: the custom cut point is dragged on a slider in the custom split dialog, not on the tree picture itself.",
  "Small screens: very wide data tables (for example a 35-column preview) and large trees on a phone scroll inside their own box rather than the page; Fit tree shrinks a wide tree to the box width on a desktop, and on a phone only as far as a readable size (swipe sideways to see the rest).",
  "Accepted deviation: for a multi-class Y the profiler shows one row of cells per class.",
  "Many-level categories are tested cautiously: for a categorical predictor with many levels, LogWorth is strongly adjusted and can miss moderate real effects, so lump levels or use a custom split to test a grouping you expect.",
  "Hierarchical regression: main effects only (no interaction terms); an ordinal Y with 3+ classes uses multinomial steps (the order is not used); every step uses one common complete-case sample.",
  "Explore data: one row filter at a time; the heatmap uses pairwise complete rows, so its n can differ by pair.",
  "Deferred to a later version: animation; goal seeking / optimizer; Shapley values; bootstrap intervals on the weights; calibration plot; tree step-profile in the profiler; extrapolation warning for logistic models; bands for multinomial and ordinal profilers; a Lighthouse accessibility score; a check on a clean R 4.0.x install.")
