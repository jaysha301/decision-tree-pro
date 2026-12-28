# Decision Tree Pro: page layout. Every control carries a glossary tooltip.

app_theme <- function() {
  # v2.0 Guided Studio (AT41): bright bluish light theme only (no dark mode): ice-blue canvas, white cards, cobalt accent.
  bslib::bs_theme(version = 5, bg = "#FFFFFF", fg = "#16243B", primary = "#1D4ED8", secondary = "#5B6B82",
                  success = "#1D4ED8", info = "#0284C7", warning = "#8A5A00", danger = "#A4262C",
                  base_font = bslib::font_collection("Inter", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
                  heading_font = bslib::font_collection("Inter", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
                  "border-color" = "#DCE6F2", "body-secondary-color" = "#5B6B82", "font-size-base" = "0.94rem",
                  "border-radius" = "0.6rem", "border-radius-sm" = "0.45rem", "border-radius-lg" = "0.9rem", "body-bg" = "#F4F8FD")
}

asset_tags <- function() {
  if (exists("INLINE_CSS", inherits = TRUE)) htmltools::tagList(htmltools::tags$style(htmltools::HTML(INLINE_CSS)), htmltools::tags$script(htmltools::HTML(INLINE_JS)))
  else htmltools::tagList(htmltools::tags$link(rel = "stylesheet", href = "app.css"), htmltools::tags$script(src = "app.js"))
}

# Step-bar icons are Bootstrap Icons v1.11.3 (MIT). Bundled source and the license are in www/icons/.
# They are inlined here so the single-file build does not need that folder at run time.
STEP_ICONS <- list(
  "file-text" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M5.5 7a.5.5 0 0 0 0 1h5a.5.5 0 0 0 0-1zM5 9.5a.5.5 0 0 1 .5-.5h5a.5.5 0 0 1 0 1h-5a.5.5 0 0 1-.5-.5m0 2a.5.5 0 0 1 .5-.5h2a.5.5 0 0 1 0 1h-2a.5.5 0 0 1-.5-.5\"/><path d=\"M9.5 0H4a2 2 0 0 0-2 2v12a2 2 0 0 0 2 2h8a2 2 0 0 0 2-2V4.5zm0 1v2A1.5 1.5 0 0 0 11 4.5h2V14a1 1 0 0 1-1 1H4a1 1 0 0 1-1-1V2a1 1 0 0 1 1-1z\"/></svg>",
  "sparkles" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M7.657 6.247c.11-.33.576-.33.686 0l.645 1.937a2.89 2.89 0 0 0 1.829 1.828l1.936.645c.33.11.33.576 0 .686l-1.937.645a2.89 2.89 0 0 0-1.828 1.829l-.645 1.936a.361.361 0 0 1-.686 0l-.645-1.937a2.89 2.89 0 0 0-1.828-1.828l-1.937-.645a.361.361 0 0 1 0-.686l1.937-.645a2.89 2.89 0 0 0 1.828-1.828zM3.794 1.148a.217.217 0 0 1 .412 0l.387 1.162c.173.518.579.924 1.097 1.097l1.162.387a.217.217 0 0 1 0 .412l-1.162.387A1.73 1.73 0 0 0 4.593 5.69l-.387 1.162a.217.217 0 0 1-.412 0L3.407 5.69A1.73 1.73 0 0 0 2.31 4.593l-1.162-.387a.217.217 0 0 1 0-.412l1.162-.387A1.73 1.73 0 0 0 3.407 2.31z\"/></svg>",
  "sliders" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path fill-rule=\"evenodd\" d=\"M11.5 2a1.5 1.5 0 1 0 0 3 1.5 1.5 0 0 0 0-3M9.05 3a2.5 2.5 0 0 1 4.9 0H16v1h-2.05a2.5 2.5 0 0 1-4.9 0H0V3zM4.5 7a1.5 1.5 0 1 0 0 3 1.5 1.5 0 0 0 0-3M2.05 8a2.5 2.5 0 0 1 4.9 0H16v1H6.95a2.5 2.5 0 0 1-4.9 0H0V8zm9.45 4a1.5 1.5 0 1 0 0 3 1.5 1.5 0 0 0 0-3m-2.45 1a2.5 2.5 0 0 1 4.9 0H16v1h-2.05a2.5 2.5 0 0 1-4.9 0H0v-1z\"/></svg>",
  "branches" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M8 1.5a1.5 1.5 0 1 0 0 3 1.5 1.5 0 0 0 0-3M3 11.5a1.5 1.5 0 1 0 0 3 1.5 1.5 0 0 0 0-3m10 0a1.5 1.5 0 1 0 0 3 1.5 1.5 0 0 0 0-3M8 4.5v3m0 0-4.2 4.2M8 7.5l4.2 4.2\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"1.4\" stroke-linecap=\"round\"/></svg>",
  "cpu" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><rect x=\"3.5\" y=\"3.5\" width=\"9\" height=\"9\" rx=\"1.6\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"1.3\"/><rect x=\"6\" y=\"6\" width=\"4\" height=\"4\" rx=\".6\"/><path d=\"M6 1v2.5M10 1v2.5M6 12.5V15M10 12.5V15M1 6h2.5M1 10h2.5M12.5 6H15M12.5 10H15\" stroke=\"currentColor\" stroke-width=\"1.3\" stroke-linecap=\"round\"/></svg>",
  "mediation" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><rect x=\"0.5\" y=\"10\" width=\"4.5\" height=\"4\" rx=\"1.2\"/><rect x=\"11\" y=\"10\" width=\"4.5\" height=\"4\" rx=\"1.2\"/><rect x=\"5.75\" y=\"1.5\" width=\"4.5\" height=\"4\" rx=\"1.2\" fill-opacity=\".55\"/><path d=\"M3.2 9.6 6.6 5.9M9.4 5.9l3.4 3.7M5.6 12h4.8\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"1.3\" stroke-linecap=\"round\"/></svg>",
  "rules" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M3 4.25h6M8 11.75h5\" stroke=\"currentColor\" stroke-width=\"1.2\"/><circle cx=\"3\" cy=\"4.25\" r=\"1.9\"/><circle cx=\"9\" cy=\"4.25\" r=\"1.9\"/><circle cx=\"13\" cy=\"4.25\" r=\"1.9\" fill-opacity=\".3\"/><circle cx=\"3\" cy=\"8\" r=\"1.9\" fill-opacity=\".3\"/><circle cx=\"8\" cy=\"8\" r=\"1.9\"/><circle cx=\"13\" cy=\"8\" r=\"1.9\" fill-opacity=\".3\"/><circle cx=\"3\" cy=\"11.75\" r=\"1.9\" fill-opacity=\".3\"/><circle cx=\"8\" cy=\"11.75\" r=\"1.9\"/><circle cx=\"13\" cy=\"11.75\" r=\"1.9\"/></svg>",
  "table" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M0 2a2 2 0 0 1 2-2h12a2 2 0 0 1 2 2v12a2 2 0 0 1-2 2H2a2 2 0 0 1-2-2zm15 2h-4v3h4zm0 4h-4v3h4zm0 4h-4v3h3a1 1 0 0 0 1-1zm-5 3v-3H6v3zm-5 0v-3H1v2a1 1 0 0 0 1 1zm-4-4h4V8H1zm0-4h4V4H1zm5-3v3h4V4zm4 4H6v3h4z\"/></svg>",
  "layout-split" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M0 3a2 2 0 0 1 2-2h12a2 2 0 0 1 2 2v10a2 2 0 0 1-2 2H2a2 2 0 0 1-2-2zm8.5-1v12H14a1 1 0 0 0 1-1V3a1 1 0 0 0-1-1zm-1 0H2a1 1 0 0 0-1 1v10a1 1 0 0 0 1 1h5.5z\"/></svg>",
  "diagram-3" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path fill-rule=\"evenodd\" d=\"M6 3.5A1.5 1.5 0 0 1 7.5 2h1A1.5 1.5 0 0 1 10 3.5v1A1.5 1.5 0 0 1 8.5 6v1H14a.5.5 0 0 1 .5.5v1a.5.5 0 0 1-1 0V8h-5v.5a.5.5 0 0 1-1 0V8h-5v.5a.5.5 0 0 1-1 0v-1A.5.5 0 0 1 2 7h5.5V6A1.5 1.5 0 0 1 6 4.5zM8.5 5a.5.5 0 0 0 .5-.5v-1a.5.5 0 0 0-.5-.5h-1a.5.5 0 0 0-.5.5v1a.5.5 0 0 0 .5.5zM0 11.5A1.5 1.5 0 0 1 1.5 10h1A1.5 1.5 0 0 1 4 11.5v1A1.5 1.5 0 0 1 2.5 14h-1A1.5 1.5 0 0 1 0 12.5zm1.5-.5a.5.5 0 0 0-.5.5v1a.5.5 0 0 0 .5.5h1a.5.5 0 0 0 .5-.5v-1a.5.5 0 0 0-.5-.5zm4.5.5A1.5 1.5 0 0 1 7.5 10h1a1.5 1.5 0 0 1 1.5 1.5v1A1.5 1.5 0 0 1 8.5 14h-1A1.5 1.5 0 0 1 6 12.5zm1.5-.5a.5.5 0 0 0-.5.5v1a.5.5 0 0 0 .5.5h1a.5.5 0 0 0 .5-.5v-1a.5.5 0 0 0-.5-.5zm4.5.5a1.5 1.5 0 0 1 1.5-1.5h1a1.5 1.5 0 0 1 1.5 1.5v1a1.5 1.5 0 0 1-1.5 1.5h-1a1.5 1.5 0 0 1-1.5-1.5zm1.5-.5a.5.5 0 0 0-.5.5v1a.5.5 0 0 0 .5.5h1a.5.5 0 0 0 .5-.5v-1a.5.5 0 0 0-.5-.5z\"/></svg>",
  "graph-up" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path fill-rule=\"evenodd\" d=\"M0 0h1v15h15v1H0zm14.817 3.113a.5.5 0 0 1 .07.704l-4.5 5.5a.5.5 0 0 1-.74.037L7.06 6.767l-3.656 5.027a.5.5 0 0 1-.808-.588l4-5.5a.5.5 0 0 1 .758-.06l2.609 2.61 4.15-5.073a.5.5 0 0 1 .704-.07\"/></svg>",
  "bullseye" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M8 15A7 7 0 1 1 8 1a7 7 0 0 1 0 14m0 1A8 8 0 1 0 8 0a8 8 0 0 0 0 16\"/><path d=\"M8 13A5 5 0 1 1 8 3a5 5 0 0 1 0 10m0 1A6 6 0 1 0 8 2a6 6 0 0 0 0 12\"/><path d=\"M8 11a3 3 0 1 1 0-6 3 3 0 0 1 0 6m0 1a4 4 0 1 0 0-8 4 4 0 0 0 0 8\"/><path d=\"M9.5 8a1.5 1.5 0 1 1-3 0 1.5 1.5 0 0 1 3 0\"/></svg>",
  "bar-chart" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M4 11H2v3h2zm5-4H7v7h2zm5-5v12h-2V2zm-2-1a1 1 0 0 0-1 1v12a1 1 0 0 0 1 1h2a1 1 0 0 0 1-1V2a1 1 0 0 0-1-1zM6 7a1 1 0 0 1 1-1h2a1 1 0 0 1 1 1v7a1 1 0 0 1-1 1H7a1 1 0 0 1-1-1zm-5 4a1 1 0 0 1 1-1h2a1 1 0 0 1 1 1v3a1 1 0 0 1-1 1H2a1 1 0 0 1-1-1z\"/></svg>",
  "layers" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M8.235 1.559a.5.5 0 0 0-.47 0l-7.5 4a.5.5 0 0 0 0 .882L3.188 8 .264 9.559a.5.5 0 0 0 0 .882l7.5 4a.5.5 0 0 0 .47 0l7.5-4a.5.5 0 0 0 0-.882L12.813 8l2.922-1.559a.5.5 0 0 0 0-.882zm3.515 7.008L14.438 10 8 13.433 1.562 10 4.25 8.567l3.515 1.874a.5.5 0 0 0 .47 0zM8 9.433 1.562 6 8 2.567 14.438 6z\"/></svg>",
  "search" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M11.742 10.344a6.5 6.5 0 1 0-1.397 1.398h-.001q.044.06.098.115l3.85 3.85a1 1 0 0 0 1.415-1.414l-3.85-3.85a1 1 0 0 0-.115-.1zM12 6.5a5.5 5.5 0 1 1-11 0 5.5 5.5 0 0 1 11 0\"/></svg>",
  "speedometer2" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M8 4a.5.5 0 0 1 .5.5V6a.5.5 0 0 1-1 0V4.5A.5.5 0 0 1 8 4M3.732 5.732a.5.5 0 0 1 .707 0l.915.914a.5.5 0 1 1-.708.708l-.914-.915a.5.5 0 0 1 0-.707M2 10a.5.5 0 0 1 .5-.5h1.586a.5.5 0 0 1 0 1H2.5A.5.5 0 0 1 2 10m9.5 0a.5.5 0 0 1 .5-.5h1.5a.5.5 0 0 1 0 1H12a.5.5 0 0 1-.5-.5m.754-4.246a.39.39 0 0 0-.527-.02L7.547 9.31a.91.91 0 1 0 1.302 1.258l3.434-4.297a.39.39 0 0 0-.029-.518z\"/><path fill-rule=\"evenodd\" d=\"M0 10a8 8 0 1 1 15.547 2.661c-.442 1.253-1.845 1.602-2.932 1.25C11.309 13.488 9.475 13 8 13c-1.474 0-3.31.488-4.615.911-1.087.352-2.49.003-2.932-1.25A8 8 0 0 1 0 10m8-7a7 7 0 0 0-6.603 9.329c.203.575.923.876 1.68.63C4.397 12.533 6.358 12 8 12s3.604.532 4.923.96c.757.245 1.477-.056 1.68-.631A7 7 0 0 0 8 3\"/></svg>",
  "code-slash" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M10.478 1.647a.5.5 0 1 0-.956-.294l-4 13a.5.5 0 0 0 .956.294zM4.854 4.146a.5.5 0 0 1 0 .708L1.707 8l3.147 3.146a.5.5 0 0 1-.708.708l-3.5-3.5a.5.5 0 0 1 0-.708l3.5-3.5a.5.5 0 0 1 .708 0m6.292 0a.5.5 0 0 0 0 .708L14.293 8l-3.147 3.146a.5.5 0 0 0 .708.708l3.5-3.5a.5.5 0 0 0 0-.708l-3.5-3.5a.5.5 0 0 0-.708 0\"/></svg>",
  "question-circle" = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" fill=\"currentColor\" class=\"step-icon-svg\" aria-hidden=\"true\" focusable=\"false\"><path d=\"M8 15A7 7 0 1 1 8 1a7 7 0 0 1 0 14m0 1A8 8 0 1 0 8 0a8 8 0 0 0 0 16\"/><path d=\"M5.255 5.786a.237.237 0 0 0 .241.247h.825c.138 0 .248-.113.266-.25.09-.656.54-1.134 1.342-1.134.686 0 1.314.343 1.314 1.168 0 .635-.374.927-.965 1.371-.673.489-1.206 1.06-1.168 1.987l.003.217a.25.25 0 0 0 .25.246h.811a.25.25 0 0 0 .25-.25v-.105c0-.718.273-.927 1.01-1.486.609-.463 1.244-.977 1.244-2.056 0-1.511-1.276-2.241-2.673-2.241-1.267 0-2.655.59-2.75 2.286m1.557 5.763c0 .533.425.927 1.01.927.609 0 1.028-.394 1.028-.927 0-.552-.42-.94-1.029-.94-.584 0-1.009.388-1.009.94\"/></svg>"
)
step_icon_html <- function(name) {
  svg <- STEP_ICONS[[name]]
  if (is.null(svg)) stop("Unknown step icon: ", name)
  htmltools::HTML(svg)
}
# The workflow order of the tabs (AT38). Step numbers, the step bar, the phone icon bar, the progress meter and the R Code script all follow this one list.
# "help" is a tab but not a step (no tick). app.js keeps a copy (STEPS) that tests check against this list.
TAB_ORDER <- c("data", "eda", "partition", "tree", "report", "model", "score", "hier", "indirect", "predictive", "whatif", "causal", "othermethods", "autodash", "ai_studio", "ai_summary", "rcode", "help")
tab_no <- function(id) { i <- match(id, TAB_ORDER); if (is.na(i)) stop("Unknown tab id: ", id); i }

# Step navigation title: icon, numbered label and a tick once the step is done (set by app.js).
step_title <- function(n, label, short = label, icon, gloss_key) htmltools::tags$span(
  class = "step gtip", `data-step` = n, `data-icon` = icon, `data-gloss` = gloss_key, `data-bs-title` = gloss(gloss_key),
  htmltools::tags$span(class = "step-icon", `aria-hidden` = "true",
    step_icon_html(icon),
    htmltools::tags$span(class = "step-check", `aria-hidden` = "true", htmltools::HTML('<svg viewBox="0 0 12 12" width="10" height="10"><path d="M2.5 6.3l2.3 2.3 4.7-5" fill="none" stroke="currentColor" stroke-width="1.9" stroke-linecap="round" stroke-linejoin="round"/></svg>'))),
  htmltools::tags$span(class = "step-meta",
    htmltools::tags$span(class = "step-num", `aria-hidden` = "true", n),
    htmltools::tags$span(class = "step-label", htmltools::tags$span(class = "lbl-full", label), htmltools::tags$span(class = "lbl-short", short))))

# ---------- v2.0 Guided Studio navigation (AT41) ----------
# One list drives the desktop sidebar and the phone drawer. To add a family (for example "7. AI & AI Packages"),
# append one entry here and put its tab ids in TAB_ORDER; group numbers come from the list position.
# "sub" adds quick links under the active item that set a radio input on that tab.
TAB_ICONS <- c(data = "table", eda = "search", partition = "layout-split", tree = "diagram-3", report = "graph-up", model = "bar-chart",
               score = "bullseye", hier = "layers", indirect = "mediation", predictive = "cpu", whatif = "sliders", causal = "branches", othermethods = "rules",
               autodash = "speedometer2", ai_studio = "sparkles", ai_summary = "file-text", rcode = "code-slash", help = "question-circle")
NAV_GROUPS <- list(
  list(id = "setup", label = "Data & Setup", items = list(list(tab = "data", label = "Upload & Dataset"))),
  list(id = "explore", label = "Exploratory", items = list(list(tab = "eda", label = "Explore Data", sub = "eda_plot_kind"))),
  list(id = "trees", label = "Interactive Trees", items = list(
    list(tab = "partition", label = "Partition (Train / Validation / Test)"), list(tab = "tree", label = "Interactive Tree", sub = "algorithm"),
    list(tab = "report", label = "Model Report"), list(tab = "model", label = "Tree-Variables Model"), list(tab = "score", label = "Tree Score"))),
  list(id = "stats", label = "Regression & Stats", items = list(list(tab = "hier", label = "Hierarchical Regression"), list(tab = "indirect", label = "Indirect Effects & Mediation"))),
  list(id = "predict", label = "Predictive & Discovery", items = list(list(tab = "predictive", label = "Predictive Modeling Studio"),
    list(tab = "whatif", label = "What-If Simulator"), list(tab = "causal", label = "Causal Forest"),
    list(tab = "othermethods", label = "Discovery & Rules"), list(tab = "autodash", label = "Auto Dashboard"))),
  list(id = "ai", label = "AI Studio", items = list(list(tab = "ai_studio", label = "AI Studio"), list(tab = "ai_summary", label = "AI Summary"))),
  list(id = "code", label = "R Code & Help", items = list(list(tab = "rcode", label = "R Code"), list(tab = "help", label = "Help & Documentation"))))
nav_tabs <- function() unlist(lapply(NAV_GROUPS, function(g) vapply(g$items, function(it) it$tab, character(1))), use.names = FALSE)
nav_label <- function(id) { for (g in NAV_GROUPS) for (it in g$items) if (identical(it$tab, id)) return(it$label); id }
# Glossary key for each sidebar quick-jump button (algorithm and Explore view), so every quick link has a tooltip (AT22).
nav_sub_keys <- function(input) switch(input,
  eda_plot_kind = vapply(EXPLORE_KINDS, function(k) k$key, character(1)),
  algorithm = c(partition = "algo_partition", cart = "algo_cart", ctree = "algo_ctree", chaid = "algo_chaid", c50 = "algo_c50"),
  stop("Unknown sidebar quick-link input: ", input))
nav_sub_choices <- function(input) switch(input,
  eda_plot_kind = vapply(EXPLORE_KINDS, function(k) k$short, character(1)),
  algorithm = vapply(ALGOS, function(a) a$short, character(1)),
  stop("Unknown sidebar quick-link input: ", input))
CHECK_SVG <- '<svg viewBox="0 0 12 12" width="10" height="10" aria-hidden="true" focusable="false"><path d="M2.5 6.3l2.3 2.3 4.7-5" fill="none" stroke="currentColor" stroke-width="1.9" stroke-linecap="round" stroke-linejoin="round"/></svg>'
CHEV_SVG <- '<svg class="sb-chev" viewBox="0 0 16 16" width="14" height="14" aria-hidden="true" focusable="false"><path d="M4 6l4 4 4-4" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"/></svg>'
BRAND_SVG <- '<svg class="brand-mark" viewBox="0 0 24 24" width="30" height="30" aria-hidden="true" focusable="false"><rect width="24" height="24" rx="6" fill="#1D4ED8"/><rect x="9.5" y="4" width="5" height="4" rx="1.2" fill="#FFFFFF"/><rect x="4" y="15.5" width="5" height="4" rx="1.2" fill="#BFD3FA"/><rect x="15" y="15.5" width="5" height="4" rx="1.2" fill="#FFFFFF"/><path d="M12 8v3.8M6.5 15.5v-2.2h11v2.2" fill="none" stroke="#BFD3FA" stroke-width="1.6" stroke-linecap="round"/></svg>'

sb_item <- function(it) {
  key <- paste0("tab_", it$tab)
  btn <- htmltools::tags$button(type = "button", class = "sb-item gtip", `data-tab` = it$tab, `data-step` = tab_no(it$tab), `data-gloss` = key, `data-bs-title` = gloss(key), `data-bs-placement` = "right",
    htmltools::tags$span(class = "sb-ico", step_icon_html(TAB_ICONS[[it$tab]])),
    htmltools::tags$span(class = "sb-label", it$label),
    htmltools::tags$span(class = "sb-check", `aria-hidden` = "true", htmltools::HTML(CHECK_SVG)))
  if (is.null(it$sub)) return(btn)
  ch <- nav_sub_choices(it$sub)
  htmltools::tagList(btn, htmltools::tags$div(class = "sb-subs", `data-for` = it$tab, hidden = NA,
    lapply(names(ch), function(v) {
      b <- htmltools::tags$button(type = "button", class = "sb-sub", `data-input` = it$sub, `data-choice` = v, ch[[v]])
      k <- nav_sub_keys(it$sub); if (v %in% names(k)) tip(b, unname(k[[v]])) else b
    })))
}

studio_sidebar <- function() {
  stopifnot(identical(nav_tabs(), TAB_ORDER))   # sidebar order is the workflow order (AT38)
  htmltools::tagList(
    htmltools::tags$aside(id = "studio-sidebar", class = "studio-sidebar", `aria-label` = "Analysis steps",
      htmltools::tags$div(class = "sb-brand",
        htmltools::HTML(BRAND_SVG),
        htmltools::tags$div(class = "sb-brand-text",
          htmltools::tags$div(class = "sb-title", "Decision Tree ", htmltools::tags$b("Pro")),
          htmltools::tags$div(class = "sb-subtitle", htmltools::tags$span(class = "sb-ver", paste0("v", APP_VERSION)), "Guided Studio")),
        tip(htmltools::tags$button(id = "sb_collapse", type = "button", class = "sb-collapse", `aria-label` = "Collapse the sidebar", `aria-expanded` = "true",
          htmltools::HTML('<svg viewBox="0 0 16 16" width="16" height="16" aria-hidden="true" focusable="false"><rect x="1.5" y="2" width="13" height="12" rx="2" fill="none" stroke="currentColor" stroke-width="1.4"/><path d="M6 2v12" stroke="currentColor" stroke-width="1.4"/><path d="M11 6l-2 2 2 2" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round"/></svg>')), "nav_collapse"),
        tip(htmltools::tags$button(id = "sb_close", type = "button", class = "sb-close", `aria-label` = "Close navigation", "\u00d7"), "nav_drawer")),
      htmltools::tags$nav(class = "sb-nav", `aria-label` = "Workflow groups",
        lapply(seq_along(NAV_GROUPS), function(i) {
          g <- NAV_GROUPS[[i]]; key <- paste0("navg_", g$id)
          htmltools::tags$div(class = "sb-group", `data-group` = g$id, `data-gno` = i,
            htmltools::tags$button(type = "button", class = "sb-group-head gtip", `aria-expanded` = "true", `data-gloss` = key, `data-bs-title` = gloss(key), `data-bs-placement` = "right",
              htmltools::tags$span(class = "sb-gnum", i), htmltools::tags$span(class = "sb-glabel", paste0(i, ". ", g$label)), htmltools::HTML(CHEV_SVG)),
            htmltools::tags$div(class = "sb-items", lapply(g$items, sb_item)))
        })),
      htmltools::tags$div(class = "project-sidebar",
        tinput(shiny::downloadButton("project_save", "Save project", class = "btn-sm"), "project_save"),
        tinput(shiny::fileInput("project_load_sidebar", lab("Load project", "project_load"), accept = ".rds", buttonLabel = "Browse", placeholder = "Choose .dtp.rds"), "project_load")),
      htmltools::tags$div(class = "sb-foot gtip", tabindex = "0", `data-gloss` = "studio_privacy", `data-bs-title` = gloss("studio_privacy"),
        htmltools::HTML('<svg viewBox="0 0 16 16" width="18" height="18" aria-hidden="true" focusable="false"><path d="M8 1l1.6 4.4L14 7l-4.4 1.6L8 13l-1.6-4.4L2 7l4.4-1.6z" fill="currentColor"/><path d="M13 11l.6 1.4L15 13l-1.4.6L13 15l-.6-1.4L11 13l1.4-.6z" fill="currentColor" opacity=".6"/></svg>'),
        htmltools::tags$div(class = "sb-foot-text", htmltools::tags$b("Guided. Reproducible. Insightful."), htmltools::tags$span("Built for data science teams.")))),
    htmltools::tags$div(id = "sb-backdrop", class = "sb-backdrop", `aria-hidden` = "true"),
    htmltools::tags$header(id = "studio-mbar", class = "studio-mbar",
      tip(htmltools::tags$button(id = "sb_open", type = "button", class = "sb-burger", `aria-label` = "Open navigation", `aria-controls` = "studio-sidebar", `aria-expanded` = "false",
        htmltools::HTML('<svg viewBox="0 0 20 20" width="22" height="22" aria-hidden="true" focusable="false"><path d="M3 5.5h14M3 10h14M3 14.5h14" stroke="currentColor" stroke-width="1.9" stroke-linecap="round"/></svg>')), "nav_drawer"),
      htmltools::HTML(sub('width="30" height="30"', 'width="26" height="26"', BRAND_SVG)),
      htmltools::tags$div(class = "mbar-text", htmltools::tags$span(id = "mbar-group", class = "mbar-group", paste0("1. ", NAV_GROUPS[[1]]$label)),
        htmltools::tags$span(id = "mbar-title", class = "mbar-title", NAV_GROUPS[[1]]$items[[1]]$label)),
      tip(htmltools::tags$button(type = "button", class = "mbar-help", `data-goto` = "help", `aria-label` = "Help", "?"), "tab_help")))
}

# Mini illustrations for the landing workflow preview (decorative).
FLOW_SVG <- list(
  eda = paste0('<svg viewBox="0 0 120 70" aria-hidden="true" focusable="false">', paste(vapply(0:27, function(k) {
    r <- k %/% 7; c <- k %% 7; op <- c(.15, .35, .6, .9)[(r * 3 + c * 5) %% 4 + 1]
    fill <- if (k %in% c(4, 12, 20)) "#7C3AED" else "#2563EB"
    sprintf('<rect x="%d" y="%d" width="14" height="14" rx="2" fill="%s" fill-opacity="%.2f"/>', 4 + c * 16, 4 + r * 16, fill, op) }, character(1)), collapse = ""), '</svg>'),
  tree = '<svg viewBox="0 0 120 70" aria-hidden="true" focusable="false"><path d="M60 12L32 34M60 12l28 22M32 34L18 58M32 34l14 24M88 34L74 58M88 34l14 24" stroke="#2563EB" stroke-width="2" fill="none"/><circle cx="60" cy="12" r="7" fill="#1D4ED8"/><circle cx="32" cy="34" r="6" fill="#2563EB"/><circle cx="88" cy="34" r="6" fill="#2563EB"/><rect x="12" y="54" width="12" height="10" rx="2" fill="#60A5FA"/><rect x="40" y="54" width="12" height="10" rx="2" fill="#60A5FA"/><rect x="68" y="54" width="12" height="10" rx="2" fill="#60A5FA"/><rect x="96" y="54" width="12" height="10" rx="2" fill="#60A5FA"/></svg>',
  indirect = '<svg viewBox="0 0 120 70" aria-hidden="true" focusable="false"><rect x="4" y="10" width="26" height="20" rx="4" fill="#EEF4FE" stroke="#2563EB" stroke-width="1.5"/><text x="17" y="24" font-size="11" text-anchor="middle" fill="#1D4ED8" font-weight="700">X</text><rect x="47" y="10" width="26" height="20" rx="4" fill="#EEF4FE" stroke="#2563EB" stroke-width="1.5"/><text x="60" y="24" font-size="11" text-anchor="middle" fill="#1D4ED8" font-weight="700">M</text><rect x="90" y="10" width="26" height="20" rx="4" fill="#EEF4FE" stroke="#2563EB" stroke-width="1.5"/><text x="103" y="24" font-size="11" text-anchor="middle" fill="#1D4ED8" font-weight="700">Y</text><path d="M30 20h15M73 20h15" stroke="#1D4ED8" stroke-width="1.8"/><path d="M41 16.5l4.5 3.5-4.5 3.5M84 16.5l4.5 3.5-4.5 3.5" fill="#1D4ED8"/><path d="M17 30v14h86V30" fill="none" stroke="#94A3B8" stroke-width="1.4"/><rect x="34" y="40" width="52" height="16" rx="4" fill="#FFFFFF" stroke="#94A3B8"/><text x="60" y="51.5" font-size="8" text-anchor="middle" fill="#475569">Indirect effect</text></svg>',
  rcode = '<svg viewBox="0 0 120 70" aria-hidden="true" focusable="false"><rect x="6" y="4" width="108" height="62" rx="6" fill="#FFFFFF" stroke="#CBD5E1"/><path d="M6 16h108" stroke="#E2E8F0"/><circle cx="14" cy="10" r="2.4" fill="#EF4444"/><circle cx="22" cy="10" r="2.4" fill="#F59E0B"/><circle cx="30" cy="10" r="2.4" fill="#22C55E"/><rect x="16" y="24" width="34" height="4" rx="2" fill="#2563EB"/><rect x="54" y="24" width="24" height="4" rx="2" fill="#94A3B8"/><rect x="24" y="33" width="44" height="4" rx="2" fill="#60A5FA"/><rect x="24" y="42" width="30" height="4" rx="2" fill="#94A3B8"/><rect x="16" y="51" width="50" height="4" rx="2" fill="#2563EB"/><rect x="70" y="51" width="18" height="4" rx="2" fill="#CBD5E1"/></svg>')
FLOW_STEPS <- list(
  list(tab = "eda", title = "Exploratory Plots", desc = "Correlation, heatmap, network and chord"),
  list(tab = "tree", title = "Interactive Decision Tree", desc = "Partition, CART, CHAID, C5.0 and more"),
  list(tab = "indirect", title = "Indirect Effects Path Diagram", desc = "Mediation and path analysis"),
  list(tab = "rcode", title = "Reproducible R Code", desc = "Review, export and run your analysis"))
DS_ICONS <- list(
  people = '<svg viewBox="0 0 20 20" width="20" height="20" aria-hidden="true" focusable="false"><circle cx="7.5" cy="6.5" r="3" fill="none" stroke="currentColor" stroke-width="1.6"/><path d="M2 17c0-3 2.5-5 5.5-5s5.5 2 5.5 5" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/><circle cx="14" cy="7.5" r="2.4" fill="none" stroke="currentColor" stroke-width="1.4"/><path d="M14.5 12.2c2 .4 3.5 2 3.5 4.3" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/></svg>',
  bars = '<svg viewBox="0 0 20 20" width="20" height="20" aria-hidden="true" focusable="false"><path d="M3 17h14" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/><rect x="4" y="9" width="3" height="6" rx="1" fill="currentColor"/><rect x="8.5" y="5" width="3" height="10" rx="1" fill="currentColor" opacity=".7"/><rect x="13" y="11" width="3" height="4" rx="1" fill="currentColor" opacity=".45"/></svg>',
  dots = '<svg viewBox="0 0 20 20" width="20" height="20" aria-hidden="true" focusable="false"><circle cx="5" cy="13" r="2" fill="currentColor"/><circle cx="9" cy="8" r="2" fill="currentColor" opacity=".7"/><circle cx="13" cy="11" r="2" fill="currentColor" opacity=".55"/><circle cx="15.5" cy="5" r="2" fill="currentColor"/><path d="M3 17h14" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/></svg>')

ds_card <- function(key) {
  s <- SAMPLES[[key]]
  htmltools::tags$button(type = "button", class = "ds-card gtip", `data-sample` = key, `data-gloss` = "sample_card", `data-bs-title` = gloss("sample_card"), `aria-pressed` = "false",
    htmltools::tags$span(class = "ds-ico", htmltools::HTML(DS_ICONS[[s$icon %||% "bars"]])),
    htmltools::tags$span(class = "ds-text", htmltools::tags$span(class = "ds-name", s$name),
      htmltools::tags$span(class = "ds-meta", sprintf("%s rows, %d cols \u00b7 %s", fmt_n(s$rows), s$cols, s$kind))),
    htmltools::tags$span(class = "ds-check", `aria-hidden` = "true", htmltools::HTML(CHECK_SVG)))
}

flow_step <- function(i) {
  st <- FLOW_STEPS[[i]]
  htmltools::tags$button(type = "button", class = "flow-step gtip", `data-goto` = st$tab, `data-gloss` = paste0("tab_", st$tab), `data-bs-title` = gloss(paste0("tab_", st$tab)),
    htmltools::tags$span(class = "flow-top", htmltools::tags$span(class = "flow-num", i), htmltools::tags$span(class = "flow-title", st$title)),
    htmltools::tags$span(class = "flow-desc", st$desc),
    htmltools::tags$span(class = "flow-art", htmltools::HTML(FLOW_SVG[[st$tab]])))
}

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
  arrow <- htmltools::tags$span(class = "flow-arrow", `aria-hidden` = "true", htmltools::HTML('<svg viewBox="0 0 16 16" width="16" height="16"><path d="M2 8h11M9 4l4 4-4 4" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round"/></svg>'))
  bslib::nav_panel(step_title(tab_no("data"), "Data", icon = "table", gloss_key = "tab_data"), value = "data",
    htmltools::tags$div(class = "studio-landing",
      htmltools::tags$div(class = "studio-hero-head",
        htmltools::tags$div(htmltools::tags$h1(class = "studio-h1", "Start Your Analysis"),
          htmltools::tags$p(class = "studio-sub", "Upload your data or choose a built-in dataset to begin exploring with decision trees and more.")),
        tip(htmltools::tags$button(type = "button", class = "btn studio-help-link", `data-goto` = "help",
          htmltools::tags$span(class = "sb-ico", `aria-hidden` = "true", step_icon_html("question-circle")), "Help"), "tab_help")),
      htmltools::tags$div(class = "studio-hero",
        htmltools::tags$div(class = "card gcard studio-card upload-card", `data-gloss` = "upload",
          htmltools::tags$div(class = "card-body",
            htmltools::tags$div(class = "studio-card-title", htmltools::tags$h2("Upload Dataset"), info("upload")),
            htmltools::tags$p(class = "studio-card-sub", "Drag and drop your file here"),
            htmltools::tags$div(id = "dropzone", class = "dropzone",
              htmltools::tags$span(class = "dz-cloud", `aria-hidden` = "true", htmltools::HTML('<svg viewBox="0 0 48 40" width="54" height="45" aria-hidden="true" focusable="false"><path d="M14 32H11a9 9 0 0 1-1-17.9A12 12 0 0 1 33.3 10 8.5 8.5 0 0 1 37 32h-3" fill="none" stroke="currentColor" stroke-width="2.6" stroke-linecap="round" stroke-linejoin="round"/><path d="M24 36V20M18 25.5l6-6 6 6" fill="none" stroke="currentColor" stroke-width="2.6" stroke-linecap="round" stroke-linejoin="round"/></svg>')),
              htmltools::tags$div(class = "dz-title", "Drag & Drop File"), htmltools::tags$div(class = "dz-or", "or"),
              tinput(shiny::fileInput("upload", NULL, accept = c(".csv", ".txt", "text/csv", ".xlsx", ".xls", ".rds"), buttonLabel = "Browse Files", placeholder = "No file yet"), "upload"),
              htmltools::tags$div(class = "dz-formats", "Supported formats: CSV, Excel (.xlsx, .xls), RDS."),
              htmltools::tags$div(class = "fmt-badges",
                htmltools::tags$span(class = "fmt-badge", htmltools::tags$span(class = "fmt-ico fmt-csv", "CSV"), "CSV"),
                htmltools::tags$span(class = "fmt-badge", htmltools::tags$span(class = "fmt-ico fmt-xls", "X"), "Excel"),
                htmltools::tags$span(class = "fmt-badge", htmltools::tags$span(class = "fmt-ico fmt-rds", "RDS"), "RDS"))),
            tinput(shiny::fileInput("project_load_data", lab("Load a saved project (.dtp.rds)", "project_load"), accept = ".rds", buttonLabel = "Browse", placeholder = "Choose a project"), "project_load"),
            htmltools::tags$div(class = "data-status", shiny::uiOutput("data_notes")))),
        htmltools::tags$div(class = "card gcard studio-card builtin-card", `data-gloss` = "sample",
          htmltools::tags$div(class = "card-body",
            htmltools::tags$div(class = "studio-card-title", htmltools::tags$h2("Choose a Built-In Dataset"), info("sample")),
            htmltools::tags$p(class = "studio-card-sub", "Start with a sample dataset to explore features."),
            htmltools::tags$div(class = "ds-list", role = "group", `aria-label` = "Built-in datasets", lapply(BUILTIN_CARDS, ds_card)),
            htmltools::tags$details(class = "ds-all",
              htmltools::tags$summary("View all datasets ", htmltools::tags$span(`aria-hidden` = "true", "\u2192")),
              htmltools::tags$div(class = "ds-all-body",
                tinput(shiny::selectInput("sample", lab("All sample datasets", "sample"), choices = sample_choices()), "sample"),
                pbtn("load_sample", "Load sample", "sample", "\u21e9")))))),
      htmltools::tags$div(class = "card gcard studio-card studio-flow", `data-gloss` = "landing_workflow",
        htmltools::tags$div(class = "card-body",
          htmltools::tags$div(class = "studio-card-title flow-head", htmltools::tags$h2("Your Analysis Workflow"), info("landing_workflow")),
          htmltools::tags$p(class = "studio-card-sub flow-sub", "Preview the guided studio journey from data to insight."),
          htmltools::tags$div(class = "flow-steps", flow_step(1), arrow, flow_step(2), arrow, flow_step(3), arrow, flow_step(4)))),
      htmltools::tags$p(class = "studio-privacy",
        htmltools::HTML('<svg viewBox="0 0 16 16" width="16" height="16" aria-hidden="true" focusable="false"><path d="M8 1.2l5.5 2v4.3c0 3.3-2.3 6.1-5.5 7.3-3.2-1.2-5.5-4-5.5-7.3V3.2z" fill="none" stroke="currentColor" stroke-width="1.4"/><path d="M5.6 8.1l1.7 1.7 3.2-3.4" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linecap="round" stroke-linejoin="round"/></svg>'),
        "Your data stays private. Analysis is secure, reproducible, and fully auditable."),
      htmltools::tags$div(class = "studio-section-head", htmltools::tags$h2("Outcome and column roles"),
        htmltools::tags$p(class = "studio-card-sub", "Pick the outcome (Y), then check each column's modeling type and role before you explore or model."))),
    bslib::layout_columns(col_widths = c(4, 8),
      htmltools::tags$div(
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
  bslib::nav_panel(step_title(tab_no("partition"), "Partition", icon = "layout-split", gloss_key = "tab_partition"), value = "partition",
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

# Put a glossary tooltip on each choice of a radio group (the whole choice label, so the radio input itself
# sits inside the tooltip host). keys is a named character vector: choice value -> glossary key.
radio_choice_tips <- function(tag, keys) {
  if (!inherits(tag, "shiny.tag")) { if (is.list(tag)) return(lapply(tag, radio_choice_tips, keys = keys)); return(tag) }
  if (identical(tag$name, "label") && any(grepl("radio", tag$attribs$class))) {
    inp <- Filter(function(ch) inherits(ch, "shiny.tag") && identical(ch$name, "input"), tag$children)
    val <- if (length(inp)) inp[[1]]$attribs$value else NULL
    if (!is.null(val) && val %in% names(keys)) return(tip(tag, keys[[val]]))
  }
  tag$children <- lapply(tag$children, radio_choice_tips, keys = keys); tag
}

# Prominent segmented control: one choice per tree algorithm, each with its own tooltip (AT30).
algo_toggle_ui <- function() {
  keys <- c(partition = "algo_partition", cart = "algo_cart", ctree = "algo_ctree", chaid = "algo_chaid", c50 = "algo_c50")
  htmltools::tags$div(class = "algo-toggle", role = "group", `aria-label` = "Tree algorithm",
    htmltools::tags$div(class = "algo-title", lab("Tree algorithm", "algo_toggle")),
    radio_choice_tips(shiny::radioButtons("algorithm", NULL, selected = "partition", inline = TRUE, choiceValues = names(ALGOS),
      choiceNames = lapply(names(ALGOS), function(a) htmltools::tags$span(class = "algo-name", ALGOS[[a]]$short))), keys))
}

tab_tree <- function() {
  bslib::nav_panel(step_title(tab_no("tree"), "Tree", icon = "diagram-3", gloss_key = "tab_tree"), value = "tree",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(width = 300, open = "desktop", title = "Tree settings",
        shiny::conditionalPanel("input.algorithm == 'partition'", tinput(shiny::selectInput("criterion", lab("Split criterion", "criterion"), c("LogWorth" = "logworth")), "criterion")),
        tinput(shiny::numericInput("min_size", lab("Minimum size split", "min_size"), 5, min = 1, step = 1), "min_size"),
        tinput(shiny::numericInput("max_depth", lab("Maximum depth", "max_depth"), 6, min = 1, max = 14, step = 1), "max_depth"),
        tinput(shiny::numericInput("small_n", lab("Small-group flag: n below", "small_n_setting"), 30, min = 2, max = 1000, step = 1), "small_n_setting"),
        shiny::conditionalPanel("input.algorithm == 'partition'", tinput(shiny::numericInput("min_logworth", lab("Minimum LogWorth", "min_logworth"), 2, min = 0, step = 0.5), "min_logworth")),
        htmltools::tags$details(class = "algo-settings", id = "algo-settings", htmltools::tags$summary(lab("Algorithm settings", "algo_settings")),
          shiny::conditionalPanel("input.algorithm == 'partition'", htmltools::tags$p(class = "small text-muted", "Partition uses the settings above.")),
          shiny::conditionalPanel("input.algorithm == 'cart'", tinput(shiny::numericInput("cp", lab("Complexity parameter (cp)", "cp"), 0.01, min = 0, max = 1, step = 0.005), "cp"),
            tinput(shiny::checkboxInput("one_se", lab("1-SE rule when Go picks the size", "one_se"), FALSE), "one_se")),
          shiny::conditionalPanel("input.algorithm == 'ctree'", tinput(shiny::numericInput("alpha", lab("Significance level (alpha)", "alpha"), 0.05, min = 0.0001, max = 1, step = 0.01), "alpha")),
          shiny::conditionalPanel("input.algorithm == 'chaid'",
            tinput(shiny::numericInput("chaid_alpha_split", lab("Split level", "chaid_alpha_split"), 0.05, min = 0.0001, max = 1, step = 0.01), "chaid_alpha_split"),
            tinput(shiny::numericInput("chaid_alpha_merge", lab("Merge level", "chaid_alpha_merge"), 0.05, min = 0.0001, max = 1, step = 0.01), "chaid_alpha_merge"),
            tinput(shiny::numericInput("chaid_bins", lab("Bins for numbers", "chaid_bins"), 10, min = 3, max = 20, step = 1), "chaid_bins")),
          shiny::conditionalPanel("input.algorithm == 'c50'", htmltools::tags$p(class = "small text-muted", "C5.0 uses Minimum size split as its minimum cases per branch. It needs a categorical Y."))),
        tinput(shiny::textInput("search_var", lab("Find a variable", "search"), placeholder = "e.g. age"), "search")),
      algo_toggle_ui(),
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
            htmltools::HTML('<svg width="44" height="14" aria-hidden="true"><line x1="2" y1="4" x2="42" y2="4" stroke="#5B7BA8" stroke-width="2"/><line x1="2" y1="11" x2="42" y2="11" stroke="#5B7BA8" stroke-width="6"/></svg>'), " Branch width = n"),
          tip(htmltools::tags$button(id = "btn_reset_layout", type = "button", class = "btn btn-outline-primary btn-sm", "Reset layout"), "reset_layout"),
          tip(htmltools::tags$button(id = "btn_fit_tree", type = "button", class = "btn btn-outline-primary btn-sm", `aria-pressed` = "false", "Fit tree"), "fit_tree"),
          # v2.2.2 AT50: full-screen Interactive Tree workspace (handled in www/app.js)
          tip(htmltools::tags$button(id = "btn_fullscreen", type = "button", class = "btn btn-outline-primary btn-sm", `aria-pressed` = "false",
            htmltools::HTML('<svg class="svg-ico fs-ico" viewBox="0 0 16 16" width="14" height="14" aria-hidden="true" focusable="false"><path d="M2 6V2h4M10 2h4v4M14 10v4h-4M6 14H2v-4" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"/></svg>'), "Full screen"), "full_screen"),
          tip(htmltools::tags$button(id = "btn_exit_fullscreen", type = "button", class = "btn btn-primary btn-sm fs-exit",
            htmltools::HTML('<svg class="svg-ico fs-ico" viewBox="0 0 16 16" width="14" height="14" aria-hidden="true" focusable="false"><path d="M6 2v4H2M14 6h-4V2M10 14v-4h4M2 10h4v4" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"/></svg>'), "Exit full screen"), "exit_full_screen")),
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
  bslib::nav_panel(step_title(tab_no("report"), "Model report", "Report", icon = "graph-up", gloss_key = "tab_report"), value = "report",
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
  bslib::nav_panel(step_title(tab_no("score"), "Score", icon = "bullseye", gloss_key = "tab_score"), value = "score",
    bslib::layout_columns(col_widths = c(4, 8),
      gcard("Score a new file", "score_upload",
        tinput(shiny::fileInput("score_file", lab("Upload rows to score", "score_upload"), accept = c(".csv", ".txt", ".xlsx", ".xls", ".rds"), buttonLabel = "Upload file"), "score_upload"),
        shiny::uiOutput("score_required"),
        shiny::uiOutput("score_map"),
        tinput(shiny::checkboxInput("include_probs", lab("Include probabilities", "include_probs"), TRUE), "include_probs"),
        pbtn("btn_score", "Score", "score_upload", "\u2713"),
        tip(shiny::downloadButton("dl_scored", "Download scored CSV", class = "btn-primary btn-lg-touch"), "score_download")),
      htmltools::tags$div(shiny::uiOutput("score_summary"),
        gcard("Scored rows", "predicted", DT::DTOutput("score_table")))))
}

tab_model <- function() {
  bslib::nav_panel(step_title(tab_no("model"), "Tree-variables model", "Model", icon = "bar-chart", gloss_key = "tab_model"), value = "model",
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
  bslib::nav_panel(step_title(tab_no("hier"), "Hierarchical", "Hier", icon = "layers", gloss_key = "tab_hier"), value = "hier",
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

# Segmented control for the Explore correlation views (AT35): one tooltip per view.
explore_toggle_ui <- function() {
  keys <- stats::setNames(vapply(EXPLORE_KINDS, function(k) k$key, ""), names(EXPLORE_KINDS))
  htmltools::tags$div(class = "algo-toggle explore-toggle", role = "group", `aria-label` = "Correlation view",
    htmltools::tags$div(class = "algo-title", lab("View", "explore_view")),
    radio_choice_tips(shiny::radioButtons("eda_plot_kind", NULL, selected = "heatmap", inline = TRUE, choiceValues = unname(names(EXPLORE_KINDS)),
      choiceNames = unname(lapply(EXPLORE_KINDS, function(k) htmltools::tags$span(class = "algo-name", k$short)))), keys))
}

tab_eda <- function() {
  bslib::nav_panel(step_title(tab_no("eda"), "Explore data", "Explore", icon = "search", gloss_key = "tab_eda"), value = "eda",
    htmltools::tags$div(class = "full-data-label", shiny::uiOutput("eda_n_label", inline = TRUE)),
    bslib::layout_columns(col_widths = c(4, 8),
      gcard("Variables and filter", "eda_vars",
        tinput(shiny::selectizeInput("eda_vars", lab("Variables", "eda_vars"), choices = NULL, multiple = TRUE, width = "100%"), "eda_vars"),
        tinput(shiny::selectInput("eda_filter_var", lab("Filter rows by", "eda_filter"), choices = c("(no filter)" = ""), width = "100%"), "eda_filter"),
        shiny::uiOutput("eda_filter_ui")),
      gcard("Correlation views", "corr_heatmap",
        explore_toggle_ui(),
        htmltools::tags$div(class = "inline-ctrls",
          shiny::conditionalPanel("input.eda_plot_kind != 'ggpairs'", tinput(shiny::radioButtons("eda_cor_method", lab("Method", "cor_method"), c("Pearson" = "pearson", "Spearman" = "spearman"), inline = TRUE), "cor_method")),
          shiny::conditionalPanel("input.eda_plot_kind == 'heatmap' || input.eda_plot_kind == 'ggcorrplot'", tinput(shiny::radioButtons("eda_cor_order", lab("Order", "cor_order"), c("Sorted" = "sorted", "Clustered" = "clustered"), inline = TRUE), "cor_order")),
          shiny::conditionalPanel("input.eda_plot_kind == 'ggcorrplot'",
            tinput(shiny::radioButtons("eda_gg_shape", lab("Cell shape", "explore_shape"), c("Square" = "square", "Circle" = "circle"), inline = TRUE), "explore_shape"),
            tinput(shiny::radioButtons("eda_gg_type", lab("Show", "explore_type"), c("Lower triangle" = "lower", "Full grid" = "full"), inline = TRUE), "explore_type"),
            tinput(shiny::checkboxInput("eda_gg_coef", lab("Show numbers", "explore_coef"), FALSE), "explore_coef"),
            tinput(shiny::checkboxInput("eda_gg_sig", lab("Cross out chance pairs", "explore_sig"), FALSE), "explore_sig")),
          shiny::conditionalPanel("input.eda_plot_kind == 'qgraph' || input.eda_plot_kind == 'circlize'",
            tinput(shiny::sliderInput("eda_thr", lab("Show links from r of", "explore_threshold"), min = 0.1, max = 0.9, value = 0.3, step = 0.05, width = "240px"), "explore_threshold")),
          shiny::conditionalPanel("input.eda_plot_kind == 'qgraph'", tinput(shiny::radioButtons("eda_qg_layout", lab("Layout", "explore_layout"), c("Spring" = "spring", "Circle" = "circle"), inline = TRUE), "explore_layout"))),
        shiny::conditionalPanel("input.eda_plot_kind == 'heatmap'", plotly::plotlyOutput("eda_cor_plot", height = "380px")),
        shiny::conditionalPanel("input.eda_plot_kind != 'heatmap'",
          shiny::uiOutput("eda_static_title"),
          shiny::plotOutput("eda_static_plot", height = "auto"),
          shiny::uiOutput("eda_static_note"),
          tip(shiny::downloadButton("dl_eda_png", "Download PNG", class = "btn-outline-primary btn-sm"), "explore_png")))),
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

tab_othermethods <- function() {
  bslib::nav_panel(step_title(tab_no("othermethods"), "Other methods", "Methods", icon = "rules", gloss_key = "tab_othermethods"), value = "othermethods",
    htmltools::tags$div(class = "full-data-label", shiny::uiOutput("om_n_label", inline = TRUE)),
    htmltools::tags$p(class = "note not-causal", id = "om_not_causal", "Model-based patterns, not causes: these methods show where the data and the model differ, not what would change the outcome."),
    gcard("Rule mining: groups that stand out", "om_rules",
      htmltools::tags$div(class = "ad-grid",
        htmltools::tags$div(class = "ad-col", shiny::uiOutput("om_focus_ui"),
          tinput(shiny::numericInput("om_min_n", lab("Minimum group size (rows)", "om_min_n"), 30, min = 5, step = 5, width = "100%"), "om_min_n")),
        htmltools::tags$div(class = "ad-col",
          tinput(shiny::radioButtons("om_max_len", lab("Conditions per group (at most)", "om_max_len"), c("1" = 1, "2" = 2, "3" = 3), selected = 2, inline = TRUE), "om_max_len"),
          tinput(shiny::selectInput("om_sort", lab("Sort groups by", "om_sort"), c("Highest lift / difference" = "lift_high", "Lowest lift / difference" = "lift_low", "Largest n" = "n", "Smallest adjusted p" = "p"), width = "100%"), "om_sort"),
          tinput(shiny::numericInput("om_top", lab("Groups in the chart", "om_top"), 8, min = 3, max = 15, step = 1, width = "100%"), "om_top")),
        htmltools::tags$div(class = "ad-col ad-go", pbtn("om_run", "Find groups", "om_run", "\u25b6"), shiny::uiOutput("om_status"))),
      shiny::uiOutput("om_head"),
      htmltools::tags$div(class = "om-anatomy", `data-gloss` = "om_anatomy", shiny::plotOutput("om_anatomy", height = "auto")),
      htmltools::tags$div(class = "ad-actions",
        tip(shiny::downloadButton("dl_om_png", "Download PNG", class = "btn-outline-primary btn-sm"), "om_png"),
        tip(shiny::downloadButton("dl_om_csv", "Download table (CSV)", class = "btn-outline-primary btn-sm"), "om_csv"))),
    gcard("How the groups overlap", "om_upset", shiny::plotOutput("om_upset", height = "auto")),
    gcard("All groups (sortable)", "om_table", DT::DTOutput("om_table"), shiny::uiOutput("om_detail")),
    gcard("SIRUS-style rules (in-app): stable rules from a random forest", "om_sirus",
      htmltools::tags$div(class = "ad-grid",
        htmltools::tags$div(class = "ad-col ad-trio",
          tinput(shiny::numericInput("om_si_trees", lab("Trees", "om_si_trees"), 300, min = 100, max = 1000, step = 100, width = "100%"), "om_si_trees"),
          tinput(shiny::selectInput("om_si_p0", lab("Stability", "om_si_p0"), c("2%" = 0.02, "4%" = 0.04, "8%" = 0.08), selected = 0.04, width = "100%"), "om_si_p0"),
          tinput(shiny::numericInput("om_si_seed", lab("Seed", "om_si_seed"), 1, min = 1, step = 1, width = "100%"), "om_si_seed")),
        htmltools::tags$div(class = "ad-col ad-go", pbtn("om_si_run", "Find stable rules", "om_si_run", "\u25b6"))),
      shiny::uiOutput("om_si_head"), DT::DTOutput("om_si_table")),
    gcard("Rules against a single tree (cross-validated)", "om_cmp",
      htmltools::tags$p(class = "note", "Is a short rule list as good as a tree? Both are refitted inside every fold on the Training rows and scored on the rows they did not see. Uses the Trees, Stability and Seed settings above."),
      htmltools::tags$div(class = "ad-actions", pbtn("om_cmp_run", "Compare with cross-validation", "om_cmp_run", "\u25b6")),
      shiny::uiOutput("om_cmp_head"), DT::DTOutput("om_cmp_table")),
    gcard("Where the model fails: error slicing", "om_errors",
      htmltools::tags$div(class = "ad-grid",
        htmltools::tags$div(class = "ad-col ad-trio",
          tinput(shiny::selectInput("om_er_folds", lab("Folds", "om_er_folds"), c("3" = 3, "5" = 5, "10" = 10), selected = 5, width = "100%"), "om_er_folds"),
          tinput(shiny::numericInput("om_er_trees", lab("Trees", "om_er_trees"), 200, min = 50, max = 1000, step = 50, width = "100%"), "om_er_trees"),
          tinput(shiny::numericInput("om_er_seed", lab("Seed", "om_er_seed"), 1, min = 1, step = 1, width = "100%"), "om_er_seed")),
        htmltools::tags$div(class = "ad-col", shiny::uiOutput("om_er_thr_ui")),
        htmltools::tags$div(class = "ad-col ad-go", pbtn("om_er_run", "Find model errors", "om_er_run", "\u25b6"))),
      shiny::uiOutput("om_er_head"),
      htmltools::tags$div(class = "om-exc", `data-gloss` = "om_exc", shiny::plotOutput("om_exc", height = "auto")),
      shiny::uiOutput("om_er_rows_head"), DT::DTOutput("om_er_rows"),
      shiny::uiOutput("om_er_groups_head"), DT::DTOutput("om_er_groups"),
      htmltools::tags$div(class = "ad-actions", tip(shiny::downloadButton("dl_om_er_csv", "Download rows with predictions (CSV)", class = "btn-outline-primary btn-sm"), "om_er_csv"))),
    gcard("What drives the model: SHAP and permutation importance", "om_explain",
      htmltools::tags$p(class = "note", "Uses the rows and settings of the error slicing above. SHAP values are computed for a random sample of at most 100 rows to keep it quick."),
      htmltools::tags$div(class = "ad-actions", pbtn("om_ex_run", "Explain the model", "om_ex_run", "\u25b6")),
      shiny::uiOutput("om_ex_head"),
      htmltools::tags$div(`data-gloss` = "om_dalex", shiny::plotOutput("om_dalex", height = "auto")),
      htmltools::tags$div(`data-gloss` = "om_shap", shiny::plotOutput("om_shap", height = "auto"))))
}

tab_autodash <- function() {
  bslib::nav_panel(step_title(tab_no("autodash"), "Auto dashboard", "Dashboard", icon = "speedometer2", gloss_key = "tab_autodash"), value = "autodash",
    htmltools::tags$div(class = "full-data-label", shiny::uiOutput("ad_n_label", inline = TRUE)),
    htmltools::tags$p(class = "note not-causal", id = "ad_not_causal", "Model-based patterns, not causes: the dashboard shows what the forest uses to predict, not what would change the outcome."),
    gcard("Model and observations", "ad_settings",
      htmltools::tags$p(class = "note", "A random forest (ranger) is fitted on a sample of the Training rows, then explained with modelStudio. Test rows are never used."),
      htmltools::tags$div(class = "ad-grid",
        htmltools::tags$div(class = "ad-col",
          shiny::uiOutput("ad_class_ui"),
          tinput(shiny::radioButtons("ad_mode", lab("Explain", "ad_mode"), c("Rows I pick" = "rows", "Rows from a tree node" = "node"), inline = TRUE), "ad_mode"),
          shiny::conditionalPanel("input.ad_mode != 'node'",
            tinput(shiny::selectizeInput("ad_rows", lab("Training rows to explain", "ad_rows"), choices = NULL, multiple = TRUE, width = "100%", options = list(maxItems = AD_OBS_MAX, placeholder = "Search a row number")), "ad_rows")),
          shiny::conditionalPanel("input.ad_mode == 'node'",
            tinput(shiny::selectInput("ad_node", lab("Tree node", "ad_node"), choices = NULL, width = "100%"), "ad_node"),
            shiny::uiOutput("ad_node_note")),
          tinput(shiny::numericInput("ad_obs_n", lab(sprintf("How many rows to explain (at most %d)", AD_OBS_MAX), "ad_obs_n"), AD_OBS_DEFAULT, min = 1, max = AD_OBS_MAX, step = 1, width = "100%"), "ad_obs_n")),
        htmltools::tags$div(class = "ad-col",
          htmltools::tags$div(class = "ad-trio",
            tinput(shiny::selectInput("ad_cap", lab("Row sample cap", "ad_cap"), choices = stats::setNames(AD_CAPS, format(AD_CAPS, big.mark = ",")), selected = AD_CAP_DEFAULT, width = "100%"), "ad_cap"),
            tinput(shiny::numericInput("ad_trees", lab("Trees", "ad_trees"), 200, min = 50, max = 500, step = 50, width = "100%"), "ad_trees"),
            tinput(shiny::numericInput("ad_seed", lab("Seed", "ad_seed"), 1, min = 1, step = 1, width = "100%"), "ad_seed")),
          tinput(shiny::radioButtons("ad_detail", lab("Detail", "ad_detail"), stats::setNames(names(AD_DETAIL), vapply(AD_DETAIL, function(z) z$label, "")), selected = "standard"), "ad_detail"),
          tinput(shiny::numericInput("ad_features", lab("Columns shown per plot", "ad_features"), 8, min = 3, max = 15, step = 1, width = "100%"), "ad_features")),
        htmltools::tags$div(class = "ad-col ad-go",
          pbtn("ad_generate", "Generate dashboard", "ad_generate", "\u25b6"),
          shiny::uiOutput("ad_status")))),
    gcard("Dashboard", "ad_dashboard", shiny::uiOutput("ad_frame")))
}

# Predictive Modeling Studio (AT42). M2 places the tab in "5. Predictive & Discovery"; its body is output$pred_studio,
# studio header from predictive_server() (R/server_predictive.R), controls and cards from pm_studio_ui() (R/ui_predictive.R).
tab_predictive <- function() {
  bslib::nav_panel(step_title(tab_no("predictive"), "Predictive Modeling Studio", "Predict", icon = "cpu", gloss_key = "tab_predictive"), value = "predictive",
    htmltools::tags$div(class = "pred-studio", id = "pred-studio", shiny::uiOutput("pred_studio"), pm_studio_ui()))
}

tab_whatif <- function() {
  bslib::nav_panel(step_title(tab_no("whatif"), "What-If Simulator", "What-If", icon = "sliders", gloss_key = "tab_whatif"), value = "whatif",
    htmltools::tags$div(class = "pred-studio", id = "whatif-studio", wi_studio_ui()))
}

tab_causal <- function() {
  bslib::nav_panel(step_title(tab_no("causal"), "Causal Forest", "Causal", icon = "branches", gloss_key = "tab_causal"), value = "causal",
    htmltools::tags$div(class = "pred-studio", id = "causal-studio", cf_studio_ui()))
}

tab_ai_studio <- function() {
  bslib::nav_panel(step_title(tab_no("ai_studio"), "AI Studio", "AI", icon = "sparkles", gloss_key = "tab_ai_studio"), value = "ai_studio",
    htmltools::tags$div(class = "pred-studio", id = "ai-studio", ai_studio_ui()))
}

tab_ai_summary <- function() {
  bslib::nav_panel(step_title(tab_no("ai_summary"), "AI Summary", "Summary", icon = "file-text", gloss_key = "tab_ai_summary"), value = "ai_summary",
    htmltools::tags$div(class = "pred-studio", id = "ai-summary", ai_summary_ui()))
}

tab_rcode <- function() {
  bslib::nav_panel(step_title(tab_no("rcode"), "R Code", "Code", icon = "code-slash", gloss_key = "tab_rcode"), value = "rcode",
    htmltools::tags$div(class = "rc-head card gcard", `data-gloss` = "rcode_tab",
      htmltools::tags$div(class = "card-body rc-head-body",
        htmltools::tags$div(class = "rc-title", htmltools::tags$h3("Reproducible R script ", info("rcode_tab")),
          htmltools::tags$p(class = "note", "Every action you take is written here as you go: data, column types and roles, ordinal orders, partition and seed, the tree (Go, manual and custom splits, prunes, locks), the model, scoring, hierarchical blocks, indirect effects and EDA. Run it on the same file to get the same tree and statistics; it needs CRAN packages only."),
          shiny::uiOutput("rcode_summary")),
        htmltools::tags$div(class = "rc-actions",
          tip(htmltools::tags$button(id = "rc_copy", type = "button", class = "btn btn-primary btn-lg-touch", htmltools::tags$span(class = "bico", `aria-hidden` = "true", "\u2398"), "Copy"), "rcode_copy"),
          tip(shiny::downloadButton("dl_session_r", "Download .R", class = "btn-primary btn-lg-touch"), "rcode_download"),
          tip(shiny::downloadButton("dl_session_rmd", "Download .Rmd", class = "btn-outline-primary btn-lg-touch"), "rcode_rmd"),
          htmltools::tags$span(id = "rc_copied", class = "rc-copied", role = "status", `aria-live` = "polite")))),
    htmltools::tags$div(class = "rc-layout", shiny::uiOutput("rcode_view")))
}

tab_help <- function() {
  bslib::nav_panel(step_title(tab_no("help"), "Help", icon = "question-circle", gloss_key = "tab_help"), value = "help",
    htmltools::tags$div(class = "help-wrap",
      htmltools::tags$h3("Decision Tree Pro ", htmltools::tags$small(paste0("v", APP_VERSION))),
      htmltools::tags$p("Grow JMP-style classification and regression trees on any CSV, check them honestly on held-out rows, score new files, and see the tree's variables in a regression with relative weights and a prediction profiler."),
      htmltools::tags$h4("How to use each tab"),
      htmltools::tags$ol(
        htmltools::tags$li(htmltools::tags$b("Data: "), "the sidebar groups the tabs into seven families (Data & Setup, Exploratory, Interactive Trees, Regression & Stats, Predictive & Discovery, AI Studio with AI Summary, R Code & Help); on a phone open them with the menu button. Upload a CSV, Excel (.xlsx, .xls) or RDS file, or pick a built-in dataset, choose Y, and check each column's modeling type. Your type choice decides the tree: Continuous Y gives a regression tree, any other type a classification tree. Tick rows (shift-click for a range) to set the role or type of many columns at once, with Undo; an Ordinal column has a Set order button in its row (drag the levels or use the arrows)."),
        htmltools::tags$li(htmltools::tags$b("Explore data: "), "correlations, distributions, pairwise views and missing values on the full data, with an optional filter."),
        htmltools::tags$li(htmltools::tags$b("Partition: "), "by default 70% Training and 30% Test, stratified, seed 1. Add a Validation set if you want Go to use it."),
        htmltools::tags$li(htmltools::tags$b("Tree: "), "Split, Prune and Go. Right-click a node (long-press on a phone) for its menu: candidate splits from most to least significant (click any to split on it), a custom split with a live preview, Prune below, Lock and node details. Go keeps your manual splits (tagged manual) fixed and grows below them. Pick a Focus class to highlight it in every node; drag nodes to rearrange the picture (Reset layout restores it); branch widths show n. The Node panel button opens the selected node details and candidate table (a bottom sheet on a phone). Each node shows n for Training and, in grey, the other sets."),
        htmltools::tags$li(htmltools::tags$b("Model report: "), "every metric for Training next to Validation/Test, with n."),
        htmltools::tags$li(htmltools::tags$b("Tree-variables model: "), "a regression on the tree's variables, the relative weights and the prediction profiler."),
        htmltools::tags$li(htmltools::tags$b("Score: "), "upload new rows and download predictions."),
        htmltools::tags$li(htmltools::tags$b("Hierarchical regression: "), "enter variables in blocks (Block 1 starts with the tree's variables; add as many blocks as you need) and see how much each block adds, on the full data."),
        htmltools::tags$li(htmltools::tags$b("Indirect effects: "), "does X affect Y partly through a mediator M? Three methods: regression steps with the Sobel test, bootstrap causal mediation (mediation package) and path analysis with one or more mediators (lavaan). Shows a path diagram, the direct, indirect and total effects with 95% CIs, n and a plain-language takeaway. Statistical mediation does not prove causation."),
        htmltools::tags$li(htmltools::tags$b("Predictive Modeling Studio: "), "fit a random forest (ranger), XGBoost, a decision tree (rpart) and logistic or linear regression on the same Training / Validation / Test rows; compare them on a leaderboard (ROC / AUC, a confusion matrix with an adjustable threshold, RMSE and R-square), see variable importance, and score a new CSV or Excel file with any fitted model. Every fit and scoring run is added to the R Code tab."),
        htmltools::tags$li(htmltools::tags$b("Other methods: "), "groups that stand out from the baseline (rule mining), short stable rules from a random forest, where the model fails, what drives it, and how those rules compare with a single tree. Groups can overlap; small groups are flagged and never highlighted."),
        htmltools::tags$li(htmltools::tags$b("Auto dashboard: "), "builds an interactive dashboard that explains a random forest on your data (which columns matter, why single rows are predicted as they are, how the model performs). Download it as one HTML file."),
        htmltools::tags$li(htmltools::tags$b("R Code: "), "a live R script of every step you took, with Copy, Download .R and Download .Rmd. Running it on the same file reproduces the same tree, node counts and statistics.")),
      htmltools::tags$h4("Method notes"),
      htmltools::tags$ul(
        htmltools::tags$li("Tree algorithms (Tree tab): Partition (the default) ranks variables by LogWorth and splits in two. CART ranks by Gini improvement (or squared error for a numeric Y), splits in two and prunes by the complexity parameter cp, like rpart. Conditional inference ranks by a test p-value adjusted across variables (Bonferroni) and stops at alpha, like partykit::ctree. CHAID merges similar categories, bins numbers into ordered groups, splits into several branches and ranks by a Bonferroni-adjusted chi-square (F for a numeric Y) p-value; it is built into this app because the CHAID package is not on CRAN. C5.0 splits a category into one branch per level and ranks by gain ratio (information gain divided by the split information); it needs a categorical Y. Missing X goes to the larger branch in CHAID and C5.0. Each algorithm keeps its own tree when you switch."),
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
      htmltools::tags$p("v2.3.0 (2026-12-27): adds an Explainability (SHAP) section to the Predictive Modeling Studio with global and individual feature contributions, and local project files for saving and restoring the workspace."),
      htmltools::tags$p(paste0("v2.2.2", " (2026-12-26): adds a Full screen button to the Interactive Tree toolbar. It expands the tree into a full-window light workspace with a compact top bar that keeps Split, Prune, Go, Undo, Redo, Reset, the Node panel, Focus class, Reset layout and Fit tree within reach, so large and detailed trees can be viewed and built with the most room. Right-click and long-press node menus, the Node panel, custom-split windows and glossary tooltips open above the full-screen workspace. Exit full screen or Esc returns to the normal view with the tree, node positions and Undo/Redo history unchanged; if a menu, panel, window or tooltip is open, Esc closes that first."),
      htmltools::tags$p("v2.2.1 (2026-12-26): restores and strengthens Interactive Tree branch connector lines across all 5 tree algorithms (fixing multiway CHAID/C5.0 parent lookup, increasing vertical breathing room, and using high-contrast slate-blue strokes scaled distinctly by sample size n) and removes all small-sample greying-out/muting across charts, bars, tree nodes, and tables so every group renders in full normal color with exact n shown everywhere. Explore correlation views keep small-sample pairs in full colour and mark them with * and the pairwise n, and Discovery anatomy and overlap charts draw the small groups the user allowed. It also fixes CSV and TSV files saved as Windows-1252 (AT49), such as Excel exports with an em dash, smart quotes or accented letters, which used to stop at the first such character and drop the remaining rows; every row now loads.")),
      htmltools::tags$p("v2.2.0 (2026-12-21): adds the new AI Summary tab inside Group 6 (AI Studio) of the collapsible seven-group sidebar (a drawer on a phone). AI Summary automatically collects aggregated results and sample sizes (n, flagging n < 30) from every completed analysis in the session, lets you audit the exact summary sent to OpenAI (zero raw row-level PII), and uses ellmer::chat_openai() to draft a 1-3 page executive report grounded in Industrial-Organizational (I/O) psychology (Executive Summary & Prioritized Recommendations -> Overall Key Findings -> Section-by-Section What / So What / Now What -> Keep in mind) with one-click Copy and Word (.docx), HTML (.html), and Markdown (.md) downloads plus reproducible key-free R Code logging."),
      htmltools::tags$p("v2.1.0 (2026-12-17): adds Group 6 (AI Studio: Talk to Your Data SQL + In-App AI Analyst supporting OpenAI, Claude, and Snowflake Cortex), Causal Forest (grf), and the Interactive What-If Simulator inside the seven-group Guided Studio sidebar."),
      htmltools::tags$p("v1.5.0 (2026-12-11): new Indirect effects tab (mediation and path analysis), right after Hierarchical regression: classic regression with the Sobel test, bootstrap causal mediation (mediation package) and path analysis / SEM (lavaan) with parallel or serial mediators and control variables; an interactive path diagram with hover or tap details and SVG / PNG export; an effect decomposition chart; and R Code support. Statistical mediation does not prove causation."),
      htmltools::tags$p("v1.4.0 (2026-12-10): five tree algorithms, Explore data moved up front, Other methods and Auto dashboard tabs."),
      htmltools::tags$p("v1.0.0 (2026-11-29): first release.")))
}

app_ui <- function() {
  nav_opts <- if ("navbar_options" %in% getNamespaceExports("bslib")) list(navbar_options = bslib::navbar_options(collapsible = FALSE)) else list(collapsible = FALSE)
  do.call(bslib::page_navbar, c(list(
    title = htmltools::tags$span(class = "brand", htmltools::HTML('<svg class="brand-mark" viewBox="0 0 24 24" width="22" height="22" aria-hidden="true"><rect x="9" y="2" width="6" height="5" rx="1.5" fill="#1F3A5F"/><rect x="2.5" y="16" width="6" height="5" rx="1.5" fill="#9AA0A6"/><rect x="15.5" y="16" width="6" height="5" rx="1.5" fill="#1F3A5F"/><path d="M12 7v4.5M5.5 16v-2.5h13V16" fill="none" stroke="#9AA0A6" stroke-width="1.8" stroke-linecap="round"/></svg>'),
      htmltools::tags$span(class = "brand-name", "Decision Tree ", htmltools::tags$b("Pro")), htmltools::tags$span(class = "brand-ver", paste0("v", APP_VERSION))),
    id = "tabs", theme = app_theme(), fillable = FALSE, lang = "en", window_title = "Decision Tree Pro",
    header = htmltools::tagList(plotly_static_deps(), htmltools::tags$head(htmltools::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"), htmltools::tags$meta(name = "color-scheme", content = "light"), glossary_script(), asset_tags()),
                                studio_sidebar(),
                                shiny::uiOutput("project_message"),
                                htmltools::tags$div(class = "badge-row", shiny::uiOutput("type_badge", inline = TRUE), htmltools::tags$div(class = "step-progress gtip", id = "step-progress", tabindex = "0", `data-gloss` = "step_nav", `data-bs-title` = gloss("step_nav"),
                                  htmltools::tags$span(class = "sp-text", paste0("0 of ", length(TAB_ORDER) - 1L, " steps done")), htmltools::tags$span(class = "sp-track", htmltools::tags$span(class = "sp-fill")))))),
    nav_opts, unname(lapply(TAB_ORDER, function(id) switch(id, data = tab_data(), eda = tab_eda(), partition = tab_partition(), tree = tab_tree(), report = tab_report(), model = tab_model(), score = tab_score(), hier = tab_hier(), indirect = tab_indirect(), predictive = tab_predictive(), whatif = tab_whatif(), causal = tab_causal(), othermethods = tab_othermethods(), autodash = tab_autodash(), ai_studio = tab_ai_studio(), ai_summary = tab_ai_summary(), rcode = tab_rcode(), help = tab_help())))))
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
