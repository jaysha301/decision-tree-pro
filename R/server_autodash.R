# Decision Tree Pro v1.4: server for the Auto dashboard tab (AT37). The model and dashboard come from R/autodash.R.

autodash_server <- function(input, output, session, rv, prep_ok, sets, ctx, event_level, sn) {
  ad <- shiny::reactiveValues(res = NULL, err = NULL)
  dash_dir <- tempfile("addash"); dir.create(dash_dir)
  prefix <- paste0("addash_", gsub("[^a-z0-9]", "", tolower(session$token)))
  shiny::addResourcePath(prefix, dash_dir)
  session$onSessionEnded(function() { try(shiny::removeResourcePath(prefix), silent = TRUE); unlink(dash_dir, recursive = TRUE) })
  counter <- 0L
  fmt_y <- function(v) if (is.numeric(v)) format(signif(v, 3), trim = TRUE) else as.character(v)

  # data changed: forget the old dashboard, refill the row picker and the class choice
  shiny::observeEvent(list(prep_ok(), sets()), {
    ad$res <- NULL; ad$err <- NULL; rv$ad_code <- NULL
    p <- prep_ok(); tr <- sets()$Training; yv <- p$data[[p$y]][tr]
    shiny::updateSelectizeInput(session, "ad_rows", choices = stats::setNames(as.character(tr), sprintf("Row %d (%s = %s)", tr, p$y, vapply(yv, fmt_y, ""))), selected = as.character(utils::head(tr, AD_OBS_DEFAULT)), server = TRUE)
  })
  output$ad_class_ui <- shiny::renderUI({
    p <- prep_ok(); if (!identical(p$tree_type, "classification")) return(NULL)
    lv <- levels(factor(p$data[[p$y]])); ev <- event_level(); if (is.null(ev) || !ev %in% lv) ev <- lv[length(lv)]
    tinput(shiny::selectInput("ad_class", lab("Class to explain (its predicted chance)", "ad_class"), choices = lv, selected = ev, width = "100%"), "ad_class")
  })
  # tree nodes for the node picker
  shiny::observe({
    t <- rv$tree; p <- tryCatch(prep_ok(), error = function(e) NULL); if (is.null(t) || is.null(p)) return()
    c0 <- tryCatch(ctx(), error = function(e) NULL); if (is.null(c0)) return()
    ids <- names(t$nodes); ids <- ids[order(as.numeric(ids))]; lf <- leaf_ids(t)
    # right after a data switch the old tree can still be in rv$tree while ctx() already describes the new Y: skip until they match
    # (an error here would end the whole session)
    lab_ <- tryCatch(vapply(ids, function(i) sprintf("Node %s%s: %s", i, if (i %in% lf) " (leaf)" else "", node_label(t, c0, i)), ""), error = function(e) NULL)
    if (is.null(lab_)) return()
    cur <- shiny::isolate(input$ad_node); shiny::updateSelectInput(session, "ad_node", choices = stats::setNames(ids, lab_), selected = if (!is.null(cur) && cur %in% ids) cur else lf[1])
  })
  node_rows <- shiny::reactive({ t <- rv$tree; id <- input$ad_node; shiny::req(t, id, id %in% names(t$nodes)); intersect(t$nodes[[id]]$rows, sets()$Training) })
  output$ad_node_note <- shiny::renderUI({
    r <- tryCatch(node_rows(), error = function(e) NULL); if (is.null(r)) return(htmltools::tags$p(class = "note", "Grow a tree on the Tree tab to pick one of its nodes."))
    k <- min(length(r), max(1L, min(as.integer(input$ad_obs_n %||% AD_OBS_DEFAULT), AD_OBS_MAX)))
    htmltools::tags$p(class = "note", id = "ad_node_n", n_badge(length(r), sn()), sprintf(" rows in this node; %d will be drawn at random (seed %s).", k, input$ad_seed %||% 1),
      if (length(r) < sn()) htmltools::tags$span(class = "coef-note", " Small node: read its explanations with care."))
  })
  output$ad_n_label <- shiny::renderUI({ tr <- sets()$Training; htmltools::tagList(htmltools::tags$span(class = "nlab", sprintf("Model uses the %s Training rows of %s (Test rows are never used)", fmt_n(length(tr)), fmt_n(nrow(prep_ok()$data)))), if (length(tr) < sn()) small_badge(sn())) })

  shiny::observeEvent(input$ad_generate, {
    ad$err <- NULL
    miss <- autodash_missing(); if (!is.null(miss)) { ad$res <- NULL; ad$err <- miss; return() }
    p <- prep_ok(); s <- sets(); seed <- max(1L, as.integer(input$ad_seed %||% 1L)); k <- max(1L, min(as.integer(input$ad_obs_n %||% AD_OBS_DEFAULT), AD_OBS_MAX))
    obs <- if (identical(input$ad_mode, "node")) { r <- tryCatch(node_rows(), error = function(e) integer(0)); autodash_sample_rows(r, k, seed) } else utils::head(as.integer(input$ad_rows %||% character(0)), min(k, AD_OBS_MAX))
    if (!length(obs)) { ad$res <- NULL; ad$err <- "Pick at least one Training row (or a tree node with rows) to explain."; return() }
    det <- AD_DETAIL[[input$ad_detail %||% "standard"]] %||% AD_DETAIL$standard
    cap <- as.integer(input$ad_cap %||% AD_CAP_DEFAULT); trees <- max(50L, min(500L, as.integer(input$ad_trees %||% 200L))); mf <- max(3L, min(15L, as.integer(input$ad_features %||% 8L)))
    w_px <- input$ad_width; if (!is.numeric(w_px) || length(w_px) != 1 || !is.finite(w_px)) w_px <- 1100
    cols <- if (w_px >= 760) 2L else 1L   # the plots are sized to the frame width, so nothing is cut off
    cls <- if (identical(p$tree_type, "classification")) (input$ad_class %||% event_level()) else NULL
    res <- tryCatch(shiny::withProgress(message = "Building the Auto dashboard", value = 0, {
      shiny::incProgress(0.1, detail = "Fitting the random forest")
      a <- autodash_prepare(p$data, p$y, p$x_vars, p$tree_type, class = cls, fit_rows = s$Training, obs_rows = obs, cap = cap, seed = seed, trees = trees)
      shiny::incProgress(0.2, detail = "Explaining the rows (about 20 to 60 seconds)")
      w <- autodash_build(a, N = det$N, B = det$B, max_features = mf, facet_dim = c(2L, cols), fit_width = w_px)
      if (!is.null(attr(w, "fi_top"))) { a$top <- attr(w, "fi_top"); a$top_measure <- "permutation" }   # headline = the chart's ranking
      shiny::incProgress(0.6, detail = "Writing the page")
      counter <<- counter + 1L; fn <- sprintf("dashboard_%d.html", counter); f <- file.path(dash_dir, fn)
      autodash_save_html(w, f, title = paste("Auto dashboard:", p$y))
      list(ad = a, file = f, url = paste0(prefix, "/", fn), mb = file.size(f) / 1e6, detail = det, features = mf)
    }), error = function(e) e)
    if (inherits(res, "error")) { ad$res <- NULL; ad$err <- friendly_msg(res); return() }
    ad$res <- res
    session$sendCustomMessage("dtp_scrollto", list(sel = ".gcard[data-gloss=ad_dashboard]"))
    rv$ad_code <- list(obs_rows = res$ad$obs_rows, class = res$ad$class, cap = res$ad$cap, seed = res$ad$seed, trees = res$ad$trees, N = det$N, B = det$B, max_features = mf)
    rl_add(rv, "autodash", "Auto dashboard", "modelStudio", rc_autodash_lines(rv$ad_code, cap = "autodash_<<N>>"))
  })
  output$ad_status <- shiny::renderUI({
    if (!is.null(ad$err)) return(htmltools::tags$p(class = "explore-missing", id = "ad_error", ad$err))
    miss <- autodash_missing(); if (!is.null(miss)) return(htmltools::tags$p(class = "explore-missing", id = "ad_missing", miss))
    NULL
  })
  output$ad_frame <- shiny::renderUI({
    r <- ad$res
    if (is.null(r)) return(htmltools::tags$div(class = "ad-empty", id = "ad_empty",
      htmltools::tags$h5(class = "explore-title", "Pick a few rows, then press Generate dashboard"),
      htmltools::tags$p(class = "note", "You get which columns matter most, why each picked row gets its prediction (break-down and SHAP values), what-if curves, partial and accumulated dependence, column distributions and model performance. It is built from a random forest on a sample of your Training rows, so the first build takes about 20 to 60 seconds.")))
    a <- r$ad; nt <- autodash_note(a)
    htmltools::tagList(
      htmltools::tags$h5(class = "explore-title", id = "ad_takeaway", autodash_title(a)),
      htmltools::tags$div(class = "explore-note", id = "ad_note", lapply(nt, function(z) htmltools::tags$p(z))),
      htmltools::tags$div(class = "ad-actions",
        tip(shiny::downloadButton("dl_autodash", "Download HTML", class = "btn-primary btn-sm"), "ad_download"),
        tip(htmltools::tags$a(class = "btn btn-outline-primary btn-sm", id = "ad_open", href = r$url, target = "_blank", rel = "noopener", "Open full page"), "ad_open"),
        htmltools::tags$span(class = "note", sprintf("One file, %.1f MB, works offline.", r$mb))),
      htmltools::tags$iframe(id = "ad_iframe", class = "ad-iframe", src = r$url, title = "Auto dashboard", loading = "eager"))
  })
  output$dl_autodash <- shiny::downloadHandler(filename = function() sprintf("decision_tree_pro_auto_dashboard_%s.html", gsub("[^A-Za-z0-9]+", "_", prep_ok()$y)), contentType = "text/html",
    content = function(file) { r <- shiny::isolate(ad$res); shiny::req(r); file.copy(r$file, file, overwrite = TRUE) })
  list(res = shiny::reactive(ad$res))
}
