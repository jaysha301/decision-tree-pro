# Decision Tree Pro v1.1: server logic for the Hierarchical regression and Explore data tabs.
# Both tabs always use the full data (every row with a Y value), never only the Training set.

small_badge <- function(cut = 30L) htmltools::tags$span(class = "badge-small gtip", `data-gloss` = "small_n", `data-bs-title` = gloss("small_n"), tabindex = "0", paste0("n<", cut))
full_data_label <- function(n, filtered = NULL) {
  htmltools::tags$span(class = "full-data-badge gtip", `data-gloss` = "full_data", `data-bs-title` = gloss("full_data"), tabindex = "0",
    paste0("Full data, n = ", fmt_n(n), if (!is.null(filtered) && filtered != n) paste0(" \u00b7 filtered to n = ", fmt_n(filtered)) else ""))
}

hier_eda_server <- function(input, output, session, rv, prep_ok, event_level) {
  sn <- function() { z <- input$small_n; if (is.numeric(z) && length(z) == 1L && is.finite(z)) max(2L, as.integer(round(z))) else 30L }   # small-group flag (Tree settings)
  # ================= Hierarchical regression =================
  hv <- shiny::reactiveValues(nb = 2L, sel = list(character(0), character(0)), res = NULL, rev = 0L, edited = FALSE)
  default_b1 <- function(p) { tv <- if (!is.null(rv$tree)) tree_split_vars(rv$tree) else character(0); if (length(tv)) tv else utils::head(p$x_vars, 3) }
  snapshot <- function() lapply(seq_len(hv$nb), function(b) { v <- input[[paste0("hier_block_", b)]]; if (is.null(v)) { s <- hv$sel; if (b <= length(s)) s[[b]] else character(0) } else v })
  shiny::observeEvent(prep_ok(), {
    p <- prep_ok(); hv$sel <- list(default_b1(p), character(0)); hv$nb <- 2L; hv$edited <- FALSE; hv$res <- NULL; hv$rev <- hv$rev + 1L
  })
  shiny::observeEvent(rv$tree, {
    if (isTRUE(hv$edited)) return()
    tv <- tree_split_vars(rv$tree)
    if (length(tv) && !identical(sort(tv), sort(hv$sel[[1]]))) { s <- hv$sel; s[[1]] <- tv; hv$sel <- s; hv$rev <- hv$rev + 1L }
  })
  shiny::observeEvent(input$hier_block_1, { if (!identical(sort(input$hier_block_1), sort(shiny::isolate(hv$sel[[1]])))) hv$edited <- TRUE }, ignoreInit = TRUE)
  output$hier_n_label <- shiny::renderUI({ full_data_label(nrow(prep_ok()$data)) })
  output$hier_blocks_ui <- shiny::renderUI({
    hv$rev; nb <- hv$nb; p <- prep_ok(); s <- shiny::isolate(hv$sel)
    lapply(seq_len(nb), function(b) tinput(shiny::selectizeInput(paste0("hier_block_", b), lab(paste0("Block ", b, if (b == 1) " (base model)" else ""), "hier_block"),
      choices = p$x_vars, selected = if (b <= length(s)) s[[b]] else NULL, multiple = TRUE, width = "100%", options = list(plugins = list("remove_button"))), "hier_block"))
  })
  shiny::observeEvent(input$hier_add, { s <- snapshot(); hv$sel <- c(s, list(character(0))); hv$nb <- hv$nb + 1L; hv$rev <- hv$rev + 1L })
  shiny::observeEvent(input$hier_remove, { if (hv$nb <= 1L) return(); s <- snapshot(); hv$nb <- hv$nb - 1L; hv$sel <- s[seq_len(hv$nb)]; hv$rev <- hv$rev + 1L })
  hier_run <- function() {
    p <- prep_ok(); blocks <- lapply(seq_len(hv$nb), function(b) input[[paste0("hier_block_", b)]] %||% character(0))
    hv$sel <- blocks; hv$fit_blocks <- blocks
    hv$res <- tryCatch(hier_fit(p, blocks, event = event_level()), error = function(e) structure(list(msg = friendly_msg(e)), class = "hier_err"))
    r <- hv$res
    if (!inherits(r, "hier_err")) rl_add(rv, "hier", "Hierarchical regression", sprintf("full data, %d step%s", length(blocks), if (length(blocks) == 1) "" else "s"), rc_hier_lines(blocks), "hier")
    if (!inherits(r, "hier_err")) shiny::updateSelectInput(session, "hier_coef_step", choices = stats::setNames(seq_along(r$coefs), paste("Step", seq_along(r$coefs))), selected = length(r$coefs))
  }
  shiny::observeEvent(input$hier_fit, hier_run())
  hier_ok <- shiny::reactive({ r <- hv$res
    shiny::validate(shiny::need(!is.null(r), "Choose the variables for each block, then click Fit steps."))
    shiny::validate(shiny::need(!inherits(r, "hier_err"), if (inherits(r, "hier_err")) r$msg else "")); r })
  output$hier_kind_label <- shiny::renderUI({ p <- prep_ok(); k <- hier_kind(p)
    htmltools::tags$p(class = "model-badge", htmltools::tags$span(class = "gtip", `data-gloss` = "hier_kind", `data-bs-title` = gloss("hier_kind"), tabindex = "0",
      paste0("Model: ", k, " (Y = ", p$y, ")"))) })
  output$hier_msgs <- shiny::renderUI({ r <- hv$res; if (is.null(r) || inherits(r, "hier_err")) return(NULL)
    htmltools::tagList(
      if (length(r$notes)) htmltools::tags$div(class = "alert alert-secondary", id = "hier_notes", lapply(r$notes, htmltools::tags$p)),
      if (length(r$warnings)) htmltools::tags$div(class = "alert alert-warning", id = "hier_warnings", lapply(r$warnings, htmltools::tags$p))) })
  output$hier_verdicts <- shiny::renderUI({ r <- hier_ok()
    htmltools::tags$ul(id = "hier_verdict_list", class = "verdicts", lapply(r$verdicts, htmltools::tags$li)) })
  output$hier_steps <- DT::renderDT({ dt_opts(hier_steps_display(hier_ok()), 20, ordering = FALSE, dom = "t") })
  output$hier_plot <- plotly::renderPlotly({ r <- hier_ok(); df <- r$steps
    st <- if (r$kind == "OLS") "R-square" else "McFadden"; ch <- if (r$kind == "OLS") "R-square change" else "McFadden change"
    sel <- suppressWarnings(as.integer(input$hier_coef_step)); if (!length(sel) || is.na(sel)) sel <- nrow(df)
    plotly::plot_ly(x = paste("Step", df$Step), y = df[[st]], type = "bar", marker = list(color = ifelse(df$Step == sel, NAVY, GREY)),
      text = sprintf("+%.3f", df[[ch]]), textposition = "outside", hoverinfo = "text",
      hovertext = sprintf("Step %d (%s): %s = %.4f; change %+.4f; p %s; n = %s", df$Step, df$`Added terms`, st, df[[st]], df[[ch]], vapply(df$`p (change)`, fmt_p, ""), fmt_n(df$`n used`))) %>%
      sl_layout(xaxis = axis_sl(""), yaxis = axis_sl(if (r$kind == "OLS") "R-square" else "McFadden pseudo-R-square", range = c(0, max(df[[st]], 0.01) * 1.2)),
                title = list(text = sprintf("Same %s rows at every step", fmt_n(r$n)), font = list(size = 12))) %>% plotly::config(displayModeBar = FALSE) })
  output$hier_coef_table <- DT::renderDT({ r <- hier_ok(); k <- suppressWarnings(as.integer(input$hier_coef_step)); if (!length(k) || is.na(k) || k > length(r$coefs)) k <- length(r$coefs)
    cf <- hier_coef_display(r, k); w <- dt_opts(cf, 15)
    if (!is.null(cf$Note)) w <- DT::formatStyle(w, "Note", target = "row", color = DT::styleEqual(c(SEPARATED_NOTE, UNSTABLE_NOTE), c("#8A9099", "#8A9099")), backgroundColor = DT::styleEqual(c(SEPARATED_NOTE, UNSTABLE_NOTE), c("#F1F2F4", "#F1F2F4")), fontStyle = DT::styleEqual(c(SEPARATED_NOTE, UNSTABLE_NOTE), c("italic", "italic")))
    w })
  output$hier_coef_note <- shiny::renderUI({ r <- hier_ok(); k <- suppressWarnings(as.integer(input$hier_coef_step)); if (!length(k) || is.na(k) || k > length(r$coefs)) k <- length(r$coefs)
    un <- r$coefs[[k]]$Unreliable; if (is.null(un) || !any(un)) return(NULL)
    htmltools::tags$p(class = "coef-note", id = "hier_coef_note_text", tip(htmltools::tags$span(sprintf("Grey rows (%d): separation at this step makes these estimates, SEs and p-values untrustworthy ('separated' = this term's groups are perfectly separated; 'unstable' = its SE is inflated by separation elsewhere). Consider merging categories or dropping the variable.", sum(un))), "separated_coef")) })

  # ================= Explore data =================
  shiny::observeEvent(prep_ok(), {
    rv$eda_plots <- NULL
    p <- prep_ok(); nm <- c(p$y, p$x_vars); num <- nm[vapply(nm, function(v) is.numeric(p$data[[v]]), logical(1))]
    cat_v <- setdiff(nm, num); shiny::updateSelectizeInput(session, "eda_vars", choices = nm, selected = unique(c(p$y, utils::head(num, 6), utils::head(cat_v, 3))))
    shiny::updateSelectInput(session, "eda_filter_var", choices = c("(no filter)" = "", nm), selected = "")
    shiny::updateSelectInput(session, "eda_dist_var", choices = nm, selected = p$y)
    shiny::updateSelectInput(session, "eda_pair_x", choices = nm, selected = if (length(p$x_vars)) p$x_vars[1] else p$y)
    shiny::updateSelectInput(session, "eda_pair_y", choices = nm, selected = p$y)
  })
  output$eda_filter_ui <- shiny::renderUI({ p <- prep_ok(); v <- input$eda_filter_var; if (is.null(v) || !nzchar(v)) return(NULL); x <- p$data[[v]]
    if (is.numeric(x)) { rg <- range(x, na.rm = TRUE); tinput(shiny::sliderInput("eda_filter_range", lab("Keep values in this range", "eda_filter_values"), min = signif(rg[1], 4), max = signif(rg[2], 4), value = signif(rg, 4), width = "100%"), "eda_filter_values") }
    else tinput(shiny::selectizeInput("eda_filter_levels", lab("Keep these categories", "eda_filter_values"), choices = levels(as.factor(x)), selected = levels(as.factor(x)), multiple = TRUE, width = "100%"), "eda_filter_values") })
  edf <- shiny::reactive({ p <- prep_ok(); v <- input$eda_filter_var
    if (is.null(v) || !nzchar(v)) return(p$data)
    if (is.numeric(p$data[[v]])) eda_filter(p$data, v, range = input$eda_filter_range) else eda_filter(p$data, v, levels = input$eda_filter_levels) })
  output$eda_n_label <- shiny::renderUI({ htmltools::tagList(full_data_label(nrow(prep_ok()$data), nrow(edf())), if (nrow(edf()) < sn()) small_badge(sn())) })
  eda_v <- shiny::reactive({ v <- intersect(input$eda_vars %||% character(0), names(edf())); shiny::validate(shiny::need(length(v) > 0, "Pick at least one variable.")); v })
  output$eda_cor_plot <- plotly::renderPlotly({ d <- edf(); cr <- eda_cor(d, eda_v(), input$eda_cor_method %||% "pearson", input$eda_cor_order %||% "sorted")
    shiny::validate(shiny::need(!is.null(cr), "Pick at least two numeric variables for the heatmap."))
    v <- colnames(cr$r); hv_txt <- outer(v, v, function(a, b) ifelse(a == b, paste0(a, " (same variable)"), paste0(sprintf("%s vs %s<br>r = %.3f (n = %s)", a, b, cr$r[cbind(a, b)], fmt_n(cr$n[cbind(a, b)])), ifelse(cr$n[cbind(a, b)] < sn(), paste0("<br>n<", sn(), ": Very small group, results unreliable"), ""))))
    z <- cr$r; diag(z) <- NA   # the diagonal is blank (light grey background), never a dark cell
    p <- plotly::plot_ly(x = v, y = v, z = z, type = "heatmap", hoverongaps = FALSE, zmin = -1, zmax = 1, text = hv_txt, hoverinfo = "text",
      colorscale = list(c(0, "#7A8088"), c(0.5, "#FFFFFF"), c(1, NAVY)), colorbar = list(title = list(text = if (cr$method == "pearson") "r" else "rho"), len = 0.8, thickness = 10))
    if (length(v) <= 12) { g <- expand.grid(i = seq_along(v), j = seq_along(v)); g <- g[g$i != g$j, ]; rv_ <- cr$r[cbind(g$j, g$i)]; sm_ <- cr$n[cbind(g$j, g$i)] < sn()
      # one annotation per cell, each with its own luminance-based colour (a vector colour is not split by plotly)
      ann <- lapply(seq_along(rv_), function(q) list(x = v[g$i[q]], y = v[g$j[q]], text = paste0(heat_label(rv_[q]), if (sm_[q]) "*" else ""), showarrow = FALSE,
        xref = "x", yref = "y", font = list(size = 10, color = heat_text_color(rv_[q]))))
      p <- plotly::layout(p, annotations = ann) }
    sl_layout(p, xaxis = list(title = "", tickangle = -45, automargin = TRUE, tickfont = list(size = 10)), yaxis = list(title = "", autorange = "reversed", automargin = TRUE, tickfont = list(size = 10)), margin = list(l = 10, r = 10, t = 30, b = 10)) %>% plotly::layout(plot_bgcolor = "#EEF0F2") %>% plotly::config(displayModeBar = FALSE) })
  # ---- AT35: extra correlation views (ggcorrplot, ComplexHeatmap, qgraph, circlize, ggpairs) ----
  eda_kind <- shiny::reactive({ k <- input$eda_plot_kind %||% "heatmap"; if (k %in% names(EXPLORE_KINDS)) k else "heatmap" })
  eda_wide <- function() { w <- session$clientData[["output_eda_static_plot_width"]]; if (is.null(w) || !is.finite(w)) 800 else w }
  eda_opts <- shiny::reactive({ p <- prep_ok(); ev <- if (identical(p$tree_type, "classification")) event_level() else NULL
    explore_opts(shape = input$eda_gg_shape %||% "square", type = input$eda_gg_type %||% "lower", coef = isTRUE(input$eda_gg_coef), sig = isTRUE(input$eda_gg_sig),
                 threshold = input$eda_thr %||% 0.3, layout = input$eda_qg_layout %||% "spring", focus = ev, max_cols = if (eda_wide() < 560) 4L else 8L) })
  eda_ex <- shiny::reactive({ p <- prep_ok(); explore_prepare(edf(), eda_v(), y = p$y, method = input$eda_cor_method %||% "pearson", order = input$eda_cor_order %||% "sorted", small_n = sn()) })
  output$eda_static_plot <- shiny::renderPlot({
    k <- eda_kind(); shiny::req(k != "heatmap"); ex <- eda_ex(); op <- eda_opts()
    if (k == "ggpairs") shiny::withProgress(message = "Drawing the scatterplot matrix", value = 0.5, explore_draw(k, ex, op)) else explore_draw(k, ex, op)
  }, height = function() { k <- shiny::isolate(eda_kind()); max(300, min(820, round(eda_wide() * EXPLORE_KINDS[[k]]$aspect))) }, res = 96)
  output$eda_static_title <- shiny::renderUI({ k <- eda_kind(); shiny::req(k != "heatmap"); miss <- explore_missing(k)
    if (!is.null(miss)) return(htmltools::tags$p(class = "explore-missing", id = "eda_static_missing", miss))
    htmltools::tags$h5(class = "explore-title", id = "eda_static_title_text", explore_title(k, eda_ex(), eda_opts())) })
  output$eda_static_note <- shiny::renderUI({ k <- eda_kind(); shiny::req(k != "heatmap"); ex <- eda_ex(); nt <- explore_note(k, ex, eda_opts())
    htmltools::tags$div(class = "explore-note", id = "eda_static_note_text", htmltools::tags$p(if ((if (k == "ggpairs") min(ex$n_used, EXPLORE_PAIRS_CAP) else ex$n_used) < sn()) htmltools::tagList(small_badge(sn()), " "), nt[1]), lapply(utils::tail(nt, -1), function(z) htmltools::tags$p(class = "coef-note", z))) })
  output$dl_eda_png <- shiny::downloadHandler(filename = function() sprintf("decision_tree_pro_explore_%s.png", eda_kind()), contentType = "image/png",
    content = function(file) { k <- eda_kind(); ex <- eda_ex(); op <- eda_opts(); w <- 1800L
      grDevices::png(file, width = w, height = as.integer(round(w * EXPLORE_KINDS[[k]]$aspect)), res = 200); on.exit(grDevices::dev.off(), add = TRUE)
      explore_draw(k, ex, op, title = explore_title(k, ex, op), caption = explore_note(k, ex, op)[1]) })
  # Remember each view the user looked at (and its settings) so the R Code tab can reproduce it.
  shiny::observeEvent(list(eda_kind(), eda_opts(), input$eda_cor_method, input$eda_cor_order, sn()), {
    k <- eda_kind(); if (k == "heatmap") return(); ex <- eda_ex(); if (k != "ggpairs" && is.null(ex$r)) return()
    cur <- shiny::isolate(rv$eda_plots) %||% list(); cur[[k]] <- list(opts = eda_opts(), method = input$eda_cor_method %||% "pearson", order = input$eda_cor_order %||% "sorted", small_n = sn()); rv$eda_plots <- cur
    rl_add(rv, "eda", "Explore view", EXPLORE_KINDS[[k]]$label, rc_eda_view_lines(k, cur[[k]], cap = "eda_<<N>>")) })
  output$eda_dist_plot <- plotly::renderPlotly({ d <- edf(); v <- input$eda_dist_var; shiny::req(v, v %in% names(d)); x <- d[[v]]; nm <- sum(is.na(x)); x <- x[!is.na(x)]
    shiny::validate(shiny::need(length(x) > 0, "No values to show."))
    ttl <- sprintf("%s (n = %s%s)", v, fmt_n(length(x)), if (nm) sprintf(", %s missing", fmt_n(nm)) else "")
    if (is.numeric(x)) {
      if (identical(input$eda_dist_type, "density") && length(unique(x)) > 1) { de <- stats::density(x)
        p <- plotly::plot_ly(x = de$x, y = de$y, type = "scatter", mode = "lines", fill = "tozeroy", line = list(color = NAVY), fillcolor = "rgba(31,58,95,0.15)", hoverinfo = "x+y")
        sl_layout(p, xaxis = axis_sl(v), yaxis = axis_sl("Density"), title = list(text = ttl, font = list(size = 12)))
      } else sl_layout(plotly::plot_ly(x = x, type = "histogram", marker = list(color = NAVY, line = list(color = "#FFFFFF", width = 1))),
                       xaxis = axis_sl(v), yaxis = axis_sl("Rows"), bargap = 0.05, title = list(text = ttl, font = list(size = 12)))
    } else { tab <- sort(table(as.character(x)), decreasing = TRUE); lv <- names(tab); sm <- as.numeric(tab) < sn()
      sl_layout(plotly::plot_ly(y = factor(lv, levels = rev(lv)), x = as.numeric(tab), type = "bar", orientation = "h",
        marker = list(color = ifelse(sm, "#BFC4CA", NAVY), line = list(color = ifelse(sm, AMBER, NAVY), width = ifelse(sm, 2, 0))),
        text = paste0(sprintf("%s (%.1f%%)", fmt_n(as.numeric(tab)), 100 * as.numeric(tab) / length(x)), ifelse(sm, paste0(" n<", sn()), "")), textposition = "outside", hoverinfo = "text",
        hovertext = paste0(lv, ": n = ", fmt_n(as.numeric(tab)), ifelse(sm, paste0("<br>n<", sn(), ": Very small group, results unreliable"), ""))),
        xaxis = axis_sl("Rows", range = c(0, max(tab) * 1.3)), yaxis = axis_sl(""), title = list(text = ttl, font = list(size = 12)))
    } %>% plotly::config(displayModeBar = FALSE) })
  pair_df <- shiny::reactive({ d <- edf(); a <- input$eda_pair_x; b <- input$eda_pair_y; shiny::req(a, b, a %in% names(d), b %in% names(d))
    shiny::validate(shiny::need(a != b, "Pick two different variables."))
    dd <- d[stats::complete.cases(d[, c(a, b)]), c(a, b), drop = FALSE]; shiny::validate(shiny::need(nrow(dd) > 2, "Too few complete rows for this pair.")); list(d = dd, a = a, b = b) })
  output$eda_pair_plot <- plotly::renderPlotly({ pd <- pair_df(); d <- pd$d; a <- pd$a; b <- pd$b; xa <- d[[a]]; yb <- d[[b]]
    na <- is.numeric(xa); nb <- is.numeric(yb)
    p <- if (na && nb) { fit <- stats::lm(yb ~ xa); xs <- range(xa)
        plotly::plot_ly(x = xa, y = yb, type = "scatter", mode = "markers", marker = list(color = "rgba(122,128,136,0.45)", size = 5), hoverinfo = "x+y", name = "Rows") %>%
          plotly::add_lines(x = xs, y = stats::coef(fit)[1] + stats::coef(fit)[2] * xs, line = list(color = NAVY, width = 3), name = "Fit line", inherit = FALSE) %>%
          sl_layout(xaxis = axis_sl(a), yaxis = axis_sl(b), showlegend = FALSE)
      } else if (na != nb) { num <- if (na) a else b; cat <- if (na) b else a; g <- as.character(d[[cat]]); y <- d[[num]]
        cnt <- table(g); labs <- paste0(names(cnt), " (n=", as.numeric(cnt), ")", ifelse(as.numeric(cnt) < sn(), paste0(" n<", sn()), "")); lab_g <- labs[match(g, names(cnt))]
        sm <- (as.numeric(cnt) < sn())[match(g, names(cnt))]; vio <- identical(input$eda_box_type, "violin"); pp <- plotly::plot_ly()
        for (s_ in c(FALSE, TRUE)) { ix <- sm == s_; if (!any(ix)) next
          ln <- list(color = if (s_) AMBER else NAVY); fc <- if (s_) "rgba(213,217,222,0.6)" else "rgba(154,160,166,0.35)"; nm_ <- if (s_) paste0("n<", sn()) else "Groups"
          pp <- if (vio) plotly::add_trace(pp, x = lab_g[ix], y = y[ix], type = "violin", box = list(visible = TRUE), meanline = list(visible = TRUE), line = ln, fillcolor = fc, points = FALSE, hoverinfo = "y", name = nm_)
                else plotly::add_trace(pp, x = lab_g[ix], y = y[ix], type = "box", marker = list(color = GREY), line = ln, fillcolor = fc, boxpoints = FALSE, name = nm_) }
        pp %>% sl_layout(xaxis = c(axis_sl(cat), list(categoryorder = "array", categoryarray = labs)), yaxis = axis_sl(num), showlegend = FALSE)
      } else { tab <- table(as.character(xa), as.character(yb)); nx <- rowSums(tab); w <- nx / sum(nx); x1 <- cumsum(w); x0 <- x1 - w; xm <- (x0 + x1) / 2
        greys <- c(NAVY, "#9AA0A6", "#C9CED6", "#5F6368", "#DADCE0", "#7A8088", "#B0B7C3"); smx <- nx < sn()
        p <- plotly::plot_ly()
        for (j in seq_len(ncol(tab))) { sh <- tab[, j] / nx
          p <- plotly::add_bars(p, x = xm, y = sh, width = w, name = colnames(tab)[j], marker = list(color = ifelse(smx, SMALL_GREYS[(j - 1) %% 3 + 1], greys[(j - 1) %% length(greys) + 1]), line = list(color = ifelse(smx, AMBER, "#FFFFFF"), width = ifelse(smx, 2, 1))),
            hovertext = paste0(sprintf("%s = %s, n = %s<br>%s = %s: %.1f%% (n = %s)", a, rownames(tab), fmt_n(nx), b, colnames(tab)[j], 100 * sh, fmt_n(tab[, j])), ifelse(smx, paste0("<br>n<", sn(), ": Very small group, results unreliable"), "")), hoverinfo = "text", textposition = "none") }
        sl_layout(p, barmode = "stack", bargap = 0, xaxis = c(axis_sl(paste0(a, " (width = n)"), range = c(0, 1), showgrid = FALSE), list(tickvals = xm, ticktext = paste0(sprintf("%s / n=%s", rownames(tab), fmt_n(nx)), ifelse(smx, paste0(" n<", sn()), "")), automargin = TRUE)),
                  yaxis = axis_sl(paste("Share of", b), tickformat = ".0%", range = c(0, 1)), legend = list(orientation = "h", y = -0.35))
      }
    p %>% plotly::config(displayModeBar = FALSE) })
  output$eda_pair_stat <- shiny::renderUI({ pd <- pair_df(); d <- pd$d; xa <- d[[pd$a]]; yb <- d[[pd$b]]
    txt <- if (is.numeric(xa) && is.numeric(yb)) { ct <- suppressWarnings(stats::cor.test(xa, yb)); { cf <- stats::coef(stats::lm(yb ~ xa)); sprintf("Pearson r = %.3f (p %s); fit line: %s = %s + %s x %s; n = %s", ct$estimate, fmt_p(ct$p.value), pd$b, fmt_est(cf[1]), fmt_est(cf[2]), pd$a, fmt_n(nrow(d))) } }
      else if (is.numeric(xa) != is.numeric(yb)) sprintf("%s groups; n = %s complete rows.", length(unique(if (is.numeric(xa)) yb else xa)), fmt_n(nrow(d)))
      else { cv <- cramers_v(xa, yb); sprintf("Cramer's V = %.3f (chi-square p %s); n = %s", cv$v, fmt_p(cv$p), fmt_n(cv$n)) }
    cats <- Filter(function(z) !is.numeric(z), list(xa, yb)); sm <- if (length(cats)) do.call(c, lapply(cats, function(z) small_groups(z, sn()))) else integer(0)
    htmltools::tags$div(htmltools::tags$p(class = "pair-stat", id = "eda_pair_stat_text", tip(htmltools::tags$span(txt), if (grepl("Cramer", txt)) "cramers_v" else "pairwise"), if (nrow(d) < sn()) small_badge(sn())),
      if (length(sm)) htmltools::tags$p(class = "coef-note", id = "eda_pair_small", small_badge(sn()), " ", small_line(sm, sn()))) })
  output$eda_dist_note <- shiny::renderUI({ d <- edf(); v <- input$eda_dist_var; shiny::req(v, v %in% names(d)); x <- d[[v]]
    sm <- if (is.numeric(x)) integer(0) else small_groups(x, sn()); n <- sum(!is.na(x))
    if (!length(sm) && n >= sn()) return(NULL)
    htmltools::tags$p(class = "coef-note", id = "eda_dist_small", small_badge(sn()), " ", if (length(sm)) small_line(sm, sn()) else sprintf("Only %s rows with a value.", fmt_n(n))) })
  output$eda_missing_note <- shiny::renderUI({ ms <- missing_summary(edf(), eda_v())
    p <- prep_ok(); my <- missing_y_line(p$dropped_missing_y, nrow(p$data), p$y)
    htmltools::tagList(htmltools::tags$p(n_badge(nrow(edf()), sn()), sprintf(" Complete rows across these %d variables: %s of %s.", length(eda_v()), fmt_n(attr(ms, "complete_rows")), fmt_n(nrow(edf())))),
      if (!is.null(my)) htmltools::tags$p(class = "coef-note", id = "eda_missing_y", tip(htmltools::tags$span(my), "missing_summary"))) })
  output$eda_missing_table <- DT::renderDT({ dt_opts(missing_display(missing_summary(edf(), eda_v())), 10) })
  output$eda_cramers_table <- DT::renderDT({ ct <- cramers_table(edf(), eda_v()); shiny::validate(shiny::need(!is.null(ct), "Pick at least two category variables."))
    dt_opts(cramers_display(ct), 10) })
  list(hier_run = hier_run, hv = hv, edf = edf)
}
