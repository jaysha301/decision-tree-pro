# Decision Tree Pro v1.5: server for the Indirect Effects tab (AT39). All statistics come from R/indirect_effects.R.
# The tab uses the full file (every row), complete cases on the chosen columns; binary columns are coded 0/1.

# Columns that can be X, M or Y: numbers or two-level columns. Controls may also be categories (up to 12 levels).
ie_columns <- function(d, spec = NULL, controls = FALSE) {
  idf <- if (!is.null(spec) && !is.null(spec$flags)) spec$column[grepl("ID|constant", spec$flags)] else character(0)
  ok <- vapply(names(d), function(v) { x <- d[[v]]; u <- length(unique(x[!is.na(x)]))
    if (is.numeric(x) || is.logical(x)) u >= 2L else if (controls) u >= 2L && u <= 12L else u == 2L }, logical(1))
  setdiff(names(d)[ok], idf)
}
ie_defaults <- function(cols, p) {
  ibm <- all(c("OverTime", "JobSatisfaction", "Attrition", "TotalWorkingYears", "YearsAtCompany", "MonthlyIncome") %in% cols)
  if (ibm && identical(p$y, "Attrition")) return(list(x = "OverTime", m = "JobSatisfaction", y = "Attrition"))
  if (ibm) return(list(x = "TotalWorkingYears", m = "YearsAtCompany", y = "MonthlyIncome"))
  y <- if (p$y %in% cols) p$y else cols[length(cols)]
  rest <- setdiff(cols, y); xs <- intersect(p$x_vars, rest); if (length(xs) < 2L) xs <- rest
  list(x = xs[1], m = if (length(xs) > 1L) xs[2] else NULL, y = y)
}
ie_two_levels <- function(x) { u <- sort(unique(x[!is.na(x)])); if (length(u) == 2L) as.character(u) else NULL }
ie_fmt_ci <- function(lo, hi) ifelse(is.finite(lo) & is.finite(hi), paste0("[", ie_num(lo), ", ", ie_num(hi), "]"), "n/a")
ie_html_table <- function(id, df, keys) {
  htmltools::tags$div(class = "ie-table-wrap", htmltools::tags$table(class = "table table-sm ie-table", id = id,
    htmltools::tags$thead(htmltools::tags$tr(unname(Map(function(h, k) htmltools::tags$th(class = "gtip", tabindex = "0", "data-gloss" = k, "data-bs-title" = gloss(k), h), names(df), keys)))),
    htmltools::tags$tbody(lapply(seq_len(nrow(df)), function(i) htmltools::tags$tr(lapply(unname(as.list(df[i, , drop = FALSE])), function(v) htmltools::tags$td(as.character(v))))))))
}
ie_decomp_display <- function(r) {
  d <- r$decomp
  data.frame(Effect = d$effect, Estimate = vapply(d$estimate, ie_num, ""), "Std. beta" = vapply(d$std, function(v) if (is.finite(v)) ie_num(v) else "n/a", ""),
             SE = vapply(d$se, function(v) if (is.finite(v)) ie_num(v) else "n/a", ""), p = paste0(ie_pfmt(d$p), ie_stars(d$p)), "95% CI" = ie_fmt_ci(d$lo, d$hi),
             "% mediated" = ifelse(is.finite(d$pct), paste0(sprintf("%.0f%%", d$pct), ifelse(is.finite(d$pct_lo), sprintf(" [%.0f%%, %.0f%%]", d$pct_lo, d$pct_hi), "")), ""),
             check.names = FALSE, stringsAsFactors = FALSE)
}
ie_paths_display <- function(r) {
  P <- r$paths; lab <- c(X = r$labels$x, stats::setNames(r$labels$m, r$mediators), Y = r$labels$y, stats::setNames(r$labels$covs, r$covariates))
  nm <- function(v) ifelse(v %in% names(lab), lab[v], v)
  data.frame(Path = P$display, Route = paste(nm(P$from), IE_ARROW, nm(P$to)), Estimate = vapply(P$est, ie_num, ""),
             "Std. beta" = vapply(P$std, function(v) if (is.finite(v)) ie_num(v) else "n/a", ""), SE = vapply(P$se, function(v) if (is.finite(v)) ie_num(v) else "n/a", ""),
             p = paste0(ie_pfmt(P$p), ie_stars(P$p)), "95% CI" = ie_fmt_ci(P$lo, P$hi), n = fmt_n(r$n_complete), check.names = FALSE, stringsAsFactors = FALSE)
}
ie_eq_display <- function(r) {
  e <- r$equations
  data.frame(Step = e$step, Equation = paste0(e$title, ": ", e$equation), Path = e$path, Estimate = vapply(e$est, ie_num, ""), SE = vapply(e$se, ie_num, ""),
             p = paste0(ie_pfmt(e$p), ie_stars(e$p)), "95% CI" = ie_fmt_ci(e$lo, e$hi), Model = e$model, n = fmt_n(e$n), check.names = FALSE, stringsAsFactors = FALSE)
}

# R Code tab lines for the last run (reproduces the app's numbers, then the same models in plain package calls).
ie_rcode_lines <- function(a, r) {
  common <- sprintf("x = %s, mediators = %s, y = %s, covariates = %s, method = %s, path_mode = %s, y_event = %s, m_event = %s",
                    rc_lit(a$x), rc_lit(a$mediators), rc_lit(a$y), rc_lit(a$covariates), rc_lit(a$method), rc_lit(a$path_mode), rc_lit(a$y_event), rc_lit(a$m_event))
  L <- c("# Full data (every row of the file), complete cases on these columns. Binary columns are coded 0/1 (1 = the event level).",
    sprintf("ie <- run_indirect_effects(df, %s, sims = %s, seed = %s, ci_type = %s)", common, rc_lit(a$sims), rc_lit(a$seed), rc_lit(a$ci_type)),
    "cat(ie$takeaway$headline, \"\\n\", ie$takeaway$summary, \"\\n\")",
    "print(ie$decomp[, c(\"effect\", \"estimate\", \"std\", \"se\", \"p\", \"lo\", \"hi\", \"pct\")])",
    "# The same models in plain package calls. prep_indirect_data() renames the columns X, M1.., Y and C1.. (controls).",
    sprintf("iep <- prep_indirect_data(df, %s)", common), "d <- iep$data")
  fcall <- function(m, nm, what) { f <- paste(deparse(stats::formula(m), width.cutoff = 500L), collapse = " ")
    if (inherits(m, "glm")) sprintf("%s <- stats::glm(%s, data = d, family = stats::binomial())   # %s", nm, f, what) else sprintf("%s <- stats::lm(%s, data = d)   # %s", nm, f, what) }
  if (a$method == "sobel") {
    L <- c(L, fcall(r$models$total, "fit_c", "total effect c"), fcall(r$models$a, "fit_a", "path a (X to M)"), fcall(r$models$b, "fit_b", "paths b and c' (direct)"),
      "a <- coef(summary(fit_a))[\"X\", 1:2]; b <- coef(summary(fit_b))[\"M1\", 1:2]",
      "z <- unname((a[1] * b[1]) / sqrt(b[1]^2 * a[2]^2 + a[1]^2 * b[2]^2)); p_sobel <- 2 * stats::pnorm(-abs(z))   # Sobel test",
      "cat(sprintf(\"Sobel: indirect a*b = %.4f, z = %.3f, p = %.4g\\n\", unname(a[1] * b[1]), z, p_sobel))")
  } else if (a$method == "mediation") {
    L <- c(L, fcall(r$mediate$model.m, "fit_m", "mediator model"), fcall(r$mediate$model.y, "fit_y", "outcome model"),
      sprintf("set.seed(%s)", rc_lit(a$seed)),
      if (!is.null(r$contrast)) c("x_mean <- mean(d$X, na.rm = TRUE)   # continuous X: compare the mean with mean + 1",
        sprintf("med <- mediation::mediate(fit_m, fit_y, treat = \"X\", mediator = \"M1\", control.value = x_mean, treat.value = x_mean + 1, boot = TRUE, sims = %s)", rc_lit(a$sims)))
      else sprintf("med <- mediation::mediate(fit_m, fit_y, treat = \"X\", mediator = \"M1\", boot = TRUE, sims = %s)", rc_lit(a$sims)), "summary(med)   # ACME = indirect, ADE = direct")
  } else {
    syn <- r$syntax
    L <- c(L, if (!grepl("'", syn, fixed = TRUE)) c("model <- '", strsplit(syn, "\n", fixed = TRUE)[[1]], "'") else paste("model <-", rc_lit(syn)),
      if (identical(a$ci_type, "bootstrap")) c(sprintf("set.seed(%s)", rc_lit(a$seed)), sprintf("fit <- lavaan::sem(model, data = d, se = \"bootstrap\", bootstrap = %s)", rc_lit(a$sims))) else "fit <- lavaan::sem(model, data = d)",
      "pe <- lavaan::parameterEstimates(fit, standardized = TRUE, ci = TRUE)", "print(pe[nzchar(pe$label) | pe$op == \":=\", c(\"lhs\", \"op\", \"rhs\", \"label\", \"est\", \"se\", \"pvalue\", \"ci.lower\", \"ci.upper\", \"std.all\")])",
      "lavaan::fitMeasures(fit, c(\"cfi\", \"tli\", \"rmsea\", \"srmr\", \"chisq\", \"df\", \"pvalue\"))")
  }
  L
}

# Phone widths: the takeaway card already states the headline, so the chart drops its title, wraps its labels and widens the margins.
ie_decomp_plot_fit <- function(g, w) {
  if (w >= 600) return(g)
  wrap <- function(s, k) paste(strwrap(s, k), collapse = "\n")
  g$labels$title <- NULL
  if (!is.null(g$labels$caption)) g$labels$caption <- wrap(g$labels$caption, floor(w / 7.5))
  if (!is.null(g$labels$subtitle)) g$labels$subtitle <- wrap(g$labels$subtitle, floor(w / 8))
  if (!is.null(g$labels$x)) g$labels$x <- wrap(g$labels$x, floor(w / 10))
  ti <- which(vapply(g$layers, function(l) inherits(l$geom, "GeomText"), logical(1))); if (length(ti)) g$layers[ti] <- NULL
  g <- g + ggplot2::geom_label(ggplot2::aes(x = -Inf, label = lbl, colour = grp), hjust = -0.02, vjust = -1.1, size = 3.1, fontface = "bold", fill = "white", linewidth = 0, label.padding = grid::unit(0.08, "lines"))   # white label background so the zero line does not cross the values; estimate labels left-aligned above each bar, never clipped
  suppressMessages(g + ggplot2::scale_y_discrete(labels = function(v) vapply(strwrap(v, 18, simplify = FALSE), paste, "", collapse = "\n")) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.06, 0.06))) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 9.5), plot.subtitle = ggplot2::element_text(size = 11)))
}

indirect_server <- function(input, output, session, rv, prep_ok, event_level) {
  iv <- shiny::reactiveValues(res = NULL, err = NULL)
  ie_df <- shiny::reactive({ shiny::req(rv$raw); rv$raw })
  shiny::observeEvent(prep_ok(), {
    iv$res <- NULL; iv$err <- NULL; rv$ie_code <- NULL
    d <- ie_df(); p <- prep_ok(); cols <- ie_columns(d, rv$spec); cv <- ie_columns(d, rv$spec, controls = TRUE); df0 <- ie_defaults(cols, p)
    shiny::updateSelectizeInput(session, "ie_x", choices = cols, selected = df0$x)
    shiny::updateSelectizeInput(session, "ie_m", choices = cols, selected = df0$m)
    shiny::updateSelectizeInput(session, "ie_ms", choices = cols, selected = df0$m)
    shiny::updateSelectizeInput(session, "ie_y", choices = cols, selected = df0$y)
    shiny::updateSelectizeInput(session, "ie_covs", choices = cv, selected = character(0))
  })
  cur_m <- function() { v <- if (identical(input$ie_method, "lavaan")) input$ie_ms else input$ie_m; v <- as.character(v %||% character(0)); v[nzchar(v)] }
  output$ie_n_label <- shiny::renderUI({ full_data_label(nrow(ie_df())) })
  output$ie_events_ui <- shiny::renderUI({
    d <- ie_df(); y <- input$ie_y; ms <- cur_m(); out <- list()
    if (!is.null(y) && nzchar(y) && y %in% names(d) && !is.null(l <- ie_two_levels(d[[y]]))) {
      ev <- if (identical(y, prep_ok()$y) && isTRUE(event_level() %in% l)) event_level() else { yy <- l[grepl("^(yes|y|true|1)$", l, ignore.case = TRUE)]; if (length(yy)) yy[1] else l[2] }
      out <- c(out, list(tinput(shiny::selectInput("ie_y_event", lab(paste0("Event level of ", y, " (coded 1)"), "ie_event"), choices = l, selected = ev, width = "100%"), "ie_event")))
    }
    for (i in seq_along(ms)) if (ms[i] %in% names(d) && !is.null(l <- ie_two_levels(d[[ms[i]]]))) {
      yy <- l[grepl("^(yes|y|true|1)$", l, ignore.case = TRUE)]
      out <- c(out, list(tinput(shiny::selectInput(paste0("ie_m_event_", i), lab(paste0("Event level of ", ms[i], " (coded 1)"), "ie_event"), choices = l, selected = if (length(yy)) yy[1] else l[2], width = "100%"), "ie_event")))
    }
    if (length(out)) htmltools::tags$div(class = "ie-events", out)
  })
  output$ie_sample_hint <- shiny::renderUI({
    cols <- names(ie_df()); if (!all(c("OverTime", "JobSatisfaction", "TotalWorkingYears", "YearsAtCompany", "MonthlyIncome") %in% cols)) return(NULL)
    htmltools::tags$p(class = "note ie-hint", id = "ie_sample_hint", "Try: OverTime \u2192 JobSatisfaction \u2192 Attrition (binary Y), or TotalWorkingYears \u2192 YearsAtCompany \u2192 MonthlyIncome (a clean partial mediation).")
  })
  clamp <- function(v, lo, hi, def) { v <- suppressWarnings(as.integer(v)); if (!length(v) || is.na(v)) def else max(lo, min(hi, v)) }
  shiny::observeEvent(input$ie_run, {
    meth <- input$ie_method %||% "sobel"; ms <- cur_m(); y <- input$ie_y %||% ""; d <- ie_df()
    me <- character(0); for (i in seq_along(ms)) { v <- input[[paste0("ie_m_event_", i)]]; if (!is.null(v) && !is.null(l <- ie_two_levels(d[[ms[i]]])) && v %in% l) me[ms[i]] <- v }
    ye <- if (y %in% names(d) && !is.null(l <- ie_two_levels(d[[y]])) && isTRUE(input$ie_y_event %in% l)) input$ie_y_event else NULL
    boot <- identical(meth, "lavaan") && identical(input$ie_ci, "bootstrap")
    a <- list(x = input$ie_x %||% "", mediators = ms, y = y, covariates = as.character(input$ie_covs %||% character(0)), method = meth,
              path_mode = if (identical(meth, "lavaan") && length(ms) > 1L) (input$ie_mode %||% "parallel") else "parallel",
              y_event = ye, m_event = if (length(me)) me else NULL,
              sims = if (meth == "mediation") clamp(input$ie_sims, 50L, IE_MAX_SIMS, 500L) else if (boot) clamp(input$ie_boot, 50L, IE_MAX_BOOT_LAVAAN, 200L) else NULL,
              seed = if (boot) clamp(input$ie_seed2, 1L, .Machine$integer.max, 2026L) else clamp(input$ie_seed, 1L, .Machine$integer.max, 2026L),
              ci_type = if (boot) "bootstrap" else "standard")
    res <- tryCatch(shiny::withProgress(message = "Fitting the indirect-effects models", value = 0.3, {
      if (meth == "mediation" || boot) shiny::incProgress(0.2, detail = sprintf("%d bootstrap samples", a$sims))
      do.call(run_indirect_effects, c(list(df = d), a)) }), error = function(e) e)
    if (inherits(res, "error")) { iv$res <- NULL; iv$err <- sub("^Error in [^:]*: ", "", conditionMessage(res)); rv$ie_code <- NULL; return() }
    iv$err <- NULL; iv$res <- res; rv$ie_code <- ie_rcode_lines(a, res)
    rl_add(rv, "indirect", "Indirect effects", sprintf("%s: %s -> %s -> %s", switch(meth, sobel = "Classic regression + Sobel", mediation = "Bootstrap mediation", "Path analysis (lavaan)"), a$x, paste(a$mediators, collapse = " + "), a$y), rv$ie_code, "ie")
  })
  output$ie_takeaway <- shiny::renderUI({
    if (!is.null(iv$err)) return(htmltools::tags$div(class = "alert alert-warning", id = "ie_error", role = "alert", iv$err))
    r <- iv$res
    if (is.null(r)) return(htmltools::tags$div(class = "card gcard ie-empty", htmltools::tags$div(class = "card-body", htmltools::tags$p(class = "note", id = "ie_empty", "Pick a predictor (X), a mediator (M) and an outcome (Y), then click Run indirect effects."))))
    tk <- r$takeaway; warn <- tk$warnings; if (isTRUE(r$small_n_warning)) warn <- warn[!grepl("^Very small group", warn)]
    htmltools::tags$div(class = "card gcard ie-takeaway", id = "ie_takeaway_card", "data-gloss" = "ie_takeaway",
      htmltools::tags$div(class = "card-header", htmltools::tags$span(class = "card-title-text", "Takeaway"), info("ie_takeaway"),
        htmltools::tags$span(class = "ie-nbadges", n_badge(r$n_complete), if (r$n_dropped > 0) htmltools::tags$span(class = "nlab ie-dropped gtip", tabindex = "0", "data-gloss" = "complete_cases", "data-bs-title" = gloss("complete_cases"), sprintf("%s dropped (missing)", fmt_n(r$n_dropped))))),
      htmltools::tags$div(class = "card-body",
        if (isTRUE(r$small_n_warning)) htmltools::tags$div(class = "alert alert-warning ie-small-n", id = "ie_small_n", role = "alert", htmltools::tags$strong("Very small group, results unreliable. "),
          sprintf("Only %s complete rows (n < 30). Treat these estimates as a hint, not a finding.", fmt_n(r$n_complete))),
        htmltools::tags$p(class = "ie-headline", id = "ie_headline", tk$headline),
        htmltools::tags$p(class = "ie-summary", id = "ie_summary", tk$summary),
        if (length(warn)) htmltools::tags$div(class = "alert alert-secondary ie-warn", id = "ie_warnings", lapply(warn, htmltools::tags$p)),
        htmltools::tags$div(class = "ie-keep", id = "ie_keep", htmltools::tags$div(class = "ie-keep-title", "Keep in mind", info("ie_keep")), htmltools::tags$ul(lapply(tk$keep_in_mind, htmltools::tags$li)))))
  })
  output$ie_diagram <- shiny::renderUI({
    r <- iv$res; if (is.null(r)) return(htmltools::tags$p(class = "note", "The path diagram appears after a run."))
    wide <- identical(r$method, "lavaan") && identical(r$path_mode, "serial") && length(r$mediators) >= 2L
    htmltools::tagList(htmltools::tags$div(class = paste("ie-svg-wrap", if (wide) "ie-wide"), id = "ie_svg_wrap", tabindex = "0", "aria-label" = "Path diagram; hover or tap a path for its statistics",
      htmltools::HTML(build_indirect_svg(r))),
      htmltools::tags$p(class = "ie-hint-tap note", if (wide) "Hover or tap a path, badge or box for its full statistics and n. On a small screen, swipe the diagram sideways." else "Hover or tap a path, badge or box for its full statistics and n."))
  })
  plot_w <- function() { w <- session$clientData$output_ie_decomp_plot_width; if (is.numeric(w) && length(w) == 1L && w > 0) w else 800 }
  output$ie_decomp_plot <- shiny::renderPlot({ r <- iv$res; shiny::validate(shiny::need(!is.null(r), "The chart appears after a run."))
    print(ie_decomp_plot_fit(build_indirect_decomp_plot(r), plot_w())) },
    height = function() { r <- iv$res; if (is.null(r)) 60 else if (plot_w() < 600) 170 + 84 * nrow(r$decomp) else 190 + 52 * nrow(r$decomp) }, res = 96, bg = "white")
  output$ie_tables <- shiny::renderUI({
    r <- iv$res; if (is.null(r)) return(htmltools::tags$p(class = "note", "Tables appear after a run."))
    fit <- r$fit
    fit_ui <- if (identical(r$method, "lavaan") && !is.null(fit)) {
      if (isTRUE(fit$saturated)) htmltools::tags$p(class = "ie-fit", id = "ie_fit", htmltools::tags$span(class = "ie-sat-badge gtip", tabindex = "0", "data-gloss" = "ie_fit", "data-bs-title" = gloss("ie_fit"), "Saturated model (df = 0)"), " ", fit$note)
      else if (!is.null(fit$indices)) { ix <- fit$indices; f2 <- function(k, d = 3) if (is.null(ix[[k]]) || !is.finite(ix[[k]])) "n/a" else formatC(ix[[k]], format = "f", digits = d)
        htmltools::tags$div(class = "ie-fit ie-fit-strip", id = "ie_fit", info("ie_fit"),
          lapply(list(c("CFI", f2("cfi")), c("TLI", f2("tli")), c("RMSEA", f2("rmsea")), c("SRMR", f2("srmr")), c("\u03c7\u00b2", f2("chisq", 2)), c("df", f2("df", 0)), c("p", ie_pfmt(ix[["pvalue"]]))),
                 function(z) htmltools::tags$span(class = "ie-fit-item", htmltools::tags$span(class = "ie-fit-k", z[1]), htmltools::tags$b(z[2])))) }
      else htmltools::tags$p(class = "note", id = "ie_fit", fit$note)
    }
    htmltools::tagList(
      htmltools::tags$h4(class = "ie-sub", "Effect decomposition ", htmltools::tags$span(class = "nlab", paste0("n = ", fmt_n(r$n_complete)))),
      ie_html_table("ie_decomp_table", ie_decomp_display(r), c("ie_effect", "estimate", "ie_std", "se", "pvalue", "ie_ci95", "ie_pct")),
      if (identical(r$method, "sobel") && !is.null(r$equations)) htmltools::tagList(htmltools::tags$h4(class = "ie-sub", "Regression equations (c, a, b, c')"),
        ie_html_table("ie_eq_table", ie_eq_display(r), c("hier_step", "ie_eq", "ie_path", "estimate", "se", "pvalue", "ie_ci95", "ie_model", "n")),
        htmltools::tags$p(class = "note", id = "ie_sobel_line", sprintf("Sobel test: indirect a\u00d7b = %s, z = %s, p %s.", ie_num(r$sobel$indirect), ie_num(r$sobel$z, 2), ie_pfmt(r$sobel$p))))
      else htmltools::tagList(htmltools::tags$h4(class = "ie-sub", "Paths"), ie_html_table("ie_paths_table", ie_paths_display(r), c("ie_path", "ie_route", "estimate", "ie_std", "se", "pvalue", "ie_ci95", "n"))),
      if (!is.null(fit_ui)) htmltools::tagList(htmltools::tags$h4(class = "ie-sub", "Model fit"), fit_ui))
  })
  list(res = shiny::reactive(iv$res))
}
