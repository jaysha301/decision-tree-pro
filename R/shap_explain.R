# Model explanations use a Training background and retain original predictor names.
# Classification explanations for linear and boosted models are on the model's link scale.
pm_shap <- function(pm, data, split = "Validation", bg_n = 50L, explain_n = 200L, seed = 2026L) {
  stopifnot(inherits(pm, "dtp_pm"), split %in% PM_SETS)
  rows <- pm$sets[[split]]; train <- pm$sets$Training; train_all <- train
  if (!length(rows) || !length(train)) stop("The selected split or Training background has no rows.")
  # Preserve the caller's random state while keeping sampling reproducible.
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = .GlobalEnv)
  on.exit(if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv) else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
  set.seed(seed)
  if (length(rows) > explain_n) rows <- sort(sample(rows, explain_n))
  if (length(train) > bg_n) train <- sort(sample(train, bg_n))
  X <- pm_prep_apply(pm$pp, data[rows, , drop = FALSE]); B <- pm_prep_apply(pm$pp, data[train, , drop = FALSE])
  vars <- pm$x_vars; contrib <- matrix(0, nrow(X), length(vars), dimnames = list(NULL, vars))
  scale <- if (pm$task == "regression") "prediction" else "probability"
  if (pm$algo == "xgb" && pm$task != "multiclass") {
    raw <- stats::predict(pm$fit, xgboost::xgb.DMatrix(pm_matrix(pm$pp, X)), predcontrib = TRUE)
    raw <- matrix(raw, nrow = nrow(X)); baseline <- raw[, ncol(raw)]
    for (j in seq_along(pm$pp$mm_cols)) {
      key <- pm$pp$mm_cols[j]; hit <- vars[key == vars | startsWith(key, paste0(vars, "="))]
      v <- hit[which.max(nchar(hit))]; contrib[, v] <- contrib[, v] + raw[, j]
    }
    if (pm$task == "binary") scale <- "log-odds"
    train <- train_all # Native TreeSHAP uses the fitted Training tree baseline.
  } else if (pm$algo == "reg" && pm$task != "multiclass") {
    train <- train_all; B <- pm_prep_apply(pm$pp, data[train, , drop = FALSE])
    fit <- pm$fit; tt <- stats::delete.response(stats::terms(fit)); Xk <- X[, attr(fit, "pm_vars"), drop = FALSE]; Bk <- B[, attr(fit, "pm_vars"), drop = FALSE]
    mx <- stats::model.matrix(tt, Xk, contrasts.arg = fit$contrasts, xlev = fit$xlevels)
    mb <- stats::model.matrix(tt, Bk, contrasts.arg = fit$contrasts, xlev = fit$xlevels)
    beta <- stats::coef(fit); beta[is.na(beta)] <- 0
    center <- colMeans(mb); vals <- sweep(mx, 2, center, "-") * rep(beta, each = nrow(mx))
    terms <- attr(tt, "term.labels"); assign <- attr(mx, "assign")
    for (j in which(assign > 0L)) { v <- gsub("`", "", terms[assign[j]], fixed = TRUE); if (v %in% vars) contrib[, v] <- contrib[, v] + vals[, j] }
    baseline <- rep(sum(center * beta), nrow(X)); if (pm$task == "binary") scale <- "log-odds"
  } else {
    predict_one <- function(d) { p <- pm_predict_core(pm$algo, pm$task, pm$fit, d, pm$pp, pm$ylev, pm$event); if (pm$task == "regression") as.numeric(p) else p[, if (pm$task == "binary") pm$event else pm$ylev[1]] }
    # Each permutation walks from a background row to the record, so contributions sum exactly.
    nperm <- min(20L, nrow(B)); baseline <- numeric(nrow(X))
    for (k in seq_len(nperm)) {
      d <- B[rep(k, nrow(X)), , drop = FALSE]; before <- predict_one(d); baseline <- baseline + before / nperm
      for (v in sample(vars)) { d[[v]] <- X[[v]]; after <- predict_one(d); contrib[, v] <- contrib[, v] + (after - before) / nperm; before <- after }
    }
    train <- train[seq_len(nperm)]

  }
  list(rows = rows, background_rows = train, values = X, contributions = contrib, baseline = baseline,
       prediction = baseline + rowSums(contrib), scale = scale, split = split, seed = seed, model = pm$name %||% pm$label, class_label = if (pm$task == "multiclass") pm$ylev[1] else if (pm$task == "binary") pm$event else NULL)
}

pm_shap_long <- function(x) {
  data.frame(row = rep(x$rows, times = ncol(x$contributions)), feature = rep(colnames(x$contributions), each = length(x$rows)), contribution = as.vector(x$contributions), stringsAsFactors = FALSE)
}
pm_shap_importance <- function(x) sort(colMeans(abs(x$contributions)), decreasing = TRUE)

# The optional plotting package is used when available; the fallback uses only ggplot2.
pm_shap_viz <- function(x) {
  if (isFALSE(getOption("dtp.shapviz", TRUE)) || !requireNamespace("shapviz", quietly = TRUE)) return(NULL)
  tryCatch(shapviz::shapviz(x$contributions, X = x$values, baseline = x$baseline[1]), error = function(e) NULL)
}
pm_shap_plot_bar <- function(x) {
  sv <- pm_shap_viz(x)
  if (!is.null(sv)) { p <- tryCatch(shapviz::sv_importance(sv, kind = "bar", fill = "#64748B", show_numbers = TRUE), error = function(e) NULL); if (!is.null(p)) return(p + ggplot2::theme_minimal()) }
  z <- pm_shap_importance(x); d <- data.frame(feature = factor(names(z), levels = rev(names(z))), value = as.numeric(z))
  ggplot2::ggplot(d, ggplot2::aes(x = value, y = feature)) + ggplot2::geom_col(fill = "#64748B") + ggplot2::geom_text(ggplot2::aes(label = sprintf("%.3f", value)), hjust = -0.1, size = 3) + ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, .18))) + ggplot2::labs(x = "Mean |SHAP|", y = NULL) + ggplot2::theme_minimal()
}
pm_shap_plot_beeswarm <- function(x) {
  sv <- pm_shap_viz(x)
  if (!is.null(sv)) { p <- tryCatch(shapviz::sv_importance(sv, kind = "beeswarm", color_bar_title = "Feature value"), error = function(e) NULL); if (!is.null(p)) return(p + ggplot2::theme_minimal()) }
  d <- pm_shap_long(x); d$feature <- factor(d$feature, levels = rev(names(pm_shap_importance(x))))
  d$value_rank <- unlist(lapply(x$values, function(v) { if (!is.numeric(v)) v <- as.numeric(factor(v)); rank(v, ties.method = "average") / length(v) }), use.names = FALSE)
  ggplot2::ggplot(d, ggplot2::aes(x = contribution, y = feature)) + ggplot2::geom_jitter(ggplot2::aes(colour = value_rank), height = .2, width = 0) + ggplot2::scale_colour_gradient(low = "#94A3B8", high = "#2563EB", name = "Feature value") + ggplot2::labs(x = "SHAP contribution", y = NULL) + ggplot2::theme_minimal()
}
pm_shap_plot_waterfall <- function(x, i) {
  sv <- pm_shap_viz(x)
  if (!is.null(sv)) { p <- tryCatch(shapviz::sv_waterfall(sv, row_id = i, fill_colors = c("#94A3B8", "#2563EB")), error = function(e) NULL); if (!is.null(p)) return(p + ggplot2::labs(subtitle = sprintf("Dataset baseline E[f(x)] = %.3f    Prediction = %.3f (%s)", x$baseline[i], x$prediction[i], x$scale)) + ggplot2::theme_minimal()) }
  v <- x$contributions[i, ]; v <- v[order(abs(v), decreasing = TRUE)]; n <- length(v)
  d <- data.frame(feature = factor(names(v), levels = rev(names(v))), start = x$baseline[i] + c(0, head(cumsum(v), -1)), end = x$baseline[i] + cumsum(v))
  ggplot2::ggplot(d, ggplot2::aes(y = feature, x = start, xend = end, yend = feature, colour = end >= start)) + ggplot2::geom_segment(arrow = grid::arrow(length = grid::unit(.12, "inches")), linewidth = 1) + ggplot2::scale_colour_manual(values = c("#94A3B8", "#2563EB"), guide = "none") + ggplot2::geom_vline(xintercept = c(x$baseline[i], x$prediction[i]), linetype = "dotted", colour = "#64748B") + ggplot2::labs(x = x$scale, y = NULL, subtitle = sprintf("Dataset baseline E[f(x)] = %.3f    Prediction = %.3f", x$baseline[i], x$prediction[i])) + ggplot2::theme_minimal()
}
pm_shap_plot_dependence <- function(x, v) {
  sv <- pm_shap_viz(x)
  if (!is.null(sv)) { p <- tryCatch(shapviz::sv_dependence(sv, v = v, color_var = NULL, color = "#2563EB"), error = function(e) NULL); if (!is.null(p)) return(p + ggplot2::theme_minimal()) }
  d <- data.frame(value = x$values[[v]], contribution = x$contributions[, v]); ggplot2::ggplot(d, ggplot2::aes(x = value, y = contribution)) + ggplot2::geom_point(colour = "#2563EB") + ggplot2::labs(x = v, y = "SHAP contribution") + ggplot2::theme_minimal()
}

pm_shap_ui <- function() {
  htmltools::tagList(
    gcard("Explainability (SHAP)", "shap_info",
      tinput(shiny::selectInput("shap_model", lab("Model", "shap_model"), choices = character(0), width = "100%"), "shap_model"),
      tinput(shiny::selectInput("shap_split", lab("Dataset split", "shap_split"), choices = c("Validation", "Test", "Training"), width = "100%"), "shap_split"),
      pbtn("shap_compute", "Compute SHAP", "shap_compute", "\u25b6"), shiny::uiOutput("shap_status")),
    gcard("Global SHAP Summary", "shap_info", shiny::plotOutput("shap_bar", height = "320px"), shiny::plotOutput("shap_beeswarm", height = "360px")),
    gcard("Why this prediction?", "shap_info",
      tinput(shiny::selectInput("shap_preset", lab("Record preset", "shap_record"), choices = c("Choose a row" = "row", "Highest predicted" = "high", "Lowest predicted" = "low", "Closest to 50% / median" = "middle")), "shap_record"),
      tinput(shiny::selectInput("shap_row", lab("Row #", "shap_record"), choices = character(0)), "shap_record"),
      shiny::plotOutput("shap_waterfall", height = "360px"), shiny::uiOutput("shap_takeaway")),
    gcard("Feature Dependence", "shap_info", tinput(shiny::selectInput("shap_feature", lab("Predictor", "shap_feature"), choices = character(0)), "shap_feature"), shiny::plotOutput("shap_dependence", height = "320px")),
    htmltools::tags$p(htmltools::tags$b("Keep in mind: "), "SHAP reflects how this model weights predictors. These contributions describe association, not cause."),
    tinput(shiny::downloadButton("shap_csv", "Download SHAP CSV", class = "btn-primary btn-lg-touch"), "shap_download"))
}

pm_shap_server <- function(input, output, session, rv, pv, prep_ok) {
  cache <- shiny::reactiveVal(list()); result <- shiny::reactiveVal(NULL)
  shiny::observeEvent(pv$models, {
    ms <- pv$models
    if (!isTRUE(shiny::isolate(rv$project_loading))) {
      old <- shiny::isolate(cache()); keep <- if (length(old)) vapply(strsplit(names(old), "::", fixed = TRUE), function(z) z[1] %in% names(ms), logical(1)) else logical(0); cache(old[keep])
      shown <- shiny::isolate(result()); if (!is.null(shown) && !(shown$model %in% names(ms))) result(NULL)
    }
    choices <- if (length(ms)) stats::setNames(names(ms), vapply(ms, function(m) paste(m$name, m$label, sep = " \u00b7 "), "")) else character(0)
    shiny::updateSelectInput(session, "shap_model", choices = choices, selected = shiny::isolate(pv$sel) %||% names(ms)[1])
  })
  # Default the split to the first non-empty split: Validation, else Test, else Training.
  split_counts <- shiny::reactive({ ms <- pv$models; m <- ms[[shiny::isolate(pv$sel) %||% ""]] %||% (if (length(ms)) ms[[1]]); if (is.null(m)) return(NULL); stats::setNames(vapply(PM_SETS, function(s) length(m$sets[[s]]), integer(1)), PM_SETS) })
  default_split <- function(cnt) { pref <- c("Validation", "Test", "Training"); hit <- pref[cnt[pref] > 0L]; if (length(hit)) hit[1] else "Training" }
  shiny::observeEvent(pv$models, {
    cnt <- split_counts(); if (is.null(cnt)) return()
    labs <- stats::setNames(PM_SETS, ifelse(cnt[PM_SETS] > 0L, sprintf("%s (n = %s)", PM_SETS, format(cnt[PM_SETS], big.mark = ",", trim = TRUE)), sprintf("%s (n = 0, empty)", PM_SETS)))
    cur <- shiny::isolate(input$shap_split)
    sel <- if (!is.null(cur) && cur %in% PM_SETS && cnt[[cur]] > 0L) cur else default_split(cnt)
    shiny::updateSelectInput(session, "shap_split", choices = labs, selected = sel)
  }, ignoreNULL = FALSE)
  empty_msg <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$shap_compute, {
    shiny::req(input$shap_model, input$shap_split); m <- pv$models[[input$shap_model]]; shiny::req(m)
    empty_msg(NULL)
    if (!length(m$sets[[input$shap_split]])) {
      cnt <- stats::setNames(vapply(PM_SETS, function(s) length(m$sets[[s]]), integer(1)), PM_SETS)
      empty_msg(sprintf("The %s split has no records (n = 0), so there is nothing to explain. Choose %s instead.", input$shap_split, default_split(cnt)))
      result(NULL); return()
    }
    key <- paste(input$shap_model, input$shap_split, sep = "::"); c0 <- cache()
    if (is.null(c0[[key]])) {
      out <- tryCatch(shiny::withProgress(message = "Computing SHAP", value = 0.3, pm_shap(m, prep_ok()$data, input$shap_split)), error = function(e) e)
      if (inherits(out, "error")) { shiny::showNotification(conditionMessage(out), type = "error"); return() }
      c0[[key]] <- out; cache(c0)
      rl_add(rv, "shap", "SHAP explanation", paste(input$shap_model, input$shap_split), sprintf("shap_result <- pm_shap(%s, prep$data, split = %s)", input$shap_model, rc_lit(input$shap_split)), "shap_result", sub = key)
    }
    result(c0[[key]])
    shiny::updateSelectInput(session, "shap_preset", choices = c("Choose a row" = "row", "Highest predicted" = "high", "Lowest predicted" = "low", stats::setNames("middle", if (m$task == "regression") "Closest to median" else "Closest to 50%")))
    shiny::updateSelectInput(session, "shap_row", choices = stats::setNames(as.character(c0[[key]]$rows), paste("Row #", c0[[key]]$rows)))
    shiny::updateSelectInput(session, "shap_feature", choices = colnames(c0[[key]]$contributions))
  })
  shiny::observeEvent(input$shap_preset, {
    x <- result(); shiny::req(x); p <- x$prediction
    target <- if (input$shap_preset == "high") which.max(p) else if (input$shap_preset == "low") which.min(p) else if (input$shap_preset == "middle") which.min(abs(p - if (x$scale == "probability") 0.5 else if (x$scale == "log-odds") 0 else stats::median(p))) else integer(0)
    if (length(target)) shiny::updateSelectInput(session, "shap_row", selected = as.character(x$rows[target]))
  }, ignoreInit = TRUE)
  output$shap_status <- shiny::renderUI({ em <- empty_msg(); if (!is.null(em)) return(htmltools::tags$p(class = "note", em)); x <- result(); if (is.null(x)) return(htmltools::tags$p("Fit a model and compute SHAP to see explanations.")); htmltools::tags$p(sprintf("%s: %d explained rows; Training background n = %d. Scale: %s.%s", x$split, length(x$rows), length(x$background_rows), x$scale, if (!is.null(x$class_label)) paste(" Class:", x$class_label, ".") else "")) })
  output$shap_bar <- shiny::renderPlot({ x <- result(); shiny::req(x); pm_shap_plot_bar(x) })
  output$shap_beeswarm <- shiny::renderPlot({ x <- result(); shiny::req(x); pm_shap_plot_beeswarm(x) })
  row_id <- shiny::reactive({ x <- result(); shiny::req(x, input$shap_row); i <- match(as.integer(input$shap_row), x$rows); shiny::req(!is.na(i)); i })
  output$shap_waterfall <- shiny::renderPlot({ x <- result(); pm_shap_plot_waterfall(x, row_id()) })
  output$shap_takeaway <- shiny::renderUI({ x <- result(); v <- x$contributions[row_id(), ]; up <- if (max(v) > 0) sprintf("%s (%.3f)", names(v)[which.max(v)], max(v)) else "none"; down <- if (min(v) < 0) sprintf("%s (%.3f)", names(v)[which.min(v)], min(v)) else "none"; htmltools::tags$p(sprintf("Dataset baseline %.3f; prediction %.3f. Largest upward contribution: %s; largest downward contribution: %s.", x$baseline[row_id()], x$prediction[row_id()], up, down)) })
  output$shap_dependence <- shiny::renderPlot({ x <- result(); v <- input$shap_feature; shiny::req(x, v, v %in% names(x$values)); pm_shap_plot_dependence(x, v) })
  output$shap_csv <- shiny::downloadHandler(filename = function() "shap_contributions.csv", content = function(file) { x <- result(); shiny::req(x); utils::write.csv(data.frame(row = x$rows, baseline = x$baseline, prediction = x$prediction, x$contributions, check.names = FALSE), file, row.names = FALSE) })
  list(cache = cache, result = result)
}
