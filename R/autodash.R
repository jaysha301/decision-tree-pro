# Decision Tree Pro v1.4: Auto dashboard (AT37). One click builds an interactive model-explanation dashboard (modelStudio + DALEX)
# for the current data and Y: feature importance, break-down, SHAP values, partial dependence, ceteris paribus, distributions and model performance.
# The model is a random forest (ranger) fitted on the Training rows only (a capped random sample), so Test and Validation rows are never touched.
# modelStudio, DALEX and ranger are CRAN packages; they are loaded only here. Telemetry is switched off.

AD_PKGS <- c("modelStudio", "DALEX", "ranger")
AD_CAPS <- c(200L, 500L, 1000L, 2000L)   # row-sample choices
AD_CAP_DEFAULT <- 500L
AD_OBS_MAX <- 5L                         # most observations explained in one dashboard
AD_OBS_DEFAULT <- 3L
AD_DETAIL <- list(quick = list(label = "Quick (about 20 s)", N = 100L, B = 3L), standard = list(label = "Standard (about 45 s)", N = 200L, B = 5L))
AD_ACCENT <- "#1F3A5F"; AD_GREY <- "#9AA0A6"; AD_DARKGREY <- "#5F6368"

autodash_missing <- function() {
  m <- AD_PKGS[!vapply(AD_PKGS, requireNamespace, logical(1), quietly = TRUE)]
  if (!length(m)) return(NULL)
  sprintf("The Auto dashboard needs the %s package%s. Install once with install.packages(c(%s)), then restart the app.", paste(m, collapse = ", "), if (length(m) > 1) "s" else "", paste(sprintf("\"%s\"", m), collapse = ", "))
}

# Pick up to k rows of a node at random (fixed seed), or all of them when it has fewer.
autodash_sample_rows <- function(rows, k, seed = 1L) {
  rows <- as.integer(rows); k <- max(1L, min(as.integer(k), AD_OBS_MAX))
  if (length(rows) <= k) return(sort(rows))
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE); old <- if (had) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (had) assign(".Random.seed", old, envir = globalenv()), add = TRUE)
  set.seed(seed); sort(sample(rows, k))
}

autodash_auc <- function(score, pos) {
  r <- rank(score); n1 <- sum(pos); n0 <- sum(!pos)
  if (n1 == 0 || n0 == 0) return(NA_real_)
  (sum(r[pos]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# Prepare the model and the explainer. data = the prepared data frame (Y and X columns); fit_rows = the Training rows; obs_rows = rows to explain (a subset of fit_rows).
autodash_prepare <- function(data, y, x_vars, tree_type, class = NULL, fit_rows = seq_len(nrow(data)), obs_rows = integer(0), cap = AD_CAP_DEFAULT, seed = 1L, trees = 200L) {
  if (!is.null(autodash_missing())) stop(autodash_missing())
  x_vars <- setdiff(intersect(x_vars, names(data)), y)
  if (!length(x_vars)) stop("The Auto dashboard needs at least one predictor column.")
  vars <- c(y, x_vars); pool <- as.integer(fit_rows)
  cc <- stats::complete.cases(data[pool, vars, drop = FALSE]); dropped_na <- sum(!cc); pool <- pool[cc]
  if (length(pool) < 20) stop(sprintf("Only %d complete Training rows: too few to fit a forest (need at least 20).", length(pool)))
  cap <- max(50L, as.integer(cap)); obs_all <- as.integer(obs_rows); obs_keep <- intersect(obs_all, pool)
  obs_keep <- utils::head(obs_keep, AD_OBS_MAX)
  if (!length(obs_keep)) stop("Pick at least one Training row to explain.")
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE); old <- if (had) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (had) assign(".Random.seed", old, envir = globalenv()), add = TRUE)
  set.seed(seed)
  samp <- if (length(pool) > cap) sort(c(obs_keep, sample(setdiff(pool, obs_keep), cap - length(obs_keep)))) else pool
  X <- data[samp, x_vars, drop = FALSE]
  for (v in names(X)) { if (is.character(X[[v]]) || is.logical(X[[v]])) X[[v]] <- factor(X[[v]]) else if (is.factor(X[[v]])) X[[v]] <- droplevels(X[[v]]) }
  X <- X[, vapply(X, function(z) length(unique(z)) > 1, logical(1)), drop = FALSE]
  if (!ncol(X)) stop("Every predictor is constant in the sampled rows.")
  rownames(X) <- paste("row", samp)
  classification <- !identical(tree_type, "regression")
  yv <- data[[y]][samp]
  if (classification) {
    yf <- factor(as.character(yv)); lv <- levels(yf)
    if (length(lv) < 2) stop("Y has only one class in the sampled rows.")
    if (is.null(class) || !class %in% lv) class <- lv[length(lv)]
    ynum <- as.numeric(yf == class)
    fit <- ranger::ranger(x = X, y = yf, probability = TRUE, num.trees = as.integer(trees), seed = as.integer(seed), importance = "impurity")
    pf <- local({ cl <- class; function(model, newdata) stats::predict(model, newdata)$predictions[, cl] })
    oob <- fit$predictions[, class]
    perf <- list(kind = "classification", auc = autodash_auc(oob, ynum == 1), n_event = sum(ynum), base = mean(ynum))
  } else {
    ynum <- as.numeric(yv)
    fit <- ranger::ranger(x = X, y = ynum, num.trees = as.integer(trees), seed = as.integer(seed), importance = "impurity")
    pf <- function(model, newdata) stats::predict(model, newdata)$predictions
    perf <- list(kind = "regression", r2 = 1 - fit$prediction.error / (mean((ynum - mean(ynum))^2)), n_event = NA_integer_, base = NA_real_)
  }
  explainer <- DALEX::explain(fit, data = X, y = ynum, predict_function = pf, label = "random forest", type = if (classification) "classification" else "regression", verbose = FALSE)
  io <- match(obs_keep, samp)
  imp <- fit$variable.importance; top <- if (length(imp) && any(is.finite(imp))) names(imp)[which.max(imp)] else NA_character_
  list(model = fit, explainer = explainer, obs = X[io, , drop = FALSE], obs_y = ynum[io], obs_rows = obs_keep, y = y, class = if (classification) class else NULL, classification = classification,
       n_pool = length(pool), n_fit = length(samp), sampled = length(pool) > cap, cap = cap, seed = as.integer(seed), trees = as.integer(trees), dropped_na = dropped_na,
       obs_dropped = length(setdiff(obs_all, obs_keep)), x_used = names(X), x_left_out = setdiff(x_vars, names(X)), perf = perf, top = top, importance = imp)
}

# One plain note (n first) for the page and the dashboard subtitle.
autodash_note <- function(ad) {
  n <- function(z) format(z, big.mark = ",", trim = TRUE)
  c(sprintf("n = %s Training rows used to fit the forest%s; %d predictor%s; %s tree%s.", n(ad$n_fit), if (ad$sampled) sprintf(" (a random sample of %s, seed %d)", n(ad$n_pool), ad$seed) else "", length(ad$x_used), if (length(ad$x_used) == 1) "" else "s", n(ad$trees), if (ad$trees == 1) "" else "s"),
    sprintf("Explaining %d observation%s (%s).%s", length(ad$obs_rows), if (length(ad$obs_rows) == 1) "" else "s", paste0("row ", paste(ad$obs_rows, collapse = ", row ")),
      if (ad$obs_dropped > 0) sprintf(" %d picked row(s) were left out (not complete Training rows, or over the limit of %d).", ad$obs_dropped, AD_OBS_MAX) else ""),
    if (ad$classification) sprintf("Explained: the predicted probability of %s = %s. Out-of-bag AUC %s (%s %s rows in the sample).", ad$y, ad$class, if (is.na(ad$perf$auc)) "n/a" else sprintf("%.2f", ad$perf$auc), n(ad$perf$n_event), ad$class)
    else sprintf("Explained: the predicted value of %s. Out-of-bag R-squared %.2f.", ad$y, ad$perf$r2),
    if (!is.null(ad$top) && !is.na(ad$top)) { if (identical(ad$top_measure, "permutation")) sprintf("Matters most to the model's predictions: %s (permutation importance, the same measure as the chart Which columns matter most).", ad$top)
      else sprintf("Matters most to the model's predictions: %s (impurity importance; the dashboard chart uses permutation importance).", ad$top) },
    AD_NOT_CAUSAL,
    if (ad$dropped_na > 0) sprintf("%s Training row(s) with a missing value were left out.", n(ad$dropped_na)),
    if (length(ad$x_left_out)) sprintf("Left out (constant in the sample): %s.", paste(ad$x_left_out, collapse = ", ")))
}
# Plain-language column name: "MonthlyIncome" -> "Monthly income", "years_at_company" -> "Years at company".
autodash_pretty <- function(x) {
  z <- gsub("([a-z0-9])([A-Z])", "\\1 \\2", x); z <- gsub("[._]+", " ", z); z <- trimws(gsub(" +", " ", z))
  w <- strsplit(z, " ", fixed = TRUE)[[1]]
  if (!length(w)) return(x)
  w[-1] <- ifelse(grepl("^[A-Z][a-z]", w[-1]), tolower(w[-1]), w[-1])   # keep acronyms such as ID as they are
  paste0(toupper(substr(w[1], 1, 1)), substring(paste(w, collapse = " "), 2))
}
# Phone: long names keep their start and end ("YearsSinceLastPromotion" -> "YearsS..motion"), so two similar names stay apart.
autodash_short_names <- function(x, k = 14L) { h <- (k - 2L) %/% 2L; s <- ifelse(nchar(x) > k, paste0(substr(x, 1, h), "..", substring(x, nchar(x) - h + 1L)), x); make.unique(s, sep = "_") }
AD_NOT_CAUSAL <- "Model-based patterns, not causes: this shows what the forest uses to predict, not what would change the outcome."
# The column the dashboard's own importance chart ranks first (permutation importance, read from the widget data), so the
# headline always matches the chart. NA when the chart data is not found.
autodash_fi_top <- function(w) {
  s <- w$x$data; if (!is.character(s)) return(NA_character_)
  m <- regmatches(s, gregexpr('[{]"variable":"[^"]+","label":"[^"]*","dropout_loss":[-0-9.eE+]+', s))[[1]]
  if (!length(m)) return(NA_character_)
  v <- sub('^[{]"variable":"([^"]+)".*$', "\\1", m); l <- suppressWarnings(as.numeric(sub('^.*"dropout_loss":', "", m)))
  keep <- !grepl("^_", v) & is.finite(l); if (!any(keep)) return(NA_character_)
  v[keep][which.max(l[keep])]
}
# Takeaway title: the column the model's predictions depend on most, in plain, non-causal words.
autodash_title <- function(ad, short = FALSE) {
  top <- ad$top
  if (is.null(top) || is.na(top)) return(if (short) "Which columns matter most" else if (ad$classification) sprintf("Which columns matter most to the predicted chance of %s = %s", ad$y, ad$class) else sprintf("Which columns matter most to the predicted %s", ad$y))
  p <- autodash_pretty(top)
  if (short) { if (nchar(p) > 18) p <- paste0(substr(p, 1, 17), ".."); return(sprintf("%s matters most", p)) }
  sprintf("%s matters most to the model's predictions", p)
}

# Build the dashboard (a modelStudio widget). The light colours follow the app: one accent, the rest grey.
autodash_build <- function(ad, N = 200L, B = 5L, max_features = 8L, facet_dim = c(2L, 2L), plot_w = 420L, plot_h = 280L, fit_width = NULL) {
  ml <- max(105, 7 * max(nchar(ad$x_used)))   # modelStudio's own left margin (room for the longest column name)
  narrow <- FALSE
  if (!is.null(fit_width)) {   # size the plots to the frame so nothing is cut off: the width per plot minus margins and the scroll bar
    per <- floor(fit_width / facet_dim[2]); narrow <- per < 520; if (narrow) ml <- min(ml, 130)
    plot_w <- as.integer(max(160, min(560, per - ml - 56))); plot_h <- as.integer(max(150, round(plot_w * 0.66)))
  }
  ex <- ad$explainer; obs <- ad$obs; shortened <- FALSE
  if (narrow) {   # phone: long column names would be cut off at the left of the plots, so shorten them (the forest still sees the real names)
    orig <- ad$x_used; sh <- autodash_short_names(orig)
    if (!identical(orig, sh)) {
      shortened <- TRUE; pf0 <- ex$predict_function
      pf2 <- function(model, newdata) { names(newdata) <- orig[match(names(newdata), sh)]; pf0(model, newdata) }
      X2 <- ex$data; names(X2) <- sh[match(names(X2), orig)]; names(obs) <- sh[match(names(obs), orig)]
      ex <- DALEX::explain(ex$model, data = X2, y = ex$y, predict_function = pf2, label = ex$label, type = if (ad$classification) "classification" else "regression", verbose = FALSE)
    }
    ml <- max(90, min(ml, 7 * max(nchar(sh)) + 8))
    if (!is.null(fit_width)) { plot_w <- as.integer(max(160, min(560, floor(fit_width / facet_dim[2]) - ml - 56))); plot_h <- as.integer(max(150, round(plot_w * 0.66))) }
  }
  opts <- modelStudio::ms_options(positive_color = AD_ACCENT, negative_color = AD_GREY, default_color = AD_DARKGREY, bar_color = AD_GREY, line_color = AD_ACCENT, point_color = AD_ACCENT,
    fi_bar_color = AD_GREY, cp_point_color = AD_ACCENT, w = as.integer(plot_w), h = as.integer(plot_h), margin_left = ml, ms_title = autodash_title(ad, short = narrow), ms_subtitle = if (narrow) sprintf("n = %s Training rows, %s trees%s", format(ad$n_fit, big.mark = ",", trim = TRUE), ad$trees, if (shortened) "; long names shortened" else "") else autodash_note(ad)[1], bd_title = "Break down (this row)", sv_title = "SHAP values (this row)",
    cp_title = "What if one column changed (this row)", fi_title = "Which columns matter most", pd_title = "Average effect of one column", ad_title = "Accumulated effect of one column", fd_title = "Distribution of one column",
    rv_title = "Residuals", tv_title = "Target against one column", at_title = "Target against one column")
  w <- suppressWarnings(suppressMessages(modelStudio::modelStudio(ex, new_observation = obs, new_observation_y = ad$obs_y, new_observation_n = nrow(obs), facet_dim = facet_dim,
    max_features = as.integer(max_features), N = as.integer(N), B = as.integer(B), eda = TRUE, open_plots = "fi", show_info = FALSE, telemetry = FALSE, options = opts)))
  # headline from the chart's own (permutation) importance, so the title and the chart agree
  top <- autodash_fi_top(w); if (shortened && !is.na(top)) top <- ad$x_used[match(top, autodash_short_names(ad$x_used))]
  if (!is.na(top)) { ad$top <- top; ad$top_measure <- "permutation"; if (!is.null(w$x$options$ms_title)) w$x$options$ms_title <- autodash_title(ad, short = narrow) }
  w <- autodash_light(w, narrow); attr(w, "fi_top") <- if (is.na(top)) NULL else top
  w
}

AD_LIGHT_CSS <- "html, body { background: #FFFFFF !important; color: #1E2A38 !important; color-scheme: light; margin: 0; font-family: Inter, -apple-system, 'Segoe UI', Roboto, 'Helvetica Neue', Arial, sans-serif; }
svg text { fill: #1E2A38; } .tooltip-d3, .d3-tip { background: #FFFFFF !important; color: #1E2A38 !important; border: 1px solid #D0D4D9; }"
# modelStudio ships a purple/teal/red palette inside its script and style; map every colour to the app palette (navy accent, greys) so the dashboard matches the app.
AD_COLOUR_MAP <- c("#371ea3" = "#1F3A5F", "#46bac2" = "#9AA0A6", "#8bdcbe" = "#1F3A5F", "#f05a71" = "#9AA0A6", "#4378bf" = "#5F6368", "#ffa58c" = "#9AA0A6", "#ae2c87" = "#5F6368")
AD_NARROW_CSS <- "select { top: 74px !important; max-width: 46% !important; font-size: 12px !important; } select:nth-of-type(1) { right: 6px !important; left: auto !important; } select:nth-of-type(2) { left: 6px !important; right: auto !important; } text.bigTitle { font-size: 12px !important; } .mainTitle { font-size: 17px !important; } .subTitle { font-size: 12px !important; } .descriptionLabel { font-size: 11px !important; }"   # phone: the two menus sit under the title, side by side
autodash_light <- function(w, narrow = FALSE) {
  for (k in names(AD_COLOUR_MAP)) for (f in c("script", "style")) if (is.character(w$x[[f]])) w$x[[f]] <- gsub(k, AD_COLOUR_MAP[[k]], w$x[[f]], ignore.case = TRUE)
  htmlwidgets::prependContent(w, htmltools::tags$style(htmltools::HTML(paste(AD_LIGHT_CSS, if (narrow) AD_NARROW_CSS))))
}

# A self-contained HTML page: every script and style is written into the file, so it opens offline and needs no pandoc.
autodash_save_html <- function(w, file, title = "Auto dashboard") {
  page <- htmltools::tagList(htmltools::tags$head(htmltools::tags$meta(charset = "utf-8"), htmltools::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"), htmltools::tags$title(title)),
                             htmltools::tags$body(htmltools::as.tags(w, standalone = TRUE)))
  tmp <- tempfile("ad"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  f <- file.path(tmp, "page.html"); htmltools::save_html(page, f, libdir = "lib")
  h <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  rd <- function(p) paste(readLines(file.path(tmp, p), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  js <- gregexpr("<script src=\"(lib/[^\"]+)\"></script>", h); for (m in rev(regmatches(h, js)[[1]])) { p <- sub("^<script src=\"([^\"]+)\"></script>$", "\\1", m); body <- gsub("</script", "<\\\\/script", rd(p)); h <- sub(m, paste0("<script>", body, "</script>"), h, fixed = TRUE) }
  cs <- gregexpr("<link[^>]*href=\"(lib/[^\"]+)\"[^>]*>", h); for (m in rev(regmatches(h, cs)[[1]])) { p <- sub("^.*href=\"([^\"]+)\".*$", "\\1", m); h <- sub(m, paste0("<style>", rd(p), "</style>"), h, fixed = TRUE) }
  writeLines(h, file, useBytes = TRUE); invisible(file)
}
