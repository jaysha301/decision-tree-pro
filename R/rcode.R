# Decision Tree Pro v1.3: the R Code tab.
# Every action in the app is recorded as a step; rcode_build() turns the steps into one standalone,
# commented R script. The script carries the app's own engine functions (copied verbatim), so running
# it on the same file reproduces the same tree, node counts and statistics. CRAN packages only.

# ---------- column-role helpers (used by the app and by the generated script) ----------
# Each returns the new spec with attr(, "msg") set when the change was refused.
spec_set_type <- function(spec, col, value, y_var = NULL) {
  i <- match(col, spec$column); if (is.na(i)) return(structure(spec, msg = paste("Unknown column", col)))
  if (identical(spec$column[i], y_var) && value == "Excluded") return(structure(spec, msg = "Y cannot be excluded. Choose another Y first."))
  if (grepl("constant", spec$flags[i]) && value != "Excluded") return(structure(spec, msg = "A constant column cannot be used."))
  spec$assigned[i] <- value
  if (value == "Excluded" && spec$role[i] == "X") spec$role[i] <- "Ignore"
  spec
}
spec_set_role <- function(spec, col, value, y_var = NULL) {
  i <- match(col, spec$column); if (is.na(i)) return(structure(spec, msg = paste("Unknown column", col)))
  if (identical(spec$column[i], y_var)) return(structure(spec, msg = "Y keeps its role. Choose another Y first."))
  if (value == "X" && spec$assigned[i] == "Excluded") return(structure(spec, msg = "Set a modeling type before using this column as X."))
  spec$role[i] <- value
  spec
}
spec_set_y <- function(spec, y_var) {
  was <- spec$role == "Y"
  spec$role[was] <- ifelse(spec$assigned[was] == "Excluded" | grepl("ID", spec$flags[was]), "Ignore", "X")
  spec$role[spec$column == y_var] <- "Y"
  spec
}
# A sample's preset types: as when the sample is loaded (an Ignored column that is not an ID or constant becomes X).
spec_preset_types <- function(spec, types) {
  for (nm in names(types)) if (nm %in% spec$column) {
    i <- which(spec$column == nm); spec$assigned[i] <- types[[nm]]
    if (spec$role[i] == "Ignore" && !grepl("ID|constant", spec$flags[i])) spec$role[i] <- "X"
  }
  spec
}
# Bulk edit: the same Role or Assigned type for many columns. Rows that cannot take it are skipped and counted.
spec_bulk <- function(spec, cols, field = c("role", "type"), value, y_var = NULL) {
  field <- match.arg(field); changed <- character(0); skipped <- character(0)
  for (cl in cols) {
    if (identical(cl, y_var)) { skipped <- c(skipped, cl); next }   # Y is changed on its own row, never in bulk
    s2 <- if (field == "type") spec_set_type(spec, cl, value, y_var) else spec_set_role(spec, cl, value, y_var)
    if (!is.null(attr(s2, "msg"))) { skipped <- c(skipped, cl); next }
    i <- match(cl, spec$column)
    if (!identical(s2$assigned[i], spec$assigned[i]) || !identical(s2$role[i], spec$role[i])) changed <- c(changed, cl)
    spec <- s2
  }
  attr(spec, "msg") <- NULL
  structure(spec, changed = changed, skipped = skipped)
}
# Stops if the column types and roles differ from the app's (a safety check in the generated script).
spec_check <- function(spec, assigned, role) {
  a <- stats::setNames(spec$assigned, spec$column)[names(assigned)]; r <- stats::setNames(spec$role, spec$column)[names(role)]
  bad <- unique(c(names(assigned)[a != assigned], names(role)[r != role]))
  if (length(bad)) stop("Column types or roles differ from the app for: ", paste(bad, collapse = ", "))
  invisible(TRUE)
}

# ---------- tree helpers (explicit rules) ----------
# Split a node on one variable. how = "best": the variable's best split (as the node menu or Split Best does),
# checked against the explicit rule given; how = "custom": exactly the rule given (cut point or left levels).
dtp_split <- function(tree, ctx, node, var, cut = NULL, left = NULL, how = c("best", "custom"), groups = NULL, cuts = NULL) {
  how <- match.arg(how); node <- as.character(node); rows <- tree$nodes[[node]]$rows
  if (is.null(rows)) stop("Node ", node, " does not exist.")
  if (how == "custom" && (!is.null(groups) || !is.null(cuts))) sp <- specific_multi(ctx, rows, var, groups = groups, cuts = cuts)
  else if (how == "custom") sp <- specific_split(ctx, rows, var, cut = cut, left_levels = left)
  else {
    sp <- best_split_var(ctx, rows, var); if (is.null(sp)) stop("No eligible split on ", var, " at node ", node, ".")
    same <- if (identical(sp$kind, "multi")) (if (!is.null(cuts)) isTRUE(all.equal(sp$cuts, cuts)) else identical(unname(lapply(sp$groups, sort)), unname(lapply(groups, sort))))
            else if (!is.null(cut) && identical(sp$kind, "cut")) isTRUE(all.equal(sp$cut, cut)) else setequal(sp$left_levels, left)
    if (!same) stop("The best split on ", var, " at node ", node, " is not the recorded rule.")
  }
  sp$user <- TRUE
  apply_split(tree, ctx, node, sp)
}
# Check that a node is split by the expected rule (after an automatic Split or Go).
dtp_expect_split <- function(tree, node, var, cut = NULL, left = NULL, groups = NULL, cuts = NULL) {
  sp <- tree$nodes[[as.character(node)]]$split
  ok <- !is.null(sp) && identical(sp$var, var) && (if (identical(sp$kind, "multi")) TRUE else if (!is.null(cut)) isTRUE(all.equal(sp$cut, cut)) else setequal(sp$left_levels, left))
  if (!ok) stop("Node ", node, " is not split as the app recorded (", var, ").")
  invisible(TRUE)
}
dtp_lock <- function(tree, node, locked = TRUE) { tree$nodes[[as.character(node)]]$locked <- locked; tree }
dtp_event_idx <- function(ctx, event_level) {
  if (ctx$tree_type == "classification" && ctx$K == 2) { i <- match(event_level, ctx$ylev); if (is.na(i)) 2L else i } else NULL
}
dtp_sets <- function(part) list(Training = which(part == "Training"), Validation = which(part == "Validation"), Test = which(part == "Test"))
# One row per node: the rule, n and the main statistics (the app shows the same in each node box).
dtp_tree_table <- function(tree, ctx) {
  ids <- names(tree$nodes); ids <- ids[order(as.numeric(ids))]
  do.call(rbind, lapply(ids, function(id) {
    nd <- tree$nodes[[id]]; s <- nd$summary; sp <- nd$split
    r <- data.frame(Node = id, Leaf = is.null(sp), Rule = node_path(tree, id), n = s$n,
                    Split = if (is.null(sp)) "" else sp$var, LogWorth = if (is.null(sp)) NA_real_ else round(sp$logworth, 6), stringsAsFactors = FALSE)
    if (ctx$tree_type == "regression") { r$Mean <- s$mean; r$SD <- s$sd } else for (k in seq_len(ctx$K)) r[[paste0("Count[", ctx$ylev[k], "]")]] <- s$counts[k]
    r
  }))
}

# ---------- scoring (used by the app and by the generated script) ----------
score_rows <- function(tree, ctx, df, map = list(), event_idx = NULL, threshold = 0.5, include_probs = TRUE) {
  v <- tree_split_vars(tree); miss <- setdiff(v, names(df)); src <- df
  for (m in miss) { to <- map[[m]]; src[[m]] <- if (!is.null(to) && nzchar(to)) df[[to]] else NA }
  Xnew <- list(); unseen_ord <- rep(FALSE, nrow(src))
  for (x in ctx$x_vars) {
    col <- if (x %in% names(src)) src[[x]] else rep(NA, nrow(src)); t <- ctx$xtypes[[x]]
    if (t == "Continuous") Xnew[[x]] <- suppressWarnings(as.numeric(col))
    else if (t == "Ordinal") { ch <- ifelse(is.na(col), NA, as.character(col)); code <- match(ch, ctx$levels[[x]]); if (x %in% v) unseen_ord <- unseen_ord | (!is.na(ch) & is.na(code)); Xnew[[x]] <- code }
    else Xnew[[x]] <- ifelse(is.na(col), NA, as.character(col))
  }
  pr <- predict_tree(tree, ctx, Xnew = Xnew); out <- df
  out$Leaf_ID <- pr$leaf
  out$Leaf_rule <- vapply(pr$leaf, function(i) node_path(tree, i), "")
  if (ctx$tree_type == "regression") {
    out$Predicted <- pr$pred
    out$Leaf_n <- vapply(pr$leaf, function(i) tree$nodes[[i]]$summary$n, numeric(1))
    out$Leaf_SD <- vapply(pr$leaf, function(i) tree$nodes[[i]]$summary$sd, numeric(1))
  } else {
    out$Predicted <- ctx$ylev[predict_class(pr$probs, ctx, event_idx, threshold)]
    if (isTRUE(include_probs)) for (k in seq_len(ctx$K)) out[[paste0("Prob[", ctx$ylev[k], "]")]] <- pr$probs[, k]
  }
  out$Unseen_level <- pr$unseen | unseen_ord
  out$Missing_X <- pr$missing
  met <- NULL
  if (ctx$y_name %in% names(df)) {
    yv <- df[[ctx$y_name]]; ok <- !is.na(yv); c2 <- ctx; c2$X <- lapply(Xnew, function(x) x[ok])
    if (ctx$tree_type == "regression") c2$y <- suppressWarnings(as.numeric(yv[ok])) else c2$y <- match(as.character(yv[ok]), ctx$ylev)
    if (!anyNA(c2$y) && sum(ok) > 0) met <- set_metrics(tree, c2, seq_len(sum(ok)), event_idx, threshold)
  }
  list(out = out, met = met)
}

# ---------- the comparison record (the reproduction test compares the app's and the script's) ----------
dtp_summary <- function(tree, ctx, sets, event_idx = NULL, threshold = 0.5, tv = NULL, hier = NULL, score = NULL) {
  shown <- sets[vapply(sets, length, integer(1)) > 0]
  list(tree = dtp_tree_table(tree, ctx), metrics = metrics_table(tree, ctx, shown, event_idx, threshold),
       tv = if (!is.null(tv) && !inherits(tv, "tv_err")) list(fit = tv$fit, weights = tv$weights[, c("Variable", "pct")]) else NULL,
       hier = if (!is.null(hier) && !inherits(hier, "hier_err")) hier$steps else NULL,
       score = if (!is.null(score)) list(n = nrow(score$out), predicted = score$out$Predicted) else NULL)
}

# ---------- script assembly ----------
rc_lit <- function(x) paste(deparse(x, width.cutoff = 500L, control = c("keepNA", "keepInteger", "niceNames", "digits17")), collapse = " ")
rc_num <- function(x) if (is.null(x)) "NULL" else sprintf("%.17g", x)
# Explicit rule of a split as R arguments and as plain words.
rc_rule_args <- function(sp) if (identical(sp$kind, "multi")) { if (!is.null(sp$cuts) && is.null(sp$groups)) paste0("cuts = ", rc_lit(sp$cuts)) else paste0("groups = ", rc_lit(sp$groups)) } else if (identical(sp$kind, "cut") && sp$xtype == "Continuous") paste0("cut = ", rc_num(sp$cut)) else
  if (identical(sp$kind, "cut")) paste0("cut = ", rc_num(sp$cut), ", left = ", rc_lit(sp$left_levels)) else paste0("left = ", rc_lit(sp$left_levels))
rc_rule_words <- function(sp) { if (identical(sp$kind, "multi")) return(paste(paste0("branch ", seq_len(split_k(sp)), ": ", all_child_rules(sp)), collapse = "; ")); r <- split_rules(sp); paste0("left: ", r$left, "; right: ", r$right) }
rc_settings_line <- function(s) {
  extra <- s[setdiff(names(s), c("criterion", "min_size", "max_depth", "min_logworth"))]
  a <- s$algorithm %||% "partition"
  ref <- switch(a, cart = "rpart::rpart(Y ~ ., data, method = \"class\" or \"anova\", control = rpart.control(cp = cp, minbucket = min_size))",
    ctree = "partykit::ctree(Y ~ ., data, control = ctree_control(alpha = alpha, minbucket = min_size))",
    chaid = "the chaid() function of the CHAID package (the CHAID package is not on CRAN, so this script uses the in-app CHAID below)",
    c50 = "C50::C5.0(Y ~ ., data, control = C5.0Control(minCases = min_size))", NULL)
  hdr <- if (a == "partition") "" else paste0("# Tree algorithm: ", algo_label(a), if (!is.null(ref)) paste0("\n# Reference package call: ", ref), "\n# The script grows it with the in-app search below, which is validated against the package.\n")
  paste0(hdr, "ctx <- make_ctx(prep, list(criterion = ", rc_lit(s$criterion), ", min_size = ", rc_lit(s$min_size), ", max_depth = ", rc_lit(s$max_depth), ", min_logworth = ", rc_lit(s$min_logworth),
         if (length(extra)) paste0(", ", paste(names(extra), vapply(extra, function(z) if (is.numeric(z) && !is.integer(z)) as.character(signif(z, 12)) else rc_lit(z), ""), sep = " = ", collapse = ", ")), "))")
}

RC_ENTRY <- c("read_data_file", "clean_columns", "detect_column_types", "prepare_model_data", "default_event", "spec_set_type", "spec_set_role", "spec_set_y",
  "spec_preset_types", "spec_bulk", "spec_check", "spec_restore", "make_partition", "partition_from_column", "make_ctx", "new_tree", "split_best_leaf", "apply_split", "prune_below",
  "tree_go", "dtp_split", "dtp_expect_split", "dtp_lock", "dtp_event_idx", "dtp_sets", "dtp_tree_table", "metrics_table", "leaf_report", "column_contributions",
  "fit_tree_vars_model", "score_rows", "hier_fit", "hier_steps_display", "eda_cor", "eda_filter", "explore_prepare", "explore_draw", "explore_title", "explore_note", "explore_opts", "explore_missing", "run_indirect_effects", "prep_indirect_data", "om_rules", "om_sort", "om_note", "om_table", "om_anatomy", "om_upset", "om_has_upset", "om_sirus", "om_sirus_table", "om_sirus_note", "om_compare", "om_compare_table", "om_compare_note", "om_errors", "om_err_title", "om_err_note", "om_err_table", "om_exception_plot", "om_error_groups", "om_error_groups_title", "om_explain", "om_dalex_plot", "om_shap_plot", "fit_predictive_model", "pm_shap", "eval_predictive_model", "build_predictive_leaderboard", "score_predictive_new_data", "pm_best_threshold", "print.dtp_pm", "print.dtp_pm_eval", "fit_causal_forest", "print.dtp_cf", "wi_typical_baseline", "wi_row_baseline", "wi_simulate", "print.dtp_whatif", "ai_run_sql", "print.dtp_ai_query", "autodash_missing", "autodash_prepare", "autodash_build", "autodash_save_html", "missing_summary", "cramers_table", "dtp_summary", "n_splits")
RC_SKIP <- c("app_server", "app_ui", "hier_eda_server", "indirect_server", "causal_forest_server", "what_if_server", "ai_studio_server", "ai_summary_server", "rcode_build", "rcode_engine")

# The engine: every app function the script needs (found by walking the calls), copied verbatim.
rcode_engine <- local({
  cache <- NULL
  function(env = environment(rcode_build)) {
    if (!is.null(cache)) return(cache)
    seen <- character(0); queue <- RC_ENTRY
    while (length(queue)) {
      n <- queue[1]; queue <- queue[-1]
      if (n %in% seen || n %in% RC_SKIP || !exists(n, envir = env, inherits = FALSE)) next
      obj <- get(n, envir = env, inherits = FALSE)
      if (!is.function(obj) && !grepl("^[A-Z][A-Z0-9_]*$", n)) next
      seen <- c(seen, n)
      if (is.function(obj)) queue <- c(queue, setdiff(codetools::findGlobals(obj, merge = TRUE), seen))
    }
    nm_out <- function(n) if (make.names(n) == n) n else paste0("`", n, "`")
    consts <- seen[!vapply(seen, function(n) is.function(get(n, envir = env)), logical(1))]
    funs <- sort(setdiff(seen, consts))
    body <- c(vapply(consts, function(n) paste0(nm_out(n), " <- ", paste(deparse(get(n, envir = env), control = c("keepNA", "keepInteger", "niceNames", "digits17")), collapse = "\n")), ""),
              vapply(funs, function(n) paste0(nm_out(n), " <- ", paste(deparse(get(n, envir = env), control = c("keepNA", "keepInteger", "niceNames", "useSource")), collapse = "\n")), ""))
    txt <- paste(body, collapse = "\n\n")
    pk <- sort(unique(sub("::$", "", regmatches(txt, gregexpr("\\b[A-Za-z][A-Za-z0-9.]*::", txt))[[1]])))
    pk <- setdiff(pk, c("base", "methods", "codetools"))
    cache <<- list(text = txt, packages = pk, magrittr = grepl("%>%", txt, fixed = TRUE), n = length(funs))
    cache
  }
})

rc_pkg_line <- function(p) { v <- tryCatch(as.character(utils::packageVersion(p)), error = function(e) "?"); sprintf("%s %s", p, v) }
rc_stamp <- function() {
  ts <- format(Sys.time(), "%Y-%m-%d %H:%M %Z")
  if (!grepl("[[:alpha:]+-]", sub("^.* ", "", ts))) ts <- format(Sys.time(), "%Y-%m-%d %H:%M %z")
  ts
}

# st: the session state collected by the server (see rcode_state in server.R).
rcode_build <- function(st, engine = TRUE) {
  L <- character(0); add <- function(...) L <<- c(L, ...)
  step_no <- 0L; step <- function(title) { step_no <<- step_no + 1L; add("", strrep("#", 78), sprintf("# Step %d. %s", step_no, title), strrep("#", 78)) }
  eng <- rcode_engine()
  # v2.0 (AT40): the append-only run log. Without st$runlog (older callers) every section below keeps its one-slot form.
  ents_of <- function(k) Filter(function(e) identical(e$kind, k), st$runlog %||% list())
  use_log <- function(k) length(ents_of(k)) > 0L
  entry_lines <- function(e, i) { nm <- sprintf("%s_%d", RL_PREFIX[[e$kind]], i)
    c(sprintf("# App run order #%s%s. Its result is kept as %s; later runs never replace it.", e$seq, if (nzchar(e$at %||% "")) paste0(", ", e$at) else "", nm),
      gsub("<<N>>", i, e$code, fixed = TRUE), if (!is.null(e$result)) sprintf("%s <- %s", nm, e$result)) }
  emit_steps <- function(k) { es <- ents_of(k); for (i in seq_along(es)) { e <- es[[i]]; step(sprintf("%s #%d (%s)", e$title, i, e$label)); add(entry_lines(e, i)) } }
  emit_eda <- function() { es <- ents_of("eda"); for (i in seq_along(es)) add("", sprintf("# --- Explore view #%d: %s ---", i, es[[i]]$label), entry_lines(es[[i]], i)) }
  base_pk <- c("stats", "utils", "graphics", "grDevices", "grid")
  cran <- setdiff(c(eng$packages, if (eng$magrittr) "magrittr"), c(base_pk, EXPLORE_PKGS, AD_PKGS, "htmltools", "htmlwidgets", "readxl", "xgboost", "grf", "DBI", "RSQLite", "ellmer", "shinychat", "querychat"))   # readxl only reads Excel uploads (checked in read_data_file); xgboost only fits XGBoost models (checked in fit_predictive_model); the Explore view packages are optional: checked where they are used
  add("# =============================================================================",
      sprintf("# Decision Tree Pro v%s: reproducible R script of this session", APP_VERSION),
      sprintf("# Generated %s. Every action you took in the app, in order (undone steps left out).", rc_stamp()),
      sprintf("# R >= 4.0 (written on R %s). Packages: %s.", paste(R.version$major, R.version$minor, sep = "."), paste(vapply(c(cran, base_pk), rc_pkg_line, ""), collapse = ", ")),
      if (length(cran)) paste0("# Install once: install.packages(c(", paste(sprintf('"%s"', cran), collapse = ", "), "))"),
      "# Run: put the data file next to this script (or set DTP_DATA_FILE) and run  Rscript decision_tree_pro_session.R",
      "# Running it on the same file gives the same tree, node counts and statistics as the app.",
      "# =============================================================================")
  if (eng$magrittr) add("suppressPackageStartupMessages(library(magrittr))")
  if (length(cran)) add(sprintf("for (p in %s) if (!requireNamespace(p, quietly = TRUE)) stop(\"Please install the package \", p)", rc_lit(cran)))
  add("DTP_RESULT_FILE <- Sys.getenv(\"DTP_RESULT_FILE\")   # optional: where to save the comparison record (.rds)")
  if (engine) {
    add("", strrep("#", 78), "# Engine: the app's own functions, copied verbatim so every number matches the app.",
        sprintf("# (%d functions; the steps below start after this block.)", eng$n), strrep("#", 78), eng$text)
  }
  # ---- data ----
  step("Load the data")
  if (identical(st$src$kind, "sample")) {
    add(sprintf("# Sample dataset: %s", st$src$label),
        sprintf("DATA_FILE <- Sys.getenv(\"DTP_DATA_FILE\", %s)", rc_lit(st$src$file)),
        sprintf("if (!file.exists(DATA_FILE)) utils::download.file(%s, DATA_FILE, mode = \"wb\")", rc_lit(paste0(SAMPLE_BASE_URL, st$src$file))))
  } else add(sprintf("# Your uploaded file: %s", st$src$file), sprintf("DATA_FILE <- Sys.getenv(\"DTP_DATA_FILE\", %s)", rc_lit(st$src$file)))
  add("df <- clean_columns(read_data_file(DATA_FILE))", "spec <- detect_column_types(df)   # detected modeling types and default roles",
      "levels_map <- list()                # ordinal level orders you set")
  if (length(st$src$types)) add("# The sample's preset modeling types", sprintf("spec <- spec_preset_types(spec, %s)", rc_lit(st$src$types)))
  if (length(st$src$levels)) add("# The sample's preset ordinal orders", sprintf("levels_map <- %s", rc_lit(st$src$levels)))
  step("Column types, roles, bulk edits and ordinal orders (in the order you made them)")
  if (!length(st$dlog)) add("# (no changes)")
  for (e in st$dlog) add(paste("#", e$title), e$code)
  add("# Check: the types and roles now match the app",
      sprintf("spec_check(spec, assigned = %s,", rc_lit(st$final$assigned)), sprintf("  role = %s)", rc_lit(st$final$role)))
  step("Outcome (Y) and modeling frame")
  add(sprintf("y_var <- %s", rc_lit(st$y_var)), sprintf("spec <- spec_set_y(spec, y_var)"),
      sprintf("prep <- prepare_model_data(df, spec, y_var, levels_map, lump = %s)", rc_lit(isTRUE(st$lump))),
      sprintf("event_level <- %s   # the event level (classification)", rc_lit(st$event_level)),
      "cat(sprintf(\"Y = %s: %s tree on %d rows\\n\", prep$y, prep$tree_type, nrow(prep$data)))")
  # ---- EDA ----
  if (!is.null(st$eda)) {
    ed <- st$eda
    step("Explore data (full data): correlations, distribution, pairwise view, missing values")
    add("eda_data <- prep$data")
    if (nzchar(ed$filter_var %||% "")) {
      if (!is.null(ed$range)) add(sprintf("eda_data <- eda_filter(eda_data, %s, range = %s)", rc_lit(ed$filter_var), rc_lit(ed$range)))
      else add(sprintf("eda_data <- eda_filter(eda_data, %s, levels = %s)", rc_lit(ed$filter_var), rc_lit(ed$levels)))
    }
    add(sprintf("eda_vars <- intersect(%s, names(eda_data))", rc_lit(ed$vars)),
        sprintf("cr <- eda_cor(eda_data, eda_vars, %s, %s)", rc_lit(ed$cor_method), rc_lit(ed$cor_order)),
        "if (!is.null(cr)) print(round(cr$r, 3))",
        "print(missing_summary(eda_data, eda_vars))", "ct <- cramers_table(eda_data, eda_vars); if (!is.null(ct)) print(ct)",
        "grDevices::pdf(\"decision_tree_pro_eda.pdf\", width = 9, height = 7)   # the EDA plots",
        "if (!is.null(cr)) { k <- ncol(cr$r); graphics::image(seq_len(k), seq_len(k), cr$r[, k:1], zlim = c(-1, 1), col = grDevices::colorRampPalette(c(\"#7A8088\", \"#FFFFFF\", \"#1F3A5F\"))(41), axes = FALSE, xlab = \"\", ylab = \"\", main = paste(\"Correlation heatmap:\", cr$method))",
        "  graphics::axis(1, seq_len(k), colnames(cr$r), las = 2, cex.axis = 0.7); graphics::axis(2, seq_len(k), rev(colnames(cr$r)), las = 1, cex.axis = 0.7) }",
        sprintf("dv <- %s; x <- eda_data[[dv]]", rc_lit(ed$dist_var)),
        sprintf("if (is.numeric(x)) { if (%s && length(unique(stats::na.omit(x))) > 1) plot(stats::density(x, na.rm = TRUE), main = dv, col = \"#1F3A5F\") else graphics::hist(x, main = dv, col = \"#1F3A5F\", border = \"white\") } else graphics::barplot(sort(table(x), decreasing = TRUE), main = dv, col = \"#1F3A5F\", las = 2)", rc_lit(identical(ed$dist_type, "density"))),
        sprintf("px <- %s; py <- %s", rc_lit(ed$pair_x), rc_lit(ed$pair_y)),
        "if (!identical(px, py)) { pd <- eda_data[stats::complete.cases(eda_data[, c(px, py)]), c(px, py)]; a <- pd[[px]]; b <- pd[[py]]",
        "  if (is.numeric(a) && is.numeric(b)) { plot(a, b, xlab = px, ylab = py, col = \"#7A808880\", pch = 16); graphics::abline(stats::lm(b ~ a), col = \"#1F3A5F\", lwd = 2) }",
        "  else if (is.numeric(b)) graphics::boxplot(b ~ factor(a), xlab = px, ylab = py, col = \"#D0D4D9\") else if (is.numeric(a)) graphics::boxplot(a ~ factor(b), xlab = py, ylab = px, col = \"#D0D4D9\")",
        "  else graphics::mosaicplot(table(a, b), main = paste(px, \"by\", py), color = c(\"#1F3A5F\", \"#9AA0A6\", \"#D0D4D9\")) }",
        "invisible(grDevices::dev.off())")
    if (use_log("eda")) emit_eda() else for (k in names(ed$plots)) add(rc_eda_view_lines(k, ed$plots[[k]]))
  }
  if (is.null(st$eda) && use_log("eda")) { step("Explore data (full data): views you ran"); add("eda_data <- prep$data", "eda_vars <- prep$x_vars"); emit_eda() }
  # ---- partition ----
  step("Partition (Training / Validation / Test)")
  pt <- st$part
  if (pt$mode == "off") add("part <- factor(rep(\"Training\", nrow(prep$data)), levels = SET_NAMES)   # no partition: in-sample only")
  else if (pt$mode == "column") add(sprintf("part <- partition_from_column(df[[%s]][prep$kept])   # your validation column (0/1/2)", rc_lit(pt$col)))
  else add(sprintf("# Random split: Test %s%%, Validation %s%%, stratified = %s, seed = %s", pt$test, pt$valid, pt$strat, pt$seed),
           sprintf("part <- make_partition(prep$data[[prep$y]], prep$tree_type, train = 1 - %s / 100 - %s / 100, valid = %s / 100, test = %s / 100, seed = %s, stratify = %s)",
                   rc_lit(pt$test), rc_lit(pt$valid), rc_lit(pt$valid), rc_lit(pt$test), rc_lit(pt$seed), rc_lit(isTRUE(pt$strat))))
  add("sets <- dtp_sets(part)", "print(vapply(sets, length, integer(1)))   # n per set")
  # ---- tree ----
  step("Tree: settings, Split, Go, manual and custom splits, prunes and locks")
  # Every algorithm's steps in the order they were taken; switching algorithms saves the tree (tree_<algorithm>_<n>) and later restores it.
  tree_ents <- st$tlog_all %||% st$tlog
  algo_of <- function(s) s$algorithm %||% "partition"
  s0 <- if (length(tree_ents)) tree_ents[[1]]$settings else st$settings0
  add(rc_settings_line(s0), "tree <- new_tree(ctx, sets$Training)")
  cur <- s0; act <- algo_of(s0); seg_n <- list(); snap <- list(); seg_has <- FALSE
  close_seg <- function() if (seg_has) { j <- (seg_n[[act]] %||% 0L) + 1L; seg_n[[act]] <<- j; nm <- sprintf("tree_%s_%d", act, j)
    add(sprintf("%s <- tree   # saved: the %s tree after this stretch of work", nm, algo_label(act))); snap[[act]] <<- nm; seg_has <<- FALSE }
  switch_to <- function(s) { close_seg(); a <- algo_of(s)
    add("", sprintf("# --- Switched to %s ---", algo_label(a)), rc_settings_line(s),
        if (!is.null(snap[[a]])) sprintf("tree <- %s   # back to the %s tree saved earlier", snap[[a]], algo_label(a)) else "tree <- new_tree(ctx, sets$Training)")
    act <<- a; cur <<- s }
  for (e in tree_ents) {
    if (!identical(algo_of(e$settings), act)) switch_to(e$settings)
    else if (!identical(e$settings, cur)) { add("# Tree settings changed", rc_settings_line(e$settings)); cur <- e$settings }
    add(paste("#", e$title), e$code); seg_has <- TRUE
  }
  if (!identical(algo_of(st$settings), act)) switch_to(st$settings) else close_seg()
  if (!identical(st$settings, cur)) add("# Current tree settings", rc_settings_line(st$settings))
  add("tree_nodes <- dtp_tree_table(tree, ctx)", "print(tree_nodes, row.names = FALSE)")
  # ---- report ----
  step("Model report (every set; in-sample next to held-out)")
  add("event_idx <- dtp_event_idx(ctx, event_level)", sprintf("threshold <- %s", rc_lit(st$threshold)),
      "shown_sets <- sets[vapply(sets, length, integer(1)) > 0]",
      "print(metrics_table(tree, ctx, shown_sets, event_idx, threshold))",
      "print(leaf_report(tree, ctx))", "print(column_contributions(tree, ctx))")
  # ---- model ----
  if (use_log("model")) { emit_steps("model"); add(if (!is.null(st$tv_vars)) sprintf("tv <- model_%d   # the model fitted last", length(ents_of("model"))) else "tv <- NULL   # no tree-variables model is current") }
  else if (!is.null(st$tv_vars)) { step("Tree-variables model (relative weights)"); add(rc_tv_lines(st$tv_vars)) }
  else add("", "tv <- NULL   # the Tree-variables model tab was not used")
  # ---- scoring ----
  if (use_log("score")) { add("# Scored with the final tree built above."); emit_steps("score"); add(if (!is.null(st$score)) sprintf("scored <- score_%d   # the file scored last", length(ents_of("score"))) else "scored <- NULL") }
  else if (!is.null(st$score)) { step("Score a new file"); add(rc_score_lines(st$score)) }
  else add("scored <- NULL")
  # ---- hierarchical ----
  if (use_log("hier")) { emit_steps("hier"); add(if (!is.null(st$hier_blocks)) sprintf("hier <- hier_%d   # the fit shown last", length(ents_of("hier"))) else "hier <- NULL   # the latest fit failed or was cleared") }
  else if (!is.null(st$hier_blocks)) { step("Hierarchical regression (full data)"); add(rc_hier_lines(st$hier_blocks)) }
  else add("hier <- NULL   # the Hierarchical regression tab was not fitted")
  # ---- Indirect effects (mediation and path analysis) ----
  if (use_log("indirect")) emit_steps("indirect")
  else if (!is.null(st$indirect)) { step("Indirect effects: mediation and path analysis (full data)"); add(st$indirect) }
  # ---- Predictive Modeling Studio (AT42): every fit and scoring run in the order run, numbered per family ----
  pe <- Filter(function(e) e$kind %in% RL_PRED_KINDS, st$runlog %||% list())
  if (length(pe)) {
    add("", "# Predictive Modeling Studio: models are fitted on sets$Training and checked on Validation and Test (same partition as the tree).")
    cnt <- list()
    for (e in pe) { i <- (cnt[[e$kind]] %||% 0L) + 1L; cnt[[e$kind]] <- i; step(sprintf("%s #%d (%s)", e$title, i, e$label)); add(entry_lines(e, i)) }
  }
  if (use_log("project_load")) emit_steps("project_load")
  # ---- Causal Forest (AT44) ----
  if (use_log("cf")) emit_steps("cf")
  # ---- Other methods (rule mining, SIRUS-style rules) ----
  if (use_log("other")) {   # one Other methods step holding every run in order (each run keeps its own numbered object)
    step("Other methods: groups that stand out (rule mining) and stable rules from a random forest")
    add("# Training rows only. Groups smaller than the minimum group size are never searched; groups under the small-group setting are flagged.")
    es <- ents_of("other"); for (i in seq_along(es)) add("", sprintf("# --- Other methods run #%d: %s ---", i, es[[i]]$label), entry_lines(es[[i]], i))
  }
  else if (!is.null(st$othermethods) || !is.null(st$othermethods_si) || !is.null(st$othermethods_cmp) || !is.null(st$othermethods_er)) {
    step("Other methods: groups that stand out (rule mining) and stable rules from a random forest")
    add("# Training rows only. Groups smaller than the minimum group size are never searched; groups under the small-group setting are flagged.")
    if (!is.null(st$othermethods)) add(rc_om_lines(st$othermethods))
    if (!is.null(st$othermethods_si)) add(rc_si_lines(st$othermethods_si))
    if (!is.null(st$othermethods_cmp)) add(rc_cmp_lines(st$othermethods_cmp))
    if (!is.null(st$othermethods_er)) { add(rc_er_lines(st$othermethods_er)); if (!is.null(st$othermethods_ex)) add(rc_ex_lines()) }
  }
  # ---- Auto dashboard ----
  if (use_log("autodash")) {   # the v1.4 step title, then every dashboard run in order
    step("Auto dashboard (modelStudio): a random forest on a sample of the Training rows, explained for chosen rows")
    es <- ents_of("autodash"); for (i in seq_along(es)) add("", sprintf("# --- Auto dashboard run #%d (%s) ---", i, es[[i]]$label), entry_lines(es[[i]], i))
  }
  else if (!is.null(st$autodash)) { step("Auto dashboard (modelStudio): a random forest on a sample of the Training rows, explained for chosen rows"); add(rc_autodash_lines(st$autodash)) }
  # ---- AI Studio SQL Queries (AT43, key-free) ----
  if (use_log("ai_query")) emit_steps("ai_query")
  # ---- AI Summary (AT46, key-free) ----
  if (use_log("ai_summary")) emit_steps("ai_summary")
  step("Comparison record")
  add("dtp_result <- dtp_summary(tree, ctx, sets, event_idx, threshold, tv, hier, scored)",
      "if (nzchar(DTP_RESULT_FILE)) saveRDS(dtp_result, DTP_RESULT_FILE)",
      "ns <- n_splits(tree); nn <- nrow(tree_nodes)",
      "cat(sprintf(\"Done: %d %s, %d %s.\\n\", ns, if (ns == 1) \"split\" else \"splits\", nn, if (nn == 1) \"node\" else \"nodes\"))")
  unlist(strsplit(L, "\n", fixed = TRUE), use.names = FALSE)
}

# R Markdown version: the same steps, one chunk per step (the engine chunk is hidden).
rcode_rmd <- function(lines) {
  out <- c("---", "title: \"Decision Tree Pro session\"", "output: html_document", "---", "")
  hdr <- grep("^# Step [0-9]+\\. ", lines); eng <- grep("^# Engine: ", lines)
  first <- if (length(eng)) eng[1] - 1L else if (length(hdr)) hdr[1] - 1L else length(lines)
  out <- c(out, "```{r setup, include=FALSE}", lines[seq_len(max(0, first - 1L))], "```", "")
  if (length(eng)) out <- c(out, "```{r engine, include=FALSE}", lines[eng[1]:(hdr[1] - 2L)], "```", "")
  for (k in seq_along(hdr)) {
    to <- if (k < length(hdr)) hdr[k + 1] - 2L else length(lines)
    out <- c(out, paste("##", sub("^# ", "", lines[hdr[k]])), "", sprintf("```{r step%d}", k), lines[(hdr[k] + 2L):to], "```", "")
  }
  out
}

# Undo of a bulk edit: put the listed columns back to their earlier type and role.
spec_restore <- function(spec, assigned, role) {
  for (cl in names(assigned)) spec$assigned[spec$column == cl] <- assigned[[cl]]
  for (cl in names(role)) spec$role[spec$column == cl] <- role[[cl]]
  spec
}

# ============================================================================
# v2.0 (AT40): the app-wide, append-only run log for the R Code tab.
# Every analysis run in every tab is appended in the order it happened and is never replaced by a later run of the
# same tab. Each run gets its own numbered result object (indirect_1, indirect_2, ...), so the exported script
# reproduces every run without overwriting an earlier one. The log is cleared only when a new dataset is loaded
# (runs that depend on the outcome or on the partition are dropped when those change, because the script has one of each).
# ============================================================================
RL_PREFIX <- c(eda = "eda", model = "model", score = "score", hier = "hier", indirect = "indirect", other = "other", autodash = "autodash", pred_rf = "pred_rf", pred_xgb = "pred_xgb", pred_tree = "pred_tree", pred_reg = "pred_reg", pred_score = "pred_score", shap = "shap", project_load = "project_load", whatif = "whatif", cf = "cf", ai_query = "ai_query", ai_summary = "ai_summary")
RL_PRED_KINDS <- c("pred_rf", "pred_xgb", "pred_tree", "pred_reg", "pred_score", "shap", "whatif")   # Predictive Modeling Studio (AT42): one numbered object series per model family
RL_PARTITION_KINDS <- c("model", "score", "other", "autodash", RL_PRED_KINDS)   # depend on the partition
RL_PREP_KINDS <- c("eda", "hier", "model", "score", "other", "autodash", RL_PRED_KINDS)   # depend on the outcome and the modeling frame (Indirect effects uses the full file)

rl_next <- function(rv) shiny::isolate({ s <- (rv$run_seq %||% 0L) + 1L; rv$run_seq <- s; s })

# Appends one run. Skipped only when it is identical to the run just before it in the same tab (a double click).
rl_add <- function(rv, kind, title, label, code, result = NULL, sub = "") {
  shiny::isolate({
    lg <- rv$runlog %||% list(); same <- Filter(function(e) identical(e$kind, kind), lg)
    if (length(same) && identical(same[[length(same)]]$code, code) && identical(same[[length(same)]]$sub, sub)) return(invisible(FALSE))
    rv$runlog <- c(lg, list(list(seq = rl_next(rv), kind = kind, sub = sub, title = title, label = label, code = code, result = result, at = format(Sys.time(), "%H:%M:%S"))))
    invisible(TRUE)
  })
}
# A display-only change of the latest run of one kind (for example re-sorting the rule table): updates it, adds no run.
rl_update_last <- function(rv, kind, sub, code) {
  shiny::isolate({
    lg <- rv$runlog %||% list(); ix <- which(vapply(lg, function(e) identical(e$kind, kind) && identical(e$sub, sub), logical(1)))
    if (length(ix)) { i <- ix[length(ix)]; lg[[i]]$code <- code; rv$runlog <- lg }
    invisible(length(ix) > 0L)
  })
}
rl_drop <- function(rv, kinds) shiny::isolate({ lg <- rv$runlog %||% list(); if (length(lg)) rv$runlog <- Filter(function(e) !(e$kind %in% kinds), lg); invisible(NULL) })
rl_clear <- function(rv) shiny::isolate({ rv$runlog <- list(); rv$run_seq <- 0L; invisible(NULL) })
# All tree steps of every algorithm in the order they were taken (the active algorithm's log is rv$tlog; the others are stored).
rl_tree_steps <- function(rv) {
  others <- rv$algo_states[setdiff(names(rv$algo_states), rv$algo)]
  ents <- c(unlist(lapply(others, function(s) s$tlog), recursive = FALSE, use.names = FALSE), rv$tlog)
  if (!length(ents)) return(list())
  ents[order(vapply(ents, function(e) as.numeric(e$seq %||% 0), 0), method = "radix")]
}

rc_eda_view_lines <- function(k, pl, cap = NULL, file_n = NULL) {
  o <- pl$opts; kd <- EXPLORE_KINDS[[k]]
  c("", sprintf("# Explore view: %s", kd$label),
    sprintf("if (is.null(explore_missing(%s))) {", rc_lit(k)),
    sprintf("  ex <- explore_prepare(eda_data, eda_vars, y = prep$y, method = %s, order = %s, small_n = %s, cap = EXPLORE_CAP, seed = 1L)", rc_lit(pl$method), rc_lit(pl$order), rc_lit(as.integer(pl$small_n))),
    sprintf("  eo <- explore_opts(shape = %s, type = %s, coef = %s, sig = %s, threshold = %s, layout = %s, focus = %s, max_cols = %s)", rc_lit(o$shape), rc_lit(o$type), rc_lit(o$coef), rc_lit(o$sig), rc_lit(o$threshold), rc_lit(o$layout), if (is.null(o$focus)) "NULL" else rc_lit(o$focus), rc_lit(as.integer(o$max_cols))),
    if (!is.null(cap)) sprintf("  %s <- list(view = %s, prepared = ex, options = eo)   # kept: later runs never replace it", cap, rc_lit(k)),
    sprintf("  grDevices::png(%s, width = 1800, height = %d, res = 200)", rc_lit(sprintf(if (is.null(file_n)) "decision_tree_pro_explore_%s.png" else paste0("decision_tree_pro_explore_%s_", file_n, ".png"), k)), as.integer(round(1800 * kd$aspect))),
    sprintf("  explore_draw(%s, ex, eo, title = explore_title(%s, ex, eo), caption = explore_note(%s, ex, eo)[1])", rc_lit(k), rc_lit(k), rc_lit(k)),
    "  invisible(grDevices::dev.off())",
    sprintf("} else message(explore_missing(%s))", rc_lit(k)))
}
rc_tv_lines <- function(vars, contrib = NULL) c(sprintf("tv_vars <- %s", rc_lit(vars)),
  "tv <- fit_tree_vars_model(prep, sets$Training, tv_vars, event = event_level, other_sets = sets[c(\"Validation\", \"Test\")],",
  sprintf("                          contrib_order = %s)", if (is.null(contrib)) "column_contributions(tree, ctx)$Variable" else rc_lit(as.character(contrib))),
  "print(tv$fit); print(tv$weights); print(tv$coef)")
rc_score_lines <- function(sc) c(sprintf("SCORE_FILE <- Sys.getenv(\"DTP_SCORE_FILE\", %s)", rc_lit(sc$file)),
  "score_df <- clean_columns(read_data_file(SCORE_FILE))",
  sprintf("scored <- score_rows(tree, ctx, score_df, map = %s, event_idx = event_idx, threshold = threshold, include_probs = %s)", rc_lit(sc$map), rc_lit(isTRUE(sc$include_probs))),
  "print(utils::head(scored$out)); if (!is.null(scored$met)) print(scored$met)",
  "# utils::write.csv(scored$out, \"scored.csv\", row.names = FALSE)")
rc_hier_lines <- function(blocks) c(sprintf("blocks <- %s", rc_lit(blocks)), "hier <- hier_fit(prep, blocks, event = event_level)",
  "print(hier_steps_display(hier))", "for (v in hier$verdicts) cat(\"-\", v, \"\\n\")")
rc_om_lines <- function(oi) { srt <- oi$sort %||% "lift_high"
  c(sprintf("om <- om_rules(prep$data, prep$y, prep$x_vars, rows = sets$Training, focus = %s, min_n = %s, max_len = %s, small_n = %s)   # uses the nuggets package when installed, else the same search in R",
            if (is.null(oi$focus)) "NULL" else rc_lit(oi$focus), rc_lit(as.integer(oi$min_n)), rc_lit(as.integer(oi$max_len)), rc_lit(as.integer(oi$small_n))),
    sprintf("om <- om_sort(om, by = %s, direction = %s)", rc_lit(sub("_(high|low)$", "", srt)), rc_lit(if (grepl("_low$", srt)) "low" else "high")),
    "print(om_note(om)); print(utils::head(om_table(om), 20))",
    sprintf("om_chart <- om_sort(om, by = %s, direction = %s, small_last = FALSE)   # charts follow the chosen sort, so small groups the user allowed can appear in the top rows", rc_lit(sub("_(high|low)$", "", srt)), rc_lit(if (grepl("_low$", srt)) "low" else "high")),
    sprintf("grDevices::png(\"decision_tree_pro_rule_anatomy.png\", width = 1800, height = 1300, res = 200); print(om_anatomy(om_chart, top = %s)); invisible(grDevices::dev.off())", rc_lit(as.integer(oi$top %||% 8L))),
    "if (om_has_upset()) { grDevices::png(\"decision_tree_pro_rule_overlap.png\", width = 1800, height = 1100, res = 200); print(om_upset(om_chart)); invisible(grDevices::dev.off()) }") }
rc_si_lines <- function(si) c(sprintf("si <- om_sirus(prep$data, prep$y, prep$x_vars, rows = sets$Training, focus = %s, trees = %s, p0 = %s, min_n = %s, small_n = %s, seed = %s)   # SIRUS-style rules (in-app)",
                  if (is.null(si$focus)) "NULL" else rc_lit(si$focus), rc_lit(as.integer(si$trees)), format(si$p0), rc_lit(as.integer(si$min_n)), rc_lit(as.integer(si$small_n)), rc_lit(as.integer(si$seed))),
          "cat(om_sirus_note(si), \"\\n\"); print(om_sirus_table(si))")
rc_cmp_lines <- function(cp) c(sprintf("cmp <- om_compare(prep$data, prep$y, prep$x_vars, rows = sets$Training, focus = %s, folds = 5L, trees = %s, p0 = %s, min_n = %s, seed = %s)   # SIRUS-style rules vs a CART tree, cross-validated",
                  if (is.null(cp$focus)) "NULL" else rc_lit(cp$focus), rc_lit(as.integer(cp$trees)), format(cp$p0), rc_lit(as.integer(cp$min_n)), rc_lit(as.integer(cp$seed))),
          "cat(om_compare_note(cmp), \"\\n\"); print(om_compare_table(cmp))")
rc_er_lines <- function(er) c("# Model error slicing: a cross-validated random forest (ranger); confident / large misses; groups where the misses concentrate.",
          sprintf("er <- om_errors(prep$data, prep$y, prep$x_vars, rows = sets$Training, focus = %s, folds = %s, trees = %s, seed = %s, lo = %s, hi = %s, big = %s)",
                  if (is.null(er$focus)) "NULL" else rc_lit(er$focus), rc_lit(as.integer(er$folds)), rc_lit(as.integer(er$trees)), rc_lit(as.integer(er$seed)), format(er$thr), format(1 - er$thr), format(er$thr)),
          "print(om_err_title(er)); print(om_err_note(er)); print(om_err_table(er, prep$data))",
          "grDevices::png(\"decision_tree_pro_exception_explorer.png\", width = 1800, height = 1000, res = 200); print(om_exception_plot(er)); invisible(grDevices::dev.off())",
          sprintf("erg <- tryCatch(om_error_groups(prep$data, er, min_n = %s, max_len = 2L, small_n = %s), error = function(e) NULL)", rc_lit(as.integer(er$min_n)), rc_lit(as.integer(er$small_n))),
          "if (!is.null(erg)) { print(om_error_groups_title(erg)); print(utils::head(om_table(erg), 20)) }")
rc_ex_lines <- function() c("ex <- om_explain(prep$data, er, trees = attr(er, \"info\")$trees, seed = attr(er, \"info\")$seed)   # DALEX permutation importance; SHAP (kernelshap + shapviz) on a sample",
          "if (!is.null(ex$dalex)) { grDevices::png(\"decision_tree_pro_importance_dalex.png\", width = 1800, height = 1000, res = 200); print(om_dalex_plot(ex)); invisible(grDevices::dev.off()) }",
          "if (!is.null(ex$sv)) { grDevices::png(\"decision_tree_pro_shap_beeswarm.png\", width = 1800, height = 1100, res = 200); print(om_shap_plot(ex)); invisible(grDevices::dev.off()) }")
rc_autodash_lines <- function(ai, cap = NULL, file_n = NULL) c("# Needs the modelStudio, DALEX and ranger packages (CRAN). The forest never sees Validation or Test rows.",
        sprintf("ad_rows <- %s   # Training rows to explain", rc_lit(as.integer(ai$obs_rows))),
        "if (is.null(autodash_missing())) {",
        sprintf("  ad <- autodash_prepare(prep$data, prep$y, prep$x_vars, prep$tree_type, class = %s, fit_rows = sets$Training, obs_rows = ad_rows, cap = %s, seed = %s, trees = %s)", if (is.null(ai$class)) "NULL" else rc_lit(ai$class), rc_lit(as.integer(ai$cap)), rc_lit(as.integer(ai$seed)), rc_lit(as.integer(ai$trees))),
        "  print(autodash_note(ad))",
        if (!is.null(cap)) sprintf("  %s <- ad   # kept: later runs never replace it", cap),
        sprintf("  w <- autodash_build(ad, N = %s, B = %s, max_features = %s)", rc_lit(as.integer(ai$N)), rc_lit(as.integer(ai$B)), rc_lit(as.integer(ai$max_features))),
        sprintf("  autodash_save_html(w, %s)   # one self-contained page; open it in a browser", rc_lit(if (is.null(file_n)) "decision_tree_pro_auto_dashboard.html" else paste0("decision_tree_pro_", file_n, ".html"))),
        "} else message(autodash_missing())")
