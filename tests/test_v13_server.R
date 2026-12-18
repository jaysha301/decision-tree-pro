# v1.3 acceptance checks (Addendum 6), server side: AT26 bulk edits, AT27 R Code (including the
# reproduction test: the generated script is run with Rscript and its tree, node n's and statistics are
# compared with the app's), AT28 inline ordinal order, AT29 theme/glossary basics.
#   Rscript tests/test_v13_server.R
source("tests/at_lib.R"); suppressMessages(library(shiny)); library(magrittr)
load_app_code()
OUT <- Sys.getenv("DTP_TEST_OUT", "test_output"); RDIR <- file.path("test_output", "rcode_repro"); dir.create(RDIR, showWarnings = FALSE, recursive = TRUE); RDIR <- normalizePath(RDIR)
IBM <- normalizePath("data/WA_Fn-UseC_-HR-Employee-Attrition.csv")
base_inputs <- list(lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5, threshold = 0.5, include_probs = TRUE)
set_base <- function(session) do.call(session$setInputs, base_inputs)
row_of <- function(sp, col) sp[sp$column == col, ]
# Runs a generated script with Rscript; returns the comparison record (or the error text).
run_script <- function(lines, tag, data_file, score_file = NULL) {
  f <- file.path(RDIR, paste0(tag, ".R")); writeLines(lines, f); f <- normalizePath(f); res <- file.path(RDIR, paste0(tag, ".rds")); unlink(res)
  wd <- file.path(RDIR, tag); dir.create(wd, showWarnings = FALSE)
  env <- c(paste0("DTP_DATA_FILE=", data_file), paste0("DTP_RESULT_FILE=", normalizePath(res, mustWork = FALSE)), if (!is.null(score_file)) paste0("DTP_SCORE_FILE=", score_file))
  t0 <- Sys.time(); old <- setwd(wd)
  st <- system2("Rscript", shQuote(f), env = env, stdout = "run.log", stderr = "run.log"); setwd(old)
  list(status = st, res = if (file.exists(res)) readRDS(res) else NULL, log = paste(utils::tail(readLines(file.path(wd, "run.log")), 6), collapse = " / "),
       secs = round(as.numeric(Sys.time() - t0, units = "secs")), pdf = file.exists(file.path(wd, "decision_tree_pro_eda.pdf")))
}
same <- function(a, b) isTRUE(all.equal(a, b, tolerance = 1e-10, check.attributes = FALSE))
compare_repro <- function(tag, app, r) {
  ok_run <- identical(as.integer(r$status), 0L) && !is.null(r$res)
  chk("AT27", sprintf("reproduction %s: the downloaded script runs on its own with Rscript (exit 0, %ss)", tag, r$secs), ok_run, r$log)
  if (!ok_run) return(invisible(FALSE))
  a <- app$tree; b <- r$res$tree
  chk("AT27", sprintf("reproduction %s: same splits (node, variable, rule) as the app", tag), identical(a$Node, b$Node) && identical(a$Split, b$Split) && identical(a$Rule, b$Rule),
      paste(a$Node[nzchar(a$Split)], a$Split[nzchar(a$Split)], collapse = "; "))
  chk("AT27", sprintf("reproduction %s: same node n's and node statistics (counts / mean, SD, LogWorth)", tag), same(a, b), sprintf("%d nodes; n = %s", nrow(a), paste(a$n, collapse = ",")))
  chk("AT27", sprintf("reproduction %s: same model-report statistics for every set", tag), same(app$metrics, r$res$metrics),
      paste(names(app$metrics)[-1], collapse = ", "))
  if (!is.null(app$tv)) chk("AT27", sprintf("reproduction %s: same tree-variables model fit and relative weights", tag), same(app$tv, r$res$tv), paste(app$tv$weights$Variable, round(app$tv$weights$pct, 2), collapse = "; "))
  if (!is.null(app$hier)) chk("AT27", sprintf("reproduction %s: same hierarchical regression steps", tag), same(app$hier, r$res$hier), sprintf("%d steps", nrow(app$hier)))
  if (!is.null(app$score)) chk("AT27", sprintf("reproduction %s: same scored predictions", tag), same(app$score, r$res$score), sprintf("%d rows", app$score$n))
  invisible(TRUE)
}

# ================= AT26 bulk edits + AT28 ordinal order + AT27 scenario A (IBM, classification) =================
testServer(app_server, {
  set_base(session); session$setInputs(sample = "ibm", load_sample = 1); session$setInputs(y_var = "Attrition", event_level = "Yes")
  sp0 <- rv$spec
  # ---- AT26 ----
  session$setInputs(bulk_apply = list(field = "type", value = "Nominal", cols = list("JobLevel", "Education", "Attrition", "EmployeeCount"), nonce = 1))
  sp1 <- rv$spec
  chk("AT26", "server: a bulk type change sets the Assigned type for every selected column that can take it", row_of(sp1, "JobLevel")$assigned == "Nominal" && row_of(sp1, "Education")$assigned == "Nominal")
  chk("AT26", "server: Y and a constant column are skipped (Y is changed on its own row; the constant stays Excluded), and only they", row_of(sp1, "Attrition")$assigned == row_of(sp0, "Attrition")$assigned &&
      row_of(sp1, "EmployeeCount")$assigned == "Excluded" && sum(sp1$assigned != sp0$assigned) == 2, paste(sp1$column[sp1$assigned != sp0$assigned], collapse = ","))
  chk("AT26", "server: Undo is available after a bulk change and lists the changed columns", !is.null(rv$bulk_undo) && setequal(rv$bulk_undo$cols, c("JobLevel", "Education")))
  session$setInputs(bulk_undo = 1)
  chk("AT26", "server: Undo restores the last bulk change exactly (types and roles)", identical(rv$spec$assigned, sp0$assigned) && identical(rv$spec$role, sp0$role) && is.null(rv$bulk_undo))
  session$setInputs(bulk_apply = list(field = "role", value = "Ignore", cols = list("DailyRate", "HourlyRate", "MonthlyRate", "Attrition"), nonce = 2))
  sp2 <- rv$spec
  chk("AT26", "server: a bulk role change sets Role for every selected column; Y keeps its role", all(row_of(sp2, "DailyRate")$role == "Ignore", row_of(sp2, "HourlyRate")$role == "Ignore", row_of(sp2, "MonthlyRate")$role == "Ignore") && row_of(sp2, "Attrition")$role == "Y")
  chk("AT26", "server: the bulk-ignored columns leave the model (not among the predictors)", !any(c("DailyRate", "HourlyRate", "MonthlyRate") %in% prep_ok()$x_vars))
  u2 <- rv$bulk_undo
  session$setInputs(bulk_apply = list(field = "role", value = "X", cols = list("EmployeeCount", "Over18"), nonce = 3))
  chk("AT26", "server: setting X on columns without a modeling type is refused (nothing changes; Undo still holds the last real change)", identical(rv$spec$role, sp2$role) && identical(rv$bulk_undo, u2))
  session$setInputs(bulk_apply = list(field = "type", value = "Continuous", cols = list(), nonce = 4))
  chk("AT26", "server: an empty selection changes nothing", identical(rv$spec$role, sp2$role))
  # ---- AT28 ----
  html <- function() as.character(output$spec_table$html)
  chk("AT28", "server: an inline Set order control and a short order preview appear in Ordinal rows only", grepl('class="btn btn-sm ord-open gtip btn-outline-primary" data-col="Education"', html(), fixed = TRUE) &&
      !grepl('data-col="Age" aria-expanded', html(), fixed = TRUE) && grepl("1 &lt; 2 &lt; 3 &lt; \u2026 &lt; 5", html(), fixed = TRUE))
  session$setInputs(order_open = list(col = "Education", nonce = 5))
  chk("AT28", "server: Set order opens a compact editor in that row with drag handles, up/down arrows and Reset", identical(rv$order_open, "Education") && grepl('id="order-editor" data-col="Education"', html(), fixed = TRUE) &&
      grepl("ord-grip", html(), fixed = TRUE) && grepl("lvl-move", html(), fixed = TRUE) && grepl("lvl-reset", html(), fixed = TRUE))
  session$setInputs(lvl_set = list(col = "Education", order = list("5", "4", "3", "2", "1"), nonce = 6))
  chk("AT28", "server: a drag-and-drop order (lvl_set) becomes the column's level order", identical(prep_ok()$levels$Education, c("5", "4", "3", "2", "1")))
  sp_e <- best_split_var(ctx(), rv$tree$nodes[["1"]]$rows, "Education")
  chk("AT28", "server: the order feeds the splits (Education's best split keeps a prefix of the new order on the left)", !is.null(sp_e) && identical(sp_e$left_levels, c("5", "4", "3", "2", "1")[seq_along(sp_e$left_levels)]), paste(sp_e$left_levels, collapse = ","))
  session$setInputs(lvl_move = list(col = "Education", idx = 1, dir = "down", nonce = 7))
  chk("AT28", "server: the up/down arrows still reorder (accessibility)", identical(prep_ok()$levels$Education, c("4", "5", "3", "2", "1")))
  session$setInputs(lvl_set = list(col = "Education", order = list("4", "5", "3", "x"), nonce = 8))
  chk("AT28", "server: an order that is not a permutation of the levels is ignored", identical(prep_ok()$levels$Education, c("4", "5", "3", "2", "1")))
  session$setInputs(lvl_reset = list(col = "Education", nonce = 9))
  chk("AT28", "server: Reset returns to the natural order", identical(prep_ok()$levels$Education, c("1", "2", "3", "4", "5")))
  session$setInputs(lvl_set = list(col = "Education", order = list("2", "1", "3", "4", "5"), nonce = 10))
  session$setInputs(tabs = "model"); session$setInputs(tabs = "tree")
  # ---- tree actions ----
  session$setInputs(spec_edit = list(col = "StockOptionLevel", field = "type", value = "Ordinal", nonce = 11))
  session$setInputs(btn_go = 1)
  session$setInputs(ctx_node = list(id = "2"), menu_split = list(node = "2", var = "JobLevel", nonce = 12))
  session$setInputs(min_size = 10)
  session$setInputs(sel_node = "3"); session$setInputs(btn_split_specific = 1); session$setInputs(ss_var = "MonthlyIncome"); session$setInputs(ss_cut = 3000); session$setInputs(ss_apply = 1)
  session$setInputs(sel_node = "4"); session$setInputs(btn_lock = 1)
  session$setInputs(btn_split = 1)
  n_before <- length(rv$tlog); code_before <- rcode_lines()
  session$setInputs(sel_node = "5"); session$setInputs(btn_split_here = 1)
  chk("AT27", "server: a new tree action adds its step to the script", length(rv$tlog) == n_before + 1 && any(grepl("Split Best at node 5", rcode_lines(), fixed = TRUE)))
  session$setInputs(btn_undo = 1)
  chk("AT27", "server: Undo removes the step from the script; Redo puts it back", length(rv$tlog) == n_before && identical(rcode_lines()[-3], code_before[-3]) &&
      { session$setInputs(btn_redo = 1); length(rv$tlog) == n_before + 1 })
  session$setInputs(btn_undo = 2)
  session$setInputs(btn_go = 2)
  pn <- names(rv$tree$nodes)[vapply(rv$tree$nodes, function(n) !is.null(n$split), logical(1))]; pn <- pn[length(pn)]
  session$setInputs(sel_node = pn); session$setInputs(btn_prune_below = 1)
  session$setInputs(tabs = "model")
  f <- normalizePath("tests/fixtures/ibm_score_200.csv")
  session$setInputs(score_file = data.frame(name = "ibm_score_200.csv", size = file.size(f), type = "text/csv", datapath = f, stringsAsFactors = FALSE)); session$setInputs(btn_score = 1)
  session$setInputs(tabs = "hier"); session$setInputs(hier_block_1 = c("OverTime", "JobLevel"), hier_block_2 = c("Age", "Gender")); session$setInputs(hier_fit = 1)
  session$setInputs(tabs = "eda", eda_vars = c("Attrition", "Age", "MonthlyIncome", "OverTime", "JobRole"), eda_filter_var = "Age", eda_filter_range = c(20, 50), eda_cor_method = "spearman", eda_cor_order = "sorted", eda_dist_var = "Age", eda_dist_type = "hist", eda_pair_x = "OverTime", eda_pair_y = "MonthlyIncome")
  session$setInputs(tabs = "rcode")
  L <- rcode_lines(); txt <- paste(L, collapse = "\n")
  # ---- AT27 script content ----
  chk("AT27", "script header names R and each package with its version, and the install line (CRAN only)", grepl("^# R >= 4.0 \\(written on R [0-9.]+\\)\\. Packages: .*relaimpo [0-9.]+", L[4]) && any(grepl("^# Install once: install.packages\\(", L)), L[4])
  chk("AT27", "script Generated line includes a time zone (or a numeric UTC offset)", grepl("^# Generated [0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2} ([A-Z]{2,5}|[+-][0-9]{2,4})\\.", L[3]), L[3])
  chk("AT27", "script Done line says split/splits and node/nodes, never 'split(s)' or 'node(s)'", any(grepl("Done: %d %s, %d %s", L, fixed = TRUE)) && !any(grepl("split(s)", L, fixed = TRUE)) && !any(grepl("node(s)", L, fixed = TRUE)))
  pd <- utils::getParseData(parse(text = txt, keep.source = TRUE))
  chk("AT27", "script parses and uses no R 4.1+ syntax (no |> or \\(x)), so it runs on R 4.0", !any(pd$token %in% c("PIPE", "PIPEBIND", "'\\\\'")))
  pk <- setdiff(unique(gsub("::.*", "", unlist(regmatches(L, gregexpr("[A-Za-z][A-Za-z0-9.]+::[A-Za-z._]+", L))))), c("base", "stats", "utils", "graphics", "grDevices", "methods", "tools"))
  chk("AT27", "script uses CRAN / recommended packages only (ComplexHeatmap, optional and from Bioconductor, is the one exception), and no Shiny", all(pk %in% c("relaimpo", "nnet", "MASS", "magrittr", "jsonlite", "partykit", "rpart", "C50", "ggplot2", "ggcorrplot", "qgraph", "circlize", "GGally", "ComplexHeatmap", "BiocManager", "grid", "modelStudio", "DALEX", "ranger", "htmltools", "htmlwidgets", "ComplexUpset", "patchwork", "nuggets", "kernelshap", "shapviz", "lavaan", "mediation", "readxl", "xgboost", "grf", "ellmer", "shinychat", "querychat", "DBI", "RSQLite")) && !any(grepl("shiny::", L)) && !any(grepl("htmltools::", L[!grepl("^\\s*(page|tmp|f|h|rd|js|cs) <-|htmltools::tags|htmltools::save_html|htmltools::as.tags|htmltools::tagList|htmltools::HTML|prependContent", L)])), paste(pk, collapse = ","))
  need <- c(load = "df <- clean_columns(read_data_file(DATA_FILE))", type = "spec <- spec_set_type(spec, \"StockOptionLevel\", \"Ordinal\"", bulk = "spec <- spec_bulk(spec, c(\"JobLevel\", \"Education\", \"Attrition\", \"EmployeeCount\"), \"type\", \"Nominal\"",
            undo = "spec <- spec_restore(spec, assigned = list(", role_bulk = "\"role\", \"Ignore\"", order = "levels_map[[\"Education\"]] <- c(\"2\", \"1\", \"3\", \"4\", \"5\")", reset = "levels_map[[\"Education\"]] <- NULL",
            exclusions = "spec_check(spec, assigned = c(", partition = "part <- make_partition(prep$data[[prep$y]], prep$tree_type, train = 1 - 30 / 100 - 0 / 100, valid = 0 / 100, test = 30 / 100, seed = 1, stratify = TRUE)",
            go = "go <- tree_go(ctx, sets$Training, sets$Validation, current = tree, k = 5, seed = 1)", manual = "tree <- dtp_split(tree, ctx, node = \"2\", var = \"JobLevel\", cut = 1.5, left = \"1\", how = \"best\")",
            custom = "tree <- dtp_split(tree, ctx, node = \"3\", var = \"MonthlyIncome\", cut = 3000, how = \"custom\")", lock = "tree <- dtp_lock(tree, \"4\", TRUE)", auto = "tree <- split_best_leaf(tree, ctx)",
            prune = "tree <- prune_below(tree, \"", settings = "min_size = 10", report = "print(metrics_table(tree, ctx, shown_sets, event_idx, threshold))",
            model = "tv <- fit_tree_vars_model(prep, sets$Training, tv_vars", scoring = "scored <- score_rows(tree, ctx, score_df", hier = "blocks <- list(c(\"OverTime\", \"JobLevel\"), c(\"Age\", \"Gender\"))",
            eda = "cr <- eda_cor(eda_data, eda_vars, \"spearman\", \"sorted\")", eda_plot = "grDevices::pdf(\"decision_tree_pro_eda.pdf\"")
  miss <- names(need)[!vapply(need, function(n) any(grepl(n, L, fixed = TRUE)), logical(1))]
  chk("AT27", "script records every action type: load, types, bulk + undo, ordinal orders, exclusions, partition and seed, Go, manual / custom / auto splits, prunes, locks, settings, report, model, scoring, hierarchical blocks, EDA (and its plots)", !length(miss), if (length(miss)) paste("missing:", paste(miss, collapse = ", ")) else paste(length(need), "action types"))
  st_i <- grep("^# Step [0-9]+\\. ", L)
  chk("AT27", "script is commented by step, in order (load, columns, outcome, Explore data, partition, tree, report, model, scoring, hierarchical)", length(st_i) >= 10 && all(diff(st_i) > 0) &&
      identical(sub("^# Step ([0-9]+)\\..*", "\\1", L[st_i]), as.character(seq_along(st_i))), paste(sub("^# Step [0-9]+\\. ", "", L[st_i]), collapse = " | "))
  chk("AT38", "R Code: the steps follow the tab order (Explore data comes right after the outcome and before Partition; hierarchical after scoring)", rc_order_ok(L) && identical(rc_step_tabs(L), c("data", "data", "data", "eda", "partition", "tree", "report", "model", "score", "hier", "rcode")), paste(rc_step_tabs(L), collapse = ">"))
  chk("AT27", "manual splits are written as explicit rules (cut point or level list) with the rule in words", all(grepl("cut = |left = ", grep("dtp_split\\(", L, value = TRUE))) && any(grepl("# left: MonthlyIncome < 3,000; right: MonthlyIncome >= 3,000", L, fixed = TRUE)))
  dl <- output$dl_session_r
  chk("AT27", "Download .R returns the same script as the R Code tab", file.exists(dl) && identical(readLines(dl), L))
  rmd <- readLines(output$dl_session_rmd)
  chk("AT27", "optional R Markdown export: a YAML header and one R chunk per step", rmd[1] == "---" && sum(grepl("^```\\{r step[0-9]+\\}", rmd)) == length(st_i))
  view <- as.character(output$rcode_view$html)
  chk("AT27", "R Code tab view: a step outline, the full script (engine block collapsible) and line count", grepl("rc-outline", view) && grepl("<details class=\"rc-engine\">", view, fixed = TRUE) && grepl(sprintf('data-lines="%d"', length(L)), view, fixed = TRUE))
  s <- sets(); app <- dtp_summary(rv$tree, ctx(), s, event_idx(), input$threshold %||% 0.5, rv$tv, hx$hv$res, rv$score)
  r <- run_script(L, "A_ibm", IBM, f)
  compare_repro("A (IBM: bulk edits, ordinal order, Go, menu/custom/auto splits, lock, prune, model, scoring, hierarchical, EDA)", app, r)
  chk("AT27", "reproduction A: the EDA plots are written (decision_tree_pro_eda.pdf)", isTRUE(r$pdf))
  # ---- AT28 order flows into the model ----
  chk("AT28", "the ordinal order is in the R script (levels_map) and in the model frame used by the tree", any(grepl('levels_map[["Education"]] <- c("2", "1", "3", "4", "5")', L, fixed = TRUE)) && identical(ctx()$levels$Education, c("2", "1", "3", "4", "5")))
})

# ================= scenario B: penguins (3 classes), Validation set, Split button, prune, custom nominal split =================
testServer(app_server, {
  set_base(session); session$setInputs(sample = "penguins", load_sample = 1); session$setInputs(y_var = "species")
  session$setInputs(part_mode = "random", test_pct = 20, add_valid = TRUE, valid_pct = 20, stratify = TRUE, seed = 7); session$setInputs(apply_part = 1)
  session$setInputs(btn_split = 1); session$setInputs(btn_split = 2); session$setInputs(btn_split = 3); session$setInputs(btn_prune = 1)
  session$setInputs(sel_node = "1"); session$setInputs(btn_split_specific = 1); session$setInputs(ss_var = "island"); session$setInputs(ss_levels = c("Biscoe")); session$setInputs(ss_apply = 1)
  session$setInputs(btn_go = 1)
  session$setInputs(spec_edit = list(col = "year", field = "role", value = "Ignore", nonce = 1))   # resets the tree: the script must replay it too
  session$setInputs(btn_split = 4); session$setInputs(sel_node = "2"); session$setInputs(btn_split_specific = 1); session$setInputs(ss_var = "island"); session$setInputs(ss_levels = c("Dream")); session$setInputs(ss_apply = 2)
  session$setInputs(btn_go = 2)
  L <- rcode_lines()
  chk("AT27", "script B records the Validation partition (60/20/20, seed 7)", any(grepl("train = 1 - 20 / 100 - 20 / 100, valid = 20 / 100, test = 20 / 100, seed = 7", L, fixed = TRUE)))
  app <- dtp_summary(rv$tree, ctx(), sets(), event_idx(), 0.5)
  compare_repro("B (penguins: 3 classes, Validation set, Split, prune, custom level-group split, Go)", app, run_script(L, "B_penguins", normalizePath("data/penguins.csv")))
})

# ================= scenario C: diamonds (regression) with preset ordinal orders, tree-variables model, hierarchical =================
testServer(app_server, {
  set_base(session); session$setInputs(sample = "diamonds", load_sample = 1); session$setInputs(y_var = "price")
  session$setInputs(lvl_move = list(col = "clarity", idx = 8, dir = "up", nonce = 1))
  session$setInputs(max_depth = 3); session$setInputs(btn_go = 1)
  session$setInputs(ctx_node = list(id = "1"), menu_split = list(node = "1", var = "cut", nonce = 2)); session$setInputs(btn_go = 2)
  session$setInputs(tabs = "model"); session$setInputs(tabs = "hier"); session$setInputs(hier_block_1 = c("carat"), hier_block_2 = c("cut", "color")); session$setInputs(hier_fit = 1)
  L <- rcode_lines()
  chk("AT27", "script C carries the sample's preset ordinal orders and the arrow change", any(grepl("^levels_map <- list\\(cut = c\\(\"Fair\"", L)) && any(grepl('levels_map[["clarity"]] <- c("I1", "SI2", "SI1", "VS2", "VS1", "VVS2", "IF", "VVS1")', L, fixed = TRUE)))
  app <- dtp_summary(rv$tree, ctx(), sets(), event_idx(), 0.5, rv$tv, hx$hv$res)
  compare_repro("C (diamonds: regression, ordinal orders, depth 3, menu split, model, hierarchical)", app, run_script(L, "C_diamonds", normalizePath("data/diamonds_5k.csv")))
  pre <- rv$src$levels$clarity; session$setInputs(lvl_reset = list(col = "clarity", nonce = 9))
  chk("AT28", "server: for a built-in sample, Reset returns to the order it comes with (diamonds clarity I1 < SI2 < ... < IF)", identical(prep_ok()$levels$clarity, pre) && identical(pre[c(1, 8)], c("I1", "IF")) &&
      any(grepl(sprintf('levels_map[["clarity"]] <- %s', rc_lit(pre)), rcode_lines(), fixed = TRUE)))
})

# ================= AT29 basics =================
th <- app_theme(); vars <- bslib::bs_get_variables(th, c("body-bg", "body-color", "primary"))
lum <- function(hex) { v <- grDevices::col2rgb(hex)[, 1] / 255; v <- ifelse(v <= 0.03928, v / 12.92, ((v + 0.055) / 1.055)^2.4); sum(c(0.2126, 0.7152, 0.0722) * v) }
chk("AT29", "theme is light only: page background is near-white and text is dark (no dark mode)", lum(vars[["body-bg"]]) > 0.85 && lum(vars[["body-color"]]) < 0.1, paste(vars, collapse = ", "))
chk("AT29", "one accent colour: primary is the v2.0 cobalt #1D4ED8 (was navy #1F3A5F before the Guided Studio)", toupper(vars[["primary"]]) == "#1D4ED8")
css <- readLines("www/app.css")
chk("AT29", "design layer respects reduced motion and has no dark colour scheme", any(grepl("prefers-reduced-motion: reduce", css)) && !any(grepl("prefers-color-scheme: dark", css)))
ui <- as.character(app_ui())
{ dv <- regmatches(ui, gregexpr('<a [^>]*data-value="[a-z_]+"', ui))[[1]]; dv <- sub('.*data-value="([a-z_]+)".*', "\\1", dv)
  nums <- as.integer(sub('.*class="step-num"[^>]*>([0-9]+)<.*', "\\1", regmatches(ui, gregexpr('class="step-num"[^>]*>[0-9]+<', ui))[[1]]))
  js_steps <- regmatches(paste(readLines("www/app.js"), collapse = "\n"), regexpr('var STEPS = \\[[^]]*\\]', paste(readLines("www/app.js"), collapse = "\n")))
  js_steps <- strsplit(gsub('[^a-z_,]', "", sub('.*= ', "", js_steps)), ",")[[1]]
  chk("AT38", "tab order: TAB_ORDER, the rendered nav links and the step numbers all follow the workflow order (Data, Explore, Partition, Tree, Report, Model, Score, Hierarchical, Indirect effects, Predictive studio, Other methods, Auto dashboard, R Code, Help)", identical(TAB_ORDER, TAB_ORDER_EXPECTED) && identical(dv, TAB_ORDER_EXPECTED) && identical(nums, 1:17), paste(dv, collapse = ">"))
  chk("AT38", "tab order: the step list in app.js (progress ticks and meter) is the same order, without Help", identical(js_steps, setdiff(TAB_ORDER_EXPECTED, "help")), paste(js_steps, collapse = ">"))
  chk("AT38", "tab order: the progress meter starts at 0 of 13 steps, matching the 13 steps in app.js", grepl("0 of 16 steps done", ui, fixed = TRUE)) }
chk("AT29", "step navigation: fourteen numbered steps (Data ... Hierarchical, Indirect effects, Predictive studio, Other methods, Auto dashboard, R Code, Help) and a progress meter", length(gregexpr('class="step-num"', ui)[[1]]) == 17 && grepl('id="step-progress"', ui, fixed = TRUE) &&
    all(vapply(c("data", "partition", "tree", "report", "score", "model", "hier", "eda", "autodash", "rcode", "help"), function(v) grepl(sprintf('data-value="%s"', v), ui, fixed = TRUE), logical(1))))
  want_icons <- c(data = "table", partition = "layout-split", tree = "diagram-3", report = "graph-up", score = "bullseye",
                  model = "bar-chart", hier = "layers", eda = "search", othermethods = "rules", autodash = "speedometer2", rcode = "code-slash", help = "question-circle")
  ic <- vapply(names(want_icons), function(v) {
    loc <- regexpr(sprintf("data-value=\"%s\"", v), ui, fixed = TRUE)
    if (loc[1] < 0) return("")
    chunk <- substr(ui, loc[1], min(nchar(ui), loc[1] + 1500))
    m2 <- regexpr("data-icon=\"[^\"]+\"", chunk)
    if (m2[1] < 0) return("")
    gsub("data-icon=\"|\"", "", regmatches(chunk, m2))
  }, "")
  chk("AT34", "each of the twelve steps has its matched local icon (table, split, hierarchy, chart, target, bars, layers, magnifier, rule dots, speedometer, brackets, question mark)",
      identical(unname(ic), unname(want_icons)), paste(names(want_icons), ic, sep = "=", collapse = ", "))
  chk("AT34", "step icons are inline SVG from the bundled set (no external icon font or CDN)", isTRUE(grepl("step-icon-svg", ui, fixed = TRUE)) && !isTRUE(grepl("fonts.googleapis|cdnjs|font-awesome|bootstrap-icons.min", ui, ignore.case = TRUE)))
keys <- unique(unlist(regmatches(ui, gregexpr('data-gloss="[a-z_0-9]+"', ui)))); keys <- gsub('data-gloss="|"', "", keys)
chk("AT29", "every tooltip key on the page exists in the shared glossary (new v1.3 controls included)", all(keys %in% GLOSSARY$key), paste(setdiff(keys, GLOSSARY$key), collapse = ","))
chk("AT28", "the separate, disconnected Ordinal level order panel is gone (the order lives in the Column roles row)", !grepl('id="order_col"', ui, fixed = TRUE))
chk("AT29", "version is 2.1.0", identical(APP_VERSION, "2.1.0"))

write_results(file.path(OUT, "at_v13_server_results.csv"))
cat(sprintf("\nv1.3 server checks: %d pass, %d fail\n", sum(AT$res$pass), sum(!AT$res$pass)))
if (any(!AT$res$pass)) quit(status = 1)   # a failed check makes the script exit nonzero on its own (the suite also counts the CSV rows)
