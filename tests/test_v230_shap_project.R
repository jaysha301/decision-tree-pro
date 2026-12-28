# SHAP engine checks for the four studio models, on classification and regression.
source("tests/at_lib.R")
suppressMessages({ library(shiny); library(magrittr) })
suppressMessages(load_app_code("."))
set.seed(73)
n <- 120L
d <- data.frame(a = rnorm(n), b = factor(sample(c("A", "B", "C"), n, TRUE)), y = rnorm(n))
sets <- list(Training = 1:80, Validation = 81:100, Test = 101:120)
models <- list(); results <- list()
for (task in c("regression", "binary")) {
  dd <- d
  if (task == "binary") dd$y <- factor(ifelse(runif(n) < plogis(dd$a), "Yes", "No"))
  prep <- list(data = dd, y = "y", x_vars = c("a", "b"))
  for (algo in c("rf", "xgb", "tree", "reg")) {
    m <- fit_predictive_model(prep, sets, algo, list(num_trees = 20L, nrounds = 10L, minbucket = 3L))
    x <- pm_shap(m, dd, "Validation", bg_n = 5L, explain_n = 8L)
    models[[paste(task, algo)]] <- m; results[[paste(task, algo)]] <- x
    actual <- if (task == "regression") m$pred[x$rows] else m$pred[x$rows, m$event]
    if (task == "binary" && algo %in% c("xgb", "reg")) actual <- qlogis(actual)
    chk("AT51", paste(task, algo, "contributions reconstruct predictions"), max(abs(x$prediction - actual)) < 1e-5 && all(dim(x$contributions) == c(8L, 2L)))
    chk("AT51", paste(task, algo, "sampling is reproducible"), identical(x, pm_shap(m, dd, "Validation", bg_n = 5L, explain_n = 8L)))
  }
}
text <- paste(readLines("R/shap_explain.R", warn = FALSE), collapse = " ")
chk("AT51", "explanation wording is domain-neutral", !grepl("employee|person", text, ignore.case = TRUE))
# Plot each family and outcome, exercising the optional plotting backend and fallback contract.
for (key in names(results)) {
  x <- results[[key]]
  plots <- tryCatch(list(pm_shap_plot_bar(x), pm_shap_plot_beeswarm(x), pm_shap_plot_waterfall(x, 1L), pm_shap_plot_dependence(x, "a")), error = function(e) list())
  ok <- length(plots) == 4L && all(vapply(plots, function(z) inherits(z, "ggplot") && !inherits(try(ggplot2::ggplot_build(z), silent = TRUE), "try-error"), logical(1)))
  chk("AT51", paste(key, "all four explanation plots build"), ok)
}
old_shapviz <- getOption("dtp.shapviz"); options(dtp.shapviz = FALSE)
fallback <- results[["regression reg"]]
chk("AT51", "four ggplot2 fallback plots build without shapviz", all(vapply(list(pm_shap_plot_bar(fallback), pm_shap_plot_beeswarm(fallback), pm_shap_plot_waterfall(fallback, 1L), pm_shap_plot_dependence(fallback, "a")), function(z) inherits(z, "ggplot") && !inherits(try(ggplot2::ggplot_build(z), silent = TRUE), "try-error"), logical(1))))
options(dtp.shapviz = old_shapviz)
# Multiclass predictions use the first class on the probability scale.
dm <- d; dm$y <- factor(rep(c("A", "B", "C"), length.out = n))
pm <- list(data = dm, y = "y", x_vars = c("a", "b"))
for (algo in c("rf", "xgb", "tree", "reg")) {
  m <- fit_predictive_model(pm, sets, algo, list(num_trees = 20L, nrounds = 10L, minbucket = 3L))
  x <- pm_shap(m, dm, "Validation", bg_n = 5L, explain_n = 8L)
  chk("AT51", paste("multiclass", algo, "explains and identifies the first class"), identical(x$class_label, levels(dm$y)[1]) && max(abs(x$prediction - m$pred[x$rows, x$class_label])) < 1e-5)
}
# Explicit state contains a real manually split tree, a lock and both histories.
sentinels <- paste("sentinel", c("openai", "claude", "snowflake"), sep = "_")
sp0 <- spec_set_y(detect_column_types(dd), "y"); p0 <- prepare_model_data(dd, sp0, "y", list(), lump = TRUE)
c0 <- make_ctx(p0); tree0 <- new_tree(c0, sets$Training); split0 <- specific_split(c0, sets$Training, "a", cut = 0); tree1 <- apply_split(tree0, c0, "1", split0); tree1$nodes[["2"]]$locked <- TRUE
state <- list(raw = dd, spec = sp0, name = "Example data", notes = character(), levels = list(), preset_y = "y", src = list(kind = "upload"), dlog = list(), part = list(mode = "random", seed = 73L), tree = tree1, algo = "partition", algo_states = list(), undo = list(list(tree = tree0)), redo = list(list(tree = tree1)), sel = "1", go = NULL, tlog = list(), runlog = list(list(kind = "example", code = "x <- 1")), run_seq = 1L, api_key = sentinels[1])
inputs <- list(y_var = "y", event_level = "Yes", lump = TRUE, small_n = 30L, algorithm = "partition", focus_class = "Yes", pm_threshold = .7, openai_token = sentinels[2])
pred <- list(models = models[grepl("^binary", names(models))], selected = "binary rf", leaderboard = data.frame(Model = "binary rf", Score = .8), shap_cache = list(saved = results[["binary rf"]]), shap_result = results[["binary rf"]], secret = sentinels[3])
private_env <- new.env(parent = baseenv()); private_env$api_key <- sentinels[3]
attr(pred$models[["binary reg"]]$fit$terms, ".Environment") <- private_env
project <- dtp_project_create(state, inputs, sets, pred, list("1" = list(dx = 11, dy = 12)))
f <- tempfile(fileext = ".dtp.rds"); saveRDS(project, f, compress = FALSE); loaded <- dtp_project_read(f)
chk("AT52", "dataset and column specifications round trip", identical(loaded$dataset$raw, dd) && identical(loaded$dataset$spec, state$spec) && identical(loaded$tree$inputs$y_var, "y"))
chk("AT52", "partition indices and seed round trip", identical(loaded$partition$indices, sets) && identical(loaded$partition$config$seed, 73L))
chk("AT52", "tree manual split, lock, history, positions and focus round trip", identical(loaded$tree$tree, state$tree) && isTRUE(loaded$tree$tree$nodes[["1"]]$split$user) && isTRUE(loaded$tree$tree$nodes[["2"]]$locked) && identical(loaded$tree$undo, state$undo) && identical(loaded$tree$redo, state$redo) && identical(loaded$tree$offsets[["1"]]$dx, 11) && identical(loaded$tree$inputs$focus_class, "Yes"))
chk("AT52", "models, leaderboard, threshold, cache and code log round trip", length(loaded$predictive$models) == 4L && identical(loaded$predictive$leaderboard, pred$leaderboard) && identical(loaded$tree$inputs$pm_threshold, .7) && identical(loaded$predictive$shap_cache, pred$shap_cache) && identical(loaded$rcode$runlog, state$runlog))
restored <- dtp_project_unpack_models(loaded$predictive$models)
chk("AT52", "all restored models still predict", all(vapply(restored, function(m) { q <- pm_predict_core(m$algo, m$task, m$fit, pm_prep_apply(m$pp, dd), m$pp, m$ylev, m$event); max(abs(q - m$pred)) < 1e-8 }, logical(1))))
bytes <- readBin(f, "raw", n = file.info(f)$size)
contains_raw <- function(value) { needle <- charToRaw(value); starts <- which(bytes == needle[1]); any(vapply(starts[starts <= length(bytes) - length(needle) + 1L], function(i) identical(bytes[i + seq_along(needle) - 1L], needle), logical(1))) }
contents <- paste(capture.output(str(loaded)), collapse = " ")
chk("AT52", "credential sentinels are absent from file bytes and restored object", !any(vapply(sentinels, contains_raw, logical(1))) && !any(vapply(sentinels, grepl, logical(1), x = contents, fixed = TRUE)))
bad <- tempfile(); writeLines("not an RDS project", bad)
wrong <- project; wrong$dtp_project_version <- "0.0.0"; wf <- tempfile(); saveRDS(wrong, wf)
wrongclass <- unclass(project); cf <- tempfile(); saveRDS(wrongclass, cf)
chk("AT52", "corrupted, wrong-version and wrong-class files return friendly errors", all(vapply(c(bad, wf, cf), function(f0) grepl("Could not load this project", tryCatch({ dtp_project_read(f0); "" }, error = conditionMessage), fixed = TRUE), logical(1))))
unsafe <- project; tt <- unsafe$predictive$models[["binary reg"]]$fit$terms; attr(tt, "predvars") <- as.call(list(as.name("list"), as.name(".y"), as.call(list(as.name("stop"), "unexpected")))); unsafe$predictive$models[["binary reg"]]$fit$terms <- tt
uf <- tempfile(); saveRDS(unsafe, uf)
chk("AT52", "model expressions in untrusted projects are rejected without evaluation", grepl("Could not load this project", tryCatch({ dtp_project_read(uf); "" }, error = conditionMessage), fixed = TRUE))
# S1: credential-named attributes on the dataset and its columns must not be saved.
attr_names <- c("api_key", "openai_key", "token", "password", "snowflake_token")
attr_sentinels <- stats::setNames(paste0("sentinel_attr_", attr_names), attr_names)
raw_attr <- project$dataset$raw
for (nm in names(attr_sentinels)) attr(raw_attr, nm) <- unname(attr_sentinels[[nm]])
col_nm <- names(raw_attr)[1]
attr(raw_attr[[col_nm]], "api_key") <- "sentinel_col_api_key"
attr(raw_attr[[col_nm]], "openai_key") <- "sentinel_col_openai_key"
attr(raw_attr[[col_nm]], "token") <- "sentinel_col_token"
attr(raw_attr[[col_nm]], "password") <- "sentinel_col_password"
attr(raw_attr[[col_nm]], "snowflake_token") <- "sentinel_col_snowflake_token"
attr_state <- state; attr_state$raw <- raw_attr
attr_project <- dtp_project_create(attr_state, inputs, sets, pred, list("1" = list(dx = 11, dy = 12)))
attr_file <- tempfile(fileext = ".dtp.rds"); saveRDS(attr_project, attr_file, compress = FALSE)
attr_bytes <- readBin(attr_file, "raw", n = file.info(attr_file)$size)
attr_hit <- function(value) { needle <- charToRaw(value); starts <- which(attr_bytes == needle[1]); length(starts) > 0 && any(vapply(starts[starts <= length(attr_bytes) - length(needle) + 1L], function(i) identical(attr_bytes[i + seq_along(needle) - 1L], needle), logical(1))) }
cred_attr_names <- function(x, depth = 0L) {
  if (depth > 80L) return(character())
  hit <- character()
  a <- attributes(x)
  if (length(a)) {
    anm <- names(a)
    if (!is.null(anm)) hit <- c(hit, anm[grepl("(^|[._-])(api[._-]?key|access[._-]?token|secret|password|credential|token|key)([._-]|$)", anm, ignore.case = TRUE)])
    for (i in seq_along(a)) hit <- c(hit, cred_attr_names(a[[i]], depth + 1L))
  }
  if (is.list(x)) for (i in seq_along(x)) hit <- c(hit, cred_attr_names(x[[i]], depth + 1L))
  hit
}
attr_loaded <- readRDS(attr_file)
attr_values <- c(unname(attr_sentinels), "sentinel_col_api_key", "sentinel_col_openai_key", "sentinel_col_token", "sentinel_col_password", "sentinel_col_snowflake_token")
chk("AT52", "credential-named attributes on the dataset and a column are absent from the saved project", !any(vapply(attr_values, attr_hit, logical(1))) && length(cred_attr_names(attr_loaded)) == 0L && identical(attr_loaded$dataset$raw, project$dataset$raw))
# M1: language objects outside model terms/formula slots are rejected on load.
lang_rejected <- function(obj) {
  f0 <- tempfile(fileext = ".dtp.rds"); saveRDS(obj, f0)
  grepl("Could not load this project", tryCatch({ dtp_project_read(f0); "" }, error = conditionMessage), fixed = TRUE)
}
lang_notes_call <- project; lang_notes_call$dataset$notes <- quote(system("true"))
lang_notes_expr <- project; lang_notes_expr$dataset$notes <- expression(system("true"))
lang_notes_sym <- project; lang_notes_sym$dataset$notes <- as.name("notes_symbol")
lang_other <- project; lang_other$rcode$runlog <- list(quote(system("true")))
chk("AT52", "a call, expression or symbol in dataset notes, and a call in another non-model slot, are rejected on load", all(vapply(list(lang_notes_call, lang_notes_expr, lang_notes_sym, lang_other), lang_rejected, logical(1))))
# M2: damaged XGBoost model bytes are rejected during load validation.
xgb_nm <- names(project$predictive$models)[vapply(project$predictive$models, function(m) identical(m$algo, "xgb"), logical(1))]
damaged <- project
if (length(xgb_nm)) damaged$predictive$models[[xgb_nm[1]]]$fit$dtp_xgb_raw <- charToRaw("not a model")
damaged_file <- tempfile(fileext = ".dtp.rds"); saveRDS(damaged, damaged_file)
damaged_msg <- tryCatch({ dtp_project_read(damaged_file); "" }, error = conditionMessage)
damaged_out <- paste(capture.output(damaged_msg2 <- tryCatch({ dtp_project_read(damaged_file); "" }, error = conditionMessage), type = "output"), collapse = "\n")
chk("AT52", "damaged XGBoost model bytes are rejected on load with a friendly error", length(xgb_nm) == 1L && grepl("Could not load this project", damaged_msg, fixed = TRUE) && !grepl("Stack trace", damaged_out, fixed = TRUE))
# Live download, upload, plots and responsive layout in a real browser.
source("tests/ui_helpers_chromote.R")
OUT <- Sys.getenv("DTP_TEST_OUT", "test_output"); dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
port <- httpuv::randomPort(); app_log <- file.path(OUT, "v230_app.log")
bg <- callr::r_bg(function(p) shiny::runApp(".", port = p, launch.browser = FALSE), list(port), wd = getwd(), stderr = app_log)
on.exit(try(bg$kill(), silent = TRUE), add = TRUE); Sys.sleep(8)
url <- paste0("http://localhost:", port)
wait_for <- function(b, expr, seconds = 120L) { for (i in seq_len(seconds * 2L)) { if (isTRUE(tryCatch(js(b, expr), error = function(e) FALSE))) return(TRUE); Sys.sleep(.5) }; FALSE }
for (cfg in list(list("desktop", 1440, 900, FALSE), list("phone", 390, 844, TRUE))) {
  tag <- cfg[[1]]; b <- ui_open(url, cfg[[2]], cfg[[3]], cfg[[4]])
  console <- new.env(); console$errors <- character(0)
  b$Runtime$consoleAPICalled(callback = function(e) { if (identical(e$type, "error")) console$errors <- c(console$errors, "Browser console error") }, wait_ = FALSE)
  ready <- wait_for(b, "!!document.querySelector('.ds-card.active')")
  dl <- file.path(OUT, paste0("v230_", tag, "_downloads")); dir.create(dl, recursive = TRUE, showWarnings = FALSE); unlink(list.files(dl, full.names = TRUE))
  b$Browser$setDownloadBehavior(behavior = "allow", downloadPath = normalizePath(dl))
  if (cfg[[4]]) { js(b, "document.getElementById('sb_open').click(); 1"); Sys.sleep(.5) }
  controls <- js(b, "(function(){var a=document.getElementById('project_save'), b=document.getElementById('project_load_sidebar'), c=document.getElementById('project_load_data'); return !!a && !!b && !!c && a.getBoundingClientRect().width>0 && b.getBoundingClientRect().width>0;})()")
  chk("AT52", paste(tag, "project controls appear in the navigation drawer and upload tab"), ready && isTRUE(controls))
  if (cfg[[4]]) { js(b, "document.getElementById('sb_close').click(); 1"); Sys.sleep(.5) }
  js(b, "window.DTP_GO_TAB('tree'); 1"); ui_wait_idle(b, 1); click(b, "btn_split")
  js(b, "window.DTP_GO_TAB('predictive'); 1"); ui_wait_idle(b, 1)
  js(b, "document.querySelector('input[name=pm_algo][value=tree]').click(); document.getElementById('pm_fit').click(); 1")
  fitted <- wait_for(b, "document.querySelectorAll('#pm_view option').length > 0")
  js(b, "document.querySelector('input[name=pm_section][value=shap]').click(); 1"); ui_wait_idle(b, 1)
  defsplit <- js(b, "document.getElementById('shap_split').value")
  js(b, "$('#shap_split')[0].selectize.setValue('Validation'); 1"); ui_wait_idle(b, 1)
  js(b, "document.getElementById('shap_compute').click(); 1"); Sys.sleep(3)
  emptymsg <- js(b, "document.getElementById('shap_status').textContent")
  chk("AT51", paste(tag, "default split is the first non-empty split and an empty split shows a friendly message"), identical(defsplit, "Test") && grepl("Validation split has no records (n = 0)", emptymsg, fixed = TRUE), paste(defsplit, "|", emptymsg))
  js(b, "$('#shap_split')[0].selectize.setValue('Test'); document.getElementById('shap_compute').click(); 1")
  charts <- wait_for(b, "document.querySelectorAll('#shap_bar img,#shap_beeswarm img,#shap_waterfall img,#shap_dependence img').length === 4", 150L)
  info <- js(b, "(function(){return {status: document.getElementById('shap_status').textContent, rows:document.querySelectorAll('#shap_row option').length, feature:document.querySelectorAll('#shap_feature option').length, take:document.getElementById('shap_takeaway').textContent, caveat:document.querySelector('.pred-studio').textContent};})()")
  chk("AT51", paste(tag, "all SHAP views, record picker, counts and caveat render"), fitted && charts && grepl("200 explained rows", info$status) && info$rows > 0 && info$feature > 0 && grepl("baseline", info$take, ignore.case = TRUE) && grepl("association, not cause", info$caveat, fixed = TRUE))
  js(b, "document.getElementById('shap_csv').click(); 1")
  gotcsv <- FALSE
  for (i in seq_len(30)) { csv <- list.files(dl, pattern = "shap_contributions[.]csv$", full.names = TRUE); if (length(csv)) { gotcsv <- TRUE; break }; Sys.sleep(.5) }
  frame <- if (gotcsv) tryCatch(utils::read.csv(csv[1], check.names = FALSE), error = function(e) NULL) else NULL
  chk("AT51", paste(tag, "SHAP CSV downloads all explained records"), is.data.frame(frame) && nrow(frame) == 200L && all(c("row", "baseline", "prediction") %in% names(frame)))
  ov <- js(b, "Math.max(document.documentElement.scrollWidth,document.body.scrollWidth)-window.innerWidth")
  chk("AT51", paste(tag, "explanation screen has no horizontal overflow"), ov <= 0, as.character(ov))
  js(b, "document.getElementById('project_save').click(); 1")
  gotproject <- FALSE
  for (i in seq_len(40)) { files <- list.files(dl, pattern = "[.]dtp[.]rds$", full.names = TRUE); if (length(files)) { gotproject <- TRUE; break }; Sys.sleep(.5) }
  js(b, "window.DTP_GO_TAB('data'); 1"); ui_wait_idle(b, 1)
  js(b, "document.querySelector('.ds-card[data-sample=penguins]').click(); 1"); ui_wait_idle(b, 2)
  if (gotproject) { doc <- b$DOM$getDocument(); node <- b$DOM$querySelector(doc$root$nodeId, "#project_load_data")$nodeId; b$DOM$setFileInputFiles(files = list(normalizePath(files[1])), nodeId = node) }
  restored <- wait_for(b, "!!document.querySelector('#project_restored') && /Restored IBM/.test(document.querySelector('#project_restored').textContent)", 60L)
  banner <- if (restored) js(b, "document.querySelector('#project_restored').textContent") else ""
  chk("AT52", paste(tag, "downloaded project reloads after a dataset change"), gotproject && restored && grepl("2 leaves", banner, fixed = TRUE) && grepl("1 predictive model.", banner, fixed = TRUE) && identical(js(b, "(function(){var c=document.querySelector('.ds-card.active'); return c ? c.getAttribute('data-sample') : ''})()"), "ibm"), banner)
  roundtrip_ok <- FALSE
  if (restored) {
    dl2 <- file.path(dl, "reloaded"); dir.create(dl2, showWarnings = FALSE); b$Browser$setDownloadBehavior(behavior = "allow", downloadPath = normalizePath(dl2))
    js(b, "document.getElementById('project_save').click(); 1")
    for (i in seq_len(30)) { again <- list.files(dl2, pattern = "[.]dtp[.]rds$", full.names = TRUE); if (length(again)) break; Sys.sleep(.5) }
    if (length(again)) {
      before <- dtp_project_read(files[1]); after <- dtp_project_read(again[1])
      roundtrip_ok <- identical(before$dataset$raw, after$dataset$raw) && identical(before$dataset$spec, after$dataset$spec) && identical(before$partition, after$partition) && identical(before$tree$tree, after$tree$tree) && identical(before$tree$undo, after$tree$undo) && identical(before$tree$redo, after$tree$redo) && identical(before$tree$inputs$focus_class, after$tree$inputs$focus_class) && identical(before$tree$inputs$pm_threshold, after$tree$inputs$pm_threshold) && identical(before$predictive$shap_cache, after$predictive$shap_cache) && length(after$predictive$models) == length(before$predictive$models) && identical(utils::tail(after$rcode$runlog, 1)[[1]]$kind, "project_load")
    }
  }
  chk("AT52", paste(tag, "reloaded session retains saved state and appends the load marker"), roundtrip_ok)
  errors <- c(attr(b, "errs")$list, console$errors)
  chk("AT51", paste(tag, "no browser exceptions or console errors"), length(errors) == 0L, paste(errors, collapse = " / "))
  try(b$close(), silent = TRUE)
}
try(bg$kill(), silent = TRUE)
server_log <- if (file.exists(app_log)) readLines(app_log, warn = FALSE) else character()
chk("AT52", "browser round trips produce no Shiny errors", !any(grepl("Warning: Error|Error in", server_log)))
write_results(file.path(Sys.getenv("DTP_TEST_OUT", "test_output"), "at_v230_shap_project_results.csv"))
if (any(!AT$res$pass)) quit(status = 1)
