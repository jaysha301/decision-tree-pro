# v2.0 M1 (AT40): the R Code session log is append-only across the whole app. Server and unit checks only (no browser).
#   Rscript tests/test_v20_rcode_log.R
source("tests/at_lib.R"); suppressMessages({ library(shiny); library(magrittr) })
suppressMessages(load_app_code("."))
OUT <- file.path("test_output", "rcode_log"); dir.create(OUT, showWarnings = FALSE, recursive = TRUE); OUT <- normalizePath(OUT)
IBMF <- normalizePath("data/WA_Fn-UseC_-HR-Employee-Attrition.csv")
nm_order <- function(L, pat) { x <- regmatches(L, regexpr(pat, L)); x[!duplicated(x)] }   # first appearance, in script order
defined <- function(L, nm) any(grepl(paste0("^", nm, " <- "), L))

# ---- unit: the log helpers ----
rvu <- shiny::reactiveValues(runlog = list(), run_seq = 0L)
shiny::isolate({
  rl_add(rvu, "indirect", "Indirect effects", "A", c("ie <- 1"), "ie"); rl_add(rvu, "indirect", "Indirect effects", "B", c("ie <- 2"), "ie")
  rl_add(rvu, "indirect", "Indirect effects", "A again", c("ie <- 1"), "ie")      # back to the first settings: appended, not merged
  rl_add(rvu, "indirect", "Indirect effects", "A again", c("ie <- 1"), "ie")      # an immediate double click: skipped
  chk("AT40", "unit: three runs (A, B, A) are three entries in order; a double click adds none", length(rvu$runlog) == 3L && identical(vapply(rvu$runlog, function(e) e$seq, 1L), 1:3) && identical(vapply(rvu$runlog, function(e) e$label, ""), c("A", "B", "A again")))
  rl_drop(rvu, "hier"); chk("AT40", "unit: dropping another kind keeps the indirect runs", length(rvu$runlog) == 3L)
  rl_clear(rvu); chk("AT40", "unit: clear empties the log and restarts the numbering", length(rvu$runlog) == 0L && rvu$run_seq == 0L)
})
# ---- the session ----
L1 <- NULL; L2 <- NULL; ev <- list()
shiny::testServer(app_server, {
  session$setInputs(lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5, threshold = 0.5, include_probs = TRUE)
  session$setInputs(upload = data.frame(name = "ibm.csv", size = file.size(IBMF), type = "text/csv", datapath = IBMF, stringsAsFactors = FALSE))
  session$setInputs(y_var = "Attrition", event_level = "Yes")
  chk("AT40", "server: a freshly loaded dataset has an empty session log", length(rv$runlog) == 0L)
  # tree: Partition -> CHAID -> back to Partition
  session$setInputs(btn_go = 1); session$setInputs(algorithm = "chaid"); session$setInputs(btn_go = 2); session$setInputs(algorithm = "partition"); session$setInputs(btn_reset = 1)
  Lt <- rcode_lines(); sw <- grep("^# --- Switched to", Lt, value = TRUE); sn <- nm_order(Lt, "tree_[a-z0-9]+_[0-9]+ <- tree")
  chk("AT40", "tree: Partition, CHAID, then Partition again keeps all three stretches in order (tree_partition_1, tree_chaid_1, tree_partition_2)", identical(sub(" <- tree", "", sn), c("tree_partition_1", "tree_chaid_1", "tree_partition_2")), paste(sn, collapse = ", "))
  chk("AT40", "tree: the way back restores the saved Partition tree", any(grepl("^tree <- tree_partition_1", Lt)) && length(sw) == 2L, paste(sw, collapse = " | "))
  # explore data: two views
  session$setInputs(tabs = "eda"); session$setInputs(eda_vars = c("Attrition", "Age", "MonthlyIncome", "TotalWorkingYears", "YearsAtCompany", "JobRole"), eda_filter_var = "", eda_cor_method = "pearson", eda_cor_order = "sorted", eda_dist_var = "Age", eda_dist_type = "hist", eda_pair_x = "Age", eda_pair_y = "MonthlyIncome", small_n = 30)
  session$setInputs(eda_plot_kind = "ggcorrplot", eda_gg_shape = "circle", eda_gg_type = "full", eda_gg_coef = TRUE, eda_gg_sig = TRUE)
  session$setInputs(eda_plot_kind = "qgraph", eda_thr = 0.4, eda_qg_layout = "circle")
  session$setInputs(eda_plot_kind = "ggcorrplot")
  # hierarchical: two fits with different blocks
  session$setInputs(tabs = "hier"); session$setInputs(hier_block_1 = c("OverTime", "JobLevel"), hier_block_2 = c("Age", "Gender")); session$setInputs(hier_fit = 1)
  session$setInputs(hier_block_1 = c("Age"), hier_block_2 = c("MonthlyIncome", "OverTime")); session$setInputs(hier_fit = 2)
  # indirect effects: Sobel -> lavaan -> Sobel again with different variables
  session$setInputs(ie_method = "sobel", ie_x = "OverTime", ie_m = "JobSatisfaction", ie_y = "Attrition", ie_y_event = "Yes", ie_run = 1)
  session$setInputs(ie_method = "lavaan", ie_x = "TotalWorkingYears", ie_ms = c("YearsAtCompany", "JobLevel"), ie_y = "MonthlyIncome", ie_covs = "Age", ie_mode = "serial", ie_ci = "standard", ie_run = 2)
  session$setInputs(ie_method = "sobel", ie_x = "Age", ie_m = "YearsAtCompany", ie_y = "MonthlyIncome", ie_covs = character(0), ie_run = 3)
  # other methods: rule mining, then SIRUS, then rule mining again with another setting
  session$setInputs(tabs = "othermethods"); session$setInputs(om_min_n = 40, om_max_len = 2, om_sort = "lift_high", om_top = 8); session$setInputs(om_run = 1)
  session$setInputs(om_si_trees = 100, om_si_p0 = 0.04, om_si_seed = 1); session$setInputs(om_si_run = 1)
  session$setInputs(om_min_n = 60); session$setInputs(om_run = 2)
  ev$kinds <<- vapply(rv$runlog, function(e) e$kind, ""); ev$seq <<- vapply(rv$runlog, function(e) e$seq, 1L); ev$labels <<- vapply(rv$runlog, function(e) e$label, "")
  L1 <<- rcode_lines()
  # the outcome changes: runs that depend on it are dropped, the full-file indirect runs stay
  session$setInputs(y_var = "MonthlyIncome")
  ev$after_y <<- vapply(rv$runlog, function(e) e$kind, "")
  # a new dataset: the log restarts
  session$setInputs(sample = "ibm", load_sample = 1)
  ev$after_new <<- length(rv$runlog); L2 <<- rcode_lines()
})
ik <- ev$kinds == "indirect"
chk("AT40", "indirect: Sobel, lavaan, Sobel again are 3 entries in the order run", sum(ik) == 3L && grepl("^Classic regression", ev$labels[ik][1]) && grepl("^Path analysis", ev$labels[ik][2]) && grepl("^Classic regression", ev$labels[ik][3]) && !is.unsorted(ev$seq[ik]), paste(ev$labels[ik], collapse = " | "))
ie_names <- nm_order(L1, "^indirect_[0-9]+ <- ie")
chk("AT40", "indirect: the script keeps indirect_1, indirect_2, indirect_3 in that order, none overwritten", identical(sub(" <- ie", "", ie_names), paste0("indirect_", 1:3)), paste(ie_names, collapse = ", "))
st_titles <- grep("^# Step [0-9]+\\. Indirect effects #", L1, value = TRUE)
chk("AT40", "indirect: three numbered section headers (Indirect effects #1, #2, #3) with the method and variables", length(st_titles) == 3L && all(grepl("#[123] \\(", st_titles)) && grepl("OverTime -> JobSatisfaction -> Attrition", st_titles[1], fixed = TRUE) && grepl("lavaan", st_titles[2]) && grepl("Age -> YearsAtCompany -> MonthlyIncome", st_titles[3], fixed = TRUE), paste(substring(st_titles, 1, 70), collapse = " | "))
hk <- ev$kinds == "hier"; ek <- ev$kinds == "eda"; ok <- ev$kinds == "other"
chk("AT40", "hierarchical: two fits with different blocks give hier_1 and hier_2 in order", sum(hk) == 2L && identical(sub(" <- hier", "", nm_order(L1, "^hier_[0-9]+ <- hier")), c("hier_1", "hier_2")) && any(grepl('"MonthlyIncome", "OverTime"', L1, fixed = TRUE)))
chk("AT40", "explore data: every plot and settings run is its own numbered object (eda_1, eda_2, eda_3 ...)", sum(ek) >= 3L && all(paste0("eda_", 1:3) %in% sub(" <- list.*", "", grep("^  eda_[0-9]+ <- list", L1, value = TRUE) %>% trimws())), paste(ev$labels[ek], collapse = " | "))
chk("AT40", "other methods: rules, SIRUS, rules again are 3 entries (other_1, other_2, other_3) in order", sum(ok) == 3L && identical(sub(" <- .*", "", nm_order(L1, "^other_[0-9]+ <- [a-z]+")), paste0("other_", 1:3)) && identical(ev$labels[ok], c("rule mining", "SIRUS-style stable rules", "rule mining")), paste(ev$labels[ok], collapse = " | "))
chk("AT40", "the tab order of the steps is unchanged (AT38) and the run order numbers only go up inside each tab", rc_order_ok(L1) && all(vapply(c("indirect", "hier", "other", "eda"), function(k) !is.unsorted(ev$seq[ev$kinds == k]), TRUE)), paste(unique(rc_step_tabs(L1)), collapse = ">"))
chk("AT40", "a change of outcome drops the runs that depend on it and keeps the full-file indirect runs", all(ev$after_y == "indirect") && length(ev$after_y) == 3L, paste(ev$after_y, collapse = ","))
chk("AT40", "a new dataset clears the session log: no numbered run objects remain in its script", ev$after_new == 0L && !any(grepl("^(indirect|hier|other|eda)_[0-9]+ <- ", L2)) && !any(grepl("^# --- Switched to", L2)))

# ---- run the exported script from top to bottom ----
f <- file.path(OUT, "session_multi.R"); chk_lines <- c("", "# ---- check: every numbered run object exists ----",
  sprintf("need <- c(%s)", paste(sprintf('"%s"', c(paste0("indirect_", 1:3), paste0("hier_", 1:2), paste0("other_", 1:3), "tree_partition_1", "tree_chaid_1", "tree_partition_2")), collapse = ", ")),
  "miss <- need[!vapply(need, exists, logical(1))]; if (length(miss)) stop('missing: ', paste(miss, collapse = ', '))",
  "stopifnot(!identical(indirect_1$decomp, indirect_3$decomp), !identical(indirect_1$method, indirect_2$method), identical(indirect_1$method, 'sobel'), identical(indirect_3$method, 'sobel'), identical(indirect_2$method, 'lavaan'))",
  "cat('ALL_RUN_OBJECTS_OK\\n')")
writeLines(c(L1, chk_lines), f)
wd <- file.path(OUT, "wd"); dir.create(wd, showWarnings = FALSE); old <- setwd(wd)
t0 <- Sys.time(); status <- system2("Rscript", shQuote(f), env = paste0("DTP_DATA_FILE=", IBMF), stdout = "run.log", stderr = "run.log"); setwd(old)
lg <- readLines(file.path(wd, "run.log"))
chk("AT40", sprintf("export: the multi-method session script runs with Rscript (exit 0, %ss)", round(as.numeric(Sys.time() - t0, units = "secs"))), identical(as.integer(status), 0L), paste(utils::tail(lg, 3), collapse = " / "))
chk("AT40", "export: it creates every distinct numbered result object (indirect_1-3, hier_1-2, other_1-3, tree_partition_1, tree_chaid_1, tree_partition_2)", any(grepl("ALL_RUN_OBJECTS_OK", lg)))
Lr <- rcode_rmd(L1)
chk("AT40", "export: the R Markdown version has one chunk per run step", sum(grepl("^## Step [0-9]+\\. Indirect effects #", Lr)) == 3L)

# ---- syntax: R 4.0 compatible (no native pipe, no backslash lambda) in every source file ----
bad <- character(0)
for (p in c(list.files("R", "[.]R$", full.names = TRUE), "app.R", "tests/test_v20_rcode_log.R")) {
  pd <- utils::getParseData(parse(p, keep.source = TRUE)); hit <- pd[pd$token %in% c("PIPE", "'\\\\'"), ]
  if (nrow(hit)) bad <- c(bad, paste(p, hit$line1, collapse = "; "))
}
chk("AT40", "no |> and no \\(x) anywhere in the app code or this test (R 4.0 compatible)", length(bad) == 0L, paste(bad, collapse = " "))

write_results(file.path(OUT, "results.csv")); write_results(file.path(Sys.getenv("DTP_TEST_OUT", "test_output"), "at_v20_rcode_log_results.csv"))   # the copy tests/run_all.R reads
cat(sprintf("\nAT40: %d/%d checks pass\n", sum(AT$res$pass), nrow(AT$res)))
if (any(!AT$res$pass)) quit(status = 1)
