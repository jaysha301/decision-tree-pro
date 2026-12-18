# Decision Tree Pro v2.1: AT45 Interactive What-If Simulator unit & R Code reproduction tests.
source("tests/at_lib.R")
for (f in c("glossary.R", "data_prep.R", "partition_sets.R", "engine.R", "algos.R", "metrics.R", "dominance.R",
            "regression_lmg.R", "hier.R", "indirect_effects.R", "predictive.R", "causal_forest.R", "what_if.R",
            "eda.R", "explore_plots.R", "autodash.R", "othermethods.R", "profiler.R", "export.R", "samples.R", "rcode.R", "ui_helpers.R")) {
  source(file.path("R", f))
}

ibm <- clean_columns(read_data_file("data/WA_Fn-UseC_-HR-Employee-Attrition.csv"))
spec0 <- detect_column_types(ibm)
spec <- spec0
spec <- spec_set_y(spec, "Attrition")
prep <- prepare_model_data(ibm, spec, "Attrition")
sets <- dtp_sets(make_partition(prep$data[[prep$y]], prep$tree_type, train = 0.70, valid = 0.15, test = 0.15, seed = 42L, stratify = TRUE))

# 1. Fit all 4 Predictive Modeling Studio models on binary Attrition
m_rf   <- fit_predictive_model(prep, sets, "rf",   list(num_trees = 100L, seed = 42L), event = "Yes"); m_rf$name <- "pred_rf_1"
m_xgb  <- fit_predictive_model(prep, sets, "xgb",  list(nrounds = 40L, max_depth = 3L, eta = 0.1, seed = 42L), event = "Yes"); m_xgb$name <- "pred_xgb_1"
m_tree <- fit_predictive_model(prep, sets, "tree", list(cp = 0.01, maxdepth = 5L, minbucket = 10L), event = "Yes"); m_tree$name <- "pred_tree_1"
m_reg  <- fit_predictive_model(prep, sets, "reg",  list(), event = "Yes"); m_reg$name <- "pred_reg_1"
models <- list(pred_rf_1 = m_rf, pred_xgb_1 = m_xgb, pred_tree_1 = m_tree, pred_reg_1 = m_reg)

# 2. Typical baseline & row baseline
typ <- wi_typical_baseline(m_rf, prep$data)
chk("AT45", "wi_typical_baseline returns 1-row data.frame covering all x_vars with no NAs",
    is.data.frame(typ) && nrow(typ) == 1L && all(m_rf$x_vars %in% names(typ)) && !anyNA(typ))

row1 <- wi_row_baseline(m_rf, prep$data, 1L)
chk("AT45", "wi_row_baseline extracts row 1 cleanly with matching values",
    is.data.frame(row1) && nrow(row1) == 1L && identical(row1$Age[1], prep$data$Age[1]))

# NA imputation in row baseline
na_df <- prep$data
na_df$Age[1] <- NA
row1_na <- wi_row_baseline(m_rf, na_df, 1L)
chk("AT45", "wi_row_baseline imputes missing X from Training typical profile and records imputed column",
    !is.na(row1_na$Age[1]) && "Age" %in% attr(row1_na, "imputed"))

# Searchable row choices
rch <- wi_row_choices(prep$data, max_rows = 50L)
chk("AT45", "wi_row_choices produces named searchable labels", length(rch) == 50L && all(grepl("^Row ", names(rch))))

# 3. Single-model and multi-model side-by-side simulation (classification)
sim_all <- wi_simulate(models, typ, overrides = list(OverTime = "Yes", MonthlyIncome = 2500), df = prep$data, small_n = 30L)
chk("AT45", "wi_simulate compares all 4 fitted models side by side",
    inherits(sim_all, "dtp_whatif") && nrow(sim_all$comparison) == 4L && identical(sim_all$comparison$Model, names(models)))
chk("AT45", "changed table tracks modified predictors accurately",
    nrow(sim_all$changed) >= 1L && "OverTime" %in% sim_all$changed$Variable)
chk("AT45", "Delta equals Simulated - Baseline for every binary model",
    all(abs((sim_all$comparison$Simulated - sim_all$comparison$Baseline) - sim_all$comparison$Delta) < 1e-12))
chk("AT45", "Training n is reported accurately",
    sim_all$n_train == length(sets$Training) && all(sim_all$comparison$n_train == length(sets$Training)))

# 4. Sparse and out-of-range input flagging
sim_oor <- wi_simulate(list(pred_rf_1 = m_rf), typ, overrides = list(Age = 999, Department = "UnseenDeptXYZ"), df = prep$data, small_n = 30L)
flag_kinds <- vapply(sim_oor$flags, function(f) f$kind, character(1))
chk("AT45", "out-of-range numeric and unseen categorical inputs are flagged",
    "out_of_range" %in% flag_kinds && "unseen" %in% flag_kinds, paste(flag_kinds, collapse = ","))

# Sparse categorical level (< 30 in Training)
st_all <- wi_predictor_stats(m_rf, prep$data)
sparse_var <- NULL; sparse_lv <- NULL
for (v in names(st_all)) {
  if (identical(st_all[[v]]$type, "categorical")) {
    sp <- names(st_all[[v]]$counts)[st_all[[v]]$counts > 0L & st_all[[v]]$counts < 30L]
    if (length(sp)) { sparse_var <- v; sparse_lv <- sp[1]; break }
  }
}
if (!is.null(sparse_var)) {
  ov_sp <- list(); ov_sp[[sparse_var]] <- sparse_lv
  sim_sp <- wi_simulate(list(pred_rf_1 = m_rf), typ, overrides = ov_sp, df = prep$data, small_n = 30L)
  sp_kinds <- vapply(sim_sp$flags, function(f) f$kind, character(1))
  chk("AT45", sprintf("sparse categorical level (%s=%s) triggers sparse flag", sparse_var, sparse_lv), "sparse" %in% sp_kinds)
}

# 5. Regression task (MonthlyIncome)
spec_r <- spec_set_y(spec, "MonthlyIncome")
prep_r <- prepare_model_data(ibm, spec_r, "MonthlyIncome")
sets_r <- dtp_sets(make_partition(prep_r$data[[prep_r$y]], prep_r$tree_type, train = 0.70, valid = 0.15, test = 0.15, seed = 42L, stratify = FALSE))
mr_rf  <- fit_predictive_model(prep_r, sets_r, "rf",  list(num_trees = 80L, seed = 42L)); mr_rf$name <- "pred_rf_1"
mr_reg <- fit_predictive_model(prep_r, sets_r, "reg", list()); mr_reg$name <- "pred_reg_1"
typ_r  <- wi_typical_baseline(mr_rf, prep_r$data)
sim_r  <- wi_simulate(list(pred_rf_1 = mr_rf, pred_reg_1 = mr_reg), typ_r, overrides = list(JobLevel = 5), df = prep_r$data, small_n = 30L)
chk("AT45", "regression What-If simulation compares RF and Linear Regression with finite numeric deltas",
    identical(sim_r$task, "regression") && nrow(sim_r$comparison) == 2L && all(is.finite(sim_r$comparison$Delta)) && all(sim_r$comparison$Delta > 0))

# 6. Comparison plot builds cleanly
p_cmp <- wi_plot_comparison(sim_all)
chk("AT45", "wi_plot_comparison returns a valid ggplot object", inherits(p_cmp, "ggplot"))

# 7. AT40 append-only R Code logging (whatif_1, whatif_2) and fresh-session reproduction
pm_code <- c(
  'pm <- fit_predictive_model(prep, sets, algo = "rf", params = list(num_trees = 80L, seed = 42L), event = event_level, cv_k = 0L)',
  "print(pm)"
)
wi_code1 <- wi_rcode_lines("pred_rf_1", "typical", NULL, list(OverTime = "Yes"), 30L)
wi_code2 <- wi_rcode_lines("pred_rf_1", "row", 5L, list(MonthlyIncome = 2500), 30L)
runlog <- list(
  list(seq = 1L, kind = "pred_rf", sub = "run1", title = "Predictive model", label = "Random forest", code = pm_code, result = "pm", at = "10:00:00"),
  list(seq = 2L, kind = "whatif",  sub = "run2", title = "What-If Scenario", label = "OverTime=Yes", code = wi_code1, result = "wi", at = "10:01:00"),
  list(seq = 3L, kind = "whatif",  sub = "run3", title = "What-If Scenario", label = "MonthlyIncome=2500", code = wi_code2, result = "wi", at = "10:02:00")
)
st <- list(
  src = list(kind = "upload", file = "data/WA_Fn-UseC_-HR-Employee-Attrition.csv", types = list(), levels = list()),
  dlog = list(),
  final = list(assigned = stats::setNames(spec0$assigned, spec0$column), role = stats::setNames(spec0$role, spec0$column)),
  y_var = "Attrition", event_level = "Yes", lump = FALSE,
  part = list(mode = "random", valid = 15, test = 15, seed = 42L, strat = TRUE),
  settings = list(criterion = "LogWorth", min_size = 30L, max_depth = 5L, min_logworth = 1.3, algorithm = "partition"),
  settings0 = list(criterion = "LogWorth", min_size = 30L, max_depth = 5L, min_logworth = 1.3, algorithm = "partition"),
  tlog = list(), threshold = 0.5, runlog = runlog
)
script <- rcode_build(st)
L <- readLines(textConnection(script))
chk("AT45", "AT40 R Code log emits numbered whatif_1 and whatif_2 objects",
    any(grepl("^whatif_1 <- wi", L)) && any(grepl("^whatif_2 <- wi", L)))

repro_env <- new.env(parent = globalenv())
Sys.setenv(DTP_DATA_FILE = normalizePath("data/WA_Fn-UseC_-HR-Employee-Attrition.csv"))
ok_exec <- tryCatch({ eval(parse(text = script), envir = repro_env); TRUE }, error = function(e) { message("Repro error: ", conditionMessage(e)); FALSE })
Sys.unsetenv("DTP_DATA_FILE")
chk("AT45", "exported R Code script executes cleanly and creates whatif_1 and whatif_2",
    ok_exec && inherits(repro_env$whatif_1, "dtp_whatif") && inherits(repro_env$whatif_2, "dtp_whatif"))

# 8. Verify Predictive Modeling Studio 'judge it on Test and Test' wording bug is fixed
sp_txt <- paste(readLines("R/server_predictive.R"), collapse = "\n")
chk("AT45", "Predictive Modeling Studio no longer contains 'judge it on %s and Test' bug",
    !grepl("judge it on %s and Test", sp_txt, fixed = TRUE))

write_results(file.path(Sys.getenv("DTP_TEST_OUT", "test_output"), "at_v21_what_if_results.csv"))
n_pass <- sum(AT$res$pass); n_fail <- sum(!AT$res$pass)
cat(sprintf("\nAT45 What-If Simulator: %d checks, %d passed, %d failed\n", nrow(AT$res), n_pass, n_fail))
if (n_fail > 0L) quit(status = 1L)
