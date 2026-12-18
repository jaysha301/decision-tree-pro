# Decision Tree Pro v2.1: AT44 Causal Forest unit & R Code reproduction tests.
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

# 1. Binary candidate & outcome candidate detection
w_cands <- cf_binary_candidates(prep$data)
y_cands <- cf_outcome_candidates(prep$data)
chk("AT44", "grf package is installed and available", cf_has_grf())
chk("AT44", "binary candidate detection finds OverTime and Attrition", all(c("OverTime", "Attrition") %in% w_cands))
chk("AT44", "outcome candidate detection finds Attrition (binary) and MonthlyIncome (numeric)", all(c("Attrition", "MonthlyIncome") %in% y_cands))

# 2. Binary W (OverTime) -> Binary Y (Attrition)
x_cols <- setdiff(prep$x_vars, c("OverTime", "Attrition"))
cf_bin <- fit_causal_forest(prep$data, y_col = "Attrition", w_col = "OverTime", x_cols = x_cols,
                            treated_level = "Yes", y_event_level = "Yes", num_trees = 400L, seed = 42L, small_n = 30L)
chk("AT44", "binary Y causal forest returns dtp_cf with finite ATE, SE, and 95% CI",
    inherits(cf_bin, "dtp_cf") && is.finite(cf_bin$ate) && is.finite(cf_bin$se) && cf_bin$se > 0 && cf_bin$ci_lo < cf_bin$ate && cf_bin$ci_hi > cf_bin$ate)
chk("AT44", "OverTime -> Attrition ATE is positive on IBM HR Attrition", cf_bin$ate > 0.05, sprintf("ATE=%.4f", cf_bin$ate))
chk("AT44", "complete-case n and arm counts match IBM HR Attrition (n=1470)",
    cf_bin$n_complete == 1470L && cf_bin$n_dropped == 0L && (cf_bin$n_treated + cf_bin$n_control) == 1470L)
chk("AT44", "CATE vector length equals complete-case n and has non-zero spread",
    length(cf_bin$cate) == cf_bin$n_complete && stats::sd(cf_bin$cate) > 0)
chk("AT44", "subgroup responsiveness table has 4 quartiles summing to n_complete with non-decreasing Mean_CATE",
    nrow(cf_bin$subgroups) == 4L && sum(cf_bin$subgroups$n) == cf_bin$n_complete && !is.unsorted(cf_bin$subgroups$Mean_CATE))
chk("AT44", "variable importance is aggregated back to original predictor names (no dummy '=' names)",
    nrow(cf_bin$importance) > 0L && all(cf_bin$importance$Variable %in% x_cols) && !any(grepl("=", cf_bin$importance$Variable, fixed = TRUE)) && abs(cf_bin$importance$Scaled[1] - 100) < 1e-6)

# 3. Binary W (OverTime) -> Numeric Y (MonthlyIncome)
x_inc <- setdiff(prep$x_vars, c("OverTime", "MonthlyIncome", "Attrition"))
cf_num <- fit_causal_forest(prep$data, y_col = "MonthlyIncome", w_col = "OverTime", x_cols = x_inc,
                            treated_level = "Yes", num_trees = 300L, seed = 42L, small_n = 30L)
chk("AT44", "numeric Y causal forest succeeds with y_type='numeric' and finite ATE/CI",
    inherits(cf_num, "dtp_cf") && identical(cf_num$y_type, "numeric") && is.finite(cf_num$ate) && is.finite(cf_num$ci_lo) && is.finite(cf_num$ci_hi))

# 4. Small-sample warning & never headlining small subgroups
small_df <- prep$data[seq_len(40L), , drop = FALSE]
cf_small <- fit_causal_forest(small_df, y_col = "Attrition", w_col = "OverTime", x_cols = c("Age", "MonthlyIncome", "JobSatisfaction"),
                              treated_level = "Yes", y_event_level = "Yes", num_trees = 200L, seed = 7L, small_n = 30L)
chk("AT44", "small dataset triggers small_flags and flags Small_Group on quartiles < 30",
    length(cf_small$small_flags) >= 1L && all(cf_small$subgroups$Small_Group) && is.null(cf_small$top_valid))

# 5. Missing values dropped cleanly with n_dropped reported
na_df <- prep$data[seq_len(200L), , drop = FALSE]
na_df$Age[1:15] <- NA
cf_na <- fit_causal_forest(na_df, y_col = "Attrition", w_col = "OverTime", x_cols = c("Age", "MonthlyIncome", "JobSatisfaction"),
                           treated_level = "Yes", y_event_level = "Yes", num_trees = 200L, seed = 42L, small_n = 30L)
chk("AT44", "complete-case filtering drops NAs and reports n_dropped accurately",
    cf_na$n_total == 200L && cf_na$n_complete == 185L && cf_na$n_dropped == 15L)

# 6. Invalid inputs rejected cleanly
err_same <- tryCatch({ fit_causal_forest(prep$data, "OverTime", "OverTime", c("Age")); FALSE }, error = function(e) grepl("different", conditionMessage(e), ignore.case = TRUE))
err_nonbin <- tryCatch({ fit_causal_forest(prep$data, "Attrition", "Department", c("Age")); FALSE }, error = function(e) grepl("2 distinct", conditionMessage(e), ignore.case = TRUE))
err_nox <- tryCatch({ fit_causal_forest(prep$data, "Attrition", "OverTime", character(0)); FALSE }, error = function(e) grepl("at least one covariate", conditionMessage(e), ignore.case = TRUE))
chk("AT44", "invalid inputs (Y==W, non-binary W, empty X) raise clear errors", err_same && err_nonbin && err_nox)

# 7. Plots render cleanly
p1 <- cf_plot_cate(cf_bin)
p2 <- cf_plot_importance(cf_bin)
chk("AT44", "CATE distribution and variable importance ggplot objects build cleanly",
    inherits(p1, "ggplot") && inherits(p2, "ggplot"))

# 7b. S1: Overlap / positivity violation -> automatic fallback to Overlap-weighted ATE (ATO) + warning
set.seed(123)
n_ov <- 400L
x1 <- stats::rnorm(n_ov)
x2 <- stats::rnorm(n_ov)
# Strong separation in W given X so W.hat approaches 0 and 1 and target.sample = "all" is non-finite
W_sep <- ifelse(x1 > 0, "Yes", "No")
Y_sep <- 1.5 * as.integer(W_sep == "Yes") + 0.8 * x1 + stats::rnorm(n_ov, sd = 0.5)
df_sep <- data.frame(Y = Y_sep, W = W_sep, x1 = x1, x2 = x2, stringsAsFactors = FALSE)
cf_sep <- fit_causal_forest(df_sep, y_col = "Y", w_col = "W", x_cols = c("x1", "x2"),
                            treated_level = "Yes", num_trees = 200L, seed = 42L, small_n = 30L)
chk("AT44", "strong separation triggers overlap fallback (ate_target=='overlap'), finite ATE/SE, and non-empty overlap_warning",
    identical(cf_sep$ate_target, "overlap") && is.finite(cf_sep$ate) && is.finite(cf_sep$se) &&
    cf_sep$n_extreme_propensity > 0L && !is.null(cf_sep$overlap_warning) && nzchar(cf_sep$overlap_warning),
    sprintf("target=%s ate=%.3f se=%.3f ext=%d", cf_sep$ate_target, cf_sep$ate, cf_sep$se, cf_sep$n_extreme_propensity))
p_ov <- cf_plot_cate(cf_sep)
code_ov <- cf_rcode_lines("Y", "W", c("x1", "x2"), "Yes", NULL, 200L, 42L, 30L, ate_target = cf_sep$ate_target)
chk("AT44", "overlap fallback labels ATO in CATE plot and R Code lines",
    inherits(p_ov, "ggplot") && grepl("Overlap-weighted ATE", p_ov$labels$title, fixed = TRUE) &&
    any(grepl("Overlap-weighted ATE", code_ov, fixed = TRUE)))

# 7c. M4: Heterogeneity calibration test (grf::test_calibration) returns finite het_p
chk("AT44", "het_p from grf::test_calibration is computed and finite in [0, 1]",
    is.finite(cf_bin$het_p) && cf_bin$het_p >= 0 && cf_bin$het_p <= 1,
    sprintf("het_p=%.4f", cf_bin$het_p))

# 8. AT40 append-only R Code logging (cf_1, cf_2) and fresh-session reproduction
code1 <- cf_rcode_lines("Attrition", "OverTime", c("Age", "MonthlyIncome", "JobSatisfaction"), "Yes", "Yes", 200L, 42L, 30L)
code2 <- cf_rcode_lines("MonthlyIncome", "OverTime", c("Age", "JobSatisfaction"), "Yes", NULL, 200L, 99L, 30L)
runlog <- list(
  list(seq = 1L, kind = "cf", sub = "run1", title = "Causal Forest", label = "OverTime -> Attrition", code = code1, result = "cf", at = "10:00:00"),
  list(seq = 2L, kind = "cf", sub = "run2", title = "Causal Forest", label = "OverTime -> MonthlyIncome", code = code2, result = "cf", at = "10:01:00")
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
chk("AT44", "AT40 R Code log emits numbered cf_1 and cf_2 objects",
    any(grepl("^cf_1 <- cf", L)) && any(grepl("^cf_2 <- cf", L)))

# Execute generated script in a clean R environment
repro_env <- new.env(parent = globalenv())
Sys.setenv(DTP_DATA_FILE = normalizePath("data/WA_Fn-UseC_-HR-Employee-Attrition.csv"))
ok_exec <- tryCatch({ eval(parse(text = script), envir = repro_env); TRUE }, error = function(e) { message("Repro error: ", conditionMessage(e)); FALSE })
Sys.unsetenv("DTP_DATA_FILE")
chk("AT44", "exported R Code script executes cleanly and creates cf_1 and cf_2",
    ok_exec && inherits(repro_env$cf_1, "dtp_cf") && inherits(repro_env$cf_2, "dtp_cf") && is.finite(repro_env$cf_1$ate) && is.finite(repro_env$cf_2$ate))

write_results(file.path(Sys.getenv("DTP_TEST_OUT", "test_output"), "at_v21_causal_forest_results.csv"))
n_pass <- sum(AT$res$pass); n_fail <- sum(!AT$res$pass)
cat(sprintf("\nAT44 Causal Forest: %d checks, %d passed, %d failed\n", nrow(AT$res), n_pass, n_fail))
if (n_fail > 0L) quit(status = 1L)
