# v2.0 M3 (AT42): Predictive Modeling Studio engine, server wiring and R Code logging (no browser).
#   Rscript tests/test_v20_predictive.R
source("tests/at_lib.R"); suppressMessages({ library(shiny); library(magrittr) })
suppressMessages(load_app_code("."))
OUT <- Sys.getenv("DTP_TEST_OUT", "test_output"); dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
WD <- file.path(OUT, "predictive"); dir.create(WD, showWarnings = FALSE, recursive = TRUE); WD <- normalizePath(WD)
IBMF <- normalizePath("data/WA_Fn-UseC_-HR-Employee-Attrition.csv"); SCSV <- normalizePath("tests/fixtures/ibm_score_200.csv"); SXLSX <- normalizePath("tests/fixtures/ibm_score_60.xlsx")
T0 <- Sys.time()
fit4 <- function(p, s, ev = NULL) { ms <- list(); for (a in names(PM_ALGOS)) { m <- fit_predictive_model(p, s, a, event = ev); m$name <- paste0(PM_PREFIX[[a]], "_1"); ms[[m$name]] <- m }; ms }
save_plot <- function(g, f) { if (is.null(g)) return(FALSE); grDevices::png(file.path(WD, f), width = 900, height = 650, res = 96); on.exit(grDevices::dev.off()); print(g); TRUE }

# ---------- 1. binary classification: IBM HR Attrition, Training / Validation / Test ----------
pb <- prep_for(IBMF, "Attrition")
sb <- dtp_sets(make_partition(pb$data[[pb$y]], pb$tree_type, train = 0.6, valid = 0.2, test = 0.2, seed = 1))
chk("AT42", "xgboost loads and its major version is read cleanly (1.x and 2.x/3.x paths handled)", pm_has_xgb() && is.finite(pm_xgb_major()), paste("xgboost", utils::packageVersion("xgboost")))
mb <- try_chk("AT42", "binary: all 4 models fit on the Training rows", fit4(pb, sb, "Yes"))
evb <- lapply(mb, eval_predictive_model, threshold = 0.5)
auc <- sapply(evb, function(e) stats::setNames(e$table$AUC, e$table$Set))
chk("AT42", "binary: every model has AUC > 0.5 on Training, Validation and Test", all(dim(auc) == c(3L, 4L)) && all(auc > 0.5), paste(names(mb), apply(round(auc, 3), 2, paste, collapse = "/"), collapse = "; "))
chk("AT42", "binary: metrics (Accuracy, Precision, Recall, F1, Log-loss, Brier) for all 3 sets with n 882 / 294 / 294",
  all(vapply(evb, function(e) identical(e$table$Set, PM_SETS) && identical(as.integer(e$table$n), c(882L, 294L, 294L)) && all(is.finite(as.matrix(e$table[, c("Accuracy", "Precision", "Recall", "F1", "Log-loss", "Brier")]))), logical(1))))
chk("AT42", "binary: the AUC matches an independent Mann-Whitney count on Test (random forest)", {
  m <- mb$pred_rf_1; ix <- sb$Test; y <- m$y_obs[ix] == "Yes"; p <- m$pred[ix, "Yes"]; pp <- outer(p[y], p[!y], ">") + 0.5 * outer(p[y], p[!y], "==")
  abs(mean(pp) - evb$pred_rf_1$table$AUC[3]) < 1e-12 })
cms <- lapply(c(0.2, 0.5, 0.8), function(t) eval_predictive_model(mb$pred_xgb_1, t)$cm$Test)
flag <- vapply(cms, function(cm) sum(cm[, "Yes"]), 0)
chk("AT42", "binary: the thresholded confusion matrix changes as the threshold moves 0.2 -> 0.5 -> 0.8 (fewer rows flagged), total stays n",
  flag[1] > flag[2] && flag[2] > flag[3] && all(vapply(cms, sum, 0) == 294), paste("flagged", paste(flag, collapse = " > ")))
bt <- pm_best_threshold(mb$pred_rf_1, "f1"); by <- pm_best_threshold(mb$pred_rf_1, "youden")
chk("AT42", "binary: best-F1 and Youden thresholds are chosen on Validation, inside [0.05, 0.95]; asking for Test is refused",
  bt$set == "Validation" && by$set == "Validation" && bt$threshold >= 0.05 && bt$threshold <= 0.95 && inherits(try(pm_best_threshold(mb$pred_rf_1, "f1", set = "Test"), silent = TRUE), "try-error"),
  sprintf("F1 %.2f, Youden %.2f", bt$threshold, by$threshold))
chk("AT42", "binary: variable importance for every model (top predictor scaled to 100, OverTime in every top 10)",
  all(vapply(mb, function(m) nrow(m$importance) == length(pb$x_vars) && max(m$importance$Scaled) == 100 && "OverTime" %in% utils::head(m$importance$Variable, 10), logical(1))),
  paste(vapply(mb, function(m) m$importance$Variable[1], ""), collapse = ", "))
lb <- build_predictive_leaderboard(mb)
chk("AT42", "binary: the leaderboard lists 4 models ranked by Validation AUC (descending)", nrow(lb) == 4L && attr(lb, "rank_set") == "Validation" && !is.unsorted(rev(lb[["Validation AUC"]])) && identical(lb$Rank, 1:4),
  paste(lb$Model, round(lb[["Validation AUC"]], 3), collapse = " > "))
sb0 <- dtp_sets(make_partition(pb$data[[pb$y]], pb$tree_type, train = 0.7, valid = 0, test = 0.3, seed = 1))
lb0 <- build_predictive_leaderboard(list(a = fit_predictive_model(pb, sb0, "tree", event = "Yes"), b = fit_predictive_model(pb, sb0, "reg", event = "Yes")))
chk("AT42", "binary: with no Validation set the leaderboard ranks on Test", attr(lb0, "rank_set") == "Test" && !is.unsorted(rev(lb0[["Test AUC"]])))
chk("AT42", "binary: ROC, importance and leaderboard charts render", save_plot(pm_plot_roc(evb$pred_rf_1), "roc.png") && save_plot(pm_plot_importance(mb$pred_xgb_1), "importance.png") &&
  save_plot(pm_plot_leaderboard(lb), "leaderboard.png") && save_plot(pm_plot_roc_models(mb, "Validation"), "roc_models.png") && save_plot(pm_plot_roc(evb$pred_tree_1, compact = TRUE), "roc_phone.png"))
chk("AT42", "binary: the same seed gives the same random forest and XGBoost", identical(fit_predictive_model(pb, sb, "rf", event = "Yes")$pred, mb$pred_rf_1$pred) && identical(fit_predictive_model(pb, sb, "xgb", event = "Yes")$pred, mb$pred_xgb_1$pred))
cvm <- fit_predictive_model(pb, sb, "tree", event = "Yes", cv_k = 5)
chk("AT42", "binary: optional 5-fold cross-validation on Training gives 5 fold AUCs with a mean and SD", identical(cvm$cv$k, 5L) && length(cvm$cv$values) == 5L && all(is.finite(cvm$cv$values)) && is.finite(cvm$cv$sd), sprintf("%.3f +/- %.3f", cvm$cv$mean, cvm$cv$sd))

# ---------- 2. regression: IBM MonthlyIncome ----------
pr <- prep_for(IBMF, "MonthlyIncome")
sr <- dtp_sets(make_partition(pr$data[[pr$y]], pr$tree_type, train = 0.6, valid = 0.2, test = 0.2, seed = 1))
mr <- try_chk("AT42", "regression: all 4 models fit (random forest, XGBoost, decision tree, linear regression)", fit4(pr, sr))
evr <- lapply(mr, eval_predictive_model)
chk("AT42", "regression: RMSE, MAE, R-square and adjusted R-square on all 3 sets for every model", all(vapply(evr, function(e) identical(e$table$Set, PM_SETS) && all(is.finite(as.matrix(e$table[, c("RMSE", "MAE", "R-square", "Adj. R-square")]))), logical(1))))
chk("AT42", "regression: linear regression matches lm() on the Training rows (RMSE) and every model has Test R-square > 0.5", {
  d <- pm_prep_apply(mr$pred_reg_1$pp, pr$data[sr$Training, pr$x_vars]); d$y <- pr$data[[pr$y]][sr$Training]; f <- stats::lm(y ~ ., d)
  abs(sqrt(mean(stats::residuals(f)^2)) - evr$pred_reg_1$table$RMSE[1]) < 1e-6 && all(vapply(evr, function(e) e$table[["R-square"]][3] > 0.5, logical(1))) },
  paste(names(evr), vapply(evr, function(e) round(e$table[["R-square"]][3], 3), 0), collapse = "; "))
lbr <- build_predictive_leaderboard(mr)
chk("AT42", "regression: the leaderboard ranks by Validation RMSE (ascending)", attr(lbr, "primary") == "RMSE" && !is.unsorted(lbr[["Validation RMSE"]]), paste(lbr$Model, round(lbr[["Validation RMSE"]]), collapse = " < "))
chk("AT42", "regression: Predicted vs actual and Residual plots render for every model", all(vapply(names(mr), function(k) save_plot(pm_plot_pred_actual(mr[[k]]), paste0("pva_", k, ".png")) && save_plot(pm_plot_residuals(mr[[k]], compact = TRUE), paste0("resid_", k, ".png")), logical(1))))

# ---------- 3. multiclass: penguins species ----------
pg <- prep_for("data/penguins.csv", "species")
sg <- dtp_sets(make_partition(pg$data[[pg$y]], pg$tree_type, train = 0.6, valid = 0.2, test = 0.2, seed = 1))
mg <- try_chk("AT42", "multiclass: all 4 models fit (multinomial regression for 3 classes)", fit4(pg, sg))
chk("AT42", "multiclass: Accuracy, Macro-F1, Log-loss and a 3 x 3 confusion matrix on all sets; Test accuracy > 0.85",
  all(vapply(mg, function(m) { e <- eval_predictive_model(m); all(dim(e$cm$Test) == 3L) && all(is.finite(as.matrix(e$table[, c("Accuracy", "Macro-F1", "Log-loss")]))) && e$table$Accuracy[3] > 0.85 }, logical(1))) && mg$pred_reg_1$label == "Multinomial logistic regression")

# ---------- 4. score a new dataset ----------
ncsv <- clean_columns(read_data_file(SCSV)); nxl <- clean_columns(read_data_file(SXLSX))
for (k in c("pred_rf_1", "pred_xgb_1")) {
  s1 <- score_predictive_new_data(mb[[k]], ncsv); s2 <- score_predictive_new_data(mb[[k]], nxl); pc <- ".pred_prob_Yes"
  chk("AT42", sprintf("score (%s): a CSV of 200 rows gets .pred_class and .pred_prob_Yes in [0, 1], original columns kept", k),
    nrow(s1) == 200L && all(s1$.pred_class %in% c("No", "Yes")) && all(s1[[pc]] >= 0 & s1[[pc]] <= 1) && identical(names(s1)[seq_len(ncol(ncsv))], names(ncsv)) && attr(s1, "score_info")$n == 200L)
  chk("AT42", sprintf("score (%s): the Excel .xlsx copy of the first 60 rows gives the same probabilities as the CSV", k), nrow(s2) == 60L && max(abs(s2[[pc]] - s1[[pc]][1:60])) < 1e-12)
}
chk("AT42", "score: rows of the training file score exactly like the model's own predictions (same preprocessing)", {
  raw <- clean_columns(read_data_file(IBMF)); s <- score_predictive_new_data(mb$pred_xgb_1, raw[pb$kept, ])
  max(abs(s$.pred_prob_Yes - mb$pred_xgb_1$pred[, "Yes"])) < 1e-12 })
bad <- ncsv; bad$OverTime <- NULL
e1 <- tryCatch(score_predictive_new_data(mb$pred_rf_1, bad), error = function(e) conditionMessage(e))
chk("AT42", "score: a file missing a required predictor stops with a plain message naming the column", is.character(e1) && grepl("missing 1 required predictor column: OverTime", e1, fixed = TRUE), e1)
odd <- ncsv[1:20, ]; odd$JobRole[1] <- "Astronaut"; odd$Age[2:3] <- NA; odd$extra_col <- 1
s3 <- score_predictive_new_data(mb$pred_xgb_1, odd); i3 <- attr(s3, "score_info")
chk("AT42", "score: unseen levels and missing values are handled and reported; extra columns are kept but ignored", identical(unname(i3$unseen[["JobRole"]]), 1L) && identical(unname(i3$imputed[["Age"]]), 2L) && "extra_col" %in% i3$extra && all(is.finite(s3$.pred_prob_Yes)))
sr1 <- score_predictive_new_data(mr$pred_rf_1, ncsv[, setdiff(names(ncsv), "MonthlyIncome")][1:5, , drop = FALSE] %>% cbind(Attrition = "No"))
chk("AT42", "score: a regression model appends .pred_value", is.numeric(sr1$.pred_value) && all(is.finite(sr1$.pred_value)))

# ---------- 5. guards: logistic separation, low events, small groups ----------
set.seed(3); sep <- data.frame(x = c(rep("a", 50), rep("b", 50)), z = stats::rnorm(100), y = c(rep("No", 50), rep("Yes", 50)))
spec <- detect_column_types(sep); ps <- prepare_model_data(sep, spec, "y")
ss <- dtp_sets(make_partition(ps$data$y, ps$tree_type, train = 0.7, valid = 0, test = 0.3, seed = 1))
e2 <- tryCatch(fit_predictive_model(ps, ss, "reg", event = "Yes"), error = function(e) conditionMessage(e))
chk("AT42", "guard: logistic regression under perfect separation stops with a plain message (no silent estimates)", is.character(e2) && grepl("perfect separation on x", e2), substr(e2, 1, 90))
set.seed(4); le <- data.frame(a = stats::rnorm(60), b = stats::rnorm(60), y = c(rep("Yes", 13), rep("No", 47)))
pl <- prepare_model_data(le, detect_column_types(le), "y"); sl <- dtp_sets(make_partition(pl$data$y, pl$tree_type, train = 0.7, valid = 0, test = 0.3, seed = 1))
ml <- fit_predictive_model(pl, sl, "reg", event = "Yes")
chk("AT42", "guard: quasi-separation on a few category levels (IBM JobRole) is reported as a warning, not a stop", { w <- mb$pred_reg_1$warnings; inherits(mb$pred_reg_1, "dtp_pm") && any(grepl("quasi-separation", w) & grepl("JobRole", w)) }, paste(mb$pred_reg_1$warnings, collapse = " | "))
chk("AT42", "guard: a binary Y with few events gets a low-event warning", any(grepl("smaller class", ml$warnings)), paste(ml$warnings, collapse = " | "))
small <- NULL
SMALLF <- file.path(WD, "ibm_small_80.csv"); utils::write.csv(utils::read.csv(IBMF)[1:80, ], SMALLF, row.names = FALSE)
shiny::testServer(app_server, {
  session$setInputs(lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5, threshold = 0.5, include_probs = TRUE)
  session$setInputs(upload = data.frame(name = "ibm_small_80.csv", size = file.size(SMALLF), type = "text/csv", datapath = SMALLF, stringsAsFactors = FALSE))
  session$setInputs(y_var = "Attrition", event_level = "Yes")
  session$setInputs(part_mode = "random", test_pct = 20, add_valid = TRUE, valid_pct = 20, seed = 1, stratify = TRUE); session$setInputs(apply_part = 1)
  session$setInputs(tabs = "predictive", pm_section = "train", pm_algo = "tree", pm_tree_cp = 0.01, pm_tree_depth = 3, pm_tree_minbucket = 5, pm_cv = FALSE); session$setInputs(pm_fit = 1)
  small <<- list(head = output$pred_studio$html, take = output$pm_takeaway$html, n = vapply(sets(), length, 1L))
})
chk("AT42", "small sample: Validation and Test under 30 rows show the standard warning in the studio header and the takeaway",
  grepl("Very small group, results unreliable", small$head, fixed = TRUE) && grepl("Very small group, results unreliable", small$take, fixed = TRUE) && min(small$n[small$n > 0]) < 30, paste(small$n, collapse = "/"))

# ---------- 6. the app session: fits, leaderboard, threshold, scoring and the append-only R Code log (AT40) ----------
ses <- list()
shiny::testServer(app_server, {
  session$setInputs(lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5, threshold = 0.5, include_probs = TRUE)
  session$setInputs(upload = data.frame(name = "ibm.csv", size = file.size(IBMF), type = "text/csv", datapath = IBMF, stringsAsFactors = FALSE))
  session$setInputs(y_var = "Attrition", event_level = "Yes")
  session$setInputs(part_mode = "random", test_pct = 20, add_valid = TRUE, valid_pct = 20, seed = 1, stratify = TRUE); session$setInputs(apply_part = 1)
  session$setInputs(tabs = "predictive", pm_section = "train", pm_algo = "rf", pm_rf_trees = 300, pm_rf_mtry = 0, pm_rf_min_node = 0, pm_rf_imp = "permutation", pm_seed = 2026, pm_cv = FALSE, pm_cv_k = 5,
    pm_xgb_nrounds = 100, pm_xgb_depth = 3, pm_xgb_eta = 0.1, pm_xgb_subsample = 1, pm_tree_cp = 0.01, pm_tree_depth = 5, pm_tree_minbucket = 10)
  session$setInputs(pm_fit = 1); session$setInputs(pm_algo = "xgb"); session$setInputs(pm_fit = 2)
  session$setInputs(pm_algo = "rf", pm_rf_trees = 200); session$setInputs(pm_fit = 3)
  ses$names <<- names(pdx$res()); ses$kinds <<- vapply(rv$runlog, function(e) e$kind, ""); ses$seq <<- vapply(rv$runlog, function(e) e$seq, 1L)
  session$setInputs(pm_fit = 4)   # an immediate double click: no new run
  ses$n_after_dbl <<- length(rv$runlog)
  session$setInputs(pm_algo = "reg"); session$setInputs(pm_fit = 5)
  ses$take <<- output$pm_takeaway$html; ses$metrics <<- output$pm_metrics$html; ses$board <<- output$pm_board$html
  session$setInputs(pm_view = "pred_rf_1", pm_threshold = 0.2, pm_cm_set = "Test"); ses$cm2 <<- output$pm_cm$html; ses$kpi2 <<- output$pm_kpi$html
  session$setInputs(pm_threshold = 0.8); ses$cm8 <<- output$pm_cm$html
  session$setInputs(pm_thr_f1 = 1)
  session$setInputs(pm_inspect = "pred_xgb_1"); ses$sel <<- if (grepl("Takeaway \u00b7 pred_xgb_1", output$pm_takeaway$html, fixed = TRUE)) "pred_xgb_1" else "other"
  session$setInputs(pm_threshold = 0.5, pm_section = "score", pm_new_file = data.frame(name = "ibm_score_200.csv", size = file.size(SCSV), type = "text/csv", datapath = SCSV, stringsAsFactors = FALSE), pm_score_model = "pred_rf_2")
  ses$schema <<- output$pm_schema$html
  session$setInputs(pm_score_run = 1); ses$scored <<- output$pm_scored_head$html
  ses$dl <<- read.csv(output$pm_dl_scored, stringsAsFactors = FALSE)
  ses$auc_rf1 <<- eval_predictive_model(pdx$res()$pred_rf_1)$table$AUC; ses$auc_xgb1 <<- eval_predictive_model(pdx$res()$pred_xgb_1)$table$AUC
  ses$L <<- rcode_lines(); ses$done <<- !is.null(pdx$res())
  session$setInputs(test_pct = 30, add_valid = FALSE); session$setInputs(apply_part = 2)
  ses$after_part <<- list(models = length(pdx$res() %||% list()), pred = sum(vapply(rv$runlog, function(e) e$kind %in% RL_PRED_KINDS, logical(1))))
})
chk("AT42", "server: RF, XGBoost, RF again are kept as pred_rf_1, pred_xgb_1, pred_rf_2 in run order", identical(ses$names, c("pred_rf_1", "pred_xgb_1", "pred_rf_2")) && identical(ses$kinds[ses$kinds %in% RL_PRED_KINDS], c("pred_rf", "pred_xgb", "pred_rf")) && !is.unsorted(ses$seq), paste(ses$names, collapse = ", "))
chk("AT42", "server: an immediate double click on Fit adds no run", ses$n_after_dbl == length(ses$kinds))
chk("AT42", "server: the takeaway, metrics table (with n) and leaderboard render", grepl("pm_headline", ses$take) && grepl("Keep in mind", ses$take) && grepl("pm_metrics_table", ses$metrics) && grepl(">882<", ses$metrics) && grepl("pm_board_table", ses$board) && lengths(regmatches(ses$board, gregexpr("pm-inspect", ses$board))) >= 4L)
chk("AT42", "server: moving the threshold from 0.2 to 0.8 changes the confusion matrix and KPI strip", !identical(ses$cm2, ses$cm8) && grepl("data-threshold=\"0.20\"", ses$kpi2, fixed = TRUE))
chk("AT42", "server: Inspect on the leaderboard opens that model", identical(ses$sel, "pred_xgb_1"))
chk("AT42", "server: Score a new dataset checks the columns, scores 200 rows and the download has the prediction columns", grepl("pm_schema_ok", ses$schema) && grepl("Scored 200 rows", ses$scored) && nrow(ses$dl) == 200L && all(c(".pred_class", ".pred_prob_Yes") %in% names(ses$dl)))
chk("AT42", "server: the Predictive step tick is set after a fit", isTRUE(ses$done))
chk("AT42", "server: a new partition clears the fitted models and drops their R Code runs", ses$after_part$models == 0L && ses$after_part$pred == 0L)
L <- ses$L
pn <- grep("^pred_[a-z]+_[0-9]+ <- (pm|sc)$", L, value = TRUE)
chk("AT40", "R Code: every fit and the scoring run is its own numbered object, none overwritten (pred_rf_1, pred_xgb_1, pred_rf_2, pred_reg_1, pred_score_1)",
  identical(sub(" <- .*", "", pn), c("pred_rf_1", "pred_xgb_1", "pred_rf_2", "pred_reg_1", "pred_score_1")), paste(pn, collapse = " | "))
st <- grep("^# Step [0-9]+\\. Predictive", L, value = TRUE)
chk("AT40", "R Code: numbered step headers in run order, inside the workflow tab order", length(st) == 5L && grepl("Predictive model #1 \\(Random forest", st[1]) && grepl("Predictive model #2 \\(Random forest", st[3]) && grepl("Predictive scoring #1", st[5]) && rc_order_ok(L), paste(unique(rc_step_tabs(L)), collapse = ">"))
f <- file.path(WD, "session_predictive.R")
writeLines(c(L, "", "# ---- check: every numbered run object exists and matches the app ----",
  "need <- c('pred_rf_1', 'pred_xgb_1', 'pred_rf_2', 'pred_reg_1', 'pred_score_1'); miss <- need[!vapply(need, exists, logical(1))]; if (length(miss)) stop('missing: ', paste(miss, collapse = ', '))",
  sprintf("stopifnot(isTRUE(all.equal(eval_predictive_model(pred_rf_1)$table$AUC, %s, tolerance = 1e-10)), isTRUE(all.equal(eval_predictive_model(pred_xgb_1)$table$AUC, %s, tolerance = 1e-10)))", rc_lit(ses$auc_rf1), rc_lit(ses$auc_xgb1)),
  "stopifnot(pred_rf_1$params$num_trees == 300, pred_rf_2$params$num_trees == 200, nrow(pred_score_1) == 200)", "cat('ALL_PRED_OBJECTS_OK\\n')"), f)
old <- setwd(WD); t1 <- Sys.time(); status <- system2("Rscript", shQuote(f), env = c(paste0("DTP_DATA_FILE=", IBMF), paste0("DTP_PRED_SCORE_FILE=", SCSV)), stdout = "run.log", stderr = "run.log"); setwd(old)
lg <- readLines(file.path(WD, "run.log"))
chk("AT40", sprintf("R Code: the exported predictive session runs with Rscript (exit 0, %ss)", round(as.numeric(Sys.time() - t1, units = "secs"))), identical(as.integer(status), 0L), paste(utils::tail(lg, 3), collapse = " / "))
chk("AT40", "R Code: the script recreates every numbered model with the same AUCs as the app", any(grepl("ALL_PRED_OBJECTS_OK", lg)))

# ---------- 7. hygiene ----------
fs <- c("R/predictive.R", "R/ui_predictive.R", "R/server_predictive.R", "R/rcode.R", "R/ui_main.R", "app.R", "tests/test_v20_predictive.R", "tests/test_v20_predictive_ui.R")
bad <- character(0); for (p in fs[file.exists(fs)]) { pd <- utils::getParseData(parse(p, keep.source = TRUE)); if (any(pd$token %in% c("PIPE", "PLACEHOLDER", "'\\\\'"))) bad <- c(bad, p) }
chk("AT42", "no |> and no \\(x) in the predictive sources and tests (R 4.0 compatible)", !length(bad), paste(bad, collapse = ", "))
src <- paste(unlist(lapply(c(fs[1:3], "www/app.css"), readLines)), collapse = "\n")
chk("AT42", "predictive sources have no local paths, loopback address or email", !grepl(paste0("/work", "space|/ho", "me/|/t", "mp/|C:", "/|127[.]0[.]0", "[.]1|[A-Za-z0-9._-]+@[A-Za-z0-9.-]+[.][a-z]+"), src))
ul <- readLines("R/ui_predictive.R"); cl <- ul[grepl("(numericInput|radioButtons|selectInput|checkboxInput|fileInput|downloadButton)[(]", ul)]
html <- as.character(pm_studio_ui()); ids <- c("pm_section", "pm_algo", "pm_rf_trees", "pm_xgb_eta", "pm_tree_cp", "pm_seed", "pm_cv", "pm_new_file", "pm_score_model", "pm_score_run", "pm_fit", "pm_fit_all", "pm_dl_scored")
chk("AT42", "every studio control is wrapped with a glossary tooltip (tinput / pbtn) and the UI builds", length(cl) >= 7L && all(grepl("tinput[(]", cl)) && all(vapply(ids, function(id) grepl(sprintf('id="%s"', id), html, fixed = TRUE), logical(1))) && lengths(regmatches(html, gregexpr("gtip", html))) >= 30L)

write_results(file.path(OUT, "at_v20_predictive_results.csv"))
cat(sprintf("\nv20 predictive: %d checks, %d passed, %d failed (%.0f s)\n", nrow(AT$res), sum(AT$res$pass), sum(!AT$res$pass), as.numeric(Sys.time() - T0, units = "secs")))
if (any(!AT$res$pass)) quit(status = 1)
