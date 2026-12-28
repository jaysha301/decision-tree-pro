# Run every acceptance check.  Rscript tests/run_all.R [--update-docs]
# By default all output goes to test_output/ (gitignored), so a run never dirties tracked files.
# --update-docs writes docs/AT_RESULTS.md, docs/*.csv, docs/leak_check.log and screenshots/ for a release commit.
upd <- "--update-docs" %in% commandArgs(TRUE)
pt_now <- function() tryCatch(system("TZ=America/Los_Angeles date '+%Y-%m-%d %H:%M PT'", intern = TRUE)[1], error = function(e) format(Sys.time(), "%Y-%m-%d %H:%M"))
head_sha <- tryCatch(system("git rev-parse HEAD", intern = TRUE, ignore.stderr = TRUE)[1], error = function(e) "unknown")
load_avg <- tryCatch(system("cut -d' ' -f1-3 /proc/loadavg", intern = TRUE)[1], error = function(e) "")
cat(sprintf("HEAD=%s\nSTART=%s\nLOAD=%s\n", head_sha, pt_now(), load_avg)); flush.console()
OUT <- if (upd) "docs" else "test_output"; dir.create(OUT, showWarnings = FALSE)
Sys.setenv(DTP_TEST_OUT = OUT, DTP_SHOT_DIR = if (upd) "screenshots" else "test_output/screenshots", LEAK_LOG = file.path(OUT, "leak_check.log"))
CSVS <- c("at_engine_results.csv", "at_single_file_results.csv", "at_ui_results.csv", "at_v13_server_results.csv", "at_v13_ui_results.csv", "at_v14_algos_results.csv", "at_v14_ui_results.csv", "at_v14_explore_results.csv", "at_v14_autodash_results.csv", "at_v14_other_results.csv", "at_indirect_results.csv", "at_v15_indirect_ui_results.csv", "at_v20_rcode_log_results.csv", "at_v20_studio_ui_results.csv", "at_v20_predictive_results.csv", "at_v20_predictive_ui_results.csv", "at_v21_causal_forest_results.csv", "at_v21_what_if_results.csv", "at_v21_ai_studio_results.csv", "at_v22_ai_summary_results.csv", "at_v221_tree_color_results.csv", "at_at49_encoding_results.csv", "at_v222_fullscreen_results.csv", "at_v230_shap_project_results.csv")
# Remove old result files first, so a script that stops early can never be counted with stale results.
unlink(file.path(OUT, CSVS))
at0_expect <- list(
  "tests/test_engine_at.R" = list(csv = "at_engine_results.csv", min = 184L),
  "tests/test_single_file_at.R" = list(csv = "at_single_file_results.csv", min = 10L),
  "tests/test_ui_at.R" = list(csv = "at_ui_results.csv", min = 129L),
  "tests/test_v13_server.R" = list(csv = "at_v13_server_results.csv", min = 63L),
  "tests/test_v13_ui.R" = list(csv = "at_v13_ui_results.csv", min = 101L),
  "tests/test_v14_algos.R" = list(csv = "at_v14_algos_results.csv", min = 111L),
  "tests/test_v14_ui.R" = list(csv = "at_v14_ui_results.csv", min = 71L),
  "tests/test_v14_explore.R" = list(csv = "at_v14_explore_results.csv", min = 61L),
  "tests/test_v14_autodash.R" = list(csv = "at_v14_autodash_results.csv", min = 42L),
  "tests/test_v14_other.R" = list(csv = "at_v14_other_results.csv", min = 74L),
  "tests/test_indirect_effects.R" = list(csv = "at_indirect_results.csv", min = 42L),
  "tests/test_v15_indirect_ui.R" = list(csv = "at_v15_indirect_ui_results.csv", min = 20L),
  "tests/test_v20_rcode_log.R" = list(csv = "at_v20_rcode_log_results.csv", min = 19L),
  "tests/test_v20_studio_ui.R" = list(csv = "at_v20_studio_ui_results.csv", min = 51L),
  "tests/test_v20_predictive.R" = list(csv = "at_v20_predictive_results.csv", min = 44L),
  "tests/test_v20_predictive_ui.R" = list(csv = "at_v20_predictive_ui_results.csv", min = 28L),
  "tests/test_causal_forest.R" = list(csv = "at_v21_causal_forest_results.csv", min = 16L),
  "tests/test_what_if.R" = list(csv = "at_v21_what_if_results.csv", min = 15L),
  "tests/test_ai_studio.R" = list(csv = "at_v21_ai_studio_results.csv", min = 19L),
  "tests/test_ai_summary.R" = list(csv = "at_v22_ai_summary_results.csv", min = 20L),
  "tests/test_v221_tree_color.R" = list(csv = "at_v221_tree_color_results.csv", min = 14L),
  "tests/test_at49_encoding.R" = list(csv = "at_at49_encoding_results.csv", min = 12L),
  "tests/test_v222_fullscreen.R" = list(csv = "at_v222_fullscreen_results.csv", min = 55L),
  "tests/test_v230_shap_project.R" = list(csv = "at_v230_shap_project_results.csv", min = 53L)
)
run <- function(f) {
  cat("\n=====", f, "=====\n"); st <- system2("Rscript", f)
  ok_exit <- identical(as.integer(st), 0L)
  spec <- at0_expect[[f]]
  fcsv <- file.path(OUT, spec$csv)
  n <- if (file.exists(fcsv)) tryCatch(nrow(utils::read.csv(fcsv, stringsAsFactors = FALSE)), error = function(e) 0L) else 0L
  ok_csv <- file.exists(fcsv) && n >= spec$min
  rbind(
    data.frame(at = "AT0", check = paste(f, "ran to the end (exit status 0)"), pass = ok_exit, detail = paste("exit", st), stringsAsFactors = FALSE),
    data.frame(at = "AT0", check = paste(f, "wrote its results CSV with enough checks"), pass = ok_csv,
               detail = sprintf("%s: %s rows (min %s)%s", spec$csv, n, spec$min, if (file.exists(fcsv)) "" else "; missing"), stringsAsFactors = FALSE)
  )
}
runs <- rbind(run("tests/test_engine_at.R"), run("tests/test_single_file_at.R"), run("tests/test_ui_at.R"), run("tests/test_v13_server.R"), run("tests/test_v13_ui.R"), run("tests/test_v14_algos.R"), run("tests/test_v14_ui.R"), run("tests/test_v14_explore.R"), run("tests/test_v14_autodash.R"), run("tests/test_v14_other.R"), run("tests/test_indirect_effects.R"), run("tests/test_v15_indirect_ui.R"),
  run("tests/test_v20_rcode_log.R"), run("tests/test_v20_studio_ui.R"), run("tests/test_v20_predictive.R"), run("tests/test_v20_predictive_ui.R"), run("tests/test_causal_forest.R"), run("tests/test_what_if.R"), run("tests/test_ai_studio.R"), run("tests/test_ai_summary.R"), run("tests/test_v221_tree_color.R"), run("tests/test_at49_encoding.R"), run("tests/test_v222_fullscreen.R"), run("tests/test_v230_shap_project.R"))
lk <- system2("bash", "tools/leak_check.sh", stdout = TRUE); lk_pass <- grepl("PASS", lk[1])
res <- do.call(rbind, lapply(file.path(OUT, CSVS), function(f) if (file.exists(f)) read.csv(f, stringsAsFactors = FALSE)))
res <- rbind(runs, res, data.frame(at = "AT19", check = "tools/leak_check.sh passes on the tree and the history", pass = lk_pass, detail = file.path(OUT, "leak_check.log")))
title <- c(AT0 = "Test scripts complete", AT1 = "Any-Y routing", AT2 = "Type override", AT3 = "Edge-case file", AT4 = "Regression engine vs rpart", AT5 = "Classification G^2 / LogWorth",
  AT6 = "Ordinal vs nominal X", AT7 = "Interactive controls (desktop + phone)", AT8 = "Go (CV / Validation, Test untouched)", AT9 = "Partition tab", AT10 = "Reports per set",
  AT11 = "Scoring", AT12 = "Tree-variables model by Y type", AT13 = "Relative weights", AT14 = "Profiler", AT15 = "Labels and fallbacks", AT16 = "n and warnings",
  AT17 = "Theme and UX", AT18 = "Single file", AT19 = "Public repo and leak check", AT20 = "QA sign-off", AT21 = "Three deliverables", AT22 = "Tooltips + shared glossary", AT24 = "Hierarchical regression tab (v1.1)", AT25 = "Explore data tab (v1.1)", V12 = "Node menu, custom split and lock (v1.2)", V122 = "Manual splits kept by Go, menu and legend fixes (v1.2.2, v1.3 S10)",
  AT26 = "Bulk variable edits (v1.3)", AT27 = "R Code tab and reproduction by Rscript (v1.3)", AT28 = "Ordinal order inside Column roles (v1.3)", AT29 = "Light visual redesign and step navigation (v1.3)", AT34 = "Larger step tabs with local icons (v1.3.1)",
  AT30 = "Algorithm toggle and labels (v1.4)", AT31 = "Interactivity per algorithm (v1.4)", AT32 = "Switching algorithms keeps each tree (v1.4)", AT33 = "R Code follows the algorithm (v1.4)", AT35 = "Explore correlation views (v1.4)", AT36 = "Other methods: rule mining and SIRUS-style rules (v1.4)", AT37 = "Auto dashboard (v1.4)", AT38 = "Tab and step order follows the workflow (v1.4)", AT39 = "Indirect effects tab (v1.5)", AT40 = "Append-only R Code session log (v2.0)", AT41 = "Guided Studio theme, sidebar and landing (v2.0)", AT42 = "Predictive Modeling Studio (v2.0)", AT43 = "AI Studio (v2.1)", AT44 = "Causal Forest (v2.1)", AT45 = "Interactive What-If Simulator (v2.1)", AT46 = "AI Summary tab (v2.2)", AT47 = "Interactive Tree branch connector lines (v2.2.1)", AT48 = "Full-color small samples app-wide (v2.2.1)", AT50 = "Full-screen Interactive Tree builder (v2.2.2)", AT51 = "SHAP Explainability (v2.3.0)", AT52 = "Save and Reload Project (v2.3.0)", IE0 = "Indirect effects: packages", IE1 = "Indirect effects: data prep", IE2 = "Indirect effects: Sobel", IE3 = "Indirect effects: causal mediation", IE4 = "Indirect effects: path analysis", IE5 = "Indirect effects: diagram", IE6 = "Indirect effects: chart", IE7 = "Indirect effects: syntax and hygiene")
partial <- c(AT17 = "Lighthouse accessibility score not measured on the box.",
  AT18 = "Not run on a clean R 4.0.x install (box has R 4.5); syntax/package checks and tests 1/11/13 pass on the single file.",
  AT19 = "Local leak check on the tree and history; v1.3.2 is not pushed (push waits for QA sign-off and the owner).")
at_notes <- c(AT14 = "Server recompute is checked at 500 ms or less; browser round trip is checked at 1 s or less.")
pending <- c(AT20 = "v1.3.1 signed off and published at 7bfc76a; v1.3.2 waits for QA review.", AT21 = "v1.3.1 published; v1.3.2 push, tag and deploy wait for QA sign-off.")
lines <- c("# Acceptance test results (Decision Tree Pro v2.3.0)", "", paste0("Generated ", format(Sys.time(), "%Y-%m-%d %H:%M %Z"), " by tests/run_all.R."), "",
  "| AT | Test | Status | Checks passed | Notes |", "|---|---|---|---|---|")
for (a in names(title)) {
  r <- res[res$at == a, ]
  st <- if (a %in% names(pending)) "PENDING" else if (!nrow(r)) "NOT RUN" else if (all(r$pass)) (if (a %in% names(partial)) "PASS (local part)" else "PASS") else "FAIL"
  note <- c(if (a %in% names(at_notes)) at_notes[[a]], if (a %in% names(partial)) partial[[a]], if (a %in% names(pending)) pending[[a]], if (nrow(r) && !all(r$pass)) paste("Failed:", paste(r$check[!r$pass], collapse = "; ")))
  lines <- c(lines, sprintf("| %s | %s | %s | %s | %s |", a, title[[a]], st, if (nrow(r)) sprintf("%d/%d", sum(r$pass), nrow(r)) else "-", paste(note, collapse = " ")))
}
lines <- c(lines, "", "## All checks", "", "| AT | Check | Result | Detail |", "|---|---|---|---|",
  sprintf("| %s | %s | %s | %s |", res$at, gsub("\\|", "/", res$check), ifelse(res$pass, "PASS", "FAIL"), gsub("\\|", "/", substr(res$detail, 1, 160))))
writeLines(lines, file.path(OUT, "AT_RESULTS.md"))
nfail <- sum(!res$pass)
cat(sprintf("\nTOTAL: %d checks, %d pass, %d fail. Leak check: %s\n", nrow(res), sum(res$pass), nfail, if (lk_pass) "PASS" else "FAIL"))
exit <- if (nfail > 0L || !isTRUE(lk_pass)) 1L else 0L
cat(sprintf("EXIT:%s\nEND=%s\n", exit, pt_now())); flush.console()
if (exit) quit(status = exit)
