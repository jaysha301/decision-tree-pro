# Run every acceptance check and write docs/AT_RESULTS.md.  Rscript tests/run_all.R
run <- function(f) { cat("\n=====", f, "=====\n"); system2("Rscript", f) }
run("tests/test_engine_at.R"); run("tests/test_single_file_at.R"); run("tests/test_ui_at.R")
lk <- system2("bash", "tools/leak_check.sh", stdout = TRUE); lk_pass <- grepl("PASS", lk[1])
res <- do.call(rbind, lapply(c("docs/at_engine_results.csv", "docs/at_single_file_results.csv", "docs/at_ui_results.csv"), function(f) if (file.exists(f)) read.csv(f, stringsAsFactors = FALSE)))
res <- rbind(res, data.frame(at = "AT19", check = "tools/leak_check.sh passes on the tree and the history", pass = lk_pass, detail = "docs/leak_check.log"))
title <- c(AT1 = "Any-Y routing", AT2 = "Type override", AT3 = "Edge-case file", AT4 = "Regression engine vs rpart", AT5 = "Classification G^2 / LogWorth",
  AT6 = "Ordinal vs nominal X", AT7 = "Interactive controls (desktop + phone)", AT8 = "Go (CV / Validation, Test untouched)", AT9 = "Partition tab", AT10 = "Reports per set",
  AT11 = "Scoring", AT12 = "Tree-variables model by Y type", AT13 = "Relative weights", AT14 = "Profiler", AT15 = "Labels and fallbacks", AT16 = "n and warnings",
  AT17 = "Theme and UX", AT18 = "Single file", AT19 = "Public repo and leak check", AT20 = "QA sign-off", AT21 = "Three deliverables", AT22 = "Tooltips + shared glossary")
partial <- c(AT17 = "Lighthouse accessibility score not measured on the box.",
  AT18 = "Not run on a clean R 4.0.x install (box has R 4.5); syntax/package checks and tests 1/11/13 pass on the single file.",
  AT19 = "Local leak check only; the public repo does not exist yet (push waits for QA sign-off and the user). Current app repo untouched.")
pending <- c(AT20 = "Waiting for QA review.", AT21 = "Repo, shinyapps.io deploy and the e-mailed .txt wait for QA's sign-off and the user's confirmation.")
lines <- c("# Acceptance test results (Decision Tree Pro v1.0)", "", paste0("Generated ", format(Sys.time(), "%Y-%m-%d %H:%M %Z"), " by tests/run_all.R."), "",
  "| AT | Test | Status | Checks passed | Notes |", "|---|---|---|---|---|")
for (a in names(title)) {
  r <- res[res$at == a, ]
  st <- if (a %in% names(pending)) "PENDING" else if (!nrow(r)) "NOT RUN" else if (all(r$pass)) (if (a %in% names(partial)) "PASS (local part)" else "PASS") else "FAIL"
  note <- c(if (a %in% names(partial)) partial[[a]], if (a %in% names(pending)) pending[[a]], if (nrow(r) && !all(r$pass)) paste("Failed:", paste(r$check[!r$pass], collapse = "; ")))
  lines <- c(lines, sprintf("| %s | %s | %s | %s | %s |", a, title[[a]], st, if (nrow(r)) sprintf("%d/%d", sum(r$pass), nrow(r)) else "-", paste(note, collapse = " ")))
}
lines <- c(lines, "", "## All checks", "", "| AT | Check | Result | Detail |", "|---|---|---|---|",
  sprintf("| %s | %s | %s | %s |", res$at, gsub("\\|", "/", res$check), ifelse(res$pass, "PASS", "FAIL"), gsub("\\|", "/", substr(res$detail, 1, 160))))
writeLines(lines, "docs/AT_RESULTS.md")
cat(sprintf("\nTOTAL: %d checks, %d pass, %d fail. Leak check: %s\n", nrow(res), sum(res$pass), sum(!res$pass), if (lk_pass) "PASS" else "FAIL"))
