# Shared helpers for the acceptance-test scripts.
AT <- new.env(); AT$res <- data.frame(at = character(0), check = character(0), pass = logical(0), detail = character(0), stringsAsFactors = FALSE)
chk <- function(at, check, cond, detail = "") {
  ok <- isTRUE(tryCatch(cond, error = function(e) { detail <<- paste("ERROR:", conditionMessage(e)); FALSE }))
  AT$res[nrow(AT$res) + 1, ] <- list(at, check, ok, as.character(detail)[1])
  cat(sprintf("[%s] %-6s %s %s\n", if (ok) "PASS" else "FAIL", at, check, if (nzchar(detail)) paste0("(", detail, ")") else ""))
  invisible(ok)
}
try_chk <- function(at, check, expr) { r <- tryCatch(expr, error = function(e) structure(conditionMessage(e), class = "err")); if (inherits(r, "err")) chk(at, check, FALSE, paste("ERROR:", r)); invisible(r) }
load_app_code <- function(dir = ".") {
  for (f in c("glossary.R", "data_prep.R", "partition_sets.R", "engine.R", "metrics.R", "dominance.R", "regression_lmg.R", "profiler.R", "export.R", "samples.R", "ui_helpers.R", "ui_main.R", "server.R"))
    sys.source(file.path(dir, "R", f), envir = globalenv())
}
prep_for <- function(file, y, types = list(), levels = list()) {
  df <- clean_columns(read_data_file(file)); spec <- detect_column_types(df)
  for (nm in names(types)) { spec$assigned[spec$column == nm] <- types[[nm]]; if (spec$role[spec$column == nm] == "Ignore" && !grepl("ID|constant", spec$flags[spec$column == nm])) spec$role[spec$column == nm] <- "X" }
  prepare_model_data(df, spec, y, levels)
}
write_results <- function(file) { dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE); utils::write.csv(AT$res, file, row.names = FALSE) }
