# Shared helpers for the acceptance-test scripts.
AT <- new.env(); AT$res <- data.frame(at = character(0), check = character(0), pass = logical(0), detail = character(0), stringsAsFactors = FALSE)
chk <- function(at, check, cond, detail = "") {
  ok <- isTRUE(tryCatch(cond, error = function(e) { detail <<- paste("ERROR:", conditionMessage(e)); FALSE }))
  d <- if (length(detail) < 1L) "" else as.character(detail)[1]
  if (length(d) < 1L || is.na(d)) d <- ""
  AT$res[nrow(AT$res) + 1, ] <- list(at, check, ok, d)
  cat(sprintf("[%s] %-6s %s %s\n", if (ok) "PASS" else "FAIL", at, check, if (nzchar(d)) paste0("(", d, ")") else ""))
  invisible(ok)
}
try_chk <- function(at, check, expr) { r <- tryCatch(expr, error = function(e) structure(conditionMessage(e), class = "err")); if (inherits(r, "err")) chk(at, check, FALSE, paste("ERROR:", r)); invisible(r) }
load_app_code <- function(dir = ".") {
  src <- paste(readLines(file.path(dir, "app.R")), collapse = " ")   # same file list and order as app.R
  fl <- regmatches(src, gregexpr('"[A-Za-z_]+[.]R"', src))[[1]]
  for (f in gsub('"', "", fl))
    sys.source(file.path(dir, "R", f), envir = globalenv())
}
prep_for <- function(file, y, types = list(), levels = list()) {
  df <- clean_columns(read_data_file(file)); spec <- detect_column_types(df)
  for (nm in names(types)) { spec$assigned[spec$column == nm] <- types[[nm]]; if (spec$role[spec$column == nm] == "Ignore" && !grepl("ID|constant", spec$flags[spec$column == nm])) spec$role[spec$column == nm] <- "X" }
  prepare_model_data(df, spec, y, levels)
}
write_results <- function(file) { dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE); utils::write.csv(AT$res, file, row.names = FALSE) }
