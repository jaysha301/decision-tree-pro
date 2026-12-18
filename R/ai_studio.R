# Decision Tree Pro v2.1: AI Studio (AT43) — Talk to Your Data (querychat + DBI/RSQLite)
# and In-App AI Analyst (ellmer + shinychat).
# Supports OpenAI, Claude (Anthropic), and Snowflake Cortex (ellmer::chat_snowflake).
# R 4.0 syntax compatible (no |> or \(x)); optional packages guarded with requireNamespace().

AI_PROVIDERS <- c(
  "OpenAI" = "openai",
  "Claude (Anthropic)" = "anthropic",
  "Snowflake Cortex" = "snowflake"
)

AI_DEFAULT_MODELS <- c(
  openai    = "gpt-4.1-mini",
  anthropic = "claude-sonnet-4-20250514",
  snowflake = "claude-3-5-sonnet"
)

# ---------- package availability guards ----------
ai_has_db        <- function() requireNamespace("DBI", quietly = TRUE) && requireNamespace("RSQLite", quietly = TRUE)
ai_has_ellmer    <- function() requireNamespace("ellmer", quietly = TRUE)
ai_has_shinychat <- function() requireNamespace("shinychat", quietly = TRUE)
ai_has_querychat <- function() requireNamespace("querychat", quietly = TRUE) && ai_has_db()

ai_pkg_status <- function() {
  r_ok <- getRversion() >= "4.1.0"
  list(
    r_ok = r_ok,
    db = ai_has_db(),
    ellmer = ai_has_ellmer(),
    shinychat = ai_has_shinychat(),
    querychat = ai_has_querychat(),
    ready = ai_has_db() && ai_has_ellmer() && ai_has_shinychat()
  )
}

# ---------- provider & credential helpers (NEVER echo, log, or persist secrets) ----------
ai_env_status <- function(provider = c("openai", "anthropic", "snowflake")) {
  provider <- match.arg(provider)
  if (provider == "openai") {
    ok <- nzchar(Sys.getenv("OPENAI_API_KEY", ""))
    return(list(has_env = ok, env_var = "OPENAI_API_KEY",
                label = if (ok) "Using server environment key (OPENAI_API_KEY)" else "OPENAI_API_KEY not set on server"))
  }
  if (provider == "anthropic") {
    ok <- nzchar(Sys.getenv("ANTHROPIC_API_KEY", ""))
    return(list(has_env = ok, env_var = "ANTHROPIC_API_KEY",
                label = if (ok) "Using server environment key (ANTHROPIC_API_KEY)" else "ANTHROPIC_API_KEY not set on server"))
  }
  acct <- Sys.getenv("SNOWFLAKE_ACCOUNT", "")
  ok <- nzchar(acct)
  list(has_env = ok, env_var = "SNOWFLAKE_ACCOUNT",
       label = if (ok) "Using server Snowflake environment configuration" else "SNOWFLAKE_ACCOUNT not set on server")
}

ai_provider_ready <- function(provider, session_creds = list()) {
  provider <- match.arg(provider, choices = c("openai", "anthropic", "snowflake"))
  env <- ai_env_status(provider)
  if (isTRUE(env$has_env)) {
    return(list(ready = TRUE, source = "env", label = env$label))
  }
  sc <- session_creds %||% list()
  if (provider == "snowflake") {
    has_acct <- nzchar(trimws(sc$sf_account %||% ""))
    has_tok  <- nzchar(trimws(sc$api_key %||% ""))
    if (has_acct && has_tok) {
      return(list(ready = TRUE, source = "session", label = "Using session-only Snowflake Cortex credentials (in-memory)"))
    }
    return(list(ready = FALSE, source = "none", label = "No Snowflake account/token configured yet"))
  }
  if (nzchar(trimws(sc$api_key %||% ""))) {
    return(list(ready = TRUE, source = "session", label = "Using session-only API key (in-memory)"))
  }
  list(ready = FALSE, source = "none", label = "No API key configured yet")
}

# Build an ellmer Chat client for the chosen provider using env vars or session-only credentials.
ai_create_chat <- function(provider, model = NULL, system_prompt = NULL, session_creds = list()) {
  provider <- match.arg(provider, choices = c("openai", "anthropic", "snowflake"))
  if (!ai_has_ellmer()) stop("Install the ellmer package from CRAN (R >= 4.1) to use AI Studio: install.packages('ellmer').")
  st <- ai_provider_ready(provider, session_creds)
  if (!isTRUE(st$ready)) stop("Configure an API key or Snowflake Cortex connection first.")

  mdl <- trimws(as.character(model %||% ""))
  if (!nzchar(mdl)) mdl <- AI_DEFAULT_MODELS[[provider]]
  sc <- session_creds %||% list()

  if (provider == "openai") {
    if (identical(st$source, "session")) {
      key_val <- trimws(sc$api_key)
      return(ellmer::chat_openai(system_prompt = system_prompt, model = mdl, credentials = function() key_val, echo = "none"))
    }
    return(ellmer::chat_openai(system_prompt = system_prompt, model = mdl, echo = "none"))
  }
  if (provider == "anthropic") {
    if (identical(st$source, "session")) {
      key_val <- trimws(sc$api_key)
      return(ellmer::chat_anthropic(system_prompt = system_prompt, model = mdl, credentials = function() key_val, echo = "none"))
    }
    return(ellmer::chat_anthropic(system_prompt = system_prompt, model = mdl, echo = "none"))
  }
  # Snowflake Cortex: ellmer::chat_snowflake()
  if (identical(st$source, "session")) {
    acct_val <- trimws(sc$sf_account)
    tok_val  <- trimws(sc$api_key)
    return(ellmer::chat_snowflake(
      system_prompt = system_prompt,
      account = acct_val,
      model = mdl,
      credentials = function() list(Authorization = paste("Bearer", tok_val)),
      echo = "none"
    ))
  }
  ellmer::chat_snowflake(system_prompt = system_prompt, model = mdl, echo = "none")
}

# ---------- Talk to Your Data: SELECT-only SQL guard + RSQLite / querychat::DBISource ----------
ai_validate_sql <- function(sql) {
  if (is.null(sql) || !length(sql) || is.na(sql[1])) return(list(ok = FALSE, error = "Enter a SQL query first."))
  raw <- trimws(as.character(sql[1]))
  if (!nzchar(raw)) return(list(ok = FALSE, error = "Enter a SQL query first."))

  # Strip optional trailing semicolon; reject multiple statements
  clean <- sub(";\\s*$", "", raw)
  if (grepl(";", clean, fixed = TRUE)) {
    return(list(ok = FALSE, error = "Only a single read-only SELECT statement is allowed (no multiple statements)."))
  }

  # Remove SQL comments for keyword inspection
  no_cmt <- gsub("/\\*.*?\\*/", " ", clean, perl = TRUE)
  no_cmt <- gsub("--[^\\n]*", " ", no_cmt)
  no_cmt <- trimws(no_cmt)

  if (!grepl("^(SELECT|WITH)\\b", no_cmt, ignore.case = TRUE)) {
    return(list(ok = FALSE, error = "Only read-only SELECT (or WITH ... SELECT) queries are permitted."))
  }

  # Remove single-quoted string literals before scanning for forbidden keywords
  no_str <- gsub("'([^']|'')*'", "''", no_cmt)
  bad_kw <- c("DROP", "DELETE", "INSERT", "UPDATE", "ALTER", "CREATE", "REPLACE",
              "ATTACH", "DETACH", "PRAGMA", "VACUUM", "REINDEX", "TRIGGER",
              "EXEC", "EXECUTE", "LOAD_EXTENSION", "GRANT", "REVOKE")
  pat <- paste0("\\b(", paste(bad_kw, collapse = "|"), ")\\b")
  if (grepl(pat, no_str, ignore.case = TRUE)) {
    m <- regmatches(no_str, regexpr(pat, no_str, ignore.case = TRUE))
    return(list(ok = FALSE, error = sprintf("Read-only guard blocked unsafe SQL keyword: %s.", toupper(m))))
  }
  list(ok = TRUE, sql = clean)
}

# Extract SQL from an LLM response (fenced code block or raw SELECT/WITH statement).
ai_extract_sql <- function(text) {
  if (is.null(text) || !length(text)) return("")
  s <- paste(as.character(text), collapse = "\n")
  fence <- strrep("\x60", 3L)
  if (grepl(fence, s, fixed = TRUE)) {
    pat <- paste0(fence, "(?:sql|SQL)?\\s*\\n([\\s\\S]*?)", fence)
    m <- regmatches(s, regexpr(pat, s, perl = TRUE))
    if (length(m) && nzchar(m)) {
      s <- sub(paste0("^", fence, "(?:sql|SQL)?\\s*\\n"), "", m, perl = TRUE)
      s <- sub(paste0(fence, "\\s*$"), "", s, perl = TRUE)
    }
  }
  trimws(s)
}

# Open an in-memory SQLite table wrapped in querychat::DBISource when available.
ai_open_sqlite <- function(df, table_name = "active_data") {
  if (!ai_has_db()) stop("Install DBI and RSQLite from CRAN to query data with SQL.")
  if (is.null(df) || !is.data.frame(df)) stop("Load a dataset first.")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  df_db <- df
  for (cn in names(df_db)) {
    if (is.factor(df_db[[cn]])) df_db[[cn]] <- as.character(df_db[[cn]])
    else if (is.logical(df_db[[cn]])) df_db[[cn]] <- as.integer(df_db[[cn]])
  }
  DBI::dbWriteTable(con, table_name, df_db, overwrite = TRUE)
  src <- if (ai_has_querychat()) {
    tryCatch(querychat::DBISource$new(con, table_name), error = function(e) NULL)
  } else NULL
  list(con = con, table_name = table_name, source = src)
}

ai_close_sqlite <- function(handle) {
  if (is.null(handle)) return(invisible(NULL))
  if (!is.null(handle$source)) tryCatch(handle$source$cleanup(), error = function(e) NULL)
  if (!is.null(handle$con) && isTRUE(tryCatch(DBI::dbIsValid(handle$con), error = function(e) FALSE))) {
    tryCatch(DBI::dbDisconnect(handle$con), error = function(e) NULL)
  }
  invisible(NULL)
}

# Execute a validated read-only SQL query against df (using querychat::DBISource + RSQLite).
ai_run_sql <- function(df, sql, table_name = "active_data", small_n = 30L, max_rows = 5000L) {
  chk_sql <- ai_validate_sql(sql)
  if (!isTRUE(chk_sql$ok)) stop(chk_sql$error)
  h <- ai_open_sqlite(df, table_name = table_name)
  on.exit(ai_close_sqlite(h), add = TRUE)
  res <- if (!is.null(h$source)) {
    h$source$execute_query(chk_sql$sql)
  } else {
    DBI::dbGetQuery(h$con, chk_sql$sql)
  }
  if (!is.data.frame(res)) res <- as.data.frame(res, stringsAsFactors = FALSE)
  n_total <- nrow(res)
  truncated <- n_total > max_rows
  if (truncated) res <- utils::head(res, max_rows)
  small_n <- as.integer(max(5L, round(as.numeric(small_n %||% 30L))))
  is_agg_sql <- grepl("\\bGROUP\\s+BY\\b|\\bCOUNT\\s*\\(", chk_sql$sql, ignore.case = TRUE, perl = TRUE)
  is_agg_summary <- FALSE
  min_group_n <- NA_integer_
  total_group_n <- NA_integer_
  n_small_groups <- 0L
  is_small <- n_total < small_n
  if (is_agg_sql && nrow(res) > 0L) {
    lc_nms <- tolower(names(res))
    is_num <- vapply(res, function(v) is.numeric(v) || is.integer(v), logical(1))
    cnt_idx <- which((lc_nms %in% c("n", "cnt", "count", "row_count", "rows") | grepl("^count\\s*\\(", lc_nms, perl = TRUE)) & is_num)
    if (length(cnt_idx) > 0L) {
      cnt_vals <- suppressWarnings(as.numeric(res[[cnt_idx[1L]]]))
      cnt_vals <- cnt_vals[is.finite(cnt_vals)]
      if (length(cnt_vals) > 0L) {
        is_agg_summary <- TRUE
        min_group_n <- as.integer(min(cnt_vals))
        total_group_n <- as.integer(sum(cnt_vals))
        n_small_groups <- as.integer(sum(cnt_vals < small_n))
        is_small <- min_group_n < small_n
      }
    }
  }
  out <- list(
    sql = chk_sql$sql,
    table_name = table_name,
    data = res,
    n = as.integer(n_total),
    n_shown = as.integer(nrow(res)),
    truncated = truncated,
    small_n = small_n,
    is_agg_summary = is_agg_summary,
    min_group_n = min_group_n,
    total_group_n = total_group_n,
    n_small_groups = n_small_groups,
    is_small = is_small,
    cols = names(res),
    engine = if (!is.null(h$source)) paste0("querychat::DBISource (", h$source$get_db_type(), ")") else "DBI/RSQLite"
  )
  class(out) <- "dtp_ai_query"
  out
}

print.dtp_ai_query <- function(x, ...) {
  if (isTRUE(x$is_agg_summary)) {
    cat(sprintf("AI Studio SQL Query (%s) | %d summary group%s (total n = %d, min group n = %d)%s\n  SQL: %s\n",
                x$engine, x$n, if (x$n == 1L) "" else "s", x$total_group_n, x$min_group_n,
                if (isTRUE(x$is_small)) sprintf(" [WARNING: group n < %d]", x$small_n) else "",
                x$sql))
  } else {
    cat(sprintf("AI Studio SQL Query (%s) | n = %d row%s%s\n  SQL: %s\n",
                x$engine, x$n, if (x$n == 1L) "" else "s",
                if (isTRUE(x$is_small)) sprintf(" [WARNING: n < %d]", x$small_n) else "",
                x$sql))
  }
  print(utils::head(x$data, 10L), row.names = FALSE)
  invisible(x)
}

# Dataset-aware preset SQL queries so users can inspect & test SQL even before entering a key.
ai_preset_queries <- function(df, y_col = NULL, table_name = "active_data") {
  if (is.null(df) || !ncol(df)) return(list())
  q <- function(nm) paste0('"', gsub('"', '""', nm, fixed = TRUE), '"')
  nms <- names(df)
  cat_cols <- nms[vapply(df, function(v) is.factor(v) || is.character(v), logical(1))]
  num_cols <- nms[vapply(df, function(v) is.numeric(v) || is.integer(v), logical(1))]
  out <- list(
    list(label = "Preview first 15 rows", sql = sprintf("SELECT * FROM %s LIMIT 15", table_name))
  )
  if (!is.null(y_col) && y_col %in% nms) {
    if (y_col %in% cat_cols) {
      out[[length(out) + 1L]] <- list(
        label = sprintf("Outcome breakdown (%s)", y_col),
        sql = sprintf("SELECT %s, COUNT(*) AS n, ROUND(100.0 * COUNT(*) / (SELECT COUNT(*) FROM %s), 1) AS pct FROM %s GROUP BY %s ORDER BY n DESC",
                      q(y_col), table_name, table_name, q(y_col))
      )
    } else if (y_col %in% num_cols) {
      out[[length(out) + 1L]] <- list(
        label = sprintf("Summary of %s", y_col),
        sql = sprintf("SELECT COUNT(*) AS n, ROUND(AVG(%s), 2) AS mean_y, MIN(%s) AS min_y, MAX(%s) AS max_y FROM %s",
                      q(y_col), q(y_col), q(y_col), table_name)
      )
    }
  }
  grp_col <- setdiff(cat_cols, y_col %||% "")[1]
  num_col <- setdiff(num_cols, y_col %||% "")[1]
  if (!is.na(grp_col) && !is.na(num_col)) {
    out[[length(out) + 1L]] <- list(
      label = sprintf("Average %s by %s", num_col, grp_col),
      sql = sprintf("SELECT %s, COUNT(*) AS n, ROUND(AVG(%s), 2) AS avg_%s FROM %s GROUP BY %s ORDER BY n DESC",
                    q(grp_col), q(num_col), gsub("[^A-Za-z0-9_]", "_", num_col), table_name, q(grp_col))
    )
  }
  out
}

# Build a compact SQLite schema prompt for natural-language -> SQL translation.
ai_sql_system_prompt <- function(df, table_name = "active_data") {
  cols_desc <- vapply(names(df), function(cn) {
    v <- df[[cn]]
    tp <- if (is.numeric(v) || is.integer(v)) "NUMERIC" else "TEXT"
    u <- unique(v[!is.na(v)])
    ex <- if (tp == "TEXT" && length(u) <= 8L) paste0(" (values: ", paste(as.character(u), collapse = ", "), ")")
          else if (tp == "NUMERIC" && length(u) >= 2L) sprintf(" (range: %s to %s)", formatC(min(as.numeric(u)), format = "fg", digits = 4), formatC(max(as.numeric(u)), format = "fg", digits = 4))
          else ""
    sprintf('- "%s": %s%s', cn, tp, ex)
  }, character(1))
  paste(c(
    sprintf("You translate plain-English data questions into a single read-only SQLite SELECT query on table %s (%d rows).", table_name, nrow(df)),
    "Rules:",
    "1. Return ONLY a single valid SQLite SELECT (or WITH ... SELECT) query inside a sql code block. No prose.",
    "2. Always double-quote column names with spaces or mixed case.",
    "3. Include COUNT(*) AS n whenever grouping rows so sample sizes are visible.",
    "4. Never use DROP, DELETE, INSERT, UPDATE, ALTER, CREATE, ATTACH, or PRAGMA.",
    "",
    "Schema:",
    cols_desc
  ), collapse = "\n")
}

# Reproducible, key-free R Code lines for AT40 append-only session log (ai_query_1, ai_query_2, ...).
ai_query_rcode_lines <- function(sql, table_name = "active_data", small_n = 30L) {
  c(
    sprintf("aiq <- ai_run_sql(prep$data, sql = %s, table_name = %s, small_n = %s)",
            rc_lit(as.character(sql)), rc_lit(as.character(table_name)), rc_lit(as.integer(small_n))),
    "print(aiq)"
  )
}

# ---------- In-App AI Analyst: deterministic context builder & prompt chips ----------
ai_build_context <- function(prep = NULL, sets = NULL, tree = NULL, ctx = NULL,
                             pm_models = NULL, cf_res = NULL, row_idx = NULL,
                             dataset_name = NULL, small_n = 30L) {
  lines <- c("=== ACTIVE DECISION TREE PRO CONTEXT ===")
  if (is.null(prep) || is.null(prep$data)) {
    lines <- c(lines, "No dataset is loaded yet.")
    return(paste(lines, collapse = "\n"))
  }
  df <- prep$data
  ds_lbl <- if (!is.null(dataset_name) && nzchar(dataset_name)) dataset_name else "Active dataset"
  lines <- c(lines,
    sprintf("Dataset: %s | Total rows n = %d | Columns = %d | Outcome Y = %s (%s) | Predictors X = %d",
            ds_lbl, nrow(df), ncol(df), prep$y, prep$tree_type, length(prep$x_vars)))

  yv <- df[[prep$y]]
  if (is.factor(yv)) {
    tb <- table(yv)
    pct <- round(100 * as.numeric(tb) / sum(tb), 1)
    lines <- c(lines, paste0("Outcome classes: ", paste(sprintf("%s: %d (%.1f%%)", names(tb), as.integer(tb), pct), collapse = ", ")))
  } else if (is.numeric(yv)) {
    lines <- c(lines, sprintf("Outcome summary: mean = %.3g, median = %.3g, SD = %.3g, range = [%.3g, %.3g]",
                              mean(yv, na.rm = TRUE), stats::median(yv, na.rm = TRUE), stats::sd(yv, na.rm = TRUE),
                              min(yv, na.rm = TRUE), max(yv, na.rm = TRUE)))
  }

  if (!is.null(sets)) {
    sn_vec <- vapply(c("Training", "Validation", "Test"), function(k) length(sets[[k]]), integer(1))
    small_sets <- names(sn_vec)[sn_vec > 0L & sn_vec < small_n]
    lines <- c(lines, sprintf("Partition: Training n = %d, Validation n = %d, Test n = %d%s",
                              sn_vec[["Training"]], sn_vec[["Validation"]], sn_vec[["Test"]],
                              if (length(small_sets)) paste0(" [SMALL SAMPLE WARNING (<", small_n, "): ", paste(small_sets, collapse = ", "), "]") else ""))
  }

  if (!is.null(tree) && !is.null(ctx)) {
    ns <- tryCatch(n_splits(tree), error = function(e) 0L)
    if (ns > 0L) {
      sv <- tryCatch(tree_split_vars(tree), error = function(e) character(0))
      lines <- c(lines, sprintf("Active Interactive Tree: %d split%s; split variables: %s",
                                ns, if (ns == 1L) "" else "s", paste(sv, collapse = ", ")))
    } else {
      lines <- c(lines, "Active Interactive Tree: root node only (0 splits grown yet).")
    }
  }

  if (!is.null(pm_models) && length(pm_models)) {
    lines <- c(lines, "", "--- Predictive Modeling Studio Leaderboard ---")
    lb <- tryCatch(build_predictive_leaderboard(pm_models), error = function(e) NULL)
    if (!is.null(lb) && nrow(lb)) {
      for (i in seq_len(nrow(lb))) {
        r <- lb[i, , drop = FALSE]
        cols_keep <- intersect(c("Model", "Method", "Rank_on", "Training", "Validation", "Test", "AUC", "Accuracy", "F1", "Macro-F1", "RMSE", "R-square"), names(lb))
        vals <- vapply(cols_keep, function(k) {
          v <- r[[k]][1]
          if (is.numeric(v)) sprintf("%s=%.3f", k, v) else sprintf("%s=%s", k, as.character(v))
        }, character(1))
        lines <- c(lines, paste0("  ", i, ". ", paste(vals, collapse = " | ")))
      }
    }
  }

  if (!is.null(cf_res) && inherits(cf_res, "dtp_cf")) {
    lines <- c(lines, "", "--- Causal Forest (grf) ---",
      sprintf("Treatment W = %s (%s vs %s) -> Y = %s | complete-case n = %d (%d treated, %d control)",
              cf_res$w_col, cf_res$w_treated, cf_res$w_control, cf_res$y_col, cf_res$n_complete, cf_res$n_treated, cf_res$n_control),
      sprintf("Overall ATE = %s (95%% CI [%s, %s])",
              cf_fmt_eff(cf_res$ate, cf_res$y_type), cf_fmt_eff(cf_res$ci_lo, cf_res$y_type), cf_fmt_eff(cf_res$ci_hi, cf_res$y_type)))
    if (length(cf_res$small_flags)) lines <- c(lines, paste("Causal Forest small-sample warnings:", paste(cf_res$small_flags, collapse = "; ")))
  }

  if (!is.null(row_idx)) {
    idx <- suppressWarnings(as.integer(row_idx))
    if (length(idx) == 1L && !is.na(idx) && idx >= 1L && idx <= nrow(df)) {
      lines <- c(lines, "", sprintf("--- Selected Row #%d ---", idx))
      show_v <- unique(c(prep$y, utils::head(prep$x_vars, 12L)))
      show_v <- intersect(show_v, names(df))
      vals <- vapply(show_v, function(v) sprintf("%s=%s", v, as.character(df[[v]][idx])), character(1))
      lines <- c(lines, paste("Values:", paste(vals, collapse = ", ")))
      if (!is.null(pm_models) && length(pm_models)) {
        row_df <- wi_row_baseline(pm_models[[1]], df, idx)
        pr_lines <- vapply(names(pm_models), function(nm) {
          m <- pm_models[[nm]]
          p1 <- tryCatch(wi_predict_one(m, row_df), error = function(e) NULL)
          if (is.null(p1)) sprintf("%s: n/a", nm) else sprintf("%s (%s): %s", nm, m$label, p1$label)
        }, character(1))
        lines <- c(lines, paste("Model predictions:", paste(pr_lines, collapse = " | ")))
      }
    }
  }

  lines <- c(lines, "", sprintf("Standing statistical rule: Always cite n. Never headline any subgroup with n < %d ('Very small group, results unreliable').", as.integer(small_n)))
  paste(lines, collapse = "\n")
}

ai_prompt_chip <- function(kind = c("exec_takeaway", "explain_row", "compare_models", "next_steps"), row_idx = NULL) {
  kind <- match.arg(kind)
  switch(kind,
    exec_takeaway = paste(
      "Draft an executive takeaway grounded strictly in the active app context.",
      "Use this exact structure:",
      "1. **Executive Summary** (2-3 plain-language sentences with key numbers and n)",
      "2. **What** (what the data/models show, citing exact n and metrics)",
      "3. **So What** (why it matters for decisions)",
      "4. **Now What** (2-3 concrete, practical next actions)",
      "5. **Keep in mind** (short caveat noting associations vs. causation, any small groups with n < 30, and verifying against app tables)."
    ),
    explain_row = sprintf(
      "Explain the prediction for Row #%s in plain, non-technical language using the Selected Row section of the active context. Highlight which feature values stand out, how the fitted models compare (if multiple are fitted), and include a short 'Keep in mind' note that model predictions reflect historical patterns, not certainties.",
      if (!is.null(row_idx)) as.character(row_idx) else "1"
    ),
    compare_models = paste(
      "Compare the fitted models in the Predictive Modeling Studio leaderboard.",
      "Highlight the top-ranked model on Validation/Test, check for any large Training vs. Validation/Test overfitting gap, note Training/Validation/Test sample sizes (n), and list key caveats."
    ),
    next_steps = paste(
      "Based on what has been completed in the active context so far, suggest the 3 most useful next analysis steps in Decision Tree Pro (for example: growing the tree, fitting/comparing models in Predictive Modeling Studio, testing a What-If scenario, or running Causal Forest)."
    )
  )
}

ai_analyst_system_prompt <- function(context_text) {
  paste(c(
    "You are the In-App AI Analyst inside Decision Tree Pro.",
    "Rules:",
    "- Be concise, plain-language, and executive-ready (avoid unnecessary jargon).",
    "- Use ONLY the numbers, columns, and results present in the Active App Context below. Never invent numbers.",
    "- Always cite sample sizes (n) and never headline any subgroup with n < 30.",
    "- Distinguish predictive associations from causal claims.",
    "- Never ask for or echo API keys or credentials.",
    "",
    context_text
  ), collapse = "\n")
}
