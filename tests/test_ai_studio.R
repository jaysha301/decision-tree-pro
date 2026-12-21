# Decision Tree Pro v2.1: AT43 AI Studio unit, credential safety, SQL guard, and R Code reproduction tests.
source("tests/at_lib.R")
suppressMessages({ library(shiny); library(magrittr) })
suppressMessages(load_app_code("."))

# 1. Sidebar Group 6 (AI Studio), Group 7 (R Code & Help), and v2.1.0 version badge
chk("AT43", "NAV_GROUPS has 7 groups with Group 6 = AI Studio and Group 7 = R Code & Help",
    length(NAV_GROUPS) == 7L && identical(NAV_GROUPS[[6]]$label, "AI Studio") && identical(NAV_GROUPS[[7]]$label, "R Code & Help"))
chk("AT43", "TAB_ORDER includes ai_studio and ai_summary right before rcode and matches nav_tabs()",
    identical(TAB_ORDER, TAB_ORDER_EXPECTED) && identical(nav_tabs(), TAB_ORDER) && match("ai_studio", TAB_ORDER) == match("ai_summary", TAB_ORDER) - 1L && match("ai_summary", TAB_ORDER) == match("rcode", TAB_ORDER) - 1L)
desc_ver <- sub("^Version:\\s*", "", grep("^Version:", readLines("DESCRIPTION"), value = TRUE)[1])
chk("AT43", "APP_VERSION and DESCRIPTION are both 2.2.0", identical(APP_VERSION, "2.2.0") && identical(desc_ver, "2.2.0"))
ai_keys <- c("navg_ai", "tab_ai_studio", "ai_provider_card", "ai_provider", "ai_model", "ai_sf_account", "ai_api_key",
             "ai_cred_apply", "ai_cred_clear", "ai_setup_guide", "ai_section", "ai_talk_ask", "ai_nl_question",
             "ai_nl_run", "ai_sql_card", "ai_sql_text", "ai_sql_run", "ai_sql_result", "ai_dl_csv", "ai_privacy",
             "ai_chips", "ai_chip_exec", "ai_chip_models", "ai_chip_next", "ai_row_idx", "ai_chip_row",
             "ai_context_card", "ai_chat_card", "ai_privacy_analyst")
chk("AT43", "every AI Studio control and card has a glossary tooltip entry",
    all(vapply(ai_keys, function(k) nzchar(gloss(k)), logical(1))))

# 2. Provider config & credential safety (NEVER echo or leak secrets)
SENTINEL <- "SENTINEL_SECRET_KEY_NEVER_LEAK_999"
old_oai <- Sys.getenv("OPENAI_API_KEY", unset = NA_character_)
Sys.unsetenv("OPENAI_API_KEY")
st_none <- ai_provider_ready("openai", list(api_key = ""))
st_sess <- ai_provider_ready("openai", list(api_key = SENTINEL))
Sys.setenv(OPENAI_API_KEY = SENTINEL)
env_st  <- ai_env_status("openai")
st_env  <- ai_provider_ready("openai", list(api_key = ""))
if (is.na(old_oai)) Sys.unsetenv("OPENAI_API_KEY") else Sys.setenv(OPENAI_API_KEY = old_oai)

chk("AT43", "provider state transitions cleanly: none -> session -> env without echoing secret",
    !st_none$ready && identical(st_none$source, "none") &&
    st_sess$ready && identical(st_sess$source, "session") && !grepl(SENTINEL, st_sess$label, fixed = TRUE) &&
    env_st$has_env && !grepl(SENTINEL, env_st$label, fixed = TRUE) &&
    st_env$ready && identical(st_env$source, "env") && !grepl(SENTINEL, st_env$label, fixed = TRUE))

sf_none <- ai_provider_ready("snowflake", list(api_key = SENTINEL, sf_account = ""))
sf_sess <- ai_provider_ready("snowflake", list(api_key = SENTINEL, sf_account = "xy12345.us-east-1"))
chk("AT43", "Snowflake Cortex requires both account and token for session-only mode",
    !sf_none$ready && sf_sess$ready && identical(sf_sess$source, "session"))

# ellmer Chat object creation for all 3 providers (no live network call)
ch_oai <- tryCatch(ai_create_chat("openai", session_creds = list(api_key = SENTINEL)), error = function(e) e)
ch_ant <- tryCatch(ai_create_chat("anthropic", session_creds = list(api_key = SENTINEL)), error = function(e) e)
ch_sf  <- tryCatch(ai_create_chat("snowflake", session_creds = list(api_key = SENTINEL, sf_account = "xy12345.us-east-1")), error = function(e) e)
chk("AT43", "ai_create_chat constructs ellmer Chat clients for OpenAI, Claude, and Snowflake Cortex",
    !inherits(ch_oai, "error") && !inherits(ch_ant, "error") && !inherits(ch_sf, "error"))

# 2b. S2: Switching AI provider clears session-stored credentials so previous key is never sent to new provider
old_oai2 <- Sys.getenv("OPENAI_API_KEY", unset = NA_character_)
old_ant2 <- Sys.getenv("ANTHROPIC_API_KEY", unset = NA_character_)
Sys.unsetenv(c("OPENAI_API_KEY", "ANTHROPIC_API_KEY"))
s2_ok <- FALSE
tryCatch({
  rv_stub <- shiny::reactiveValues(raw = NULL, tree = NULL, runlog = list(), run_seq = 0L, file_name = NULL, sample_label = "IBM HR")
  srv_ret <- NULL
  srv_wrap <- function(input, output, session) {
    srv_ret <<- ai_studio_server(
      input, output, session,
      rv = rv_stub,
      prep_ok = shiny::reactive(NULL),
      sets = shiny::reactive(NULL),
      ctx = shiny::reactive(NULL),
      pdx = list(res = shiny::reactive(NULL)),
      cfx = list(res = shiny::reactive(NULL)),
      sn = shiny::reactive(30L)
    )
  }
  shiny::testServer(
    srv_wrap,
    {
      session$setInputs(ai_provider = "openai")
      session$setInputs(ai_api_key = SENTINEL, ai_sf_account = "")
      session$setInputs(ai_cred_apply = 1L)
      st1 <- srv_ret$prov_state()
      c1 <- srv_ret$creds()
      session$setInputs(ai_provider = "anthropic")
      st2 <- srv_ret$prov_state()
      c2 <- srv_ret$creds()
      s2_ok <<- isTRUE(st1$ready) && identical(c1$api_key, SENTINEL) &&
                !isTRUE(st2$ready) && identical(c2$api_key, "") && identical(c2$sf_account, "")
    }
  )
}, finally = {
  if (!is.na(old_oai2)) Sys.setenv(OPENAI_API_KEY = old_oai2)
  if (!is.na(old_ant2)) Sys.setenv(ANTHROPIC_API_KEY = old_ant2)
})
chk("AT43", "S2: switching provider clears session credentials so OpenAI key is never retained for Claude", s2_ok)

# 3. Talk to Your Data: SELECT-only SQL guard
chk("AT43", "SQL guard permits valid SELECT and WITH ... SELECT statements",
    isTRUE(ai_validate_sql("SELECT * FROM active_data LIMIT 10;")$ok) &&
    isTRUE(ai_validate_sql("WITH s AS (SELECT Department FROM active_data) SELECT Department, COUNT(*) AS n FROM s GROUP BY Department")$ok))

unsafe_sqls <- c(
  "DROP TABLE active_data",
  "DELETE FROM active_data WHERE Age > 30",
  "INSERT INTO active_data VALUES (1)",
  "UPDATE active_data SET Age = 0",
  "ALTER TABLE active_data ADD COLUMN x INT",
  "ATTACH DATABASE ':memory:' AS aux",
  "PRAGMA table_info(active_data)",
  "SELECT * FROM active_data; DROP TABLE active_data",
  ""
)
blocked_all <- all(vapply(unsafe_sqls, function(s) !isTRUE(ai_validate_sql(s)$ok), logical(1)))
chk("AT43", "SQL guard blocks DROP, DELETE, INSERT, UPDATE, ALTER, ATTACH, PRAGMA, multi-statement, and empty SQL", blocked_all)

# SQL extraction from fenced LLM response
fence <- strrep("\x60", 3L)
fenced_resp <- paste0(fence, "sql\nSELECT Department, COUNT(*) AS n FROM active_data GROUP BY Department\n", fence)
chk("AT43", "ai_extract_sql extracts clean SQL from fenced code block",
    identical(ai_extract_sql(fenced_resp), "SELECT Department, COUNT(*) AS n FROM active_data GROUP BY Department"))

# 4. Live execution via querychat::DBISource + RSQLite on IBM HR Attrition
ibm <- clean_columns(read_data_file("data/WA_Fn-UseC_-HR-Employee-Attrition.csv"))
spec0 <- detect_column_types(ibm)
spec <- spec_set_y(spec0, "Attrition")
prep <- prepare_model_data(ibm, spec, "Attrition")

q_big <- ai_run_sql(prep$data, "SELECT * FROM active_data LIMIT 50", small_n = 30L)
q_row_sml <- ai_run_sql(prep$data, "SELECT * FROM active_data LIMIT 10", small_n = 30L)
q_agg_ok <- ai_run_sql(prep$data, "SELECT Attrition, COUNT(*) AS n FROM active_data GROUP BY Attrition ORDER BY n DESC", small_n = 30L)
q_agg_sml <- ai_run_sql(prep$data, "SELECT JobRole, OverTime, COUNT(*) AS n FROM active_data GROUP BY JobRole, OverTime ORDER BY n ASC", small_n = 30L)
chk("AT43", "ai_run_sql executes via querychat::DBISource + RSQLite and reports n accurately",
    inherits(q_big, "dtp_ai_query") && q_big$n == 50L && !isTRUE(q_big$is_small) && !isTRUE(q_big$is_agg_summary) && grepl("DBISource", q_big$engine, fixed = TRUE))
chk("AT43", "ai_run_sql flags is_small = TRUE on row-level LIMIT 10 query",
    inherits(q_row_sml, "dtp_ai_query") && q_row_sml$n == 10L && !isTRUE(q_row_sml$is_agg_summary) && isTRUE(q_row_sml$is_small))
chk("AT43", "M3: 2-row GROUP BY with all groups n >= 30 does NOT falsely flag is_small",
    inherits(q_agg_ok, "dtp_ai_query") && q_agg_ok$n == 2L && isTRUE(q_agg_ok$is_agg_summary) &&
    q_agg_ok$min_group_n == 237L && q_agg_ok$total_group_n == 1470L && !isTRUE(q_agg_ok$is_small))
chk("AT43", "M3: GROUP BY with a small group (n < 30) DOES flag is_small = TRUE",
    inherits(q_agg_sml, "dtp_ai_query") && isTRUE(q_agg_sml$is_agg_summary) &&
    q_agg_sml$min_group_n < 30L && isTRUE(q_agg_sml$is_small))

ps <- ai_preset_queries(prep$data, y_col = "Attrition")
ps_ok <- length(ps) >= 3L && all(vapply(ps, function(p) inherits(ai_run_sql(prep$data, p$sql), "dtp_ai_query"), logical(1)))
chk("AT43", "dataset-aware preset SQL queries all execute cleanly", ps_ok)

# 5. AT40 append-only R Code logging (ai_query_1, ai_query_2) + ZERO secrets + fresh-session reproduction
c1 <- ai_query_rcode_lines("SELECT Department, COUNT(*) AS n FROM active_data GROUP BY Department", "active_data", 30L)
c2 <- ai_query_rcode_lines("SELECT OverTime, COUNT(*) AS n FROM active_data GROUP BY OverTime", "active_data", 30L)
runlog <- list(
  list(seq = 1L, kind = "ai_query", sub = "run1", title = "AI Studio SQL Query", label = "By Department", code = c1, result = "aiq", at = "10:00:00"),
  list(seq = 2L, kind = "ai_query", sub = "run2", title = "AI Studio SQL Query", label = "By OverTime",   code = c2, result = "aiq", at = "10:01:00")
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
chk("AT43", "AT40 R Code emits numbered ai_query_1 and ai_query_2 in workflow order with zero secrets",
    any(grepl("^ai_query_1 <- aiq", L)) && any(grepl("^ai_query_2 <- aiq", L)) &&
    rc_order_ok(L) && !any(grepl(SENTINEL, script, fixed = TRUE)) && !any(grepl("API_KEY|api_key", script)),
    sprintf("q1=%s q2=%s ord=%s tabs=%s", any(grepl("^ai_query_1 <- aiq", L)), any(grepl("^ai_query_2 <- aiq", L)), rc_order_ok(L), paste(rc_step_tabs(L), collapse=">")))

repro_env <- new.env(parent = globalenv())
Sys.setenv(DTP_DATA_FILE = normalizePath("data/WA_Fn-UseC_-HR-Employee-Attrition.csv"))
ok_exec <- tryCatch({ eval(parse(text = script), envir = repro_env); TRUE }, error = function(e) { message("Repro error: ", conditionMessage(e)); FALSE })
Sys.unsetenv("DTP_DATA_FILE")
chk("AT43", "exported R Code script executes cleanly in a fresh environment and creates ai_query_1 and ai_query_2",
    ok_exec && inherits(repro_env$ai_query_1, "dtp_ai_query") && inherits(repro_env$ai_query_2, "dtp_ai_query") &&
    repro_env$ai_query_1$n == 3L && repro_env$ai_query_2$n == 2L)

# 6. In-App AI Analyst context builder & prompt chips
sets <- dtp_sets(make_partition(prep$data[[prep$y]], prep$tree_type, train = 0.70, valid = 0.15, test = 0.15, seed = 42L, stratify = TRUE))
m_rf <- fit_predictive_model(prep, sets, "rf", list(num_trees = 60L, seed = 42L), event = "Yes"); m_rf$name <- "pred_rf_1"
cf_1 <- fit_causal_forest(prep$data, "Attrition", "OverTime", c("Age", "MonthlyIncome", "JobSatisfaction"), "Yes", "Yes", num_trees = 150L, seed = 42L)
ctx_txt <- ai_build_context(prep = prep, sets = sets, pm_models = list(pred_rf_1 = m_rf), cf_res = cf_1, row_idx = 1L, dataset_name = "IBM HR Attrition", small_n = 30L)

chk("AT43", "ai_build_context includes dataset n, partition sizes, predictive leaderboard, Causal Forest ATE, selected row, and zero secrets",
    grepl("IBM HR Attrition", ctx_txt, fixed = TRUE) &&
    grepl("Total rows n = 1470", ctx_txt, fixed = TRUE) &&
    grepl("Predictive Modeling Studio Leaderboard", ctx_txt, fixed = TRUE) &&
    grepl("Causal Forest (grf)", ctx_txt, fixed = TRUE) &&
    grepl("Selected Row #1", ctx_txt, fixed = TRUE) &&
    !grepl(SENTINEL, ctx_txt, fixed = TRUE))

p_exec <- ai_prompt_chip("exec_takeaway")
p_row  <- ai_prompt_chip("explain_row", row_idx = 7L)
p_cmp  <- ai_prompt_chip("compare_models")
p_nxt  <- ai_prompt_chip("next_steps")
chk("AT43", "Executive Takeaway chip enforces Executive Summary -> What / So What / Now What + Keep in mind",
    grepl("Executive Summary", p_exec, fixed = TRUE) && grepl("What", p_exec, fixed = TRUE) &&
    grepl("So What", p_exec, fixed = TRUE) && grepl("Now What", p_exec, fixed = TRUE) && grepl("Keep in mind", p_exec, fixed = TRUE))
chk("AT43", "Row explanation, model comparison, and next steps prompt chips build cleanly",
    grepl("Row #7", p_row, fixed = TRUE) && nzchar(p_cmp) && nzchar(p_nxt))

# 7. R 4.0 syntax compatibility check
r40_ok <- all(vapply(c("R/ai_studio.R", "R/ui_ai_studio.R", "R/server_ai_studio.R", "tests/test_ai_studio.R"), function(f) {
  pd <- utils::getParseData(parse(text = paste(readLines(f), collapse = "\n"), keep.source = TRUE))
  nrow(pd[pd$token %in% c("PIPE", "PIPEBIND", "'\\\\'"), ]) == 0L
}, logical(1)))
chk("AT43", "no |> or \\(x) in AI Studio sources or tests (R 4.0 compatible)", r40_ok)

write_results(file.path(Sys.getenv("DTP_TEST_OUT", "test_output"), "at_v21_ai_studio_results.csv"))
n_pass <- sum(AT$res$pass); n_fail <- sum(!AT$res$pass)
cat(sprintf("\nAT43 AI Studio: %d checks, %d passed, %d failed\n", nrow(AT$res), n_pass, n_fail))
if (n_fail > 0L) quit(status = 1L)
