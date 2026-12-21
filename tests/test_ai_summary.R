# Decision Tree Pro v2.2: AT46 AI Summary unit, collector, I/O prompt, key security, mocked OpenAI, and export tests.
source("tests/at_lib.R")
suppressMessages({ library(shiny); library(magrittr) })
suppressMessages(load_app_code("."))

# 1. Placement, Navigation, Version & Glossary Tooltips
g6 <- NAV_GROUPS[[6]]
g6_tabs <- vapply(g6$items, function(it) it$tab, character(1))
chk("AT46", "Group 6 (AI Studio) contains both ai_studio and ai_summary, keeping Group 7 as R Code & Help",
    length(NAV_GROUPS) == 7L && identical(g6$label, "AI Studio") && identical(g6_tabs, c("ai_studio", "ai_summary")) &&
      identical(NAV_GROUPS[[7]]$label, "R Code & Help"))
chk("AT46", "TAB_ORDER has 18 tabs with ai_summary right after ai_studio and matches nav_tabs()",
    length(TAB_ORDER) == 18L && identical(TAB_ORDER, TAB_ORDER_EXPECTED) && identical(nav_tabs(), TAB_ORDER) &&
      match("ai_summary", TAB_ORDER) == match("ai_studio", TAB_ORDER) + 1L)
desc_ver <- sub("^Version:\\s*", "", grep("^Version:", readLines("DESCRIPTION"), value = TRUE)[1])
chk("AT46", "APP_VERSION and DESCRIPTION are both 2.2.0", identical(APP_VERSION, "2.2.0") && identical(desc_ver, "2.2.0"))

ais_keys <- c("tab_ai_summary", "ais_key_card", "ais_api_key", "ais_key_apply", "ais_key_clear",
              "ais_model", "ais_custom_model", "ais_length", "ais_org_context",
              "ais_sections_card", "ais_sections", "ais_digest_preview", "ais_generate",
              "ais_setup_card", "ais_report_card", "ais_copy", "ais_dl_docx",
              "ais_dl_html", "ais_dl_md", "ais_privacy")
chk("AT46", "every AI Summary control, button, and card has a glossary tooltip entry",
    all(vapply(ais_keys, function(k) nzchar(gloss(k)), logical(1))))

ui_html <- as.character(ai_summary_ui())
chk("AT46", "ai_summary_ui() renders model/length controls, collapsible digest preview, and privacy note",
    grepl("ais_model", ui_html, fixed = TRUE) && grepl("ais_length", ui_html, fixed = TRUE) &&
      grepl("ais-digest-details", ui_html, fixed = TRUE) && grepl("ais-privacy-note", ui_html, fixed = TRUE))

# 2. Automatic Session Analysis Collector (completed vs unrun, n & n<30 flags, zero raw row PII)
df_ibm <- clean_columns(read_data_file("data/WA_Fn-UseC_-HR-Employee-Attrition.csv"))
spec0 <- spec_set_y(detect_column_types(df_ibm), "Attrition")
prep <- prepare_model_data(df_ibm, spec0, "Attrition")
# Inject a synthetic PII-like column in raw df to prove raw row values are never dumped into the digest
PII_SENTINEL <- "PRIVATE_EMP_SSN_999_88_7777"
prep_pii <- prep
prep_pii$data$EmployeeEmail <- paste0("user_", seq_len(nrow(prep_pii$data)), "@example.invalid")
prep_pii$data$EmployeeEmail[1] <- PII_SENTINEL
part_vec <- make_partition(prep$data[[prep$y]], prep$tree_type, train = 0.7, valid = 0.15, test = 0.15, seed = 1L, stratify = TRUE)
sets <- list(Training = which(part_vec == "Training"), Validation = which(part_vec == "Validation"), Test = which(part_vec == "Test"))
ctx <- make_ctx(prep, list(algorithm = "partition", criterion = "logworth", min_size = 5L, max_depth = 3L, min_logworth = 2, small_n = 30L))
tr <- new_tree(ctx, sets$Training)
tr <- split_best_leaf(tr, ctx)
tr <- split_best_leaf(tr, ctx)
sp_v <- unique(vapply(Filter(function(nd) !is.null(nd$split), tr$nodes), function(nd) nd$split$var, character(1)))
tv <- fit_tree_vars_model(prep, sets$Training, sp_v, event = levels(prep$data[[prep$y]])[2])
hb <- hier_fit(prep, list(sp_v, setdiff(prep$x_vars, sp_v)[1:2]), event = levels(prep$data[[prep$y]])[2])

sess <- ais_collect_session(
  prep = prep_pii, sets = sets, tree = tr, ctx = ctx,
  tv = tv, hier = hb, indirect = NULL,
  pm_models = NULL, cf_res = NULL, wi_res = NULL,
  om_rules = NULL, om_si = NULL, om_er = NULL, om_cmp = NULL,
  autodash = NULL, eda_df = prep$data, eda_visited = TRUE,
  dataset_name = "IBM HR Attrition", small_n = 30L
)
chk("AT46", "session collector detects exactly the 5 completed sections and skips all 6 unrun sections",
    identical(sess$completed_ids, c("data", "eda", "tree", "hier", "tv")) &&
      all(!vapply(c("indirect", "predictive", "causal", "whatif", "othermethods", "autodash"),
                  function(k) isTRUE(sess$sections[[k]]$completed), logical(1))),
    paste(sess$completed_ids, collapse = ","))
chk("AT46", "collected sections record exact n counts",
    identical(sess$sections$data$n, nrow(df_ibm)) &&
      identical(sess$sections$tree$n, length(sets$Training)) &&
      identical(sess$sections$tv$n, length(sets$Training)) &&
      identical(sess$sections$hier$n, nrow(df_ibm)))

dig_full <- ais_format_digest(sess)
chk("AT46", "formatted digest includes completed metrics, flags unrun tabs, and contains ZERO raw row PII",
    grepl("IBM HR Attrition", dig_full, fixed = TRUE) &&
      grepl("Unrun sections (DO NOT INVENT RESULTS FOR THESE)", dig_full, fixed = TRUE) &&
      grepl("Causal Forest", dig_full, fixed = TRUE) &&
      !grepl(PII_SENTINEL, dig_full, fixed = TRUE) &&
      grepl("zero raw row-level records", dig_full, fixed = TRUE))

dig_sub <- ais_format_digest(sess, include_ids = c("data", "tree"))
chk("AT46", "selective include_ids filters digest to chosen completed sections only",
    grepl("--- Interactive Decision Trees", dig_sub, fixed = TRUE) &&
      !grepl("--- Hierarchical Regression", dig_sub, fixed = TRUE))

# Small-sample flagging (n < 30)
prep_small <- prep
prep_small$data <- prep$data[1:20, , drop = FALSE]
sess_sm <- ais_collect_session(prep = prep_small, dataset_name = "Tiny Sample", small_n = 30L)
chk("AT46", "collector flags small-sample datasets when n < 30",
    isTRUE(sess_sm$sections$data$small_n_flag) &&
      grepl("SMALL-N WARNING", ais_format_digest(sess_sm), fixed = TRUE))

# 3. OpenAI Key Resolution & Security (env var, AI Summary key, AI Studio OpenAI reuse, Clear, zero leakage)
SENTINEL <- "sk-SENTINEL-OPENAI-KEY-NEVER-LEAK-4646"
old_oai <- Sys.getenv("OPENAI_API_KEY", unset = NA_character_)
Sys.unsetenv("OPENAI_API_KEY")

st_none <- ais_resolve_openai_key("", list(), "openai")
st_ais  <- ais_resolve_openai_key(SENTINEL, list(), "openai")
st_st   <- ais_resolve_openai_key("", list(api_key = SENTINEL), "openai")
st_anth <- ais_resolve_openai_key("", list(api_key = SENTINEL), "anthropic")

Sys.setenv(OPENAI_API_KEY = SENTINEL)
st_env <- ais_resolve_openai_key("", list(), "openai")
if (is.na(old_oai)) Sys.unsetenv("OPENAI_API_KEY") else Sys.setenv(OPENAI_API_KEY = old_oai)

chk("AT46", "key resolution handles none, AI Summary session key, AI Studio OpenAI reuse, and env var",
    !isTRUE(st_none$ready) && identical(st_ais$source, "ais_session") &&
      identical(st_st$source, "studio_session") && !isTRUE(st_anth$ready) &&
      identical(st_env$source, "env"))
chk("AT46", "key status labels never leak the API key value",
    !any(grepl(SENTINEL, c(st_none$label, st_ais$label, st_st$label, st_env$label), fixed = TRUE)))
chk("AT46", "custom model resolution works and falls back safely to gpt-4.1",
    identical(ais_resolve_model("gpt-4.1-mini"), "gpt-4.1-mini") &&
      identical(ais_resolve_model("__custom__", "o4-mini"), "o4-mini") &&
      identical(ais_resolve_model("__custom__", "   "), "gpt-4.1"))

# 4. I/O Psychology System Prompt & Executive Structure
p1 <- ais_system_prompt("1", org_context = "CHRO quarterly talent review", small_n = 30L)
p2 <- ais_system_prompt("2", small_n = 30L)
p3 <- ais_system_prompt("3", small_n = 30L)
chk("AT46", "system prompt enforces I/O psychology perspective (JD-R, justice, fit, work design, retention, contagion, validity)",
    grepl("Job Demands-Resources", p2, fixed = TRUE) &&
      grepl("organizational justice", p2, fixed = TRUE) &&
      grepl("person-job", p2, fixed = TRUE) &&
      grepl("work design", p2, fixed = TRUE) &&
      grepl("turnover contagion", p2, fixed = TRUE) &&
      grepl("measurement validity", p2, fixed = TRUE))
chk("AT46", "system prompt enforces all 4 executive sections, What/So What/Now What, and anti-hallucination rules",
    grepl("## 1. Executive Summary & Prioritized Recommendations", p2, fixed = TRUE) &&
      grepl("## 2. Overall Key Findings", p2, fixed = TRUE) &&
      grepl("## 3. Section-by-Section Findings", p2, fixed = TRUE) &&
      grepl("## 4. Keep in mind", p2, fixed = TRUE) &&
      grepl("What (Descriptive)", p2, fixed = TRUE) &&
      grepl("So What (Diagnostic)", p2, fixed = TRUE) &&
      grepl("Now What (Prescriptive)", p2, fixed = TRUE) &&
      grepl("NEVER fabricate dollar amounts", p2, fixed = TRUE))
chk("AT46", "1/2/3-page length presets and optional organization context are reflected in the prompt",
    grepl("450-650 words", p1, fixed = TRUE) && grepl("CHRO quarterly talent review", p1, fixed = TRUE) &&
      grepl("900-1,300 words", p2, fixed = TRUE) && grepl("1,400-1,950 words", p3, fixed = TRUE))

# 5. Mocked OpenAI Report Generation + Markdown/HTML/Word (.docx) Exports + R Code Logging
mock_md <- paste(c(
  "## 1. Executive Summary & Prioritized Recommendations",
  "",
  "Across the IBM HR Attrition dataset (n = 1,470), overtime workload and job role pressures emerge as the strongest correlates of employee turnover.",
  "",
  "1. **Rebalance Overtime Workload** — **Issue found:** Elevated attrition in high-overtime groups (n = 1,470). **I/O psychology principle:** Job Demands-Resources (JD-R) shows chronic demands without recovery drive burnout and exit. **Practical business impact:** Lowering unscheduled overtime improves retention and team continuity.",
  "",
  "## 2. Overall Key Findings",
  "",
  "- Converging evidence from Exploratory Analysis (n = 1,470) and Interactive Decision Trees highlights workload and tenure.",
  "- Small subgroups with n < 30 are flagged as exploratory and not headlined.",
  "",
  "## 3. Section-by-Section Findings",
  "",
  "### Interactive Decision Trees",
  "- **What (Descriptive):** Top split separates groups on the training sample.",
  "- **So What (Diagnostic):** Reflects workload strain under the Job Demands-Resources model.",
  "- **Now What (Prescriptive):** Audit shift scheduling and manager span of control.",
  "",
  "## 4. Keep in mind",
  "",
  "- Observational patterns show association, not guaranteed causation.",
  "- Subgroups with n < 30 are unreliable.",
  "- Only aggregated summaries (zero raw row-level PII) were sent to OpenAI; verify figures against Decision Tree Pro."
), collapse = "\n")

mock_called <- FALSE
mock_chat <- function(system_prompt, user_prompt, model) {
  mock_called <<- TRUE
  stopifnot(grepl("Job Demands-Resources", system_prompt, fixed = TRUE))
  stopifnot(grepl("IBM HR Attrition", user_prompt, fixed = TRUE))
  mock_md
}

gen <- ais_generate_report(
  digest_text = dig_full,
  included_labels = c("Data & Setup", "Interactive Decision Trees"),
  model = "gpt-4.1",
  length_pages = "2",
  org_context = "Executive HR Review",
  small_n = 30L,
  chat_fn = mock_chat
)
chk("AT46", "mocked OpenAI generation succeeds and returns structured 4-section executive Markdown",
    isTRUE(mock_called) && identical(gen$model, "gpt-4.1") &&
      grepl("## 1. Executive Summary & Prioritized Recommendations", gen$markdown, fixed = TRUE) &&
      grepl("## 4. Keep in mind", gen$markdown, fixed = TRUE))

html_doc <- ais_build_html_doc(gen$markdown, title = "Decision Tree Pro — Executive AI Summary", subtitle = "Dataset: IBM HR Attrition")
chk("AT46", "HTML export wraps Markdown in a crisp light-theme standalone executive HTML document",
    grepl("<!DOCTYPE html>", html_doc, fixed = TRUE) &&
      grepl("#F4F8FD", html_doc, fixed = TRUE) &&
      grepl("#1D4ED8", html_doc, fixed = TRUE) &&
      grepl("Executive Summary", html_doc, fixed = TRUE) &&
      !grepl(SENTINEL, html_doc, fixed = TRUE))

docx_path <- tempfile(fileext = ".docx")
ais_write_docx(gen$markdown, docx_path, title = "Decision Tree Pro — Executive AI Summary", subtitle = "Dataset: IBM HR Attrition")
zl <- zip::zip_list(docx_path)$filename
zip_ok <- file.exists(docx_path) && file.info(docx_path)$size > 1000 &&
  all(c("[Content_Types].xml", "_rels/.rels", "word/document.xml", "word/styles.xml", "word/_rels/document.xml.rels") %in% zl)
doc_xml_parsed <- if (zip_ok) {
  tryCatch({
    dd <- tempfile("ais_docx_verify_"); zip::unzip(docx_path, exdir = dd)
    d1 <- xml2::read_xml(file.path(dd, "word", "document.xml"))
    s1 <- xml2::read_xml(file.path(dd, "word", "styles.xml"))
    c1 <- xml2::read_xml(file.path(dd, "[Content_Types].xml"))
    ns <- xml2::xml_ns(d1)
    styles <- xml2::xml_attr(xml2::xml_find_all(d1, ".//w:pStyle", ns), "val")
    txt <- xml2::xml_text(d1)
    all(c("Title", "Heading2", "Heading3") %in% styles) &&
      grepl("Executive Summary", txt, fixed = TRUE) && grepl("Job Demands-Resources", txt, fixed = TRUE) &&
      grepl("Keep in mind", txt, fixed = TRUE) && !grepl(SENTINEL, txt, fixed = TRUE) &&
      inherits(s1, "xml_document") && inherits(c1, "xml_document")
  }, error = function(e) FALSE)
} else FALSE
chk("AT46", "Word (.docx) export: zip::zip_list() shows the OOXML parts and xml2::read_xml() parses document/styles/content types with headings and full report text",
    isTRUE(zip_ok) && isTRUE(doc_xml_parsed), paste(zl, collapse = ", "))
unlink(docx_path)

# 6. Key-free reproducible R Code snippet (AT40)
rc_snip <- gsub("<<N>>", "1", ais_rcode_snippet(model = "gpt-4.1", length_pages = "2", included_ids = c("data", "tree"), org_context = "HR Exec"))
rc_parsed <- tryCatch({ parse(text = rc_snip); TRUE }, error = function(e) FALSE)
chk("AT46", "R Code snippet is valid R 4.0 syntax, uses Sys.getenv('OPENAI_API_KEY'), and never leaks keys",
    isTRUE(rc_parsed) && grepl("Sys.getenv(\"OPENAI_API_KEY\")", rc_snip, fixed = TRUE) &&
      grepl("ellmer::chat_openai", rc_snip, fixed = TRUE) &&
      grepl("ai_summary_1", rc_snip, fixed = TRUE) &&
      !grepl(SENTINEL, rc_snip, fixed = TRUE))

# 7. R 4.0 syntax check across all new v2.2 files
r40_ok <- all(vapply(c("R/ai_summary.R", "R/ui_ai_summary.R", "R/server_ai_summary.R"), function(f) {
  pd <- utils::getParseData(parse(f, keep.source = TRUE))
  nrow(pd[pd$token %in% c("PIPE", "PIPEBIND", "'\\\\'"), ]) == 0L
}, logical(1)))
chk("AT46", "all new v2.2 R files are strictly R 4.0 syntax compatible (no |> or \\(x))", isTRUE(r40_ok))


# 8. M3: real-object integration tests for all 11 collectors (classification + regression), plus M1, M2, M4
bad_txt <- function(x) any(grepl("(^|[^A-Za-z])(NA|n/a|NaN|NULL)([^A-Za-z]|$)", x))
sec_lines <- function(sess, id) paste(sess$sections[[id]]$lines %||% character(0), collapse = "\n")
collect_safe <- function(...) tryCatch(ais_collect_session(...), error = function(e) structure(list(msg = conditionMessage(e)), class = "collect_err"))

ev <- levels(prep$data[[prep$y]])[2]
ie_real <- run_indirect_effects(prep$data, x = "Age", mediators = "MonthlyIncome", y = "Attrition", method = "lavaan", y_event = ev)
pm_real <- list()
for (a in c("rf", "reg")) pm_real[[a]] <- fit_predictive_model(prep, sets, a, event = ev)
cf_real <- fit_causal_forest(prep$data, y_col = prep$y, w_col = "OverTime", x_cols = setdiff(prep$x_vars, "OverTime"), y_event_level = ev)
wi_real <- wi_simulate(pm_real, wi_typical_baseline(pm_real[[1]], prep$data), list(OverTime = "Yes", DistanceFromHome = 999), df = prep$data)
om_real <- om_rules(prep$data, prep$y, prep$x_vars, rows = sets$Training, focus = ev)
ad_real <- autodash_prepare(prep$data, prep$y, prep$x_vars, prep$tree_type, class = ev, fit_rows = sets$Training, obs_rows = sets$Training[1:3])
ad_wrapped <- list(ad = ad_real, url = "x", file = "y", mb = 1)

all11 <- collect_safe(prep = prep, sets = sets, tree = tr, ctx = ctx, tv = tv, hier = hb, indirect = ie_real,
                      pm_models = pm_real, cf_res = cf_real, wi_res = wi_real, om_rules = om_real,
                      autodash = ad_wrapped, eda_df = prep$data, eda_visited = TRUE, dataset_name = "IBM HR Attrition", small_n = 30L)
chk("AT46", "M3 real objects: collector runs all 11 sections from real engine outputs without crashing",
    !inherits(all11, "collect_err") && identical(all11$completed_ids, AIS_SECTION_META$id),
    if (inherits(all11, "collect_err")) all11$msg else paste(all11$completed_ids, collapse = ","))

if (!inherits(all11, "collect_err")) {
  L <- vapply(AIS_SECTION_META$id, function(id) sec_lines(all11, id), character(1))
  chk("AT46", "M3 real objects: no section digest prints NA, n/a, NaN, or NULL",
      !any(vapply(L, bad_txt, logical(1))), paste(names(L)[vapply(L, bad_txt, logical(1))], collapse = ","))
  n_of <- function(id) all11$sections[[id]]$n
  chk("AT46", "M3 real objects: every section records the exact engine n",
      identical(n_of("data"), 1470L) && identical(n_of("eda"), 1470L) && identical(n_of("tree"), length(sets$Training)) &&
        identical(n_of("hier"), as.integer(hb$n)) && identical(n_of("tv"), as.integer(tv$fit$N)) &&
        identical(n_of("indirect"), as.integer(ie_real$n_complete)) && identical(n_of("predictive"), as.integer(pm_real[[1]]$n[["Training"]])) &&
        identical(n_of("causal"), as.integer(cf_real$n_complete)) && identical(n_of("whatif"), as.integer(wi_real$n_train)) &&
        identical(n_of("othermethods"), as.integer(attr(om_real, "info")$N)) && identical(n_of("autodash"), as.integer(ad_real$n_fit)),
      paste(vapply(AIS_SECTION_META$id, function(id) paste0(id, "=", n_of(id)), character(1)), collapse = " "))

  tl <- L[["tree"]]
  chk("AT46", "M3 tree collector: leaf rules with event rates and Training/Validation/Test metrics from set_metrics()",
      grepl("Highest-rate reliable leaf", tl, fixed = TRUE) && grepl("Training metrics", tl, fixed = TRUE) && grepl("Test metrics", tl, fixed = TRUE))

  hl <- L[["hier"]]
  hb_mcf <- hb$steps[["McFadden change"]][2]; hb_p <- hb$steps[["p (change)"]][2]
  chk("AT46", "M3 hierarchical (logistic): reads McFadden, McFadden change, and p (change) from real hier_fit() steps",
      grepl(sprintf("McFadden change=%.3f", hb_mcf), hl, fixed = TRUE) && grepl("LR p (change)=", hl, fixed = TRUE) && is.finite(hb_p), hl)

  il <- L[["indirect"]]
  pct_real <- ie_real$decomp$pct[ie_real$decomp$kind == "indirect_total"][1]
  est_real <- ie_real$decomp$estimate[ie_real$decomp$kind == "indirect_total"][1]
  chk("AT46", "B2 indirect collector: labels from indirect$labels, estimates from decomp$estimate, pct kept on the 0-100 scale",
      is.finite(pct_real) && grepl("X = Age -> M = MonthlyIncome -> Y = Attrition", il, fixed = TRUE) &&
        grepl(sprintf("(%.1f%% of total effect)", pct_real), il, fixed = TRUE) &&
        grepl(sprintf("estimate=%.4f", est_real), il, fixed = TRUE) && pct_real > 1 && pct_real < 100 &&
        !grepl(sprintf("%.1f%% of total", 100 * pct_real), il, fixed = TRUE), il)

  pl <- L[["predictive"]]
  lb_real <- build_predictive_leaderboard(pm_real)
  chk("AT46", "S1 predictive collector: training n from m$n[['Training']] and leaderboard from build_predictive_leaderboard()",
      grepl("Training n = 1,029", pl, fixed = TRUE) && grepl("Leaderboard (ranked on", pl, fixed = TRUE) &&
        grepl(sprintf("Validation AUC=%.3f", lb_real[["Validation AUC"]][1]), pl, fixed = TRUE) && grepl("n Test=220", pl, fixed = TRUE), pl)

  cl <- L[["causal"]]
  chk("AT46", "B1 causal forest collector: Mean_CATE subgroups, cf importance, and Overall ATE label on a real dtp_cf",
      grepl("Overall ATE = ", cl, fixed = TRUE) && grepl("mean CATE=", cl, fixed = TRUE) &&
        grepl(cf_fmt_eff(cf_real$subgroups$Mean_CATE[1], cf_real$y_type), cl, fixed = TRUE) &&
        grepl(cf_real$importance$Variable[1], cl, fixed = TRUE) && grepl("Top heterogeneity drivers", cl, fixed = TRUE), cl)

  wl <- L[["whatif"]]
  chk("AT46", "S2 What-If collector: comparison labels, changed inputs, and extrapolation flags from real wi_simulate()",
      grepl(sprintf("baseline %s -> scenario %s (change: %s)", wi_real$comparison$Baseline_Label[1], wi_real$comparison$Simulated_Label[1], wi_real$comparison$Delta_Label[1]), wl, fixed = TRUE) &&
        grepl("Changed inputs: DistanceFromHome: 7 -> 999; OverTime: No -> Yes", wl, fixed = TRUE) &&
        grepl("outside the Training range", wl, fixed = TRUE), wl)

  ol <- L[["othermethods"]]
  chk("AT46", "M3 discovery collector: rule count and top rules with n from real om_rules()",
      grepl(sprintf("Rule discovery: %d rules found.", nrow(om_real)), ol, fixed = TRUE) && grepl("Top rule 1:", ol, fixed = TRUE), ol)

  al <- L[["autodash"]]
  chk("AT46", "S4 Auto Dashboard collector: unwraps adx$res()$ad and reads target Y and n_fit",
      grepl("target Y = Attrition = Yes", al, fixed = TRUE) && grepl(sprintf("n = %s", format(ad_real$n_fit, big.mark = ",")), al, fixed = TRUE) &&
        grepl("Out-of-bag AUC=", al, fixed = TRUE), al)
  ad_un <- collect_safe(autodash = ad_real)
  chk("AT46", "S4 Auto Dashboard collector: unwrapped autodash object gives the same summary",
      !inherits(ad_un, "collect_err") && identical(ad_un$sections$autodash$lines, all11$sections$autodash$lines))
} else {
  for (nm in c("no NA", "exact n", "tree", "hier", "indirect", "predictive", "causal", "whatif", "discovery", "autodash wrapped", "autodash unwrapped"))
    chk("AT46", paste("M3 real objects:", nm), FALSE, "collector crashed")
}

# Overlap fallback: ATO label and overlap warning
set.seed(123)
n_ov <- 400L
x1 <- stats::rnorm(n_ov); x2 <- stats::rnorm(n_ov)
W_sep <- ifelse(x1 > 0, "Yes", "No")
df_sep <- data.frame(Y = 1.5 * as.integer(W_sep == "Yes") + 0.8 * x1 + stats::rnorm(n_ov, sd = 0.5), W = W_sep, x1 = x1, x2 = x2, stringsAsFactors = FALSE)
cf_sep <- fit_causal_forest(df_sep, y_col = "Y", w_col = "W", x_cols = c("x1", "x2"), treated_level = "Yes", num_trees = 200L, seed = 42L, small_n = 30L)
s_sep <- collect_safe(cf_res = cf_sep)
sep_l <- if (inherits(s_sep, "collect_err")) s_sep$msg else sec_lines(s_sep, "causal")
chk("AT46", "B1 causal forest collector: overlap fallback is labelled Overlap-weighted ATE (ATO) and includes overlap_warning",
    identical(cf_sep$ate_target, "overlap") && grepl("Overlap-weighted ATE (ATO) = ", sep_l, fixed = TRUE) &&
      !grepl("Overall ATE", sep_l, fixed = TRUE) && grepl("Overlap caveat:", sep_l, fixed = TRUE) && !bad_txt(sep_l), sep_l)

# Regression Y: linear hierarchical regression columns and regression tree leaves
df_r <- clean_columns(read_data_file("data/WA_Fn-UseC_-HR-Employee-Attrition.csv"))
prep_r <- prepare_model_data(df_r, spec_set_y(detect_column_types(df_r), "MonthlyIncome"), "MonthlyIncome")
pv_r <- make_partition(prep_r$data[[prep_r$y]], prep_r$tree_type, train = 0.7, valid = 0.15, test = 0.15, seed = 1L, stratify = FALSE)
sets_r <- list(Training = which(pv_r == "Training"), Validation = which(pv_r == "Validation"), Test = which(pv_r == "Test"))
ctx_r <- make_ctx(prep_r, list(algorithm = "partition", criterion = "logworth", min_size = 5L, max_depth = 3L, min_logworth = 2, small_n = 30L))
tr_r <- split_best_leaf(split_best_leaf(new_tree(ctx_r, sets_r$Training), ctx_r), ctx_r)
hier_r <- hier_fit(prep_r, list("JobLevel", c("TotalWorkingYears", "Age")))
cf_r2 <- fit_causal_forest(prep_r$data, y_col = "MonthlyIncome", w_col = "OverTime", x_cols = setdiff(prep_r$x_vars, "OverTime"))
pm_r2 <- list(rf = fit_predictive_model(prep_r, sets_r, "rf"))
ad_r2 <- autodash_prepare(prep_r$data, prep_r$y, prep_r$x_vars, prep_r$tree_type, fit_rows = sets_r$Training, obs_rows = sets_r$Training[1:2])
reg11 <- collect_safe(prep = prep_r, sets = sets_r, tree = tr_r, ctx = ctx_r, hier = hier_r, pm_models = pm_r2, cf_res = cf_r2,
                      autodash = list(ad = ad_r2), dataset_name = "IBM HR (MonthlyIncome)", small_n = 30L)
if (!inherits(reg11, "collect_err")) {
  Lr <- vapply(reg11$completed_ids, function(id) sec_lines(reg11, id), character(1))
  hr_l <- sec_lines(reg11, "hier")
  chk("AT46", "S3 hierarchical (linear): reads R-square, R-square change, and p (change) from real hier_fit() steps",
      grepl(sprintf("R2=%.3f, R2 change=%.3f", hier_r$steps[["R-square"]][2], hier_r$steps[["R-square change"]][2]), hr_l, fixed = TRUE) &&
        grepl("p (change)=", hr_l, fixed = TRUE), hr_l)
  chk("AT46", "M3 regression objects: tree leaf means, regression metrics, and no NA/n/a in any completed section",
      grepl("Highest-mean reliable leaf", sec_lines(reg11, "tree"), fixed = TRUE) && grepl("R2=", sec_lines(reg11, "tree"), fixed = TRUE) &&
        grepl("Heterogeneity caveat:", sec_lines(reg11, "causal"), fixed = TRUE) == !is.null(cf_r2$het_warning) &&
        !any(vapply(Lr, bad_txt, logical(1))), paste(names(Lr)[vapply(Lr, bad_txt, logical(1))], collapse = ","))
} else {
  chk("AT46", "S3 hierarchical (linear): reads R-square columns", FALSE, reg11$msg)
  chk("AT46", "M3 regression objects", FALSE, reg11$msg)
}

# M1: no stray space before the period in the skipped note
srv_src <- readLines("R/server_ai_summary.R")
chk("AT46", "M1 skipped-sections note has no stray space before the period",
    any(grepl('paste0(paste(unrun_lbls, collapse = ", "), ".")', srv_src, fixed = TRUE)) &&
      !any(grepl('; "), ".")', srv_src, fixed = TRUE)))

# M2: Clear explains when AI Summary keeps using the AI Studio key
m2_srv <- NULL; m2_try <- tryCatch({
  m2_wrap <- function(input, output, session) {
    ai_summary_server(input, output, session, rv = shiny::reactiveValues(visited = list()), prep_ok = function() NULL,
      sets = function() NULL, ctx = function() NULL, hx = list(), ixs = list(), pdx = list(), wix = list(), cfx = list(),
      omx = list(), adx = list(), aix = list(creds = function() list(api_key = SENTINEL)), sn = function() 30L)
  }
  shiny::testServer(m2_wrap, {
    session$setInputs(ai_provider = "openai")
    session$setInputs(ais_key_clear = 1)
    m2_srv <<- list(msg = paste(as.character(output$ais_key_msg), collapse = " "), status = paste(as.character(output$ais_key_status), collapse = " "))
  })
}, error = function(e) list(msg = conditionMessage(e), src = "error"))
chk("AT46", "M2 Clear on AI Summary explains that the AI Studio OpenAI key is still reused",
    grepl("Reusing session-only OpenAI key from AI Studio", m2_srv$status %||% "", fixed = TRUE) && grepl("AI Studio", m2_srv$msg %||% "", fixed = TRUE) && grepl("still ready", m2_srv$msg %||% "", fixed = TRUE), m2_srv$msg %||% "")

# M4: org_context with quotes, backslashes, and newlines is escaped and the snippet parses
ctx_hard <- "Q4 \"retention\" review\nsecond line \\ end"
sn_hard <- gsub("<<N>>", "1", ais_rcode_snippet(model = "gpt-4.1", length_pages = "2", included_ids = "data", org_context = ctx_hard), fixed = TRUE)
pe <- tryCatch(parse(text = sn_hard), error = function(e) e)
roundtrip <- if (!inherits(pe, "error")) {
  txt <- vapply(pe, function(x) paste(deparse(x), collapse = " "), character(1))
  k <- grep("_sys <-", txt, fixed = TRUE)[1]
  identical(as.list(pe[[k]][[3]])[["org_context"]], ctx_hard)
} else FALSE
chk("AT46", "M4 R Code snippet escapes quotes, backslashes, and newlines in org_context and parses cleanly",
    !inherits(pe, "error") && isTRUE(roundtrip), if (inherits(pe, "error")) conditionMessage(pe) else sn_hard)

write_results(file.path(Sys.getenv("DTP_TEST_OUT", "test_output"), "at_v22_ai_summary_results.csv"))
cat(sprintf("\nAT46 AI Summary checks: %d passed, %d failed.\n", sum(AT$res$pass), sum(!AT$res$pass)))
if (any(!AT$res$pass)) quit(status = 1L)
