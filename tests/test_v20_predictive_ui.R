# v2.0 M3 (AT42): the Predictive Modeling Studio in headless Chrome at desktop (1440 x 900) and phone (390 x 844).
#   Rscript tests/test_v20_predictive_ui.R
# Fits a random forest, XGBoost and logistic regression on IBM HR Attrition, checks the leaderboard, the ROC curve,
# the live threshold / confusion matrix, Score a new dataset (CSV upload), console errors and phone overflow.
# Screenshots: screenshots/v20_predictive_desktop.png and screenshots/v20_predictive_phone.png.
source("tests/at_lib.R"); suppressMessages({ library(shiny); library(magrittr) }); source("tests/ui_helpers_chromote.R")
OUT <- Sys.getenv("DTP_TEST_OUT", "test_output"); SHOTS <- Sys.getenv("DTP_SHOT_DIR", "screenshots"); dir.create(OUT, showWarnings = FALSE, recursive = TRUE); dir.create(SHOTS, showWarnings = FALSE, recursive = TRUE)
suppressMessages(load_app_code("."))
T0 <- Sys.time(); SCSV <- normalizePath("tests/fixtures/ibm_score_200.csv")
port <- httpuv::randomPort()
bg <- callr::r_bg(function(p) { shiny::runApp(".", port = p, launch.browser = FALSE) }, args = list(port), wd = getwd(), stderr = file.path(OUT, "v20_predictive_app.log"))
Sys.sleep(8); url <- paste0("http://localhost:", port)
on.exit(try(bg$kill(), silent = TRUE), add = TRUE)
wait_for <- function(b, expr, secs = 60) { for (i in seq_len(secs * 2)) { if (isTRUE(tryCatch(js(b, expr), error = function(e) FALSE))) return(TRUE); Sys.sleep(0.5) }; FALSE }
jj <- function(b, code) jsonlite::fromJSON(js(b, paste0("JSON.stringify(", code, ")")))
overflow <- "Math.max(document.documentElement.scrollWidth, document.body.scrollWidth) - window.innerWidth"
pick <- function(b, name, value) { js(b, sprintf("document.querySelector('input[name=%s][value=%s]').click(); 1", name, value)); ui_wait_idle(b, 0.6) }
set_num <- function(b, id, v) { js(b, sprintf("var e = document.getElementById('%s'); e.value = %s; $(e).trigger('change'); 1", id, v)); ui_wait_idle(b, 0.5) }
set_thr <- function(b, v) { js(b, sprintf("var s = $('#pm_threshold').data('ionRangeSlider'); s.update({from: %s}); $('#pm_threshold').trigger('change'); 1", v)); ui_wait_idle(b, 1) }
cm_counts <- function(b) js(b, "Array.from(document.querySelectorAll('#pm_cm_table td[data-count]')).map(function(e){ return e.getAttribute('data-count'); }).join(',')")
img_ok <- function(b, id) isTRUE(js(b, sprintf("(function(){ var i = document.querySelector('#%s img'); return !!i && i.naturalWidth > 100 && i.getBoundingClientRect().height > 100; })()", id)))
# A tall capture of part of the page: the window is made taller (same width, so the layout does not change),
# scrolled to the element, captured, then restored. Avoids mid-transition frames of a beyond-viewport capture.
clip_shot <- function(b, file, sel, max_h, w, h0, mobile) {
  b$Emulation$setDeviceMetricsOverride(width = w, height = max_h, deviceScaleFactor = 1, mobile = mobile); Sys.sleep(1.5)
  y <- js(b, sprintf("(function(){ var e = document.querySelector('%s'); return e.getBoundingClientRect().top + window.scrollY - 12; })()", sel))
  js(b, sprintf("window.scrollTo(0, %.0f); 1", max(0, y))); Sys.sleep(1.2)
  s <- b$Page$captureScreenshot(format = "png"); write_shot_png(file, jsonlite::base64_dec(s$data))
  b$Emulation$setDeviceMetricsOverride(width = w, height = h0, deviceScaleFactor = 1, mobile = mobile); js(b, "window.scrollTo(0, 0); 1"); Sys.sleep(1)
}
for (cfg in list(list("desktop", 1440, 900, FALSE), list("phone", 390, 844, TRUE))) {
  tag <- cfg[[1]]; phone <- cfg[[4]]
  b <- ui_open(url, cfg[[2]], cfg[[3]], cfg[[4]])
  wait_for(b, "!!document.querySelector('.ds-card.active') && document.querySelectorAll('#spec_table tr').length > 3", 60); ui_wait_idle(b, 1)
  # a Validation set (60 / 20 / 20) so the studio compares on Validation and keeps Test for the final check
  js(b, "window.DTP_GO_TAB('partition'); 1"); ui_wait_idle(b, 1)
  js(b, "$('#add_valid').prop('checked', true).trigger('change'); 1"); ui_wait_idle(b, 0.6)
  js(b, "var s = $('#test_pct').data('ionRangeSlider'); if (s) { s.update({from: 20}); $('#test_pct').trigger('change'); } 1"); ui_wait_idle(b, 0.6)
  click(b, "apply_part"); ui_wait_idle(b, 1)
  js(b, "window.DTP_GO_TAB('predictive'); 1"); ui_wait_idle(b, 1.5)
  hd <- jj(b, "(function(){ var q = function(s){ return document.querySelector(s); }; return {h: (q('.pm-h')||{}).textContent || '', tr: (q('#pm_n_training')||{}).textContent || '', va: (q('#pm_n_validation')||{}).textContent || '', te: (q('#pm_n_test')||{}).textContent || '',
    seg: document.querySelectorAll('.pm-seg-wrap input[name=pm_section]').length, algos: document.querySelectorAll('input[name=pm_algo]').length, empty: !!q('#pm_empty')}; })()")
  chk("AT42", sprintf("%s: the studio opens with its header, Training / Validation / Test n chips, 3 sections and 4 techniques", tag),
    grepl("Predictive Modeling Studio", hd$h) && grepl("n = 882", hd$tr) && grepl("n = 294", hd$va) && grepl("n = 294", hd$te) && hd$seg == 3L && hd$algos == 4L && isTRUE(hd$empty), paste(hd$tr, hd$va, hd$te, sep = " | "))
  set_num(b, "pm_rf_trees", 200); click(b, "pm_fit")
  ok1 <- wait_for(b, "!!document.querySelector('#pm_takeaway_card') && /pred_rf_1/.test(document.querySelector('#pm_takeaway_card').textContent)", 90)
  pick(b, "pm_algo", "xgb"); click(b, "pm_fit"); ok2 <- wait_for(b, "document.querySelectorAll('#pm_view option').length === 2", 90)
  pick(b, "pm_algo", "reg"); click(b, "pm_fit"); ok3 <- wait_for(b, "document.querySelectorAll('#pm_view option').length === 3", 90); ui_wait_idle(b, 1.5)
  chk("AT42", sprintf("%s: Random forest, XGBoost and Logistic regression fit from the UI (3 models in the inspector)", tag), ok1 && ok2 && ok3,
    js(b, "Array.from(document.querySelectorAll('#pm_view option')).map(function(o){ return o.textContent; }).join(' | ')"))
  tk <- jj(b, "(function(){ var q = function(s){ return document.querySelector(s); }; return {hl: (q('#pm_headline')||{}).textContent || '', keep: document.querySelectorAll('#pm_keep li').length, met: document.querySelectorAll('#pm_metrics_table tbody tr').length, ev: !!q('#pm_metrics_table tr.pm-eval-row')}; })()")
  chk("AT42", sprintf("%s: takeaway (with AUC and n), Keep in mind caveats and the Training / Validation / Test metrics table", tag), grepl("AUC", tk$hl) && grepl("n = 294", tk$hl) && tk$keep >= 3L && tk$met == 3L && isTRUE(tk$ev), tk$hl)
  chk("AT42", sprintf("%s: the ROC curve and the importance chart render", tag), img_ok(b, "pm_roc_plot") && img_ok(b, "pm_imp_plot"))
  set_thr(b, 0.2); c2 <- cm_counts(b); k2 <- js(b, "document.getElementById('pm_kpi_strip').getAttribute('data-threshold')")
  set_thr(b, 0.8); c8 <- cm_counts(b); k8 <- js(b, "document.getElementById('pm_kpi_strip').getAttribute('data-threshold')")
  chk("AT42", sprintf("%s: moving the threshold slider 0.2 -> 0.8 updates the confusion matrix and KPI strip live", tag), nzchar(c2) && !identical(c2, c8) && identical(k2, "0.20") && identical(k8, "0.80"), paste(c2, "->", c8, "| kpi", k2, k8))
  click(b, "pm_thr_f1"); ui_wait_idle(b, 1)
  kf <- js(b, "document.getElementById('pm_kpi_strip').getAttribute('data-threshold')")
  chk("AT42", sprintf("%s: Best F1 (Validation) moves the threshold", tag), !identical(kf, "0.80"), kf)
  set_thr(b, 0.5)
  tips <- jj(b, "(function(){ var els = Array.from(document.querySelectorAll('.pred-studio .form-group, .pred-studio .btn, .pred-studio .shiny-input-container')).filter(function(e){ return e.offsetParent !== null; });
    var bad = els.filter(function(e){ return !e.closest('[data-gloss]'); }).map(function(e){ return e.id || e.className; }); return {n: els.length, bad: bad}; })()")
  chk("AT42", sprintf("%s: every visible studio control carries a glossary tooltip", tag), tips$n >= 8 && length(tips$bad) == 0L, paste(tips$bad, collapse = ", "))
  tt <- js(b, "Math.min.apply(null, Array.from(document.querySelectorAll('#pm_fit, #pm_fit_all, .tab-pane[data-value=predictive] .pm-seg-wrap label > span')).map(function(e){ return e.getBoundingClientRect().height; }))")
  chk("AT42", sprintf("%s: fit buttons and section pills are touch-sized (>= 44 px)", tag), tt >= 43.5, round(tt))
  ov1 <- js(b, overflow)
  if (!phone) clip_shot(b, file.path(SHOTS, "v20_predictive_desktop.png"), ".tab-pane[data-value=predictive]", 2300, 1440, 900, FALSE)
  else { clip_shot(b, file.path(SHOTS, "v20_predictive_phone.png"), "#pm_view_ui", 2600, 390, 844, TRUE); clip_shot(b, file.path(OUT, "v20_predictive_phone_top.png"), ".tab-pane[data-value=predictive]", 1700, 390, 844, TRUE) }
  # model comparison
  pick(b, "pm_section", "compare"); ui_wait_idle(b, 1.5)
  bd <- jj(b, "(function(){ var rows = Array.from(document.querySelectorAll('#pm_board_table tbody tr')); return {n: rows.length, best: rows.length ? rows[0].classList.contains('pm-best') : false,
    models: rows.map(function(r){ return r.children[1].textContent; }), hl: (document.getElementById('pm_board_headline')||{}).textContent || ''}; })()")
  chk("AT42", sprintf("%s: the Model comparison leaderboard lists all 3 models, best first, ranked on Validation", tag), bd$n == 3L && isTRUE(bd$best) && setequal(bd$models, c("pred_rf_1", "pred_xgb_1", "pred_reg_1")) && grepl("Validation AUC", bd$hl), bd$hl)
  chk("AT42", sprintf("%s: the comparison chart and the ROC curves of all models render", tag), img_ok(b, "pm_board_plot") && img_ok(b, "pm_roc_models_plot"))
  if (!phone) clip_shot(b, file.path(OUT, "v20_predictive_compare_desktop.png"), ".tab-pane[data-value=predictive]", 1600, 1440, 900, FALSE)
  ov2 <- js(b, overflow)
  js(b, "document.querySelector('#pm_board_table .pm-inspect[data-model=pred_xgb_1]').click(); 1"); ui_wait_idle(b, 1.5)
  ins <- jj(b, "({sec: document.querySelector('input[name=pm_section]:checked').value, t: (document.querySelector('#pm_takeaway_card .card-title-text')||{}).textContent || ''})")
  chk("AT42", sprintf("%s: Inspect on the leaderboard opens that model in Train & evaluate", tag), ins$sec == "train" && grepl("pred_xgb_1", ins$t), ins$t)
  # score a new dataset
  pick(b, "pm_section", "score"); ui_wait_idle(b, 1)
  doc <- b$DOM$getDocument(); nid <- b$DOM$querySelector(doc$root$nodeId, "#pm_new_file")$nodeId
  b$DOM$setFileInputFiles(files = list(SCSV), nodeId = nid)
  oks <- wait_for(b, "!!document.getElementById('pm_schema_ok')", 40)
  click(b, "pm_score_run"); okr <- wait_for(b, "!!document.getElementById('pm_score_summary') && document.querySelectorAll('#pm_scored_tbl tbody tr').length > 3", 60)
  sc <- jj(b, "({s: (document.getElementById('pm_score_summary')||{}).textContent || '', th: Array.from(document.querySelectorAll('#pm_scored_tbl thead th')).slice(0, 2).map(function(e){ return e.textContent; }), dl: !!document.querySelector('#pm_dl_scored[href]')})")
  chk("AT42", sprintf("%s: Score a new dataset uploads a CSV, passes the column check and previews 200 scored rows with prediction columns first", tag),
    oks && okr && grepl("Scored 200 rows", sc$s) && identical(sc$th, c(".pred_class", ".pred_prob_Yes")) && isTRUE(sc$dl), sc$s)
  if (phone) clip_shot(b, file.path(OUT, "v20_predictive_score_phone.png"), ".tab-pane[data-value=predictive]", 1800, 390, 844, TRUE)
  ov3 <- js(b, overflow)
  chk("AT42", sprintf("%s: no horizontal page overflow in any section", tag), max(ov1, ov2, ov3) <= 1, paste(ov1, ov2, ov3))
  errs <- attr(b, "errs")$list
  chk("AT42", sprintf("%s: no browser console or JavaScript errors", tag), length(errs) == 0L, paste(utils::head(errs, 2), collapse = " / "))
  try(b$close(), silent = TRUE)
}
write_results(file.path(OUT, "at_v20_predictive_ui_results.csv"))
cat(sprintf("\nv20 predictive UI: %d checks, %d passed, %d failed (%.0f s)\n", nrow(AT$res), sum(AT$res$pass), sum(!AT$res$pass), as.numeric(Sys.time() - T0, units = "secs")))
if (any(!AT$res$pass)) quit(status = 1)
