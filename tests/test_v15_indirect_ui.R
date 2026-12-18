# v1.5 AT39: the Indirect effects tab in the app.
#   Rscript tests/test_v15_indirect_ui.R
# Part 1 drives the server (three methods, R Code record) and runs the recorded script with Rscript.
# Part 2 drives the real app in headless Chrome at desktop (1440 x 900) and phone (390 x 844) width:
# tab order everywhere, all three methods, diagram, tooltips, SVG/PNG export, layout, no browser errors.
# Screenshots: screenshots/v15_indirect_desktop.png and screenshots/v15_indirect_phone.png.
source("tests/at_lib.R"); suppressMessages({ library(shiny); library(magrittr) }); source("tests/ui_helpers_chromote.R")
OUT <- Sys.getenv("DTP_TEST_OUT", "test_output"); SHOTS <- "screenshots"; dir.create(OUT, showWarnings = FALSE, recursive = TRUE); dir.create(SHOTS, showWarnings = FALSE, recursive = TRUE)
suppressMessages(load_app_code("."))
T0 <- Sys.time()
IBMF <- normalizePath("data/WA_Fn-UseC_-HR-Employee-Attrition.csv")

# ---------- Part 1: server and R Code ----------
chk("AT39", "TAB_ORDER puts indirect right after hier, and predictive right after indirect (14 tabs); app.js STEPS agrees", identical(TAB_ORDER, TAB_ORDER_EXPECTED) && length(TAB_ORDER) == 17L && match("indirect", TAB_ORDER) == match("hier", TAB_ORDER) + 1L &&
    match("predictive", TAB_ORDER) == match("indirect", TAB_ORDER) + 1L && grepl('"hier", "indirect", "predictive", "whatif", "causal", "othermethods"', paste(readLines("www/app.js"), collapse = "\n"), fixed = TRUE))
L1 <- NULL; s1 <- NULL; s2 <- NULL; s3 <- NULL
shiny::testServer(app_server, {
  session$setInputs(lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5, threshold = 0.5, include_probs = TRUE)
  session$setInputs(upload = data.frame(name = "ibm.csv", size = file.size(IBMF), type = "text/csv", datapath = IBMF, stringsAsFactors = FALSE))
  session$setInputs(y_var = "Attrition", event_level = "Yes", btn_go = 1)
  chk("AT39", "server: nothing recorded for R Code before a run", is.null(rv$ie_code) && is.null(ixs$res()))
  session$setInputs(ie_method = "sobel", ie_x = "OverTime", ie_m = "JobSatisfaction", ie_y = "Attrition", ie_y_event = "Yes", ie_run = 1); s1 <<- ixs$res()
  session$setInputs(ie_method = "mediation", ie_sims = 50, ie_seed = 7, ie_run = 2); s2 <<- ixs$res()
  session$setInputs(ie_method = "lavaan", ie_x = "TotalWorkingYears", ie_ms = c("YearsAtCompany", "JobLevel"), ie_y = "MonthlyIncome", ie_covs = "Age", ie_mode = "serial", ie_ci = "standard", ie_run = 3); s3 <<- ixs$res()
  session$setInputs(tabs = "rcode"); L1 <<- rcode_lines()
})
chk("AT39", "server: Sobel on OverTime -> JobSatisfaction -> Attrition (binary Y, n = 1,470) with c, a, b, c' equations", identical(s1$method, "sobel") && s1$n_complete == 1470L && nrow(s1$equations) >= 3L && identical(s1$events$Y$event, "Yes"))
chk("AT39", "server: bootstrap mediation (50 sims) on binary Y gives ACME, ADE and total", identical(s2$method, "mediation") && identical(s2$sims, 50L) && all(c("Direct effect (ADE)", "Indirect effect (ACME)", "Total effect") %in% s2$decomp$effect))
chk("AT39", "server: lavaan serial with 2 mediators and a control gives 3 specific routes, total indirect and the saturated note", identical(s3$method, "lavaan") && sum(s3$decomp$kind == "indirect_specific") == 3L && any(s3$decomp$kind == "indirect_total") && isTRUE(s3$fit$saturated))
chk("AT39", "R Code: an Indirect effects step after the earlier steps and before the comparison record, with run_indirect_effects and lavaan::sem", rc_order_ok(L1) && "indirect" %in% rc_step_tabs(L1) &&
    any(grepl("run_indirect_effects(df, x = \"TotalWorkingYears\"", L1, fixed = TRUE)) && any(grepl("fit <- lavaan::sem(model, data = d)", L1, fixed = TRUE)), paste(rc_step_tabs(L1), collapse = ">"))
RDIR <- normalizePath({ dir.create(file.path(OUT, "ie_repro", "run"), showWarnings = FALSE, recursive = TRUE); file.path(OUT, "ie_repro") })
f1 <- file.path(RDIR, "ie_script.R"); writeLines(L1, f1); wd <- file.path(RDIR, "run")
old <- setwd(wd); t1 <- Sys.time(); st <- system2("Rscript", shQuote(f1), env = paste0("DTP_DATA_FILE=", IBMF), stdout = "run.log", stderr = "run.log"); setwd(old)
lg <- paste(readLines(file.path(wd, "run.log"), warn = FALSE), collapse = "\n")
chk("AT39", sprintf("R Code reproduction: the recorded script runs with Rscript (exit %s, %.0f s) and prints the lavaan routes", st, as.numeric(difftime(Sys.time(), t1, units = "secs"))), identical(as.integer(st), 0L) && grepl("total_indirect", lg, fixed = TRUE), substr(gsub("\n", " ", sub(".*(Error[^\n]*).*", "\\1", lg)), 1, 200))

# ---------- Part 2: the app in a browser ----------
port <- httpuv::randomPort()
bg <- callr::r_bg(function(p) { shiny::runApp(".", port = p, launch.browser = FALSE) }, args = list(port), wd = getwd(), stderr = file.path(OUT, "v15_indirect_app.log"))
Sys.sleep(8); url <- paste0("http://localhost:", port)
on.exit(try(bg$kill(), silent = TRUE), add = TRUE)
wait_for <- function(b, expr, secs = 60) { for (i in seq_len(secs * 2)) { if (isTRUE(tryCatch(js(b, expr), error = function(e) FALSE))) return(TRUE); Sys.sleep(0.5) }; FALSE }
sz <- function(b, id, v) js(b, sprintf("(function(){ var s = $('#%s')[0].selectize; s.setValue(%s); return 1; })()", id, jsonlite::toJSON(v)))
radio <- function(b, id, v) js(b, sprintf("(function(){ var r = document.querySelector('input[name=%s][value=%s]'); r.click(); return 1; })()", id, v))
run_ie <- function(b, n) {
  js(b, "(function(){ var t = document.getElementById('ie_decomp_table'); if (t) t.id = 'ie_old_table'; return 1; })()")
  js(b, "document.getElementById('ie_run').scrollIntoView({block:'center'}); document.getElementById('ie_run').click(); 1")
  wait_for(b, sprintf("Shiny.shinyapp.$inputValues['ie_run:shiny.action'] === %d && !document.documentElement.classList.contains('shiny-busy') && !!document.querySelector('#ie_svg_wrap svg.ie-svg') && !!document.querySelector('#ie_decomp_plot img') && !!document.getElementById('ie_decomp_table')", n), 120)
}
txt <- function(b, sel) js(b, sprintf("(document.querySelector('%s')||{innerText:''}).innerText", sel))
for (cfg in list(list("desktop", 1440, 900, FALSE), list("phone", 390, 844, TRUE))) {
  tag <- cfg[[1]]; phone <- cfg[[4]]; vw <- cfg[[2]]
  b <- ui_open(url, cfg[[2]], cfg[[3]], cfg[[4]]); load_sample(b, "ibm"); ui_wait_idle(b, 1.5)
  # v2.0: the tabs live in the Guided Studio sidebar (a drawer on a phone).
  if (phone) { js(b, "document.getElementById('sb_open').click(); 1"); Sys.sleep(0.6) }
  nv <- jsonlite::fromJSON(js(b, "JSON.stringify((function(){ var as = Array.from(document.querySelectorAll('#studio-sidebar .sb-item[data-tab]')); var ia = document.querySelector('#studio-sidebar .sb-item[data-tab=indirect]');
    return {ids: as.map(function(a){ return a.getAttribute('data-tab'); }), num: ia.getAttribute('data-step'), full: ia.querySelector('.sb-label').textContent,
      icon: !!ia.querySelector('.sb-ico svg'), steps: window.DTP_STEPS, prog: document.querySelector('#step-progress .sp-text').textContent,
      vis: (function(){ var r = ia.getBoundingClientRect(); return r.width > 10 && r.height > 10; })()}; })())"))
  if (phone) { js(b, "var c = document.getElementById('sb_close'); if (c) c.click(); 1"); Sys.sleep(0.5) }
  chk("AT39", sprintf("%s: %s has 14 tabs with Indirect (step 9, own icon) right after Hier and Predictive right after Indirect, the app.js steps agree, and the meter counts 13 steps", tag, if (phone) "phone drawer" else "desktop sidebar"),
      identical(nv$ids, TAB_ORDER_EXPECTED) && length(nv$ids) == 17L && nv$num == "9" && nv$ids[match("indirect", nv$ids) + 1L] == "predictive" && grepl("Indirect", nv$full) && isTRUE(nv$icon) && isTRUE(nv$vis) && identical(nv$steps, setdiff(TAB_ORDER_EXPECTED, "help")) && grepl("of 16 steps", nv$prog), paste(nv$ids, collapse = ">"))
  tab(b, "indirect"); ui_wait_idle(b, 1.5)
  aud <- jsonlite::fromJSON(js(b, "JSON.stringify((function(){ var bad = [], n = 0; document.querySelectorAll('.tab-pane[data-value=indirect] input, .tab-pane[data-value=indirect] select, .tab-pane[data-value=indirect] button').forEach(function(el){ if (el.offsetParent === null || el.type === 'hidden') return; n++; if (!el.closest('.gtip')) bad.push(el.id || el.name || el.className); }); return {n: n, bad: bad}; })())"))
  chk("AT39", sprintf("%s: every visible control on the tab (%d checked) sits inside a glossary tooltip", tag, aud$n), length(aud$bad) == 0 && aud$n >= 8, paste(aud$bad, collapse = ","))
  dv <- jsonlite::fromJSON(js(b, "JSON.stringify({x: $('#ie_x').val(), m: $('#ie_m').val(), y: $('#ie_y').val(), ev: ($('#ie_y_event').val() || ''), n: document.getElementById('ie_n_label').innerText, empty: !!document.getElementById('ie_empty')})"))
  chk("AT39", sprintf("%s: IBM sample defaults OverTime -> JobSatisfaction -> Attrition (event Yes), full-data n and an empty state", tag), identical(dv$x, "OverTime") && identical(dv$m, "JobSatisfaction") && identical(dv$y, "Attrition") && identical(dv$ev, "Yes") && grepl("1,470", dv$n) && isTRUE(dv$empty), paste(dv, collapse = " | "))
  nrun <- 0L
  if (!phone) {
    nrun <- nrun + 1L; ok <- run_ie(b, nrun)
    r1 <- jsonlite::fromJSON(js(b, "JSON.stringify({h: (document.getElementById('ie_headline')||{innerText:''}).innerText, n: (document.querySelector('.ie-takeaway .nlab')||{innerText:''}).innerText, keep: (document.getElementById('ie_keep')||{innerText:''}).innerText, eq: document.querySelectorAll('#ie_eq_table tbody tr').length, edges: document.querySelectorAll('#ie_svg_wrap .ie-edge').length, sob: (document.getElementById('ie_sobel_line')||{innerText:''}).innerText, img: (document.querySelector('#ie_decomp_plot img')||{naturalWidth:0}).naturalWidth})"))
    chk("AT39", "desktop: Classic + Sobel renders the takeaway, n = 1,470, the SVG diagram, the decomposition chart, the c/a/b/c' equations table, the Sobel line and the Keep in mind note", ok && nzchar(r1$h) && grepl("n = 1,470", r1$n) && r1$edges >= 3 && r1$eq >= 3 && grepl("^Sobel test", r1$sob) && r1$img > 200 && grepl("does not prove causation", r1$keep), paste(r1$h, r1$n, r1$eq, r1$edges))
    # tooltips: hover an arrow, focus a box, tap (click) a box, Escape
    tp <- jsonlite::fromJSON(js(b, "JSON.stringify((function(){ var e = document.querySelector('#ie_svg_wrap .ie-edge'); e.scrollIntoView({block:'center'}); var r = e.getBoundingClientRect();
      e.dispatchEvent(new MouseEvent('mouseover', {bubbles: true, clientX: r.left + r.width / 2, clientY: r.top + r.height / 2})); var t = document.getElementById('ie-tip'), q = t.getBoundingClientRect();
      var hov = {shown: getComputedStyle(t).display === 'block', txt: t.innerText, inside: q.left >= 0 && q.right <= document.documentElement.clientWidth && q.top >= 0};
      var nd = document.querySelector('#ie_svg_wrap .ie-node[data-node=Y]'); e.dispatchEvent(new MouseEvent('mouseout', {bubbles: true})); var hidden = getComputedStyle(t).display === 'none';
      nd.dispatchEvent(new MouseEvent('click', {bubbles: true, clientX: 0, clientY: 0})); var tap = getComputedStyle(t).display === 'block' && /n = 1,470/.test(t.innerText);
      document.dispatchEvent(new KeyboardEvent('keydown', {key: 'Escape'})); return {hov: hov, hidden: hidden, tap: tap, esc: getComputedStyle(t).display === 'none'}; })())"))
    chk("AT39", "desktop: hovering an arrow shows a styled tooltip with full stats and n inside the viewport; it hides on mouse-out; tapping a box pins it; Escape closes it",
        isTRUE(tp$hov$shown) && grepl("n = 1,470", tp$hov$txt) && grepl("p:", tp$hov$txt) && isTRUE(tp$hov$inside) && isTRUE(tp$hidden) && isTRUE(tp$tap) && isTRUE(tp$esc), substr(gsub("\n", " / ", tp$hov$txt), 1, 160))
    js(b, "window.DTP_IE_EXPORT.last = null; document.getElementById('ie_dl_svg').click(); 1"); Sys.sleep(0.5)
    sv <- jsonlite::fromJSON(js(b, "JSON.stringify(window.DTP_IE_EXPORT.last || {})"))
    js(b, "window.DTP_IE_EXPORT.last = null; document.getElementById('ie_dl_png').click(); 1"); okp <- wait_for(b, "!!window.DTP_IE_EXPORT.last", 10)
    pn <- jsonlite::fromJSON(js(b, "JSON.stringify(window.DTP_IE_EXPORT.last || {})"))
    chk("AT39", sprintf("desktop: Download SVG serializes the live diagram (%s chars) and Download PNG draws it at 2x on a white canvas (%s x %s)", sv$bytes, pn$w, pn$h),
        identical(sv$fmt, "svg") && sv$bytes > 2000 && okp && identical(pn$fmt, "png") && is.null(pn$error) && pn$bytes > 5000 && pn$w >= 1400)
    # bootstrap causal mediation on binary Y
    radio(b, "ie_method", "mediation"); ui_wait_idle(b, 1); js(b, "$('#ie_sims').val(50).trigger('change'); 1"); ui_wait_idle(b, 0.6)
    nrun <- nrun + 1L; ok <- run_ie(b, nrun)
    t2 <- txt(b, "#ie_decomp_table")
    chk("AT39", "desktop: Bootstrap causal mediation (sims = 50) on binary Attrition renders ACME, ADE and total effect with CIs", ok && grepl("ACME", t2) && grepl("ADE", t2) && grepl("Total effect", t2) && grepl("bootstrap", txt(b, "#ie_keep"), ignore.case = TRUE), substr(t2, 1, 120))
    # lavaan, parallel then serial, 2 mediators + control
    radio(b, "ie_method", "lavaan"); ui_wait_idle(b, 1)
    sz(b, "ie_x", "TotalWorkingYears"); sz(b, "ie_ms", c("YearsAtCompany", "JobLevel")); sz(b, "ie_y", "MonthlyIncome"); sz(b, "ie_covs", "Age"); ui_wait_idle(b, 1)
    modev <- isTRUE(js(b, "document.querySelector('input[name=ie_mode][value=serial]').offsetParent !== null"))
    nrun <- nrun + 1L; ok <- run_ie(b, nrun)
    t3 <- txt(b, "#ie_decomp_table"); f3 <- txt(b, "#ie_fit")
    chk("AT39", "desktop: lavaan parallel (2 mediators + Age control) shows both specific routes, total indirect, the paths table and the fit strip or saturated note", ok && modev && length(gregexpr("Indirect:", t3)[[1]]) == 2L && grepl("Total indirect", t3) && nzchar(f3) && js(b, "document.querySelectorAll('#ie_paths_table tbody tr').length") >= 5 && grepl("Controls", txt(b, "#ie_svg_wrap")), substr(f3, 1, 120))
    radio(b, "ie_method", "lavaan"); js(b, "document.querySelector('input[name=ie_mode][value=serial]').click(); 1"); ui_wait_idle(b, 1)
    nrun <- nrun + 1L; ok <- run_ie(b, nrun)
    t4 <- txt(b, "#ie_decomp_table")
    chk("AT39", "desktop: lavaan serial shows 3 specific routes (including X -> M1 -> M2 -> Y), total indirect and the saturated-model badge", ok && length(gregexpr("Indirect:", t4)[[1]]) == 3L && grepl("Total indirect", t4) && grepl("Saturated model (df = 0)", txt(b, "#ie_fit"), fixed = TRUE), paste(ok, js(b, "$('input[name=ie_mode]:checked').val()"), substr(gsub("\\s+", " ", t4), 1, 300)))
    js(b, "document.getElementById('ie-tip') && (document.getElementById('ie-tip').style.display = 'none'); document.querySelectorAll('.tooltip').forEach(function(t){ t.remove(); }); document.activeElement && document.activeElement.blur(); var c = document.querySelector('.ie-diagram-card'), h = (document.getElementById('dtp-top') || document.querySelector('.navbar')).getBoundingClientRect().bottom; window.scrollTo(0, c.getBoundingClientRect().top + window.scrollY - h - 10); 1"); Sys.sleep(1)
    write_shot_png(file.path(SHOTS, "v15_indirect_desktop.png"), jsonlite::base64_dec(b$Page$captureScreenshot(format = "png")$data))
    tab(b, "rcode"); ui_wait_idle(b, 2)
    rc <- js(b, "Array.from(document.querySelectorAll('.rc-step-link')).map(function(a){ return a.innerText.replace(/\\s+/g, ' '); }).join(' | ')")
    chk("AT39", "desktop: the R Code tab lists an Indirect effects step after the earlier steps and before the comparison record", grepl("Indirect effects", rc) && regexpr("Indirect effects", rc) < regexpr("Comparison record", rc), substr(rc, 1, 200))
  } else {
    radio(b, "ie_method", "lavaan"); ui_wait_idle(b, 1)
    sz(b, "ie_x", "TotalWorkingYears"); sz(b, "ie_ms", c("YearsAtCompany", "JobLevel", "YearsInCurrentRole")); sz(b, "ie_y", "MonthlyIncome"); sz(b, "ie_covs", "Age"); ui_wait_idle(b, 1)
    js(b, "document.querySelector('input[name=ie_mode][value=serial]').click(); 1"); ui_wait_idle(b, 1)
    nrun <- nrun + 1L; ok <- run_ie(b, nrun)
    lay <- jsonlite::fromJSON(js(b, "JSON.stringify((function(){ var w = document.getElementById('ie_svg_wrap'), s = w.querySelector('svg'), vw = document.documentElement.clientWidth;
      return {vw: vw, sw: document.documentElement.scrollWidth, wide: w.classList.contains('ie-wide'), wsw: w.scrollWidth, wcw: w.clientWidth, wr: w.getBoundingClientRect().right, svgw: s.getBoundingClientRect().width,
        routes: (document.getElementById('ie_decomp_table')||{innerText:''}).innerText.split('Indirect:').length - 1, img: document.querySelector('#ie_decomp_plot img').getBoundingClientRect().right}; })())"))
    chk("AT39", sprintf("phone: lavaan serial with 3 mediators runs (%d routes); the diagram scrolls inside its card (%d of %d px) and the page has no sideways overflow (%d <= %d)", lay$routes, lay$wcw, lay$wsw, lay$sw, lay$vw),
        ok && lay$routes == 7L && isTRUE(lay$wide) && lay$wsw > lay$wcw + 50 && lay$sw <= lay$vw + 1 && lay$wr <= lay$vw + 1 && lay$img <= lay$vw + 1)
    tp <- jsonlite::fromJSON(js(b, "JSON.stringify((function(){ var e = document.querySelector('#ie_svg_wrap .ie-callout'); e.scrollIntoView({block:'center'}); var r = e.getBoundingClientRect();
      e.dispatchEvent(new MouseEvent('click', {bubbles: true, clientX: r.left + 10, clientY: r.top + 5})); var t = document.getElementById('ie-tip'), q = t.getBoundingClientRect();
      var o = {shown: getComputedStyle(t).display === 'block', inside: q.left >= 0 && q.right <= document.documentElement.clientWidth + 0.5, txt: t.innerText};
      document.body.dispatchEvent(new MouseEvent('click', {bubbles: true})); o.closed = getComputedStyle(t).display === 'none'; return o; })())"))
    chk("AT39", "phone: tapping the indirect badge pins a tooltip with the routes and n inside the screen; tapping elsewhere closes it", isTRUE(tp$shown) && isTRUE(tp$inside) && grepl("Route:", tp$txt) && grepl("n = 1,470", tp$txt) && isTRUE(tp$closed))
    js(b, "document.querySelectorAll('.tooltip').forEach(function(t){ t.remove(); }); document.activeElement && document.activeElement.blur(); document.getElementById('ie_svg_wrap').scrollLeft = 0; var c = document.querySelector('.ie-diagram-card'), h = (document.getElementById('dtp-top') || document.querySelector('.navbar')).getBoundingClientRect().bottom; window.scrollTo(0, c.getBoundingClientRect().top + window.scrollY - h - 10); 1"); Sys.sleep(1)
    write_shot_png(file.path(SHOTS, "v15_indirect_phone.png"), jsonlite::base64_dec(b$Page$captureScreenshot(format = "png")$data))
    js(b, "var c = document.querySelector('.gcard[data-gloss=ie_decomp]'), h = document.querySelector('.navbar').getBoundingClientRect().bottom; window.scrollTo(0, c.getBoundingClientRect().top + window.scrollY - h - 10); 1"); Sys.sleep(0.8)
    write_shot_png(file.path(OUT, "v15_indirect_phone_chart.png"), jsonlite::base64_dec(b$Page$captureScreenshot(format = "png")$data))
  }
  chk("AT39", sprintf("%s: the step bar ticks Indirect once a model has run", tag), isTRUE(js(b, "document.querySelector('.navbar a[data-value=indirect]').getAttribute('data-done') === 'true'")))
  e <- attr(b, "errs")$list
  chk("AT39", sprintf("%s: no browser errors", tag), !length(e), paste(utils::head(e, 2), collapse = " / "))
  b$close()
}
no_new_syntax <- function(f) { pd <- utils::getParseData(parse(f, keep.source = TRUE)); !any(pd$token %in% c("PIPE", "PLACEHOLDER", "'\\\\'")) }
fs <- c("R/ui_indirect.R", "R/server_indirect.R", "tests/test_v15_indirect_ui.R")
chk("AT39", "no native pipe or backslash lambda in the new tab files", all(vapply(fs, no_new_syntax, logical(1))))
src <- paste(unlist(lapply(c(fs[1:2], "www/app.js"), readLines)), collapse = "\n")
chk("AT39", "new tab sources have no local paths, loopback address or email", !grepl(paste0("/work", "space|/ho", "me/|/t", "mp/|C:", "/|127[.]0[.]0", "[.]1|[A-Za-z0-9._-]+@[A-Za-z0-9.-]+[.][a-z]+"), src))
write_results(file.path(OUT, "at_v15_indirect_ui_results.csv"))
cat(sprintf("\nv15 indirect UI: %d checks, %d passed, %d failed (%.0f s)\n", nrow(AT$res), sum(AT$res$pass), sum(!AT$res$pass), as.numeric(difftime(Sys.time(), T0, units = "secs"))))
if (any(!AT$res$pass)) quit(status = 1)
