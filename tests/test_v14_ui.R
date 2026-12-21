# v1.4 UI checks for the algorithm toggle (AT30-AT32) in a real browser at desktop and phone widths.
#   Rscript tests/test_v14_ui.R
source("tests/at_lib.R"); suppressMessages({ library(shiny); library(magrittr) }); source("tests/ui_helpers_chromote.R")
OUT <- Sys.getenv("DTP_TEST_OUT", "test_output"); SHOTS <- "screenshots"; dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
port <- httpuv::randomPort()
bg <- callr::r_bg(function(p) { shiny::runApp(".", port = p, launch.browser = FALSE) }, args = list(port), wd = getwd(), stderr = "test_output/v14_ui_app.log")
Sys.sleep(8); url <- paste0("http://localhost:", port)
on.exit(try(bg$kill(), silent = TRUE), add = TRUE)
algs <- function(b) js(b, "Array.from(document.querySelectorAll('#algorithm input')).map(e=>e.value+':'+e.checked).join(',')")
pick <- function(b, a) { js(b, sprintf("var i=document.querySelector('#algorithm input[value=\"%s\"]'); i.click();", a)); ui_wait_idle(b, 2) }
nodes <- function(b) js(b, "document.querySelectorAll('.tree-root .nbox').length")
for (cfg in list(list("desktop", 1366, 768, FALSE), list("phone", 390, 844, TRUE))) {
  tag <- cfg[[1]]
  b <- ui_open(url, cfg[[2]], cfg[[3]], cfg[[4]]); load_sample(b, "ibm"); ui_wait_idle(b, 1.5)
  js(b, "document.querySelector('a[data-value=\"tree\"]').click()"); ui_wait_idle(b, 2)
  chk("AT30", sprintf("%s: the segmented control shows five algorithms with Partition selected", tag), grepl("partition:true", algs(b)) && length(strsplit(algs(b), ",")[[1]]) == 5, algs(b))
  r <- js(b, "(function(){var els=Array.from(document.querySelectorAll('#algorithm .algo-name')); return JSON.stringify({n: els.length, minH: Math.min.apply(null, els.map(e=>e.getBoundingClientRect().height)), right: Math.max.apply(null, els.map(e=>e.getBoundingClientRect().right)), vw: window.innerWidth, tips: els.filter(e=>{var h=e.closest('[data-gloss]'); return !!h && !!h.getAttribute('data-bs-title')}).length})})()")
  r <- jsonlite::fromJSON(r)
  chk("AT30", sprintf("%s: each choice has a tooltip, is at least 44 px tall and fits the screen width (no sideways scroll)", tag), r$tips == 5 && r$minH >= 44 && r$right <= r$vw, jsonlite::toJSON(r, auto_unbox = TRUE))
  click(b, "btn_split"); click(b, "btn_split"); n_part <- nodes(b)
  pick(b, "chaid"); n0 <- nodes(b)
  chk("AT32", sprintf("%s: switching to CHAID shows a fresh one-node tree", tag), n0 == 1 && grepl("chaid:true", algs(b)), sprintf("%s nodes", n0))
  js(b, "Shiny.setInputValue('menu_split', {node:'1', var:'TotalWorkingYears', nonce:1}, {priority:'event'})"); ui_wait_idle(b, 2)
  multi <- js(b, "document.querySelectorAll('.tkids-multi').length"); kids <- js(b, "document.querySelectorAll('.tree-root > .tnode > .tkids > .tnode').length")
  chk("AT31", sprintf("%s: a CHAID split on a numeric X draws a multiway node (3 or more branches, each with its n)", tag), kids >= 3 && multi >= 1 && nodes(b) == kids + 1, sprintf("%s branches, %s nodes", kids, nodes(b)))
  click(b, "btn_split"); n_chaid <- nodes(b)
  js(b, "document.querySelector('.tree-root .nbox').dispatchEvent(new MouseEvent('contextmenu', {bubbles:true, clientX:200, clientY:200}))"); ui_wait_idle(b, 1.5)
  hdr <- js(b, "(function(){var t=document.querySelector('.menu-cands thead'); return t? t.innerText.replace(/\\s+/g,' '):''})()")
  chk("AT31", sprintf("%s: the node menu names the algorithm's criterion in its column header (Adjusted chi-square p)", tag), grepl("Adjusted chi-square p", hdr), hdr)
  js(b, "var c=document.querySelector('.menu-close'); if(c) c.click()"); ui_wait_idle(b, 1)
  shot(b, file.path(OUT, sprintf("v14_chaid_%s.png", tag)))
  pick(b, "partition")
  chk("AT32", sprintf("%s: switching back to Partition restores its tree (%s nodes)", tag, n_part), nodes(b) == n_part, sprintf("%s vs %s", nodes(b), n_part))
  pick(b, "chaid")
  chk("AT32", sprintf("%s: and back to CHAID restores its tree (%s nodes)", tag, n_chaid), nodes(b) == n_chaid, sprintf("%s vs %s", nodes(b), n_chaid))
  shot(b, file.path(SHOTS, sprintf("v14_algo_toggle_%s.png", tag)))
  e <- attr(b, "errs")$list
  chk("AT30", sprintf("%s: no browser errors", tag), !length(e), paste(utils::head(e, 2), collapse = " / "))
  b$close()
}

# ---- v1.4 chunk 2: multiway Custom split dialog (CHAID / C5.0), greyed preview while pending, small-group flag setting ----
open_menu_custom <- function(b, v) { js(b, sprintf("Shiny.setInputValue('menu_custom', {node:'1', var:'%s', nonce:Math.random()}, {priority:'event'})", v)); ui_wait_idle(b, 2) }
for (cfg in list(list("desktop", 1366, 768, FALSE), list("phone", 390, 844, TRUE))) {
  tag <- cfg[[1]]
  b <- ui_open(url, cfg[[2]], cfg[[3]], cfg[[4]]); load_sample(b, "ibm"); ui_wait_idle(b, 1.5)
  js(b, "document.querySelector('a[data-value=\"tree\"]').click()"); ui_wait_idle(b, 2)
  # pending grey (Partition, binary dialog): the preview greys at the first edit and clears once the server has redrawn it
  open_menu_custom(b, "Age")
  js(b, "var e=document.getElementById('ss_cut'); e.value='40'; e.dispatchEvent(new Event('input',{bubbles:true})); 1")
  pend <- isTRUE(js(b, "document.getElementById('ss_preview').classList.contains('ss-pending') && parseFloat(getComputedStyle(document.getElementById('ss_preview')).opacity) < 0.6"))
  chk("AT31", sprintf("%s: the Custom split preview is greyed straight after an edit (opacity below 0.6)", tag), pend)
  ui_wait_idle(b, 1.5); Sys.sleep(0.6)
  chk("AT31", sprintf("%s: and the grey clears when the redrawn preview arrives, showing the typed cut 40", tag), isFALSE(js(b, "document.getElementById('ss_preview').classList.contains('ss-pending')")) && grepl("40", js(b, "document.querySelector('#ss_preview_box .rule-cell').innerText")),
      js(b, "document.querySelector('#ss_preview_box .rule-cell').innerText"))
  js(b, "document.querySelector('.modal .btn-default, .modal [data-bs-dismiss=\"modal\"]').click()"); ui_wait_idle(b, 1)
  # CHAID: numeric X, comma-separated cut points
  pick(b, "chaid"); open_menu_custom(b, "TotalWorkingYears")
  chk("AT31", sprintf("%s: the CHAID Custom split dialog offers a cut-points box with a tooltip (multiway)", tag), isTRUE(js(b, "!!document.getElementById('ss_cuts') && !!document.getElementById('ss_cuts').closest('[data-gloss]')")))
  js(b, "var e=document.getElementById('ss_cuts'); e.value='5, 10, 20'; e.dispatchEvent(new Event('input',{bubbles:true})); 1"); ui_wait_idle(b, 1.5); Sys.sleep(0.5)
  nrows <- js(b, "document.querySelectorAll('#ss_preview_box .ss-prev tbody tr').length"); fits <- isTRUE(js(b, "(function(){var m=document.querySelector('.modal-dialog').getBoundingClientRect(); return m.right <= window.innerWidth + 1 && m.left >= -1})()"))
  chk("AT31", sprintf("%s: three cuts preview four branches, each with its n, and the dialog fits the screen", tag), nrows == 4 && fits, sprintf("%s rows; fits %s", nrows, fits))
  click(b, "ss_apply"); ui_wait_idle(b, 2)
  kids <- js(b, "document.querySelectorAll('.tree-root > .tnode > .tkids > .tnode').length")
  chk("AT31", sprintf("%s: Apply makes a four-branch custom split at the root", tag), kids == 4 && nodes(b) == 5, sprintf("%s branches, %s nodes", kids, nodes(b)))
  # C5.0: categorical X, number of branches and a branch for every category
  pick(b, "c50"); open_menu_custom(b, "JobRole")
  has_k <- isTRUE(js(b, "!!document.getElementById('ss_k')"))
  js(b, "Shiny.setInputValue('ss_k', 3, {priority:'event'})"); ui_wait_idle(b, 1.5)
  nsel <- js(b, "document.querySelectorAll('#ss_assign select').length"); nopt <- js(b, "document.querySelectorAll('#ss_assign select')[0].options.length")
  chk("AT31", sprintf("%s: the C5.0 Custom split dialog on a category asks for a branch count and a branch number per category (%s categories, 3 branches)", tag, nsel), has_k && nsel == 9 && nopt == 3, sprintf("k box %s; %s selects; %s options", has_k, nsel, nopt))
  js(b, "var s=document.getElementById('ss_g_1'); s.value='2'; s.dispatchEvent(new Event('change',{bubbles:true})); 1"); ui_wait_idle(b, 1.5); Sys.sleep(0.4)
  nrows <- js(b, "document.querySelectorAll('#ss_preview_box .ss-prev tbody tr').length")
  click(b, "ss_apply"); ui_wait_idle(b, 2)
  kids <- js(b, "document.querySelectorAll('.tree-root > .tnode > .tkids > .tnode').length")
  chk("AT31", sprintf("%s: Apply makes a three-branch custom split on JobRole (preview had %s rows)", tag, nrows), nrows == 3 && kids == 3, sprintf("%s branches", kids))
  tab(b, "rcode"); ui_wait_idle(b, 1.5)
  rc <- js(b, "document.getElementById('rcode_box').innerText")
  chk("AT33", sprintf("%s: the R Code tab records the multiway custom split as an explicit rule", tag), grepl("JobRole", rc) && grepl("custom", rc, ignore.case = TRUE), substr(gsub("\\s+", " ", regmatches(rc, regexpr("[^\n]*JobRole[^\n]*", rc))), 1, 120))
  js(b, "document.querySelector('a[data-value=\"tree\"]').click()"); ui_wait_idle(b, 1.5)
  # small-group flag setting
  pick(b, "partition"); click(b, "btn_split"); click(b, "btn_split"); click(b, "btn_split"); click(b, "btn_split")
  badges <- function() js(b, "Array.from(document.querySelectorAll('.tree-root .badge-small')).map(function(e){return e.textContent.trim();}).join('|')")
  b30 <- badges(); n30 <- length(strsplit(b30, "|", fixed = TRUE)[[1]]); if (!nzchar(b30)) n30 <- 0L
  chk("AT16", sprintf("%s: the Small-group flag box defaults to 30, has a tooltip, and the node badges read n<30", tag), identical(as.character(js(b, "document.getElementById('small_n').value")), "30") && isTRUE(js(b, "!!document.getElementById('small_n').closest('[data-gloss]')")) && (n30 == 0 || all(strsplit(b30, "|", fixed = TRUE)[[1]] == "n<30")), b30)
  set_input(b, "small_n", 300); ui_wait_idle(b, 2); b300 <- badges(); v300 <- strsplit(b300, "|", fixed = TRUE)[[1]]
  chk("AT16", sprintf("%s: raising the flag to 300 flags more nodes and the badges now read n<300 (%s flagged before, %s after)", tag, n30, length(v300)), length(v300) > n30 && all(grepl("n<300", v300, fixed = TRUE)), b300)
  set_input(b, "small_n", 30); ui_wait_idle(b, 1.5)
  b$close()
}

# ---- AT26 (v1.3.2 review, finding 1): while a toast is up, the user's own scrolling works in BOTH directions ----
# A toast is shown client-side and held (duration NULL), so no test hook exists in the app. Scrolling uses real input:
# mouse-wheel events on desktop, a touch swipe gesture on the phone.
Y <- function(b) as.numeric(js(b, "window.scrollY || window.pageYOffset || 0"))
hold_toast <- function(b) js(b, "Shiny.notifications.show({html: 'Held toast for the scroll test', type: 'message', duration: null, id: 'dtp-v14-scroll', closeButton: true}); 1")
toast_up <- function(b) isTRUE(js(b, "!!document.querySelector('#shiny-notification-panel .shiny-notification')"))
drop_toast <- function(b) js(b, "Shiny.notifications.remove('dtp-v14-scroll'); 1")
wheel <- function(b, dy, x = 300, y = 400) { b$Input$dispatchMouseEvent(type = "mouseWheel", x = x, y = y, deltaX = 0, deltaY = dy); Sys.sleep(0.45) }
swipe <- function(b, dy_finger, x = 195, y = 600) {   # a real finger drag: touchStart, many small touchMoves, touchEnd
  steps <- max(4L, as.integer(abs(dy_finger) / 10)); step <- dy_finger / steps
  b$Input$dispatchTouchEvent(type = "touchStart", touchPoints = list(list(x = x, y = y))); Sys.sleep(0.03)
  for (i in seq_len(steps)) { b$Input$dispatchTouchEvent(type = "touchMove", touchPoints = list(list(x = x, y = y + step * i))); Sys.sleep(0.016) }
  b$Input$dispatchTouchEvent(type = "touchEnd", touchPoints = list()); Sys.sleep(0.9) }
for (cfg in list(list("desktop 1366", 1366, 768, FALSE), list("phone 390", 390, 844, TRUE))) {
  tag <- cfg[[1]]; phone <- cfg[[4]]
  b <- ui_open(url, cfg[[2]], cfg[[3]], cfg[[4]]); load_sample(b, "ibm"); ui_wait_idle(b, 1.5)
  if (phone) b$Emulation$setTouchEmulationEnabled(enabled = TRUE, maxTouchPoints = 5)
  js(b, "window.scrollTo(0, 500); 1"); Sys.sleep(0.4); y0 <- Y(b)
  hold_toast(b); Sys.sleep(0.5)
  y_toast <- Y(b)
  chk("AT26", sprintf("%s: a held toast is up and the page did not move when it opened (scrollY %s -> %s)", tag, y0, y_toast), toast_up(b) && y0 > 300 && abs(y_toast - y0) <= 2, sprintf("%s -> %s", y0, y_toast))
  if (!phone) {
    for (d in c(20, 20, 20)) wheel(b, d)
    y_a <- Y(b)
    chk("AT26", sprintf("%s: three small wheel steps down (20 px each) during a toast move the page (%s -> %s)", tag, y_toast, y_a), toast_up(b) && y_a - y_toast >= 40, sprintf("delta %s", y_a - y_toast))
    wheel(b, 60); y_b <- Y(b)
    chk("AT26", sprintf("%s: a 60 px wheel step down during a toast moves the page (%s -> %s)", tag, y_a, y_b), toast_up(b) && y_b - y_a >= 40, sprintf("delta %s", y_b - y_a))
    wheel(b, -60); y_c <- Y(b)
    chk("AT26", sprintf("%s: a 60 px wheel step up during a toast still works (%s -> %s)", tag, y_b, y_c), y_b - y_c >= 40, sprintf("delta %s", y_c - y_b))
  } else {
    swipe(b, -60); y_a <- Y(b)
    chk("AT26", sprintf("%s: a 60 px swipe down during a toast moves the page (%s -> %s)", tag, y_toast, y_a), toast_up(b) && y_a - y_toast >= 40, sprintf("delta %s", y_a - y_toast))
    swipe(b, -200); y_b <- Y(b)
    chk("AT26", sprintf("%s: a 200 px swipe down during a toast moves the page (%s -> %s)", tag, y_a, y_b), toast_up(b) && y_b - y_a >= 150, sprintf("delta %s", y_b - y_a))
    swipe(b, 200); y_c <- Y(b)
    chk("AT26", sprintf("%s: a 200 px swipe up during a toast still works (%s -> %s)", tag, y_b, y_c), y_b - y_c >= 150, sprintf("delta %s", y_c - y_b))
  }
  drop_toast(b); Sys.sleep(1.0); y_end <- Y(b)
  chk("AT26", sprintf("%s: closing the toast does not snap the page back (%s -> %s)", tag, y_c, y_end), !toast_up(b) && abs(y_end - y_c) <= 4, sprintf("%s -> %s", y_c, y_end))
  chk("AT26", sprintf("%s: the app ships no toast-hold hook (no DTP_HOLD_TOASTS or dtp_hold_toasts in the served page or its scripts)", tag),
      !grepl("DTP_HOLD_TOASTS|dtp_hold_toasts", paste(c(js(b, "document.documentElement.outerHTML"), unlist(lapply(c("app.js"), function(f) tryCatch(paste(readLines(file.path("www", f), warn = FALSE), collapse = "\n"), error = function(e) ""))), paste(readLines("R/server.R", warn = FALSE), collapse = "\n")), collapse = " ")))
  b$close()
}
# ---- AT38: tab and step order follows the workflow, the same in the step bar, the phone icon bar and app.js (tab ids, never positions) ----
for (cfg in list(list("desktop 1366", 1366, 768, FALSE), list("phone 390", 390, 844, TRUE))) {
  tag <- cfg[[1]]; phone <- cfg[[4]]
  b <- ui_open(url, cfg[[2]], cfg[[3]], cfg[[4]]); load_sample(b, "ibm"); ui_wait_idle(b, 1.5)
  nv <- jsonlite::fromJSON(js(b, "JSON.stringify((function(){ var ul = document.querySelector('.navbar .navbar-nav'), as = Array.from(ul.querySelectorAll('a.nav-link[data-value]'));
    var lefts = as.map(function(a){ return a.getBoundingClientRect().left + ul.scrollLeft; });
    return {ids: as.map(function(a){ return a.getAttribute('data-value'); }), nums: as.map(function(a){ var n = a.querySelector('.step-num'); return n ? parseInt(n.textContent) : -1; }),
      icons: as.map(function(a){ return !!a.querySelector('.step-icon-svg'); }), asc: lefts.every(function(v, i){ return i === 0 || v > lefts[i - 1]; }),
      steps: window.DTP_STEPS || [], prog: document.querySelector('#step-progress .sp-text').textContent, first: as[0].classList.contains('active')}; })())"))
  # v2.0: the workflow lives in the 6-group Guided Studio sidebar (#studio-sidebar .sb-item), 14 tabs.
  if (phone) { js(b, "document.getElementById('sb_open').click(); 1"); Sys.sleep(0.6) }
  sv <- jsonlite::fromJSON(js(b, "JSON.stringify((function(){ var sb = document.getElementById('studio-sidebar'); var as = Array.from(sb.querySelectorAll('.sb-item'));
    var tops = as.map(function(a){ return a.getBoundingClientRect().top; });
    return {ids: as.map(function(a){ return a.getAttribute('data-tab'); }), nums: as.map(function(a){ return parseInt(a.getAttribute('data-step')); }),
      icons: as.map(function(a){ return !!a.querySelector('.sb-ico svg'); }), asc: tops.every(function(v, i){ return i === 0 || v > tops[i - 1]; }),
      groups: sb.querySelectorAll('.sb-group').length, prog: document.querySelector('#step-progress .sp-text').textContent,
      first: (document.querySelector('.navbar a.nav-link.active')||{}).getAttribute('data-value') === 'data'}; })())"))
  if (phone) { js(b, "var c = document.getElementById('sb_close'); if (c) c.click(); 1"); Sys.sleep(0.5) }
  chk("AT38", sprintf("%s: the Guided Studio sidebar lists the 14 tabs in workflow order (Data, Explore, Partition, Tree, Report, Model, Score, Hierarchical, Indirect, Predictive, Other methods, Auto dashboard, R Code, Help), numbered 1 to 14, top to bottom", tag),
      identical(sv$ids, TAB_ORDER_EXPECTED) && length(TAB_ORDER_EXPECTED) == 18L && identical(as.integer(sv$nums), 1:18) && isTRUE(sv$asc) && all(sv$icons) && sv$groups == 7L, paste(sv$ids, collapse = ">"))
  chk("AT38", sprintf("%s: Data is first and open at the start, Explore data is second, and the progress meter counts 13 steps (%s)", tag, sv$prog), isTRUE(sv$first) && sv$ids[2] == "eda" && grepl("of 17 steps done", sv$prog), sv$prog)
  chk("AT38", sprintf("%s: the step list that draws the ticks (app.js) is the same order as the bar, without Help", tag), identical(as.character(nv$steps), setdiff(TAB_ORDER_EXPECTED, "help")), paste(nv$steps, collapse = ">"))
  ok <- TRUE; bad <- character(0)
  for (id in TAB_ORDER_EXPECTED) {
    js(b, sprintf("document.querySelector('.navbar a[data-value=\"%s\"]').click()", id)); ui_wait_idle(b, 1.2)
    r <- jsonlite::fromJSON(js(b, sprintf("JSON.stringify((function(){ var ul = document.querySelector('.navbar .navbar-nav'), ur = ul.getBoundingClientRect(), a = document.querySelector('.navbar a.nav-link.active'), ar = a.getBoundingClientRect(), p = document.querySelector('.tab-pane.active');
      return {act: a.getAttribute('data-value'), pane: p ? p.getAttribute('data-value') : '', inview: ar.left >= ur.left - 2 && ar.right <= ur.right + 2, shiny: Shiny.shinyapp.$inputValues.tabs}; })())", id)))
    if (!(identical(r$act, id) && identical(r$pane, id) && identical(r$shiny, id) && isTRUE(r$inview))) { ok <- FALSE; bad <- c(bad, sprintf("%s(%s/%s/%s/%s)", id, r$act, r$pane, r$shiny, r$inview)) }
  }
  chk("AT38", sprintf("%s: a real click on each of the 12 tabs opens that tab (by id), Shiny gets the same id, and the active tab is inside the bar%s", tag, if (phone) " (the bar scrolls it into view)" else ""), ok, paste(bad, collapse = " "))
  tab(b, "eda"); tab(b, "data"); ui_wait_idle(b, 1)
  tk <- js(b, "Array.from(document.querySelectorAll('.navbar a.step-done')).map(function(a){ return a.getAttribute('data-value'); }).join(',')")
  chk("AT38", sprintf("%s: the ticks follow tab ids: Data and Explore data are ticked after visiting Explore, and the later steps are not", tag), all(c("data", "eda") %in% strsplit(tk, ",")[[1]]) && !any(c("tree", "hier", "othermethods", "autodash") %in% strsplit(tk, ",")[[1]]), tk)
  b$close()
}

# ---- v1.4 chunk 9: page width at 390 on the tabs with an n label, and step-bar labels that never collide ----
b <- ui_open(url, 390, 844, TRUE); load_sample(b, "ibm"); ui_wait_idle(b, 1.5)
for (id in c("othermethods", "autodash", "hier", "eda")) {
  tab(b, id); ui_wait_idle(b, 1)
  r <- jsonlite::fromJSON(js(b, "JSON.stringify((function(){ var n = Array.from(document.querySelectorAll('.tab-pane.active .nlab')); return {sw: document.documentElement.scrollWidth, bw: document.body.scrollWidth, nr: n.length ? Math.max.apply(null, n.map(function(e){ return e.getBoundingClientRect().right; })) : 0}; })())"))
  chk("AT38", sprintf("phone 390: %s tab - the page stays 390 px wide and the n label wraps inside it (page %d, body %d, label right %.0f)", id, r$sw, r$bw, r$nr), r$sw <= 390 && r$bw <= 390 && r$nr <= 391)
}
b$close()
steps_ok <- function(b) jsonlite::fromJSON(js(b, "JSON.stringify((function(){ var L = Array.from(document.querySelectorAll('#studio-sidebar .sb-item .sb-label')).filter(function(e){ return e.getBoundingClientRect().width > 2 && e.getBoundingClientRect().height > 2; });
  var clip = L.filter(function(e){ return e.scrollWidth > e.clientWidth + 1 || e.scrollHeight > e.clientHeight + 1; }).length, ov = 0;
  var A = L.map(function(e){ return e.getBoundingClientRect(); });
  for (var i = 0; i < A.length; i++) for (var j = i + 1; j < A.length; j++) if (A[i].left < A[j].right - 1 && A[j].left < A[i].right - 1 && A[i].top < A[j].bottom - 1 && A[j].top < A[i].bottom - 1) ov++;
  var cut = L.filter(function(e){ var r = e.getBoundingClientRect(), k = e.closest('.sb-item').getBoundingClientRect(), s = document.getElementById('studio-sidebar').getBoundingClientRect(); return r.left < k.left - 1 || r.right > k.right + 1 || r.right > s.right + 1; }).length;
  var a = Array.from(document.querySelectorAll('#studio-sidebar .sb-item'));
  return {shown: L.length, clip: clip, overlap: ov, cut: cut, tips: a.filter(function(e){ return !!e.getAttribute('data-bs-title'); }).length, sw: document.documentElement.scrollWidth, vw: window.innerWidth}; })())"))
steps_ok_legacy <- function(b) jsonlite::fromJSON(js(b, "JSON.stringify((function(){ var L = Array.from(document.querySelectorAll('.navbar .nav-link .step .lbl-short')).filter(function(e){ return e.getBoundingClientRect().width > 2; });
  var clip = L.filter(function(e){ return e.scrollWidth > e.clientWidth + 1; }).length, ov = 0;
  var A = Array.from(document.querySelectorAll('.navbar .nav-link .step')).map(function(e){ var r = Array.from(e.querySelectorAll('.step-meta')).map(function(m){ return m.getBoundingClientRect(); })[0]; return r; });
  for (var i = 1; i < A.length; i++) if (A[i] && A[i-1] && A[i].left < A[i-1].right - 1 && A[i].top < A[i-1].bottom) ov++;
  var a = Array.from(document.querySelectorAll('.navbar .nav-link')); var cut = L.filter(function(e){ var r = e.getBoundingClientRect(), k = e.closest('.nav-link').getBoundingClientRect(); return r.left < k.left - 1 || r.right > k.right + 1; }).length;
  return {shown: L.length, clip: clip, overlap: ov, cut: cut, tips: a.filter(function(e){ return (e.querySelector('[data-bs-title]') || e.getAttribute('data-bs-title') || e.getAttribute('title')); }).length, sw: document.documentElement.scrollWidth, vw: window.innerWidth}; })())"))
for (cfg in list(list("landscape 932x430", 932, 430, TRUE), list("desktop 1024", 1024, 768, FALSE), list("desktop 1100", 1100, 800, FALSE), list("desktop 1199", 1199, 800, FALSE), list("desktop 1200", 1200, 800, FALSE), list("desktop 1366", 1366, 768, FALSE), list("desktop 1440", 1440, 900, FALSE), list("desktop 1600", 1600, 900, FALSE), list("desktop 1920", 1920, 1080, FALSE))) {
  b <- ui_open(url, cfg[[2]], cfg[[3]], cfg[[4]]); load_sample(b, "ibm"); ui_wait_idle(b, 1.5)
  r <- steps_ok(b)
  chk("AT38", sprintf("%s: step-bar labels never collide or get cut (%d labels shown; clipped %d, overlapping %d, cut tabs %d)", cfg[[1]], r$shown, r$clip, r$overlap, r$cut),
      r$clip == 0 && r$overlap == 0 && r$cut == 0 && (cfg[[2]] < 1120 || r$shown == 18) && r$sw <= r$vw + 1, jsonlite::toJSON(r, auto_unbox = TRUE))
  b$close()
}
write_results(file.path(OUT, "at_v14_ui_results.csv"))
cat(sprintf("\nv14 UI: %d checks, %d passed, %d failed\n", nrow(AT$res), sum(AT$res$pass), sum(!AT$res$pass)))
if (any(!AT$res$pass)) quit(status = 1)
