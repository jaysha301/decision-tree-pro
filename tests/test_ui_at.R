# Headless-browser acceptance checks and screenshots (desktop 1366x768, phone 390x844).
#   Rscript tests/test_ui_at.R [app_dir]   (default: this app; tests/run_all.R also runs it on the single file)
args <- commandArgs(TRUE); app_dir <- if (length(args)) args[1] else "."
tag <- if (length(args) > 1) args[2] else ""
source("tests/at_lib.R"); source("tests/ui_helpers_chromote.R")
source("R/glossary.R"); source("R/engine.R")   # fmt_num for rule text checks
port_free <- function(p) tryCatch({ close(serverSocket(p)); TRUE }, error = function(e) FALSE)
port <- 8790 + sample(0:50, 1); while (!port_free(port)) port <- 8790 + sample(0:50, 1)   # never attach to a stale server
log <- tempfile(fileext = ".log")
system2("Rscript", c("-e", shQuote(sprintf("shiny::runApp('%s', port=%d, launch.browser=FALSE)", app_dir, port))), wait = FALSE, stdout = log, stderr = log)
url <- sprintf("http://localhost:%d", port)
for (i in 1:60) { ok <- tryCatch({ suppressWarnings(readLines(url, n = 1)); TRUE }, error = function(e) FALSE); if (ok) break; Sys.sleep(0.5) }
# top-level on.exit() never runs under Rscript, so stop the server with a finalizer (runs at exit, also after an error) and again at the end
stop_server <- function(...) system(sprintf("pkill -f 'port=%d,'", port)); srv_guard <- new.env(); reg.finalizer(srv_guard, stop_server, onexit = TRUE)
SHOT_DIR <- Sys.getenv("DTP_SHOT_DIR", "test_output/screenshots"); dir.create(SHOT_DIR, showWarnings = FALSE, recursive = TRUE)
SS <- function(b, name) shot(b, file.path(SHOT_DIR, paste0(tag, name, ".png")))
badge <- function(b) js(b, "(document.getElementById('tree-type-badge')||{}).innerText || ''")
splits <- function(b) as.integer(js(b, "(document.querySelector('.tree-root')||{dataset:{}}).dataset.splits || -1"))
visible_errors <- function(b) js(b, "Array.from(document.querySelectorAll('.shiny-output-error')).filter(e=>e.offsetParent!==null && !e.classList.contains('shiny-output-error-validation')).map(e=>e.id+': '+e.innerText).join(' | ')")
raw_err_text <- function(b) js(b, "/Error in |Error: |object '.*' not found|subscript out of bounds/.test(document.body.innerText)")

gl_keys <- jsonlite::toJSON(GLOSSARY$key)
tooltip_audit_js <- sprintf("(function(){ var keys = new Set(%s); var bad = []; var n = 0;
  var sel = 'input:not([type=hidden]), select, textarea, button, a.btn, th, .html-widget, .gcard, .set-card, .nbox .nlab, #metrics_table td:first-child, #tv_fit td:first-child, .prof-cell';
  document.querySelectorAll(sel).forEach(function(el){
    if (el.offsetParent === null && !el.closest('.tab-pane.active')) return;
    if (el.closest('.modebar') || el.closest('.dataTables_paginate') || el.closest('.dt-paging') || el.closest('.selectize-dropdown') || el.closest('.irs') || el.closest('#glossary')) return;
    if (el.closest('.dataTables_scrollBody') && el.tagName === 'TH') return;
    // The tooltip must belong to the element itself: its own data-gloss, its own input container or label,
    // or a wrapper that holds no other visible control or chart. A shared ancestor card does not count.
    if (el.matches('.html-widget.datatables')) return;   // a table is covered by its own header cells, each audited below
    var host = el.closest('[data-gloss]'); n++; var own = false;
    if (el.matches('.html-widget')) {   // a chart: its own card, which must hold no other chart
      var card = el.closest('.gcard, .prof-cell');
      if (card && card.hasAttribute('data-gloss') && card.querySelectorAll('.html-widget').length === 1) { host = card; own = true; }
    } else if (host) {
      if (host === el) own = true;
      else if (el.tagName === 'TH' || el.matches('#metrics_table td, #tv_fit td, .nbox .nlab, .gcard, .set-card, .prof-cell')) own = false;
      else if (host.matches('.shiny-input-container, .form-group, label')) own = true;
      else own = Array.from(host.querySelectorAll('input:not([type=hidden]), select, textarea, button, a.btn, .html-widget')).filter(function(x){ return x.offsetParent !== null; }).length <= 1;
      if (!own && el.id) { var lb = Array.from(document.querySelectorAll('label[data-gloss]')).find(function(l){ return l.htmlFor === el.id; }); if (lb) { host = lb; own = true; } }
    }
    if (!host || !own || !keys.has(host.getAttribute('data-gloss'))) bad.push((el.id || el.tagName + '.' + (el.className||'').toString().slice(0,30)) + ':' + (el.innerText||'').slice(0,25));
  });
  return JSON.stringify({n: n, bad: bad.slice(0, 15), nbad: bad.length}); })()", gl_keys)
audit <- function(b, where) {
  a <- jsonlite::fromJSON(js(b, tooltip_audit_js))
  chk("AT22", paste("every control/metric/chart/header has a glossary tooltip -", where), a$nbad == 0 && a$n > 0, sprintf("%d elements checked; %d missing %s", a$n, a$nbad, paste(a$bad, collapse = "; ")))
}

# Real pointer clicks (CDP mouse events) on the partition graph: several columns x heights near the top, middle and bottom.
leaf_cols_js <- "(function(){ var el = document.getElementById('leaf_plot'); el.scrollIntoView({block: 'center'}); var tr = el.data[0];
  var xs = tr.x, w = tr.width, ids = tr.customdata, n = xs.length, idx = [0, Math.floor(n / 2), n - 1];
  var nar = 0; for (var i = 0; i < n; i++) if (w[i] < w[nar]) nar = i; idx.push(nar);
  idx = idx.filter(function(v, i, a){ return a.indexOf(v) === i; });
  return JSON.stringify(idx.map(function(i){ return {leaf: String(ids[i]), xmid: xs[i], x0: xs[i] - w[i] / 2, w: w[i]}; })); })()"
leaf_px_js <- "(function(x, f){ var el = document.getElementById('leaf_plot'), fl = el._fullLayout, r = el.getBoundingClientRect();
  return JSON.stringify({x: r.left + fl.xaxis._offset + fl.xaxis.l2p(x), y: r.top + fl.yaxis._offset + f * fl.yaxis._length}); })(%f, %f)"
real_leaf_clicks <- function(b, label) {
  js(b, "document.getElementById('leaf_plot').scrollIntoView({block: 'center'}); 1"); Sys.sleep(0.4)   # the whole chart on screen, clear of the fixed navbar
  cols <- jsonlite::fromJSON(js(b, leaf_cols_js)); res <- character(0); ok <- 0; tot <- 0
  for (k in seq_len(nrow(cols))) for (f in c(0.03, 0.5, 0.97)) for (xo in c(0.5, 0.15)) {
    pt <- jsonlite::fromJSON(js(b, sprintf(leaf_px_js, cols$x0[k] + xo * cols$w[k], f)))
    b$Input$dispatchMouseEvent(type = "mouseMoved", x = pt$x, y = pt$y); Sys.sleep(0.1)   # a real pointer arrives before it clicks
    for (ty in c("mousePressed", "mouseReleased")) b$Input$dispatchMouseEvent(type = ty, x = pt$x, y = pt$y, button = "left", clickCount = 1)
    ui_wait_idle(b, 0.6)
    got <- js(b, "(document.querySelector('.nbox.sel')||{dataset:{}}).dataset.node || ''")
    tot <- tot + 1; if (identical(got, cols$leaf[k])) ok <- ok + 1 else res <- c(res, sprintf("leaf %s at %.0f%% height got %s", cols$leaf[k], 100 * f, got))
  }
  chk("AT10", paste0("real browser clicks on the ", label, " select the column under the pointer (top/middle/bottom)"), ok == tot && tot >= 12, sprintf("%d/%d correct over %d columns %s", ok, tot, nrow(cols), paste(res, collapse = "; ")))
  cat(sprintf("CLICKS %s: %d/%d\n", label, ok, tot))
  b$Input$dispatchMouseEvent(type = "mouseMoved", x = 2, y = 2); js(b, "document.querySelectorAll('.tooltip').forEach(function(t){ t.remove(); }); 1")
}
shot_graph <- function(b, name) {   # the leaf graph card only, in page coordinates
  r <- jsonlite::fromJSON(js(b, "(function(){ var e = document.querySelector(\".gcard[data-gloss='leaf_graph']\"), r = e.getBoundingClientRect(); return JSON.stringify({x: r.left + window.scrollX, y: r.top + window.scrollY, w: r.width, h: r.height}); })()"))
  img <- b$Page$captureScreenshot(format = "png", clip = list(x = r$x, y = r$y, width = r$w, height = r$h, scale = 1), captureBeyondViewport = TRUE)
  writeBin(jsonlite::base64_dec(img$data), file.path(SHOT_DIR, paste0(tag, name, ".png"))) }

sel_set <- function(b, id, vals) { js(b, sprintf("var s=$('#%s')[0].selectize; s.setValue(%s);", id, jsonlite::toJSON(vals))); ui_wait_idle(b) }
hier_demo <- function(b, blocks) {
  tab(b, "hier"); ui_wait_idle(b, 2)
  while (as.integer(js(b, "document.querySelectorAll('[id^=hier_block_].selectized').length")) < length(blocks)) click(b, "hier_add")
  for (k in seq_along(blocks)) if (!is.null(blocks[[k]])) sel_set(b, paste0("hier_block_", k), blocks[[k]])
  click(b, "hier_fit"); ui_wait_idle(b, 2)
}

# ---- v1.2 node menu helpers: real right-click (CDP mouse) and long-press (CDP touch) on a node ----
node_rect <- function(b, id) jsonlite::fromJSON(js(b, sprintf("(function(){ var e = document.getElementById('node-%s'); e.scrollIntoView({block: 'center', inline: 'center'}); var r = e.getBoundingClientRect(); return JSON.stringify({x: r.left + r.width / 2, y: r.top + Math.min(r.height / 2, 24), left: r.left, top: r.top, bottom: r.bottom, right: r.right}); })()", id)))
right_click <- function(b, id) { node_rect(b, id); Sys.sleep(0.4); r <- node_rect(b, id)
  b$Input$dispatchMouseEvent(type = "mouseMoved", x = r$x, y = r$y)
  b$Input$dispatchMouseEvent(type = "mousePressed", x = r$x, y = r$y, button = "right", buttons = 2, clickCount = 1)
  b$Input$dispatchMouseEvent(type = "mouseReleased", x = r$x, y = r$y, button = "right", buttons = 0, clickCount = 1); ui_wait_idle(b, 1.5); r }
long_press <- function(m, id) { node_rect(m, id); Sys.sleep(0.4); r <- node_rect(m, id)
  m$Input$dispatchTouchEvent(type = "touchStart", touchPoints = list(list(x = r$x, y = r$y))); Sys.sleep(0.9)
  m$Input$dispatchTouchEvent(type = "touchEnd", touchPoints = list()); ui_wait_idle(m, 1.5); r }
MENU_JS <- "(function(){ var m = document.getElementById('node-menu'), r = m.getBoundingClientRect(), inner = m.querySelector('.menu-inner');
  var rows = Array.from(m.querySelectorAll('table.menu-cands tbody tr')).filter(function(t){ return t.querySelector('.menu-split'); });
  return JSON.stringify({open: m.classList.contains('open'), node: m.getAttribute('data-node'), content_node: inner ? inner.getAttribute('data-node') : '', left: r.left, top: r.top, bottom: r.bottom, width: r.width,
    rows: rows.length, vars: rows.map(function(t){ return t.querySelector('.menu-split').getAttribute('data-var'); }), lws: rows.map(function(t){ return parseFloat(t.cells[3].innerText); }), vw: window.innerWidth}); })()"
menu_state <- function(b) jsonlite::fromJSON(js(b, MENU_JS))
anchored <- function(ms, r) isTRUE(ms$open) && ((ms$top >= r$bottom - 1 && ms$top <= r$bottom + 14) || (ms$bottom <= r$top + 1 && ms$bottom >= r$top - 14)) && ms$left <= r$right && ms$left + ms$width >= r$left && ms$left >= 0 && ms$left + ms$width <= ms$vw + 1
vshot <- function(b, name) { img <- b$Page$captureScreenshot(format = "png"); writeBin(jsonlite::base64_dec(img$data), file.path(SHOT_DIR, paste0(tag, name, ".png"))) }
wait_for <- function(b, cond, secs = 8) { t0 <- Sys.time(); while (!isTRUE(js(b, cond)) && as.numeric(Sys.time() - t0, units = "secs") < secs) Sys.sleep(0.25); isTRUE(js(b, cond)) }
cdp_click <- function(b, sel) { r <- jsonlite::fromJSON(js(b, sprintf("(function(){ var e = document.querySelector(%s); e.scrollIntoView({block: 'nearest'}); var r = e.getBoundingClientRect(); return JSON.stringify({x: r.left + r.width / 2, y: r.top + r.height / 2}); })()", jsonlite::toJSON(sel, auto_unbox = TRUE))))
  b$Input$dispatchMouseEvent(type = "mouseMoved", x = r$x, y = r$y); b$Input$dispatchMouseEvent(type = "mousePressed", x = r$x, y = r$y, button = "left", buttons = 1, clickCount = 1)
  b$Input$dispatchMouseEvent(type = "mouseReleased", x = r$x, y = r$y, button = "left", buttons = 0, clickCount = 1); ui_wait_idle(b, 1.2) }

# ---------------- desktop ----------------
b <- ui_open(url, 1366, 768)
chk("AT1", "UI badge: IBM Attrition -> Classification", grepl("^Classification tree", badge(b)), badge(b))
chk("AT17", "light theme (white/#F5F6F8 background, #333 text)", js(b, "getComputedStyle(document.body).backgroundColor") %in% c("rgb(245, 246, 248)", "rgb(255, 255, 255)") && js(b, "getComputedStyle(document.body).color") == "rgb(51, 51, 51)")
chk("AT17", "Upload and Load sample visible without scrolling at 1366x768", js(b, "['upload','load_sample'].every(function(id){var r=document.getElementById(id).closest('.form-group, .btn, .shiny-input-container').getBoundingClientRect(); return r.bottom<=768 && r.top>=0})"))
SS(b, "desktop_1_data"); audit(b, "Data tab")
tab(b, "partition")
chk("AT9", "(a) default shows only Training and Test cards", js(b, "document.getElementById('set-cards').dataset.nsets") == "2")
SS(b, "desktop_2_partition"); audit(b, "Partition tab")
js(b, "Shiny.setInputValue('test_pct', 20); Shiny.setInputValue('add_valid', true); Shiny.setInputValue('valid_pct', 20);"); ui_wait_idle(b); click(b, "apply_part"); ui_wait_idle(b, 2)
chk("AT9", "(c) ticking Add a Validation set shows a third card", js(b, "document.getElementById('set-cards').dataset.nsets") == "3")
js(b, "Shiny.setInputValue('test_pct', 30); Shiny.setInputValue('add_valid', false); Shiny.setInputValue('valid_pct', 20);"); ui_wait_idle(b); click(b, "apply_part"); ui_wait_idle(b, 2)
tab(b, "tree")
chk("AT17", "Split / Prune / Go visible without scrolling at 1366x768", js(b, "['btn_split','btn_prune','btn_go'].every(function(id){var r=document.getElementById(id).getBoundingClientRect(); return r.bottom<=768 && r.top>=0 && r.height>=44})"))
s0 <- splits(b); click(b, "btn_split"); s1 <- splits(b); click(b, "btn_prune"); s2 <- splits(b); click(b, "btn_undo"); s3 <- splits(b); click(b, "btn_redo"); s4 <- splits(b)
click(b, "btn_undo"); js(b, "document.getElementById('node-2').click()"); ui_wait_idle(b)
click(b, "btn_split_specific"); ui_wait_idle(b, 1.5); js(b, "Shiny.setInputValue('ss_var','Age')"); ui_wait_idle(b); js(b, "Shiny.setInputValue('ss_cut', 30)"); ui_wait_idle(b); click(b, "ss_apply"); s5 <- splits(b)
js(b, "document.getElementById('node-2').click()"); ui_wait_idle(b); click(b, "btn_lock"); lk <- js(b, "!!document.querySelector('#node-2 .lockico')")
click(b, "btn_prune_below"); s6 <- splits(b)
chk("AT7", "desktop: Split, Prune, Undo, Redo, Split Specific, Lock, Prune Below", identical(c(s0, s1, s2, s3, s4, s5, s6), c(0L, 1L, 0L, 1L, 0L, 2L, 1L)) && isTRUE(lk), paste(s0, s1, s2, s3, s4, s5, s6, lk))
click(b, "btn_lock"); click(b, "btn_reset"); click(b, "btn_go")
real_leaf_clicks(b, "mosaic"); shot_graph(b, "desktop_graph_mosaic")
js(b, "window.scrollTo(0,0); 1")
chk("AT16", "every node shows its n; nodes under 30 in any set carry the n<30 badge", js(b, "Array.from(document.querySelectorAll('.nbox')).every(function(n){ var ns = Array.from(n.querySelectorAll('.nlab, .nother')).map(function(e){return parseInt(e.innerText.replace(/[^0-9]/g,''))}); var small = ns.some(function(v){return v<30}); return ns.length>0 && (!small || !!n.querySelector('.badge-small')); })"))
SS(b, "desktop_3_tree"); audit(b, "Tree tab")
# ---- v1.2 node menu (desktop): right-click the root, split on a non-top variable, custom splits, drawer, prune, lock ----
click(b, "btn_reset"); js(b, "window.scrollTo(0, 0); 1")
r1 <- right_click(b, "1"); ms <- menu_state(b)
chk("AT26", "UI: a real right-click on the root opens the node menu anchored at that node", anchored(ms, r1) && ms$node == "1" && ms$content_node == "1", sprintf("menu at (%.0f, %.0f), node bottom %.0f, left %.0f", ms$left, ms$top, r1$bottom, r1$left))
chk("AT26", "UI: the menu lists every candidate variable, most to least significant by LogWorth", ms$rows >= 10 && !is.unsorted(rev(ms$lws)), paste(utils::head(ms$vars, 4), collapse = " > "))
audit(b, "node menu (open)")
vshot(b, "v12_desktop_menu_root")
third <- ms$vars[3]; cdp_click(b, sprintf(".menu-split[data-var='%s']", third)); ui_wait_idle(b, 1.5)
chk("AT26", "UI: clicking a non-top variable in the menu splits the root on it (menu closes)", splits(b) == 1L && !isTRUE(menu_state(b)$open) && grepl(third, js(b, "document.querySelector('#node-2 .nedge').innerText"), fixed = TRUE), third)
r2 <- right_click(b, "2"); js(b, "document.querySelector(\".menu-custom[data-var='Age']\").click(); 1"); ui_wait_idle(b, 2); wait_for(b, "!!document.querySelector('#ss_controls .irs-handle')")
pv0 <- js(b, "(document.querySelector('#ss_preview_box td.prev-n')||{}).innerText||''")
hd <- jsonlite::fromJSON(js(b, "(function(){ var h = document.querySelector('#ss_controls .irs-handle'); h.scrollIntoView({block: 'center'}); var r = h.getBoundingClientRect(); return JSON.stringify({x: r.left + r.width / 2, y: r.top + r.height / 2}); })()"))
b$Input$dispatchMouseEvent(type = "mouseMoved", x = hd$x, y = hd$y); b$Input$dispatchMouseEvent(type = "mousePressed", x = hd$x, y = hd$y, button = "left", buttons = 1, clickCount = 1)
for (dx in seq(10, 90, by = 10)) { b$Input$dispatchMouseEvent(type = "mouseMoved", x = hd$x + dx, y = hd$y, button = "left", buttons = 1); Sys.sleep(0.05) }
b$Input$dispatchMouseEvent(type = "mouseReleased", x = hd$x + 90, y = hd$y, button = "left", buttons = 0, clickCount = 1); ui_wait_idle(b, 2)
cs <- jsonlite::fromJSON(js(b, "JSON.stringify({num: parseFloat(document.getElementById('ss_cut').value), sl: parseFloat($('#ss_cut_slider').data('ionRangeSlider').result.from), n: (document.querySelector('#ss_preview_box td.prev-n')||{}).innerText||'', rule: (document.querySelector('#ss_preview_box td.rule-cell')||{}).innerText||''})"))
chk("AT26", "UI: custom continuous split: dragging the cut point updates the numeric box and the live child-n preview", abs(cs$num - cs$sl) < 1e-6 && !identical(cs$n, pv0) && grepl(paste("Age <", fmt_num(cs$num)), cs$rule, fixed = TRUE), sprintf("cut %.3f; left n %s -> %s", cs$num, pv0, cs$n))
audit(b, "custom split dialog (continuous)")
vshot(b, "v12_desktop_custom_continuous")
click(b, "ss_apply"); ui_wait_idle(b, 1.5)
chk("AT26", "UI: Apply makes the custom continuous split at that node", splits(b) == 2L && grepl(paste("Age <", fmt_num(cs$num)), js(b, "document.querySelector('#node-4 .nedge').innerText"), fixed = TRUE), js(b, "document.querySelector('#node-4 .nedge').innerText"))
invisible(right_click(b, "3")); js(b, "document.querySelector(\".menu-custom[data-var='JobRole']\").click(); 1"); ui_wait_idle(b, 2)
if (!wait_for(b, "!!document.querySelector('#ss_right_list .ss-lvl') && !!document.querySelector('#ss_left_list .ss-lvl')")) message("nominal dialog state: ", js(b, "(document.querySelector('.modal-body')||{}).innerText||'no modal'"))
g0 <- jsonlite::fromJSON(js(b, "JSON.stringify({L: document.querySelectorAll('#ss_left_list .ss-lvl').length, R: document.querySelectorAll('#ss_right_list .ss-lvl').length})"))
cdp_click(b, "#ss_right_list .ss-lvl"); ui_wait_idle(b, 1.5)
g1 <- jsonlite::fromJSON(js(b, "JSON.stringify({L: document.querySelectorAll('#ss_left_list .ss-lvl').length, R: document.querySelectorAll('#ss_right_list .ss-lvl').length, left: Array.from(document.querySelectorAll('#ss_left_list .ss-lvl')).map(function(e){ return e.getAttribute('data-level'); }), rule: (document.querySelector('#ss_preview_box td.rule-cell')||{}).innerText||''})"))
chk("AT26", "UI: custom nominal split: tapping a level moves it between the Left and Right groups (touch-size buttons) and the preview follows", g1$L == g0$L + 1 && g1$R == g0$R - 1 && all(vapply(g1$left, function(l) grepl(l, g1$rule, fixed = TRUE), logical(1))) &&
    isTRUE(js(b, "Array.from(document.querySelectorAll('.ss-lvl')).every(function(e){ return e.getBoundingClientRect().height >= 44; })")), paste(g1$left, collapse = ", "))
audit(b, "custom split dialog (nominal)")
vshot(b, "v12_desktop_nominal_groups")
click(b, "ss_apply"); ui_wait_idle(b, 1.5)
chk("AT26", "UI: Apply makes the custom nominal split at that node", splits(b) == 3L && grepl("JobRole in", js(b, "document.querySelector('#node-6 .nedge').innerText"), fixed = TRUE))
invisible(right_click(b, "2")); cdp_click(b, ".menu-act[data-act='details']"); ui_wait_idle(b, 1.5)
dr <- jsonlite::fromJSON(js(b, "(function(){ var d = document.getElementById('node-drawer'), r = d.getBoundingClientRect(); return JSON.stringify({open: d.classList.contains('open'), right: r.right, left: r.left, w: r.width, vw: window.innerWidth, cw: document.documentElement.clientWidth, sel: (document.querySelector('.sel-label')||{}).innerText||'', cand: document.querySelectorAll('#cand_table tbody tr').length}); })()"))
chk("AT26", "UI: 'Show node details' opens the side drawer with the selected node and the candidate table (tree stays the main canvas)", isTRUE(dr$open) && abs(dr$right - dr$cw) < 2 && dr$w <= 420 && grepl("Node 2", dr$sel) && dr$cand > 0, sprintf("drawer %.0f-%.0f of %.0f; %s", dr$left, dr$right, dr$vw, dr$sel))
chk("AT26", "UI: the scattered Selected node / Candidates panels are gone from the main page (they live in the drawer)", isTRUE(js(b, "!!document.querySelector('#node-drawer #node_readout') && !!document.querySelector('#node-drawer #cand_table') && !document.querySelector('.bslib-sidebar-layout > .main > .bslib-grid #cand_table')")))
audit(b, "node drawer (open)")
vshot(b, "v12_desktop_drawer")
js(b, "document.querySelector('.drawer-close').click(); 1"); Sys.sleep(0.5)
invisible(right_click(b, "2")); cdp_click(b, ".menu-act[data-act='prune_below']"); ui_wait_idle(b, 1.5)
chk("AT26", "UI: Prune below from the menu removes that node's subtree", splits(b) == 2L && !js(b, "!!document.getElementById('node-4')"))
invisible(right_click(b, "2")); wait_for(b, "document.querySelector('#node-menu .menu-inner') && document.querySelector('#node-menu .menu-inner').getAttribute('data-node') === '2'")
lkm <- js(b, MENU_JS); cdp_click(b, ".menu-act[data-act='lock']"); ui_wait_idle(b, 1.5)
lk2 <- wait_for(b, "!!document.querySelector('#node-2 .lockico')"); click(b, "btn_go"); ui_wait_idle(b, 3)
chk("AT26", "UI: Lock from the menu shows the lock icon and Go does not grow the locked node", isTRUE(lk2) && !js(b, "!!document.getElementById('node-4')") && splits(b) >= 2L, sprintf("%d splits after Go; lock icon %s; node 4 %s; menu before lock %s", splits(b), lk2, js(b, "!!document.getElementById('node-4')"), substr(lkm, 1, 120)))
invisible(right_click(b, "2")); cdp_click(b, ".menu-act[data-act='lock']"); ui_wait_idle(b, 1); click(b, "btn_reset"); js(b, "window.scrollTo(0, 0); 1"); click(b, "btn_go")

tab(b, "report")
chk("AT16", "metrics table shows N for every set", js(b, "Array.from(document.querySelectorAll('#metrics_table tbody tr')).some(function(r){return r.cells[0].innerText==='N' && r.cells.length>=3})"))
chk("AT10", "report shows confusion matrix, ROC and lift for each set (UI)", js(b, "document.querySelectorAll('.conf').length>=2 && !!document.querySelector('#roc_plot .plot-container') && !!document.querySelector('#lift_plot .plot-container')"))
SS(b, "desktop_4_report"); audit(b, "Model report tab")
tab(b, "score")
nid <- b$DOM$querySelector(b$DOM$getDocument()$root$nodeId, "#score_file")$nodeId
b$DOM$setFileInputFiles(files = list(normalizePath("tests/fixtures/ibm_score_200.csv")), nodeId = nid); ui_wait_idle(b, 2); click(b, "btn_score"); ui_wait_idle(b, 2)
chk("AT11", "UI: scored table shows 200 rows", grepl("200", js(b, "(document.querySelector('#score_table .dataTables_info')||{}).innerText || ''")))
SS(b, "desktop_5_score"); audit(b, "Score tab")
tab(b, "model"); ui_wait_idle(b, 3)
chk("AT15", "Tab 6 names the model and the weights statistic", grepl("Model: Logistic", js(b, "document.getElementById('model-badge').innerText")) && grepl("McFadden", js(b, "document.getElementById('model-badge').innerText")))
chk("AT13", "(d) weights title shows the total McFadden value", grepl("Total McFadden pseudo-R-square = [0-9.]+", js(b, "(document.querySelector('#weights_plot .gtitle')||{}).textContent || ''")))
p0 <- js(b, "document.getElementById('prof-pred').dataset.pred")
t0 <- Sys.time(); js(b, "Shiny.setInputValue('pin_2', 0)")
for (k in 1:40) { Sys.sleep(0.025); if (!identical(js(b, "document.getElementById('prof-pred').dataset.pred"), p0)) break }
dt <- as.numeric(Sys.time() - t0, units = "secs")
chk("AT14", "UI: changing a factor updates the prediction within 500 ms", !identical(js(b, "document.getElementById('prof-pred').dataset.pred"), p0) && dt < 0.5, sprintf("%.0f ms", 1000 * dt))
ui_wait_idle(b, 2)
chk("AT14", "profiler has a draggable (editable) current-value line per cell", js(b, "document.querySelectorAll('.prof-cell').length>0 && Array.from(document.querySelectorAll('.prof-cell .js-plotly-plot')).every(function(p){return p._fullLayout && p._fullLayout.shapes && p._fullLayout.shapes.length>0})"))
SS(b, "desktop_6_model"); audit(b, "Tree-variables model tab")
hier_demo(b, list(NULL, "Gender", "MonthlyIncome"))
chk("AT24", "UI: hierarchical tab shows 'Full data, n = 1,470', 3 steps and a verdict per step", grepl("Full data, n = 1,470", js(b, "document.getElementById('hier_n_label').innerText")) &&
    as.integer(js(b, "document.querySelectorAll('#hier_verdict_list li').length")) == 3 && as.integer(js(b, "document.querySelectorAll('#hier_steps tbody tr').length")) == 3,
    js(b, "(document.getElementById('hier_verdict_list')||{}).innerText||''"))
chk("AT24", "UI: no train/full toggle and no interaction picker on the tab", isTRUE(js(b, "!document.querySelector('#hier_rows, #hier_set, [id^=hier_inter]')")))
chk("AT24", "UI: no e-notation in the rendered steps and coefficient tables; p shown as '< 0.001' or 3 decimals", isTRUE(js(b, "(function(ids){ return ids.map(function(i){ return Array.from(document.querySelectorAll('#' + i + ' td')).map(function(c){return c.innerText}).join(' | '); }).join(' | ').match(/[0-9]e[-+]?[0-9]/i) === null; })(['hier_steps','hier_coef_table']) && Array.from(document.querySelectorAll('#hier_coef_table tbody tr')).length > 0 && Array.from(document.querySelectorAll('#hier_coef_table tbody tr')).every(function(r){ return /^(< 0\\.001|[01]\\.[0-9]{3})$/.test(r.cells[3].innerText.trim()); })")),
    js(b, "Array.from(document.querySelectorAll('#hier_coef_table tbody tr')).map(function(r){return r.innerText.replace(/\\t/g,' ')}).join(' / ')"))
SS(b, "desktop_hier"); audit(b, "Hierarchical regression tab")
tab(b, "eda"); ui_wait_idle(b, 3)
chk("AT25", "UI: EDA shows 'Full data, n = 1,470', a heatmap, a distribution, a pairwise view and the missing summary", grepl("Full data, n = 1,470", js(b, "document.getElementById('eda_n_label').innerText")) &&
    isTRUE(js(b, "['eda_cor_plot','eda_dist_plot','eda_pair_plot'].every(function(i){ return !!document.querySelector('#' + i + ' .plot-container'); }) && document.querySelectorAll('#eda_missing_table tbody tr').length > 0")))
js(b, "Shiny.setInputValue('eda_cor_method', 'spearman'); Shiny.setInputValue('eda_cor_order', 'clustered'); 1"); ui_wait_idle(b, 2)
chk("AT25", "UI: Spearman / clustered toggles redraw the heatmap", grepl("\\brho\\b", js(b, "Array.from(document.querySelectorAll('#eda_cor_plot text')).map(function(t){return t.textContent}).join(' ')")))
HEAT_JS <- "(function(){ var el = document.getElementById('eda_cor_plot'); var gd = el.classList.contains('js-plotly-plot') ? el : el.querySelector('.js-plotly-plot'); var tr = gd.data[0]; var v = tr.x, n = v.length, z = tr.z; var an = gd.layout.annotations || []; var diagBlank = z.every(function(row, i){ return row[i] === null || row[i] === undefined || (typeof row[i] === 'number' && isNaN(row[i])); }); var noDiagLab = an.every(function(a){ return a.x !== a.y; }); var lum = function(r){ var e = r < 0 ? [122,128,136] : [31,58,95]; var t = Math.abs(r); var c = [0,1,2].map(function(k){ var x = (255 + (e[k]-255)*t)/255; return x <= 0.03928 ? x/12.92 : Math.pow((x+0.055)/1.055, 2.4); }); return 0.2126*c[0]+0.7152*c[1]+0.0722*c[2]; }; var dk = 0; var hv = tr.text; var hoverOk = v.every(function(a, i){ return v.every(function(b, j){ return i === j ? /same variable/.test(hv[i][j]) : /r = -?[0-9.]+ \\(n = /.test(hv[i][j]); }); }) && tr.hoverinfo === 'text'; var okCol = an.every(function(a){ var L = lum(parseFloat(a.text)); var w = 1.05/(L+0.05), d = (Math.max(L,dk)+0.05)/(Math.min(L,dk)+0.05); return ((a.font.color === '#FFFFFF') === (w >= d)) && Math.max(w, d) >= 4.5; }); var anyWhite = an.some(function(a){ return a.font.color === '#FFFFFF'; }) || !an.some(function(a){ return Math.abs(parseFloat(a.text)) >= 0.85; }); var whiteDark = an.every(function(a){ return Math.abs(parseFloat(a.text)) < 0.85 || parseFloat(a.text) < 0 || a.font.color === '#FFFFFF'; }); return JSON.stringify({n: n, labels: an.length, diagBlank: diagBlank, noDiagLab: noDiagLab, okCol: okCol, anyWhite: anyWhite, whiteDark: whiteDark, hoverOk: hoverOk}); })()"
jsj <- function(b, code) tryCatch(jsonlite::fromJSON(js(b, code)), error = function(e) list(err = conditionMessage(e)))
hj <- jsj(b, HEAT_JS)
chk("AT25", "UI: heatmap diagonal is blank (no value, no label) and labels cover only off-diagonal cells", isTRUE(hj$diagBlank) && isTRUE(hj$noDiagLab) && isTRUE(hj$labels == hj$n * (hj$n - 1)), js(b, HEAT_JS))
chk("AT25", "UI: heatmap label colour chosen by luminance (white on dark cells, black on light cells, >= 4.5:1 WCAG AA)", isTRUE(hj$okCol) && isTRUE(hj$anyWhite) && isTRUE(hj$whiteDark), js(b, HEAT_JS))
chk("AT25", "UI: heatmap hover still shows r and n on every off-diagonal cell (diagonal says 'same variable')", isTRUE(hj$hoverOk), js(b, HEAT_JS))
sel_set(b, "eda_dist_var", "EducationField"); ui_wait_idle(b, 2)   # through the dropdown, so the screenshot's control matches the chart
SMB <- "JSON.stringify({note: (document.getElementById('eda_dist_small')||{}).innerText||'', badge: !!document.querySelector('#eda_dist_small .badge-small[data-gloss=small_n]'), cols: (function(){ var el = document.getElementById('eda_dist_plot'); var gd = el.classList.contains('js-plotly-plot') ? el : el.querySelector('.js-plotly-plot'); var t = gd.data[0]; var i = t.y.indexOf('Human Resources'); var j = t.y.indexOf('Life Sciences'); return [t.marker.color[i], t.marker.line.color[i], t.marker.color[j]]; })()})"
sm <- jsj(b, SMB)
chk("AT16", "UI (S1): Explore distribution flags IBM EducationField 'Human Resources' (n = 27) with the n<30 badge and grey/amber bar", grepl("Human Resources \\(n = 27\\)", sm$note) && isTRUE(sm$badge) &&
    isTRUE(identical(sm$cols, c("#BFC4CA", "#B26B00", "#1F3A5F"))), js(b, SMB))
chk("AT25", "UI: no e-notation in the rendered missing-values and Cramer's V tables", isTRUE(js(b, "(function(ids){ return ids.map(function(i){ return Array.from(document.querySelectorAll('#' + i + ' td')).map(function(c){return c.innerText}).join(' | '); }).join(' | ').match(/[0-9]e[-+]?[0-9]/i) === null; })(['eda_missing_table','eda_cramers_table']) && document.querySelectorAll('#eda_cramers_table tbody td').length > 1")))
js(b, "document.querySelector('#eda_cor_method input[value=spearman]').click(); document.querySelector('#eda_cor_order input[value=clustered]').click(); 1"); ui_wait_idle(b, 2)
SS(b, "desktop_eda"); audit(b, "Explore data tab")
tab(b, "help")
chk("AT22", "Help tab shows the full glossary", as.integer(js(b, "document.querySelectorAll('#glossary dt[data-gloss-term]').length")) == nrow(GLOSSARY), sprintf("%s of %d terms", js(b, "document.querySelectorAll('#glossary dt[data-gloss-term]').length"), nrow(GLOSSARY)))
tab(b, "tree"); js(b, "var e=document.getElementById('btn_go').closest('.gtip'); e._dtpTip.show(); 1"); Sys.sleep(0.6)
chk("AT22", "a tooltip shows the glossary wording on hover (Go button)", identical(js(b, "(function(){ var e = document.getElementById('btn_go').closest('.gtip'), id = e.getAttribute('aria-describedby'), t = id && document.getElementById(id); return ((t && t.querySelector('.tooltip-inner')) || document.querySelector('.tooltip .tooltip-inner') || {}).innerText || ''; })()"), gloss("go")))
js(b, "document.getElementById('btn_go').closest('.gtip')._dtpTip.hide(); 1"); tab(b, "help")
SS(b, "desktop_7_help")
# regression sample
tab(b, "data"); load_sample(b, "concrete")
chk("AT1", "UI badge: Concrete strength -> Regression", grepl("^Regression tree", badge(b)), badge(b))
tab(b, "tree"); click(b, "btn_go"); real_leaf_clicks(b, "jittered plot"); shot_graph(b, "desktop_graph_jitter")
click(b, "btn_reset"); for (i in 1:4) click(b, "btn_split"); js(b, "window.scrollTo(0,0); 1"); SS(b, "desktop_3b_tree_regression")
tab(b, "model"); ui_wait_idle(b, 4)
chk("AT15", "Tab 6 shows OLS with LMG for a continuous Y", grepl("Model: OLS", js(b, "document.getElementById('model-badge').innerText")))
SS(b, "desktop_6b_model_regression"); audit(b, "Tab 6 (regression)")
for (k in c("penguins", "ibm_js", "diamonds")) { tab(b, "data"); load_sample(b, k)
  want <- if (k == "diamonds") "^Regression" else "^Classification"
  chk("AT1", paste("UI badge:", k), grepl(want, badge(b)), badge(b)) }
tab(b, "model"); ui_wait_idle(b, 4); SS(b, "desktop_6c_model_diamonds")
tab(b, "data"); load_sample(b, "penguins"); hier_demo(b, list("bill_len", "island"))
chk("AT24", "UI: warnings and notes show (common sample, separation) next to the verdicts", isTRUE(js(b, "!!document.getElementById('hier_warnings') && !!document.getElementById('hier_notes')")), js(b, "(document.getElementById('hier_warnings')||{}).innerText||''"))
GREY_JS <- "JSON.stringify(Array.from(document.querySelectorAll('#hier_coef_table tbody tr')).map(function(r){ var c = r.cells[r.cells.length-1].innerText.trim(); return {term: r.cells[0].innerText.trim(), note: c, color: getComputedStyle(r).color, bg: getComputedStyle(r).backgroundColor}; }))"
gr <- jsj(b, GREY_JS); if (is.null(gr$note)) gr <- data.frame(term = character(0), note = character(0), color = character(0)); fl <- gr$note == "Unreliable: groups perfectly separated"
chk("AT24", "UI: separation flags rows (islandTorgersen included) with the note, greyed out, and a note under the table", any(fl) && any(grepl("islandTorgersen", gr$term[fl])) && all(gr$color[fl] == "rgb(138, 144, 153)") && all(gr$color[!fl] != "rgb(138, 144, 153)") &&
    grepl("perfectly separated", js(b, "(document.getElementById('hier_coef_note_text')||{}).innerText||''")), paste(gr$term[fl], collapse = ", "))
chk("AT24", "UI: no e-notation in the separated-step tables", isTRUE(js(b, "(function(ids){ return ids.map(function(i){ return Array.from(document.querySelectorAll('#' + i + ' td')).map(function(c){return c.innerText}).join(' | '); }).join(' | ').match(/[0-9]e[-+]?[0-9]/i) === null; })(['hier_steps','hier_coef_table'])")))
js(b, "document.getElementById('hier_coef_table').scrollIntoView({block: 'end'}); 1"); Sys.sleep(0.6)
img <- b$Page$captureScreenshot(format = "png")   # the viewport, scrolled so the greyed coefficient rows are visible
writeBin(jsonlite::base64_dec(img$data), file.path(SHOT_DIR, paste0(tag, "desktop_hier_warning.png"))); js(b, "window.scrollTo(0, 0); 1")
chk("AT17", "no raw R error text on any visited tab (desktop)", !isTRUE(raw_err_text(b)) && !nzchar(visible_errors(b)), visible_errors(b))
chk("AT17", "no browser console errors (desktop)", length(attr(b, "errs")$list) == 0, paste(attr(b, "errs")$list, collapse = " | "))
b$close()

# ---------------- phone ----------------
m <- ui_open(url, 390, 844, mobile = TRUE)
SS(m, "phone_1_data")
js(m, "document.querySelector('.navbar-toggler') && document.querySelector('.navbar-toggler').click()"); Sys.sleep(0.5)
tab(m, "tree"); js(m, "var t=document.querySelector('.navbar-collapse.show'); if(t) document.querySelector('.navbar-toggler').click()"); Sys.sleep(0.5)
chk("AT17", "phone: primary controls reachable with >= 44 px targets", js(m, "['btn_split','btn_prune','btn_go','btn_undo','btn_redo'].every(function(id){var r=document.getElementById(id).getBoundingClientRect(); return r.width>=44 && r.height>=44 && r.left>=0 && r.right<=392})"))
s0 <- splits(m); click(m, "btn_split"); s1 <- splits(m); click(m, "btn_prune"); s2 <- splits(m); click(m, "btn_undo"); s3 <- splits(m); click(m, "btn_redo"); s4 <- splits(m)
click(m, "btn_undo"); js(m, "document.getElementById('node-2').click()"); ui_wait_idle(m); click(m, "btn_split_specific"); ui_wait_idle(m, 1.5)
js(m, "Shiny.setInputValue('ss_var','Age')"); ui_wait_idle(m); js(m, "Shiny.setInputValue('ss_cut', 30)"); ui_wait_idle(m); click(m, "ss_apply"); s5 <- splits(m)
js(m, "document.getElementById('node-2').click()"); ui_wait_idle(m); click(m, "btn_lock"); lk <- js(m, "!!document.querySelector('#node-2 .lockico')"); click(m, "btn_prune_below"); s6 <- splits(m)
chk("AT7", "phone (390 px): Split, Prune, Undo, Redo, Split Specific, Lock, Prune Below", identical(c(s0, s1, s2, s3, s4, s5, s6), c(0L, 1L, 0L, 1L, 0L, 2L, 1L)) && isTRUE(lk), paste(s0, s1, s2, s3, s4, s5, s6, lk))
click(m, "btn_lock"); click(m, "btn_go"); SS(m, "phone_3_tree"); audit(m, "phone Tree tab")
# ---- v1.2 node menu (phone): long-press opens the menu at the node; details open a bottom sheet ----
m$Emulation$setTouchEmulationEnabled(enabled = TRUE, maxTouchPoints = 1); click(m, "btn_reset"); js(m, "window.scrollTo(0, 0); 1")
rp1 <- long_press(m, "1"); mp <- menu_state(m)
chk("AT26", "phone: a long-press on the root opens the node menu anchored at the node, within the 390 px screen", anchored(mp, rp1) && mp$node == "1" && mp$rows >= 10, sprintf("menu at (%.0f, %.0f) w %.0f; node bottom %.0f", mp$left, mp$top, mp$width, rp1$bottom))
audit(m, "phone node menu (open)")
vshot(m, "v12_phone_menu")
cdp_click(m, ".menu-act[data-act='details']"); ui_wait_idle(m, 1.5)
sh <- jsonlite::fromJSON(js(m, "(function(){ var d = document.getElementById('node-drawer'), r = d.getBoundingClientRect(); return JSON.stringify({open: d.classList.contains('open'), bottom: r.bottom, top: r.top, w: r.width, vw: window.innerWidth, vh: window.innerHeight}); })()"))
chk("AT26", "phone: the node panel is a bottom sheet (full width, docked at the bottom, at most 70% of the screen)", isTRUE(sh$open) && abs(sh$bottom - sh$vh) < 2 && abs(sh$w - sh$vw) < 2 && sh$top >= 0.29 * sh$vh, sprintf("sheet %.0f-%.0f of %.0f", sh$top, sh$bottom, sh$vh))
vshot(m, "v12_phone_sheet")
js(m, "document.querySelector('.drawer-close').click(); 1"); Sys.sleep(0.5)

tab(m, "report"); SS(m, "phone_4_report")
tab(m, "model"); ui_wait_idle(m, 4)
chk("AT17", "phone: one profiler cell per row", js(m, "var c=document.querySelectorAll('.prof-cell'); c.length<2 || c[1].getBoundingClientRect().top >= c[0].getBoundingClientRect().bottom - 1"))
SS(m, "phone_6_model"); audit(m, "phone Tab 6")
js(m, "document.querySelector('.navbar-toggler') && document.querySelector('.navbar-toggler').click()"); Sys.sleep(0.5)
hier_demo(m, list(NULL, "Gender")); js(m, "var t=document.querySelector('.navbar-collapse.show'); if(t) document.querySelector('.navbar-toggler').click(); 1"); Sys.sleep(0.5)
SS(m, "phone_hier"); audit(m, "phone Hierarchical tab")
js(m, "document.querySelector('.navbar-toggler') && document.querySelector('.navbar-toggler').click()"); Sys.sleep(0.5)
tab(m, "eda"); js(m, "var t=document.querySelector('.navbar-collapse.show'); if(t) document.querySelector('.navbar-toggler').click(); 1"); ui_wait_idle(m, 3)
chk("AT25", "phone: EDA charts fit the 390 px screen", isTRUE(js(m, "['eda_cor_plot','eda_dist_plot','eda_pair_plot'].every(function(i){ var r = document.getElementById(i).getBoundingClientRect(); return r.width > 0 && r.right <= 392; })")))
SS(m, "phone_eda"); audit(m, "phone EDA tab")
chk("AT17", "no raw R error text (phone)", !isTRUE(raw_err_text(m)) && !nzchar(visible_errors(m)), visible_errors(m))
chk("AT17", "no browser console errors (phone)", length(attr(m, "errs")$list) == 0, paste(attr(m, "errs")$list, collapse = " | "))
m$close()
write_results(file.path(Sys.getenv("DTP_TEST_OUT", "test_output"), paste0("at_ui_results", if (nzchar(tag)) paste0("_", sub("_$", "", tag)) else "", ".csv")))
cat(sprintf("\nUI checks: %d pass, %d fail\n", sum(AT$res$pass), sum(!AT$res$pass)))
stop_server()
