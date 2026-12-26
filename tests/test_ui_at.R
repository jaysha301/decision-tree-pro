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
  a <- json_val(b, tooltip_audit_js)
  chk("AT22", paste("every control/metric/chart/header has a glossary tooltip -", where), a$nbad == 0 && a$n > 0, sprintf("%d elements checked; %d missing %s", a$n, a$nbad, paste(a$bad, collapse = "; ")))
}

# Real pointer clicks (CDP mouse events) on the partition graph: several columns x heights near the top, middle and bottom.
leaf_cols_js <- "(function(){ var el = document.getElementById('leaf_plot'); el.scrollIntoView({block: 'center'}); var tr = el.data.filter(function(t){ return t.customdata && t.width && t.width.length > 1 && t.showlegend === false && t.visible !== 'legendonly'; })[0];
  var xs = tr.x, w = tr.width, ids = tr.customdata, n = xs.length, idx = [0, Math.floor(n / 2), n - 1];
  var nar = 0; for (var i = 0; i < n; i++) if (w[i] < w[nar]) nar = i; idx.push(nar);
  idx = idx.filter(function(v, i, a){ return a.indexOf(v) === i; });
  return JSON.stringify(idx.map(function(i){ return {leaf: String(ids[i]), xmid: xs[i], x0: xs[i] - w[i] / 2, w: w[i]}; })); })()"
leaf_px_js <- "(function(x, f){ var el = document.getElementById('leaf_plot'), fl = el._fullLayout, r = el.getBoundingClientRect();
  return JSON.stringify({x: r.left + fl.xaxis._offset + fl.xaxis.l2p(x), y: r.top + fl.yaxis._offset + f * fl.yaxis._length}); })(%f, %f)"
real_leaf_clicks <- function(b, label) {
  js(b, "document.getElementById('leaf_plot').scrollIntoView({block: 'center'}); 1"); Sys.sleep(0.4)   # the whole chart on screen, clear of the fixed navbar
  cols <- json_val(b, leaf_cols_js); res <- character(0); ok <- 0; tot <- 0
  for (k in seq_len(nrow(cols))) for (f in c(0.03, 0.5, 0.97)) for (xo in c(0.5, 0.15)) {
    pt <- json_val(b, sprintf(leaf_px_js, cols$x0[k] + xo * cols$w[k], f))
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
  r <- json_val(b, "(function(){ var e = document.querySelector(\".gcard[data-gloss='leaf_graph']\"), r = e.getBoundingClientRect(); return JSON.stringify({x: r.left + window.scrollX, y: r.top + window.scrollY, w: r.width, h: r.height}); })()")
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
json_val <- function(b, code, fallback = list(ok = FALSE)) {
  val <- tryCatch(js(b, code), error = function(e) NULL)
  if (is.null(val) || (length(val) == 1 && is.na(val)) || (is.character(val) && !nzchar(val))) {
    fallback$err <- "empty eval"
    return(fallback)
  }
  tryCatch(jsonlite::fromJSON(val), error = function(e) { fallback$err <- conditionMessage(e); fallback })
}
node_rect <- function(b, id) json_val(b, sprintf("(function(){ var e = document.getElementById('node-%s'); if (!e) return JSON.stringify({x: 0, y: 0, left: 0, top: 0, bottom: 0, right: 0, missing: true}); e.scrollIntoView({block: 'center', inline: 'center'}); var r = e.getBoundingClientRect(); return JSON.stringify({x: r.left + r.width / 2, y: r.top + Math.min(r.height / 2, 24), left: r.left, top: r.top, bottom: r.bottom, right: r.right}); })()", id), fallback = list(x = 0, y = 0, left = 0, top = 0, bottom = 0, right = 0, missing = TRUE))
right_click <- function(b, id) { node_rect(b, id); Sys.sleep(0.4); r <- node_rect(b, id)
  b$Input$dispatchMouseEvent(type = "mouseMoved", x = r$x, y = r$y)
  b$Input$dispatchMouseEvent(type = "mousePressed", x = r$x, y = r$y, button = "right", buttons = 2, clickCount = 1)
  b$Input$dispatchMouseEvent(type = "mouseReleased", x = r$x, y = r$y, button = "right", buttons = 0, clickCount = 1); ui_wait_idle(b, 1.5); r }
long_press <- function(m, id) { node_rect(m, id); Sys.sleep(0.4); r <- node_rect(m, id)
  m$Input$dispatchTouchEvent(type = "touchStart", touchPoints = list(list(x = r$x, y = r$y))); Sys.sleep(0.9)
  m$Input$dispatchTouchEvent(type = "touchEnd", touchPoints = list()); ui_wait_idle(m, 1.5); r }
MENU_JS <- "(function(){ var m = document.getElementById('node-menu'); if (!m) return JSON.stringify({open: false, node: '', content_node: '', left: 0, top: 0, bottom: 0, width: 0, rows: 0, vars: [], lws: [], vw: window.innerWidth});
  var r = m.getBoundingClientRect(), inner = m.querySelector('.menu-inner');
  var rows = Array.from(m.querySelectorAll('table.menu-cands tbody tr')).filter(function(t){ return t.querySelector('.menu-split'); });
  return JSON.stringify({open: m.classList.contains('open'), node: m.getAttribute('data-node') || '', content_node: inner ? inner.getAttribute('data-node') : '', left: r.left, top: r.top, bottom: r.bottom, width: r.width,
    rows: rows.length, vars: rows.map(function(t){ return t.querySelector('.menu-split').getAttribute('data-var'); }), lws: rows.map(function(t){ return parseFloat(t.cells[3].innerText); }), vw: window.innerWidth}); })()"
menu_state <- function(b) {
  ms <- json_val(b, MENU_JS, fallback = list(open = FALSE, node = "", content_node = "", left = 0, top = 0, bottom = 0, width = 0, rows = 0, vars = character(), lws = numeric(), vw = 0))
  if (is.null(ms$open)) ms$open <- FALSE
  ms
}
anchored <- function(ms, r) isTRUE(ms$open) && ((ms$top >= r$bottom - 1 && ms$top <= r$bottom + 14) || (ms$bottom <= r$top + 1 && ms$bottom >= r$top - 14)) && ms$left <= r$right && ms$left + ms$width >= r$left && ms$left >= 0 && ms$left + ms$width <= ms$vw + 1
vshot <- function(b, name) { js(b, "document.querySelectorAll('.tooltip').forEach(function(t){ t.remove(); }); 1"); img <- b$Page$captureScreenshot(format = "png"); write_shot_png(file.path(SHOT_DIR, paste0(tag, name, ".png")), jsonlite::base64_dec(img$data)) }
wait_for <- function(b, cond, secs = 8) { t0 <- Sys.time(); while (!isTRUE(js(b, cond)) && as.numeric(Sys.time() - t0, units = "secs") < secs) Sys.sleep(0.25); isTRUE(js(b, cond)) }
jsj <- function(b, code) json_val(b, code)
set_vp <- function(b, w, h, mobile = FALSE) { b$Emulation$setDeviceMetricsOverride(width = w, height = h, deviceScaleFactor = 1, mobile = mobile); Sys.sleep(0.8); js(b, "window.dispatchEvent(new Event('resize')); 1"); ui_wait_idle(b, 1) }
mouse_drag <- function(b, x, y, dx, dy, steps = 8) {
  b$Input$dispatchMouseEvent(type = "mouseMoved", x = x, y = y); b$Input$dispatchMouseEvent(type = "mousePressed", x = x, y = y, button = "left", buttons = 1, clickCount = 1)
  for (k in seq_len(steps)) { b$Input$dispatchMouseEvent(type = "mouseMoved", x = x + dx * k / steps, y = y + dy * k / steps, button = "left", buttons = 1); Sys.sleep(0.03) }
  b$Input$dispatchMouseEvent(type = "mouseReleased", x = x + dx, y = y + dy, button = "left", buttons = 0, clickCount = 1); ui_wait_idle(b, 1) }
touch_drag <- function(m, x, y, dx, dy, steps = 8) {
  m$Input$dispatchTouchEvent(type = "touchStart", touchPoints = list(list(x = x, y = y)))
  for (k in seq_len(steps)) { m$Input$dispatchTouchEvent(type = "touchMove", touchPoints = list(list(x = x + dx * k / steps, y = y + dy * k / steps))); Sys.sleep(0.03) }
  m$Input$dispatchTouchEvent(type = "touchEnd", touchPoints = list()); ui_wait_idle(m, 1) }
HINT_JS <- "JSON.stringify((function(){ var h = document.getElementById('node-hint'), cs = getComputedStyle(h), vis = function(s){ var e = h.querySelector(s); return !!e && getComputedStyle(e).display !== 'none'; }; var r = h.getBoundingClientRect(), t = document.querySelector('.tree-root').getBoundingClientRect();
  return {pulse: h.classList.contains('pulse'), anim: cs.animationName, mouse: vis('.hint-mouse'), touch: vis('.hint-touch'), text: h.innerText, gloss: h.getAttribute('data-gloss'), near: r.height > 0 && t.top - r.bottom < 120 && t.top >= r.bottom - 1}; })())"
FOC_JS <- "JSON.stringify((function(){ var all = Array.from(document.querySelectorAll('.tree-root .nbox')); var bs = all.filter(function(b){ return !b.classList.contains('small'); }); var rows = bs.map(function(b){ return b.querySelector('tr.focus-row'); }); var r0 = rows[0];
  var other = r0 ? Array.from(r0.parentNode.querySelectorAll('tr')).filter(function(t){ return t !== r0 && t.querySelector('td'); })[0] : null;
  var cs = r0 ? getComputedStyle(r0.querySelector('td.fc-rate')) : null, cc = r0 ? getComputedStyle(r0.querySelector('td.fc-count')) : null, co = other ? getComputedStyle(other.querySelector('td.fc-rate')) : null;
  return {all: all.every(function(b){ return !!b.querySelector('tr.focus-row'); }) && bs.length > 0, n: all.length, nfull: bs.length, cls: rows.map(function(r){ return r ? r.getAttribute('data-class') : ''; }), fw: cs ? cs.fontWeight : '', cfw: cc ? cc.fontWeight : '', color: cs ? cs.color : '', bg: cs ? cs.backgroundColor : '',
    size: cs ? parseFloat(cs.fontSize) : 0, osize: co ? parseFloat(co.fontSize) : 0, ofw: co ? co.fontWeight : '', focus: (document.getElementById('focus_class')||{}).value || '', sort: (document.getElementById('leaf_sort_level')||{}).value || ''}; })())"
BR_JS <- "JSON.stringify((function(){ var ps = Array.from(document.querySelectorAll('svg.tree-edges path.edge')); var n1 = Number(document.getElementById('node-1').dataset.n), rr = document.querySelector('.tree-root').getBoundingClientRect(), k = (window.DTP_LAYOUT && window.DTP_LAYOUT.scale()) || 1;
  return {np: ps.length, nb: document.querySelectorAll('.tree-root .nbox').length,
    ok: ps.every(function(p){ var n = Number(p.dataset.n); return Math.abs(Number(p.getAttribute('stroke-width')) - Math.max(1.5, 16 * n / n1)) < 0.01 && /n = [0-9,]+/.test(p.querySelector('title').textContent); }),
    mono: ps.every(function(p){ return ps.every(function(q){ return Number(p.dataset.n) <= Number(q.dataset.n) || Number(p.getAttribute('stroke-width')) >= Number(q.getAttribute('stroke-width')); }); }),
    ends: ps.every(function(p){ var c = document.getElementById('node-' + p.dataset.child).getBoundingClientRect(); var m = p.getAttribute('d').match(/(-?[0-9.]+),(-?[0-9.]+)$/); return Math.abs(Number(m[1]) - (c.left + c.width / 2 - rr.left) / k) < 1.5 && Math.abs(Number(m[2]) - (c.top - rr.top) / k) < 1.5; }),
    legend: !!document.querySelector('.branch-legend[data-gloss=branch_width]'), title: ps.length ? ps[0].querySelector('title').textContent : ''}; })())"
POS_JS <- "JSON.stringify((function(){ var r = function(id){ var e = document.getElementById('node-' + id); if (!e) return null; var b = e.getBoundingClientRect(); return {x: b.left, y: b.top}; }; return {n2: r('2'), n4: r('4'), n5: r('5'), sel: (document.querySelector('.nbox.sel')||{dataset:{}}).dataset.node || '', splits: Number(document.querySelector('.tree-root').dataset.splits), menu: document.getElementById('node-menu').classList.contains('open'), tf: document.getElementById('node-2').style.transform, tf4: (document.getElementById('node-4')||{style:{}}).style.transform || '', k: window.DTP_LAYOUT.scale()}; })())"
MENU_FIT_JS <- "JSON.stringify((function(){ var m = document.getElementById('node-menu'), mr = m.getBoundingClientRect(), vw = document.documentElement.clientWidth, vh = window.innerHeight;
  var cust = Array.from(m.querySelectorAll('.menu-custom')); var t = m.querySelector('table.menu-cands'); var bad = [];
  m.querySelectorAll('.rule-cell, .var-cell, th, .menu-acts .btn').forEach(function(el){ var w = document.createTreeWalker(el, NodeFilter.SHOW_TEXT), tn; while ((tn = w.nextNode())) { var re = /[^\\s_,]+/g, mm; while ((mm = re.exec(tn.data))) { var rg = document.createRange(); rg.setStart(tn, mm.index); rg.setEnd(tn, mm.index + mm[0].length); var tops = {}; Array.from(rg.getClientRects()).forEach(function(x){ if (x.width > 0) tops[Math.round(x.top)] = 1; }); if (Object.keys(tops).length > 1) bad.push(mm[0]); } } });
  var acts = Array.from(m.querySelectorAll('.menu-acts .btn')).map(function(e){ return e.offsetHeight; });
  return {left: mr.left, right: mr.right, top: mr.top, bottom: mr.bottom, width: mr.width, height: mr.height, vw: vw, vh: vh, sheet: m.classList.contains('as-sheet'), resize: getComputedStyle(m).resize, moved: m.getAttribute('data-moved') || '',
    custom_in: cust.length > 0 && cust.every(function(c){ var r = c.getBoundingClientRect(); return r.left >= mr.left && r.right <= mr.right - 1 && r.right <= vw && r.width > 20; }),
    hscroll: t ? (t.getBoundingClientRect().width > m.clientWidth + 1) : true, broken: bad.slice(0, 5), nbroken: bad.length, acts_one_line: acts.length > 0 && Math.max.apply(null, acts) - Math.min.apply(null, acts) <= 1}; })())"
cdp_click <- function(b, sel) { r <- json_val(b, sprintf("(function(){ var e = document.querySelector(%s); if (!e) return JSON.stringify({x: 0, y: 0, missing: true}); e.scrollIntoView({block: 'nearest'}); var r = e.getBoundingClientRect(); return JSON.stringify({x: r.left + r.width / 2, y: r.top + r.height / 2}); })()", jsonlite::toJSON(sel, auto_unbox = TRUE)))
  if (isTRUE(r$missing) || is.null(r$x)) return(invisible(r))
  b$Input$dispatchMouseEvent(type = "mouseMoved", x = r$x, y = r$y); b$Input$dispatchMouseEvent(type = "mousePressed", x = r$x, y = r$y, button = "left", buttons = 1, clickCount = 1)
  b$Input$dispatchMouseEvent(type = "mouseReleased", x = r$x, y = r$y, button = "left", buttons = 0, clickCount = 1); ui_wait_idle(b, 1.2) }

# ---------------- desktop ----------------
b <- ui_open(url, 1366, 768)
chk("AT1", "UI badge: IBM Attrition -> Classification", grepl("^Classification tree", badge(b)), badge(b))
chk("AT17", "light theme (v2.0 Guided Studio bluish palette: #F4F8FD page background, #16243B dark slate text)", js(b, "getComputedStyle(document.body).backgroundColor") == "rgb(244, 248, 253)" && js(b, "getComputedStyle(document.body).color") == "rgb(22, 36, 59)", paste(js(b, "getComputedStyle(document.body).backgroundColor"), js(b, "getComputedStyle(document.body).color")))
chk("AT17", "Upload drop zone and Built-In Dataset cards visible without scrolling at 1366x768 (v2.0 data-first landing)", js(b, "(function(){ var dz = document.getElementById('dropzone'), up = document.getElementById('upload'), cards = Array.from(document.querySelectorAll('.builtin-card .ds-card'));
  if (!dz || !up || !cards.length) return false; var vis = function(el){ var r = el.getBoundingClientRect(); return r.height > 0 && r.width > 0 && r.bottom <= 768 && r.top >= 0; };
  return vis(dz) && vis(up.closest('.shiny-input-container') || up) && cards.every(vis); })()"))
SS(b, "desktop_1_data"); audit(b, "Data tab")
tab(b, "partition")
chk("AT9", "(a) default shows only Training and Test cards", js(b, "document.getElementById('set-cards').dataset.nsets") == "2")
SS(b, "desktop_2_partition"); audit(b, "Partition tab")
js(b, "Shiny.setInputValue('test_pct', 20); Shiny.setInputValue('add_valid', true); Shiny.setInputValue('valid_pct', 20);"); ui_wait_idle(b); click(b, "apply_part"); ui_wait_idle(b, 2)
chk("AT9", "(c) ticking Add a Validation set shows a third card", js(b, "document.getElementById('set-cards').dataset.nsets") == "3")
js(b, "Shiny.setInputValue('test_pct', 30); Shiny.setInputValue('add_valid', false); Shiny.setInputValue('valid_pct', 20);"); ui_wait_idle(b); click(b, "apply_part"); ui_wait_idle(b, 2)
tab(b, "tree")
# ---- v1.2.1: glowing hint above the tree (before any menu has been opened), SVG Split icon ----
h0 <- jsj(b, HINT_JS)
chk("V122", "UI: a glowing, pulsing 'Right-click any node' hint sits just above the tree, with its glossary tooltip", isTRUE(h0$pulse) && identical(h0$anim, "dtp-glow") && isTRUE(h0$mouse) && !isTRUE(h0$touch) && identical(h0$gloss, "node_menu") && isTRUE(h0$near), js(b, HINT_JS))
set_vp(b, 1280, 800); js(b, "document.getElementById('node-hint').scrollIntoView({block: 'center'}); 1"); vshot(b, "v121_d1280_hint")
set_vp(b, 1024, 768); js(b, "document.getElementById('node-hint').scrollIntoView({block: 'center'}); 1"); vshot(b, "v121_d1024_hint"); set_vp(b, 1366, 768); js(b, "window.scrollTo(0, 0); 1")
b$Emulation$setEmulatedMedia(features = list(list(name = "prefers-reduced-motion", value = "reduce"))); Sys.sleep(0.3); hr <- jsj(b, HINT_JS)
b$Emulation$setEmulatedMedia(media = "", features = list()); Sys.sleep(0.3)   # back to the browser default
chk("V122", "UI: the hint does not animate when the user prefers reduced motion", identical(hr$anim, "none") && isTRUE(hr$pulse), hr$anim)
js(b, "document.getElementById('node-hint').scrollIntoView({block: 'center'}); 1"); Sys.sleep(0.8)
hh <- json_val(b, "(function(){ var r = document.getElementById('node-hint').getBoundingClientRect(); return JSON.stringify({x: r.left + r.width / 2, y: r.top + r.height / 2}); })()")
Sys.sleep(0.3); b$Input$dispatchMouseEvent(type = "mouseMoved", x = hh$x, y = hh$y); Sys.sleep(0.4); hv <- jsj(b, HINT_JS); b$Input$dispatchMouseEvent(type = "mouseMoved", x = 2, y = 2); js(b, "window.scrollTo({top: 0, behavior: 'instant'}); 1"); Sys.sleep(0.5)
chk("V122", "UI: hovering the hint stops the pulse", !isTRUE(hv$pulse))
js(b, "document.getElementById('node-hint').classList.add('pulse'); document.querySelectorAll('.tooltip').forEach(function(t){ t.remove(); }); 1")   # re-armed to check that the first menu open stops it too
chk("V122", "UI m19: the Split button icon is an inline SVG that renders (no font glyph needed)", isTRUE(js(b, "(function(){ var s = document.querySelector('#btn_split svg'); return !!s && s.getBoundingClientRect().width >= 12 && document.getElementById('btn_split').innerText.indexOf('\u2442') < 0; })()")))
chk("V122", "UI: the leaf graph (mosaic) sits above the tree", isTRUE(js(b, "document.getElementById('leaf_plot').getBoundingClientRect().bottom <= document.querySelector('.tree-root').getBoundingClientRect().top")))
chk("AT17", "Split / Prune / Go visible without scrolling at 1366x768", js(b, "['btn_split','btn_prune','btn_go'].every(function(id){var r=document.getElementById(id).getBoundingClientRect(); return r.bottom<=768 && r.top>=0 && r.height>=44})"))
s0 <- splits(b); click(b, "btn_split"); s1 <- splits(b); click(b, "btn_prune"); s2 <- splits(b); click(b, "btn_undo"); s3 <- splits(b); click(b, "btn_redo"); s4 <- splits(b)
click(b, "btn_undo"); js(b, "document.getElementById('node-2').click()"); ui_wait_idle(b)
click(b, "btn_split_specific"); ui_wait_idle(b, 1.5); js(b, "Shiny.setInputValue('ss_var','Age')"); ui_wait_idle(b); js(b, "Shiny.setInputValue('ss_cut', 30)"); ui_wait_idle(b); click(b, "ss_apply"); s5 <- splits(b)
js(b, "document.getElementById('node-2').click()"); ui_wait_idle(b); click(b, "btn_lock"); lk <- js(b, "!!document.querySelector('#node-2 .lockico')")
click(b, "btn_prune_below"); ui_wait_idle(b, 1); pm <- wait_for(b, "!!document.getElementById('prune_confirm_msg')", 4); pm_n <- splits(b); click(b, "prune_confirm"); ui_wait_idle(b, 1); s6 <- splits(b)
chk("V122", "UI m23: Prune Below on a locked node asks first (nothing removed until Prune anyway)", isTRUE(pm) && pm_n == s5, sprintf("asked %s; splits while asking %d", pm, pm_n))
chk("AT7", "desktop: Split, Prune, Undo, Redo, Split Specific, Lock, Prune Below", identical(c(s0, s1, s2, s3, s4, s5, s6), c(0L, 1L, 0L, 1L, 0L, 2L, 1L)) && isTRUE(lk), paste(s0, s1, s2, s3, s4, s5, s6, lk))
click(b, "btn_lock"); click(b, "btn_reset"); click(b, "btn_go")
real_leaf_clicks(b, "mosaic"); shot_graph(b, "desktop_graph_mosaic")
js(b, "window.scrollTo(0,0); 1")
chk("AT16", "every node shows its n; nodes under 30 in any set carry the n<30 badge", js(b, "Array.from(document.querySelectorAll('.nbox')).every(function(n){ var ns = Array.from(n.querySelectorAll('.nlab, .nother')).map(function(e){return parseInt(e.innerText.replace(/[^0-9]/g,''))}); var small = ns.some(function(v){return v<30}); return ns.length>0 && (!small || !!n.querySelector('.badge-small')); })"))
SS(b, "desktop_3_tree"); audit(b, "Tree tab")
# ---- v1.2 node menu (desktop): right-click the root, split on a non-top variable, custom splits, drawer, prune, lock ----
click(b, "btn_reset"); js(b, "window.scrollTo(0, 0); 1")
r1 <- right_click(b, "1"); ms <- menu_state(b)
chk("V122", "UI: the hint stops pulsing after the first menu open", !isTRUE(js(b, "document.getElementById('node-hint').classList.contains('pulse')")))
chk("V12", "UI: a real right-click on the root opens the node menu anchored at that node", anchored(ms, r1) && ms$node == "1" && ms$content_node == "1", sprintf("menu at (%.0f, %.0f), node bottom %.0f, left %.0f", ms$left, ms$top, r1$bottom, r1$left))
chk("V12", "UI: the menu lists every candidate variable, most to least significant by LogWorth", ms$rows >= 10 && !is.unsorted(rev(ms$lws)), paste(utils::head(ms$vars, 4), collapse = " > "))
audit(b, "node menu (open)")
vshot(b, "v12_desktop_menu_root")
third <- ms$vars[3]; cdp_click(b, sprintf(".menu-split[data-var='%s']", third)); ui_wait_idle(b, 1.5)
chk("V12", "UI: clicking a non-top variable in the menu splits the root on it (menu closes)", splits(b) == 1L && !isTRUE(menu_state(b)$open) && grepl(third, js(b, "document.querySelector('#node-2 .nedge').innerText"), fixed = TRUE), third)
r2 <- right_click(b, "2"); js(b, "document.querySelector(\".menu-custom[data-var='Age']\").click(); 1"); ui_wait_idle(b, 2); wait_for(b, "!!document.querySelector('#ss_controls .irs-handle')")
pv0 <- js(b, "(document.querySelector('#ss_preview_box td.prev-n')||{}).innerText||''")
hd <- json_val(b, "(function(){ var h = document.querySelector('#ss_controls .irs-handle'); h.scrollIntoView({block: 'center'}); var r = h.getBoundingClientRect(); return JSON.stringify({x: r.left + r.width / 2, y: r.top + r.height / 2}); })()")
b$Input$dispatchMouseEvent(type = "mouseMoved", x = hd$x, y = hd$y); b$Input$dispatchMouseEvent(type = "mousePressed", x = hd$x, y = hd$y, button = "left", buttons = 1, clickCount = 1)
for (dx in seq(10, 90, by = 10)) { b$Input$dispatchMouseEvent(type = "mouseMoved", x = hd$x + dx, y = hd$y, button = "left", buttons = 1); Sys.sleep(0.05) }
b$Input$dispatchMouseEvent(type = "mouseReleased", x = hd$x + 90, y = hd$y, button = "left", buttons = 0, clickCount = 1); ui_wait_idle(b, 2)
cs <- json_val(b, "JSON.stringify({num: parseFloat(document.getElementById('ss_cut').value), sl: parseFloat($('#ss_cut_slider').data('ionRangeSlider').result.from), n: (document.querySelector('#ss_preview_box td.prev-n')||{}).innerText||'', rule: (document.querySelector('#ss_preview_box td.rule-cell')||{}).innerText||''})")
chk("V12", "UI: custom continuous split: dragging the cut point updates the numeric box and the live child-n preview", abs(cs$num - cs$sl) < 1e-6 && !identical(cs$n, pv0) && grepl(paste("Age <", fmt_num(cs$num)), cs$rule, fixed = TRUE), sprintf("cut %.3f; left n %s -> %s", cs$num, pv0, cs$n))
lwt <- js(b, "(document.getElementById('ss_lw')||{}).innerText||''")
chk("V122", "UI m22: the custom split preview shows both LogWorths, each labelled", grepl("unadjusted (this exact split)", lwt, fixed = TRUE) && grepl("adjusted (as if found by searching", lwt, fixed = TRUE), lwt)
audit(b, "custom split dialog (continuous)")
vshot(b, "v12_desktop_custom_continuous")
click(b, "ss_apply"); ui_wait_idle(b, 1.5)
chk("V12", "UI: Apply makes the custom continuous split at that node", splits(b) == 2L && grepl(paste("Age <", fmt_num(cs$num)), js(b, "document.querySelector('#node-4 .nedge').innerText"), fixed = TRUE), js(b, "document.querySelector('#node-4 .nedge').innerText"))
invisible(right_click(b, "3")); js(b, "document.querySelector(\".menu-custom[data-var='JobRole']\").click(); 1"); ui_wait_idle(b, 2)
if (!wait_for(b, "!!document.querySelector('#ss_right_list .ss-lvl') && !!document.querySelector('#ss_left_list .ss-lvl')")) message("nominal dialog state: ", js(b, "(document.querySelector('.modal-body')||{}).innerText||'no modal'"))
g0 <- json_val(b, "JSON.stringify({L: document.querySelectorAll('#ss_left_list .ss-lvl').length, R: document.querySelectorAll('#ss_right_list .ss-lvl').length})")
cdp_click(b, "#ss_right_list .ss-lvl"); ui_wait_idle(b, 1.5)
g1 <- json_val(b, "JSON.stringify({L: document.querySelectorAll('#ss_left_list .ss-lvl').length, R: document.querySelectorAll('#ss_right_list .ss-lvl').length, left: Array.from(document.querySelectorAll('#ss_left_list .ss-lvl')).map(function(e){ return e.getAttribute('data-level'); }), rule: (document.querySelector('#ss_preview_box td.rule-cell')||{}).innerText||''})")
chk("V12", "UI: custom nominal split: tapping a level moves it between the Left and Right groups (touch-size buttons) and the preview follows", g1$L == g0$L + 1 && g1$R == g0$R - 1 && all(vapply(g1$left, function(l) grepl(l, g1$rule, fixed = TRUE), logical(1))) &&
    isTRUE(js(b, "Array.from(document.querySelectorAll('.ss-lvl')).every(function(e){ return e.getBoundingClientRect().height >= 44; })")), paste(g1$left, collapse = ", "))
audit(b, "custom split dialog (nominal)")
vshot(b, "v12_desktop_nominal_groups")
click(b, "ss_apply"); ui_wait_idle(b, 1.5)
chk("V12", "UI: Apply makes the custom nominal split at that node", splits(b) == 3L && grepl("JobRole in", js(b, "document.querySelector('#node-6 .nedge').innerText"), fixed = TRUE))
invisible(right_click(b, "2")); cdp_click(b, ".menu-act[data-act='details']"); ui_wait_idle(b, 1.5)
dr <- json_val(b, "(function(){ var d = document.getElementById('node-drawer'); if (!d) return JSON.stringify({open: false, right: 0, left: 0, w: 0, vw: window.innerWidth, cw: document.documentElement.clientWidth, sel: '', cand: 0}); var r = d.getBoundingClientRect(); return JSON.stringify({open: d.classList.contains('open'), right: r.right, left: r.left, w: r.width, vw: window.innerWidth, cw: document.documentElement.clientWidth, sel: (document.querySelector('.sel-label')||{}).innerText||'', cand: document.querySelectorAll('#cand_table tbody tr').length}); })()")
chk("V12", "UI: 'Show node details' opens the side drawer with the selected node and the candidate table (tree stays the main canvas)", isTRUE(dr$open) && abs(dr$right - dr$cw) < 2 && dr$w <= 420 && grepl("Node 2", dr$sel) && dr$cand > 0, sprintf("drawer %.0f-%.0f of %.0f; %s", dr$left, dr$right, dr$vw, dr$sel))
chk("V12", "UI: the scattered Selected node / Candidates panels are gone from the main page (they live in the drawer)", isTRUE(js(b, "!!document.querySelector('#node-drawer #node_readout') && !!document.querySelector('#node-drawer #cand_table') && !document.querySelector('.bslib-sidebar-layout > .main > .bslib-grid #cand_table')")))
audit(b, "node drawer (open)")
vshot(b, "v12_desktop_drawer")
js(b, "document.querySelector('.drawer-close').click(); 1"); Sys.sleep(0.5)
invisible(right_click(b, "2")); wait_for(b, "document.querySelector('#node-menu .menu-inner') && document.querySelector('#node-menu .menu-inner').getAttribute('data-node') === '2'")
cdp_click(b, ".menu-act[data-act='prune_below']"); ui_wait_idle(b, 1.5)
chk("V12", "UI: Prune below from the menu removes that node's subtree", splits(b) == 2L && !js(b, "!!document.getElementById('node-4')"))
invisible(right_click(b, "2")); wait_for(b, "document.querySelector('#node-menu .menu-inner') && document.querySelector('#node-menu .menu-inner').getAttribute('data-node') === '2'")
lkm <- js(b, MENU_JS); cdp_click(b, ".menu-act[data-act='lock']"); ui_wait_idle(b, 1.5)
lk2 <- wait_for(b, "!!document.querySelector('#node-2 .lockico')"); click(b, "btn_go"); ui_wait_idle(b, 3)
chk("V12", "UI: Lock from the menu shows the lock icon and Go does not grow the locked node", isTRUE(lk2) && !js(b, "!!document.getElementById('node-4')") && splits(b) >= 2L, sprintf("%d splits after Go; lock icon %s; node 4 %s; menu before lock %s", splits(b), lk2, js(b, "!!document.getElementById('node-4')"), substr(lkm, 1, 120)))
invisible(right_click(b, "2")); cdp_click(b, ".menu-act[data-act='lock']"); ui_wait_idle(b, 1); click(b, "btn_reset"); js(b, "window.scrollTo(0, 0); 1"); click(b, "btn_go")

# ---- v1.2.1 (desktop 1280 and 1024): manual splits through Go, focus class, branch widths, draggable nodes, larger menu ----
set_vp(b, 1280, 800)
click(b, "btn_reset"); js(b, "window.scrollTo(0, 0); 1"); invisible(right_click(b, "1")); m1 <- menu_state(b); third <- m1$vars[3]
cdp_click(b, sprintf(".menu-split[data-var='%s']", third)); ui_wait_idle(b, 1.5); click(b, "btn_go"); ui_wait_idle(b, 3)
gm <- jsj(b, "JSON.stringify({edge: (document.querySelector('#node-2 .nedge')||{}).innerText||'', tag: !!document.querySelector('#node-1 .manual-tag'), status: (document.getElementById('go_status')||{}).innerText||'', splits: Number(document.querySelector('.tree-root').dataset.splits)})")
chk("V122", "UI S5: a menu-chosen root split survives Go (tagged manual); Go grows below it and says it kept it", grepl(third, gm$edge, fixed = TRUE) && isTRUE(gm$tag) && gm$splits > 1 && grepl("kept your 1 manual split", gm$status, fixed = TRUE), sprintf("%s; %d splits; %s", third, gm$splits, gm$status))
js(b, "document.getElementById('go_status').scrollIntoView({block: 'start'}); 1"); Sys.sleep(0.4); vshot(b, "v121_d1280_go_manual")
S6_JS <- "JSON.stringify((function(){ var order = ['Training','Validation','Test']; var sel = document.querySelectorAll('.tree-root .nbox'); if (!sel.length) sel = document.querySelectorAll('.nbox'); var boxes = Array.from(sel).map(function(b){ var train = parseInt(((b.querySelector('.nlab')||{}).innerText||'').replace(/[^0-9]/g,''), 10); var sets = {Training: train}; Array.from(b.querySelectorAll('.nother')).forEach(function(e){ var t = ((e.innerText||e.textContent)||'').trim().replace(/ +/g,' '); var m = t.match(/([TV]) *([0-9,]+)/); if (!m) return; sets[m[1]==='T' ? 'Test' : 'Validation'] = parseInt(m[2].replace(/,/g,''), 10); }); var expect = []; order.forEach(function(sn){ if (sets[sn] < 30) expect.push(sn + ' n<30 (' + sets[sn] + ')'); }); var want = expect.join('; '), badge = ((b.querySelector('.badge-small')||{}).innerText||'').trim().replace(/ +/g,' '); return {id: b.getAttribute('data-node'), n: train, badge: badge, want: want, ok: badge === want, smallClass: b.classList.contains('small'), other: Array.from(b.querySelectorAll('.nother')).map(function(e){ return e.innerText; })}; }); var rows = Array.from(document.querySelectorAll('.nbox.small tr.focus-row td.fc-rate, .nbox.small tr.focus-row td.fc-count')); var styles = rows.map(function(td){ var cs = getComputedStyle(td); return {color: cs.color, bg: cs.backgroundColor}; }); var styleOk = styles.length > 0 && styles.every(function(s){ return s.color === 'rgb(31, 58, 95)' && s.bg === 'rgb(227, 234, 243)'; }); var testOnly = boxes.filter(function(x){ return x.n >= 30 && /Test n<30/.test(x.want); }); return {badgeOk: boxes.every(function(x){ return x.ok && (!x.want ? !x.smallClass : x.smallClass); }), n: boxes.length, nsmall: styles.length, styleOk: styleOk, testOnly: testOnly.length, sample: boxes.filter(function(x){ return x.want || x.badge; }).slice(0, 4), style: styles[0] || {color: '', bg: ''}}; })())"
s67 <- jsj(b, S6_JS)
s67_det <- if (!is.null(s67$err)) s67$err else paste0(s67$n, " nodes, ", s67$testOnly, " Test-only small; ", paste(s67$sample$badge, collapse = " | "))
chk("V122", "UI S6: the n<30 badge names the set and its n (e.g. Test n<30 (21)) and matches every shown set under 30", isTRUE(s67$badgeOk) && isTRUE(s67$testOnly >= 1), s67_det)
s7_det <- sprintf("%d small focus cells; colour %s bg %s", if (is.null(s67$nsmall)) 0 else s67$nsmall, paste(s67$style$color, collapse = ""), paste(s67$style$bg, collapse = ""))
chk("V122", "UI S7 (AT48): the focus-class row in an n<30 node renders in full normal navy (not grey/amber)", isTRUE(s67$styleOk), s7_det)
LEGEND_JS <- paste(c(
  "JSON.stringify((function(){",
  "  function norm(c){ if (c == null) return ''; c = String(c).trim();",
  "    if (c.charAt(0) === '#') { if (c.length === 4) c = '#' + c.charAt(1)+c.charAt(1)+c.charAt(2)+c.charAt(2)+c.charAt(3)+c.charAt(3); return c.toUpperCase(); }",
  "    var open = c.indexOf('('); if (open < 0) return c.toUpperCase();",
  "    var parts = c.slice(open + 1).split(','); if (parts.length < 3) return c.toUpperCase();",
  "    return '#' + parts.slice(0, 3).map(function(x){ var h = parseInt(x, 10).toString(16); return h.length < 2 ? '0' + h : h; }).join('').toUpperCase(); }",
  "  var el = document.getElementById('leaf_plot');",
  "  var gd = (el && el.data) ? el : (el && el.querySelector ? el.querySelector('.js-plotly-plot') : null);",
  "  if (!gd || !gd.data) return {ok:false, why:'no plot'};",
  "  var bars = {};",
  "  gd.data.forEach(function(t){",
  "    if (!t.customdata || !t.width || t.width.length < 2 || t.showlegend !== false) return;",
  "    var col = t.marker && t.marker.color, pat = (t.marker && t.marker.pattern && t.marker.pattern.shape) || '';",
  "    var fill, i, unhatched = false;",
  "    if (Array.isArray(col)) {",
  "      i = 0; if (Array.isArray(pat)) { for (var k = 0; k < pat.length; k++) if (!pat[k]) { i = k; unhatched = true; break; } }",
  "      fill = col[i];",
  "    } else { fill = col; unhatched = !pat || (Array.isArray(pat) && pat.some(function(s){ return !s; })); }",
  "    if (fill && (unhatched || !bars[t.name])) bars[t.name] = fill;",
  "  });",
  "  var groups = gd.querySelectorAll('.legend g.traces, .legend .traces');",
  "  var sw = [];",
  "  Array.prototype.forEach.call(groups, function(g){",
  "    var nameEl = g.querySelector('.legendtext, text.legendtext, text');",
  "    var name = nameEl ? String(nameEl.textContent || '').trim() : '';",
  "    var op = parseFloat(window.getComputedStyle(g).opacity);",
  "    if (isNaN(op) && g.getAttribute('opacity') != null) op = parseFloat(g.getAttribute('opacity'));",
  "    var shape = g.querySelector('rect, path');",
  "    var fill = '';",
  "    if (shape) fill = shape.getAttribute('fill') || window.getComputedStyle(shape).fill || '';",
  "    var fo = shape ? parseFloat(window.getComputedStyle(shape).fillOpacity) : 1;",
  "    if (isNaN(fo)) fo = 1;",
  "    sw.push({name: name, opacity: op, fillOpacity: fo, fill: fill, fillNorm: norm(fill), bar: bars[name] ? norm(bars[name]) : ''});",
  "  });",
  "  var ok = sw.length >= 2 && sw.every(function(s){ return s.opacity >= 0.999 && s.fillOpacity >= 0.999 && s.fillNorm && s.bar && s.fillNorm === s.bar; });",
  "  var uniq = sw.map(function(s){ return s.fillNorm; }).filter(function(c,i,a){ return c && a.indexOf(c)===i; });",
  "  return {ok: ok && uniq.length === sw.length, n: sw.length, unique: uniq.length, why: sw.length ? (ok ? 'ok' : 'swatch mismatch') : 'no legend groups', swatches: sw, bars: bars};",
  "})())"
), collapse = "\n")
lg <- jsj(b, LEGEND_JS)
lg_det <- if (!is.null(lg$err)) lg$err else {
  sws <- tryCatch(paste(vapply(seq_along(lg$swatches$name), function(i) sprintf("%s fill %s opacity %s (bar %s)", lg$swatches$name[i], lg$swatches$fillNorm[i], lg$swatches$opacity[i], lg$swatches$bar[i]), ""), collapse = " | "), error = function(e) paste(lg$why, conditionMessage(e)))
  paste(c(lg$why, if (nzchar(sws)) sws else sprintf("n=%s unique=%s", lg$n, lg$unique)), collapse = "; ")
}
chk("V122", "UI S9/S10: the RENDERED mosaic legend swatches are at full opacity and their fill equals the bar colour of their class (Yes #1F3A5F, No #9AA0A6), distinct per class, even when the first leaf is small", isTRUE(lg$ok), lg_det)
LEGCLICK_JS <- "JSON.stringify((function(){ var gd = document.getElementById('leaf_plot'); var it = gd.querySelectorAll('.legend g.traces'); if (!it.length) return {ok:false, why:'no legend'}; var before = gd.data.map(function(t){ return String(t.visible); }).join(','); var r = it[0].querySelector('.legendtoggle') || it[0]; var ev = new MouseEvent('mousedown', {bubbles:true}); r.dispatchEvent(ev); r.dispatchEvent(new MouseEvent('mouseup', {bubbles:true})); r.dispatchEvent(new MouseEvent('click', {bubbles:true})); var after = gd.data.map(function(t){ return String(t.visible); }).join(','); var hidden = gd.data.filter(function(t){ return t.visible === false || t.visible === 'legendonly'; }).length; return {ok: before === after && hidden === 0, before: before, after: after, ic: gd.layout.legend.itemclick, idc: gd.layout.legend.itemdoubleclick}; })())"
lc <- jsj(b, LEGCLICK_JS); Sys.sleep(0.4)
chk("V122", "UI S10: clicking a mosaic legend item does not hide or toggle any class (itemclick and itemdoubleclick are off)", isTRUE(lc$ok) && isFALSE(lc$ic) && isFALSE(lc$idc), if (!is.null(lc$err)) lc$err else paste(lc$before, "->", lc$after))
js(b, "(function(){ var b = Array.from(document.querySelectorAll('.nbox.small')).find(function(n){ var t = (n.querySelector('.badge-small')||{}).innerText||''; return /Test n<30/.test(t) && n.querySelector('tr.focus-row'); }) || document.querySelector('.nbox.small'); if (b) b.scrollIntoView({block: 'center', inline: 'center'}); 1; })()"); Sys.sleep(0.4)
# m34: two distinct frames — the badge in tree context, then a close-up of a small node's focus row
js(b, "(function(){ var b = Array.from(document.querySelectorAll('.nbox.small')).find(function(n){ var t = (n.querySelector('.badge-small')||{}).innerText||''; return /Test n<30/.test(t) && !/Training n<30/.test(t); }) || document.querySelector('.nbox.small'); if (b) b.scrollIntoView({block: 'center', inline: 'center'}); 1; })()"); Sys.sleep(0.4)
vshot(b, "v121_small_badge")
clip_n <- tryCatch(json_val(b, "(function(){ var n = Array.from(document.querySelectorAll('.nbox.small')).find(function(e){ return e.querySelector('tr.focus-row'); }) || document.querySelector('.nbox.small'); if (!n) return 'null'; n.scrollIntoView({block: 'center', inline: 'center'}); var r = n.getBoundingClientRect(); return JSON.stringify({x: Math.max(0, r.left + window.scrollX - 12), y: Math.max(0, r.top + window.scrollY - 12), w: r.width + 24, h: r.height + 24}); })()"), error = function(e) NULL)
if (!is.null(clip_n) && is.numeric(clip_n$w) && clip_n$w > 20) {
  img <- b$Page$captureScreenshot(format = "png", clip = list(x = clip_n$x, y = clip_n$y, width = clip_n$w, height = clip_n$h, scale = 2), captureBeyondViewport = TRUE)
  writeBin(jsonlite::base64_dec(img$data), file.path(SHOT_DIR, "v121_small_focus.png"))
} else vshot(b, "v121_small_focus")
js(b, "document.getElementById('leaf_plot').scrollIntoView({block: 'center'}); 1"); Sys.sleep(0.4)
vshot(b, "v122_legend")
f1 <- jsj(b, FOC_JS)
chk("V122", "UI: focus class defaults to the event class (Yes); its Count and Rate are bold, larger and accent-coloured in every node that is not small; the mosaic sorts by it", isTRUE(f1$all) && all(f1$cls == "Yes") && f1$fw == "700" && f1$cfw == "700" && f1$color == "rgb(31, 58, 95)" && f1$size > f1$osize && f1$ofw != "700" && f1$focus == "Yes" && f1$sort == "Yes",
    sprintf("%d nodes; weight %s; colour %s; size %.1f vs %.1f; focus %s sort %s", f1$n, f1$fw, f1$color, f1$size, f1$osize, f1$focus, f1$sort))
sel_set(b, "focus_class", "No"); ui_wait_idle(b, 2); f2 <- jsj(b, FOC_JS)
TOOLS_JS <- "(function(){ var els = Array.from(document.querySelectorAll('.tree-tools > *')).filter(function(e){ return e.offsetParent !== null; }).map(function(e){ return e.getBoundingClientRect(); }); for (var i = 0; i < els.length; i++) for (var j = i + 1; j < els.length; j++) { var a = els[i], c = els[j]; if (a.width && c.width && a.left < c.right - 1 && c.left < a.right - 1 && a.top < c.bottom - 1 && c.top < a.bottom - 1) return false; } return true; })()"
chk("V122", "UI: the tree toolbar items (Focus class, hint, legend, Reset layout, Fit tree) never overlap (1366 px)", isTRUE(js(b, TOOLS_JS)))
sel_set(b, "leaf_sort_level", "Yes"); ui_wait_idle(b, 2); f3 <- jsj(b, FOC_JS)
chk("V122", "UI: the focus-class picker and the mosaic sort class stay in sync both ways", all(f2$cls == "No") && f2$sort == "No" && all(f3$cls == "Yes") && f3$focus == "Yes", paste(f2$focus, f2$sort, f3$focus, f3$sort))
br <- jsj(b, BR_JS)
chk("V122", "UI: branch lines are drawn for every child, width scales with n (1.5 + up to 16 px, mosaic-style), hover shows n, with a legend", br$np == br$nb - 1 && isTRUE(br$ok) && isTRUE(br$mono) && isTRUE(br$ends) && isTRUE(br$legend), sprintf("%d branches for %d nodes; %s", br$np, br$nb, br$title))
audit(b, "Tree tab (v1.2.1 tools)")
js(b, "document.querySelector('.tree-root').scrollIntoView({block: 'start'}); window.scrollBy(0, -90); 1"); Sys.sleep(0.4); vshot(b, "v121_d1280_tree")
r2 <- node_rect(b, "2"); Sys.sleep(0.3); r2 <- node_rect(b, "2"); p0 <- jsj(b, POS_JS)
mouse_drag(b, r2$x, r2$y + 12, 90, 40); p1 <- jsj(b, POS_JS); br1 <- jsj(b, BR_JS)
tfv <- as.numeric(regmatches(p1$tf, gregexpr("-?[0-9.]+", p1$tf))[[1]])
chk("V122", "UI: dragging a node (mouse) moves it and the nodes below it by the pointer distance; branch lines follow; no split, no menu, no selection change", length(tfv) == 2 && abs(tfv[1] * p1$k - 90) < 1 && abs(tfv[2] * p1$k - 40) < 1 && (is.null(p0$n4) || identical(p1$tf4, p1$tf)) &&
    p1$splits == p0$splits && !isTRUE(p1$menu) && identical(p1$sel, p0$sel) && isTRUE(br1$ends), sprintf("transform %s (scale %.2f); sel %s -> %s; splits %d -> %d", p1$tf, p1$k, p0$sel, p1$sel, p0$splits, p1$splits))
vshot(b, "v121_d1280_dragged")
r2b <- node_rect(b, "2"); Sys.sleep(0.35); r2b <- node_rect(b, "2"); mouse_drag(b, r2b$x, r2b$y, 3, 0, steps = 2); p2 <- jsj(b, POS_JS)
chk("V122", "UI: a press that moves less than the threshold is still a click (selects the node)", identical(p2$sel, "2") && p2$splits == p0$splits, p2$sel)
js(b, "document.getElementById('btn_reset_layout').click(); 1"); Sys.sleep(0.5); p3 <- jsj(b, POS_JS); br3 <- jsj(b, BR_JS)
chk("V122", "UI: Reset layout puts every node back and the branches follow", identical(p3$tf, "") && isTRUE(br3$ends) && !isTRUE(js(b, "!!document.querySelector('.nbox.moved')")))
js(b, "window.scrollTo(0, 0); 1"); invisible(right_click(b, "1")); mf <- jsj(b, MENU_FIT_JS)
chk("V122", "UI m20 (1280 px): the larger menu shows the whole candidate table with every Custom button, no sideways scroll, no mid-word breaks, one-line action buttons", isTRUE(mf$custom_in) && !isTRUE(mf$hscroll) && mf$nbroken == 0 && isTRUE(mf$acts_one_line) && mf$width >= 900,
    sprintf("menu %.0f px wide; broken: %s", mf$width, paste(mf$broken, collapse = ",")))
chk("V122", "UI: the menu has a resize grip in its corner (with its glossary tooltip)", isTRUE(js(b, "!!document.querySelector('#node-menu .menu-resize[data-gloss=resize_menu]') && document.querySelector('#node-menu .menu-resize').getBoundingClientRect().width > 0")))
audit(b, "node menu (v1.2.1)")
vshot(b, "v121_d1280_menu")
w0 <- mf$width; rg <- json_val(b, "(function(){ var r = document.querySelector('#node-menu .menu-resize').getBoundingClientRect(); return JSON.stringify({x: r.left + r.width / 2, y: r.top + r.height / 2}); })()")
mouse_drag(b, rg$x, rg$y, -160, -40); mr <- jsj(b, MENU_FIT_JS)
chk("V122", "UI: dragging the menu corner resizes it", mr$width < w0 - 100, sprintf("%.0f -> %.0f px", w0, mr$width))
hd <- json_val(b, "(function(){ var r = document.querySelector('#node-menu .menu-head b').getBoundingClientRect(); return JSON.stringify({x: r.left + 4, y: r.top + r.height / 2}); })()")
mouse_drag(b, hd$x, hd$y, 120, 50); mh <- jsj(b, MENU_FIT_JS); js(b, "window.scrollBy(0, 30); 1"); Sys.sleep(0.4); mh2 <- jsj(b, MENU_FIT_JS)
chk("V122", "UI: the menu can be dragged by its header and stays where it was put", abs(mh$left - mr$left - 120) < 3 && abs(mh$top - mr$top - 50) < 3 && identical(mh$moved, "1") && abs(mh2$top - mh$top) < 2, sprintf("moved (%.0f, %.0f)", mh$left - mr$left, mh$top - mr$top))
rg24 <- json_val(b, "(function(){ var r = document.querySelector('#node-menu .menu-resize').getBoundingClientRect(); return JSON.stringify({x: r.left + r.width / 2, y: r.top + r.height / 2}); })()")
# no ui_wait_idle here: the click must come within the suppress window after pointerup
for (k in 0:8) { xx <- rg24$x - 700 * k / 8; yy <- rg24$y - 280 * k / 8
  if (k == 0) { b$Input$dispatchMouseEvent(type = "mouseMoved", x = rg24$x, y = rg24$y); b$Input$dispatchMouseEvent(type = "mousePressed", x = rg24$x, y = rg24$y, button = "left", buttons = 1, clickCount = 1) }
  else invisible(b$Input$dispatchMouseEvent(type = "mouseMoved", x = xx, y = yy, button = "left", buttons = 1))
  Sys.sleep(0.03)
}
rel <- list(x = max(2, rg24$x - 700), y = max(2, rg24$y - 280))
invisible(b$Input$dispatchMouseEvent(type = "mouseReleased", x = rel$x, y = rel$y, button = "left", buttons = 0, clickCount = 1))
invisible(b$Input$dispatchMouseEvent(type = "mousePressed", x = rel$x, y = rel$y, button = "left", buttons = 1, clickCount = 1))
invisible(b$Input$dispatchMouseEvent(type = "mouseReleased", x = rel$x, y = rel$y, button = "left", buttons = 0, clickCount = 1))
Sys.sleep(0.15); m24 <- jsj(b, MENU_FIT_JS)
m24_open <- isTRUE(js(b, "document.getElementById('node-menu').classList.contains('open')"))
m24_out <- isTRUE(rel$x < m24$left || rel$y < m24$top || rel$x > m24$right || rel$y > m24$bottom)
if (isTRUE(m24_open) && !isTRUE(m24_out)) {
  rel <- list(x = max(2, as.numeric(m24$left)[1] - 24), y = max(2, as.numeric(m24$top)[1] - 24))
  invisible(b$Input$dispatchMouseEvent(type = "mousePressed", x = rel$x, y = rel$y, button = "left", buttons = 1, clickCount = 1))
  invisible(b$Input$dispatchMouseEvent(type = "mouseReleased", x = rel$x, y = rel$y, button = "left", buttons = 0, clickCount = 1))
  Sys.sleep(0.15)
  m24 <- jsj(b, MENU_FIT_JS)
  m24_open <- isTRUE(js(b, "document.getElementById('node-menu').classList.contains('open')"))
  m24_out <- isTRUE(rel$x < m24$left || rel$y < m24$top || rel$x > m24$right || rel$y > m24$bottom)
}
chk("V122", "UI m24: a click that follows a grip resize ending outside the menu does not close it", m24_open && m24_out,
    sprintf("open %s; click (%.0f, %.0f); menu (%.0f,%.0f)-(%.0f,%.0f)%s", m24_open, rel$x, rel$y, as.numeric(m24$left)[1], as.numeric(m24$top)[1], as.numeric(m24$right)[1], as.numeric(m24$bottom)[1], if (!is.null(m24$err)) paste0("; ", m24$err) else ""))
# m31: within the 500 ms suppress window, a click *inside* the menu must still work (open node details; the tree is unchanged)
cdp_click(b, ".menu-act[data-act='details']")
m31_open <- isTRUE(js(b, "document.getElementById('node-drawer').classList.contains('open')"))
chk("V122", "UI m31: a click inside the menu still works after a resize (it is not swallowed)", m31_open)
js(b, "var d=document.querySelector('.drawer-close'); if(d) d.click(); 1"); Sys.sleep(0.3)
ui_wait_idle(b, 1)
js(b, "window.DTP.closeMenu(); window.scrollTo(0, 0); 1")
set_vp(b, 1024, 768); invisible(right_click(b, "1")); mf2 <- jsj(b, MENU_FIT_JS)
chk("V122", "UI m20 (1024 px): every Custom button is fully visible, no sideways scroll, no mid-word breaks", isTRUE(mf2$custom_in) && !isTRUE(mf2$hscroll) && mf2$nbroken == 0 && isTRUE(mf2$acts_one_line), sprintf("menu %.0f of %.0f px; broken: %s", mf2$width, mf2$vw, paste(mf2$broken, collapse = ",")))
vshot(b, "v121_d1024_menu"); js(b, "window.DTP.closeMenu(); 1")
r2c <- node_rect(b, "2"); mouse_drag(b, r2c$x, r2c$y + 12, -60, 50); br4 <- jsj(b, BR_JS)
moved1024 <- isTRUE(js(b, "!!document.querySelector('.nbox.moved')"))
chk("V122", "UI (1024 px): dragging works and branches follow", isTRUE(br4$ends) && moved1024,
    sprintf("ends %s; moved %s%s", isTRUE(br4$ends), moved1024, if (!is.null(br4$err)) paste0("; ", br4$err) else ""))
js(b, "document.querySelector('.tree-root').scrollIntoView({block: 'start'}); window.scrollBy(0, -90); 1"); Sys.sleep(0.4); vshot(b, "v121_d1024_tree")
js(b, "document.getElementById('btn_reset_layout').click(); 1"); set_vp(b, 1366, 768); click(b, "btn_reset"); click(b, "btn_go"); js(b, "window.scrollTo(0, 0); 1")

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
prof_ok <- FALSE; prof_ms <- NA_real_; prof_log <- character(0)
for (attempt in 1:3) {
  ui_wait_idle(b, 1)   # m32: do not start a retry while a late update from the previous attempt may still arrive
  p0 <- js(b, "document.getElementById('prof-pred').dataset.pred")
  t0 <- Sys.time(); js(b, sprintf("Shiny.setInputValue('pin_2', %d)", (attempt + 1) %% 2))
  for (k in 1:50) { Sys.sleep(0.025); if (!identical(js(b, "document.getElementById('prof-pred').dataset.pred"), p0)) break }
  dt <- as.numeric(Sys.time() - t0, units = "secs")
  changed <- !identical(js(b, "document.getElementById('prof-pred').dataset.pred"), p0)
  prof_log <- c(prof_log, sprintf("attempt %d: %s in %.0f ms", attempt, if (changed) "updated" else "no change", 1000 * dt))
  cat(prof_log[length(prof_log)], "
", sep = "")
  if (changed && dt < 1) { prof_ok <- TRUE; prof_ms <- dt; break }
  prof_ms <- if (is.na(prof_ms)) dt else min(prof_ms, dt)
}
chk("AT14", "UI: changing a factor updates the prediction within 1 s", isTRUE(prof_ok), paste(prof_log, collapse = "; "))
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
jsj <- function(b, code) json_val(b, code)
hj <- jsj(b, HEAT_JS)
chk("AT25", "UI: heatmap diagonal is blank (no value, no label) and labels cover only off-diagonal cells", isTRUE(hj$diagBlank) && isTRUE(hj$noDiagLab) && isTRUE(hj$labels == hj$n * (hj$n - 1)), js(b, HEAT_JS))
chk("AT25", "UI: heatmap label colour chosen by luminance (white on dark cells, black on light cells, >= 4.5:1 WCAG AA)", isTRUE(hj$okCol) && isTRUE(hj$anyWhite) && isTRUE(hj$whiteDark), js(b, HEAT_JS))
chk("AT25", "UI: heatmap hover still shows r and n on every off-diagonal cell (diagonal says 'same variable')", isTRUE(hj$hoverOk), js(b, HEAT_JS))
sel_set(b, "eda_dist_var", "EducationField"); ui_wait_idle(b, 2)   # through the dropdown, so the screenshot's control matches the chart
SMB <- "JSON.stringify({note: (document.getElementById('eda_dist_small')||{}).innerText||'', badge: !!document.querySelector('#eda_dist_small .badge-small[data-gloss=small_n]'), cols: (function(){ var el = document.getElementById('eda_dist_plot'); var gd = el.classList.contains('js-plotly-plot') ? el : el.querySelector('.js-plotly-plot'); var t = gd.data[0]; var i = t.y.indexOf('Human Resources'); var j = t.y.indexOf('Life Sciences'); return [t.marker.color[i], t.marker.line.color[i], t.marker.color[j]]; })()})"
sm <- jsj(b, SMB)
chk("AT16", "UI (S1, AT48): Explore distribution keeps exact n = 27 and n<30 badge for IBM EducationField 'Human Resources' while rendering its bar in full normal navy (not grey/amber)", grepl("Human Resources \\(n = 27\\)", sm$note) && isTRUE(sm$badge) &&
    isTRUE(identical(sm$cols, c("#1F3A5F", "#1F3A5F", "#1F3A5F"))), js(b, SMB))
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
chk("V122", "UI: for a continuous Y every node that is not small highlights its mean (bold, accent colour)", isTRUE(js(b, "Array.from(document.querySelectorAll('.tree-root .nbox:not(.small)')).every(function(n){ var e = n.querySelector('.nmean.focus-val'); return !!e && getComputedStyle(e).fontWeight === '700' && getComputedStyle(e).color === 'rgb(31, 58, 95)'; })")))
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

# ---- v1.2.1 responsive sizing pass: no page-level sideways scroll on any tab at 6 screen sizes; viewport screenshots ----
# The probe checks the document vs the viewport (page-level overflow) only, not overflow inside a card, table or the tree box (m27).
TABS <- c("data", "partition", "tree", "report", "score", "model", "hier", "eda", "rcode", "help")
WIDE_JS <- "JSON.stringify((function(){ var vw = document.documentElement.clientWidth; var off = []; function clipped(el){ for (var p = el.parentElement; p && p !== document.body; p = p.parentElement) { var o = getComputedStyle(p).overflowX; if (o !== 'visible') return true; } return false; }
  document.querySelectorAll('.tab-pane.active *, .navbar *, .bslib-sidebar-layout *').forEach(function(el){ if (el.closest('.tab-pane:not(.active)')) return; var r = el.getBoundingClientRect(); if (!r.width || !r.height || getComputedStyle(el).position === 'fixed') return; if (r.right > vw + 1 && !clipped(el)) off.push(el.id || el.className || el.tagName); });
  var small = Array.from(document.querySelectorAll('.tab-pane.active p, .tab-pane.active td, .tab-pane.active label, .tab-pane.active .btn')).filter(function(e){ var r = e.getBoundingClientRect(); return r.width > 0 && e.innerText && e.innerText.trim() && parseFloat(getComputedStyle(e).fontSize) < 11; }).length;
  return {sw: document.documentElement.scrollWidth, vw: vw, off: off.slice(0, 4), small: small}; })())"
for (sz in list(c(1280, 720), c(1366, 768), c(1440, 900), c(1920, 1080), c(375, 812), c(390, 844))) {
  set_vp(b, sz[1], sz[2], mobile = sz[1] < 500); bad <- character(0)
  for (t in TABS) {
    js(b, sprintf("var a = document.querySelector('a[data-value=\"%s\"]'); if (a) a.click(); 1", t)); ui_wait_idle(b, 1.2); js(b, "window.dispatchEvent(new Event('resize')); window.scrollTo({top: 0, behavior: 'instant'}); 1"); Sys.sleep(0.5)
    w <- jsj(b, WIDE_JS); if (w$sw > w$vw + 1 || length(w$off) || w$small > 0) bad <- c(bad, sprintf("%s (page %d > %d; %s; %d small texts)", t, w$sw, w$vw, paste(w$off, collapse = ","), w$small))
    if (sz[1] == 1366) vshot(b, paste0("v121_resp_1366_", t)) else if (sz[1] == 390) vshot(b, paste0("v121_resp_phone390_", t))
  }
  chk("V122", sprintf("UI responsive: at %dx%d no tab is wider than the screen (no sideways page scroll, nothing cut off) and no text under 11 px", sz[1], sz[2]), !length(bad), paste(bad, collapse = "; "))
}
set_vp(b, 390, 844, mobile = TRUE); tab(b, "tree"); click(b, "btn_go"); ui_wait_idle(b, 3)
ctr <- jsj(b, "JSON.stringify((function(){ var s = document.querySelector('.tree-scroll').getBoundingClientRect(), n = document.getElementById('node-1').getBoundingClientRect(), f = document.querySelector('.focus-pick .selectize-control') || document.querySelector('.focus-pick select'); var lg = document.querySelector('#leaf_plot .legend'), xt = document.querySelector('#leaf_plot .xtitle'); var a = lg ? lg.getBoundingClientRect() : null, c = xt ? xt.getBoundingClientRect() : null;
  return {centred: n.left >= s.left && n.right <= s.right, fw: f ? f.getBoundingClientRect().width : 0, overlap: !!(a && c && a.left < c.right && c.left < a.right && a.top < c.bottom && c.top < a.bottom), xtw: c ? c.width : 0, plotw: document.getElementById('leaf_plot').getBoundingClientRect().width}; })())")
chk("V122", "UI phone: the tree toolbar items never overlap", isTRUE(js(b, TOOLS_JS)))
chk("V122", "UI phone: a tree wider than the screen opens centred on the root node; the Focus class picker shows its value; the leaf graph legend does not overlap its axis title, which fits the chart", isTRUE(ctr$centred) && ctr$fw >= 100 && !isTRUE(ctr$overlap) && ctr$xtw <= ctr$plotw, sprintf("picker %.0f px; axis title %.0f of %.0f px", ctr$fw, ctr$xtw, ctr$plotw))
# v1.3.1: Fit is on by default on a phone, so take the Fit screenshot first (a real frame of the fitted tree).
FIT_JS <- "JSON.stringify((function(){ var box = document.querySelector('.tree-scroll'), root = document.querySelector('.tree-root'), k = window.DTP_LAYOUT.scale(), ox = getComputedStyle(box).overflowX;
  var minFs = Infinity; root.querySelectorAll('.nlab, .nbox, .ntab, .ntab td, .nother, .nstat, .nedge, .badge-small, .nbox td, .nbox span, .nbox div').forEach(function(el){
    if (!(el.textContent || '').trim()) return; var fs = parseFloat(getComputedStyle(el).fontSize); if (fs > 0 && fs < minFs) minFs = fs; });
  if (!isFinite(minFs)) minFs = 0;
  var sl0 = box.scrollLeft; box.scrollLeft = sl0 + 40; var moved = box.scrollLeft !== sl0; box.scrollLeft = sl0;
  var hint = document.getElementById('tree-pan-hint');
  var hintOn = !!(hint && !hint.hasAttribute('hidden') && /swipe sideways/i.test(hint.textContent || ''));
  return {k: k, w: root.getBoundingClientRect().width, box: box.clientWidth, boxH: box.clientHeight, scrollH: box.scrollHeight, pressed: (document.getElementById('btn_fit_tree')||{}).getAttribute('aria-pressed'),
    fs: minFs, effective: minFs * k, overflowX: ox, overflowY: getComputedStyle(box).overflowY, canPan: moved || (root.getBoundingClientRect().width > box.clientWidth + 1 && ox !== 'hidden' && ox !== 'clip'), hintOn: hintOn}; })())"
fz0 <- jsj(b, FIT_JS)
br5 <- jsj(b, BR_JS)
js(b, "document.querySelector('.tree-tools').scrollIntoView({block: 'start', behavior: 'instant'}); 1"); Sys.sleep(0.6)
chk("V122", "UI: no tooltip is left stuck on screen after changing tabs", isTRUE(js(b, "document.querySelectorAll('.tooltip.show').length === 0")))
js(b, "document.querySelector('.tree-scroll').scrollIntoView({block: 'center', behavior: 'instant'}); 1")
wait_tree_painted(b)
vshot(b, "v121_resp_phone390_tree_fit")
chk("V122", "UI phone: Fit is on by default after Go, at a readable scale (at least 0.6, smallest node text at least 11 px), with sideways pan if the tree is still wider than the box (branches still meet the nodes)",
    isTRUE(fz0$k < 1) && isTRUE(fz0$k >= 0.6 - 1e-6) && isTRUE(fz0$effective >= 10.5) && isTRUE(br5$ends) && identical(fz0$pressed, "true") && (isTRUE(fz0$w <= fz0$box + 1) || (isTRUE(fz0$canPan) && !identical(fz0$overflowX, "hidden"))),
    sprintf("scale %.2f; smallest text %.1f px; %.0f px in a %s px box; overflow %s", fz0$k, fz0$effective, fz0$w, fz0$box, fz0$overflowX))
chk("V122", "UI phone: the fitted tree box is tall enough for its padding (no leftover vertical scrollbar)",
    isTRUE(fz0$scrollH <= fz0$boxH + 1), sprintf("scrollH %s / clientH %s", fz0$scrollH, fz0$boxH))
chk("V122", "UI phone: a short 'swipe sideways to see more' hint shows when the fitted tree is still wider than its box",
    isTRUE(fz0$w <= fz0$box + 1) || isTRUE(fz0$hintOn), sprintf("hint %s; %s px in %s px box", fz0$hintOn, fz0$w, fz0$box))
js(b, "document.getElementById('btn_fit_tree').click(); 1"); Sys.sleep(0.5)
fz1 <- jsj(b, "JSON.stringify({k: window.DTP_LAYOUT.scale()})")
js(b, "document.getElementById('btn_fit_tree').click(); 1"); Sys.sleep(0.5)
fz2 <- jsj(b, FIT_JS)
chk("V122", "UI: pressing Fit tree returns to full size; pressing again scales it down only as far as a readable size (smallest node text at least 11 px) and keeps pan if it is still wider than the box",
    isTRUE(fz1$k == 1) && isTRUE(fz2$k < 1) && isTRUE(fz2$k >= 0.6 - 1e-6) && isTRUE(fz2$effective >= 10.5) && isTRUE(fz2$canPan || fz2$w <= fz2$box + 1),
    sprintf("off %.2f -> on %.2f (smallest text %.1f px)", fz1$k, fz2$k, fz2$effective))
set_vp(b, 1366, 768); js(b, "window.scrollTo({top: 0, behavior: 'instant'}); 1")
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
js(m, "document.getElementById('node-2').click()"); ui_wait_idle(m); click(m, "btn_lock"); lk <- js(m, "!!document.querySelector('#node-2 .lockico')"); click(m, "btn_prune_below"); ui_wait_idle(m, 1); click(m, "prune_confirm"); ui_wait_idle(m, 1); s6 <- splits(m)
chk("AT7", "phone (390 px): Split, Prune, Undo, Redo, Split Specific, Lock, Prune Below", identical(c(s0, s1, s2, s3, s4, s5, s6), c(0L, 1L, 0L, 1L, 0L, 2L, 1L)) && isTRUE(lk), paste(s0, s1, s2, s3, s4, s5, s6, lk))
click(m, "btn_lock"); click(m, "btn_go"); SS(m, "phone_3_tree"); audit(m, "phone Tree tab")
# ---- v1.2 node menu (phone): long-press opens the menu at the node; details open a bottom sheet ----
m$Emulation$setTouchEmulationEnabled(enabled = TRUE, maxTouchPoints = 1); click(m, "btn_reset"); js(m, "window.scrollTo(0, 0); 1")
ph <- jsj(m, HINT_JS)
chk("V122", "phone: the hint reads 'Long-press any node'", isTRUE(ph$touch) && !isTRUE(ph$mouse) && grepl("Long-press any node", ph$text), ph$text)
rp1 <- long_press(m, "1"); mp <- menu_state(m); mfp <- jsj(m, MENU_FIT_JS)
chk("V12", "phone: a long-press on the root opens that node's menu as a bottom sheet (full width, docked at the bottom)", isTRUE(mp$open) && mp$node == "1" && mp$content_node == "1" && mp$rows >= 10 && isTRUE(mfp$sheet) && abs(mfp$bottom - mfp$vh) < 2 && mfp$left <= 0.5 && abs(mfp$width - mfp$vw) < 2,
    sprintf("sheet %.0f-%.0f, width %.0f of %.0f", mfp$top, mfp$bottom, mfp$width, mfp$vw))
chk("V122", "phone m20: the menu columns fit the screen (no sideways scroll), no mid-word breaks, Custom visible, one-line action buttons", !isTRUE(mfp$hscroll) && mfp$nbroken == 0 && isTRUE(mfp$custom_in) && isTRUE(mfp$acts_one_line), paste(mfp$broken, collapse = ","))
chk("V122", "phone m20: Split, Prune and Go are the same height (Prune label does not wrap)", isTRUE(js(m, "(function(){ var h = ['btn_split','btn_prune','btn_go'].map(function(i){ return document.getElementById(i).offsetHeight; }); return Math.max.apply(null, h) - Math.min.apply(null, h) <= 1; })()")))
audit(m, "phone node menu (open)")
vshot(m, "v12_phone_menu")
cdp_click(m, ".menu-act[data-act='details']"); ui_wait_idle(m, 1.5)
sh <- json_val(m, "(function(){ var d = document.getElementById('node-drawer'); if (!d) return JSON.stringify({open: false, right: 0, left: 0, w: 0, vw: window.innerWidth, cw: document.documentElement.clientWidth, sel: '', cand: 0}); var r = d.getBoundingClientRect(); return JSON.stringify({open: d.classList.contains('open'), bottom: r.bottom, top: r.top, w: r.width, vw: window.innerWidth, vh: window.innerHeight}); })()")
chk("V12", "phone: the node panel is a bottom sheet (full width, docked at the bottom, at most 70% of the screen)", isTRUE(sh$open) && abs(sh$bottom - sh$vh) < 2 && abs(sh$w - sh$vw) < 2 && sh$top >= 0.29 * sh$vh, sprintf("sheet %.0f-%.0f of %.0f", sh$top, sh$bottom, sh$vh))
vshot(m, "v12_phone_sheet")
js(m, "document.querySelector('.drawer-close').click(); 1"); Sys.sleep(0.5)

# ---- v1.2.1 (phone): Go keeps a manual split, touch drag by the grip ----
click(m, "btn_reset"); js(m, "window.scrollTo({top: 0, behavior: 'instant'}); 1"); ui_wait_idle(m, 1)
MENU1 <- "!!document.querySelector('#node-menu .menu-inner') && document.querySelector('#node-menu .menu-inner').getAttribute('data-node') === '1' && document.getElementById('node-menu').classList.contains('open')"
for (try_i in 1:3) { invisible(long_press(m, "1")); if (wait_for(m, MENU1)) break; js(m, "window.scrollTo({top: 0, behavior: 'instant'}); 1"); Sys.sleep(0.5) }
mpp <- menu_state(m); third_p <- mpp$vars[3]
vshot(m, "v121_phone_menu_sheet")
cdp_click(m, sprintf(".menu-split[data-var='%s']", third_p)); ui_wait_idle(m, 1.5); sp_tap <- splits(m); click(m, "btn_go"); ui_wait_idle(m, 3)
gp <- jsj(m, "JSON.stringify({edge: (document.querySelector('#node-2 .nedge')||{}).innerText||'', tag: !!document.querySelector('#node-1 .manual-tag'), status: (document.getElementById('go_status')||{}).innerText||''})")
chk("V122", "phone S5: a tap on a variable in the sheet splits on it; Go keeps that manual root split (tagged manual) and says so", sp_tap == 1L && grepl(third_p, gp$edge, fixed = TRUE) && isTRUE(gp$tag) && grepl("kept your 1 manual split", gp$status, fixed = TRUE), sprintf("%s; splits after the tap %d; menu open %s", third_p, sp_tap, mpp$open))
js(m, "document.getElementById('go_status').scrollIntoView({block: 'start'}); 1"); Sys.sleep(0.4); vshot(m, "v121_phone_go_manual")
# Centring the grip on a wide phone tree can leave the node hanging past the left
# edge of the box; the post-drag scroll nudge then eats part of the visual move.
# Turn Fit off if it is on, park node 2 with a 20 px inset and room, then drag.
js(m, "(function(){ var fit = document.getElementById('btn_fit_tree'); if (fit && fit.getAttribute('aria-pressed') === 'true') fit.click(); 1; })()"); Sys.sleep(0.5)
room2 <- jsj(m, "JSON.stringify((function(){ var box = document.querySelector('.tree-scroll'), n = document.getElementById('node-2');
  if (!box || !n) return {ok: false};
  var inset = 20, pad = 5;
  function rec(){ return {b: box.getBoundingClientRect(), r: n.getBoundingClientRect()}; }
  var x = rec();
  box.scrollLeft += (x.r.left - (x.b.left + inset));
  box.scrollTop += (x.r.top - (x.b.top + inset));
  x = rec();
  var roomR = x.b.right - pad - x.r.right, roomB = x.b.bottom - pad - x.r.bottom;
  return {ok: roomR >= 40 && roomB >= 60, roomR: roomR, roomB: roomB, boxW: x.b.width, boxH: x.b.height, nodeW: x.r.width, nodeH: x.r.height};
})())")
Sys.sleep(0.5)
gr2 <- json_val(m, "(function(){ var r = document.querySelector('#node-2 .ndrag').getBoundingClientRect(); return JSON.stringify({x: r.left + r.width / 2, y: r.top + r.height / 2}); })()")
q0 <- jsj(m, POS_JS); touch_drag(m, gr2$x, gr2$y, 40, 60); q1 <- jsj(m, POS_JS); brp <- jsj(m, BR_JS)
chk("V122", "phone: dragging a node by its grip (touch) moves it; branches follow; no split, no menu", abs(q1$n2$x - q0$n2$x - 40) < 3 && abs(q1$n2$y - q0$n2$y - 60) < 3 && q1$splits == q0$splits && !isTRUE(q1$menu) && isTRUE(brp$ends),
    sprintf("moved (%.0f, %.0f); room (%.0f, %.0f) box %.0fx%.0f node %.0fx%.0f", q1$n2$x - q0$n2$x, q1$n2$y - q0$n2$y,
            if (is.null(room2$roomR)) NA_real_ else room2$roomR, if (is.null(room2$roomB)) NA_real_ else room2$roomB,
            if (is.null(room2$boxW)) NA_real_ else room2$boxW, if (is.null(room2$boxH)) NA_real_ else room2$boxH,
            if (is.null(room2$nodeW)) NA_real_ else room2$nodeW, if (is.null(room2$nodeH)) NA_real_ else room2$nodeH))
js(m, "document.getElementById('btn_reset_layout').click(); 1"); Sys.sleep(0.5)
js(m, "document.getElementById('node-1').scrollIntoView({block: 'center', inline: 'center'}); 1"); Sys.sleep(0.4)
gr1 <- json_val(m, "(function(){ var r = document.querySelector('#node-1 .ndrag').getBoundingClientRect(); return JSON.stringify({x: r.left + r.width / 2, y: r.top + r.height / 2}); })()")
touch_drag(m, gr1$x, gr1$y, 240, 30)
CLAMP_JS <- "JSON.stringify((function(){ var box = document.querySelector('.tree-scroll').getBoundingClientRect(); var b = document.getElementById('node-1').getBoundingClientRect(); var pad = 5;
  var wide = b.width >= box.width - 2 * pad;
  var ok = wide ? (b.left >= box.left - 1 && b.left <= box.left + pad + 2) : (b.left >= box.left - 1 && b.right <= box.right + 1 && b.top >= box.top - 1 && b.bottom <= box.bottom + 1);
  return {ok: ok, wide: wide, left: b.left, right: b.right, top: b.top, bottom: b.bottom, boxL: box.left, boxR: box.right, boxT: box.top, boxB: box.bottom, moved: document.getElementById('node-1').classList.contains('moved')}; })())"
cl <- jsj(m, CLAMP_JS)
chk("V122", "phone m26: a node dragged toward the edge stays inside the tree area (not clipped off-canvas)", isTRUE(cl$ok) && isTRUE(cl$moved), sprintf("node (%.0f,%.0f)-(%.0f,%.0f) box (%.0f,%.0f)-(%.0f,%.0f) wide=%s", cl$left, cl$top, cl$right, cl$bottom, cl$boxL, cl$boxT, cl$boxR, cl$boxB, cl$wide))
SLIVER_JS <- "JSON.stringify((function(){ var box = document.querySelector('.tree-scroll').getBoundingClientRect(), edge = 12;
  var sl = Array.from(document.querySelectorAll('.tree-root .nbox[data-node]')).map(function(el){ var r = el.getBoundingClientRect();
    var vis = Math.max(0, Math.min(r.right, box.right) - Math.max(r.left, box.left));
    var peekL = r.left < box.left && r.right > box.left - edge && r.right < box.left + edge;
    var peekR = r.right > box.right && r.left < box.right + edge && r.left > box.right - edge;
    return {id: el.getAttribute('data-node'), vis: vis, peekL: peekL, peekR: peekR}; }).filter(function(s){ return s.peekL || s.peekR || (s.vis > 0 && s.vis < edge); });
  return {ok: sl.length === 0, n: sl.length, slivers: sl}; })())"
slv <- jsj(m, SLIVER_JS)
chk("V122", "phone m33: no empty-looking sliver of a neighbour node at the tree edge after a drag", isTRUE(slv$ok), if (!is.null(slv$err)) slv$err else paste(slv$n, "slivers"))
audit(m, "phone Tree tab (v1.2.1)")
vshot(m, "v121_phone_dragged")
# m35: a fresh phone-tree frame, not a second name for the just-dragged shot
js(m, "document.getElementById('btn_reset_layout').click(); 1"); Sys.sleep(0.4)
js(m, "document.getElementById('node-1').scrollIntoView({block: 'center', inline: 'center'}); 1"); Sys.sleep(0.5)
vshot(m, "v122_phone_tree")
chk("V122", "phone m35: v122_phone_tree is a fresh capture, not a copy of v121_phone_dragged",
    !identical(unname(tools::md5sum(file.path(SHOT_DIR, "v122_phone_tree.png"))), unname(tools::md5sum(file.path(SHOT_DIR, "v121_phone_dragged.png")))))
js(m, "window.scrollTo(0, 0); 1"); Sys.sleep(0.2)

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
if (any(!AT$res$pass)) quit(status = 1)   # a failed check makes the script exit nonzero on its own (the suite also counts the CSV rows)
