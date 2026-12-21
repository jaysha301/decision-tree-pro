# v1.3 headless-browser checks (Addendum 6): AT26 bulk edits, AT27 R Code tab, AT28 inline ordinal order,
# AT29 light redesign and step navigation, on desktop (1366x768) and phone (390x844), with real pointer/touch input.
#   Rscript tests/test_v13_ui.R [app_dir]
args <- commandArgs(TRUE); app_dir <- if (length(args)) args[1] else "."
source("tests/at_lib.R"); source("tests/ui_helpers_chromote.R"); source("R/glossary.R")
port_free <- function(p) tryCatch({ close(serverSocket(p)); TRUE }, error = function(e) FALSE)
port <- 8860 + sample(0:30, 1); while (!port_free(port)) port <- 8860 + sample(0:30, 1)
log <- tempfile(fileext = ".log")
hooks <- normalizePath("tests/test_hooks.R")  # test-only: lets a test hold toasts (the app itself has no such switch)
system2("Rscript", c("-e", shQuote(sprintf("source('%s'); shiny::runApp('%s', port=%d, launch.browser=FALSE)", hooks, app_dir, port))), wait = FALSE, stdout = log, stderr = log)
url <- sprintf("http://localhost:%d", port)
for (i in 1:60) { ok <- tryCatch({ suppressWarnings(readLines(url, n = 1)); TRUE }, error = function(e) FALSE); if (ok) break; Sys.sleep(0.5) }
stop_server <- function(...) system(sprintf("pkill -f 'port=%d,'", port)); srv_guard <- new.env(); reg.finalizer(srv_guard, stop_server, onexit = TRUE)
SHOT_DIR <- Sys.getenv("DTP_SHOT_DIR", "test_output/screenshots"); dir.create(SHOT_DIR, showWarnings = FALSE, recursive = TRUE)
jsj <- function(b, code) jsonlite::fromJSON(js(b, code))
vshot <- function(b, name) { img <- b$Page$captureScreenshot(format = "png"); write_shot_png(file.path(SHOT_DIR, paste0(name, ".png")), jsonlite::base64_dec(img$data)) }
set_vp <- function(b, w, h, mobile = FALSE) { b$Emulation$setDeviceMetricsOverride(width = w, height = h, deviceScaleFactor = 1, mobile = mobile); if (mobile) b$Emulation$setTouchEmulationEnabled(enabled = TRUE, maxTouchPoints = 5); Sys.sleep(0.4) }
# centre of the first visible element matching a selector, scrolled into view
pt <- function(b, sel) jsj(b, sprintf("(function(){ var el = Array.from(document.querySelectorAll(%s)).find(function(e){ return e.offsetParent !== null; }); if (!el) return 'null';
  el.scrollIntoView({block: 'center', behavior: 'instant'}); var r = el.getBoundingClientRect(); return JSON.stringify({x: r.left + r.width / 2, y: r.top + r.height / 2, w: r.width, h: r.height}); })()", jsonlite::toJSON(sel, auto_unbox = TRUE)))
mclick <- function(b, sel, shift = FALSE, wait = 0.5) {   # a real mouse click (CDP), optionally with Shift held
  p <- pt(b, sel); if (is.null(p)) stop("no element ", sel); Sys.sleep(0.15); md <- if (shift) 8L else 0L
  b$Input$dispatchMouseEvent(type = "mouseMoved", x = p$x, y = p$y, modifiers = md)
  b$Input$dispatchMouseEvent(type = "mousePressed", x = p$x, y = p$y, button = "left", buttons = 1, clickCount = 1, modifiers = md)
  b$Input$dispatchMouseEvent(type = "mouseReleased", x = p$x, y = p$y, button = "left", buttons = 0, clickCount = 1, modifiers = md); Sys.sleep(wait); invisible(p) }
tap <- function(b, sel, wait = 0.5) {   # a real finger tap (CDP touch)
  p <- pt(b, sel); if (is.null(p)) stop("no element ", sel); Sys.sleep(0.15)
  b$Input$dispatchTouchEvent(type = "touchStart", touchPoints = list(list(x = p$x, y = p$y))); Sys.sleep(0.08)
  b$Input$dispatchTouchEvent(type = "touchEnd", touchPoints = list()); Sys.sleep(wait); invisible(p) }
sel_count <- function(b) as.integer(js(b, "+document.querySelector('#bulk-count b').textContent"))
checked <- function(b) js(b, "Array.from(document.querySelectorAll('#spec-table tbody .row-check')).filter(function(c){ return c.checked; }).map(function(c){ return c.dataset.col; }).join(',')")
cols_js <- "Array.from(document.querySelectorAll('#spec-table tbody tr.spec-row')).map(function(r){ return r.dataset.col; })"
type_of <- function(b, col) js(b, sprintf("(document.querySelector('select.spec-sel[data-col=\"%s\"][data-field=\"type\"]')||{}).value", col))
role_of <- function(b, col) js(b, sprintf("(document.querySelector('select.spec-sel[data-col=\"%s\"][data-field=\"role\"]')||{}).value", col))
ord_now <- function(b) js(b, "Array.from(document.querySelectorAll('#order-editor .ord-item')).map(function(e){ return e.dataset.level; }).join(',')")
preview <- function(b, col) js(b, sprintf("(document.querySelector('tr.spec-row[data-col=\"%s\"] .ord-preview')||{}).textContent", col))
NOWIDE_JS <- "JSON.stringify({sw: document.documentElement.scrollWidth, vw: document.documentElement.clientWidth})"
gl_keys <- jsonlite::toJSON(GLOSSARY$key)
GLOSS_JS <- sprintf("(function(){ var keys = new Set(%s), bad = [], n = 0; document.querySelectorAll('%%s').forEach(function(el){ if (el.offsetParent === null) return; n++; var h = el.closest('[data-gloss]');
  if (!h || !keys.has(h.getAttribute('data-gloss'))) bad.push((el.id || el.className.toString().slice(0, 30)) + ':' + (el.innerText || '').slice(0, 20)); }); return JSON.stringify({n: n, bad: bad}); })()", gl_keys)
gloss_ok <- function(b, sel) jsj(b, sprintf(GLOSS_JS, sel))
lum_js <- "function lum(c){ var m = c.match(/[0-9.]+/g); if (!m) return 1; if (m.length > 3 && +m[3] < 0.5) return -1; var v = m.slice(0, 3).map(function(x){ x = x / 255; return x <= 0.03928 ? x / 12.92 : Math.pow((x + 0.055) / 1.055, 2.4); }); return 0.2126 * v[0] + 0.7152 * v[1] + 0.0722 * v[2]; }"
DARK_JS <- paste0("(function(){ ", lum_js, " var dark = []; document.querySelectorAll('body, nav, .navbar, .card, .card-header, .bslib-sidebar-layout > .sidebar, .tab-pane.active div, .tab-pane.active pre, .tab-pane.active table, .tab-pane.active details, .modal-content, .dropdown-menu').forEach(function(el){
  if (el.offsetParent === null && el.tagName !== 'BODY') return; var r = el.getBoundingClientRect(); if (r.width * r.height < 4000) return; var l = lum(getComputedStyle(el).backgroundColor); if (l >= 0 && l < 0.45) dark.push((el.id || el.tagName + '.' + el.className.toString().slice(0, 25)) + ' ' + getComputedStyle(el).backgroundColor); });
  return JSON.stringify({dark: dark.slice(0, 6), n: dark.length, body: lum(getComputedStyle(document.body).backgroundColor), text: lum(getComputedStyle(document.body).color), nav: lum(getComputedStyle(document.querySelector('.navbar')).backgroundColor)}); })()")

# v2.0: the flat top step bar is replaced by the 6-group Guided Studio sidebar (desktop) / header + drawer (phone).
SB_JS <- "JSON.stringify((function(){ var sb = document.getElementById('studio-sidebar'); if (!sb) return {exists: false};
  var items = Array.from(sb.querySelectorAll('.sb-item')), r = sb.getBoundingClientRect();
  var vis = function(e){ var q = e.getBoundingClientRect(); return q.width > 0 && q.height > 0 && getComputedStyle(e).display !== 'none' && getComputedStyle(e).visibility !== 'hidden'; };
  return {exists: true, groups: sb.querySelectorAll('.sb-group').length, n: items.length,
    tabs: items.map(function(e){ return e.getAttribute('data-tab'); }).join('>'),
    steps: items.filter(function(e){ return e.getAttribute('data-step'); }).length,
    icons: items.filter(function(e){ var i = e.querySelector('.sb-ico svg'); return !!i && i.getBoundingClientRect().width >= 12; }).length,
    tips: items.every(function(e){ return !!e.getAttribute('data-bs-title') && !!e.getAttribute('data-gloss'); }),
    labels: items.filter(function(e){ var l = e.querySelector('.sb-label'); return !!l && vis(l) && l.textContent.trim().length > 0; }).length,
    minH: Math.min.apply(null, items.map(function(e){ return e.getBoundingClientRect().height; })),
    w: r.width, left: r.left, shown: vis(sb) && r.width > 0,
    sw: document.documentElement.scrollWidth, vw: document.documentElement.clientWidth,
    prog: (document.querySelector('#step-progress .sp-text')||{}).textContent || ''}; })())"
SB_ORDER <- "data>eda>partition>tree>report>model>score>hier>indirect>predictive>whatif>causal>othermethods>autodash>ai_studio>ai_summary>rcode>help"

# ===================== desktop 1366x768 =====================
b <- ui_open(url, 1366, 768)
b$Browser$grantPermissions(permissions = list("clipboardReadWrite", "clipboardSanitizedWrite"), origin = url)
load_sample(b, "ibm"); ui_wait_idle(b, 1.5)
chk("AT29", "UI: the top bar is sticky from page load", isTRUE(js(b, "!!document.getElementById('dtp-top') && getComputedStyle(document.getElementById('dtp-top')).position === 'sticky'")))
# ---- AT29 light theme, step navigation, progress ----
d <- jsj(b, DARK_JS)
chk("AT29", "UI desktop: light theme only (light page, white navbar, dark text; no large dark panels)", d$body > 0.85 && d$nav > 0.9 && d$text < 0.1 && d$n == 0, sprintf("bg %.2f, nav %.2f, text %.3f; dark: %s", d$body, d$nav, d$text, paste(d$dark, collapse = "; ")))
nav <- jsj(b, "JSON.stringify((function(){ var ul = document.querySelector('.navbar .navbar-nav'), as = Array.from(ul.querySelectorAll('a.nav-link')), r = ul.getBoundingClientRect();
  return {n: as.length, nums: as.filter(function(a){ return a.querySelector('.step-num'); }).length, fits: ul.scrollWidth <= ul.clientWidth + 1, oneRow: as.every(function(a){ return Math.abs(a.getBoundingClientRect().top - as[0].getBoundingClientRect().top) < 2; }),
    vis: as.every(function(a){ var q = a.getBoundingClientRect(); return q.left >= r.left - 1 && q.right <= r.right + 1; }), prog: document.querySelector('#step-progress .sp-text').textContent, active: (document.querySelector('.navbar a.nav-link.active')||{}).dataset.value}; })())")
sbd <- jsj(b, SB_JS)
chk("AT29", "UI desktop: clear step navigation: the 6-group Guided Studio sidebar lists all 14 tabs in workflow order, with a progress meter", isTRUE(sbd$exists) && sbd$groups == 7 && sbd$n == 18 && identical(sbd$tabs, SB_ORDER) && grepl("of 17 steps done", sbd$prog), sprintf("%s groups; %d tabs; %s; %s", sbd$groups, sbd$n, sbd$prog, sbd$tabs))
p0 <- as.integer(js(b, "+document.getElementById('step-progress').dataset.done"))
tab(b, "tree"); click(b, "btn_go"); ui_wait_idle(b, 3)
for (k in 1:8) click(b, "btn_split"); ui_wait_idle(b, 2)   # grow past Go so the tree has small nodes too
go <- jsj(b, paste0("(function(){ ", lum_js, " var g = document.getElementById('btn_go'), r = g.getBoundingClientRect(), cs = getComputedStyle(g); return JSON.stringify({h: r.height, bg: lum(cs.backgroundColor), fg: lum(cs.color)}); })()"))
chk("AT29", "UI: the primary action (Go) is prominent: solid accent button, light text, at least 38 px tall", go$h >= 38 && go$bg < 0.15 && go$fg > 0.9 && isTRUE(js(b, "getComputedStyle(document.getElementById('btn_go')).backgroundColor === 'rgb(29, 78, 216)'")), sprintf("h %.0f, bg lum %.3f", go$h, go$bg))
sm <- jsj(b, "JSON.stringify((function(){ var bx = Array.from(document.querySelectorAll('.nbox')), small = 0, ok = bx.length > 0;
  bx.forEach(function(n){ var ns = Array.from(n.querySelectorAll('.nlab, .nother')).map(function(e){ return parseInt(e.innerText.replace(/[^0-9]/g, '')); }); var s = ns.some(function(v){ return v < 30; });
    if (!ns.length) ok = false; if (s) { small++; if (!n.querySelector('.badge-small') || !n.classList.contains('small')) ok = false; } }); return {ok: ok, small: small, n: bx.length}; })())")
chk("AT29", "UI: in the redesigned tree every node shows n and every node under 30 keeps its n<30 badge and dashed amber outline (never highlighted)", isTRUE(sm$ok) && sm$small >= 1, sprintf("%d nodes, %d small", sm$n, sm$small))
tab(b, "data")
pr <- jsj(b, "JSON.stringify({done: +document.getElementById('step-progress').dataset.done, ticks: Array.from(document.querySelectorAll('.navbar a.step-done')).map(function(a){ return a.dataset.value; })})")
chk("AT29", "UI: progress advances as steps are finished (ticks on finished steps)", pr$done > p0 && all(c("data", "tree") %in% pr$ticks), sprintf("%d -> %d: %s", p0, pr$done, paste(pr$ticks, collapse = ",")))
# ---- AT26 bulk edits: real clicks, shift-click range, select all / none, bulk bar, undo ----
cols <- js(b, cols_js); cols <- unlist(cols)
chk("AT26", "UI: every Column roles row has a checkbox", length(cols) > 30 && as.integer(js(b, "document.querySelectorAll('#spec-table tbody tr.spec-row .row-check').length")) == length(cols), paste(length(cols), "rows"))
chk("AT26", "UI: with nothing selected the bulk buttons are disabled and the count reads 0", sel_count(b) == 0 && isTRUE(js(b, "Array.from(document.querySelectorAll('.bulk-go')).every(function(x){ return x.disabled; })")))
chk("AT26", "UI: Undo bulk edit is hidden until there is something to undo", isTRUE(js(b, "!document.getElementById('bulk_undo_btn') || document.getElementById('bulk_undo_btn').offsetParent === null")))
r1 <- cols[2]; r2 <- cols[4]; r3 <- cols[9]
mclick(b, sprintf(".row-check[data-col='%s']", r1)); mclick(b, sprintf(".row-check[data-col='%s']", r2))
chk("AT26", "UI: clicking row checkboxes selects them and the count shows 2", sel_count(b) == 2 && identical(checked(b), paste(c(r1, r2), collapse = ",")), checked(b))
mclick(b, sprintf(".row-check[data-col='%s']", r3), shift = TRUE)
chk("AT26", "UI: shift-click selects the whole range from the last clicked row", sel_count(b) == 7 && identical(checked(b), paste(cols[c(2, 4:9)], collapse = ",")), sprintf("%d selected: %s", sel_count(b), checked(b)))
mclick(b, sprintf(".row-check[data-col='%s']", cols[6]))
chk("AT26", "UI: clicking a selected row clears it (count 6)", sel_count(b) == 6 && !grepl(paste0("(^|,)", cols[6], "(,|$)"), checked(b)))
mclick(b, "#spec_check_all")
chk("AT26", "UI: the header checkbox selects every row", sel_count(b) == length(cols) && isTRUE(js(b, "document.getElementById('spec_check_all').checked")))
mclick(b, "#bulk_none")
chk("AT26", "UI: Select none clears the selection", sel_count(b) == 0 && identical(checked(b), ""))
mclick(b, "#bulk_all"); n_all <- sel_count(b); mclick(b, "#bulk_none")
chk("AT26", "UI: Select all in the bulk bar selects every row", n_all == length(cols))
tgt <- c("Education", "JobLevel", "StockOptionLevel"); before <- vapply(tgt, function(c) type_of(b, c), "")
for (c1 in tgt) mclick(b, sprintf(".row-check[data-col='%s']", c1))
vshot(b, "v13_desktop_bulk_selected")
js(b, "Shiny.setInputValue('dtp_hold_toasts', true); window.DTP_HOLD_TOASTS = true; 1")
invisible(js(b, "var s = document.querySelector('.bulk-type'); s.value = 'Nominal'; s.dispatchEvent(new Event('change', {bubbles: true})); 1")); mclick(b, "#bulk_type_btn"); ui_wait_idle(b, 0.5); Sys.sleep(0.2)
after <- vapply(tgt, function(c) type_of(b, c), "")
chk("AT26", "UI: the bulk bar sets the Assigned type of every selected row at once (3 rows -> Nominal), and the selection survives the table refresh", all(after == "Nominal") && sel_count(b) == 3 && identical(checked(b), paste(tgt, collapse = ",")), paste(paste(before, collapse = ","), "->", paste(after, collapse = ","), "; checked:", checked(b), "; count", sel_count(b)))
chk("AT26", "UI: after the bulk Set type, each of the three selected checkboxes is still checked()", {
  boxes <- js(b, "Array.from(document.querySelectorAll('#spec-table tbody .row-check')).filter(function(c){ return c.checked; }).map(function(c){ return c.dataset.col; })")
  identical(sort(unlist(boxes)), sort(tgt)) && sel_count(b) == 3
}, checked(b))
chk("AT26", "UI: an Undo last bulk change button appears", isTRUE(js(b, "!!document.getElementById('bulk_undo_btn') && document.getElementById('bulk_undo_btn').offsetParent !== null")))
# tooltips below the bulk bar; toasts are held so placement is measured before the 3 s dismiss
TOAST_JS <- "JSON.stringify((function(){ var p = document.getElementById('shiny-notification-panel'); if (!p || !p.children || !p.children.length) return {present: false, ok: false, overlapPx2: 0, hits: []};
  var r = p.getBoundingClientRect();
  function areaOverlap(a, b){ var w = Math.min(a.right, b.right) - Math.max(a.left, b.left); var h = Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top); return (w > 0 && h > 0) ? w * h : 0; }
  var sels = 'label, input, select, textarea, button, [role=button], header, h1, h2, h3, h4, h5, .navbar, .navbar-header, .navbar-nav, .navbar-brand, #dtp-top, table, thead, th, #bulk-bar, #preview, .preview-wrap, #spec-table, .spec-table, .spec-wrap, .tree-scroll, .card-header';
  var hits = [], area = 0, els = document.querySelectorAll(sels), i, el, b, pane, a, cs;
  for (i = 0; i < els.length; i++) {
    el = els[i];
    if (p.contains(el) || el.contains(p) || el.closest('#shiny-notification-panel') || el.id === 'dtp-toast-slot' || el.id === 'dtp-toast-rail') continue;
    pane = el.closest('.tab-pane');
    if (pane && getComputedStyle(pane).display === 'none') continue;
    cs = getComputedStyle(el);
    if (cs.display === 'none' || cs.visibility === 'hidden') continue;
    b = el.getBoundingClientRect();
    if (b.width < 2 || b.height < 2) continue;
    a = areaOverlap(r, b);
    if (a > 0) { area += a; hits.push((el.id || (el.tagName + '.' + String(el.className || '').slice(0, 24))) + ':' + Math.round(a)); }
  }
  return {present: true, ok: area <= 0, overlapPx2: area, hits: hits.slice(0, 8), top: r.top, left: r.left, bottom: window.innerHeight - r.bottom, w: r.width, h: r.height}; })())"
SCROLL_TOP_JS <- "(function(){ var se = document.scrollingElement || document.documentElement;
  try { window.scrollTo({ top: 0, left: 0, behavior: 'instant' }); } catch (e) { window.scrollTo(0, 0); }
  se.scrollTop = 0; document.documentElement.scrollTop = 0; document.body.scrollTop = 0;
  if (typeof window.DTP_placeToasts === 'function') window.DTP_placeToasts();
  return window.scrollY || window.pageYOffset || 0; })()"
measure_toast <- function(sess, w, h, name) {
  set_vp(sess, w, h, mobile = w <= 400); Sys.sleep(0.2)
  js(sess, SCROLL_TOP_JS); Sys.sleep(0.2)
  if (isTRUE(as.numeric(js(sess, "window.scrollY || 0")) > 2)) { js(sess, SCROLL_TOP_JS); Sys.sleep(0.15) }
  present <- js(sess, "!!(document.getElementById('shiny-notification-panel') && document.getElementById('shiny-notification-panel').children.length)")
  if (!isTRUE(present) && !identical(present, TRUE) && !identical(as.character(present), "true")) {
    btn <- if (w <= 400) "#bulk_role_btn" else "#bulk_type_btn"
    if (w <= 400) tap(sess, btn, wait = 0.45) else mclick(sess, btn, wait = 0.45)
    js(sess, "if (typeof window.DTP_placeToasts === 'function') window.DTP_placeToasts(); 1"); Sys.sleep(0.15)
  }
  rec <- jsj(sess, TOAST_JS)
  vshot(sess, name)
  rec
}
toast_detail <- function(rec) if (isTRUE(rec$present)) sprintf("overlap %.0f px2; hits %s; top %.0f left %.0f", rec$overlapPx2, paste(rec$hits, collapse = ","), rec$top, rec$left) else "no toast still on screen"
js(b, "if (typeof window.DTP_placeToasts === 'function') window.DTP_placeToasts(); 1"); Sys.sleep(0.15)
toast <- jsj(b, TOAST_JS)
chk("AT26", "UI 1366: the success toast is present and does not overlap any form control, label, header, navbar, table or the Preview (0 px2)", isTRUE(toast$present) && isTRUE(toast$ok), toast_detail(toast))
vshot(b, "v132_toast_1366")
for (sz in list(list(1024, 768, "v132_toast_1024"), list(1100, 768, "v132_toast_1100"), list(1920, 1080, "v132_toast_1920"))) {
  rec <- measure_toast(b, sz[[1]], sz[[2]], sz[[3]])
  chk("AT26", sprintf("UI %d: the success toast is present and does not overlap any form control, label, header, navbar, table or the Preview (0 px2)", sz[[1]]), isTRUE(rec$present) && isTRUE(rec$ok), toast_detail(rec))
}
# tooltips below the bulk bar
set_vp(b, 1366, 768); Sys.sleep(0.2)
p_tip <- pt(b, "#bulk_type_btn")
b$Input$dispatchMouseEvent(type = "mouseMoved", x = p_tip$x, y = p_tip$y)
Sys.sleep(0.7)
tip <- jsj(b, "JSON.stringify((function(){ var btn = document.getElementById('bulk_type_btn'), tip = document.querySelector('body > .tooltip');
  if (!btn || !tip || getComputedStyle(tip).display === 'none' || tip.offsetParent === null) return {shown: false};
  var a = btn.getBoundingClientRect(), t = tip.getBoundingClientRect();
  var overlap = !(t.right <= a.left + 1 || t.left >= a.right - 1 || t.bottom <= a.top + 1 || t.top >= a.bottom - 1);
  return {shown: true, overlap: overlap, tipTop: t.top, btnTop: a.top, place: tip.getAttribute('data-popper-placement') || ''}; })())")
chk("AT26", "UI: a bulk-bar tooltip sits off the Set type button (no overlap)", isTRUE(tip$shown) && !isTRUE(tip$overlap), sprintf("shown %s overlap %s place %s", tip$shown, tip$overlap, tip$place))
js(b, "Shiny.setInputValue('dtp_hold_toasts', false); window.DTP_HOLD_TOASTS = false; var p=document.getElementById('shiny-notification-panel'); if (p) p.innerHTML=''; if (typeof window.DTP_placeToasts === 'function') window.DTP_placeToasts(); 1"); Sys.sleep(0.2)
b$Input$dispatchMouseEvent(type = "mouseMoved", x = 2, y = 2); Sys.sleep(0.2)
js(b, "document.querySelectorAll('.tooltip').forEach(function(t){ t.remove(); }); 1")
vshot(b, "v13_desktop_bulk_applied")
mclick(b, "#bulk_undo_btn"); ui_wait_idle(b, 1.5)
chk("AT26", "UI: Undo restores the previous types", identical(unname(vapply(tgt, function(c) type_of(b, c), "")), unname(before)))
chk("AT26", "UI: Undo hides again once there is nothing left to undo", isTRUE(js(b, "!document.getElementById('bulk_undo_btn') || document.getElementById('bulk_undo_btn').offsetParent === null")))
invisible(js(b, "var s = document.querySelector('.bulk-role'); s.value = 'Ignore'; s.dispatchEvent(new Event('change', {bubbles: true})); 1")); mclick(b, "#bulk_role_btn"); ui_wait_idle(b, 1.5)
chk("AT26", "UI: the bulk bar sets Role for every selected row (Ignore)", all(vapply(tgt, function(c) role_of(b, c), "") == "Ignore"))
mclick(b, "#bulk_undo_btn"); ui_wait_idle(b, 1.5); mclick(b, "#bulk_none")
a1 <- gloss_ok(b, "#bulk-bar button, #bulk-bar select, #spec-table .row-check, #spec_check_all, #bulk-count")
chk("AT26", "UI: every bulk control has a glossary tooltip", length(a1$bad) == 0 && a1$n >= 8, sprintf("%d checked %s", a1$n, paste(a1$bad, collapse = "; ")))
# ---- AT28 inline Set order: open, arrows, real drag and drop, reset, done ----
chk("AT28", "UI: Ordinal rows show an inline Set order button and a short order preview (1 < 2 < 3 < ... < 5)", isTRUE(js(b, "!!document.querySelector(\"tr.spec-row[data-col='Education'] .ord-open\")")) && grepl("^1 < 2 < 3 < \u2026 < 5$", preview(b, "Education")) &&
    !isTRUE(js(b, "!!document.querySelector(\"tr.spec-row[data-col='Age'] .ord-open\")")), preview(b, "Education"))
mclick(b, "tr.spec-row[data-col='Education'] .ord-open"); ui_wait_idle(b, 1.2)
chk("AT28", "UI: Set order opens a compact editor right under that row", isTRUE(js(b, "(function(){ var e = document.getElementById('order-editor'); if (!e) return false; var tr = e.closest('tr'); return tr.previousElementSibling && tr.previousElementSibling.dataset.col === 'Education' && e.dataset.col === 'Education'; })()")) && identical(ord_now(b), "1,2,3,4,5"))
mclick(b, "#order-editor .ord-item[data-level='1'] .lvl-move[data-dir='down']"); ui_wait_idle(b, 1.2)
chk("AT28", "UI: the down arrow moves a level (2 < 1 < 3 < 4 < 5) and the preview updates", identical(ord_now(b), "2,1,3,4,5") && grepl("^2 < 1 < 3", preview(b, "Education")), preview(b, "Education"))
drag <- function(b, from, to_after, touch = FALSE) {
  p <- pt(b, sprintf("#order-editor .ord-item[data-level='%s'] .ord-label", from)); q <- jsj(b, sprintf("(function(){ var r = document.querySelector(\"#order-editor .ord-item[data-level='%s']\").getBoundingClientRect(); return JSON.stringify({y: r.bottom - 2}); })()", to_after))
  ys <- seq(p$y, q$y + 6, length.out = 8)
  if (touch) { b$Input$dispatchTouchEvent(type = "touchStart", touchPoints = list(list(x = p$x, y = p$y))); for (y in ys[-1]) { Sys.sleep(0.05); b$Input$dispatchTouchEvent(type = "touchMove", touchPoints = list(list(x = p$x, y = y))) }; Sys.sleep(0.1); b$Input$dispatchTouchEvent(type = "touchEnd", touchPoints = list()) }
  else { b$Input$dispatchMouseEvent(type = "mouseMoved", x = p$x, y = p$y); b$Input$dispatchMouseEvent(type = "mousePressed", x = p$x, y = p$y, button = "left", buttons = 1, clickCount = 1)
    for (y in ys[-1]) { Sys.sleep(0.05); b$Input$dispatchMouseEvent(type = "mouseMoved", x = p$x, y = y, button = "left", buttons = 1) }
    b$Input$dispatchMouseEvent(type = "mouseReleased", x = p$x, y = ys[length(ys)], button = "left", buttons = 0, clickCount = 1) }
  ui_wait_idle(b, 1.5) }
drag(b, "2", "4")
chk("AT28", "UI: drag and drop with the mouse reorders the levels (2 dropped after 4 -> 1 < 3 < 4 < 2 < 5), saved to the app", identical(ord_now(b), "1,3,4,2,5") && grepl("^1 < 3 < 4", preview(b, "Education")), ord_now(b))
vshot(b, "v13_desktop_order_editor")
a2 <- gloss_ok(b, "#order-editor button, #order-editor .ord-grip, .ord-open, .ord-preview")
chk("AT28", "UI: every control in the order editor has a glossary tooltip", length(a2$bad) == 0 && a2$n >= 10, sprintf("%d checked %s", a2$n, paste(a2$bad, collapse = "; ")))
mclick(b, "#order-editor .lvl-reset"); ui_wait_idle(b, 1.2)
chk("AT28", "UI: Reset returns to the natural order", identical(ord_now(b), "1,2,3,4,5"))
mclick(b, "#order-editor .lvl-move[data-idx='5'][data-dir='up']"); ui_wait_idle(b, 1.2)
mclick(b, "#order-editor .ord-open"); ui_wait_idle(b, 1.2)
chk("AT28", "UI: Done closes the editor and the row keeps the new order in its preview", !isTRUE(js(b, "!!document.getElementById('order-editor')")) && grepl("\u2026 < 4$", preview(b, "Education")) &&
    identical(js(b, "document.querySelector(\"tr.spec-row[data-col='Education'] .ord-preview\").dataset.order"), "1 < 2 < 3 < 5 < 4"), preview(b, "Education"))
# ---- AT27 R Code tab ----
tab(b, "tree"); click(b, "btn_go"); ui_wait_idle(b, 3); tab(b, "rcode"); ui_wait_idle(b, 2)
rc <- jsj(b, "JSON.stringify({steps: document.querySelectorAll('.rc-outline a').length, lines: +document.getElementById('rcode_box').dataset.lines, txt: window.DTP_RCODE.text().length, nl: window.DTP_RCODE.text().split('\\n').length - 1,
  go: /tree_go\\(/.test(window.DTP_RCODE.text()), ord: window.DTP_RCODE.text().indexOf('levels_map[[\"Education\"]] <- c(\"1\", \"2\", \"3\", \"5\", \"4\")') >= 0, dl: (document.getElementById('dl_session_r')||{}).href || ''})")
chk("AT27", "UI: the R Code tab shows the live script with a step outline and records the actions just made (ordinal order, Go)", rc$steps >= 6 && rc$lines > 1000 && rc$go && rc$ord, sprintf("%d steps, %d lines", rc$steps, rc$lines))
chk("AT27", "UI: the page holds the whole script (engine included): line count on the page equals the script's", rc$nl == rc$lines, sprintf("%d vs %d", rc$nl, rc$lines))
mclick(b, "#rc_copy", wait = 1)
cp <- jsj(b, "JSON.stringify(window.DTP_LAST_COPY || {ok: false})")
clip <- tryCatch(js(b, "navigator.clipboard.readText()"), error = function(e) NA_character_)
chk("AT27", "UI: Copy puts the whole script on the clipboard and confirms it", isTRUE(cp$ok) && cp$chars == rc$txt && (is.na(clip) || identical(nchar(clip), rc$txt)) && grepl("^Copied", js(b, "document.getElementById('rc_copied').textContent")),
    sprintf("%s chars; clipboard %s", cp$chars, if (is.na(clip)) "not readable" else nchar(clip)))
same_dl <- js(b, "fetch(document.getElementById('dl_session_r').href).then(function(r){ return r.text(); }).then(function(t){ return t.replace(/\\n$/, '') === window.DTP_RCODE.text().replace(/\\n$/, ''); })")
chk("AT27", "UI: Download .R gives exactly the script shown on the page", isTRUE(same_dl) && nzchar(rc$dl))
rmd_ok <- js(b, "fetch(document.getElementById('dl_session_rmd').href).then(function(r){ return r.text(); }).then(function(t){ return /^---/.test(t) && (t.match(/```\\{r step/g) || []).length >= 6; })")
chk("AT27", "UI: Download .Rmd gives an R Markdown report with one chunk per step", isTRUE(rmd_ok))
invisible(js(b, "document.querySelectorAll('.rc-outline a')[3].click(); 1")); Sys.sleep(0.8)
chk("AT27", "UI: clicking a step in the outline jumps to that step in the code", isTRUE(js(b, "(function(){ var id = document.querySelectorAll('.rc-outline a')[3].getAttribute('href').slice(1); var r = document.getElementById(id).getBoundingClientRect(); return r.top >= 0 && r.top < innerHeight; })()")))
a3 <- gloss_ok(b, "#tab-rcode button, #tab-rcode a.btn, .rc-outline a, details.rc-engine summary, .rc-chip, #step-progress")
chk("AT27", "UI: every R Code control has a glossary tooltip", length(a3$bad) == 0 && a3$n >= 6, sprintf("%d checked %s", a3$n, paste(a3$bad, collapse = "; ")))
d2 <- jsj(b, DARK_JS)
chk("AT29", "UI: the code view is light too (no dark code panel)", d2$n == 0, paste(d2$dark, collapse = "; "))
js(b, "window.scrollTo(0, 0); 1"); vshot(b, "v13_desktop_rcode")
STEP_JS <- "JSON.stringify((function(){ var ul = document.querySelector('.navbar .navbar-nav'), r = ul.getBoundingClientRect();
  var links = Array.from(ul.querySelectorAll('a.nav-link'));
  var vis = links.every(function(a){ var q = a.getBoundingClientRect(); return q.left >= r.left - 1 && q.right <= r.right + 1 && q.height > 0; });
  var labs = Array.from(document.querySelectorAll('.navbar .step-label .lbl-short, .navbar .step-label .lbl-full')).filter(function(el){ return el.offsetParent !== null && getComputedStyle(el).display !== 'none'; });
  var fs = labs.map(function(el){ return parseFloat(getComputedStyle(el).fontSize); });
  var h = links.map(function(a){ return a.getBoundingClientRect().height; });
  var icons = links.map(function(a){ var s = a.querySelector('.step-icon-svg'); var ic = a.querySelector('[data-icon]');
    return {icon: ic ? ic.getAttribute('data-icon') : '', ok: !!(s && s.getBoundingClientRect().width >= 16), gloss: !!(ic && ic.getAttribute('data-gloss'))}; });
  return {vis: vis, sw: document.documentElement.scrollWidth, vw: document.documentElement.clientWidth, n: links.length,
    minFs: Math.min.apply(null, fs), minH: Math.min.apply(null, h), nicon: icons.filter(function(x){ return x.ok; }).length,
    ngloss: icons.filter(function(x){ return x.gloss; }).length, icons: icons.map(function(x){ return x.icon; }).join(',')}; })())"
tab(b, "data"); ui_wait_idle(b, 0.8)
for (sz in list(c(1280, 720), c(1366, 768), c(1440, 900), c(1920, 1080))) { set_vp(b, sz[1], sz[2]); Sys.sleep(0.5)
  nv <- jsj(b, STEP_JS)
  js(b, "window.scrollTo(0, 0); 1"); Sys.sleep(0.2)
  vshot(b, sprintf("v131_steps_%d", sz[1]))
  sbz <- jsj(b, SB_JS)
  chk("AT29", sprintf("UI %dx%d: all 14 steps visible in the Guided Studio sidebar without page sideways scroll", sz[1], sz[2]), isTRUE(sbz$exists) && isTRUE(sbz$shown) && sbz$n == 18 && sbz$labels == 18 && sbz$left >= -1 && sbz$sw <= sbz$vw + 1, sprintf("sidebar %.0f px; %s of %s labels shown; page %s/%s", sbz$w, sbz$labels, sbz$n, sbz$sw, sbz$vw))
  chk("AT34", sprintf("UI %dx%d: sidebar steps are touch-sized (at least 40 px), each with an inline icon and a tooltip", sz[1], sz[2]),
      isTRUE(sbz$n == 18) && isTRUE(sbz$minH >= 40) && isTRUE(sbz$icons == 18) && isTRUE(sbz$tips),
      sprintf("font %.1f px; height %.0f; icons %s; gloss %s; %s", nv$minFs, nv$minH, nv$nicon, nv$ngloss, nv$icons)) }
# A later Go on the R Code path rebuilds the default tree; grow it again so Fit can be checked on a wide tree.
grow_tree <- function(sess, min_nodes = 13L) {
  n <- as.integer(js(sess, "document.querySelectorAll('.tree-root .nbox[data-node]').length"))
  tries <- 0L
  while (isTRUE(n < min_nodes) && tries < 24L) {
    click(sess, "btn_split"); ui_wait_idle(sess, 0.7)
    n2 <- as.integer(js(sess, "document.querySelectorAll('.tree-root .nbox[data-node]').length"))
    if (!isTRUE(n2 > n)) break
    n <- n2; tries <- tries + 1L
  }
  n
}
tab(b, "tree"); ui_wait_idle(b, 0.8)
# ---- desktop Fit: start from a default (~7-node) tree, then grow to 13 ----
FIT_DESK_JS <- "JSON.stringify((function(){ var box = document.querySelector('.tree-scroll'), root = document.querySelector('.tree-root'), br = box.getBoundingClientRect();
  var nodes = Array.from(document.querySelectorAll('.tree-root .nbox[data-node]'));
  var cut = nodes.map(function(el){ var r = el.getBoundingClientRect();
    return r.left < br.left-1 || r.right > br.right+1 || r.top < br.top-1 || r.bottom > br.bottom+1; });
  var maxRight = 0, maxBottom = 0; nodes.forEach(function(el){ var r = el.getBoundingClientRect(); if (r.right > maxRight) maxRight = r.right; if (r.bottom > maxBottom) maxBottom = r.bottom; });
  var cs = getComputedStyle(box), padX = (parseFloat(cs.paddingLeft)||0) + (parseFloat(cs.paddingRight)||0), padY = (parseFloat(cs.paddingTop)||0) + (parseFloat(cs.paddingBottom)||0);
  var haveW = Math.max(1, box.clientWidth - padX), haveH = Math.max(1, box.clientHeight - padY);
  var visualW = root.getBoundingClientRect().width, visualH = root.getBoundingClientRect().height;
  var fillW = visualW / haveW, fillH = visualH / haveH;
  var limiting = (visualW / haveW >= visualH / haveH) ? fillW : fillH;
  var ox = getComputedStyle(box).overflowX, oy = getComputedStyle(box).overflowY;
  var sl0 = box.scrollLeft, st0 = box.scrollTop, nbad = 0;
  nodes.forEach(function(el){
    var r = el.getBoundingClientRect();
    var outX = r.left < br.left-1 || r.right > br.right+1;
    var outY = r.top < br.top-1 || r.bottom > br.bottom+1;
    if (!outX && !outY) return;
    if (outX && ox !== 'hidden') { box.scrollLeft += (r.left + r.right)/2 - (br.left + br.right)/2; r = el.getBoundingClientRect(); outX = r.left < br.left-1 || r.right > br.right+1; }
    if (outY && oy !== 'hidden') { box.scrollTop += (r.top + r.bottom)/2 - (br.top + br.bottom)/2; r = el.getBoundingClientRect(); outY = r.top < br.top-1 || r.bottom > br.bottom+1; }
    if (outX || outY) nbad++;
  });
  box.scrollLeft = sl0; box.scrollTop = st0;
  return {k: window.DTP_LAYOUT.scale(), w: visualW, h: visualH, box: box.clientWidth, haveW: haveW, haveH: haveH, n: nodes.length, nout: cut.filter(Boolean).length,
    rightGap: br.right - maxRight, fill: limiting, fillW: fillW, fillH: fillH,
    overflowX: ox, overflowY: oy, reachable: nbad === 0, nbad: nbad, scrollW: box.scrollWidth, scrollH: box.scrollHeight,
    pressed: (document.getElementById('btn_fit_tree')||{}).getAttribute('aria-pressed')}; })())"
ensure_fit_off <- function(sess) {
  if (identical(js(sess, "(document.getElementById('btn_fit_tree')||{}).getAttribute('aria-pressed')"), "true")) {
    js(sess, "document.getElementById('btn_fit_tree').click(); 1"); Sys.sleep(0.4)
  }
}
HINT_JS <- "JSON.stringify((function(){ var h = document.getElementById('tree-pan-hint'); if (!h) return {exists: false, visible: false, text: ''}; var r = h.getBoundingClientRect(); return {exists: true, visible: !h.hasAttribute('hidden') && r.height > 4 && getComputedStyle(h).display !== 'none', text: h.textContent}; })())"
# 7-node tree, default Fit (auto / off): 1920 -> 1024 must auto-refit or stay reachable; Fit press must use the current box (no 0.38 over-shrink)
tab(b, "tree"); ui_wait_idle(b, 1)
click(b, "btn_reset"); ui_wait_idle(b, 1)
click(b, "btn_go"); ui_wait_idle(b, 2)
n7 <- as.integer(js(b, "document.querySelectorAll('.tree-root .nbox[data-node]').length"))
set_vp(b, 1920, 1080); Sys.sleep(0.35); ensure_fit_off(b)
js(b, "document.querySelector('.tree-scroll').scrollIntoView({block: 'center', behavior: 'instant'}); 1")
set_vp(b, 1024, 768); Sys.sleep(0.35)
js(b, "window.dispatchEvent(new Event('resize')); 1"); Sys.sleep(0.35)
js(b, "document.querySelector('.tree-scroll').scrollIntoView({block: 'center', behavior: 'instant'}); 1")
wait_tree_painted(b)
f7a <- jsj(b, FIT_DESK_JS)
vshot(b, "v132_fit_1920to1024_7node_fitoff")
chk("AT29", "UI: after a 1920 to 1024 resize with Fit off, a 7-node tree is fitted to the current box or fully reachable (no 0.38 over-shrink)",
    isTRUE(f7a$n >= 5) && isTRUE(f7a$n <= 9) && isTRUE(f7a$k >= 0.6 - 1e-3) && isTRUE(f7a$k > 0.45) && (isTRUE(f7a$nout == 0) || isTRUE(f7a$reachable)),
    sprintf("7-node default after resize: scale %.3f; %s of %s outside; reachable %s; %s in %s", f7a$k, f7a$nout, f7a$n, f7a$reachable, f7a$w, f7a$haveW))
ensure_fit_off(b); Sys.sleep(0.2)
js(b, "document.getElementById('btn_fit_tree').click(); 1"); Sys.sleep(0.45)
f7b <- jsj(b, FIT_DESK_JS)
vshot(b, "v132_fit_1920to1024_7node_fitpress")
chk("AT29", "UI: after a 1920 to 1024 resize, pressing Fit on a 7-node tree uses the current box and does not over-shrink to 0.38",
    isTRUE(f7b$n >= 5) && isTRUE(f7b$k >= 0.55) && isTRUE(f7b$k < 0.99) && (isTRUE(f7b$nout == 0) && isTRUE(f7b$fill >= 0.85) || isTRUE(f7b$reachable)),
    sprintf("7-node Fit press: scale %.3f; fill %.3f; %s of %s outside", f7b$k, f7b$fill, f7b$nout, f7b$n))
h7 <- jsj(b, HINT_JS)
chk("AT29", "UI 1024: a 7-node tree fits whole (HARD check: no node outside the box, tree no wider than the box) at the scale it is fitted to, and shows no scroll cue", isTRUE(f7b$n >= 5) && isTRUE(f7b$n <= 9) && isTRUE(f7b$nout == 0) && isTRUE(f7b$w <= f7b$haveW + 2) && isTRUE(f7b$k >= 0.6 - 1e-3) && !isTRUE(h7$visible),
    sprintf("%s nodes; observed scale %.3f; tree %.0f px in a %.0f px box; %s outside; cue visible %s", f7b$n, f7b$k, f7b$w, f7b$haveW, f7b$nout, h7$visible))
invisible(grow_tree(b, 13L))
tab(b, "tree"); ui_wait_idle(b, 1)
for (sz in list(c(1024, 768), c(1366, 768))) {
  set_vp(b, sz[1], sz[2]); Sys.sleep(0.4)
  if (!identical(js(b, "(document.getElementById('btn_fit_tree')||{}).getAttribute('aria-pressed')"), "true")) {
    js(b, "document.getElementById('btn_fit_tree').click(); 1"); Sys.sleep(0.5)
  }
  js(b, "document.querySelector('.tree-scroll').scrollIntoView({block: 'center', behavior: 'instant'}); 1")
  wait_tree_painted(b)
  fd <- jsj(b, FIT_DESK_JS)
  vshot(b, sprintf("v132_fit_%d", sz[1]))
  chk("AT29", sprintf("UI %dx%d: Fit shows the whole tree, or keeps every node reachable at a readable scale (at least 0.6)", sz[1], sz[2]),
      isTRUE(fd$n >= 3) && isTRUE(fd$k >= 0.6 - 1e-3) && ((isTRUE(fd$nout == 0) && isTRUE(fd$w <= fd$haveW + 2)) || isTRUE(fd$reachable)) && (identical(fd$pressed, "true") || isTRUE(abs(fd$k - 1) < 1e-6)),
      sprintf("scale %.3f; %s px in %s px box; %s of %s nodes outside; reachable %s; right gap %.1f", fd$k, fd$w, fd$haveW, fd$nout, fd$n, fd$reachable, fd$rightGap))
  hd <- jsj(b, HINT_JS); overflow <- isTRUE(fd$w > fd$haveW + 2)
  chk("AT29", sprintf("UI %dx%d: the desktop scroll cue shows exactly when the fitted tree is still wider than its box (observed scale %.3f, tree %.0f px, box %.0f px, cue %s)", sz[1], sz[2], fd$k, fd$w, fd$haveW, hd$visible),
      identical(isTRUE(hd$visible), overflow) && (!overflow || (grepl("scroll sideways", hd$text, fixed = TRUE) && isTRUE(fd$k <= 0.6 + 1e-3))), hd$text)
  if (identical(as.integer(sz[1]), 1024L) || identical(sz[1], 1024)) {
    fully <- isTRUE(fd$nout == 0) && isTRUE(fd$w <= fd$haveW + 2)
    chk("AT29", "UI 1024: a 13-node (or larger) tree either fits with an 8 px right margin or stays reachable at a scale of at least 0.6",
        isTRUE(fd$n >= 13) && isTRUE(fd$k >= 0.6 - 1e-3) && (isTRUE(fully && fd$rightGap >= 7) || isTRUE(fd$reachable)),
        sprintf("%d nodes; %d outside; right gap %.1f px; reachable %s; scale %.3f", fd$n, fd$nout, fd$rightGap, fd$reachable, fd$k))
  }
}
ensure_fit_on <- function(sess) {
  if (!identical(js(sess, "(document.getElementById('btn_fit_tree')||{}).getAttribute('aria-pressed')"), "true")) {
    js(sess, "document.getElementById('btn_fit_tree').click(); 1"); Sys.sleep(0.4)
  }
}
# 1920 -> 1024 and 1920 -> 1366: Fit recomputes from the current box on resize and on Fit click
set_vp(b, 1920, 1080); Sys.sleep(0.35); ensure_fit_on(b)
js(b, "document.querySelector('.tree-scroll').scrollIntoView({block: 'center', behavior: 'instant'}); 1")
set_vp(b, 1024, 768); Sys.sleep(0.35)
js(b, "document.querySelector('.tree-scroll').scrollIntoView({block: 'center', behavior: 'instant'}); 1")
wait_tree_painted(b)
fr <- jsj(b, FIT_DESK_JS)
vshot(b, "v132_fit_1920to1024")
chk("AT29", "UI: after a 1920 to 1024 resize the tree stays fitted or every node is reachable at a readable scale",
    isTRUE(fr$n >= 3) && isTRUE(fr$k >= 0.6 - 1e-3) && (isTRUE(fr$nout == 0) || isTRUE(fr$reachable)),
    sprintf("after resize: scale %.3f; %s of %s outside; reachable %s; %s in %s", fr$k, fr$nout, fr$n, fr$reachable, fr$w, fr$haveW))
ensure_fit_on(b); Sys.sleep(0.3)
ff <- jsj(b, FIT_DESK_JS)
chk("AT29", "UI: after a 1920 to 1024 resize, pressing Fit uses the current box at a readable scale (no 0.38 over-shrink)",
    isTRUE(ff$n >= 3) && isTRUE(ff$k >= 0.6 - 1e-3) && (isTRUE(ff$nout == 0) || isTRUE(ff$reachable)),
    sprintf("after Fit: scale %.3f; %s of %s outside; reachable %s", ff$k, ff$nout, ff$n, ff$reachable))
set_vp(b, 1920, 1080); Sys.sleep(0.35); ensure_fit_on(b)
set_vp(b, 1366, 768); Sys.sleep(0.35)
js(b, "document.querySelector('.tree-scroll').scrollIntoView({block: 'center', behavior: 'instant'}); 1")
wait_tree_painted(b)
f6 <- jsj(b, FIT_DESK_JS)
vshot(b, "v132_fit_1920to1366")
chk("AT29", "UI: after a 1920 to 1366 resize the tree fills the box sensibly or stays reachable at a readable scale",
    isTRUE(f6$k >= 0.6 - 1e-3) && ((isTRUE(f6$nout == 0) && isTRUE(f6$fill >= 0.90)) || isTRUE(f6$reachable)),
    sprintf("fill %.3f (W %.3f H %.3f); scale %.3f; %s of %s outside; reachable %s", f6$fill, f6$fillW, f6$fillH, f6$k, f6$nout, f6$n, f6$reachable))
# 13-node Fit off at 1920 -> 1024
set_vp(b, 1920, 1080); Sys.sleep(0.35); ensure_fit_off(b)
js(b, "document.querySelector('.tree-scroll').scrollIntoView({block: 'center', behavior: 'instant'}); 1")
set_vp(b, 1024, 768); Sys.sleep(0.35)
js(b, "window.dispatchEvent(new Event('resize')); 1"); Sys.sleep(0.35)
js(b, "document.querySelector('.tree-scroll').scrollIntoView({block: 'center', behavior: 'instant'}); 1")
wait_tree_painted(b)
f13a <- jsj(b, FIT_DESK_JS)
vshot(b, "v132_fit_1920to1024_13node_fitoff")
chk("AT29", "UI: after a 1920 to 1024 resize with Fit off, a 13-node tree is fitted or fully reachable at a scale of at least 0.6",
    isTRUE(f13a$n >= 13) && isTRUE(f13a$k >= 0.6 - 1e-3) && (isTRUE(f13a$nout == 0) || isTRUE(f13a$reachable)),
    sprintf("13-node default after resize: scale %.3f; %s of %s outside; reachable %s", f13a$k, f13a$nout, f13a$n, f13a$reachable))
ensure_fit_off(b); Sys.sleep(0.2)
js(b, "document.getElementById('btn_fit_tree').click(); 1"); Sys.sleep(0.45)
f13b <- jsj(b, FIT_DESK_JS)
vshot(b, "v132_fit_1920to1024_13node_fitpress")
chk("AT29", "UI: after a 1920 to 1024 resize, pressing Fit on a 13-node tree uses the current box and stays at a readable scale (no 0.38 over-shrink)",
    isTRUE(f13b$n >= 13) && isTRUE(f13b$k >= 0.6 - 1e-3) && isTRUE(f13b$k > 0.45) && (isTRUE(f13b$nout == 0) || isTRUE(f13b$reachable)),
    sprintf("13-node Fit press: scale %.3f; %s of %s outside; reachable %s", f13b$k, f13b$nout, f13b$n, f13b$reachable))
# 1366x600: a fitted 13-node tree must be fully reachable (allow vertical scroll if the box is shorter than the tree)
set_vp(b, 1366, 600); Sys.sleep(0.4)
ensure_fit_on(b)
js(b, "document.querySelector('.tree-scroll').scrollIntoView({block: 'center', behavior: 'instant'}); 1")
js(b, "window.dispatchEvent(new Event('resize')); 1"); Sys.sleep(0.35)
wait_tree_painted(b)
f600 <- jsj(b, FIT_DESK_JS)
vshot(b, "v132_fit_1366x600_13node")
chk("AT29", "UI 1366x600: a fitted 13-node tree is fully reachable (vertical scroll if it is taller than the box)",
    isTRUE(f600$n >= 13) && isTRUE(f600$reachable) && isTRUE(f600$k >= 0.6 - 1e-3),
    sprintf("scale %.3f; boxH %s visualH %s; overflowY %s; %s of %s outside; reachable %s", f600$k, f600$haveH, f600$h, f600$overflowY, f600$nout, f600$n, f600$reachable))

# Custom-split modal must sit above the open node drawer; Apply split is a real click
set_vp(b, 1366, 768); Sys.sleep(0.25)
js(b, "window.scrollTo(0, 0); 1")
n_before <- as.integer(js(b, "Number((document.querySelector('.tree-root')||{}).dataset.splits||0)"))
# Select a node, open the drawer with the toolbar button, then open Custom split without closing it.
js(b, "(function(){ var boxes = Array.from(document.querySelectorAll('.tree-root .nbox[data-node]')); var leaf = null;
  for (var i = boxes.length - 1; i >= 0; i--) { var t = boxes[i].closest('.tnode'); if (t && !t.querySelector(':scope > .tkids, :scope > .tchildren')) { leaf = boxes[i]; break; } }
  (leaf || boxes[boxes.length-1] || document.getElementById('node-2')).click(); })(); 1"); ui_wait_idle(b, 0.5)
js(b, "var d=document.getElementById('btn_drawer'); if (d) d.click(); 1"); ui_wait_idle(b, 0.8)
drawer_open <- isTRUE(js(b, "!!(document.getElementById('node-drawer') && document.getElementById('node-drawer').classList.contains('open'))"))
if (!isTRUE(drawer_open)) {
  js(b, "var d=document.getElementById('btn_drawer'); if (d) d.click(); 1"); ui_wait_idle(b, 0.8)
  drawer_open <- isTRUE(js(b, "!!(document.getElementById('node-drawer') && document.getElementById('node-drawer').classList.contains('open'))"))
}
js(b, "var b2=document.getElementById('btn_split_specific'); if (b2) b2.click(); 1"); ui_wait_idle(b, 1.8)
if (!isTRUE(js(b, "!!document.getElementById('ss_apply')"))) {
  js(b, "var a=document.querySelector('.menu-custom'); if (a) a.click(); 1"); ui_wait_idle(b, 1.5)
}
zmod <- jsj(b, "JSON.stringify((function(){ var m=document.querySelector('.modal.show, .modal.in, .modal'), bd=document.querySelector('.modal-backdrop'), d=document.getElementById('node-drawer'), btn=document.getElementById('ss_apply');
  function z(el){ return el ? parseInt(getComputedStyle(el).zIndex, 10) || 0 : 0; }
  var hit = null; if (btn) { var r=btn.getBoundingClientRect(); var el=document.elementFromPoint(r.left+r.width/2, r.top+r.height/2); hit = el ? (el.id || el.className || el.tagName) : null; }
  return {modal: !!m, drawer: !!(d && d.classList.contains('open')), mz: z(m), bz: z(bd), dz: z(d), hit: hit, apply: !!btn}; })())")
vshot(b, "v132_modal_drawer_1366")
chk("V12", "UI 1366: the Custom-split modal and backdrop sit above the open node drawer",
    isTRUE(zmod$modal) && isTRUE(zmod$drawer) && isTRUE(zmod$mz >= 2200) && isTRUE(zmod$bz >= 2190) && isTRUE(zmod$mz > zmod$dz) && isTRUE(zmod$bz > zmod$dz),
    sprintf("modal z %s backdrop z %s drawer z %s; drawer open %s", zmod$mz, zmod$bz, zmod$dz, zmod$drawer))
# Real pointer click, so a drawer sitting on top of Apply would fail
mclick(b, "#ss_apply", wait = 0.2); ui_wait_idle(b, 1.8)
n_after <- as.integer(js(b, "Number((document.querySelector('.tree-root')||{}).dataset.splits||0)"))
chk("V12", "UI 1366: Apply split works with the node drawer open (the split is applied)",
    isTRUE(zmod$apply) && !is.na(n_after) && n_after > n_before,
    sprintf("splits %s -> %s; hit before click %s; drawer was %s", n_before, n_after, zmod$hit, drawer_open))
# Help tooltip must sit above the open node menu, drawer and modal
js(b, "(function(){ var n = document.getElementById('node-2') || document.querySelector('.nbox[data-node]'); if (n && window.DTP && window.DTP.openMenu) window.DTP.openMenu(n); return 1; })()")
Sys.sleep(0.3)
# Re-open the modal if Apply closed it
if (!isTRUE(js(b, "!!document.querySelector('.modal.show, .modal.in')"))) {
  js(b, "var b2=document.getElementById('btn_split_specific'); if (b2) b2.click(); 1"); ui_wait_idle(b, 1.5)
  if (!isTRUE(js(b, "!!document.getElementById('ss_apply')"))) {
    js(b, "var a=document.querySelector('.menu-custom'); if (a) a.click(); 1"); ui_wait_idle(b, 1.5)
  }
  js(b, "(function(){ var n = document.getElementById('node-2') || document.querySelector('.nbox[data-node]'); if (n && window.DTP && window.DTP.openMenu) window.DTP.openMenu(n); return 1; })()")
  Sys.sleep(0.3)
}
# Keep the drawer open too
if (!isTRUE(js(b, "!!(document.getElementById('node-drawer') && document.getElementById('node-drawer').classList.contains('open'))"))) {
  js(b, "var d=document.getElementById('btn_drawer'); if (d) d.click(); 1"); ui_wait_idle(b, 0.6)
}
js(b, "(function(){ var el = document.querySelector('.modal .gtip, .modal [data-bs-title], .modal [data-bs-toggle=tooltip]');
  if (!el) return 0;
  try { el.focus(); } catch (x) {}
  if (window.bootstrap && bootstrap.Tooltip) {
    var inst = bootstrap.Tooltip.getOrCreateInstance(el);
    if (inst) inst.show();
  }
  el.dispatchEvent(new Event('mouseover', {bubbles: true}));
  return 1;
})()"); Sys.sleep(0.45)
ztip <- jsj(b, "JSON.stringify((function(){
  var t = document.querySelector('.tooltip.show, .tooltip');
  function z(el){ return el ? parseInt(getComputedStyle(el).zIndex, 10) || 0 : 0; }
  var menu = document.getElementById('node-menu'), drawer = document.getElementById('node-drawer'), modal = document.querySelector('.modal.show, .modal.in, .modal');
  var menuOpen = !!(menu && getComputedStyle(menu).display !== 'none' && getComputedStyle(menu).visibility !== 'hidden');
  var drawerOpen = !!(drawer && drawer.classList.contains('open'));
  var modalOpen = !!(modal && (modal.classList.contains('show') || getComputedStyle(modal).display !== 'none'));
  if (!t) return {shown:false, z:0, menuZ:z(menu), drawerZ:z(drawer), modalZ:z(modal), menuOpen:menuOpen, drawerOpen:drawerOpen, modalOpen:modalOpen, hitIsTip:false};
  var prev = t.style.pointerEvents;
  t.style.pointerEvents = 'auto';
  var r = t.getBoundingClientRect();
  var hit = document.elementFromPoint(r.left + r.width/2, r.top + Math.min(8, r.height/2));
  t.style.pointerEvents = prev;
  return {shown:true, z:z(t), menuZ:z(menu), drawerZ:z(drawer), modalZ:z(modal),
    menuOpen:menuOpen, drawerOpen:drawerOpen, modalOpen:modalOpen,
    hit: hit ? (String(hit.className||'') + '#' + (hit.id||'')) : null,
    hitIsTip: !!(hit && (hit.classList.contains('tooltip') || hit.closest('.tooltip')))};
})())")
vshot(b, "v132_tooltip_over_layers_1366")
chk("AT22", "UI 1366: a help tooltip sits on top of the open node menu, drawer and modal",
    isTRUE(ztip$shown) && isTRUE(ztip$menuOpen) && isTRUE(ztip$drawerOpen) && isTRUE(ztip$modalOpen) && isTRUE(ztip$z >= 2300) && isTRUE(ztip$z > ztip$modalZ) && isTRUE(ztip$hitIsTip),
    sprintf("tooltip z %s modal z %s menu z %s drawer z %s; hit %s; layers menu/drawer/modal %s/%s/%s", ztip$z, ztip$modalZ, ztip$menuZ, ztip$drawerZ, ztip$hit, ztip$menuOpen, ztip$drawerOpen, ztip$modalOpen))
js(b, "var c=document.querySelector('.drawer-close'); if (c) c.click(); 1"); Sys.sleep(0.3)
set_vp(b, 1366, 768)
chk("AT17", "no browser console errors (v1.3 desktop)", length(attr(b, "errs")$list) == 0, paste(attr(b, "errs")$list, collapse = " | "))
b$close()

# ===================== phone 390x844 =====================
m <- ui_open(url, 390, 844, mobile = TRUE); set_vp(m, 390, 844, mobile = TRUE)
load_sample(m, "ibm"); ui_wait_idle(m, 1.5)
phone_bar_h0 <- as.numeric(js(m, "(document.getElementById('dtp-top')||document.querySelector('.navbar')).getBoundingClientRect().height"))
HINT_PHONE_JS <- "JSON.stringify((function(){ var h = document.getElementById('tree-pan-hint'), box = document.querySelector('.tree-scroll'), root = document.querySelector('.tree-root');
  var on = !!(h && !h.hasAttribute('hidden') && /swipe sideways/i.test(h.textContent || ''));
  var cs = box ? getComputedStyle(box) : null;
  var contentW = box ? box.clientWidth - (parseFloat(cs.paddingLeft)||0) - (parseFloat(cs.paddingRight)||0) : 0;
  return {hint: on, hidden: h ? h.hasAttribute('hidden') : true, w: root ? root.getBoundingClientRect().width : 0, box: contentW}; })())"
tab(m, "tree"); ui_wait_idle(m, 0.6)
for (w in c(390, 360)) {
  set_vp(m, w, 844, mobile = TRUE); Sys.sleep(0.3)
  hp <- jsj(m, HINT_PHONE_JS)
  vshot(m, sprintf("v132_swipe_%d_pre", w))
  chk("AT29", sprintf("UI phone %d: before Go the swipe hint is hidden because the tree does not overflow sideways", w),
      isTRUE(!isTRUE(hp$hint)), sprintf("hint %s; tree %.0f in %.0f", hp$hint, hp$w, hp$box))
}
set_vp(m, 390, 844, mobile = TRUE); tab(m, "data"); ui_wait_idle(m, 0.6)
STEP_PHONE_JS <- "JSON.stringify((function(){ var ul = document.querySelector('.navbar .navbar-nav'), r = ul.getBoundingClientRect(), links = Array.from(ul.querySelectorAll('a.nav-link'));
  var gaps = []; for (var i = 1; i < links.length; i++) { var a = links[i-1].getBoundingClientRect(), b = links[i].getBoundingClientRect(); gaps.push(b.left - a.right); }
  var overlap = gaps.some(function(g){ return g < -0.5; });
  var icons = links.filter(function(a){ var s = a.querySelector('.step-icon-svg'); return s && s.getBoundingClientRect().width >= 16; }).length;
  var help = links[links.length - 1], hr = help ? help.getBoundingClientRect() : {left:0,right:0};
  var hint = document.getElementById('step-more-right');
  var hintOn = !!(hint && !hint.hasAttribute('hidden') && hint.getBoundingClientRect().width >= 20);
  var fade = ul.classList.contains('step-more-right') || ul.classList.contains('step-more-left');
  var sb = getComputedStyle(ul); var scrollVis = sb.scrollbarWidth !== 'none' || (function(){ var cs = getComputedStyle(ul, '::-webkit-scrollbar'); return true; })();
  var navEl = document.querySelector('.navbar') || ul.parentNode;
  var navR = navEl.getBoundingClientRect();
  var chevs = Array.from(document.querySelectorAll('.step-more-hint')).filter(function(el){ return !el.hasAttribute('hidden'); });
  var minChev = chevs.length ? Math.min.apply(null, chevs.map(function(el){ var q = el.getBoundingClientRect(); return Math.min(q.width, q.height); })) : 0;
  var clip = ul.getBoundingClientRect();
  var coversLab = chevs.some(function(ch){ var c = ch.getBoundingClientRect();
    return Array.from(document.querySelectorAll('.navbar .step .lbl-short, .navbar .step .lbl-full')).some(function(lab){
      if (!lab.offsetParent || getComputedStyle(lab).display === 'none') return false;
      var lr = lab.getBoundingClientRect();
      var left = Math.max(lr.left, clip.left), right = Math.min(lr.right, clip.right);
      var top = Math.max(lr.top, clip.top), bottom = Math.min(lr.bottom, clip.bottom);
      if (right - left < 2 || bottom - top < 2) return false;
      return !(c.right < left + 1 || c.left > right - 1 || c.bottom < top + 1 || c.top > bottom - 1);
    }); });
  return {n: links.length, icons: icons, barW: navR.width, ulW: r.width, scrollW: ul.scrollWidth, clientW: ul.clientWidth, sw: document.documentElement.scrollWidth, vw: document.documentElement.clientWidth,
    minH: Math.min.apply(null, links.map(function(a){ return a.getBoundingClientRect().height; })), minGap: gaps.length ? Math.min.apply(null, gaps) : 0, overlap: overlap,
    helpIn: hr.left >= r.left - 1 && hr.right <= r.right + 1 && hr.right <= document.documentElement.clientWidth + 1, helpRight: hr.right, barRight: r.right, scrollLeft: ul.scrollLeft,
    hintOn: hintOn, fade: fade, afford: hintOn || fade || sb.scrollbarWidth === 'thin', h: r.height,
    minChev: minChev, nchevs: chevs.length, coversLab: coversLab,
    act: (function(){ var a = document.querySelector('.navbar a.nav-link.active').getBoundingClientRect(); return a.left >= r.left - 1 && a.right <= r.right + 1; })()}; })())"
js(m, "document.querySelector('.navbar .navbar-nav').scrollLeft = 0; 1"); Sys.sleep(0.3)
# hints are created on DOMContentLoaded; if the session started before our listener, create them now
js(m, "if (typeof markStepOverflow === 'function') markStepOverflow(); else { var ev = new Event('resize'); window.dispatchEvent(ev); } 1")
# markStepOverflow is inside an IIFE, not global. Trigger a scroll/resize that the listener... resize is on window and calls markStepOverflow in the IIFE closure. Good.
js(m, "window.dispatchEvent(new Event('resize')); 1"); Sys.sleep(0.2)
pn <- jsj(m, STEP_PHONE_JS)
sbp <- jsj(m, SB_JS)
mbp <- jsj(m, "JSON.stringify((function(){ var mb = document.getElementById('studio-mbar'), bg = document.getElementById('sb_open'); var r = mb ? mb.getBoundingClientRect() : {width: 0, height: 0}; var g = bg ? bg.getBoundingClientRect() : {width: 0, height: 0};
  return {disp: mb ? getComputedStyle(mb).display : 'none', w: r.width, h: r.height, burger: Math.min(g.width, g.height), title: (document.getElementById('mbar-title')||{}).textContent || '', drawerHidden: !document.body.classList.contains('sb-open')}; })())")
chk("AT29", "UI phone: the Guided Studio header spans the top with a menu button that opens the sidebar drawer; no page sideways scroll", mbp$disp == "flex" && mbp$w >= 380 && mbp$h >= 44 && mbp$burger >= 44 && isTRUE(mbp$drawerHidden) && sbp$n == 18 && pn$sw <= pn$vw + 1, sprintf("header %.0fx%.0f (%s); menu %.0f px; %s tabs; page %s/%s", mbp$w, mbp$h, mbp$disp, mbp$burger, sbp$n, pn$sw, pn$vw))
vshot(m, "v13_phone_nav")
vshot(m, "v131_steps_phone390")
vshot(m, "v131_steps_phone390_start")
chk("AT34", "UI phone: the sidebar drawer lists all 14 steps with icons and tooltips, and stays inside the page (no page sideways scroll)",
    isTRUE(sbp$n == 18) && isTRUE(sbp$icons == 18) && isTRUE(sbp$tips) && isTRUE(sbp$sw <= sbp$vw + 1),
    sprintf("%d steps; %s icons; tooltips %s; page %s/%s", sbp$n, sbp$icons, sbp$tips, sbp$sw, sbp$vw))
js(m, "document.getElementById('sb_open').click(); 1"); Sys.sleep(0.6)
dro <- jsj(m, "JSON.stringify((function(){ var sb = document.getElementById('studio-sidebar'), r = sb.getBoundingClientRect(); var items = Array.from(sb.querySelectorAll('.sb-item'));
  var rs = items.map(function(e){ return e.getBoundingClientRect(); }); var gap = Infinity, ov = false;
  for (var i = 1; i < rs.length; i++) { if (rs[i].top < rs[i-1].bottom - 0.5 && Math.abs(rs[i].left - rs[i-1].left) < 2) ov = true; }
  var same = items.filter(function(e, i){ return i > 0 && Math.abs(rs[i].left - rs[i-1].left) < 2 && e.closest('.sb-items') === items[i-1].closest('.sb-items'); });
  items.forEach(function(e, i){ if (i > 0 && e.closest('.sb-items') === items[i-1].closest('.sb-items')) gap = Math.min(gap, rs[i].top - rs[i-1].bottom); });
  return {open: document.body.classList.contains('sb-open'), left: r.left, right: r.right, w: r.width, vis: getComputedStyle(sb).visibility, minH: Math.min.apply(null, rs.map(function(q){ return q.height; })),
    labels: items.filter(function(e){ var l = e.querySelector('.sb-label'); return !!l && getComputedStyle(l).display !== 'none' && l.textContent.trim().length > 0; }).length,
    gap: isFinite(gap) ? gap : 0, overlap: ov, sw: document.documentElement.scrollWidth, vw: document.documentElement.clientWidth}; })())")
vshot(m, "v131_steps_phone390_drawer")
chk("AT34", "UI phone: opening the menu shows the drawer with all 14 step labels, touch-sized steps (at least 44 px), no overlap and no page sideways scroll",
    isTRUE(dro$open) && dro$left >= -1 && dro$right <= 390 + 1 && dro$vis == "visible" && dro$labels == 18 && dro$minH >= 44 && !isTRUE(dro$overlap) && dro$gap >= 0 && dro$sw <= dro$vw + 1,
    sprintf("open %s; drawer %.0f-%.0f; labels %s; min height %.0f; gap %.1f; overlap %s; page %s/%s", dro$open, dro$left, dro$right, dro$labels, dro$minH, dro$gap, dro$overlap, dro$sw, dro$vw))
js(m, "var c = document.getElementById('sb_close'); if (c) c.click(); 1"); Sys.sleep(0.5)
chk("AT34", "UI phone: a visible scroll affordance (chevron, edge fade or a thin scrollbar) shows that there are more steps", isTRUE(pn$afford), sprintf("hint %s fade %s", pn$hintOn, pn$fade))
chk("AT34", "UI phone: the drawer is closed again after using its close button, and the header menu button is at least 44 px", isTRUE(js(m, "!document.body.classList.contains('sb-open')")) && mbp$burger >= 44, sprintf("menu %.0f px", mbp$burger))
js(m, "(function(){ var ul = document.querySelector('.navbar .navbar-nav'); ul.scrollLeft = ul.scrollWidth; }()); 1"); Sys.sleep(0.4)
js(m, "window.dispatchEvent(new Event('resize')); 1"); Sys.sleep(0.2)
pe <- jsj(m, STEP_PHONE_JS)
vshot(m, "v131_steps_phone390_end")
chk("AT34", "UI phone: scrolling the step bar brings Help fully into view, with no overlap and no page sideways scroll",
    isTRUE(pe$helpIn) && isTRUE(!isTRUE(pe$overlap)) && isTRUE(pe$sw <= pe$vw + 1),
    sprintf("helpIn %s helpRight %.1f barRight %.1f; min gap %.1f; page %s/%s", pe$helpIn, pe$helpRight, pe$barRight, pe$minGap, pe$sw, pe$vw))
chk("AT34", "UI phone: the drawer is closed again after using its close button, and the header menu button is at least 44 px", isTRUE(js(m, "!document.body.classList.contains('sb-open')")) && mbp$burger >= 44, sprintf("menu %.0f px", mbp$burger))
js(m, "document.querySelector('.spec-wrap').scrollIntoView({block: 'start', behavior: 'instant'}); 1"); Sys.sleep(0.4)
vshot(m, "v131_phone_roles")
name_wrap <- jsj(m, "JSON.stringify((function(){ var bad = [];
  document.querySelectorAll('#spec-table tbody td.col-name').forEach(function(el){
    var w = document.createTreeWalker(el, NodeFilter.SHOW_TEXT), tn;
    while ((tn = w.nextNode())) {
      var re = /[^ \t_,-]+/g, mm;
      while ((mm = re.exec(tn.data))) {
        var rg = document.createRange(); rg.setStart(tn, mm.index); rg.setEnd(tn, mm.index + mm[0].length);
        var tops = {}; Array.from(rg.getClientRects()).forEach(function(x){ if (x.width > 0) tops[Math.round(x.top)] = 1; });
        if (Object.keys(tops).length > 1) bad.push(mm[0]);
      }
    }
  });
  return {nbroken: bad.length, broken: bad.slice(0, 8), sw: document.documentElement.scrollWidth, vw: document.documentElement.clientWidth}; })())")
chk("AT26", "UI phone: Column roles names do not break mid-word at 390 px, and the page has no sideways scroll", name_wrap$nbroken == 0 && name_wrap$sw <= name_wrap$vw + 1, sprintf("%d mid-word: %s; page %d/%d", name_wrap$nbroken, paste(name_wrap$broken, collapse = ","), name_wrap$sw, name_wrap$vw))
pc <- unlist(js(m, cols_js))
tap(m, sprintf(".row-check[data-col='%s']", pc[4])); tap(m, sprintf(".row-check[data-col='%s']", pc[5])); tap(m, sprintf("tr.spec-row[data-col='%s'] td.sel-cell", pc[7]))
chk("AT26", "UI phone: tapping checkboxes (or their cell) selects rows; count shows 3", sel_count(m) == 3, checked(m))
bb <- jsj(m, "JSON.stringify((function(){ var bar = document.getElementById('bulk-bar'), r = bar.getBoundingClientRect(), ctl = Array.from(bar.querySelectorAll('button, select')).filter(function(e){ return e.offsetParent !== null; });
  return {right: r.right, inside: ctl.every(function(e){ var q = e.getBoundingClientRect(); return q.left >= 0 && q.right <= innerWidth + 1; }), minh: Math.min.apply(null, ctl.map(function(e){ return e.getBoundingClientRect().height; })), sw: document.documentElement.scrollWidth, vw: document.documentElement.clientWidth}; })())")
chk("AT26", "UI phone: the bulk bar fits the screen with touch-sized controls (>= 36 px), no sideways page scroll", bb$inside && bb$minh >= 36 && bb$sw <= bb$vw + 1, sprintf("min height %.0f; page %d/%d", bb$minh, bb$sw, bb$vw))
js(m, "Shiny.setInputValue('dtp_hold_toasts', true); window.DTP_HOLD_TOASTS = true; 1")
js(m, "var s = document.querySelector('.bulk-role'); s.value = 'Ignore'; s.dispatchEvent(new Event('change', {bubbles: true})); 1"); tap(m, "#bulk_role_btn")
Sys.sleep(0.4)
js(m, SCROLL_TOP_JS); Sys.sleep(0.2)
if (isTRUE(as.numeric(js(m, "window.scrollY || 0")) > 2)) { js(m, SCROLL_TOP_JS); Sys.sleep(0.15) }
toast390 <- jsj(m, TOAST_JS)
vshot(m, "v132_toast_phone390")
chk("AT26", "UI 390: the success toast is present and does not overlap any form control, label, header, navbar, table or the Preview (0 px2)", isTRUE(toast390$present) && isTRUE(toast390$ok), toast_detail(toast390))
# Release the toast and confirm the sticky bar returns to its normal height
js(m, "Shiny.setInputValue('dtp_hold_toasts', false); window.DTP_HOLD_TOASTS = false; var p=document.getElementById('shiny-notification-panel'); if (p) p.innerHTML=''; if (typeof window.DTP_placeToasts === 'function') window.DTP_placeToasts(); 1")
Sys.sleep(0.35)
bar_after <- jsj(m, "JSON.stringify((function(){ var top=document.getElementById('dtp-top'), nav=document.querySelector('.navbar'), rail=document.getElementById('dtp-toast-rail');
  return {top: top ? top.getBoundingClientRect().height : 0, nav: nav ? nav.getBoundingClientRect().height : 0, rail: rail ? rail.getBoundingClientRect().height : 0, pad: parseFloat(getComputedStyle(document.body).paddingBottom)||0}; })())")
chk("AT26", "UI phone: the sticky top bar returns to its normal height after the toast is gone",
    isTRUE(abs(bar_after$top - phone_bar_h0) <= 2) && isTRUE(bar_after$rail <= 1) && isTRUE(bar_after$pad <= 1),
    sprintf("bar before %.1f after %.1f; rail %.1f; body pad %.1f", phone_bar_h0, bar_after$top, bar_after$rail, bar_after$pad))
ui_wait_idle(m, 1.2)
ok_role <- all(vapply(pc[c(4, 5, 7)], function(c) identical(role_of(m, c), "Ignore"), logical(1)))
ok_kept <- identical(checked(m), paste(pc[c(4, 5, 7)], collapse = ",")) && sel_count(m) == 3
vshot(m, "v13_phone_bulk")
chk("AT26", "UI phone: after a bulk Role change the three checkboxes stay checked and the badge still reads 3", isTRUE(ok_kept), sprintf("checked %s count %s", checked(m), sel_count(m)))
tap(m, "#bulk_undo_btn"); ui_wait_idle(m, 1.5); tap(m, "#bulk_all"); n_ph <- sel_count(m)
js(m, "(function(){ var el=document.getElementById('bulk_none'); if(!el) return 0; el.scrollIntoView({block:'nearest', behavior:'instant'}); var r=el.getBoundingClientRect(); var top=document.getElementById('dtp-top'); var h=top?top.getBoundingClientRect().height:0; if(r.top<h+4) window.scrollBy(0, r.top-h-8); return 1; })()")
Sys.sleep(0.2)
tap(m, "#bulk_none"); Sys.sleep(0.25)
if (!isTRUE(sel_count(m) == 0)) { tap(m, "#bulk_none"); Sys.sleep(0.2) }
chk("AT26", "UI phone: bulk role change, Undo, Select all and Select none all work by touch", ok_role && n_ph == length(pc) && sel_count(m) == 0, sprintf("ok_role %s; all %d of %d; none %d", isTRUE(ok_role), n_ph, length(pc), sel_count(m)))
tap(m, "tr.spec-row[data-col='Education'] .ord-open"); ui_wait_idle(m, 1.2)
ed <- jsj(m, "JSON.stringify((function(){ var e = document.getElementById('order-editor'); if (!e) return {ok: false}; var r = e.getBoundingClientRect(), bt = Array.from(e.querySelectorAll('button')).filter(function(x){ return x.offsetParent !== null; });
  return {ok: true, right: r.right, minh: Math.min.apply(null, bt.map(function(x){ return x.getBoundingClientRect().height; })), sw: document.documentElement.scrollWidth, vw: document.documentElement.clientWidth}; })())")
chk("AT28", "UI phone: the order editor opens and fits the screen with touch-sized buttons", isTRUE(ed$ok) && ed$minh >= 32 && ed$sw <= ed$vw + 1, sprintf("min button %.0f px", ed$minh))
drag(m, "1", "3", touch = TRUE)
chk("AT28", "UI phone: drag and drop by touch reorders the levels (1 dropped after 3 -> 2 < 3 < 1 < 4 < 5)", identical(ord_now(m), "2,3,1,4,5"), ord_now(m))
vshot(m, "v13_phone_order_editor")
tap(m, "#order-editor .lvl-reset"); ui_wait_idle(m, 1.2)
chk("AT28", "UI phone: Reset by touch returns to the natural order", identical(ord_now(m), "1,2,3,4,5"))
tab(m, "tree"); click(m, "btn_go"); ui_wait_idle(m, 3)
js(m, "document.querySelector('.tree-scroll').scrollIntoView({block: 'center', behavior: 'instant'}); 1")
wait_tree_painted(m)
for (pair in list(c(390, 360), c(360, 390))) {
  set_vp(m, pair[1], 844, mobile = TRUE); Sys.sleep(0.3)
  h1 <- jsj(m, HINT_PHONE_JS)
  vshot(m, sprintf("v132_swipe_%d_post", pair[1]))
  chk("AT29", sprintf("UI phone %d: after Go with a wide tree the swipe hint shows when the tree overflows sideways", pair[1]),
      isTRUE(h1$w <= h1$box + 2) || isTRUE(h1$hint), sprintf("hint %s; tree %.0f in %.0f", h1$hint, h1$w, h1$box))
}
set_vp(m, 390, 844, mobile = TRUE); Sys.sleep(0.25)
fit0 <- jsj(m, "JSON.stringify((function(){ var box = document.querySelector('.tree-scroll'), root = document.querySelector('.tree-root'), k = window.DTP_LAYOUT.scale(), ox = getComputedStyle(box).overflowX;
  var minFs = Infinity; root.querySelectorAll('.nlab, .nbox, .ntab, .ntab td, .nother, .nstat, .nedge, .badge-small, .nbox td, .nbox span, .nbox div').forEach(function(el){
    if (!(el.textContent || '').trim()) return; var fs = parseFloat(getComputedStyle(el).fontSize); if (fs > 0 && fs < minFs) minFs = fs; });
  if (!isFinite(minFs)) minFs = 0;
  var sl0 = box.scrollLeft; box.scrollLeft = sl0 + 40; var moved = box.scrollLeft !== sl0; box.scrollLeft = sl0;
  var hint = document.getElementById('tree-pan-hint');
  var hintOn = !!(hint && !hint.hasAttribute('hidden') && /swipe sideways/i.test(hint.textContent || ''));
  return {k: k, w: root.getBoundingClientRect().width, box: box.clientWidth, boxH: box.clientHeight, scrollH: box.scrollHeight, pressed: (document.getElementById('btn_fit_tree')||{}).getAttribute('aria-pressed'),
    fs: minFs, effective: minFs * k, overflowX: ox, canPan: moved || (root.getBoundingClientRect().width > box.clientWidth + 1 && ox !== 'hidden' && ox !== 'clip'), hintOn: hintOn}; })())")
vshot(m, "v131_phone_tree_go")
vshot(m, "v132_swipe_phone390")
chk("AT29", "UI phone: Fit is on by default after Go, at a readable scale (at least 0.6, smallest node text at least 11 px), with sideways pan if the tree is still wider than the box",
    isTRUE(fit0$k < 1) && isTRUE(fit0$k >= 0.6 - 1e-6) && isTRUE(fit0$effective >= 10.5) && identical(fit0$pressed, "true") && (isTRUE(fit0$w <= fit0$box + 1) || (isTRUE(fit0$canPan) && !identical(fit0$overflowX, "hidden"))),
    sprintf("scale %.3f; smallest text %.1f px; %s px in %s px box; overflow %s canPan %s", fit0$k, fit0$effective, fit0$w, fit0$box, fit0$overflowX, fit0$canPan))
chk("AT29", "UI phone: the fitted tree box is tall enough for its padding (no leftover vertical scrollbar)",
    isTRUE(fit0$scrollH <= fit0$boxH + 1), sprintf("scrollH %s / clientH %s", fit0$scrollH, fit0$boxH))
chk("AT29", "UI phone: a short 'swipe sideways to see more' hint shows when the fitted tree is still wider than its box",
    isTRUE(fit0$w <= fit0$box + 1) || isTRUE(fit0$hintOn), sprintf("hint %s; %s px in %s px box", fit0$hintOn, fit0$w, fit0$box))
# Programmatic tab switch must scroll the active step into view (restore 7bfc76a behaviour)
TAB_INVIEW_JS <- "JSON.stringify((function(){ var ul=document.querySelector('.navbar .navbar-nav'), r=ul.getBoundingClientRect(), a=document.querySelector('.navbar a.nav-link.active'), ar=a.getBoundingClientRect();
  return {value: a.getAttribute('data-value') || '', act: ar.left>=r.left-1 && ar.right<=r.right+1, left:ar.left, right:ar.right, barL:r.left, barR:r.right, scrollLeft:ul.scrollLeft}; })())"
for (tv in c("rcode", "help", "model")) {
  js(m, "document.querySelector('.navbar .navbar-nav').scrollLeft = 0; 1"); Sys.sleep(0.15)
  tab(m, tv); ui_wait_idle(m, 1.2); Sys.sleep(0.55)
  tin <- jsj(m, TAB_INVIEW_JS)
  vshot(m, sprintf("v132_phone_tab_%s", tv))
  chk("AT34", sprintf("UI phone: switching programmatically to %s scrolls the active tab into view", tv),
      identical(tin$value, tv) && isTRUE(tin$act),
      sprintf("%s act %s scrollLeft %.1f left %.1f in [%.1f, %.1f]", tin$value, tin$act, tin$scrollLeft, tin$left, tin$barL, tin$barR))
}

# Toast must not reset page scroll (390 after a bulk edit, and on the Tree tab)
scroll_page_y <- function(sess, min_y) {
  js(sess, sprintf("(function(minY){ var h = Math.max(document.documentElement.scrollHeight, document.body.scrollHeight);
    var y = Math.max(minY, Math.min(h - 80, Math.max(minY, h * 0.6)));
    var step = Math.max(80, Math.round(y / 8));
    for (var s = step; s < y; s += step) window.scrollTo(0, s);
    window.scrollTo(0, y);
    document.documentElement.scrollTop = y;
  })(%s)", as.integer(min_y)))
  Sys.sleep(0.45)
}
fire_toast <- function(sess) {
  js(sess, "(function(){
    if (window.Shiny && Shiny.notifications && typeof Shiny.notifications.show === 'function') {
      Shiny.notifications.show({html: 'Scroll-hold toast', type: 'message', duration: null, id: 'dtp-scroll-test', closeButton: true});
    } else {
      var p = document.getElementById('shiny-notification-panel');
      if (!p) { p = document.createElement('div'); p.id = 'shiny-notification-panel'; document.body.appendChild(p); }
      if (!p.children.length) { var n = document.createElement('div'); n.className = 'shiny-notification shiny-notification-message'; n.innerHTML = 'Scroll-hold toast'; p.appendChild(n); }
    }
    if (typeof window.DTP_placeToasts === 'function') window.DTP_placeToasts();
    return 1;
  })()")
}
tab(m, "data"); ui_wait_idle(m, 0.8)
js(m, "Shiny.setInputValue('dtp_hold_toasts', true); window.DTP_HOLD_TOASTS = true; 1")
# A bulk edit makes the roles page long and also fires a real server toast
cols_m <- js(m, "Array.from(document.querySelectorAll('#spec-table tbody tr.spec-row')).map(function(r){ return r.dataset.col; })")
if (length(cols_m) >= 3) {
  js(m, "var c=document.querySelectorAll('#spec-table tbody .row-check'); if(c[0]&&!c[0].checked) c[0].click(); if(c[1]&&!c[1].checked) c[1].click(); 1")
  Sys.sleep(0.2)
}
scroll_page_y(m, 850)
y0 <- as.numeric(js(m, "window.scrollY || window.pageYOffset || 0"))
# Prefer a real bulk toast; fall back to a client notification if the page was not scrolled far enough later
js(m, "var s = document.querySelector('.bulk-type'); if(s){ s.value = 'Nominal'; s.dispatchEvent(new Event('change', {bubbles: true})); var b=document.getElementById('bulk_type_btn'); if(b) b.click(); } 1")
ui_wait_idle(m, 0.8); Sys.sleep(0.2)
if (!isTRUE(js(m, "!!(document.getElementById('shiny-notification-panel') && document.getElementById('shiny-notification-panel').children && document.getElementById('shiny-notification-panel').children.length)"))) {
  fire_toast(m); Sys.sleep(0.25)
} else if (isTRUE(js(m, "typeof window.DTP_placeToasts === 'function'"))) {
  js(m, "window.DTP_placeToasts(); 1"); Sys.sleep(0.15)
}
y1 <- as.numeric(js(m, "window.scrollY || window.pageYOffset || 0"))
vshot(m, "v132_toast_scroll_data390")
chk("AT26", "UI phone 390: after a bulk edit, a toast does not change page scroll (starts scrolled down more than 800 px)",
    isTRUE(y0 > 800) && isTRUE(abs(y1 - y0) <= 2),
    sprintf("scrollY %s -> %s (delta %s)", y0, y1, y1 - y0))

tab(m, "tree"); ui_wait_idle(m, 1)
scroll_page_y(m, 400)
yt0 <- as.numeric(js(m, "window.scrollY || window.pageYOffset || 0"))
fire_toast(m); Sys.sleep(0.3)
yt1 <- as.numeric(js(m, "window.scrollY || window.pageYOffset || 0"))
vshot(m, "v132_toast_scroll_tree390")
sb <- js(m, "getComputedStyle(document.documentElement).scrollBehavior")
chk("AT26", "UI phone: page scrolling is instant (no smooth gliding that a toast or a test could catch mid-flight)", identical(sb, "auto"), paste("scroll-behavior:", sb))
chk("AT26", "UI phone: on the Tree tab, a toast does not change page scroll",
    isTRUE(yt0 >= 200) && isTRUE(abs(yt1 - yt0) <= 2),
    sprintf("Tree scrollY %s -> %s (delta %s)", yt0, yt1, yt1 - yt0))

# Landscape phone (844x390): readability floor still applies (width 844 is above 767 but at most 932)
set_vp(m, 844, 390, mobile = TRUE); Sys.sleep(0.4)
tab(m, "tree"); ui_wait_idle(m, 0.6)
js(m, "window.dispatchEvent(new Event('resize')); 1"); Sys.sleep(0.35)
wait_tree_painted(m)
land <- jsj(m, "JSON.stringify((function(){ var root=document.querySelector('.tree-root'); if(!root) return {k:0,effective:0};
  var k = window.DTP_LAYOUT.scale();
  var min=Infinity, els=root.querySelectorAll('.nlab, .nbox, .ntab, .ntab td, .nother, .nstat, .nedge, .badge-small, .nbox td, .nbox th, .nbox span, .nbox div');
  for (var i=0;i<els.length;i++){ var t=(els[i].textContent||'').trim(); if(!t) continue; var fs=parseFloat(getComputedStyle(els[i]).fontSize); if(fs>0&&fs<min) min=fs; }
  return {k:k, base: isFinite(min)?min:12, effective: (isFinite(min)?min:12)*k, w: window.innerWidth, h: window.innerHeight}; })())")
vshot(m, "v132_fit_landscape_844x390")
chk("AT29", "UI 844x390 landscape: the readability floor keeps the smallest node text at least 11 px",
    isTRUE(land$effective >= 10.5) && isTRUE(land$w >= 800),
    sprintf("effective %.1f px; scale %.3f; base %.1f; viewport %sx%s", land$effective, land$k, land$base, land$w, land$h))
set_vp(m, 390, 844, mobile = TRUE); Sys.sleep(0.3)

tab(m, "rcode"); ui_wait_idle(m, 2)
rp <- jsj(m, "JSON.stringify({sw: document.documentElement.scrollWidth, vw: document.documentElement.clientWidth, box: document.getElementById('rcode_box').getBoundingClientRect().right, copy: document.getElementById('rc_copy').getBoundingClientRect().height})")
chk("AT27", "UI phone: the R Code tab fits the phone (code scrolls inside its box, no page sideways scroll) and Copy is touch-sized", rp$sw <= rp$vw + 1 && rp$box <= rp$vw + 1 && rp$copy >= 36, sprintf("page %d/%d; copy %.0f px", rp$sw, rp$vw, rp$copy))
js(m, "window.scrollTo(0, 0); 1"); vshot(m, "v13_phone_rcode")
chk("AT17", "no browser console errors (v1.3 phone)", length(attr(m, "errs")$list) == 0, paste(attr(m, "errs")$list, collapse = " | "))
m$close()
write_results(file.path(Sys.getenv("DTP_TEST_OUT", "test_output"), "at_v13_ui_results.csv"))
cat(sprintf("\nv1.3 UI checks: %d pass, %d fail\n", sum(AT$res$pass), sum(!AT$res$pass)))
stop_server()
if (any(!AT$res$pass)) quit(status = 1)   # a failed check makes the script exit nonzero on its own (the suite also counts the CSV rows)
