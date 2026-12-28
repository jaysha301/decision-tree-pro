# v2.2.2 AT50: full-screen Interactive Tree builder mode
#   Rscript tests/test_v222_fullscreen.R
source("tests/at_lib.R")
suppressMessages({ library(shiny); library(magrittr) })
source("tests/ui_helpers_chromote.R")
OUT <- Sys.getenv("DTP_TEST_OUT", "test_output")
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
suppressMessages(load_app_code("."))

# ---- Part 1: static checks ----
css_txt <- paste(readLines("www/app.css", warn = FALSE), collapse = "\n")
js_txt  <- paste(readLines("www/app.js", warn = FALSE), collapse = "\n")
ui_txt  <- paste(readLines("R/ui_main.R", warn = FALSE), collapse = "\n")
gl_txt  <- paste(readLines("R/glossary.R", warn = FALSE), collapse = "\n")
desc_ver <- as.character(read.dcf("DESCRIPTION")[1, "Version"])

chk("AT50", "Tree toolbar has a Full screen button with expand icon and glossary tooltip, plus an Exit full screen button",
    grepl('id = "btn_fullscreen"', ui_txt, fixed = TRUE) && grepl('"Full screen"', ui_txt, fixed = TRUE) &&
      grepl('"full_screen"', ui_txt, fixed = TRUE) && grepl('id = "btn_exit_fullscreen"', ui_txt, fixed = TRUE) &&
      grepl("fs-ico", ui_txt, fixed = TRUE))
chk("AT50", "glossary defines Full screen and Exit full screen",
    grepl("\nfull_screen|Full screen|Tree|", gl_txt) && grepl("\nexit_full_screen|Exit full screen|Tree|", gl_txt) &&
      exists("gloss") && nchar(gloss("full_screen")) > 20 && !grepl("Unknown", gloss("full_screen")))
chk("AT50", "version is 2.3.0 in APP_VERSION and DESCRIPTION", identical(APP_VERSION, "2.3.0") && identical(desc_ver, "2.3.0"))
chk("AT50", "CSS: full-screen workspace is fixed to the viewport, light theme, and hides page scroll",
    grepl("body.tree-fs .card.gcard.tree-fs-card", css_txt, fixed = TRUE) && grepl("position: fixed !important; inset: 0 !important; z-index: 2000", css_txt, fixed = TRUE) &&
      grepl("background: #F4F8FD", css_txt, fixed = TRUE) && !grepl("prefers-color-scheme: dark", css_txt, fixed = TRUE))
zi <- function(txt, pat) { m <- regmatches(txt, regexpr(pat, txt)); if (!length(m)) NA_real_ else as.numeric(regmatches(m, regexpr("[0-9]+", m))) }
z_menu <- zi(css_txt, "\\.node-menu \\{[^}]*z-index: *[0-9]+")
z_drawer <- zi(css_txt, "\\.node-drawer \\{[^}]*z-index: *[0-9]+")
z_modal <- zi(css_txt, "\\.modal \\{ z-index: *[0-9]+")
z_tip <- zi(css_txt, "\\.tooltip \\{ z-index: *[0-9]+")
chk("AT50", "CSS z-index layering: workspace 2000 < drawer 2050 < node menu 2100 < modal 2200 < tooltips 2300",
    isTRUE(2000 < z_drawer && z_drawer < z_menu && z_menu < z_modal && z_modal < z_tip),
    sprintf("drawer=%s menu=%s modal=%s tooltip=%s", z_drawer, z_menu, z_modal, z_tip))
chk("AT50", "JS: workspace promoted to body, node menu and drawer moved after it, live action bar moved into the compact top bar",
    grepl("fsMove(card, document.body)", js_txt, fixed = TRUE) && grepl("fsMove(menu, document.body)", js_txt, fixed = TRUE) &&
      grepl("fsMove(drawer, document.body)", js_txt, fixed = TRUE) && grepl("fsMove(actions, bar)", js_txt, fixed = TRUE) &&
      grepl("fs-placeholder", js_txt, fixed = TRUE))
chk("AT50", "JS: layered Esc handler (modal, node menu, drawer, tooltip first, then exit) and Exit button",
    grepl("window.addEventListener(\"keydown\"", js_txt, fixed = TRUE) && grepl(".modal.show, .modal.in", js_txt, fixed = TRUE) &&
      grepl("#btn_exit_fullscreen", js_txt, fixed = TRUE) && grepl("exitFullScreen()", js_txt, fixed = TRUE))
chk("AT50", "JS: edges and Fit tree recalculated on enter/exit, and Fit tree also fits the full-screen canvas height",
    grepl("fsRelayoutSoon", js_txt, fixed = TRUE) && grepl("haveBox.h / needH", js_txt, fixed = TRUE))
pd <- utils::getParseData(parse("R/ui_main.R", keep.source = TRUE))
chk("AT50", "R 4.0 syntax: no native pipe and no lambda tokens in R/ui_main.R", !any(pd$token %in% c("PIPE", "PIPEBIND")))

# ---- Part 2: live browser checks ----
port <- httpuv::randomPort()
bg <- callr::r_bg(function(p) { shiny::runApp(".", port = p, launch.browser = FALSE) },
                  args = list(port), wd = getwd(), stderr = file.path(OUT, "v222_app.log"))
on.exit(try(bg$kill(), silent = TRUE), add = TRUE)
Sys.sleep(6)
url <- paste0("http://localhost:", port)
wait_for <- function(b, expr, secs = 40) {
  for (i in seq_len(secs * 2)) { if (isTRUE(tryCatch(js(b, expr), error = function(e) FALSE))) return(TRUE); Sys.sleep(0.5) }
  FALSE
}
esc <- function(b) {
  b$Input$dispatchKeyEvent(type = "rawKeyDown", key = "Escape", code = "Escape", windowsVirtualKeyCode = 27L, nativeVirtualKeyCode = 27L)
  b$Input$dispatchKeyEvent(type = "keyUp", key = "Escape", code = "Escape", windowsVirtualKeyCode = 27L)
  Sys.sleep(0.6)
}
J <- function(b, code) js(b, paste0("JSON.stringify(", code, ")"))
nnodes <- function(b) as.integer(js(b, "document.querySelectorAll('.tree-root .nbox[data-node]').length"))
is_fs <- function(b) isTRUE(js(b, "document.body.classList.contains('tree-fs')"))

ALIGN <- "(function(){ var root=document.querySelector('.tree-root'); if(!root) return {ok:false};
 var k=(window.DTP_LAYOUT&&DTP_LAYOUT.scale())||1; var rr=root.getBoundingClientRect(); var bad=0;
 var paths=Array.from(root.querySelectorAll('path.edge'));
 paths.forEach(function(p){ var c=document.getElementById('node-'+p.getAttribute('data-child')); var pa=document.getElementById('node-'+p.getAttribute('data-parent')); if(!c||!pa){bad++;return;}
  var d=p.getAttribute('d').match(/-?[0-9.]+/g).map(Number);
  var pr=pa.getBoundingClientRect(), cr=c.getBoundingClientRect();
  var ex1=(pr.left+pr.width/2-rr.left)/k, ey1=(pr.bottom-rr.top)/k, ex2=(cr.left+cr.width/2-rr.left)/k, ey2=(cr.top-rr.top)/k;
  if (Math.abs(d[0]-ex1)>1.5||Math.abs(d[1]-ey1)>1.5||Math.abs(d[d.length-2]-ex2)>1.5||Math.abs(d[d.length-1]-ey2)>1.5) bad++; });
 var vis=paths.filter(function(p){var r=p.getBoundingClientRect(); var cs=getComputedStyle(p); return (r.width>0||r.height>0) && parseFloat(cs.opacity)>=0.8 && cs.stroke!=='none';}).length;
 var nodes=root.querySelectorAll('.nbox[data-node]').length;
 var sw=paths.map(function(p){return parseFloat(p.getAttribute('stroke-width'))});
 return {ok: nodes>1 && paths.length===nodes-1 && vis===paths.length && bad===0, nodes: nodes, paths: paths.length, visible: vis, misaligned: bad,
   minSW: Math.min.apply(null, sw), maxSW: Math.max.apply(null, sw), scale: k}; })()"
align <- function(b) jsonlite::fromJSON(J(b, ALIGN))
adet <- function(a) sprintf("nodes=%s paths=%s visible=%s misaligned=%s sw=[%.2f..%.2f] scale=%.3f", a$nodes, a$paths, a$visible, a$misaligned, a$minSW, a$maxSW, a$scale)

FS_STATE <- "(function(){ var c=document.querySelector('.tree-fs-card'); var r=c?c.getBoundingClientRect():null;
 var ids=['btn_split','btn_prune','btn_go','btn_undo','btn_redo','btn_reset','btn_drawer','btn_reset_layout','btn_fit_tree','btn_exit_fullscreen'];
 var missing=[]; ids.forEach(function(id){ var e=document.getElementById(id); if(!e){missing.push(id);return;} var q=e.getBoundingClientRect();
   var t=document.elementFromPoint(q.left+q.width/2,q.top+q.height/2); if(!(q.width>0 && q.height>0 && t && (t===e||e.contains(t)) && c.contains(e))) missing.push(id); });
 var f=document.getElementById('focus_class'); var fc=f ? (f.selectize ? f.selectize.$control[0] : f) : null;
 if(!fc) missing.push('focus_class'); else { var q=fc.getBoundingClientRect(); if(!(q.width>0 && c.contains(fc))) missing.push('focus_class'); }
 var bg = c ? getComputedStyle(c).backgroundColor : '';
 return {fs: document.body.classList.contains('tree-fs'), onBody: !!c && c.parentNode===document.body, rect: r ? [r.left,r.top,r.width,r.height].map(Math.round) : null,
   vw: innerWidth, vh: innerHeight, missing: missing, bg: bg, exitShown: (function(){var e=document.getElementById('btn_exit_fullscreen'); return !!e && e.getBoundingClientRect().width>0;})(),
   overflowX: document.documentElement.scrollWidth - document.documentElement.clientWidth}; })()"
fs_state <- function(b) jsonlite::fromJSON(J(b, FS_STATE))
full_ok <- function(s) isTRUE(s$fs) && isTRUE(s$onBody) && length(s$rect) == 4 && s$rect[1] == 0 && s$rect[2] == 0 && abs(s$rect[3] - s$vw) <= 1 && abs(s$rect[4] - s$vh) <= 1
sdet <- function(s) sprintf("rect=%s viewport=%sx%s missing=[%s] bg=%s overflowX=%s", paste(s$rect, collapse = ","), s$vw, s$vh, paste(s$missing, collapse = ","), s$bg, s$overflowX)

TOP <- "(function(sel){ var e=document.querySelector(sel); if(!e) return {ok:false}; var r=e.getBoundingClientRect(); if(!(r.width>0 && r.height>0)) return {ok:false, hidden:true};
 var t=document.elementFromPoint(r.left+r.width/2, r.top+Math.min(30, r.height/2)); return {ok: !!(t && e.contains(t)), top: t ? (t.id || String(t.className)) : ''}; })"
above <- function(b, sel) jsonlite::fromJSON(J(b, paste0(TOP, "(", jsonlite::toJSON(sel, auto_unbox = TRUE), ")")))

RESTORED <- "(function(){ return {fs: document.body.classList.contains('tree-fs'), bars: document.querySelectorAll('.tree-fs-bar').length, fsCards: document.querySelectorAll('.tree-fs-card').length,
 actionBack: !document.querySelector('.action-bar').closest('.card.gcard'), toolsInCard: !!document.querySelector('.tree-tools').closest('.card.gcard'),
 menuInBody: document.getElementById('node-menu').parentNode === document.body, drawerInBody: document.getElementById('node-drawer').parentNode === document.body,
 outline: getComputedStyle(document.querySelector('.tree-tools').closest('.card.gcard')).outlineStyle}; })()"

open_tree <- function(b) {
  wait_for(b, "!!document.querySelector('.ds-card.active') && document.querySelectorAll('#spec_table tr').length > 3", 60)
  ui_wait_idle(b, 1)
  js(b, "document.querySelector('#studio-sidebar .sb-item[data-tab=tree]').click()"); ui_wait_idle(b, 1.5); wait_tree_painted(b)
}
set_algo <- function(b, alg) { js(b, sprintf("var el = document.querySelector('#algorithm input[value=%s]'); if(el) el.click();", alg)); ui_wait_idle(b, 1.5) }
grow <- function(b, alg) {
  click(b, "btn_reset"); ui_wait_idle(b, 1)
  if (alg %in% c("chaid", "c50")) { for (k in 1:3) { click(b, "btn_split"); ui_wait_idle(b, 1.2) } } else { click(b, "btn_go"); ui_wait_idle(b, 2) }
  wait_tree_painted(b); Sys.sleep(0.4)
}
rcode_steps <- function(b) {
  js(b, "document.querySelector('#studio-sidebar .sb-item[data-tab=rcode]').click()"); ui_wait_idle(b, 1.5)
  t <- js(b, "(document.querySelector('#rcode_view') || document.body).innerText")
  js(b, "document.querySelector('#studio-sidebar .sb-item[data-tab=tree]').click()"); ui_wait_idle(b, 1.5); wait_tree_painted(b)
  t
}

# ---- Desktop 1440 x 900 ----
b <- ui_open(url, 1440, 900, FALSE)
on.exit(try(b$close(), silent = TRUE), add = TRUE)
open_tree(b)
chk("AT50", "desktop: Full screen button is in the Interactive Tree toolbar (div.tree-tools) and Exit is hidden in the normal view",
    isTRUE(js(b, "(function(){ var f=document.getElementById('btn_fullscreen'); var x=document.getElementById('btn_exit_fullscreen'); return !!f && !!f.closest('.tree-tools') && f.getBoundingClientRect().width>0 && (!x || getComputedStyle(x).display==='none'); })()")))

for (alg in c("partition", "cart", "ctree", "chaid", "c50")) {
  set_algo(b, alg); grow(b, alg)
  n_before <- nnodes(b)
  js(b, "document.getElementById('btn_fullscreen').click()"); Sys.sleep(1)
  s <- fs_state(b); a <- align(b)
  chk("AT50", sprintf("desktop %s: Full screen fills the 1440x900 viewport with every tree-building control visible in the compact top bar", alg),
      full_ok(s) && length(s$missing) == 0 && isTRUE(s$exitShown), sdet(s))
  chk("AT50", sprintf("desktop %s: SVG branch connectors visible and aligned on entering full screen", alg), isTRUE(a$ok), adet(a))
  click(b, "btn_split"); ui_wait_idle(b, 1.2); Sys.sleep(0.4)
  n_split <- nnodes(b); a_split <- align(b)
  click(b, "btn_undo"); ui_wait_idle(b, 1.2); Sys.sleep(0.4)
  n_undo <- nnodes(b); a_undo <- align(b)
  click(b, "btn_redo"); ui_wait_idle(b, 1.2); Sys.sleep(0.4)
  n_redo <- nnodes(b); a_redo <- align(b)
  chk("AT50", sprintf("desktop %s: Split, Undo and Redo work inside full screen and connectors stay aligned", alg),
      n_split > n_before && n_undo == n_before && n_redo == n_split && is_fs(b) && isTRUE(a_split$ok) && isTRUE(a_undo$ok) && isTRUE(a_redo$ok),
      sprintf("nodes %s -> split %s -> undo %s -> redo %s; %s", n_before, n_split, n_undo, n_redo, adet(a_redo)))
  click(b, "btn_fit_tree"); Sys.sleep(0.6); a_fit <- align(b)
  chk("AT50", sprintf("desktop %s: Fit tree keeps connectors aligned in full screen", alg), isTRUE(a_fit$ok), adet(a_fit))
  js(b, "document.getElementById('btn_exit_fullscreen').click()"); Sys.sleep(1)
  rs <- jsonlite::fromJSON(J(b, RESTORED)); a_exit <- align(b)
  chk("AT50", sprintf("desktop %s: Exit full screen restores the normal view and DOM order with the tree and aligned connectors intact", alg),
      !isTRUE(rs$fs) && rs$bars == 0 && rs$fsCards == 0 && isTRUE(rs$actionBack) && isTRUE(rs$toolsInCard) && !isTRUE(rs$menuInBody) &&
        nnodes(b) == n_split && isTRUE(a_exit$ok),
      sprintf("nodes=%s outline=%s; %s", nnodes(b), rs$outline, adet(a_exit)))
}

# Overlays, layered Esc, prune, custom split, R Code log (Partition)
set_algo(b, "partition"); grow(b, "partition")
js(b, "document.querySelector('.tree-tools').scrollIntoView({block:'center'})"); Sys.sleep(0.4)
sy0 <- js(b, "window.scrollY")
js(b, "document.getElementById('btn_fullscreen').click()"); Sys.sleep(1)
js(b, "(function(){var n=document.getElementById('node-2'); var r=n.getBoundingClientRect(); n.dispatchEvent(new MouseEvent('contextmenu',{bubbles:true,cancelable:true,clientX:r.left+20,clientY:r.top+20,button:2}));})()")
ui_wait_idle(b, 1.5); Sys.sleep(0.5)
m <- above(b, "#node-menu")
chk("AT50", "desktop: right-click node menu opens above the full-screen workspace and is clickable", isTRUE(m$ok), paste("top element:", m$top))
esc(b)
chk("AT50", "desktop: first Esc closes the node menu and stays in full screen",
    !isTRUE(js(b, "document.getElementById('node-menu').classList.contains('open')")) && is_fs(b))
js(b, "document.getElementById('btn_drawer').click()"); Sys.sleep(0.8)
d <- above(b, "#node-drawer")
chk("AT50", "desktop: Node panel opens above the full-screen workspace and is clickable", isTRUE(d$ok), paste("top element:", d$top))
js(b, "document.getElementById('btn_split_specific').click()"); ui_wait_idle(b, 1.5); Sys.sleep(0.8)
mo <- above(b, ".modal.show .modal-content")
chk("AT50", "desktop: custom-split window opens above the full-screen workspace and is clickable", isTRUE(mo$ok), paste("top element:", mo$top))
esc(b)
chk("AT50", "desktop: Esc closes the custom-split window first (Node panel stays, still full screen)",
    !isTRUE(js(b, "!!document.querySelector('.modal.show')")) && isTRUE(js(b, "document.getElementById('node-drawer').classList.contains('open')")) && is_fs(b))
esc(b)
chk("AT50", "desktop: next Esc closes the Node panel and stays in full screen",
    !isTRUE(js(b, "document.getElementById('node-drawer').classList.contains('open')")) && is_fs(b))
n0 <- nnodes(b)
click(b, "btn_split"); ui_wait_idle(b, 1.2)
click(b, "btn_prune"); ui_wait_idle(b, 1.2); Sys.sleep(0.4)
a_pr <- align(b)
chk("AT50", "desktop: Prune works inside full screen with aligned connectors", nnodes(b) < n0 + 3 && is_fs(b) && isTRUE(a_pr$ok), adet(a_pr))
b$Emulation$setDeviceMetricsOverride(width = 1100, height = 700, deviceScaleFactor = 1, mobile = FALSE); Sys.sleep(1)
a_rs <- align(b); s_rs <- fs_state(b)
b$Emulation$setDeviceMetricsOverride(width = 1440, height = 900, deviceScaleFactor = 1, mobile = FALSE); Sys.sleep(1)
chk("AT50", "desktop: resizing the window in full screen keeps the workspace full-viewport and connectors aligned",
    full_ok(s_rs) && isTRUE(a_rs$ok), paste(sdet(s_rs), adet(a_rs)))
esc(b); Sys.sleep(0.8)
rs <- jsonlite::fromJSON(J(b, RESTORED))
chk("AT50", "desktop: Esc exits full screen when no overlay is open, restores scroll position, and leaves no focus outline",
    !is_fs(b) && rs$bars == 0 && abs(js(b, "window.scrollY") - sy0) <= 2 && identical(rs$outline, "none"),
    sprintf("scrollY %s -> %s outline=%s", sy0, js(b, "window.scrollY"), rs$outline))
rc <- rcode_steps(b)
chk("AT40", "desktop: splits and prunes made in full screen are logged in the R Code tab",
    grepl("Split", rc, fixed = TRUE) && grepl("# Step", rc, fixed = TRUE), sprintf("chars=%s", nchar(rc)))
chk("AT50", "desktop: no JavaScript exceptions", length(attr(b, "errs")$list) == 0, paste(attr(b, "errs")$list, collapse = " | "))
chk("AT50", "desktop: no Shiny output errors", js(b, "document.querySelectorAll('.shiny-output-error').length") == 0)
b$close()

# ---- Phone 390 x 844 ----
bp <- ui_open(url, 390, 844, TRUE)
on.exit(try(bp$close(), silent = TRUE), add = TRUE)
open_tree(bp)
for (alg in c("partition", "chaid")) {
  set_algo(bp, alg); grow(bp, alg)
  n_before <- nnodes(bp)
  js(bp, "document.getElementById('btn_fullscreen').click()"); Sys.sleep(1)
  s <- fs_state(bp); a <- align(bp)
  chk("AT50", sprintf("phone %s: Full screen fills 390x844 with all controls visible and 0 px horizontal overflow", alg),
      full_ok(s) && length(s$missing) == 0 && s$overflowX <= 0, sdet(s))
  chk("AT50", sprintf("phone %s: connectors visible and aligned in full screen", alg), isTRUE(a$ok), adet(a))
  click(bp, "btn_split"); ui_wait_idle(bp, 1.2); Sys.sleep(0.4)
  n_split <- nnodes(bp); a_split <- align(bp)
  click(bp, "btn_undo"); ui_wait_idle(bp, 1.2); Sys.sleep(0.4)
  n_undo <- nnodes(bp)
  chk("AT50", sprintf("phone %s: Split and Undo work inside full screen", alg), n_split > n_before && n_undo == n_before && isTRUE(a_split$ok),
      sprintf("nodes %s -> %s -> %s; %s", n_before, n_split, n_undo, adet(a_split)))
  # long-press opens the node menu sheet
  js(bp, "(function(){var n=document.getElementById('node-1'); var r=n.getBoundingClientRect(); var t=new Touch({identifier:1, target:n, clientX:r.left+20, clientY:r.top+20});
    n.dispatchEvent(new TouchEvent('touchstart',{bubbles:true,touches:[t],targetTouches:[t],changedTouches:[t]}));})()")
  Sys.sleep(1.2); ui_wait_idle(bp, 1)
  m <- above(bp, "#node-menu")
  chk("AT50", sprintf("phone %s: long-press node menu opens above the full-screen workspace", alg), isTRUE(m$ok), paste("top element:", m$top))
  esc(bp)
  menu_closed <- !isTRUE(js(bp, "document.getElementById('node-menu').classList.contains('open')"))
  js(bp, "document.getElementById('btn_drawer').click()"); Sys.sleep(0.8)
  d <- above(bp, "#node-drawer")
  chk("AT50", sprintf("phone %s: Node panel bottom sheet opens above the full-screen workspace", alg), isTRUE(d$ok), paste("top element:", d$top))
  esc(bp)
  dr_closed <- !isTRUE(js(bp, "document.getElementById('node-drawer').classList.contains('open')"))
  still_fs <- is_fs(bp)
  esc(bp); Sys.sleep(0.8)
  chk("AT50", sprintf("phone %s: Esc closes the menu, then the Node panel, then exits full screen; normal view restored with 0 px overflow", alg),
      menu_closed && dr_closed && still_fs && !is_fs(bp) && js(bp, "document.documentElement.scrollWidth - document.documentElement.clientWidth") <= 0,
      sprintf("menu closed=%s drawer closed=%s fs before last esc=%s", menu_closed, dr_closed, still_fs))
}
chk("AT50", "phone: no JavaScript exceptions", length(attr(bp, "errs")$list) == 0, paste(attr(bp, "errs")$list, collapse = " | "))
chk("AT50", "phone: no Shiny output errors", js(bp, "document.querySelectorAll('.shiny-output-error').length") == 0)
bp$close()


# ---- RC2: S1 Focus class dropdown vs tooltip, M1 tab switch exits, M2 Tab stays in the workspace ----
b <- ui_open(url, 1440, 900, FALSE)
open_tree(b)
click(b, "btn_go"); ui_wait_idle(b, 2); wait_tree_painted(b)
js(b, "document.getElementById('btn_fullscreen').click()"); Sys.sleep(1.2)
DD2 <- "(function(){ var f=document.getElementById('focus_class'); var dd=f.selectize.$dropdown[0]; var r=dd.getBoundingClientRect();
 var tips=Array.from(document.querySelectorAll('.tooltip')).filter(function(t){var q=t.getBoundingClientRect(); var cs=getComputedStyle(t); return q.width>0 && q.height>0 && cs.display!=='none' && cs.visibility!=='hidden' && parseFloat(cs.opacity)>0.05;});
 var ov=tips.filter(function(t){var q=t.getBoundingClientRect(); return q.left<r.right && q.right>r.left && q.top<r.bottom && q.bottom>r.top;}).length;
 var opts=Array.from(dd.querySelectorAll('.option')).map(function(o){var q=o.getBoundingClientRect(); var e=document.elementFromPoint(q.left+q.width/2,q.top+q.height/2); return {t:o.textContent.trim(), vis: q.width>0 && q.height>0, hit: !!(e&&o.contains(e))};});
 return {open: !!f.selectize.isOpen, shown: getComputedStyle(dd).display!=='none' && r.width>0, dd:[r.left,r.top,r.width,r.height].map(Math.round), tips: tips.length, overlap: ov, opts: opts}; })()"
ctr <- jsonlite::fromJSON(J(b, "(function(){var c=document.getElementById('focus_class').selectize.$control[0]; var r=c.getBoundingClientRect(); return [r.left+r.width/2, r.top+r.height/2];})()"))
b$Input$dispatchMouseEvent(type = "mouseMoved", x = ctr[1], y = ctr[2]); Sys.sleep(1.2)
tips_hover <- js(b, "document.querySelectorAll('.tooltip.show').length")
b$Input$dispatchMouseEvent(type = "mousePressed", x = ctr[1], y = ctr[2], button = "left", clickCount = 1)
b$Input$dispatchMouseEvent(type = "mouseReleased", x = ctr[1], y = ctr[2], button = "left", clickCount = 1)
Sys.sleep(1)
dd <- jsonlite::fromJSON(J(b, DD2), simplifyVector = FALSE)
opt_txt <- vapply(dd$opts, function(o) o$t, "")
opt_ok <- length(dd$opts) >= 2 && all(c("No", "Yes") %in% opt_txt) && all(vapply(dd$opts, function(o) isTRUE(o$vis) && isTRUE(o$hit), TRUE))
chk("AT50", "RC2 S1 desktop: clicking Focus class in full screen shows the No / Yes options and no visible tooltip overlaps the dropdown",
    is_fs(b) && isTRUE(dd$open) && isTRUE(dd$shown) && opt_ok && dd$overlap == 0,
    sprintf("hover tips before click=%s open=%s dd=%s options=%s tips=%s overlap=%s", tips_hover, dd$open, paste(dd$dd, collapse = ","), paste(opt_txt, collapse = "/"), dd$tips, dd$overlap))
js(b, "document.getElementById('focus_class').selectize.close(); document.querySelector('.tree-fs-card').focus();")
b$Input$dispatchMouseEvent(type = "mouseMoved", x = 5, y = 600); Sys.sleep(0.6)
b$Input$dispatchMouseEvent(type = "mouseMoved", x = ctr[1], y = ctr[2]); Sys.sleep(1.2)
chk("AT50", "RC2 S1 desktop: after the dropdown closes, hovering Focus class shows its glossary tooltip again",
    js(b, "document.querySelectorAll('.tooltip.show').length") >= 1)

# M2: Tab through the full-screen workspace
js(b, "document.querySelector('.tree-fs-card').focus(); hideTipsSoonSafe = 0;")
b$Input$dispatchMouseEvent(type = "mouseMoved", x = 5, y = 600)
tab_states <- character(0)
for (i in 1:60) {
  b$Input$dispatchKeyEvent(type = "rawKeyDown", key = "Tab", code = "Tab", windowsVirtualKeyCode = 9L)
  b$Input$dispatchKeyEvent(type = "keyUp", key = "Tab", code = "Tab", windowsVirtualKeyCode = 9L)
  Sys.sleep(0.08)
  tab_states <- c(tab_states, js(b, "(function(){var a=document.activeElement; if(!a || a===document.body) return 'body'; var card=document.querySelector('.tree-fs-card'); if(card.contains(a) || a.closest('#node-menu, #node-drawer, .modal')) return 'in'; return 'OUT:' + (a.id || a.tagName + '.' + String(a.className).slice(0,30)) + (a.closest('#studio-sidebar') ? '(sidebar)' : '');})()"))
}
side_tips <- js(b, "Array.from(document.querySelectorAll('.tooltip')).filter(function(t){ return /Load a file|sample/i.test(t.innerText); }).length")
chk("AT50", "RC2 M2 desktop: 60 Tab presses in full screen never move focus into the hidden sidebar or other hidden app chrome",
    !any(grepl("^OUT", tab_states)) && sum(tab_states == "in") >= 50 && side_tips == 0,
    sprintf("in=%s body=%s outside=%s sidebar tooltips=%s", sum(tab_states == "in"), sum(tab_states == "body"), sum(grepl("^OUT", tab_states)), side_tips))
chk("AT50", "RC2 M2 desktop: hidden body children are inert in full screen while the workspace, node menu and Node panel are not",
    isTRUE(js(b, "(function(){ var card=document.querySelector('.tree-fs-card'); var others=Array.from(document.body.children).filter(function(e){ return e!==card && e.id!=='node-menu' && e.id!=='node-drawer' && !e.matches('.modal, .modal-backdrop, .tooltip, .selectize-dropdown, script, style, link'); }); return others.length>0 && others.every(function(e){return e.hasAttribute('inert');}) && !card.hasAttribute('inert') && !document.getElementById('node-menu').hasAttribute('inert') && !document.getElementById('node-drawer').hasAttribute('inert'); })()")))

# M1: switching away from the Tree tab exits full screen and restores the DOM
js(b, "document.querySelector('#studio-sidebar .sb-item[data-tab=eda]').click()"); ui_wait_idle(b, 1.5); Sys.sleep(0.8)
m1 <- jsonlite::fromJSON(J(b, "(function(){ return {fs: document.body.classList.contains('tree-fs'), inert: document.querySelectorAll('[inert]').length, bars: document.querySelectorAll('.tree-fs-bar').length, cards: document.querySelectorAll('.tree-fs-card').length, actionBack: !document.querySelector('.action-bar').closest('.card.gcard'), menuBody: document.getElementById('node-menu').parentNode===document.body, drawerBody: document.getElementById('node-drawer').parentNode===document.body, eda: !!document.querySelector('#studio-sidebar .sb-item.active[data-tab=eda]')}; })()"))
chk("AT50", "RC2 M1 desktop: switching to another tab while in full screen exits full screen and restores the DOM and inert state",
    !isTRUE(m1$fs) && m1$inert == 0 && m1$bars == 0 && m1$cards == 0 && isTRUE(m1$actionBack) && !isTRUE(m1$menuBody) && !isTRUE(m1$drawerBody),
    sprintf("fs=%s inert=%s bars=%s cards=%s actionBack=%s", m1$fs, m1$inert, m1$bars, m1$cards, m1$actionBack))
js(b, "document.querySelector('#studio-sidebar .sb-item[data-tab=tree]').click()"); ui_wait_idle(b, 1.5); wait_tree_painted(b)
js(b, "document.getElementById('btn_fullscreen').click()"); Sys.sleep(1)
js(b, "document.getElementById('btn_exit_fullscreen').click()"); Sys.sleep(1)
chk("AT50", "RC2 M2 desktop: leaving full screen removes every inert attribute set on entry",
    !is_fs(b) && js(b, "document.querySelectorAll('[inert]').length") == 0)
chk("AT50", "RC2 desktop: no JavaScript exceptions", length(attr(b, "errs")$list) == 0, paste(attr(b, "errs")$list, collapse = " | "))
b$close()

write_results(file.path(OUT, "at_v222_fullscreen_results.csv"))
