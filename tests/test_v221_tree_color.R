# v2.2.1 AT47 (Interactive Tree branch connector lines) & AT48 (Stop greying out smaller samples app-wide)
#   Rscript tests/test_v221_tree_color.R
source("tests/at_lib.R")
suppressMessages({ library(shiny); library(magrittr) })
source("tests/ui_helpers_chromote.R")
OUT <- Sys.getenv("DTP_TEST_OUT", "test_output")
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
suppressMessages(load_app_code("."))

# ---- Part 1: Static / code-level checks (AT47 & AT48) ----
css_txt <- paste(readLines("www/app.css"), collapse = "\n")
js_txt  <- paste(readLines("www/app.js"), collapse = "\n")
chk("AT47", "app.js drawEdges uses parentNodeId / data-parent (not hardcoded / 2) and createElementNS",
    grepl("parentNodeId", js_txt, fixed = TRUE) && grepl('createElementNS(NS, "path")', js_txt, fixed = TRUE))
chk("AT48", "app.css does not mute .nbox.small focus rows or .cf-row-small rows",
    grepl(".nbox.small tr.focus-row td { color: #1F3A5F; background: #E3EAF3;", css_txt, fixed = TRUE) &&
    grepl(".cf-row-small td { color: var(--ink);", css_txt, fixed = TRUE))

# ---- Part 2: Live browser checks (Desktop 1440x900 + Phone 390x844) ----
port <- httpuv::randomPort()
bg <- callr::r_bg(function(p) { shiny::runApp(".", port = p, launch.browser = FALSE) },
                  args = list(port), wd = getwd(), stderr = file.path(OUT, "v221_app.log"))
on.exit(try(bg$kill(), silent = TRUE), add = TRUE)
Sys.sleep(6)
url <- paste0("http://localhost:", port)

wait_for <- function(b, expr, secs = 40) {
  for (i in seq_len(secs * 2)) {
    if (isTRUE(tryCatch(js(b, expr), error = function(e) FALSE))) return(TRUE)
    Sys.sleep(0.5)
  }
  FALSE
}
jj <- function(b, code) jsonlite::fromJSON(js(b, paste0("JSON.stringify(", code, ")")))

EDGE_CHECK_JS <- "(function(){
  var root = document.querySelector('.tree-root');
  if (!root) return { ok: false, reason: 'no root' };
  var svg = root.querySelector('svg.tree-edges');
  if (!svg) return { ok: false, reason: 'no svg' };
  var nodes = Array.from(root.querySelectorAll('.nbox[data-node]'));
  var paths = Array.from(svg.querySelectorAll('path.edge'));
  var info = paths.map(function(p){
    var r = p.getBoundingClientRect();
    var cs = getComputedStyle(p);
    return {
      child: p.getAttribute('data-child'),
      parent: p.getAttribute('data-parent'),
      n: Number(p.getAttribute('data-n')) || 0,
      sw: parseFloat(p.getAttribute('stroke-width')) || 0,
      w: r.width, h: r.height,
      stroke: cs.stroke, opacity: parseFloat(cs.opacity) || 0,
      d: p.getAttribute('d') || ''
    };
  });
  var nonZero = info.filter(function(x){ return (x.w > 0 || x.h > 0) && x.d.length > 5 && x.opacity >= 0.8 && x.stroke !== 'none'; }).length;
  var ns = info.map(function(x){ return x.n; });
  var sws = info.map(function(x){ return x.sw; });
  var mono = true;
  for (var i = 0; i < info.length; i++) {
    for (var j = 0; j < info.length; j++) {
      if (info[i].n > info[j].n && info[i].sw < info[j].sw) mono = false;
    }
  }
  return {
    ok: nodes.length > 1 && paths.length === nodes.length - 1 && nonZero === paths.length,
    nodes: nodes.length, paths: paths.length, nonZero: nonZero,
    minN: Math.min.apply(null, ns), maxN: Math.max.apply(null, ns),
    minSW: Math.min.apply(null, sws), maxSW: Math.max.apply(null, sws),
    mono: mono, stroke: info[0] ? info[0].stroke : ''
  };
})()"

# ---- Desktop (1440 x 900) ----
b <- ui_open(url, 1440, 900, FALSE)
on.exit(try(b$close(), silent = TRUE), add = TRUE)
wait_for(b, "!!document.querySelector('.ds-card.active') && document.querySelectorAll('#spec_table tr').length > 3", 60)
ui_wait_idle(b, 1)

# Navigate to Tree tab
js(b, "document.querySelector('#studio-sidebar .sb-item[data-tab=tree]').click()")
ui_wait_idle(b, 1.5); wait_tree_painted(b)

# Test all 5 tree algorithms
for (alg in c("partition", "cart", "ctree", "chaid", "c50")) {
  js(b, sprintf("var el = document.querySelector('#algorithm input[value=%s]'); if(el) el.click();", alg))
  ui_wait_idle(b, 1.5)
  if (alg %in% c("chaid", "c50")) {
    click(b, "btn_split"); ui_wait_idle(b, 1.5)
    click(b, "btn_split"); ui_wait_idle(b, 1.5)
  } else {
    click(b, "btn_go"); ui_wait_idle(b, 2)
  }
  wait_tree_painted(b); Sys.sleep(0.4)
  ec <- jj(b, EDGE_CHECK_JS)
  chk("AT47", sprintf("desktop %s: every parent->child branch renders visible SVG path with non-zero bbox and strictly thicker stroke for larger n", alg),
      isTRUE(ec$ok) && isTRUE(ec$mono) && (ec$maxN == ec$minN || ec$maxSW > ec$minSW),
      sprintf("nodes=%s paths=%s nonZero=%s sw=[%.2f..%.2f] n=[%s..%s] stroke=%s", ec$nodes, ec$paths, ec$nonZero, ec$minSW, ec$maxSW, ec$minN, ec$maxN, ec$stroke))
}

# Switch back to Partition and test Fit tree toggle, Reset layout, and small-sample nodes & leaf bars
js(b, "var el = document.querySelector('#algorithm input[value=partition]'); if(el) el.click();")
ui_wait_idle(b, 1.5); wait_tree_painted(b)
click(b, "btn_fit_tree"); Sys.sleep(0.4)
ec_fit <- jj(b, EDGE_CHECK_JS)
click(b, "btn_reset_layout"); Sys.sleep(0.4)
ec_rst <- jj(b, EDGE_CHECK_JS)
chk("AT47", "desktop: connectors remain visible and intact after Fit tree toggle and Reset layout",
    isTRUE(ec_fit$ok) && isTRUE(ec_rst$ok), sprintf("fit=%s/%s rst=%s/%s", ec_fit$nonZero, ec_fit$paths, ec_rst$nonZero, ec_rst$paths))

# Grow extra splits so we have n < 30 leaves and nodes
for (k in 1:6) { click(b, "btn_split"); ui_wait_idle(b, 1) }
wait_tree_painted(b); Sys.sleep(0.5)

# AT48: small-sample tree nodes & leaf mosaic bars render in full normal color
sm_node <- jj(b, "(function(){
  var sm = Array.from(document.querySelectorAll('.tree-root .nbox.small'));
  if (!sm.length) return { count: 0 };
  var cs0 = getComputedStyle(sm[0]);
  var td = sm[0].querySelector('tr.focus-row td.fc-rate');
  var tcs = td ? getComputedStyle(td) : null;
  var hasN = sm.every(function(n){ return /n\\s*=\\s*[0-9,]+/.test(n.innerText); });
  return { count: sm.length, borderStyle: cs0.borderTopStyle, opacity: parseFloat(cs0.opacity), focusColor: tcs ? tcs.color : '', focusBg: tcs ? tcs.backgroundColor : '', hasN: hasN };
})()")
chk("AT48", "desktop Tree: small-sample nodes (n<30) render with solid border, opacity 1, full-color focus row (navy on light blue), and exact n",
    sm_node$count >= 1 && identical(sm_node$borderStyle, "solid") && sm_node$opacity == 1 &&
    identical(sm_node$focusColor, "rgb(31, 58, 95)") && identical(sm_node$focusBg, "rgb(227, 234, 243)") && isTRUE(sm_node$hasN),
    sprintf("count=%s border=%s op=%s col=%s bg=%s", sm_node$count, sm_node$borderStyle, sm_node$opacity, sm_node$focusColor, sm_node$focusBg))

leaf_col <- jj(b, "(function(){
  var el = document.getElementById('leaf_plot');
  var gd = el && (el.classList.contains('js-plotly-plot') ? el : el.querySelector('.js-plotly-plot'));
  if (!gd || !gd.data || !gd.data.length) return { ok: false };
  var t0 = gd.data[0];
  var cols = Array.isArray(t0.marker.color) ? t0.marker.color : [t0.marker.color];
  var pat = t0.marker.pattern && t0.marker.pattern.shape;
  var hasHatch = Array.isArray(pat) ? pat.some(function(x){ return !!x; }) : !!pat;
  var ticks = (gd.layout && gd.layout.xaxis && gd.layout.xaxis.ticktext) || [];
  var allN = ticks.length > 0 && ticks.every(function(x){ return /n=[0-9,]+/.test(x); });
  return { ok: cols.every(function(c){ return c === '#1F3A5F'; }) && !hasHatch && allN, cols: cols.slice(0, 6), hasHatch: hasHatch, ticks: ticks.slice(0, 4) };
})()")
chk("AT48", "desktop Leaf mosaic: all leaves (including n<30) render focus class in full #1F3A5F navy without hatching, keeping exact n",
    isTRUE(leaf_col$ok), paste(unlist(leaf_col$cols), collapse = ","))

# AT48: Explore Data distribution bar (IBM EducationField 'Human Resources', n = 27)
js(b, "document.querySelector('#studio-sidebar .sb-item[data-tab=eda]').click()")
ui_wait_idle(b, 1.5)
js(b, "var s = $('#eda_dist_var')[0].selectize; if(s) s.setValue('EducationField');")
ui_wait_idle(b, 2)
eda_col <- jj(b, "(function(){
  var el = document.getElementById('eda_dist_plot');
  var gd = el && (el.classList.contains('js-plotly-plot') ? el : el.querySelector('.js-plotly-plot'));
  if (!gd || !gd.data || !gd.data.length) return { ok: false };
  var t = gd.data[0];
  var i = t.y.indexOf('Human Resources');
  var j = t.y.indexOf('Life Sciences');
  var cols = Array.isArray(t.marker.color) ? t.marker.color : t.y.map(function(){ return t.marker.color; });
  return { ok: i >= 0 && cols[i] === '#1F3A5F' && cols[j] === '#1F3A5F' && /27/.test(t.text[i]), hrCol: cols[i], lsCol: cols[j], hrTxt: t.text[i] };
})()")
chk("AT48", "desktop EDA distribution: small-sample bar ('Human Resources', n=27) renders in full #1F3A5F navy with exact n shown",
    isTRUE(eda_col$ok), sprintf("HR=%s LS=%s txt=%s", eda_col$hrCol, eda_col$lsCol, eda_col$hrTxt))

b$close()

# ---- Phone (390 x 844) ----
bp <- ui_open(url, 390, 844, TRUE)
on.exit(try(bp$close(), silent = TRUE), add = TRUE)
wait_for(bp, "!!document.querySelector('.ds-card.active')", 60)
ui_wait_idle(bp, 1)
js(bp, "document.querySelector('#studio-sidebar .sb-item[data-tab=tree]').click()")
ui_wait_idle(bp, 1.5); wait_tree_painted(bp)
click(bp, "btn_go"); ui_wait_idle(bp, 2); wait_tree_painted(bp); Sys.sleep(0.5)
ec_ph <- jj(bp, EDGE_CHECK_JS)
chk("AT47", "phone (390x844): multi-level tree renders visible SVG connector paths with non-zero bbox and n-scaled stroke widths",
    isTRUE(ec_ph$ok) && isTRUE(ec_ph$mono) && ec_ph$maxSW > ec_ph$minSW,
    sprintf("nodes=%s paths=%s nonZero=%s sw=[%.2f..%.2f]", ec_ph$nodes, ec_ph$paths, ec_ph$nonZero, ec_ph$minSW, ec_ph$maxSW))

# Phone CHAID check
js(bp, "var el = document.querySelector('#algorithm input[value=chaid]'); if(el) el.click();")
ui_wait_idle(bp, 1.5); click(bp, "btn_split"); ui_wait_idle(bp, 1.5); click(bp, "btn_split"); ui_wait_idle(bp, 1.5)
wait_tree_painted(bp); Sys.sleep(0.5)
ec_ph_ch <- jj(bp, EDGE_CHECK_JS)
chk("AT47", "phone (390x844) CHAID: multiway tree renders visible SVG connector paths for every edge",
    isTRUE(ec_ph_ch$ok), sprintf("nodes=%s paths=%s nonZero=%s", ec_ph_ch$nodes, ec_ph_ch$paths, ec_ph_ch$nonZero))

# Phone EDA small-sample color check
js(bp, "document.querySelector('#studio-sidebar .sb-item[data-tab=eda]').click()")
ui_wait_idle(bp, 1.5)
js(bp, "var s = $('#eda_dist_var')[0].selectize; if(s) s.setValue('EducationField');")
ui_wait_idle(bp, 2)
eda_ph <- jj(bp, "(function(){
  var el = document.getElementById('eda_dist_plot');
  var gd = el && (el.classList.contains('js-plotly-plot') ? el : el.querySelector('.js-plotly-plot'));
  if (!gd || !gd.data || !gd.data.length) return { ok: false };
  var t = gd.data[0];
  var i = t.y.indexOf('Human Resources');
  var cols = Array.isArray(t.marker.color) ? t.marker.color : t.y.map(function(){ return t.marker.color; });
  return { ok: i >= 0 && cols[i] === '#1F3A5F' && /27/.test(t.text[i]), hrCol: cols[i], hrTxt: t.text[i] };
})()")
chk("AT48", "phone (390x844) EDA: small-sample bar ('Human Resources', n=27) renders in full #1F3A5F navy",
    isTRUE(eda_ph$ok), sprintf("HR=%s txt=%s", eda_ph$hrCol, eda_ph$hrTxt))

bp$close()

write_results(file.path(OUT, "at_v221_tree_color_results.csv"))
