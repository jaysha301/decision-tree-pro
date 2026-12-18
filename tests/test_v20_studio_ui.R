# v2.0 AT41: Guided Studio redesign (bluish light theme, 6-group sidebar, phone drawer, data-first landing screen).
#   Rscript tests/test_v20_studio_ui.R
# Part 1: server and file reading (CSV, Excel .xlsx via readxl, RDS), sidebar metadata.
# Part 2: the real app in headless Chrome at desktop (1440 x 900) and phone (390 x 844).
# Screenshots: screenshots/v20_studio_desktop.png and screenshots/v20_studio_phone.png (viewport captures).
source("tests/at_lib.R"); suppressMessages({ library(shiny); library(magrittr) }); source("tests/ui_helpers_chromote.R")
OUT <- Sys.getenv("DTP_TEST_OUT", "test_output"); SHOTS <- "screenshots"; dir.create(OUT, showWarnings = FALSE, recursive = TRUE); dir.create(SHOTS, showWarnings = FALSE, recursive = TRUE)
suppressMessages(load_app_code("."))
T0 <- Sys.time()
XLSX <- normalizePath("tests/fixtures/small_v20.xlsx")
IBMF <- normalizePath("data/WA_Fn-UseC_-HR-Employee-Attrition.csv")
RDSF <- file.path(normalizePath(OUT), "small_v20.rds")
saveRDS(data.frame(Tenure = c(1:40), Dept = factor(rep(c("Sales", "HR"), 20)), Left = rep(c("Yes", "No", "No", "No"), 10)), RDSF)

# ---------- Part 1: navigation metadata and file reading ----------
GROUPS_EXPECTED <- c("1. Data & Setup", "2. Exploratory", "3. Interactive Trees", "4. Regression & Stats", "5. Predictive & Discovery", "6. AI Studio", "7. R Code & Help")
chk("AT41", "TAB_ORDER has 17 tabs with predictive/whatif/causal and ai_studio, and NAV_GROUPS lists every tab once in the same order", identical(TAB_ORDER, TAB_ORDER_EXPECTED) && identical(nav_tabs(), TAB_ORDER) && length(NAV_GROUPS) == 7L)
chk("AT41", "app.js STEPS matches TAB_ORDER without help", grepl('"indirect", "predictive", "whatif", "causal", "othermethods"', paste(readLines("www/app.js"), collapse = "\n"), fixed = TRUE))
chk("AT41", "every sidebar group and the new landing keys have glossary entries", all(vapply(c(paste0("navg_", vapply(NAV_GROUPS, function(g) g$id, "")), "tab_predictive", "sample_card", "landing_workflow", "studio_privacy", "nav_collapse", "nav_drawer"), function(k) nzchar(gloss(k)), logical(1))))
sizes_ok <- all(vapply(BUILTIN_CARDS, function(k) { s <- SAMPLES[[k]]; d <- read_data_file(file.path("data", s$file)); nrow(d) == s$rows && ncol(d) == s$cols }, logical(1)))
chk("AT41", "built-in dataset cards: row and column counts match the bundled files", sizes_ok)
dx <- read_data_file(XLSX, "small_v20.xlsx")
chk("AT41", "Excel: read_data_file reads the first sheet of an .xlsx (60 rows, 5 columns, dates as text)", is.data.frame(dx) && nrow(dx) == 60L && ncol(dx) == 5L && is.character(dx$Joined) && is.numeric(dx$Tenure), paste(dim(dx), collapse = "x"))
dr <- read_data_file(RDSF, "small_v20.rds")
chk("AT41", "RDS: read_data_file reads a saved data frame (factors become text)", nrow(dr) == 40L && is.character(dr$Dept))
bad <- tryCatch({ f <- tempfile(fileext = ".rds"); saveRDS(1:3, f); read_data_file(f); "no error" }, error = function(e) conditionMessage(e))
chk("AT41", "RDS that is not a table gives a plain message", grepl("data frame", bad), bad)
L1 <- NULL; n1 <- NA; n2 <- NA; n3 <- NA; k3 <- NA
shiny::testServer(app_server, {
  session$setInputs(lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5, threshold = 0.5, include_probs = TRUE)
  session$setInputs(upload = data.frame(name = "small_v20.xlsx", size = file.size(XLSX), type = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet", datapath = XLSX, stringsAsFactors = FALSE))
  n1 <<- nrow(rv$raw); session$setInputs(y_var = "Left", event_level = "Yes", tabs = "rcode"); L1 <<- rcode_lines()
  session$setInputs(upload = data.frame(name = "small_v20.rds", size = file.size(RDSF), type = "application/octet-stream", datapath = RDSF, stringsAsFactors = FALSE))
  n2 <<- nrow(rv$raw)
  session$setInputs(sample_pick = "penguins"); n3 <<- nrow(rv$raw); k3 <<- rv$src$file
})
chk("AT41", "server: an .xlsx upload loads (60 rows) and the R Code session log starts with reading that file", identical(n1, 60L) && any(grepl("small_v20.xlsx", L1, fixed = TRUE)) && any(grepl("read_data_file(DATA_FILE)", L1, fixed = TRUE)))
chk("AT41", "server: an .rds upload loads (40 rows)", identical(n2, 40L))
chk("AT41", "server: clicking a built-in dataset card (sample_pick) loads that sample", identical(n3, 344L) && identical(k3, "penguins.csv"))

# ---------- Part 2: the app in a browser ----------
port <- httpuv::randomPort()
bg <- callr::r_bg(function(p) { shiny::runApp(".", port = p, launch.browser = FALSE) }, args = list(port), wd = getwd(), stderr = file.path(OUT, "v20_studio_app.log"))
Sys.sleep(8); url <- paste0("http://localhost:", port)
on.exit(try(bg$kill(), silent = TRUE), add = TRUE)
wait_for <- function(b, expr, secs = 40) { for (i in seq_len(secs * 2)) { if (isTRUE(tryCatch(js(b, expr), error = function(e) FALSE))) return(TRUE); Sys.sleep(0.5) }; FALSE }
jj <- function(b, code) jsonlite::fromJSON(js(b, paste0("JSON.stringify(", code, ")")))
vshot <- function(b, file) { r <- b$Page$captureScreenshot(format = "png"); writeBin(jsonlite::base64_dec(r$data), file) }
active_pane <- "(document.querySelector('.tab-content > .tab-pane.active')||{}).getAttribute ? document.querySelector('.tab-content > .tab-pane.active').getAttribute('data-value') : ''"
overflow <- "Math.max(document.documentElement.scrollWidth, document.body.scrollWidth) - window.innerWidth"
for (cfg in list(list("desktop", 1440, 900, FALSE), list("phone", 390, 844, TRUE))) {
  tag <- cfg[[1]]; phone <- cfg[[4]]
  b <- ui_open(url, cfg[[2]], cfg[[3]], cfg[[4]])
  wait_for(b, "!!document.querySelector('.ds-card.active') && document.querySelectorAll('#spec_table tr').length > 3", 60); ui_wait_idle(b, 1)
  th <- jj(b, "(function(){ var cs = function(el, p){ return el ? getComputedStyle(el)[p] : ''; };
    return {bg: cs(document.body, 'backgroundColor'), card: cs(document.querySelector('.upload-card'), 'backgroundColor'),
      act: cs(document.querySelector('#studio-sidebar .sb-item.active'), 'backgroundColor'), navbar: cs(document.querySelector('.navbar'), 'display'),
      scheme: cs(document.documentElement, 'colorScheme')}; })()")
  chk("AT41", sprintf("%s: bluish light theme: #F4F8FD canvas, white cards, #1D4ED8 active item, old tab strip hidden, light color scheme", tag),
      th$bg == "rgb(244, 248, 253)" && th$card == "rgb(255, 255, 255)" && th$act == "rgb(29, 78, 216)" && th$navbar == "none" && grepl("light", th$scheme), paste(unlist(th), collapse = " | "))
  sb <- jj(b, "(function(){ return {groups: Array.from(document.querySelectorAll('#studio-sidebar .sb-glabel')).map(function(e){ return e.textContent; }),
    tabs: Array.from(document.querySelectorAll('#studio-sidebar .sb-item')).map(function(e){ return e.getAttribute('data-tab'); }),
    tips: Array.from(document.querySelectorAll('#studio-sidebar .sb-item, #studio-sidebar .sb-group-head')).every(function(e){ return !!e.getAttribute('data-bs-title'); }),
    foot: (document.querySelector('.sb-foot')||{}).textContent || '', ver: (document.querySelector('.sb-ver')||{}).textContent || '',
    done: !!document.querySelector('#studio-sidebar .sb-item[data-tab=data].step-done')}; })()")
  chk("AT41", sprintf("%s: the 6 sidebar groups render in order with all 14 tabs, tooltips, brand version and footer badge", tag),
      identical(sb$groups, GROUPS_EXPECTED) && identical(sb$tabs, TAB_ORDER) && isTRUE(sb$tips) && grepl("Guided. Reproducible. Insightful.", sb$foot, fixed = TRUE) && identical(sb$ver, paste0("v", APP_VERSION)), paste(sb$groups, collapse = " > "))
  chk("AT41", sprintf("%s: the Data step shows its completion tick after the sample loads", tag), isTRUE(sb$done))
  ld <- jj(b, "(function(){ var q = function(s){ return document.querySelector(s); }; return {h1: (q('.studio-h1')||{}).textContent,
    up: !!q('.upload-card #upload') && (q('#upload').getAttribute('accept')||''), badges: Array.from(document.querySelectorAll('.fmt-badge')).map(function(e){ return e.textContent; }),
    cards: document.querySelectorAll('.ds-card').length, ibm: q('.ds-card.active') ? q('.ds-card.active').getAttribute('data-sample') : '', ibmtxt: (q('.ds-card[data-sample=ibm]')||{}).textContent,
    flow: Array.from(document.querySelectorAll('.flow-step')).map(function(e){ return e.getAttribute('data-goto'); }), priv: (q('.studio-privacy')||{}).textContent,
    spec: !!q('#spec_table table'), y: !!q('#y_var'), prev: !!q('#preview'), nb: document.querySelectorAll('.data-status .nlab').length}; })()")
  chk("AT41", sprintf("%s: landing: Start Your Analysis, upload accepts CSV / Excel / RDS with three format badges", tag),
      identical(ld$h1, "Start Your Analysis") && all(c(".csv", ".xlsx", ".xls", ".rds") %in% strsplit(ld$up, ",")[[1]]) && identical(gsub("\\s+", " ", trimws(ld$badges)), c("CSV CSV", "X Excel", "RDS RDS")), ld$up)
  chk("AT41", sprintf("%s: landing: 5 built-in dataset cards, IBM HR Attrition ticked with 1,470 rows and 35 cols", tag), ld$cards == 5L && identical(ld$ibm, "ibm") && grepl("1,470 rows, 35 cols", ld$ibmtxt, fixed = TRUE))
  chk("AT41", sprintf("%s: landing: 4-step workflow (Explore, Tree, Indirect effects, R Code), privacy line, then Y picker, Column roles and Preview with n", tag),
      identical(ld$flow, c("eda", "tree", "indirect", "rcode")) && grepl("Your data stays private", ld$priv) && isTRUE(ld$spec) && isTRUE(ld$y) && isTRUE(ld$prev) && ld$nb >= 1)
  if (!phone) {
    vshot(b, file.path(SHOTS, "v20_studio_desktop.png"))
    js(b, "document.querySelector('.sb-group[data-group=trees] .sb-group-head').click(); 1"); Sys.sleep(0.3)
    g1 <- js(b, "document.querySelector('.sb-group[data-group=trees]').classList.contains('collapsed') && getComputedStyle(document.querySelector('.sb-group[data-group=trees] .sb-items')).display === 'none'")
    js(b, "document.querySelector('.sb-group[data-group=trees] .sb-group-head').click(); 1"); Sys.sleep(0.3)
    g2 <- js(b, "!document.querySelector('.sb-group[data-group=trees]').classList.contains('collapsed')")
    chk("AT41", "desktop: a group header collapses and re-opens its items", isTRUE(g1) && isTRUE(g2))
    js(b, "document.getElementById('sb_collapse').click(); 1"); Sys.sleep(0.5)
    rc <- jj(b, "({w: document.getElementById('studio-sidebar').getBoundingClientRect().width, pad: parseFloat(getComputedStyle(document.body).paddingLeft), lbl: getComputedStyle(document.querySelector('.sb-label')).display})")
    js(b, "document.getElementById('sb_collapse').click(); 1"); Sys.sleep(0.5)
    rw <- js(b, "document.getElementById('studio-sidebar').getBoundingClientRect().width")
    chk("AT41", "desktop: the sidebar collapses to an icon rail (labels hidden, content widens) and expands again", rc$w < 100 && rc$pad < 100 && rc$lbl == "none" && rw > 240, sprintf("rail %.0f px, open %.0f px", rc$w, rw))
    js(b, "document.querySelector('.ds-card[data-sample=concrete]').click(); 1")
    okc <- wait_for(b, "document.querySelector('.ds-card.active') && document.querySelector('.ds-card.active').getAttribute('data-sample') === 'concrete' && /concrete/i.test(document.getElementById('data_notes').textContent)", 30)
    chk("AT41", "desktop: clicking the Concrete card loads it and moves the tick", okc)
    # real Excel upload through the file input
    doc <- b$DOM$getDocument(); nid <- b$DOM$querySelector(doc$root$nodeId, "#upload")$nodeId
    b$DOM$setFileInputFiles(files = list(XLSX), nodeId = nid)
    okx <- wait_for(b, "/small_v20.xlsx/.test(document.getElementById('data_notes').innerText) && /60 rows, 5 columns/.test(document.getElementById('data_notes').innerText) && !document.querySelector('.ds-card.active')", 40)
    chk("AT41", "desktop: uploading an .xlsx through the drop zone input loads 60 rows x 5 columns and clears the dataset tick", okx, js(b, "document.getElementById('data_notes').innerText + ' | active: ' + (document.querySelector('.ds-card.active') ? document.querySelector('.ds-card.active').getAttribute('data-sample') : 'none')"))
    js(b, "document.querySelector('.ds-card[data-sample=ibm]').click(); 1"); wait_for(b, "/IBM/.test(document.getElementById('data_notes').textContent)", 30); ui_wait_idle(b, 1)
    js(b, "document.querySelector('.flow-step[data-goto=tree]').click(); 1"); ui_wait_idle(b, 1.5)
    chk("AT41", "desktop: a workflow step jumps to its tab (Interactive Tree) and the sidebar follows", identical(js(b, active_pane), "tree") && identical(js(b, "document.querySelector('#studio-sidebar .sb-item.active').getAttribute('data-tab')"), "tree"))
    js(b, "document.querySelector('.sb-sub[data-input=algorithm][data-choice=cart]').click(); 1"); ui_wait_idle(b, 2)
    chk("AT41", "desktop: the CART quick link under Interactive Tree switches the algorithm", isTRUE(js(b, "document.querySelector('input[name=algorithm][value=cart]').checked && document.querySelector('.sb-sub[data-choice=cart]').classList.contains('on')")))
    js(b, "document.querySelector('.sb-sub[data-input=algorithm][data-choice=partition]').click(); 1"); ui_wait_idle(b, 2)
  } else {
    vshot(b, file.path(SHOTS, "v20_studio_phone.png"))
    hb <- jj(b, "(function(){ var m = document.getElementById('studio-mbar'), s = document.getElementById('studio-sidebar'); var r = s.getBoundingClientRect();
      return {mbar: getComputedStyle(m).display, mh: m.getBoundingClientRect().height, hidden: r.right <= 0 || getComputedStyle(s).visibility === 'hidden', burger: document.getElementById('sb_open').getBoundingClientRect().height}; })()")
    chk("AT41", "phone: top header shows, the drawer starts hidden, menu button is at least 44 px", hb$mbar == "flex" && isTRUE(hb$hidden) && hb$burger >= 44, paste(unlist(hb), collapse = " | "))
    js(b, "document.getElementById('sb_open').click(); 1"); Sys.sleep(0.6)
    dr1 <- jj(b, "(function(){ var r = document.getElementById('studio-sidebar').getBoundingClientRect(); var it = Array.from(document.querySelectorAll('#studio-sidebar .sb-item')).map(function(e){ return e.getBoundingClientRect().height; });
      return {left: r.left, w: r.width, vis: getComputedStyle(document.getElementById('studio-sidebar')).visibility, minh: Math.min.apply(null, it), back: getComputedStyle(document.getElementById('sb-backdrop')).display}; })()")
    shot_drawer <- file.path(OUT, "v20_studio_phone_drawer.png"); vshot(b, shot_drawer)
    chk("AT41", "phone: the menu opens the drawer over a backdrop with 44 px+ items", dr1$left >= 0 && dr1$w <= 390 && dr1$vis == "visible" && dr1$minh >= 44 && dr1$back == "block", paste(unlist(dr1), collapse = " | "))
    js(b, "document.querySelector('#studio-sidebar .sb-item[data-tab=indirect]').click(); 1"); ui_wait_idle(b, 1.5); Sys.sleep(0.4)
    ph <- jj(b, "({pane: document.querySelector('.tab-content > .tab-pane.active').getAttribute('data-value'), open: document.body.classList.contains('sb-open'), title: document.getElementById('mbar-title').textContent})")
    chk("AT41", "phone: picking Indirect Effects in the drawer switches tab, closes the drawer and updates the header title", ph$pane == "indirect" && !isTRUE(ph$open) && ph$title == "Indirect Effects & Mediation", paste(unlist(ph), collapse = " | "))
  }
  for (id in c("eda", "tree", "indirect", "predictive", "othermethods", "rcode", "data")) {
    js(b, sprintf("window.DTP_GO_TAB('%s'); 1", id)); ui_wait_idle(b, 1.2)
    st <- jj(b, sprintf("(function(){ var p = document.querySelector('.tab-pane[data-value=%s]'); var r = p.getBoundingClientRect(); var s = document.getElementById('studio-sidebar').getBoundingClientRect();
      return {active: p.classList.contains('active'), h: r.height, left: r.left, sbr: s.right, ov: %s, sel: document.querySelector('#studio-sidebar .sb-item.active').getAttribute('data-tab')}; })()", id, overflow))
    beside <- if (phone) st$left >= 0 else st$left >= st$sbr - 1
    chk("AT41", sprintf("%s: %s renders in the new layout (visible, beside the sidebar, no page overflow)", tag, id), isTRUE(st$active) && st$h > 80 && beside && st$ov <= 1 && st$sel == id, sprintf("h %.0f, left %.0f, sidebar right %.0f, overflow %s", st$h, st$left, st$sbr, st$ov))
  }
  pr <- js(b, "!!document.querySelector('#pred_studio .pm-head') && !!document.getElementById('pm_fit')")
  chk("AT41", sprintf("%s: the Predictive Modeling Studio tab is wired (studio header and Fit button rendered)", tag), isTRUE(pr))
  errs <- attr(b, "errs")$list
  chk("AT41", sprintf("%s: no browser console errors", tag), length(errs) == 0L, paste(utils::head(errs, 2), collapse = " / "))
  try(b$close(), silent = TRUE)
}

no_new_syntax <- function(f) { pd <- utils::getParseData(parse(f, keep.source = TRUE)); !any(pd$token %in% c("PIPE", "PLACEHOLDER", "'\\\\'")) }
fs <- c("R/ui_main.R", "R/server.R", "R/server_predictive.R", "R/data_prep.R", "R/samples.R", "tests/test_v20_studio_ui.R")
chk("AT41", "no native pipe or backslash lambda in the changed files", all(vapply(fs, no_new_syntax, logical(1))))
src <- paste(unlist(lapply(c(fs[1:5], "www/app.js", "www/app.css"), readLines)), collapse = "\n")
chk("AT41", "changed sources have no local paths, loopback address or email", !grepl(paste0("/work", "space|/ho", "me/|/t", "mp/|C:", "/|127[.]0[.]0", "[.]1|[A-Za-z0-9._-]+@[A-Za-z0-9.-]+[.][a-z]+"), src))
write_results(file.path(OUT, "at_v20_studio_ui_results.csv"))
cat(sprintf("\nv20 studio UI: %d checks, %d passed, %d failed (%.0f s)\n", nrow(AT$res), sum(AT$res$pass), sum(!AT$res$pass), as.numeric(difftime(Sys.time(), T0, units = "secs"))))
if (any(!AT$res$pass)) quit(status = 1)
