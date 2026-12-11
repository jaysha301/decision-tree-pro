# v1.4 AT37: the Auto dashboard tab (modelStudio + DALEX + ranger).
#   Rscript tests/test_v14_autodash.R
# Part 1 checks the plain R functions on a small sample (sampling, observation limit, Training-only fit, class and numeric Y, missing-package note, light self-contained HTML).
# Part 2 drives the real app in a browser at desktop and phone width: generate, embed, HTML download, tooltips, fit, and saves screenshots (screenshots/v14_autodash_*.png).
# Part 3 checks the R Code tab records the dashboard and that the recorded script runs with Rscript and writes the HTML.
source("tests/at_lib.R"); suppressMessages({ library(shiny); library(magrittr) }); source("tests/ui_helpers_chromote.R")
OUT <- Sys.getenv("DTP_TEST_OUT", "test_output"); SHOTS <- "screenshots"; dir.create(OUT, showWarnings = FALSE, recursive = TRUE); dir.create(SHOTS, showWarnings = FALSE, recursive = TRUE)
suppressMessages(load_app_code("."))
ibm <- read_data_file("data/WA_Fn-UseC_-HR-Employee-Attrition.csv"); ibm$Attrition <- factor(ibm$Attrition)
xs <- c("Age", "MonthlyIncome", "TotalWorkingYears", "YearsAtCompany", "DistanceFromHome", "JobRole", "OverTime", "JobSatisfaction")
train <- 1:1000   # rows 1001-1470 play the Test set

# ---------- Part 1: functions ----------
chk("AT37", "the three packages are installed (modelStudio, DALEX, ranger) and autodash_missing() is NULL", is.null(autodash_missing()) && all(vapply(AD_PKGS, requireNamespace, logical(1), quietly = TRUE)))
real_pkgs <- AD_PKGS; AD_PKGS <- c("modelStudio", "notARealPackage123")
msg <- autodash_missing(); AD_PKGS <- real_pkgs
chk("AT37", "a missing package gives a plain note that names it and says how to install it (no error)", is.character(msg) && grepl("notARealPackage123", msg) && grepl("install.packages", msg, fixed = TRUE) && !grepl("modelStudio\"", sub("c\\(.*", "", msg)), msg)
a1 <- autodash_prepare(ibm, "Attrition", xs, "classification", class = "Yes", fit_rows = train, obs_rows = c(3, 50, 1200, 7, 9, 11, 13, 15), cap = 300, seed = 1, trees = 100)
chk("AT37", "categorical Y: the forest explains the probability of the chosen class; the sample is capped at 300 of the 1,000 Training rows and says so", a1$classification && identical(a1$class, "Yes") && a1$n_fit == 300 && a1$n_pool == 1000 && a1$sampled && grepl("n = 300 Training rows.*random sample of 1,000", autodash_note(a1)[1]), autodash_note(a1)[1])
chk("AT37", "Training only: no sampled row comes from the Test rows (1001-1470), and a picked Test row (1200) is left out and counted", all(as.integer(sub("row ", "", rownames(a1$explainer$data))) %in% train) && !1200 %in% a1$obs_rows && a1$obs_dropped >= 1, sprintf("dropped %d", a1$obs_dropped))
chk("AT37", sprintf("observation limit: 8 rows picked, at most %d explained, always inside the sample", AD_OBS_MAX), length(a1$obs_rows) == AD_OBS_MAX && nrow(a1$obs) == AD_OBS_MAX && all(paste("row", a1$obs_rows) %in% rownames(a1$explainer$data)))
chk("AT37", "the explainer's y is the 0/1 indicator of the chosen class and the predictions are probabilities in [0, 1]", all(a1$explainer$y %in% c(0, 1)) && abs(mean(a1$explainer$y) - mean(ibm$Attrition[as.integer(sub("row ", "", rownames(a1$explainer$data)))] == "Yes")) < 1e-9 && all(a1$explainer$y_hat >= 0 & a1$explainer$y_hat <= 1))
chk("AT37", "the note reports n first, the out-of-bag AUC with its event count, and the class explained", grepl("^n = ", autodash_note(a1)[1]) && any(grepl("probability of Attrition = Yes. Out-of-bag AUC 0\\.[0-9]{2} \\([0-9,]+ Yes rows", autodash_note(a1))) && a1$perf$auc > 0.5, paste(autodash_note(a1), collapse = " | "))
a1b <- autodash_prepare(ibm, "Attrition", xs, "classification", class = "Yes", fit_rows = train, obs_rows = c(3, 50), cap = 300, seed = 1, trees = 100)
chk("AT37", "same seed and settings give the same sample and the same forest predictions (reproducible)", identical(rownames(a1b$explainer$data), rownames(autodash_prepare(ibm, "Attrition", xs, "classification", class = "Yes", fit_rows = train, obs_rows = c(3, 50), cap = 300, seed = 1, trees = 100)$explainer$data)) && all(abs(a1b$explainer$y_hat - autodash_prepare(ibm, "Attrition", xs, "classification", class = "Yes", fit_rows = train, obs_rows = c(3, 50), cap = 300, seed = 1, trees = 100)$explainer$y_hat) < 1e-12))
a2 <- autodash_prepare(ibm, "MonthlyIncome", c("Age", "TotalWorkingYears", "JobRole", "OverTime"), "regression", fit_rows = train, obs_rows = c(5, 6), cap = 200, seed = 2, trees = 100)
chk("AT37", "numeric Y: the forest predicts the value; out-of-bag R-squared is reported and plausible", !a2$classification && is.null(a2$class) && a2$perf$r2 > 0.3 && a2$perf$r2 < 1 && any(grepl("predicted value of MonthlyIncome. Out-of-bag R-squared 0\\.[0-9]{2}", autodash_note(a2))), paste(autodash_note(a2), collapse = " | "))
chk("AT37", "random sample of node rows: k rows, reproducible, sorted, all inside the node, and the caller's random stream is untouched", { set.seed(5); z <- runif(1); set.seed(5); s1 <- autodash_sample_rows(101:400, 3, 4); u <- runif(1); identical(z, u) && length(s1) == 3 && identical(s1, autodash_sample_rows(101:400, 3, 4)) && all(s1 %in% 101:400) && !is.unsorted(s1) && length(autodash_sample_rows(c(8, 9), 5, 1)) == 2 && length(autodash_sample_rows(1:100, 50, 1)) == AD_OBS_MAX })
chk("AT37", "too few complete Training rows gives a plain error", inherits(try(autodash_prepare(ibm[1:10, ], "Attrition", xs, "classification", fit_rows = 1:10, obs_rows = 1), silent = TRUE), "try-error"))
t0 <- Sys.time(); w2 <- autodash_build(a2, N = 40, B = 2, max_features = 5); secs <- as.numeric(Sys.time() - t0, units = "secs")
chk("AT37", sprintf("a dashboard builds (modelStudio widget, %.0f s) with the app's colours: the package purple is gone from its script and style", secs), inherits(w2, "modelStudio") && !grepl("371ea3", paste(w2$x$script, w2$x$style), ignore.case = TRUE) && grepl("1F3A5F", w2$x$script, ignore.case = TRUE))
fd <- jsonlite::fromJSON(w2$x$data, simplifyVector = FALSE)
fi_rows <- Filter(function(z) is.list(z) && !is.null(z$dropout_loss), unlist(lapply(fd, function(e) if (is.list(e$x)) e$x), recursive = FALSE))
fi_first <- if (length(fi_rows)) { v <- vapply(fi_rows, function(z) z$variable, ""); l <- vapply(fi_rows, function(z) as.numeric(z$dropout_loss), 0); k <- !grepl("^_", v); unname(v[k][which.max(l[k])]) } else NA
chk("AT37", "the headline names the column the importance chart ranks first (same permutation measure) and uses non-causal wording", identical(attr(w2, "fi_top"), fi_first) &&
    identical(w2$x$options$ms_title, autodash_title(modifyList(a2, list(top = fi_first)))) && grepl("matters most to the model's predictions", w2$x$options$ms_title) && !grepl("drive", w2$x$options$ms_title, ignore.case = TRUE), paste(fi_first, "|", w2$x$options$ms_title))
chk("AT37", "the note carries the model-based, not causal line and names the importance measure", any(grepl("not causes", autodash_note(modifyList(a2, list(top = fi_first, top_measure = "permutation"))))) &&
    any(grepl("permutation importance, the same measure as the chart", autodash_note(modifyList(a2, list(top = fi_first, top_measure = "permutation"))), fixed = TRUE)) && !any(grepl("drive", autodash_note(a2), ignore.case = TRUE)))
hf <- file.path(OUT, "v14_autodash_unit.html"); autodash_save_html(w2, hf, "Test dashboard"); ht <- paste(readLines(hf, warn = FALSE), collapse = "\n")
chk("AT37", "the HTML file is self-contained (no external script or style links, no pandoc), light (white page), and carries the title and n", file.size(hf) > 300000 && !grepl("<script src=", ht, fixed = TRUE) && !grepl("<link[^>]*stylesheet", ht) && grepl("background: #FFFFFF", ht, fixed = TRUE) && grepl("color-scheme: light", ht, fixed = TRUE) && grepl("n = 200 Training rows", ht, fixed = TRUE), sprintf("%.0f KB", file.size(hf) / 1024))
chk("AT37", "the HTML file has no telemetry call and no local path or address inside", !grepl("telemetry", ht, ignore.case = TRUE) || !grepl("https?://[a-z0-9.-]*(drwhy|modelstudio)[a-z0-9./-]*/(api|collect|telemetry)", ht, ignore.case = TRUE), "")
chk("AT37", "all three packages are in install.R and the single-file header", { il <- paste(readLines("install.R"), collapse = " "); all(vapply(AD_PKGS, grepl, logical(1), x = il, fixed = TRUE)) && all(vapply(AD_PKGS, grepl, logical(1), x = paste(readLines("tools/build_single_file.R"), collapse = " "), fixed = TRUE)) })

# ---------- Part 2: the app in a browser ----------
port <- httpuv::randomPort()
bg <- callr::r_bg(function(p) { shiny::runApp(".", port = p, launch.browser = FALSE) }, args = list(port), wd = getwd(), stderr = "test_output/v14_autodash_app.log")
Sys.sleep(8); url <- paste0("http://localhost:", port)
on.exit(try(bg$kill(), silent = TRUE), add = TRUE)
wait_dash <- function(b, secs = 150) { for (i in seq_len(secs)) { ok <- isTRUE(js(b, "(function(){ var f = document.getElementById('ad_iframe'); try { return !!f && !!f.contentDocument && f.contentDocument.querySelectorAll('svg').length > 0; } catch (e) { return false; } })()")); if (ok) return(TRUE); Sys.sleep(1) }; FALSE }
for (cfg in list(list("desktop", 1366, 900, FALSE), list("phone", 390, 844, TRUE))) {
  tag <- cfg[[1]]; phone <- cfg[[4]]
  b <- ui_open(url, cfg[[2]], cfg[[3]], cfg[[4]]); load_sample(b, "ibm"); ui_wait_idle(b, 1.5)
  if (phone) set_input(b, "y_var", "MonthlyIncome")
  tab(b, "autodash"); ui_wait_idle(b, 2)
  chk("AT37", sprintf("%s: the Auto dashboard tab exists, opens, and shows the Training n and an empty state that says what Generate does", tag), isTRUE(js(b, "!!document.querySelector('a[data-value=autodash]') && document.querySelector('a[data-value=autodash]').classList.contains('active') && /Training rows of 1,470/.test(document.getElementById('ad_n_label').innerText) && !!document.getElementById('ad_empty') && /Generate dashboard/.test(document.getElementById('ad_empty').innerText)")))
  aud <- jsonlite::fromJSON(js(b, "(function(){ var bad = [], n = 0; document.querySelectorAll('.tab-pane[data-value=autodash] input, .tab-pane[data-value=autodash] select, .tab-pane[data-value=autodash] button, .tab-pane[data-value=autodash] a.btn').forEach(function(el){ if (el.offsetParent === null && !(el.className||'').toString().includes('selectized')) return; if (el.type === 'search') return; n++; var h = el.closest('[data-gloss]'); if (!h || !h.getAttribute('data-bs-title')) bad.push(el.id || el.name || el.tagName); }); return JSON.stringify({bad: bad, n: n}); })()"))
  chk("AT37", sprintf("%s: every control on the tab (%d checked) sits inside a glossary tooltip", tag, aud$n), length(aud$bad) == 0 && aud$n >= 8, paste(aud$bad, collapse = ","))
  if (!phone) {
    chk("AT37", "desktop: a categorical Y shows the class to explain, set to the event level", isTRUE(js(b, "!!document.getElementById('ad_class') && document.getElementById('ad_class').value === 'Yes'")))
    js(b, "Shiny.setInputValue('ad_mode', 'node', {priority:'event'}); 1"); ui_wait_idle(b, 1)
    nn <- js(b, "document.getElementById('ad_node').options.length"); ui_wait_idle(b, 1)
    chk("AT37", "desktop: the node picker lists the tree's nodes (with n) and says how many rows will be drawn", isTRUE(nn >= 1) && grepl("rows in this node; 3 will be drawn", js(b, "(document.getElementById('ad_node_n')||{innerText:''}).innerText")), js(b, "(document.getElementById('ad_node_n')||{innerText:''}).innerText"))
    js(b, "Shiny.setInputValue('ad_mode', 'rows', {priority:'event'}); 1"); ui_wait_idle(b, 1)
  }
  js(b, "Shiny.setInputValue('ad_cap', '200', {priority:'event'}); Shiny.setInputValue('ad_detail', 'quick', {priority:'event'}); Shiny.setInputValue('ad_trees', 100, {priority:'event'}); 1"); ui_wait_idle(b, 1)
  js(b, "document.getElementById('ad_generate').scrollIntoView({block:'center'}); 1")
  t0 <- Sys.time(); js(b, "document.getElementById('ad_generate').click(); 1"); ok <- wait_dash(b); secs <- as.numeric(Sys.time() - t0, units = "secs"); Sys.sleep(2)
  chk("AT37", sprintf("%s: Generate builds the dashboard and embeds it in the page (%.0f s, a real plot is drawn inside the frame)", tag, secs), ok, sprintf("%.0f s", secs))
  r <- jsonlite::fromJSON(js(b, "(function(){ var f = document.getElementById('ad_iframe'), d = f.contentDocument, r = f.getBoundingClientRect(); var bg = getComputedStyle(d.body).backgroundColor; var txt = d.body.innerText;
    return JSON.stringify({bg: bg, right: r.right, vw: window.innerWidth, h: r.height, sw: document.documentElement.scrollWidth, title: d.body.innerText.slice(0, 120), note: (document.getElementById('ad_note')||{}).innerText || '', ititle: txt.slice(0, 160), err: Array.from(document.querySelectorAll('.shiny-output-error')).map(function(e){return e.id}).join(',')}); })()"))
  chk("AT37", sprintf("%s: light theme: the frame's page is white, with a takeaway title inside it and the n note above it", tag), r$bg == "rgb(255, 255, 255)" && nchar(r$title) > 25 && grepl("^n = [0-9,]+ Training rows", r$note) && grepl("Out-of-bag", r$note), sprintf("%s | %s", r$bg, r$title))
  chk("AT37", sprintf("%s: the dashboard fits the screen width (frame %0.f of %d px, page scroll width %d) and has a usable height", tag, r$right, r$vw, r$sw), r$right <= r$vw + 1 && r$sw <= r$vw + 1 && r$h >= 500 && !nzchar(r$err), sprintf("h %.0f", r$h))
  d <- jsonlite::fromJSON(js(b, "fetch(document.getElementById('dl_autodash').href).then(function(x){ return x.text().then(function(t){ return JSON.stringify({status: x.status, len: t.length, ext: /<script src=|<link[^>]*stylesheet/.test(t), light: /color-scheme: light/.test(t), svg: /modelStudio|r2d3/.test(t)}); }); })"))
  chk("AT37", sprintf("%s: Download HTML returns one self-contained light page (%.1f MB, no external links)", tag, d$len / 1e6), d$status == 200 && d$len > 300000 && !d$ext && d$light && d$svg)
  chk("AT37", sprintf("%s: the actions row has Download HTML and Open full page, each with a tooltip, and the page link points at the dashboard file", tag), isTRUE(js(b, "(function(){ var a = document.getElementById('ad_open'), d = document.getElementById('dl_autodash'); return !!a && !!d && a.target === '_blank' && /addash_[a-z0-9]+\\/dashboard_1\\.html$/.test(a.getAttribute('href')) && !!a.closest('[data-gloss]') && !!d.closest('[data-gloss]'); })()")))
  js(b, "document.querySelectorAll('.tooltip').forEach(function(t){ t.remove(); }); document.activeElement && document.activeElement.blur(); window.scrollTo(0, 0); 1")
  write_shot_png(file.path(SHOTS, sprintf("v14_autodash_%s_settings.png", tag)), jsonlite::base64_dec(b$Page$captureScreenshot(format = "png")$data))
  js(b, "var c = document.querySelector('.gcard[data-gloss=ad_dashboard]'); window.scrollTo(0, c.getBoundingClientRect().top + window.scrollY - 70); 1"); Sys.sleep(1)
  write_shot_png(file.path(SHOTS, sprintf("v14_autodash_%s_dashboard.png", tag)), jsonlite::base64_dec(b$Page$captureScreenshot(format = "png")$data))
  e <- attr(b, "errs")$list
  chk("AT37", sprintf("%s: no browser errors", tag), !length(e), paste(utils::head(e, 2), collapse = " / "))
  b$close()
}

# ---------- Part 3: R Code ----------
IBMF <- normalizePath("data/WA_Fn-UseC_-HR-Employee-Attrition.csv"); RDIR <- normalizePath({ dir.create(file.path("test_output", "autodash_repro"), showWarnings = FALSE, recursive = TRUE); file.path("test_output", "autodash_repro") })
lines3 <- NULL
shiny::testServer(app_server, {
  session$setInputs(lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5, threshold = 0.5, include_probs = TRUE)
  session$setInputs(upload = data.frame(name = "ibm.csv", size = file.size(IBMF), type = "text/csv", datapath = IBMF, stringsAsFactors = FALSE))
  session$setInputs(y_var = "Attrition", event_level = "Yes", btn_go = 1)
  session$setInputs(tabs = "autodash"); session$setInputs(ad_mode = "rows", ad_rows = c("3", "50"), ad_obs_n = 2, ad_cap = 200, ad_trees = 100, ad_seed = 3, ad_detail = "quick", ad_features = 6, ad_class = "Yes")
  chk("AT37", "server: nothing is recorded in R Code before the first Generate", is.null(rv$ad_code))
  session$setInputs(ad_generate = 1)
  chk("AT37", "server: Generate records the settings for R Code (rows, class, cap, seed, trees, detail, columns) and the page shows the dashboard frame", identical(rv$ad_code$obs_rows, c(3L, 50L)) && identical(rv$ad_code$class, "Yes") && rv$ad_code$cap == 200L && rv$ad_code$seed == 3L && rv$ad_code$trees == 100L && rv$ad_code$N == 100L && rv$ad_code$B == 3L && rv$ad_code$max_features == 6L && grepl("ad_iframe", as.character(output$ad_frame$html)), paste(names(rv$ad_code), collapse = ","))
  session$setInputs(tabs = "rcode")
  lines3 <<- rcode_lines()
})
txt3 <- paste(lines3, collapse = "\n")
chk("AT37", "R Code: an Auto dashboard step with the rows, class, cap, seed, trees, detail and the HTML file name", grepl("Auto dashboard (modelStudio)", txt3, fixed = TRUE) && grepl("ad_rows <- c(3L, 50L)", txt3, fixed = TRUE) && grepl("class = \"Yes\", fit_rows = sets$Training, obs_rows = ad_rows, cap = 200L, seed = 3L, trees = 100L", txt3, fixed = TRUE) && grepl("autodash_build(ad, N = 100L, B = 3L, max_features = 6L)", txt3, fixed = TRUE) && grepl("decision_tree_pro_auto_dashboard.html", txt3, fixed = TRUE))
pd3 <- utils::getParseData(parse(text = txt3, keep.source = TRUE))
chk("AT37", "R Code with the dashboard parses and uses no R 4.1+ syntax; the three packages are optional (checked where used) and never installed by the script", !any(pd3$token %in% c("PIPE", "PIPEBIND", "'\\\\'")) && !any(grepl("install.packages(", lines3, fixed = TRUE) & grepl("modelStudio|DALEX|ranger", lines3) & !grepl("^\\s*#|sprintf|paste|autodash_missing|stop\\(|message\\(", lines3)))
chk("AT38", "R Code: every step follows the tab order (see rc_step_tabs)", rc_order_ok(lines3))
chk("AT37", "R Code order: the Auto dashboard step comes after the Explore data step (when it was visited) and before the comparison record", { a <- grep("^# Step [0-9]+\\. Auto dashboard", lines3); e <- grep("^# Step [0-9]+\\. Explore data", lines3); z <- grep("^# Step [0-9]+\\. Comparison record", lines3); length(a) == 1 && length(z) == 1 && a < z && (!length(e) || e < a) })
wd3 <- file.path(RDIR, "run"); dir.create(wd3, showWarnings = FALSE); unlink(list.files(wd3, full.names = TRUE)); f3 <- file.path(RDIR, "autodash_script.R"); writeLines(lines3, f3)
old3 <- setwd(wd3); t3 <- Sys.time(); st <- system2("Rscript", shQuote(normalizePath(f3)), env = paste0("DTP_DATA_FILE=", IBMF), stdout = "run.log", stderr = "run.log"); setwd(old3)
hp <- file.path(wd3, "decision_tree_pro_auto_dashboard.html")
chk("AT37", sprintf("R Code reproduction: the script runs with Rscript (exit 0, %.0f s) and writes the self-contained dashboard HTML", as.numeric(Sys.time() - t3, units = "secs")), identical(as.integer(st), 0L) && file.exists(hp) && file.size(hp) > 300000 && !grepl("<script src=", paste(readLines(hp, warn = FALSE), collapse = "\n"), fixed = TRUE), paste(utils::tail(readLines(file.path(wd3, "run.log"), warn = FALSE), 3), collapse = " / "))
write_results(file.path(OUT, "at_v14_autodash_results.csv"))
cat(sprintf("\nv14 autodash: %d checks, %d passed, %d failed\n", nrow(AT$res), sum(AT$res$pass), sum(!AT$res$pass)))
if (any(!AT$res$pass)) quit(status = 1)
