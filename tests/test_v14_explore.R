# v1.4 AT35: the Explore correlation views (ggcorrplot, ComplexHeatmap, qgraph, circlize, ggpairs).
#   Rscript tests/test_v14_explore.R
# Part 1 checks the plain R functions (data preparation, takeaway titles, notes, PNG output per view, R Code script).
# Part 2 drives the real app in a browser at desktop and phone width and saves screenshots (screenshots/v14_explore_*.png).
source("tests/at_lib.R"); suppressMessages({ library(shiny); library(magrittr) }); source("tests/ui_helpers_chromote.R")
OUT <- Sys.getenv("DTP_TEST_OUT", "test_output"); SHOTS <- "screenshots"; dir.create(OUT, showWarnings = FALSE, recursive = TRUE); dir.create(SHOTS, showWarnings = FALSE, recursive = TRUE)
suppressMessages(load_app_code("."))
KINDS <- c("ggcorrplot", "complexheatmap", "qgraph", "circlize", "ggpairs")
ibm <- read_data_file("data/WA_Fn-UseC_-HR-Employee-Attrition.csv"); ibm$Attrition <- factor(ibm$Attrition)
vars <- c("Attrition", "Age", "MonthlyIncome", "TotalWorkingYears", "YearsAtCompany", "YearsInCurrentRole", "YearsSinceLastPromotion", "DistanceFromHome", "JobRole", "OverTime")

# ---------- Part 1: functions ----------
ex <- explore_prepare(ibm, vars, y = "Attrition")
chk("AT35", "mixed types: only the 7 numeric columns enter the correlation, and the 3 category columns are named as left out", length(ex$numeric) == 7 && setequal(ex$left_out, c("Attrition", "JobRole", "OverTime")) && all(dim(ex$r) == 7), paste(ex$left_out, collapse = ","))
chk("AT35", "the diagonal is blank (NA) and r matches stats::cor on the full data", all(is.na(diag(ex$r))) && abs(ex$r["Age", "MonthlyIncome"] - stats::cor(ibm$Age, ibm$MonthlyIncome)) < 1e-12)
big <- ibm[rep(seq_len(nrow(ibm)), 8), ]
exb <- explore_prepare(big, vars, y = "Attrition", cap = 5000L)
chk("AT35", "row cap: 11,760 rows are sampled down to the cap (5,000) with a fixed seed, and the sample is reproducible", exb$sampled && exb$n_used == 5000L && identical(exb$data, explore_prepare(big, vars, y = "Attrition", cap = 5000L)$data) && exb$n_total == nrow(big))
chk("AT35", "preparing a sample does not change the caller's random stream", { set.seed(7); a <- runif(1); set.seed(7); invisible(explore_prepare(big, vars, cap = 5000L)); identical(a, runif(1)) })
ts <- ibm[1:25, ]; ts$Z <- seq_len(25); exs <- explore_prepare(ts, c("Age", "MonthlyIncome", "Z"), small_n = 30L)
chk("AT35", "S1 (AT48): pairs with fewer rows than the small-group setting keep their r (drawn in full colour), are counted, and the note says they are marked * with pairwise n",
    all(is.na(diag(exs$r))) && all(!is.na(exs$r[upper.tri(exs$r)])) && abs(exs$r["Age", "MonthlyIncome"] - stats::cor(ts$Age, ts$MonthlyIncome)) < 1e-12 && exs$blanked == 3L &&
    all(exs$small_pair[upper.tri(exs$small_pair)]) && any(grepl("3 pair\\(s\\) with fewer than 30 rows are drawn in full colour and marked \\*", explore_note("ggcorrplot", exs))) &&
    !any(grepl("left blank", explore_note("ggcorrplot", exs))), explore_note("ggcorrplot", exs)[length(explore_note("ggcorrplot", exs))])
s1_png <- function(kind, ex, opts = explore_opts()) { f <- tempfile(fileext = ".png"); grDevices::png(f, 1400, 1000, res = 120); explore_draw(kind, ex, opts); grDevices::dev.off(); f }
s1_labels <- function(kind, ex, opts) { g <- NULL; f <- tempfile(fileext = ".png"); grDevices::png(f, 1400, 1000, res = 120)
  if (kind == "ggcorrplot") { gp <- ggcorrplot::ggcorrplot(ex$r, method = opts$shape, type = opts$type, lab = opts$coef, colors = c("#7A8088", "#FFFFFF", NAVY)); gp <- explore_mark_small(gp, ex, opts); b <- ggplot2::ggplot_build(gp)
    out <- unlist(lapply(b$data, function(z) if ("label" %in% names(z)) as.character(z$label) else NULL)) } else out <- character(0)
  grDevices::dev.off(); out }
s1_lab <- s1_labels("ggcorrplot", exs, explore_opts(coef = TRUE))
chk("AT35", "S3: ggcorrplot with Show numbers labels small pairs with the coefficient and a compact *, not a wide n label", length(s1_lab) > 0 && sum(grepl("\\*$", s1_lab)) >= 3L && !any(grepl("n=", s1_lab)) && any(grepl("Pairwise n for pairs marked", explore_note("ggcorrplot", exs))) && any(grepl("n = 25", explore_note("ggcorrplot", exs))), paste(c(s1_lab, explore_note("ggcorrplot", exs)), collapse = " | "))
s1_star <- s1_labels("ggcorrplot", exs, explore_opts(coef = FALSE))
chk("AT35", "S3: ggcorrplot without coefficient labels marks small pairs with * only, and the note lists the pairwise n", sum(s1_star == "*") >= 3L && !any(grepl("n=", s1_star)) && any(grepl("Pairwise n for pairs marked", explore_note("ggcorrplot", exs))), paste(s1_star, collapse = " | "))
s1_ok <- tryCatch({ s1_png("ggcorrplot", exs, explore_opts(coef = TRUE)); s1_png("complexheatmap", exs); s1_png("qgraph", exs); s1_png("circlize", exs); TRUE }, error = function(e) conditionMessage(e))
chk("AT35", "S1 (AT48): all four correlation views draw data that contains small pairs without error", isTRUE(s1_ok), as.character(s1_ok))
exn <- explore_prepare(ibm, c("Age", "Attrition"), y = "Attrition")
chk("AT35", "fewer than two numeric columns gives no matrix, and the title asks for more columns", is.null(exn$r) && grepl("at least two numeric", explore_title("ggcorrplot", exn)))
chk("AT35", "a takeaway title names the finding with its numbers (ggcorrplot, heatmap family)", grepl("move together \\(r = 0\\.77\\); 7 of 21 pairs reach", explore_title("ggcorrplot", ex)), explore_title("ggcorrplot", ex))
ex_y <- explore_prepare(ibm, c("MonthlyIncome", "Age", "TotalWorkingYears", "YearsAtCompany"), y = "MonthlyIncome")
chk("AT35", "when the numeric Y is selected the title leads with the column most related to Y", grepl("^TotalWorkingYears is the column most related to MonthlyIncome \\(r = 0\\.77\\)", explore_title("ggcorrplot", ex_y)), explore_title("ggcorrplot", ex_y))
chk("AT35", "network and chord titles count the pairs that reach the chosen cut-off, so the title follows the slider", grepl("of 21 pairs reach \\|r\\| of 0\\.60", explore_title("qgraph", ex, explore_opts(threshold = 0.6))) && grepl("reach \\|r\\| of 0\\.30", explore_title("circlize", ex, explore_opts(threshold = 0.3))))
chk("AT35", "every note starts with n, and says when rows were sampled", grepl("^n = 1,470 rows;", explore_note("qgraph", ex)[1]) && grepl("random sample of 11,760", explore_note("qgraph", exb)[1]), explore_note("qgraph", exb)[1])
pc <- explore_pairs_cols(ex, explore_opts(max_cols = 8L))
chk("AT35", "scatterplot matrix: at most 8 columns (Y first), at most 600 rows, coloured by the category Y with the focus level as the one accent", length(pc$cols) == 8 && pc$cols[1] == "Attrition" && nrow(pc$data) == 600L && identical(pc$colour, ".y_group") && pc$focus == "Yes" && grepl("pick fewer columns", explore_note("ggpairs", ex)[1]), paste(pc$cols, collapse = ","))
chk("AT35", "scatterplot matrix on a narrow screen keeps 4 columns", length(explore_pairs_cols(ex, explore_opts(max_cols = 4L))$cols) == 4)
for (k in KINDS) {
  f <- file.path(OUT, sprintf("v14_explore_unit_%s.png", k)); t0 <- Sys.time()
  op <- explore_opts(coef = TRUE, sig = TRUE, focus = "Yes", threshold = 0.3)
  r <- try({ grDevices::png(f, width = 900, height = round(900 * EXPLORE_KINDS[[k]]$aspect), res = 96); explore_draw(k, ex, op, title = explore_title(k, ex, op), caption = explore_note(k, ex, op)[1]); grDevices::dev.off() }, silent = TRUE)
  if (inherits(r, "try-error")) try(grDevices::dev.off(), silent = TRUE)
  chk("AT35", sprintf("%s draws to a PNG with its title and n caption (no error, a real image)", k), !inherits(r, "try-error") && file.exists(f) && file.size(f) > 15000, sprintf("%s bytes, %.1f s", file.size(f), as.numeric(Sys.time() - t0, units = "secs")))
}
f <- file.path(OUT, "v14_explore_unit_empty.png"); grDevices::png(f, width = 600, height = 400)
r <- try(explore_draw("qgraph", ex, explore_opts(threshold = 0.95)), silent = TRUE); grDevices::dev.off()
chk("AT35", "a cut-off that no pair reaches draws a plain message instead of an empty or broken plot", !inherits(r, "try-error") && file.size(f) > 2000)
chk("AT35", "a missing package gives a plain install note (ComplexHeatmap names Bioconductor, the others CRAN); installed views give none", grepl("BiocManager::install", explore_install_hint("ComplexHeatmap"), fixed = TRUE) && grepl("install.packages(\"qgraph\")", explore_install_hint("qgraph"), fixed = TRUE) && is.null(explore_missing("heatmap")) && is.null(explore_missing("qgraph")))
chk("AT35", "all five plot packages are in install.R (ComplexHeatmap is Bioconductor and noted there)", { il <- paste(readLines("install.R"), collapse = " "); all(vapply(c("ggcorrplot", "qgraph", "circlize", "GGally", "ggplot2"), grepl, logical(1), x = il, fixed = TRUE)) && grepl("ComplexHeatmap", il) && grepl("BiocManager", il) })

# ---------- Part 2: the app in a browser ----------
port <- httpuv::randomPort()
bg <- callr::r_bg(function(p) { shiny::runApp(".", port = p, launch.browser = FALSE) }, args = list(port), wd = getwd(), stderr = "test_output/v14_explore_app.log")
Sys.sleep(8); url <- paste0("http://localhost:", port)
on.exit(try(bg$kill(), silent = TRUE), add = TRUE)
view <- function(b, k) { js(b, sprintf("document.querySelector('#eda_plot_kind input[value=\"%s\"]').click()", k)); ui_wait_idle(b, 2) }
plot_ok <- function(b) {
  for (i in 1:40) { ok <- isTRUE(js(b, "(function(){ var i = document.querySelector('#eda_static_plot img'); return !!i && i.naturalWidth > 100 && i.naturalHeight > 100 && !document.getElementById('eda_static_plot').classList.contains('recalculating'); })()")); if (ok) return(TRUE); Sys.sleep(0.5) }
  FALSE }
for (cfg in list(list("desktop", 1366, 900, FALSE), list("phone", 390, 844, TRUE))) {
  tag <- cfg[[1]]; phone <- cfg[[4]]
  b <- ui_open(url, cfg[[2]], cfg[[3]], cfg[[4]]); load_sample(b, "ibm"); ui_wait_idle(b, 1.5)
  tab(b, "eda"); ui_wait_idle(b, 2)
  chk("AT35", sprintf("%s: the Explore tab shows a six-way view toggle (Heatmap first, selected) and each choice has a tooltip", tag), isTRUE(js(b, "(function(){ var l = Array.from(document.querySelectorAll('#eda_plot_kind label.radio-inline')); return l.length === 6 && l.every(function(e){ return !!e.getAttribute('data-gloss') && e.getBoundingClientRect().height >= 40; }) && document.querySelector('#eda_plot_kind input[value=heatmap]').checked; })()")))
  chk("AT35", sprintf("%s: the original interactive heatmap is still the default view", tag), isTRUE(js(b, "!!document.querySelector('#eda_cor_plot .plot-container') && document.getElementById('eda_static_plot').offsetParent === null")))
  for (k in KINDS) {
    t0 <- Sys.time(); view(b, k); ok <- plot_ok(b); secs <- as.numeric(Sys.time() - t0, units = "secs")
    r <- jsonlite::fromJSON(js(b, "(function(){ var img = document.querySelector('#eda_static_plot img'); var t = document.getElementById('eda_static_title_text'), n = document.getElementById('eda_static_note_text'), dl = document.getElementById('dl_eda_png'); var im = img ? img.getBoundingClientRect() : {width:0,right:0};
      return JSON.stringify({title: t ? t.innerText : '', note: n ? n.innerText : '', dl: !!dl && dl.offsetParent !== null && !!dl.getAttribute('data-gloss'), right: Math.max(im.right, n ? n.getBoundingClientRect().right : 0), vw: window.innerWidth, w: im.width, err: Array.from(document.querySelectorAll('.shiny-output-error')).filter(function(e){ return e.offsetParent !== null; }).map(function(e){ return e.id + ': ' + e.innerText.slice(0, 80); }).join(' | ') }); })()"))
    chk("AT35", sprintf("%s: %s renders an image in %.1f s with no error text", tag, k, secs), ok && !nzchar(r$err), r$err)
    chk("AT35", sprintf("%s: %s has a takeaway title, shows n, has a tooltip-carrying PNG button, and fits the screen width", tag, k), nchar(r$title) > 25 && grepl("n = [0-9,]+", r$note) && isTRUE(r$dl) && r$right <= r$vw + 1, sprintf("title: %s | note: %s | right %s of %s", substr(r$title, 1, 70), substr(r$note, 1, 40), round(r$right), r$vw))
    js(b, "document.querySelectorAll('.tooltip').forEach(function(t){ t.remove(); }); document.activeElement && document.activeElement.blur(); var c = document.querySelector('.gcard[data-gloss=corr_heatmap]'); window.scrollTo(0, c.getBoundingClientRect().top + window.scrollY - (window.innerWidth < 600 ? 150 : 130)); 1"); Sys.sleep(0.6)
    write_shot_png(file.path(SHOTS, sprintf("v14_explore_%s_%s.png", k, tag)), jsonlite::base64_dec(b$Page$captureScreenshot(format = "png")$data))
  }
  # options: ggcorrplot shape, threshold slider, layout
  view(b, "ggcorrplot"); js(b, "document.querySelector('#eda_gg_shape input[value=circle]').click(); document.getElementById('eda_gg_coef').click(); document.getElementById('eda_gg_sig').click(); 1"); ui_wait_idle(b, 2)
  chk("AT35", sprintf("%s: ggcorrplot options (circle, numbers, cross out) redraw the image without error", tag), plot_ok(b) && !nzchar(js(b, "Array.from(document.querySelectorAll('.shiny-output-error')).filter(function(e){return e.offsetParent!==null}).map(function(e){return e.id}).join(',')")))
  view(b, "qgraph"); t_a <- js(b, "document.getElementById('eda_static_title_text').innerText")
  js(b, "Shiny.setInputValue('eda_thr', 0.7, {priority:'event'}); 1"); ui_wait_idle(b, 2); t_b <- js(b, "document.getElementById('eda_static_title_text').innerText")
  chk("AT35", sprintf("%s: moving the cut-off slider changes the title count (%s -> %s)", tag, substr(t_a, nchar(t_a) - 28, nchar(t_a)), substr(t_b, nchar(t_b) - 28, nchar(t_b))), !identical(t_a, t_b) && grepl("0\\.70", t_b))
  js(b, "Shiny.setInputValue('eda_thr', 0.3, {priority:'event'}); 1"); ui_wait_idle(b, 1)
  # the Explore-tab tooltip audit for the new controls (the same rule as AT22)
  view(b, "ggcorrplot")
  aud <- jsonlite::fromJSON(js(b, "(function(){ var bad = []; document.querySelectorAll('#eda_plot_kind input, #eda_gg_shape input, #eda_gg_type input, #eda_gg_coef, #eda_gg_sig, #eda_cor_method input, #eda_cor_order input, #dl_eda_png').forEach(function(el){ if (el.offsetParent === null) return; var h = el.closest('[data-gloss]'); if (!h || !(h === el || h.matches('label, .shiny-input-container, .form-group'))) bad.push(el.id || el.value); }); return JSON.stringify({bad: bad}); })()"))
  chk("AT35", sprintf("%s: every new Explore control has its own glossary tooltip", tag), length(aud$bad) == 0, paste(aud$bad, collapse = ","))
  js(b, "document.querySelector('#eda_plot_kind input[value=ggpairs]').click(); 1"); ui_wait_idle(b, 2); plot_ok(b)
  if (phone) chk("AT35", "phone: the scatterplot matrix keeps 4 columns so it stays readable at 390 px", grepl("4 of [0-9]+ selected columns shown", js(b, "document.getElementById('eda_static_note_text').innerText")))
  else chk("AT35", "desktop: the scatterplot matrix shows 8 of the selected columns and says how to choose", grepl("8 of [0-9]+ selected columns shown; pick fewer", js(b, "document.getElementById('eda_static_note_text').innerText")))
  e <- attr(b, "errs")$list
  chk("AT35", sprintf("%s: no browser errors", tag), !length(e), paste(utils::head(e, 2), collapse = " / "))
  b$close()
}

# ---------- Part 3: the R Code tab records each view that was opened, and the script reproduces it ----------
IBMF <- normalizePath("data/WA_Fn-UseC_-HR-Employee-Attrition.csv"); RDIR <- normalizePath({ dir.create(file.path("test_output", "explore_repro"), showWarnings = FALSE, recursive = TRUE); file.path("test_output", "explore_repro") })
lines3 <- NULL
shiny::testServer(app_server, {
  session$setInputs(lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5, threshold = 0.5, include_probs = TRUE)
  session$setInputs(upload = data.frame(name = "ibm.csv", size = file.size(IBMF), type = "text/csv", datapath = IBMF, stringsAsFactors = FALSE))
  session$setInputs(y_var = "Attrition", event_level = "Yes", btn_go = 1)
  session$setInputs(tabs = "eda"); session$setInputs(eda_vars = c("Attrition", "Age", "MonthlyIncome", "TotalWorkingYears", "YearsAtCompany", "JobRole"), eda_filter_var = "", eda_cor_method = "pearson", eda_cor_order = "sorted", eda_dist_var = "Age", eda_dist_type = "hist", eda_pair_x = "Age", eda_pair_y = "MonthlyIncome", small_n = 30)
  session$setInputs(eda_plot_kind = "heatmap")
  chk("AT35", "server: the interactive heatmap view records no extra block in R Code", is.null(rv$eda_plots))
  session$setInputs(eda_plot_kind = "ggcorrplot", eda_gg_shape = "circle", eda_gg_type = "full", eda_gg_coef = TRUE, eda_gg_sig = TRUE)
  session$setInputs(eda_plot_kind = "qgraph", eda_thr = 0.4, eda_qg_layout = "circle")
  session$setInputs(eda_plot_kind = "complexheatmap"); session$setInputs(eda_plot_kind = "circlize", eda_thr = 0.35); session$setInputs(eda_plot_kind = "ggpairs")
  chk("AT35", "server: each opened view is remembered with its own settings", setequal(names(rv$eda_plots), c("ggcorrplot", "qgraph", "complexheatmap", "circlize", "ggpairs")) && identical(rv$eda_plots$ggcorrplot$opts$shape, "circle") && isTRUE(rv$eda_plots$ggcorrplot$opts$sig) && identical(rv$eda_plots$qgraph$opts$layout, "circle") && abs(rv$eda_plots$circlize$opts$threshold - 0.35) < 1e-9, paste(names(rv$eda_plots), collapse = ","))
  session$setInputs(tabs = "rcode")
  lines3 <<- rcode_lines()
})
txt3 <- paste(lines3, collapse = "\n")
chk("AT35", "R Code: one commented block per recorded view, with its settings and a PNG file name", all(vapply(KINDS, function(k) grepl(sprintf("# Explore view: %s", EXPLORE_KINDS[[k]]$label), txt3, fixed = TRUE) && grepl(sprintf("decision_tree_pro_explore_%s.png", k), txt3, fixed = TRUE), logical(1))) && grepl("shape = \"circle\", type = \"full\", coef = TRUE, sig = TRUE", txt3, fixed = TRUE) && grepl("layout = \"circle\"", txt3, fixed = TRUE))
pd3 <- utils::getParseData(parse(text = txt3, keep.source = TRUE))
chk("AT35", "R Code with the views parses and uses no R 4.1+ syntax", !any(pd3$token %in% c("PIPE", "PIPEBIND", "'\\\\'")))
chk("AT35", "R Code keeps the plot packages optional: they are not in the hard package check, and ComplexHeatmap is never installed with install.packages", !any(grepl("requireNamespace(p, quietly = TRUE)", lines3, fixed = TRUE) & grepl("ggcorrplot|qgraph|circlize|GGally|ComplexHeatmap", lines3)) && !any(grepl("install.packages(", lines3, fixed = TRUE) & grepl("ComplexHeatmap", lines3, fixed = TRUE)))
st3 <- grep("^# Step [0-9]+\\. ", lines3); ii <- which(grepl("^# Explore view:", lines3))
chk("AT35", "R Code order: the views come inside the Explore data step (after the EDA PDF, before the comparison record)", length(ii) == 5 && all(ii > grep("Explore data \\(full data\\)", lines3)[1]) && all(ii < grep("^# Step [0-9]+\\. Comparison record", lines3)))
wd3 <- file.path(RDIR, "run"); dir.create(wd3, showWarnings = FALSE); unlink(list.files(wd3, full.names = TRUE)); f3 <- file.path(RDIR, "explore_script.R"); writeLines(lines3, f3)
old3 <- setwd(wd3); t3 <- Sys.time(); st <- system2("Rscript", shQuote(normalizePath(f3)), env = paste0("DTP_DATA_FILE=", IBMF), stdout = "run.log", stderr = "run.log"); setwd(old3)
pngs <- file.path(wd3, sprintf("decision_tree_pro_explore_%s.png", KINDS))
chk("AT35", sprintf("R Code reproduction: the script runs with Rscript (exit 0, %.0f s) and writes a real PNG for each of the five views", as.numeric(Sys.time() - t3, units = "secs")), identical(as.integer(st), 0L) && all(file.exists(pngs)) && all(file.size(pngs[file.exists(pngs)]) > 15000), paste(utils::tail(readLines(file.path(wd3, "run.log")), 3), collapse = " / "))
write_results(file.path(OUT, "at_v14_explore_results.csv"))
cat(sprintf("\nv14 explore: %d checks, %d passed, %d failed\n", nrow(AT$res), sum(AT$res$pass), sum(!AT$res$pass)))
if (any(!AT$res$pass)) quit(status = 1)
