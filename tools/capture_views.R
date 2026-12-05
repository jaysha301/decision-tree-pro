# Capture comparable viewport screenshots of the main views (desktop 1366x768 and phone 390x844).
#   Rscript tools/capture_views.R <app_dir> <out_dir> <prefix>
# Used for the v1.3 before/after set. Loads the default IBM sample, runs Go, then visits each tab.
args <- commandArgs(TRUE); app_dir <- args[1]; out <- args[2]; prefix <- args[3]
dir.create(out, showWarnings = FALSE, recursive = TRUE)
source("tests/ui_helpers_chromote.R")
port_free <- function(p) tryCatch({ close(serverSocket(p)); TRUE }, error = function(e) FALSE)
port <- 8850 + sample(0:40, 1); while (!port_free(port)) port <- 8850 + sample(0:40, 1)
log <- tempfile(fileext = ".log")
system2("Rscript", c("-e", shQuote(sprintf("shiny::runApp('%s', port=%d, launch.browser=FALSE)", app_dir, port))), wait = FALSE, stdout = log, stderr = log)
url <- sprintf("http://localhost:%d", port)
for (i in 1:80) { ok <- tryCatch({ suppressWarnings(readLines(url, n = 1)); TRUE }, error = function(e) FALSE); if (ok) break; Sys.sleep(0.5) }
stop_server <- function(...) system(sprintf("pkill -f 'port=%d,'", port)); g <- new.env(); reg.finalizer(g, stop_server, onexit = TRUE)
vshot <- function(b, name) { js(b, "document.querySelectorAll('.tooltip').forEach(function(t){ t.remove(); }); 1"); img <- b$Page$captureScreenshot(format = "png"); writeBin(jsonlite::base64_dec(img$data), file.path(out, paste0(prefix, name, ".png"))) }
tabs <- c("data", "partition", "tree", "report", "score", "model", "hier", "eda", "rcode", "help")
run <- function(w, h, mobile, tagname) {
  b <- ui_open(url, w, h, mobile = mobile); ui_wait_idle(b, 3)
  tab(b, "tree"); click(b, "btn_go"); ui_wait_idle(b, 3)
  for (t in tabs) {
    has <- isTRUE(js(b, sprintf("!!document.querySelector('a[data-value=\"%s\"]')", t))); if (!has) next
    tab(b, t); ui_wait_idle(b, 1.5); js(b, "window.scrollTo({top: 0, behavior: 'instant'}); 1"); Sys.sleep(0.5)
    vshot(b, paste0(tagname, "_", t))
    if (t == "tree") { js(b, "var e = document.querySelector('.tree-scroll'); if (e) e.scrollIntoView({block: 'center', behavior: 'instant'}); 1"); Sys.sleep(0.6); vshot(b, paste0(tagname, "_tree_canvas")) }
  }
  b$close()
}
run(1366, 768, FALSE, "1366"); run(390, 844, TRUE, "phone390")
stop_server(); cat("done\n")
