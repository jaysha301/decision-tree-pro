# Headless-browser helpers (chromote) for the UI acceptance checks and screenshots.
suppressMessages(library(chromote))
Sys.setenv(CHROMOTE_CHROME = Sys.getenv("CHROMOTE_CHROME", unset = Sys.which("google-chrome")))
ui_open <- function(url, width = 1366, height = 768, mobile = FALSE) {
  b <- ChromoteSession$new(width = width, height = height, mobile = mobile)
  b$Runtime$enable()
  errs <- new.env(); errs$list <- character(0)
  b$Runtime$exceptionThrown(callback = function(m) errs$list <- c(errs$list, paste(m$exceptionDetails$text, m$exceptionDetails$exception$description, m$exceptionDetails$url, m$exceptionDetails$lineNumber)), wait_ = FALSE)
  b$Page$navigate(url); b$Page$loadEventFired(wait_ = TRUE)
  attr(b, "errs") <- errs
  ui_wait_idle(b, 8)
  b
}
js <- function(b, code) b$Runtime$evaluate(code, returnByValue = TRUE, awaitPromise = TRUE)$result$value
ui_wait_idle <- function(b, min_s = 1, max_s = 60) {
  Sys.sleep(min_s); t0 <- Sys.time()
  while (as.numeric(Sys.time() - t0, units = "secs") < max_s) {
    busy <- js(b, "document.documentElement.classList.contains('shiny-busy') || Array.from(document.querySelectorAll('.recalculating')).some(e=>e.offsetParent!==null)")
    if (isFALSE(busy)) { Sys.sleep(0.4); if (isFALSE(js(b, "document.documentElement.classList.contains('shiny-busy')"))) return(invisible(TRUE)) }
    Sys.sleep(0.3)
  }
  invisible(FALSE)
}
set_input <- function(b, id, value) { js(b, sprintf("Shiny.setInputValue('%s', %s, {priority:'event'})", id, jsonlite::toJSON(value, auto_unbox = TRUE))); ui_wait_idle(b) }
click <- function(b, id) { js(b, sprintf("document.getElementById('%s').click()", id)); ui_wait_idle(b) }
tab <- function(b, value) { js(b, sprintf("document.querySelector('a[data-value=\"%s\"]').click()", value)); ui_wait_idle(b, 1.5) }
shot <- function(b, file) invisible(capture.output(b$screenshot(file, selector = "html", cliprect = NULL, show = FALSE)))
load_sample <- function(b, key) { js(b, sprintf("var s=$('#sample')[0].selectize; s.setValue('%s');", key)); ui_wait_idle(b); click(b, "load_sample"); ui_wait_idle(b, 2) }

# Write a PNG, but never replace a good committed frame with a nearly empty capture
# (the phone Fit shot was a 3,390-byte blank card when taken too early).
write_shot_png <- function(path, raw) {
  if (file.exists(path) && length(raw) < 8000 && isTRUE(file.size(path) >= 8000)) {
    message("keeping existing screenshot ", basename(path), " (new capture ", length(raw), " bytes looks empty)")
    return(invisible(FALSE))
  }
  writeBin(raw, path)
  invisible(TRUE)
}

# Wait until a tree node has been painted with a real size.
wait_tree_painted <- function(b, tries = 25, pause = 0.2) {
  for (i in seq_len(tries)) {
    ok <- tryCatch(isTRUE(js(b, "(function(){ var n = document.querySelector('.tree-root .nbox[data-node]'); if (!n) return false; var r = n.getBoundingClientRect(); return r.width > 40 && r.height > 20; })()")), error = function(e) FALSE)
    if (isTRUE(ok)) { Sys.sleep(0.25); return(TRUE) }
    Sys.sleep(pause)
  }
  FALSE
}

