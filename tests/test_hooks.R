# Test-only hooks. Source this in the test process that launches the app; it is never part of the app or the single file.
# Holds toasts on screen while a test measures them: when the page sets the Shiny input dtp_hold_toasts to TRUE,
# shiny::showNotification is called with duration = NULL (stays until closed). Production code has no such switch.
local({
  ns <- asNamespace("shiny"); orig <- get("showNotification", envir = ns)
  held <- function() {
    s <- shiny::getDefaultReactiveDomain()
    !is.null(s) && isTRUE(tryCatch(shiny::isolate(s$input$dtp_hold_toasts), error = function(e) FALSE))
  }
  wrapped <- function(ui, action = NULL, duration = 5, ...) { if (held()) duration <- NULL; orig(ui, action = action, duration = duration, ...) }
  unlockBinding("showNotification", ns); assign("showNotification", wrapped, envir = ns); lockBinding("showNotification", ns)
})
