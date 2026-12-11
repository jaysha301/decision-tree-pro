# Decision Tree Pro: small UI helpers (cards, badges, n labels).

APP_VERSION <- "1.5.0"

fmt_n <- function(n) format(n, big.mark = ",", trim = TRUE)

n_badge <- function(n, cut = 30L) {
  if (is.null(n) || is.na(n)) return(NULL)
  htmltools::tagList(htmltools::tags$span(class = "nlab gtip", `data-gloss` = "n", `data-bs-title` = gloss("n"), tabindex = "0", paste0("n = ", fmt_n(n))),
    if (n < cut) htmltools::tags$span(class = "badge-small gtip", `data-gloss` = "small_n", `data-bs-title` = gloss("small_n"), tabindex = "0", paste0("n<", cut)))
}

# A card holding a chart or table, with a title and an (i) glossary icon.
gcard <- function(title, key, ..., class = NULL) {
  htmltools::tags$div(class = paste("card gcard", class), `data-gloss` = key,
    htmltools::tags$div(class = "card-header", htmltools::tags$span(class = "card-title-text", title), info(key)),
    htmltools::tags$div(class = "card-body", ...))
}

# Big primary button with a tooltip.
pbtn <- function(id, label, key, icon_chr = NULL, class = "btn-primary") {
  tip(shiny::actionButton(id, label = htmltools::tagList(if (!is.null(icon_chr)) htmltools::tags$span(class = "bico", `aria-hidden` = "true", icon_chr), label), class = paste("btn-lg-touch", class)), key)
}

# Inline SVG icons (no font needed, so they render on every system); currentColor follows the button text.
split_svg <- function() htmltools::HTML('<svg class="svg-ico" viewBox="0 0 16 16" width="16" height="16" aria-hidden="true" focusable="false"><path d="M8 1.5v5M8 6.5L3.5 11v3.5M8 6.5l4.5 4.5v3.5" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"/></svg>')
lock_svg <- function() htmltools::HTML('<svg class="svg-ico lock-svg" viewBox="0 0 16 16" width="13" height="13" aria-hidden="true" focusable="false"><rect x="3" y="7" width="10" height="7.5" rx="1.5" fill="currentColor"/><path d="M5.2 7V5a2.8 2.8 0 0 1 5.6 0v2" fill="none" stroke="currentColor" stroke-width="1.6"/></svg>')

sbtn <- function(id, label, key, class = "btn-outline-primary") pbtn(id, label, key, NULL, class)

# Wrap an input so the whole control carries a tooltip.
tinput <- function(input_tag, key) tip(input_tag, key)

friendly_msg <- function(e) {
  m <- conditionMessage(e)
  m <- sub("^Error in [^:]*: ", "", m)
  if (nchar(m) > 220 || grepl("subscript|non-numeric|object '|argument of length", m)) m <- "Something in this step could not be computed with the current data and settings. Try other settings or columns."
  m
}
