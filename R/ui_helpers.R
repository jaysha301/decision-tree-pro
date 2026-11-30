# Decision Tree Pro: small UI helpers (cards, badges, n labels).

APP_VERSION <- "1.2.0"

fmt_n <- function(n) format(n, big.mark = ",", trim = TRUE)

n_badge <- function(n) {
  if (is.null(n) || is.na(n)) return(NULL)
  htmltools::tagList(htmltools::tags$span(class = "nlab gtip", `data-gloss` = "n", `data-bs-title` = gloss("n"), tabindex = "0", paste0("n = ", fmt_n(n))),
    if (n < 30) htmltools::tags$span(class = "badge-small gtip", `data-gloss` = "small_n", `data-bs-title` = gloss("small_n"), tabindex = "0", "n<30"))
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

sbtn <- function(id, label, key, class = "btn-outline-primary") pbtn(id, label, key, NULL, class)

# Wrap an input so the whole control carries a tooltip.
tinput <- function(input_tag, key) tip(input_tag, key)

friendly_msg <- function(e) {
  m <- conditionMessage(e)
  m <- sub("^Error in [^:]*: ", "", m)
  if (nchar(m) > 220 || grepl("subscript|non-numeric|object '|argument of length", m)) m <- "Something in this step could not be computed with the current data and settings. Try other settings or columns."
  m
}
