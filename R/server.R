# Decision Tree Pro: server logic.

NAVY <- "#1F3A5F"; GREY <- "#9AA0A6"; MUTED <- "#5F6368"; LIGHT <- "#D0D4D9"
SET_COLORS <- c(Training = "#1F3A5F", Validation = "#7A8CA3", Test = "#5F6368")
CLASS_COLORS <- c("#1F3A5F", "#9AA0A6", "#5B7FA6", "#C9CED6", "#33475B", "#7A8CA3", "#B0B7C3", "#46607F")

sl_layout <- function(p, ...) {
  plotly::layout(p, paper_bgcolor = "#FFFFFF", plot_bgcolor = "#FFFFFF", font = list(color = "#1E2A38", size = 12, family = "Inter, -apple-system, Segoe UI, Roboto, Helvetica Neue, Arial, sans-serif"), hoverlabel = list(bgcolor = "#FFFFFF", bordercolor = "#C3CCD8", font = list(color = "#1E2A38")),
                 margin = list(l = 50, r = 10, t = 40, b = 40), ...) %>%
    plotly::config(displaylogo = FALSE, displayModeBar = "hover", modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"), toImageButtonOptions = list(format = "png"))
}
axis_sl <- function(title, ...) list(title = title, gridcolor = "#EEF0F2", zerolinecolor = LIGHT, linecolor = GREY, ...)

# Local RNG seed: the global random stream is restored afterwards.
with_local_seed <- function(seed, expr) {
  g <- globalenv(); had <- exists(".Random.seed", envir = g, inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = g) else NULL
  on.exit(if (had) assign(".Random.seed", old, envir = g) else if (exists(".Random.seed", envir = g, inherits = FALSE)) rm(".Random.seed", envir = g))
  set.seed(seed); expr
}
# Leaf whose column [x0, x1) contains x (0-1 axis of the partition graph).
leaf_at_x <- function(d, x) {
  x <- suppressWarnings(as.numeric(x)); if (!length(x) || is.na(x) || !nrow(d)) return(NULL)
  d$leaf[findInterval(min(max(x, 0), 1), c(0, d$x1), rightmost.closed = TRUE, all.inside = TRUE)]
}
LEAF_CLICK_JS <- "function(el){ if (el._dtpLeafClick) return; el._dtpLeafClick = true;
  el.addEventListener('click', function(e){ var fl = el._fullLayout; if (!fl || !fl.xaxis || !window.Shiny) return;
    var xa = fl.xaxis, ya = fl.yaxis, r = el.getBoundingClientRect();
    var px = e.clientX - r.left - xa._offset, py = e.clientY - r.top - ya._offset;
    if (px < 0 || px > xa._length || py < 0 || py > ya._length) return;
    Shiny.setInputValue('leaf_click_x', xa.p2l(px), {priority: 'event'}); }); }"
# Metric tables: plain row labels, each with its own glossary tooltip on the label cell.
metric_dt <- function(df) {
  DT::datatable(df, container = dt_container(names(df)), rownames = FALSE, selection = "none", options = list(dom = "t", ordering = FALSE, pageLength = 20,
    rowCallback = DT::JS(sprintf("function(row, data){ var g = %s; var k = g[data[0]]; if(k){ $('td:eq(0)', row).attr('data-gloss', k[0]).attr('data-bs-title', k[1]).addClass('gtip'); } }",
      jsonlite::toJSON(stats::setNames(lapply(unique(df$Metric), function(m) c(col_key(m), gloss_or_blank(col_key(m)))), unique(df$Metric)), auto_unbox = FALSE)))), class = "compact")
}

dt_opts <- function(df, page = 10, ..., data_cols = character(0)) {
  DT::datatable(df, container = dt_container(names(df), data_cols), rownames = FALSE, selection = "none",
                options = list(pageLength = page, scrollX = TRUE, dom = "tip", ...), class = "compact stripe")
}

app_server <- function(input, output, session) {
  rv <- shiny::reactiveValues(raw = NULL, spec = NULL, name = NULL, notes = character(0), levels = list(), preset_y = NULL,
                              part = list(mode = "random", test = 30, valid = 0, seed = 1, strat = TRUE, col = NULL, k = 5),
                              tree = NULL, algo = "partition", algo_states = list(), undo = list(), redo = list(), sel = "1", go = NULL, tv = NULL, prof = NULL,
                              scen = NULL, score = NULL, test_reads = 0L,
                              src = NULL, dlog = list(), tlog = list(), bulk_undo = NULL, spec_rev = 0L, order_open = NULL, score_meta = NULL, tv_vars = NULL, runlog = list(), run_seq = 0L)

  notify_err <- function(e) shiny::showNotification(friendly_msg(e), type = "error", duration = 6)
  toast_secs <- function(default) default   # toasts always time out (a test-only hold lives in tests/test_hooks.R, not in the app)

  # ---------- data loading ----------
  load_df <- function(df, name, preset = NULL, key = NULL) {
    rv$project_signature <- NULL; rv$project_indices <- NULL   # a newly loaded dataset drops any restored project split
    df <- clean_columns(df)
    spec <- detect_column_types(df)
    lv <- list()
    if (!is.null(preset)) {
      spec <- spec_preset_types(spec, preset$types)
      if (!is.null(preset$levels)) lv <- preset$levels
    }
    ych <- spec$column[spec$assigned != "Excluded"]
    ysel <- if (!is.null(preset) && preset$y %in% ych) preset$y else utils::tail(ych, 1)
    spec <- spec_set_y(spec, ysel)
    rv$raw <- df; rv$spec <- spec; rv$name <- name; rv$notes <- attr(df, "notes"); rv$levels <- lv
    rv$src <- list(kind = if (is.null(preset)) "upload" else "sample", file = if (is.null(preset)) name else preset$file, label = name,
                   types = if (is.null(preset)) list() else preset$types, levels = lv)
    rv$dlog <- list(list(title = paste0("Outcome: Y = ", ysel), code = sprintf("spec <- spec_set_y(spec, %s)", rc_lit(ysel))))
    rl_clear(rv)   # a new dataset starts a new R Code session log (AT40)
    rv$bulk_undo <- NULL; rv$order_open <- NULL
    rv$preset_y <- ysel
    shiny::updateSelectInput(session, "y_var", choices = ych, selected = ysel)
    shiny::updateSelectInput(session, "part_col", choices = c("(choose)" = "", spec$column))
    session$sendCustomMessage("dtp_dataset", list(key = key %||% "", rows = nrow(df), cols = ncol(df)))   # tick on the built-in dataset card (v2.0)
  }
  shiny::observeEvent(input$load_sample, {
    s <- SAMPLES[[input$sample %||% "ibm"]]
    if (is.null(s)) return()
    tryCatch(load_df(read_data_file(sample_path(s$file)), s$label, s, input$sample %||% "ibm"), error = notify_err)
  }, ignoreNULL = FALSE)
  # v2.0 landing screen: a built-in dataset card loads its sample at once (same path as Load sample).
  shiny::observeEvent(input$sample_pick, {
    key <- input$sample_pick; s <- SAMPLES[[key]]
    if (is.null(s)) return()
    shiny::updateSelectInput(session, "sample", selected = key)
    tryCatch(load_df(read_data_file(sample_path(s$file)), s$label, s, key), error = notify_err)
  })
  shiny::observeEvent(input$upload, {
    f <- input$upload
    if (f$size > 50 * 1024^2) { shiny::showNotification("Files over 50 MB are not supported.", type = "error"); return() }
    tryCatch(load_df(read_data_file(f$datapath, f$name), f$name), error = notify_err)
  })

  output$data_notes <- shiny::renderUI({
    shiny::req(rv$raw)
    htmltools::tags$div(class = "notes", htmltools::tags$p(htmltools::tags$b(rv$name), ": ", fmt_n(nrow(rv$raw)), " rows, ", ncol(rv$raw), " columns ", n_badge(nrow(rv$raw), sn())),
      if (nrow(rv$raw) > 2e5 || ncol(rv$raw) > 100) htmltools::tags$p(class = "warn", "Large file: over 200k rows or 100 columns may be slow."),
      lapply(rv$notes, function(x) htmltools::tags$p(class = "note", x)))
  })

  # Y selection marks the role.
  shiny::observeEvent(input$y_var, {
    shiny::req(rv$spec, input$y_var)
    if (isTRUE(rv$project_loading)) return()
    sp <- spec_set_y(rv$spec, input$y_var)
    if (!identical(sp$role, rv$spec$role)) { rv$spec <- sp; dlog_add(paste0("Outcome: Y = ", input$y_var), sprintf("spec <- spec_set_y(spec, %s)", rc_lit(input$y_var))) }
  })
  dlog_add <- function(title, code) rv$dlog <- c(rv$dlog, list(list(title = title, code = code)))

  shiny::observeEvent(input$spec_edit, {
    e <- input$spec_edit; if (is.na(match(e$col, rv$spec$column))) return()
    fn <- if (e$field == "type") "spec_set_type" else "spec_set_role"
    sp <- do.call(fn, list(rv$spec, e$col, e$value, input$y_var))
    if (!is.null(attr(sp, "msg"))) { if (!identical(e$col, input$y_var) || e$field == "type") shiny::showNotification(attr(sp, "msg"), type = "warning"); rv$spec_rev <- rv$spec_rev + 1L; return() }
    rv$spec <- sp
    dlog_add(sprintf("%s of %s set to %s", if (e$field == "type") "Modeling type" else "Role", e$col, e$value),
             sprintf("spec <- %s(spec, %s, %s, y_var = %s)", fn, rc_lit(e$col), rc_lit(e$value), rc_lit(input$y_var)))
  })

  # ---------- v1.3 bulk edits (AT26) ----------
  shiny::observeEvent(input$bulk_apply, {
    e <- input$bulk_apply; cols <- intersect(unlist(e$cols), rv$spec$column); field <- if (identical(e$field, "type")) "type" else "role"
    if (!length(cols)) { shiny::showNotification("Select one or more rows first (tick the boxes on the left).", type = "warning"); return() }
    old <- rv$spec; sp <- spec_bulk(old, cols, field, e$value, input$y_var); ch <- attr(sp, "changed"); sk <- attr(sp, "skipped")
    attr(sp, "changed") <- NULL; attr(sp, "skipped") <- NULL
    if (length(ch)) {
      rv$bulk_undo <- list(spec = old, cols = ch, field = field, value = e$value)
      rv$spec <- sp
      dlog_add(sprintf("Bulk edit: %s = %s for %d selected column%s (%d changed)", if (field == "type") "Assigned type" else "Role", e$value, length(cols), if (length(cols) == 1) "" else "s", length(ch)),
               sprintf("spec <- spec_bulk(spec, %s, %s, %s, y_var = %s)", rc_lit(cols), rc_lit(field), rc_lit(e$value), rc_lit(input$y_var)))
    } else rv$spec_rev <- rv$spec_rev + 1L
    shiny::showNotification(sprintf("%s set to %s for %d of %d selected column%s.%s", if (field == "type") "Assigned type" else "Role", e$value, length(ch), length(cols), if (length(cols) == 1) "" else "s",
      if (length(sk)) sprintf(" Skipped %d (%s): %s.", length(sk), "Y or a constant column, or no modeling type", paste(utils::head(sk, 6), collapse = ", ")) else ""), type = if (length(sk)) "warning" else "message", id = "bulk_note", duration = toast_secs(3))
  })
  shiny::observeEvent(input$bulk_undo, {
    u <- rv$bulk_undo; if (is.null(u)) return()
    cur <- rv$spec; i <- match(u$cols, u$spec$column)
    a <- stats::setNames(u$spec$assigned[i], u$cols); r <- stats::setNames(u$spec$role[i], u$cols)
    rv$spec <- spec_restore(cur, as.list(a), as.list(r)); rv$bulk_undo <- NULL
    dlog_add(sprintf("Undo the last bulk edit (%d column%s back)", length(u$cols), if (length(u$cols) == 1) "" else "s"),
             sprintf("spec <- spec_restore(spec, assigned = %s, role = %s)", rc_lit(as.list(a)), rc_lit(as.list(r))))
    shiny::showNotification(sprintf("Undone: %d column%s restored.", length(u$cols), if (length(u$cols) == 1) "" else "s"), type = "message", id = "bulk_note", duration = toast_secs(3))
  })
  output$bulk_undo_ui <- shiny::renderUI({
    u <- rv$bulk_undo
    if (is.null(u)) return(NULL)
    htmltools::tags$button(id = "bulk_undo_btn", type = "button", class = "btn btn-outline-primary btn-sm bulk-undo gtip", `data-gloss` = "bulk_undo", `data-bs-title` = gloss("bulk_undo"),
      onclick = "Shiny.setInputValue('bulk_undo', Math.random(), {priority: 'event'})",
      htmltools::HTML("&#8630;"), sprintf(" Undo (%d)", length(u$cols)))
  })

  # Column roles table: a checkbox per row for bulk edits (AT26) and an inline ordinal order control (AT28).
  ord_levels <- function(col) { p <- prep(); if (!inherits(p, "prep_error") && !is.null(p$levels[[col]])) return(p$levels[[col]]); rv$levels[[col]] %||% default_levels(rv$raw[[col]]) }
  output$spec_table <- shiny::renderUI({
    shiny::req(rv$spec); rv$spec_rev
    sp <- rv$spec; oo <- rv$order_open
    opt <- function(choices, sel) lapply(choices, function(ch) htmltools::tags$option(value = ch, selected = if (identical(ch, sel)) NA else NULL, ch))
    rows <- lapply(seq_len(nrow(sp)), function(i) {
      isY <- sp$column[i] == input$y_var; col <- sp$column[i]; isOrd <- sp$assigned[i] == "Ordinal"
      ord_ui <- if (isOrd) { lv <- ord_levels(col); pv <- if (length(lv) > 4) paste(c(utils::head(lv, 3), "\u2026", utils::tail(lv, 1)), collapse = " < ") else paste(lv, collapse = " < ")
        htmltools::tags$div(class = "ord-inline",
          htmltools::tags$button(type = "button", class = paste("btn btn-sm ord-open gtip", if (identical(oo, col)) "btn-primary" else "btn-outline-primary"), `data-col` = col,
            `aria-expanded` = if (identical(oo, col)) "true" else "false", `aria-label` = paste("Set the order of", col), `data-gloss` = "set_order", `data-bs-title` = gloss("set_order"), "Set order"),
          htmltools::tags$span(class = "ord-preview gtip", tabindex = "0", `data-gloss` = "level_order", `data-bs-title` = gloss("level_order"), title = paste(lv, collapse = " < "), `data-order` = paste(lv, collapse = " < "), pv)) }
      tr <- htmltools::tags$tr(class = paste(c(if (isY) "is-y", "spec-row"), collapse = " "), `data-col` = col,
        htmltools::tags$td(class = "sel-cell", htmltools::tags$input(type = "checkbox", class = "form-check-input row-check gtip", `data-col` = col, `aria-label` = paste("Select", col),
          `data-gloss` = "bulk_select", `data-bs-title` = gloss("bulk_select"))),
        htmltools::tags$td(class = "col-name", col), htmltools::tags$td(class = "col-detected", sp$detected[i]),
        htmltools::tags$td(class = "type-cell", htmltools::tags$select(class = "form-select form-select-sm spec-sel gtip", `data-col` = col, `data-field` = "type",
          `data-gloss` = "modeling_type", `data-bs-title` = gloss("modeling_type"), `aria-label` = paste("Modeling type for", col),
          opt(c(MODEL_TYPES, "Excluded"), sp$assigned[i])), ord_ui),
        htmltools::tags$td(if (isY) htmltools::tags$span(class = "role-y", "Y") else htmltools::tags$select(class = "form-select form-select-sm spec-sel gtip", `data-col` = col, `data-field` = "role",
          `data-gloss` = "role", `data-bs-title` = gloss("role"), `aria-label` = paste("Role for", col), opt(c("X", "Validation", "Ignore"), sp$role[i]))),
        htmltools::tags$td(class = "num", sp$distinct[i]), htmltools::tags$td(class = "num", sp$pct_missing[i]),
        htmltools::tags$td(if (nzchar(sp$flags[i])) htmltools::tags$span(class = "flag", sp$flags[i])))
      if (!(isOrd && identical(oo, col))) return(tr)
      lv <- ord_levels(col)
      ed <- htmltools::tags$tr(class = "order-row", htmltools::tags$td(colspan = 8,
        htmltools::tags$div(class = "order-editor", id = "order-editor", `data-col` = col, role = "group", `aria-label` = paste("Order of", col),
          htmltools::tags$div(class = "order-head", htmltools::tags$b(paste("Order of", col)), htmltools::tags$span(class = "note", " lowest first; drag a level or use the arrows")),
          htmltools::tags$ol(class = "order-list", lapply(seq_along(lv), function(k) htmltools::tags$li(class = "ord-item", `data-level` = lv[k],
            htmltools::tags$span(class = "ord-grip gtip", `data-gloss` = "drag_level", `data-bs-title` = gloss("drag_level"), `aria-hidden` = "true", "\u2630"),
            htmltools::tags$span(class = "ord-rank", k), htmltools::tags$span(class = "ord-label", lv[k]),
            htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-primary lvl-move gtip", `data-col` = col, `data-idx` = k, `data-dir` = "up", disabled = if (k == 1) "disabled",
              `data-gloss` = "level_order", `data-bs-title` = gloss("level_order"), `aria-label` = paste("Move", lv[k], "up"), "\u25b2"),
            htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-primary lvl-move gtip", `data-col` = col, `data-idx` = k, `data-dir` = "down", disabled = if (k == length(lv)) "disabled",
              `data-gloss` = "level_order", `data-bs-title` = gloss("level_order"), `aria-label` = paste("Move", lv[k], "down"), "\u25bc")))),
          htmltools::tags$div(class = "order-foot",
            htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-primary lvl-reset gtip", `data-col` = col, `data-gloss` = "order_reset", `data-bs-title` = gloss("order_reset"), "Reset to natural order"),
            htmltools::tags$button(type = "button", class = "btn btn-sm btn-primary ord-open gtip", `data-col` = col, `data-gloss` = "set_order", `data-bs-title` = gloss("set_order"), "Done")))))
      htmltools::tagList(tr, ed)
    })
    hdr <- function(txt, key, cls = NULL) htmltools::tags$th(class = paste(c("gtip", cls), collapse = " "), `data-gloss` = key, `data-bs-title` = gloss(key), txt)
    htmltools::tags$div(class = "spec-wrap", htmltools::tags$table(class = "table table-sm spec-table", id = "spec-table",
      htmltools::tags$thead(htmltools::tags$tr(
        htmltools::tags$th(class = "sel-cell gtip", `data-gloss` = "bulk_select_all", `data-bs-title` = gloss("bulk_select_all"),
          htmltools::tags$input(type = "checkbox", id = "spec_check_all", class = "form-check-input gtip", `aria-label` = "Select all rows", `data-gloss` = "bulk_select_all", `data-bs-title` = gloss("bulk_select_all"))),
        hdr("Column", "data_column"), hdr("Detected", "modeling_type", "col-detected"), hdr("Assigned type", "modeling_type"),
        hdr("Role", "role"), hdr("Distinct", "distinct", "num"), hdr("% missing", "pct_missing", "num"), hdr("Flags", "flags"))),
      htmltools::tags$tbody(rows)))
  })
  shiny::observeEvent(input$order_open, { c1 <- input$order_open$col; rv$order_open <- if (identical(rv$order_open, c1) || !nzchar(c1 %||% "")) NULL else c1 })
  set_order <- function(col, lv, title) {
    l <- rv$levels; l[[col]] <- lv; rv$levels <- l
    dlog_add(title, sprintf("levels_map[[%s]] <- %s", rc_lit(col), rc_lit(lv)))
  }
  shiny::observeEvent(input$lvl_set, {
    e <- input$lvl_set; col <- e$col; new <- as.character(unlist(e$order)); cur <- ord_levels(col)
    if (!setequal(new, cur) || length(new) != length(cur) || identical(new, cur)) return()
    set_order(col, new, sprintf("Order of %s (drag and drop): %s", col, paste(new, collapse = " < ")))
  })
  shiny::observeEvent(input$lvl_reset, {
    col <- input$lvl_reset$col; pre <- rv$src$levels[[col]]   # a sample's preset order is its natural order; otherwise sorted
    if (identical(rv$levels[[col]], pre)) return()
    l <- rv$levels; l[col] <- list(pre); if (is.null(pre)) l[[col]] <- NULL; rv$levels <- l
    dlog_add(sprintf("Order of %s reset to the natural order", col), sprintf("levels_map[[%s]] <- %s", rc_lit(col), if (is.null(pre)) "NULL" else rc_lit(pre)))
  })

  output$preview <- DT::renderDT({ shiny::req(rv$raw); dt_opts(utils::head(rv$raw, 100), 8, data_cols = names(rv$raw)) })

  # ---------- modeling frame ----------
  prep <- shiny::reactive({
    shiny::req(rv$raw, rv$spec, input$y_var)
    shiny::req(input$y_var %in% names(rv$raw))
    tryCatch(prepare_model_data(rv$raw, rv$spec, input$y_var, rv$levels, lump = isTRUE(input$lump)), error = function(e) structure(list(msg = friendly_msg(e)), class = "prep_error"))
  })
  prep_ok <- shiny::reactive({ p <- prep(); shiny::validate(shiny::need(!inherits(p, "prep_error"), if (inherits(p, "prep_error")) p$msg else "")); p })

  output$y_type_line <- shiny::renderUI({
    p <- prep(); if (inherits(p, "prep_error")) return(htmltools::tags$p(class = "warn", p$msg))
    htmltools::tags$p(class = "note", sprintf("Y is %s, so the app grows a %s tree. ", p$y_type, p$tree_type),
      if (p$dropped_missing_y) sprintf("%d row(s) with a missing Y were dropped.", p$dropped_missing_y), lapply(setdiff(p$notes, sprintf("%d row(s) with a missing Y were dropped.", p$dropped_missing_y)), htmltools::tags$span))
  })

  shiny::observe({
    p <- prep(); if (inherits(p, "prep_error")) return()
    if (p$tree_type == "classification") {
      lv <- p$levels[[p$y]]; ev <- shiny::isolate(input$event_level)
      shiny::updateSelectInput(session, "event_level", choices = lv, selected = if (!is.null(ev) && ev %in% lv) ev else default_event(p$data[[p$y]]))
    } else shiny::updateSelectInput(session, "event_level", choices = character(0))
    crit <- if (p$tree_type == "regression") c("LogWorth" = "logworth", "SS" = "ss") else c("LogWorth" = "logworth", "G^2 (entropy)" = "entropy", "Gini" = "gini")
    shiny::updateSelectInput(session, "criterion", choices = crit, selected = if (isTRUE(shiny::isolate(input$criterion) %in% crit)) shiny::isolate(input$criterion) else "logworth")
  })

  shiny::observeEvent(input$lvl_move, {
    e <- input$lvl_move; lv <- ord_levels(e$col); i <- as.integer(e$idx); j <- if (e$dir == "up") i - 1 else i + 1
    if (is.na(i) || j < 1 || j > length(lv)) return()
    lv[c(i, j)] <- lv[c(j, i)]
    set_order(e$col, lv, sprintf("Order of %s (arrow): %s", e$col, paste(lv, collapse = " < ")))
  })

  # ---------- partition ----------
  shiny::observeEvent(input$apply_part, {
    newp <- list(mode = input$part_mode, test = input$test_pct, valid = if (isTRUE(input$add_valid)) input$valid_pct else 0,
                 seed = max(1, round(input$seed %||% 1)), strat = isTRUE(input$stratify), col = input$part_col, k = min(10, max(3, round(input$kfold %||% 5))))
    if (!is.null(rv$tree) && n_splits(rv$tree) > 0) {
      rv$pending_part <- newp
      shiny::showModal(shiny::modalDialog(title = "Apply the new partition?", "This re-draws the sets and resets the tree to a single node.",
        footer = htmltools::tagList(tip(shiny::modalButton("Cancel"), "cancel"), tip(shiny::actionButton("confirm_part", "Apply and reset the tree", class = "btn-primary btn-lg-touch"), "apply_partition"))))
    } else rv$part <- newp
  })
  shiny::observeEvent(input$confirm_part, { shiny::removeModal(); rv$part <- rv$pending_part })
  shiny::observeEvent(input$kfold, { p <- rv$part; p$k <- min(10, max(3, round(input$kfold %||% 5))); rv$part <- p }, ignoreInit = TRUE)

  part <- shiny::reactive({
    p <- prep_ok(); s <- rv$part
    y <- p$data[[p$y]]
    sig <- list(raw = rv$raw, spec = rv$spec, levels = rv$levels, y = input$y_var, lump = input$lump, part = s)
    if (!is.null(rv$project_indices) && identical(rv$project_signature, sig)) {
      z <- rep(NA_character_, nrow(p$data)); for (k in names(rv$project_indices)) z[rv$project_indices[[k]]] <- k
      if (!anyNA(z)) return(factor(z, levels = SET_NAMES))
    }
    if (s$mode == "off") return(factor(rep("Training", nrow(p$data)), levels = SET_NAMES))
    if (s$mode == "column") {
      shiny::validate(shiny::need(nzchar(s$col %||% ""), "Choose the validation column on the Partition tab, then Apply."))
      return(partition_from_column(rv$raw[[s$col]][p$kept]))
    }
    tv <- s$test / 100; vv <- s$valid / 100
    make_partition(y, p$tree_type, train = 1 - tv - vv, valid = vv, test = tv, seed = s$seed, stratify = s$strat)
  })
  sets <- shiny::reactive({ pt <- part(); list(Training = which(pt == "Training"), Validation = which(pt == "Validation"), Test = which(pt == "Test")) })
  shown_sets <- shiny::reactive({ s <- sets(); s[vapply(s, length, integer(1)) > 0] })

  output$part_status <- shiny::renderUI({
    s <- rv$part
    htmltools::tags$p(class = "note", if (s$mode == "off") "No partition: all rows are Training, so every metric is in-sample only." else if (s$mode == "column") sprintf("Sets come from column '%s'.", s$col)
      else sprintf("Applied: Training %d%% / %sTest %d%%, %sseed %d. Go uses %s.", 100 - s$test - s$valid, if (s$valid) paste0("Validation ", s$valid, "% / ") else "", s$test,
                   if (s$strat) "stratified, " else "", s$seed, if (s$valid) "the Validation set" else paste0(s$k, "-fold cross-validation on Training")))
  })

  output$set_cards <- shiny::renderUI({
    p <- prep_ok(); ss <- shown_sets(); y <- p$data[[p$y]]
    if (rv$part$mode == "off") banner <- htmltools::tags$div(class = "alert alert-warning", "No partition: metrics are in-sample only.") else banner <- NULL
    cards <- lapply(names(ss), function(s) {
      yy <- y[ss[[s]]]
      body <- if (p$tree_type == "classification") {
        tab <- table(factor(yy, levels = levels(y)))
        htmltools::tags$table(class = "table table-sm mini", htmltools::tags$tbody(lapply(names(tab), function(k) htmltools::tags$tr(htmltools::tags$td(k),
          htmltools::tags$td(sprintf("%s (%.1f%%)", fmt_n(tab[[k]]), 100 * tab[[k]] / max(1, length(yy)))), htmltools::tags$td(if (tab[[k]] < sn()) htmltools::tags$span(class = "badge-small gtip", `data-gloss` = "small_n", `data-bs-title` = gloss("small_n"), tabindex = "0", paste0("n<", sn())))))))
      } else {
        q <- stats::quantile(yy, c(.25, .5, .75), names = FALSE)
        htmltools::tags$p(sprintf("Mean %s, SD %s", fmt_num(mean(yy)), fmt_num(stats::sd(yy))), htmltools::tags$br(), sprintf("Quartiles %s / %s / %s", fmt_num(q[1]), fmt_num(q[2]), fmt_num(q[3])))
      }
      key <- tolower(s)
      htmltools::tags$div(class = "card gcard set-card", `data-gloss` = key, htmltools::tags$div(class = "card-header", htmltools::tags$span(class = "card-title-text", s), info(key)),
        htmltools::tags$div(class = "card-body", htmltools::tags$div(class = "big-n", n_badge(length(yy), sn())), body))
    })
    htmltools::tagList(banner, htmltools::tags$div(class = "set-cards", id = "set-cards", `data-nsets` = length(cards), cards))
  })

  output$x_by_set <- DT::renderDT({
    p <- prep_ok(); ss <- shown_sets()
    rows <- list()
    for (v in p$x_vars) {
      x <- p$data[[v]]
      if (is.numeric(x)) {
        r <- data.frame(Variable = v, Level = "(mean)", stringsAsFactors = FALSE)
        for (s in names(ss)) r[[s]] <- fmt_num(mean(x[ss[[s]]], na.rm = TRUE))
        r$Flag <- ""
        rows[[length(rows) + 1]] <- r
      } else {
        for (l in utils::head(levels(x), 12)) {
          r <- data.frame(Variable = v, Level = l, stringsAsFactors = FALSE); small <- FALSE
          for (s in names(ss)) { k <- sum(x[ss[[s]]] == l, na.rm = TRUE); small <- small || k < sn(); r[[s]] <- sprintf("%.1f%% (n=%d)", 100 * k / length(ss[[s]]), k) }
          r$Flag <- if (small) paste0("n<", sn()) else ""
          rows[[length(rows) + 1]] <- r
        }
      }
    }
    df <- do.call(rbind, rows)
    dt_opts(df, 8, data_cols = "Variable")
  })

  set_df <- function(which_set) {
    p <- prep_ok(); pt <- part()
    df <- rv$raw[p$kept, , drop = FALSE]; df$Set <- as.character(pt)
    if (which_set == "All") df else df[df$Set == which_set, , drop = FALSE]
  }
  output$set_rows <- DT::renderDT({ df <- set_df(input$set_filter %||% "All"); df <- df[, c("Set", setdiff(names(df), "Set"))]; dt_opts(df, 8, data_cols = names(rv$raw)) })
  mk_dl <- function(s, fn) shiny::downloadHandler(filename = fn, content = function(file) utils::write.csv(set_df(s), file, row.names = FALSE))
  output$dl_train <- mk_dl("Training", "Train.csv"); output$dl_valid <- mk_dl("Validation", "Validation.csv")
  output$dl_test <- mk_dl("Test", "Test.csv"); output$dl_all <- mk_dl("All", "All_rows_with_Set.csv")

  # ---------- tree ----------
  # Settings of one tree algorithm (AT30). Each algorithm keeps its own tree in rv$algo_states.
  algo_settings <- function(a = rv$algo) {
    s <- list(algorithm = a)
    num <- function(x, d) if (is.numeric(x) && is.finite(x)) x else d
    if (a == "cart") { s$cp <- num(input$cp, 0.01); s$one_se <- isTRUE(input$one_se) }
    if (a == "ctree") s$alpha <- num(input$alpha, 0.05)
    if (a == "chaid") { s$chaid_alpha_split <- num(input$chaid_alpha_split, 0.05); s$chaid_alpha_merge <- num(input$chaid_alpha_merge, 0.05); s$chaid_bins <- max(3L, as.integer(num(input$chaid_bins, 10))) }
    s
  }
  sn <- function() { z <- input$small_n; if (is.numeric(z) && length(z) == 1L && is.finite(z)) max(2L, as.integer(round(z))) else SMALL_N_DEFAULT }   # small-group flag (Tree settings)
  base_settings <- function() list(small_n = sn(), criterion = if (rv$algo == "partition") (input$criterion %||% "logworth") else "logworth", min_size = max(1, round(input$min_size %||% 5)),
                     max_depth = min(14, max(1, round(input$max_depth %||% 6))), min_logworth = input$min_logworth %||% 2)
  ctx <- shiny::reactive({
    p <- prep_ok()
    make_ctx(p, c(base_settings(), algo_settings()))
  })
  event_idx <- shiny::reactive({ c0 <- ctx(); if (c0$tree_type == "classification" && c0$K == 2) { i <- match(input$event_level, c0$ylev); if (is.na(i)) 2L else i } else NULL })

  # AT40: the script has one outcome and one partition, so runs that depend on them are dropped when they change (a new dataset clears everything).
  # priority -1: run after the Explore view logger, which re-records the current view when the outcome changes,
  # so runs that depend on the outcome are still dropped (AT40).
  shiny::observeEvent(prep_ok(), { if (!isTRUE(rv$project_loading)) rl_drop(rv, RL_PREP_KINDS) }, ignoreInit = TRUE, priority = -1)
  shiny::observeEvent(sets(), { if (!isTRUE(rv$project_loading)) rl_drop(rv, RL_PARTITION_KINDS) }, ignoreInit = TRUE, priority = -1)

  shiny::observe({
    s <- sets(); p <- prep_ok()
    if (isTRUE(shiny::isolate(rv$project_loading))) return()
    shiny::isolate({
      rv$algo_states <- list()
      if (identical(rv$algo, "c50") && p$tree_type == "regression") { rv$algo <- "partition"; shiny::updateRadioButtons(session, "algorithm", selected = "partition") }
      rv$tree <- new_tree(make_ctx(p, c(base_settings(), algo_settings())), s$Training); rv$undo <- list(); rv$redo <- list(); rv$sel <- "1"; rv$go <- NULL; rv$tv <- NULL; rv$scen <- NULL; rv$score <- NULL
      rv$tlog <- list(); rv$score_meta <- NULL; rv$tv_vars <- NULL
    })
  })

  # Every tree change records its step for the R Code tab (AT27); Undo/Redo restore the steps with the tree.
  cur_settings <- function() c(base_settings(), algo_settings())

  # Switching algorithms keeps each algorithm's tree, Undo/Redo history, Go result, step log and selection (AT32).
  shiny::observeEvent(input$algorithm, {
    if (isTRUE(rv$project_loading)) return()
    new <- input$algorithm; old <- rv$algo
    if (is.null(new) || identical(new, old) || is.null(ALGOS[[new]])) return()
    p <- prep_ok(); s <- sets()
    if (new == "c50" && p$tree_type == "regression") {
      shiny::showNotification("C5.0 is a classification method, so it needs a categorical Y. Pick another algorithm for a numeric Y.", type = "warning")
      shiny::updateRadioButtons(session, "algorithm", selected = old); return()
    }
    rv$algo_states[[old]] <- list(tree = rv$tree, undo = rv$undo, redo = rv$redo, go = rv$go, tlog = rv$tlog, sel = rv$sel)
    st <- rv$algo_states[[new]]
    rv$algo <- new
    if (is.null(st)) {
      rv$tree <- new_tree(make_ctx(p, c(base_settings(), algo_settings(new))), s$Training); rv$undo <- list(); rv$redo <- list(); rv$go <- NULL; rv$tlog <- list(); rv$sel <- "1"
    } else { rv$tree <- st$tree; rv$undo <- st$undo; rv$redo <- st$redo; rv$go <- st$go; rv$tlog <- st$tlog; rv$sel <- st$sel }
    rv$menu_node <- NULL; rv$tv <- NULL; rv$tv_vars <- NULL
    shiny::showNotification(sprintf("Switched to %s. %s", algo_label(new), if (is.null(st)) "Starting from one node." else "Restored its tree."), type = "message", duration = 3)
  }, ignoreInit = TRUE)
  tstep <- function(title, code) list(title = title, code = code, settings = cur_settings(), seq = rl_next(rv))
  set_tree <- function(t, keep_go = FALSE, step = NULL) {
    rv$undo <- c(utils::tail(rv$undo, 29), list(list(tree = rv$tree, go = rv$go, tlog = rv$tlog))); rv$redo <- list()
    rv$tree <- t; if (!keep_go) rv$go <- NULL
    if (!is.null(step)) rv$tlog <- c(rv$tlog, list(step))
    if (!(rv$sel %in% names(t$nodes))) rv$sel <- "1"
  }
  split_made_at <- function(t) { o <- vapply(t$nodes, function(nd) if (is.null(nd$split)) NA_real_ else as.numeric(nd$split$order), numeric(1)); names(t$nodes)[which.max(o)] }
  rule_comment <- function(t, id) { sp <- t$nodes[[id]]$split; sprintf("dtp_expect_split(tree, %s, %s, %s)   # %s", rc_lit(id), rc_lit(sp$var), rc_rule_args(sp), rc_rule_words(sp)) }
  split_code <- function(id, sp, how) sprintf("tree <- dtp_split(tree, ctx, node = %s, var = %s, %s, how = %s)   # %s", rc_lit(id), rc_lit(sp$var), rc_rule_args(sp), rc_lit(how), rc_rule_words(sp))
  all_split_comments <- function(t) { ids <- names(t$nodes)[vapply(t$nodes, function(nd) !is.null(nd$split), logical(1))]; ids <- ids[order(as.numeric(ids))]
    c(sprintf("stopifnot(n_splits(tree) == %dL)", length(ids)), vapply(ids, function(i) rule_comment(t, i), "")) }
  act <- function(expr) tryCatch(expr, error = notify_err)

  shiny::observeEvent(input$btn_split, act({
    t2 <- split_best_leaf(rv$tree, ctx())
    if (!isTRUE(attr(t2, "split_made"))) shiny::showNotification("No leaf has a split that meets the stopping rules (minimum size, depth, LogWorth).", type = "warning")
    else { attr(t2, "split_made") <- NULL; id <- split_made_at(t2)
      set_tree(t2, step = tstep(sprintf("Split: the best leaf split (node %s on %s)", id, t2$nodes[[id]]$split$var), c("tree <- split_best_leaf(tree, ctx)", rule_comment(t2, id)))) }
  }))
  shiny::observeEvent(input$btn_prune, act({ if (n_splits(rv$tree) == 0) shiny::showNotification("The tree has no splits to prune.", type = "warning") else prune_or_confirm(prune_last_target(rv$tree), "last") }))
  shiny::observeEvent(input$btn_go, act({
    if (rv$part$mode == "off") { shiny::showNotification("Go needs a partition (Validation or cross-validation). Turn partitioning on.", type = "warning"); return() }
    s <- sets()
    shiny::withProgress(message = "Go: growing and choosing the size", value = 0.3, {
      g <- tree_go(ctx(), s$Training, s$Validation, current = rv$tree, k = rv$part$k, seed = rv$part$seed)
    })
    set_tree(g$tree, keep_go = TRUE, step = tstep(sprintf("Go: grow on Training, choose the size by %s (%d split%s)", g$method, n_splits(g$tree), if (n_splits(g$tree) == 1) "" else "s"),
      c(sprintf("go <- tree_go(ctx, sets$Training, sets$Validation, current = tree, k = %s, seed = %s)", rc_lit(rv$part$k), rc_lit(rv$part$seed)), "tree <- go$tree", all_split_comments(g$tree)))); rv$go <- g
  }))
  shiny::observeEvent(input$btn_undo, { if (length(rv$undo)) { last <- rv$undo[[length(rv$undo)]]; rv$redo <- c(rv$redo, list(list(tree = rv$tree, go = rv$go, tlog = rv$tlog))); rv$undo <- rv$undo[-length(rv$undo)]; rv$tree <- last$tree; rv$go <- last$go; rv$tlog <- last$tlog; if (!(rv$sel %in% names(rv$tree$nodes))) rv$sel <- "1" } })
  shiny::observeEvent(input$btn_redo, { if (length(rv$redo)) { nx <- rv$redo[[length(rv$redo)]]; rv$undo <- c(rv$undo, list(list(tree = rv$tree, go = rv$go, tlog = rv$tlog))); rv$redo <- rv$redo[-length(rv$redo)]; rv$tree <- nx$tree; rv$go <- nx$go; rv$tlog <- nx$tlog } })
  shiny::observeEvent(input$btn_reset, { set_tree(new_tree(ctx(), sets()$Training), step = tstep("Reset the tree to one node", "tree <- new_tree(ctx, sets$Training)")); rv$sel <- "1" })
  shiny::observeEvent(input$sel_node, { if (input$sel_node %in% names(rv$tree$nodes)) rv$sel <- input$sel_node })

  shiny::observeEvent(input$btn_split_here, act({
    nd <- rv$tree$nodes[[rv$sel]]
    if (node_frozen(rv$tree, rv$sel)) { locked_msg(); return() }
    sps <- Filter(Negate(is.null), node_candidates(ctx(), nd$rows))
    if (!length(sps)) { shiny::showNotification("No eligible split at this node (check the minimum size split).", type = "warning"); return() }
    sp <- sps[[which.max(vapply(sps, function(s) split_rank_key(ctx(), s), numeric(1)))]]
    sp$user <- TRUE   # a split the user asked for at this node: Go keeps it
    set_tree(apply_split(rv$tree, ctx(), rv$sel, sp), step = tstep(sprintf("Split Best at node %s (manual)", rv$sel), split_code(rv$sel, sp, "best")))
  }))
  # Pruning that would remove or unsplit a locked node asks first (Undo also restores it).
  prune_or_confirm <- function(id, how = c("below", "last")) {
    how <- match.arg(how); lk <- locks_affected(rv$tree, id)
    if (!length(lk)) { set_tree(prune_below(rv$tree, id), step = prune_step(id)); return(invisible(TRUE)) }
    rv$prune_pending <- id
    shiny::showModal(shiny::modalDialog(title = "Prune a locked part of the tree?", easyClose = TRUE,
      htmltools::tags$p(id = "prune_confirm_msg", sprintf("This prune removes the split%s of locked node%s %s. Lock keeps a node safe from Go, Split and auto-split, not from a prune you confirm. Undo restores it.",
        if (length(lk) > 1) "s" else "", if (length(lk) > 1) "s" else "", paste(lk, collapse = ", "))),
      footer = htmltools::tagList(tip(shiny::modalButton("Keep it"), "cancel"), tip(shiny::actionButton("prune_confirm", "Prune anyway", class = "btn-primary"), "prune_below"))))
    invisible(FALSE)
  }
  prune_step <- function(id) tstep(sprintf("Prune below node %s", id), sprintf("tree <- prune_below(tree, %s)", rc_lit(id)))
  shiny::observeEvent(input$prune_confirm, act({ id <- rv$prune_pending; rv$prune_pending <- NULL; shiny::removeModal(); if (!is.null(id) && id %in% names(rv$tree$nodes)) set_tree(prune_below(rv$tree, id), step = prune_step(id)) }))
  lock_step <- function(id, v) tstep(sprintf("%s node %s", if (v) "Lock" else "Unlock", id), sprintf("tree <- dtp_lock(tree, %s, %s)", rc_lit(id), rc_lit(v)))
  shiny::observeEvent(input$btn_prune_below, act({ if (is.null(rv$tree$nodes[[rv$sel]]$split)) shiny::showNotification("The selected node has no split below it.", type = "warning") else prune_or_confirm(rv$sel) }))
  shiny::observeEvent(input$btn_lock, { t <- rv$tree; v <- !isTRUE(t$nodes[[rv$sel]]$locked); t$nodes[[rv$sel]]$locked <- v; set_tree(t, keep_go = TRUE, step = lock_step(rv$sel, v)) })

  # ---------- node menu (right-click / long-press) and custom split ----------
  close_menu <- function() session$sendCustomMessage("dtp_menu", list(open = FALSE))
  menu_node <- shiny::reactive({ id <- rv$menu_node; shiny::req(id, id %in% names(rv$tree$nodes)); id })
  shiny::observeEvent(input$ctx_node, { id <- as.character(input$ctx_node$id); if (id %in% names(rv$tree$nodes)) { rv$menu_node <- id; rv$sel <- id } })
  output$node_menu_ui <- shiny::renderUI({
    id <- menu_node(); t <- rv$tree; c0 <- ctx(); nd <- t$nodes[[id]]; s <- nd$summary
    mc <- menu_candidates(c0, nd$rows); frozen <- node_frozen(t, id); stn <- if (c0$tree_type == "regression") "SS" else "G^2"
    th <- function(txt, key) htmltools::tags$th(class = "gtip", `data-gloss` = key, `data-bs-title` = gloss(key), txt)
    nflag <- function(n) htmltools::tagList(fmt_n(n), if (n < sn()) htmltools::tags$span(class = "badge-small gtip", `data-gloss` = "small_n", `data-bs-title` = gloss("small_n"), paste0("n<", sn())))
    mbtn <- function(label, act, key, extra = NULL) htmltools::tags$button(type = "button", class = paste("btn btn-outline-primary btn-sm menu-act gtip", extra), `data-act` = act, `data-gloss` = key, `data-bs-title` = gloss(key), label)
    rows <- if (is.null(mc$table)) htmltools::tags$tr(htmltools::tags$td(colspan = 6, "No eligible split at this node (check the minimum size split).")) else
      lapply(seq_len(nrow(mc$table)), function(i) { r <- mc$table[i, ]
        rule <- r$`Best split`; cond <- if (startsWith(rule, paste0(r$Variable, " "))) substring(rule, nchar(r$Variable) + 2L) else rule
        htmltools::tags$tr(class = if (i == 1) "top-cand",
          htmltools::tags$td(class = "var-cell", htmltools::tags$div(class = "var-wrap",
            htmltools::tags$button(type = "button", class = "btn btn-link menu-split gtip", `data-var` = r$Variable, `data-gloss` = "menu_split", `data-bs-title` = gloss("menu_split"), disabled = if (frozen) "disabled", r$Variable),
            htmltools::tags$button(type = "button", class = "btn btn-outline-primary btn-sm menu-custom gtip", `data-var` = r$Variable, `data-gloss` = "split_specific", `data-bs-title` = gloss("split_specific"), `aria-label` = paste("Custom split on", r$Variable), disabled = if (frozen) "disabled", "Custom\u2026"))),
          htmltools::tags$td(class = "col-type", r$Type), htmltools::tags$td(class = "rule-cell", title = rule, htmltools::tags$span(class = "rule-clamp", htmltools::HTML(gsub("([_,])", "\\1<wbr>", htmltools::htmlEscape(cond))))), htmltools::tags$td(class = "num", fmt_crit(c0, r$LogWorth)), htmltools::tags$td(class = "col-stat num", fmt_num(r[[stn]])),
          htmltools::tags$td(class = "num ncell", if (nchar(r$n_text) > 0 && grepl("/ .* /", r$n_text)) htmltools::tagList(r$n_text, if (r$n_min < sn()) htmltools::tags$span(class = "badge-small gtip", `data-gloss` = "small_n", `data-bs-title` = gloss("small_n"), paste0("n<", sn()))) else htmltools::tagList(htmltools::tags$span(class = "nl", nflag(r$n_left)), htmltools::tags$span(class = "nsep", " / "), htmltools::tags$span(class = "nr", nflag(r$n_right))))) })
    htmltools::tags$div(class = "menu-inner", `data-node` = id,
      htmltools::tags$div(class = "menu-head", htmltools::tags$b(paste0(if (is.null(nd$split)) "Leaf " else "Node ", id)), " ", n_badge(s$n, sn()),
        if (frozen) htmltools::tags$span(class = "lockico gtip", `data-gloss` = "lock", `data-bs-title` = gloss("lock"), lock_svg(), " locked"),
        htmltools::tags$button(type = "button", class = "btn btn-outline-primary btn-sm menu-close gtip", `aria-label` = "Close the menu", `data-gloss` = "node_menu", `data-bs-title` = gloss("node_menu"), "\u00d7")),
      htmltools::tags$div(class = "menu-acts", mbtn("Prune below", "prune_below", "prune_below"), mbtn(if (isTRUE(nd$locked)) "Unlock" else "Lock", "lock", "lock"),
        mbtn("Show node details", "details", "show_details")),
      htmltools::tags$p(class = "menu-sub", tip(htmltools::tags$span(sprintf("Candidates, sorted by %s (%s). Click a variable to split on its best split.", crit_col_name(c0), algo_label(c0$settings$algorithm))), "menu_candidates")),
      htmltools::tags$div(class = "menu-scroll", htmltools::tags$table(class = "menu-cands",
        htmltools::tags$thead(htmltools::tags$tr(th("Variable", "x_vars"), htmltools::tags$th(class = "col-type gtip", `data-gloss` = "modeling_type", `data-bs-title` = gloss("modeling_type"), "Type"), th(if (c0$settings$algorithm == "partition") "Best split (left)" else "Best split", "rule"), th(attr(mc$table, "crit_name"), crit_gloss_key(c0)),
          htmltools::tags$th(class = "col-stat gtip", `data-gloss` = if (stn == "SS") "ss" else "g2", `data-bs-title` = gloss(if (stn == "SS") "ss" else "g2"), stn),
          th(htmltools::tagList(htmltools::tags$span(class = "lbl-long", "n left / right"), htmltools::tags$span(class = "lbl-short", "n L/R")), "n"))), htmltools::tags$tbody(rows))))
  })
  locked_msg <- function() shiny::showNotification("This node is locked (or sits below a locked node). Unlock it first.", type = "warning")
  shiny::observeEvent(input$menu_split, act({
    id <- as.character(input$menu_split$node); v <- input$menu_split$var; shiny::req(id %in% names(rv$tree$nodes))
    if (node_frozen(rv$tree, id)) { locked_msg(); return() }
    sp <- best_split_var(ctx(), rv$tree$nodes[[id]]$rows, v)
    if (is.null(sp)) { shiny::showNotification("That variable has no eligible split here.", type = "warning"); return() }
    sp$user <- TRUE   # chosen in the menu: Go keeps it fixed and grows below it
    close_menu(); rv$sel <- id; set_tree(apply_split(rv$tree, ctx(), id, sp), step = tstep(sprintf("Node menu: split node %s on %s (manual)", id, v), split_code(id, sp, "best")))
  }))
  shiny::observeEvent(input$menu_action, act({
    id <- as.character(input$menu_action$node); a <- input$menu_action$act; shiny::req(id %in% names(rv$tree$nodes)); rv$sel <- id
    if (a == "prune_below") { if (is.null(rv$tree$nodes[[id]]$split)) shiny::showNotification("This node has no split below it.", type = "warning") else { close_menu(); prune_or_confirm(id) } }
    else if (a == "lock") { t <- rv$tree; v <- !isTRUE(t$nodes[[id]]$locked); t$nodes[[id]]$locked <- v; close_menu(); set_tree(t, keep_go = TRUE, step = lock_step(id, v)) }
    else if (a == "details") { close_menu(); session$sendCustomMessage("dtp_drawer", list(open = TRUE)) }
  }))
  shiny::observeEvent(input$menu_custom, { id <- as.character(input$menu_custom$node); shiny::req(id %in% names(rv$tree$nodes)); rv$sel <- id; close_menu(); open_custom(input$menu_custom$var) })

  # Custom split dialog (Split Specific): cut point with a numeric box and a draggable slider, or Left/Right level groups.
  open_custom <- function(v = NULL) {
    c0 <- ctx()
    if (node_frozen(rv$tree, rv$sel)) { locked_msg(); return() }
    rv$ss_cut <- NULL; rv$ss_left <- NULL
    shiny::showModal(shiny::modalDialog(title = paste("Custom split: node", rv$sel), size = "l", easyClose = TRUE,
      tinput(shiny::selectInput("ss_var", lab("Variable", "x_vars"), c0$x_vars, selected = v %||% c0$x_vars[1]), "x_vars"),
      shiny::uiOutput("ss_controls"), shiny::uiOutput("ss_preview"),
      footer = htmltools::tagList(tip(shiny::modalButton("Cancel"), "cancel"), tip(shiny::actionButton("ss_apply", "Apply split", class = "btn-primary btn-lg-touch"), "split_specific"))))
  }
  shiny::observeEvent(input$btn_split_specific, open_custom(), priority = 20)
  output$ss_controls <- shiny::renderUI({
    c0 <- ctx(); v <- input$ss_var; shiny::req(v, v %in% c0$x_vars)
    rows <- shiny::isolate(rv$tree$nodes[[rv$sel]]$rows); xt <- c0$xtypes[[v]]; best <- best_split_var(c0, rows, v); x <- c0$X[[v]][rows]
    if (isTRUE(ALGOS[[c0$settings$algorithm]]$multiway)) {   # CHAID / C5.0: any number of branches (2 to 12)
      if (xt %in% c("Continuous", "Ordinal")) {
        init <- if (!is.null(best) && length(best$cuts)) best$cuts else if (!is.null(best) && xt == "Ordinal" && length(best$groups) >= 2L)
          vapply(best$groups[-length(best$groups)], function(g) max(match(g, c0$levels[[v]])) + 0.5, 0) else unique(stats::quantile(as.numeric(x), c(1/3, 2/3), na.rm = TRUE, names = FALSE))
        rg <- range(as.numeric(x), na.rm = TRUE)
        return(htmltools::tagList(
          tinput(shiny::textInput("ss_cuts", lab("Cut points, in increasing order, separated by commas", "multi_cuts"), value = paste(signif(init, 6), collapse = ", ")), "multi_cuts"),
          htmltools::tags$p(class = "note", sprintf("Values run from %s to %s. The first branch is below the first cut, the last is at or above the last cut. Up to 11 cuts (12 branches).", fmt_num(rg[1]), fmt_num(rg[2])),
            if (xt == "Ordinal") paste0(" Levels in order: ", paste(seq_along(c0$levels[[v]]), c0$levels[[v]], sep = " = ", collapse = ", "), ". Cut between two levels, e.g. 2.5."))))
      }
      lv <- levels(droplevels(factor(x))); kdef <- if (!is.null(best) && length(best$groups) >= 2L) length(best$groups) else min(3L, length(lv))
      return(htmltools::tagList(
        tinput(shiny::numericInput("ss_k", lab("Number of branches", "multi_branches"), kdef, min = 2, max = max(2L, min(MULTIWAY_B, length(lv))), step = 1), "multi_branches"),
        shiny::uiOutput("ss_assign")))
    }
    if (xt %in% c("Continuous", "Ordinal")) {
      rg <- range(as.numeric(x), na.rm = TRUE)
      if (xt == "Ordinal") { lv <- c0$levels[[v]]; k0 <- if (!is.null(best)) floor(best$cut) else 1L
        return(htmltools::tagList(
          tinput(shiny::numericInput("ss_cut", lab(sprintf("Left branch: levels 1 to k (k from 1 to %d)", length(lv) - 1), "cut_point"), value = k0, min = 1, max = length(lv) - 1, step = 1), "cut_point"),
          htmltools::tagAppendAttributes(tinput(shiny::sliderInput("ss_cut_slider", lab("Drag the cut point", "cut_slider"), min = 1, max = length(lv) - 1, value = k0, step = 1, width = "100%", ticks = FALSE), "cut_slider"), `data-bs-placement` = "top"),
          htmltools::tags$p(class = "note", paste0("Levels in order: ", paste(seq_along(lv), lv, sep = " = ", collapse = ", ")))))
      }
      c_init <- if (!is.null(best)) signif(best$cut, 6) else stats::median(x, na.rm = TRUE)
      stp <- signif((rg[2] - rg[1]) / 200, 2); if (!is.finite(stp) || stp <= 0) stp <- 1
      htmltools::tagList(
        tinput(shiny::numericInput("ss_cut", lab(sprintf("Cut point (left is < cut; range %s to %s)", fmt_num(rg[1]), fmt_num(rg[2])), "cut_point"), value = c_init), "cut_point"),
        htmltools::tagAppendAttributes(tinput(shiny::sliderInput("ss_cut_slider", lab("Drag the cut point", "cut_slider"), min = signif(rg[1], 6), max = signif(rg[2], 6), value = c_init, step = stp, width = "100%", ticks = FALSE), "cut_slider"), `data-bs-placement` = "top"))
    } else {
      shiny::uiOutput("ss_groups")
    }
  })
  # Multiway (CHAID / C5.0) categorical custom split: one branch number per category.
  output$ss_assign <- shiny::renderUI({
    c0 <- ctx(); v <- input$ss_var; shiny::req(v, c0$xtypes[[v]] %in% c("Nominal", "Binary"))
    rows <- shiny::isolate(rv$tree$nodes[[rv$sel]]$rows); x <- c0$X[[v]][rows]; lv <- levels(droplevels(factor(x))); best <- best_split_var(c0, rows, v)
    k <- as.integer(input$ss_k %||% min(3L, length(lv))); k <- max(2L, min(k, MULTIWAY_B, length(lv)))
    cnt <- table(factor(as.character(x), levels = lv))
    dflt <- if (!is.null(best) && length(best$groups) == k) vapply(lv, function(l) { w <- which(vapply(best$groups, function(g) l %in% g, TRUE)); if (length(w)) w[1] else 1L }, 1L) else ((seq_along(lv) - 1L) %% k) + 1L
    htmltools::tags$div(class = "ss-assign",
      lapply(seq_along(lv), function(i) tinput(shiny::selectInput(paste0("ss_g_", i), paste0(lv[i], " (n = ", fmt_n(cnt[[lv[i]]]), if (cnt[[lv[i]]] < sn()) paste0(", n<", sn()), ")"), choices = seq_len(k), selected = dflt[i], selectize = FALSE, width = "100%"), "branch_group")))
  })
  output$ss_groups <- shiny::renderUI({
    c0 <- ctx(); v <- input$ss_var; shiny::req(v, c0$xtypes[[v]] %in% c("Nominal", "Binary"))
    rows <- shiny::isolate(rv$tree$nodes[[rv$sel]]$rows); x <- c0$X[[v]][rows]; lv <- levels(droplevels(factor(x))); L <- rv$ss_left %||% ss_default()$left
    cnt <- table(factor(as.character(x), levels = lv))
    item <- function(l, side) htmltools::tags$li(htmltools::tags$button(type = "button", class = "btn btn-outline-primary ss-lvl gtip", `data-level` = l, `data-gloss` = "move_level", `data-bs-title` = gloss("move_level"),
      if (side == "R") "\u2190 ", paste0(l, " (n = ", fmt_n(cnt[[l]]), ")"), if (side == "L") " \u2192"))
    htmltools::tags$div(class = "ss-groups",
      htmltools::tags$div(class = "ss-col", htmltools::tags$h6(tip(htmltools::tags$span("Left group"), "left_group")), htmltools::tags$ul(id = "ss_left_list", lapply(lv[lv %in% L], item, "L"))),
      htmltools::tags$div(class = "ss-col", htmltools::tags$h6(tip(htmltools::tags$span("Right group"), "right_group")), htmltools::tags$ul(id = "ss_right_list", lapply(lv[!lv %in% L], item, "R"))))
  })
  # Until the user moves something, the dialog shows (and previews) the variable's best split.
  ss_default <- function() { c0 <- ctx(); v <- input$ss_var; rows <- rv$tree$nodes[[rv$sel]]$rows; x <- c0$X[[v]][rows]; best <- best_split_var(c0, rows, v)
    lv <- levels(droplevels(factor(x)))
    num <- c0$xtypes[[v]] %in% c("Continuous", "Ordinal")
    list(cut = if (!num) NULL else if (!is.null(best) && is.numeric(best$cut)) (if (c0$xtypes[[v]] == "Ordinal") best$cut else signif(best$cut, 6)) else stats::median(as.numeric(x), na.rm = TRUE),
         left = if (!is.null(best) && !is.null(best$left_levels)) intersect(lv, best$left_levels) else lv[1]) }
  shiny::observeEvent(input$ss_var, priority = 15, { rv$ss_cut <- NULL; rv$ss_left <- NULL })
  shiny::observeEvent(input$ss_toggle, priority = 10, { l <- input$ss_toggle$level; L <- rv$ss_left %||% ss_default()$left; rv$ss_left <- if (l %in% L) setdiff(L, l) else c(L, l) })
  shiny::observeEvent(input$ss_levels, priority = 10, { rv$ss_left <- input$ss_levels })   # programmatic / test path
  shiny::observeEvent(input$ss_cut, priority = 10, { z <- input$ss_cut; if (is.numeric(z) && is.finite(z)) { c0 <- ctx(); v <- input$ss_var
      rv$ss_cut <- if (!is.null(v) && isTRUE(c0$xtypes[[v]] == "Ordinal")) floor(z) + 0.5 else z
      if (!isTRUE(all.equal(input$ss_cut_slider, z))) shiny::updateSliderInput(session, "ss_cut_slider", value = z) } })
  shiny::observeEvent(input$ss_cut_slider, priority = 10, { z <- input$ss_cut_slider; if (is.numeric(z) && is.finite(z)) { c0 <- ctx(); v <- input$ss_var
      rv$ss_cut <- if (!is.null(v) && isTRUE(c0$xtypes[[v]] == "Ordinal")) floor(z) + 0.5 else z
      if (!isTRUE(all.equal(input$ss_cut, z))) shiny::updateNumericInput(session, "ss_cut", value = z) } })
  ss_split <- shiny::reactive({
    c0 <- ctx(); v <- input$ss_var; shiny::req(v); rows <- rv$tree$nodes[[rv$sel]]$rows; xt <- c0$xtypes[[v]]
    if (isTRUE(ALGOS[[c0$settings$algorithm]]$multiway)) {
      return(tryCatch({
        if (xt %in% c("Continuous", "Ordinal")) {
          cuts <- suppressWarnings(as.numeric(trimws(strsplit(input$ss_cuts %||% "", "[,;]")[[1]]))); cuts <- cuts[is.finite(cuts)]
          if (!length(cuts)) stop("Type at least one cut point.")
          specific_multi(c0, rows, v, cuts = cuts)
        } else {
          shiny::req(input$ss_k); lv <- levels(droplevels(factor(c0$X[[v]][rows]))); k <- as.integer(input$ss_k)
          g <- vapply(seq_along(lv), function(i) as.integer(input[[paste0("ss_g_", i)]] %||% 1L), 1L)
          grp <- Filter(length, lapply(seq_len(k), function(j) lv[g == j]))
          if (length(grp) < 2L) stop("Use at least two different branch numbers.")
          specific_multi(c0, rows, v, groups = grp)
        }
      }, error = function(e) structure(list(msg = friendly_msg(e)), class = "ss_err")))
    }
    tryCatch(if (xt %in% c("Continuous", "Ordinal")) specific_split(c0, rows, v, cut = rv$ss_cut %||% ss_default()$cut)
             else specific_split(c0, rows, v, left_levels = rv$ss_left %||% ss_default()$left), error = function(e) structure(list(msg = friendly_msg(e)), class = "ss_err"))
  })
  output$ss_preview <- shiny::renderUI({
    sp <- ss_split(); if (inherits(sp, "ss_err")) return(htmltools::tags$p(class = "warn", id = "ss_preview_msg", sp$msg))
    c0 <- ctx(); pv <- split_preview(c0, rv$tree$nodes[[rv$sel]]$rows, sp)
    th <- function(txt, key) htmltools::tags$th(class = "gtip", `data-gloss` = key, `data-bs-title` = gloss(key), txt)
    vcols <- setdiff(names(pv), c("Child", "Rule", "n"))
    htmltools::tags$div(class = "preview", id = "ss_preview_box",
      htmltools::tags$table(class = "menu-cands ss-prev", htmltools::tags$thead(htmltools::tags$tr(th("Child", "child_preview"), th("Rule", "rule"), th("n", "n"),
        lapply(vcols, function(k) th(k, if (startsWith(k, "Rate")) "rate" else if (k == "Mean") "mean" else "sd")))),
        htmltools::tags$tbody(lapply(seq_len(nrow(pv)), function(i) htmltools::tags$tr(htmltools::tags$td(pv$Child[i]), htmltools::tags$td(class = "rule-cell", pv$Rule[i]),
          htmltools::tags$td(class = "prev-n", fmt_n(pv$n[i]), if (pv$n[i] < sn()) htmltools::tags$span(class = "badge-small gtip", `data-gloss` = "small_n", `data-bs-title` = gloss("small_n"), paste0("n<", sn()))),
          lapply(vcols, function(k) htmltools::tags$td(if (startsWith(k, "Rate")) sprintf("%.1f%%", 100 * pv[[k]][i]) else fmt_num(pv[[k]][i]))))))),
      if (identical(sp$kind, "multi")) htmltools::tags$p(id = "ss_lw", htmltools::tags$span(class = "lw-unadj gtip", `data-gloss` = "logworth_unadj", `data-bs-title` = gloss("logworth_unadj"),
        sprintf("%d branches; LogWorth %.2f unadjusted (this exact split); %s %s", length(sp$child_n), sp$logworth, if (c0$tree_type == "regression") "SS" else "G^2", fmt_num(sp$stat)))) else
      htmltools::tags$p(id = "ss_lw", htmltools::tags$span("LogWorth ", info("logworth")),
        htmltools::tags$span(class = "lw-unadj gtip", `data-gloss` = "logworth_unadj", `data-bs-title` = gloss("logworth_unadj"), sprintf(" %.2f unadjusted (this exact split)", sp$logworth)), "; ",
        htmltools::tags$span(class = "lw-adj gtip", `data-gloss` = "logworth_adj", `data-bs-title` = gloss("logworth_adj"),
          if (is.na(sp$logworth_adj)) "adjusted: not available (no eligible cut of this variable here)" else sprintf("%.2f adjusted (as if found by searching %s candidate split%s of %s here)", sp$logworth_adj, fmt_n(sp$n_search), if (isTRUE(sp$n_search == 1)) "" else "s", sp$var)),
        sprintf("; %s %s", if (c0$tree_type == "regression") "SS" else "G^2", fmt_num(sp$stat))),
      { mi <- min_size_issue(c0, sp); if (!is.null(mi)) htmltools::tags$p(class = "warn", id = "ss_minsize", tip(htmltools::tags$span(paste(mi, "Apply is blocked, as for the automatic search. Lower Minimum size split in Tree settings to allow it.")), "min_size")) })
  })
  shiny::observeEvent(input$ss_apply, act({
    sp <- ss_split(); if (inherits(sp, "ss_err")) { shiny::showNotification(sp$msg, type = "error"); return() }
    if (node_frozen(rv$tree, rv$sel)) { locked_msg(); return() }
    mi <- min_size_issue(ctx(), sp); if (!is.null(mi)) { shiny::showNotification(paste(mi, "Lower Minimum size split in Tree settings to allow it."), type = "warning"); return() }
    shiny::removeModal(); set_tree(apply_split(rv$tree, ctx(), rv$sel, sp), step = tstep(sprintf("Custom split at node %s on %s (manual)", rv$sel, sp$var), split_code(rv$sel, sp, "custom")))
  }))

  # Node membership counts for other sets
  node_counts <- shiny::reactive({
    t <- rv$tree; c0 <- ctx(); ss <- shown_sets(); out <- list()
    for (s in setdiff(names(ss), "Training")) {
      lf <- as.numeric(route(t, lapply(c0$X, function(x) x[ss[[s]]]))$leaf)
      cnt <- table(lf); ids <- as.numeric(names(cnt)); vals <- as.numeric(cnt)
      acc <- numeric(0)
      for (k in seq_along(ids)) { a <- ids[k]; while (a >= 1) { key <- format(a, scientific = FALSE, trim = TRUE); acc[key] <- (if (is.na(acc[key])) 0 else acc[key]) + vals[k]; a <- floor(a / tree_B(rv$tree)) } }
      out[[s]] <- acc
    }
    out
  })

  output$tree_html <- shiny::renderUI({
    t <- rv$tree; shiny::req(t); c0 <- ctx(); nc <- node_counts(); fk <- match(focus_level(), c0$ylev)
    q <- tolower(trimws(input$search_var %||% ""))
    path <- c(); a <- as.numeric(rv$sel); while (a >= 1) { path <- c(path, format(a, scientific = FALSE, trim = TRUE)); a <- floor(a / tree_B(t)) }
    render_node <- function(id) {
      nd <- t$nodes[[id]]; s <- nd$summary
      edge <- if (id == "1") "All Training rows" else { B <- tree_B(t); pn <- floor(as.numeric(id) / B); child_rule(t$nodes[[format(pn, scientific = FALSE, trim = TRUE)]]$split, as.numeric(id) - B * pn + 1) }
      others <- vapply(names(nc), function(sn) { v <- nc[[sn]][id]; if (is.na(v)) 0 else v }, numeric(1))
      lab <- small_set_label(c(Training = s$n, others), sn()); small <- !is.null(lab)
      body <- if (c0$tree_type == "regression") htmltools::tags$div(class = "nstat", htmltools::tags$span(class = "nmean focus-val gtip", `data-gloss` = "focus_class", `data-bs-title` = gloss("focus_class"), paste("Mean", fmt_num(s$mean))), " \u00b7 ",
                                                                     htmltools::tags$span(class = "gtip", `data-gloss` = "sd", `data-bs-title` = gloss("sd"), paste("SD", fmt_num(s$sd))))
              else { pr <- leaf_prob(t, id)
                htmltools::tags$table(class = "ntab", htmltools::tags$tr(htmltools::tags$th(class = "gtip", `data-gloss` = "y_var", `data-bs-title` = gloss("y_var"), "Class"), htmltools::tags$th(class = "gtip", `data-gloss` = "n", `data-bs-title` = gloss("n"), "Count"),
                  htmltools::tags$th(class = "gtip", `data-gloss` = "rate", `data-bs-title` = gloss("rate"), "Rate"), htmltools::tags$th(class = "gtip", `data-gloss` = "prob", `data-bs-title` = gloss("prob"), "Prob")),
                  lapply(seq_len(c0$K), function(k) htmltools::tags$tr(class = if (isTRUE(k == fk)) "focus-row", `data-class` = c0$ylev[k], htmltools::tags$td(c0$ylev[k]), htmltools::tags$td(class = "fc-count", s$counts[k]), htmltools::tags$td(class = "fc-rate", sprintf("%.1f%%", 100 * s$counts[k] / max(1, s$n))), htmltools::tags$td(sprintf("%.3f", pr[k]))))) }
      hit <- nzchar(q) && !is.null(nd$split) && grepl(q, tolower(nd$split$var), fixed = TRUE)
      pid_attr <- if (id == "1") "" else parent_id(t, id)
      box <- htmltools::tags$div(class = paste("nbox", if (id == rv$sel) "sel", if (id %in% path) "onpath", if (hit) "hit", if (is.null(nd$split)) "leaf", if (small) "small"),
        id = paste0("node-", id), `data-node` = id, `data-parent` = pid_attr, `data-n` = s$n, role = "button", tabindex = "0", `aria-label` = paste("Node", id),
        htmltools::tags$div(class = "nedge", edge, htmltools::tags$span(class = "ndrag gtip", `data-gloss` = "drag_node", `data-bs-title` = gloss("drag_node"), `aria-hidden` = "true", "\u2237")),
        htmltools::tags$div(class = "nhead", htmltools::tags$span(class = "nid", paste0(if (is.null(nd$split)) "Leaf " else "Node ", id)),
          htmltools::tags$span(class = "nlab gtip", `data-gloss` = "training", `data-bs-title` = gloss("training"), paste0("n = ", fmt_n(s$n))),
          lapply(names(others), function(sn) htmltools::tags$span(class = "nother gtip", `data-gloss` = tolower(sn), `data-bs-title` = gloss(tolower(sn)), paste0(substr(sn, 1, 1), " ", fmt_n(others[[sn]])))),
          if (small) htmltools::tags$span(class = "badge-small gtip", `data-gloss` = "small_n", `data-bs-title` = gloss("small_n"), lab),
          if (isTRUE(nd$locked)) htmltools::tags$span(class = "lockico gtip", `data-gloss` = "lock", `data-bs-title` = gloss("lock"), lock_svg()),
          if (isTRUE(nd$split$user)) htmltools::tags$span(class = "manual-tag gtip", `data-gloss` = "manual_split", `data-bs-title` = gloss("manual_split"), "manual")),
        body)
      kids <- if (!is.null(nd$split)) htmltools::tags$div(class = paste("tkids", if (split_k(nd$split) > 2) "tkids-multi"), lapply(kid_ids(t, id), render_node))
      htmltools::tags$div(class = "tnode", box, kids)
    }
    htmltools::tags$div(class = "tree-root", `data-splits` = n_splits(t), `data-branch-base` = tree_B(t), render_node("1"))
  })

  output$sel_label <- shiny::renderUI({ htmltools::tags$span(class = "sel-label", paste("Selected:", if (is.null(rv$tree$nodes[[rv$sel]]$split)) "Leaf" else "Node", rv$sel)) })

  output$type_badge <- shiny::renderUI({
    p <- prep(); if (is.null(p) || inherits(p, "prep_error")) return(NULL)
    htmltools::tags$span(id = "tree-type-badge", class = "type-badge gtip", `data-gloss` = "tree_type", `data-bs-title` = gloss("tree_type"), tabindex = "0", `data-tree-type` = p$tree_type,
      sprintf("%s tree \u00b7 Y = %s \u00b7 %s", if (p$tree_type == "regression") "Regression" else "Classification", p$y, tolower(p$y_type)))
  })

  output$go_status <- shiny::renderUI({
    g <- rv$go; if (is.null(g)) return(NULL)
    htmltools::tags$p(class = "note", sprintf("Go chose %d %s using %s. The Test set was not used.", g$chosen, if (g$chosen == 1L) "split" else "splits", g$method),
      if (isTRUE(g$kept_user > 0)) htmltools::tags$span(class = "go-kept gtip", `data-gloss` = "manual_split", `data-bs-title` = gloss("manual_split"),
        sprintf(" It kept your %d manual split%s fixed and grew below them.", g$kept_user, if (g$kept_user == 1) "" else "s")))
  })

  output$node_readout <- shiny::renderUI({
    shiny::req(!isTRUE(rv$project_loading))
    t <- rv$tree; shiny::req(t, rv$sel %in% names(t$nodes)); c0 <- ctx(); nd <- t$nodes[[rv$sel]]; s <- nd$summary
    rule <- node_path(t, rv$sel)
    txt <- if (c0$tree_type == "regression") sprintf("%s: %s rows, mean %s %s.", rule, fmt_n(s$n), c0$y_name, fmt_num(s$mean))
           else sprintf("%s: %s rows. %s", rule, fmt_n(s$n), paste(sprintf("%s of those (%.1f%%) are %s", fmt_n(s$counts), 100 * s$counts / max(1, s$n), c0$ylev), collapse = "; "))
    htmltools::tags$div(htmltools::tags$p(class = "readout", txt), n_badge(s$n, sn()), if (isTRUE(nd$locked)) htmltools::tags$p(class = "note", "Locked: Go and Split will not split this node."))
  })

  cand <- shiny::reactive({ t <- rv$tree; shiny::req(t, rv$sel %in% names(t$nodes)); candidates_table(ctx(), t$nodes[[rv$sel]]$rows) })
  output$cand_table <- DT::renderDT({
    df <- cand(); cn <- attr(df, "crit_name") %||% "LogWorth"; names(df)[names(df) == "LogWorth"] <- cn
    d0 <- dt_opts(df, 8)
    if (cn %in% c("LogWorth", "Gini improvement", "SS improvement", "Gain ratio")) d0 %>% DT::formatStyle(cn, background = DT::styleColorBar(c(0, max(df[[cn]], 1e-9, na.rm = TRUE)), "#C9D3E0"), backgroundSize = "98% 70%", backgroundRepeat = "no-repeat", backgroundPosition = "center") else d0
  })
  # the menu and drawer start hidden; keep them rendered so they open with content at once
  for (o in c("node_menu_ui", "node_readout", "cand_table")) shiny::outputOptions(output, o, suspendWhenHidden = FALSE)
  output$dl_cand <- shiny::downloadHandler(filename = function() paste0("candidates_node_", rv$sel, ".csv"), content = function(file) utils::write.csv(cand(), file, row.names = FALSE))

  # JMP-style partition graph: mosaic (classification) or jittered plot (regression).
  # Focus class: highlighted in every node; defaults to the event (or minority) class and mirrors the mosaic sort class.
  default_focus <- function(c0) { ev <- input$event_level; if (isTRUE(ev %in% c0$ylev)) ev else c0$ylev[which.min(tabulate(c0$y, c0$K))] }
  focus_level <- shiny::reactive({ c0 <- ctx(); if (c0$tree_type != "classification") return(NULL)
    f <- input$focus_class; if (isTRUE(f %in% c0$ylev)) f else if (isTRUE(input$leaf_sort_level %in% c0$ylev)) input$leaf_sort_level else default_focus(c0) })
  output$focus_ui <- shiny::renderUI({
    c0 <- ctx(); if (c0$tree_type != "classification") return(htmltools::tags$span(class = "focus-note gtip", `data-gloss` = "focus_class", `data-bs-title` = gloss("focus_class"), "Node means are highlighted"))
    cur <- shiny::isolate(focus_level())
    htmltools::tags$div(class = "focus-pick", tinput(shiny::selectInput("focus_class", lab("Focus class", "focus_class"), c0$ylev, selected = cur, width = "180px"), "focus_class"))
  })
  shiny::observeEvent(input$focus_class, { if (!identical(input$focus_class, input$leaf_sort_level)) shiny::updateSelectInput(session, "leaf_sort_level", selected = input$focus_class) }, ignoreInit = TRUE)
  shiny::observeEvent(input$leaf_sort_level, { if (!identical(input$focus_class, input$leaf_sort_level)) shiny::updateSelectInput(session, "focus_class", selected = input$leaf_sort_level) }, ignoreInit = TRUE)
  output$leaf_sort_ui <- shiny::renderUI({
    c0 <- ctx(); if (c0$tree_type != "classification") return(NULL)
    cur <- shiny::isolate(input$leaf_sort_level); ev <- shiny::isolate(input$event_level)
    sel <- if (isTRUE(cur %in% c0$ylev)) cur else if (isTRUE(input$focus_class %in% c0$ylev)) shiny::isolate(input$focus_class) else default_focus(c0)
    tinput(shiny::selectInput("leaf_sort_level", lab("Sort columns by the share of", "leaf_sort_level"), c0$ylev, selected = sel, width = "100%"), "leaf_sort_level")
  })
  leaf_gd <- shiny::reactive({
    t <- rv$tree; shiny::req(t); c0 <- ctx()
    lvl <- if (c0$tree_type == "classification") (if (isTRUE(input$leaf_sort_level %in% c0$ylev)) input$leaf_sort_level else c0$ylev[event_idx() %||% 1L]) else NULL
    leaf_graph_data(t, c0, lvl, set_n = node_counts())
  })
  output$leaf_plot <- plotly::renderPlotly({
    t <- rv$tree; shiny::req(t); c0 <- ctx(); d <- leaf_gd(); sel <- rv$sel
    is_sel <- d$leaf == sel
    tip_base <- sprintf("<b>Leaf %s</b><br>%s<br>n = %s (%.1f%% of Training rows)", d$leaf, d$rule, fmt_n(d$n), 100 * d$pct)
    tip_base <- paste0(tip_base, ifelse(nzchar(d$small_note), paste0("<br>", d$small_note, ": Very small group, results unreliable"), ""))
    # Every column keeps its label and n (and * for n<30); crowded labels are rotated, never blanked.
    pw <- shiny::isolate(session$clientData$output_leaf_plot_width); pw <- if (is.null(pw) || !is.numeric(pw) || pw < 100) 900 else pw - 70   # plot area width
    tick <- list(tickvals = d$xmid, ticktext = sprintf("L%s%s / n=%s", d$leaf, ifelse(d$small, "*", ""), fmt_n(d$n)),
                 tickangle = if (any(d$pct * pw < 6.5 * nchar(sprintf("L%s* / n=%s", d$leaf, fmt_n(d$n))))) -90 else 0, tickfont = list(size = 10), automargin = TRUE)
    xa <- c(axis_sl(paste0("Leaves by ", if (c0$tree_type == "classification") paste0("share of ", attr(d, "sort_level")) else "mean", " (width = n)"), range = c(0, 1), showgrid = FALSE, fixedrange = TRUE), tick)
    if (c0$tree_type == "classification") {
      sl <- attr(d, "sort_level"); lv_order <- c(sl, setdiff(c0$ylev, sl))
      greys <- c("#9AA0A6", "#C9CED6", "#5F6368", "#DADCE0", "#7A8088", "#B0B7C3", "#E8EAED")
      p <- plotly::plot_ly(source = "leaf")
      for (j in seq_along(lv_order)) { k <- lv_order[j]; y <- d$share[, k]
        col <- rep(if (j == 1) NAVY else greys[(j - 2) %% length(greys) + 1], nrow(d))
        p <- plotly::add_bars(p, x = d$xmid, y = y, width = d$pct, name = k, customdata = d$leaf, legendgroup = k, showlegend = FALSE,
          marker = list(color = col, line = list(color = ifelse(is_sel, NAVY, "#FFFFFF"), width = ifelse(is_sel, 3, 1))),
          hovertext = paste0(tip_base, sprintf("<br>%s: %.1f%%", k, 100 * y)), hoverinfo = "text", textposition = "none") }
      # Legend swatches come from separate, visible, empty traces (off the axis) rather than the first
      # bar, so the key always shows each class colour. They hold the colours at full opacity. They are added after the data traces so clicks and width
      # checks still see a real column first. Legend clicks are disabled so the key cannot toggle traces.
      for (j in seq_along(lv_order)) { k <- lv_order[j]; leg <- if (j == 1) NAVY else greys[(j - 2) %% length(greys) + 1]
        p <- plotly::add_bars(p, x = -1, y = 0, width = 0.01, name = k, legendgroup = k, visible = TRUE,
          marker = list(color = leg, pattern = list(shape = "")), hoverinfo = "skip", showlegend = TRUE) }
      p <- sl_layout(p, barmode = "stack", bargap = 0, xaxis = xa, yaxis = axis_sl("Share of rows", tickformat = ".0%", range = c(0, 1), fixedrange = TRUE),
                     legend = list(orientation = "h", x = 0, xanchor = "left", y = 1.02, yanchor = "bottom", itemclick = FALSE, itemdoubleclick = FALSE), hovermode = "closest")
    } else {
      tr <- sets()$Training; pr <- predict_tree(t, c0, tr); y <- c0$y[tr]
      xx <- with_local_seed(1, { xx <- numeric(length(y))
        for (k in seq_len(nrow(d))) { w <- which(pr$leaf == d$leaf[k]); xx[w] <- d$x0[k] + d$pct[k] * (0.1 + 0.8 * stats::runif(length(w))) }
        xx })
      yr <- range(y, na.rm = TRUE)
      p <- plotly::plot_ly(source = "leaf") %>%
        plotly::add_bars(x = d$xmid, y = rep(diff(yr) * 1.04, nrow(d)), base = rep(yr[1] - diff(yr) * 0.02, nrow(d)), width = d$pct, customdata = d$leaf, name = "Leaf",
          marker = list(color = ifelse(is_sel, "rgba(31,58,95,0.08)", "rgba(0,0,0,0.02)"), line = list(color = "#FFFFFF", width = 1)),
          hovertext = paste0(tip_base, sprintf("<br>Mean %s", vapply(d$mean, fmt_num, ""))), hoverinfo = "text", textposition = "none", showlegend = FALSE) %>%
        plotly::add_markers(x = xx, y = y, marker = list(color = "rgba(154,160,166,0.5)", size = 4), name = "Rows", hoverinfo = "skip", showlegend = FALSE) %>%
        plotly::add_segments(x = 0, xend = 1, y = mean(y), yend = mean(y), line = list(color = GREY, dash = "dot", width = 1.5), name = "Overall mean", hoverinfo = "text",
          text = sprintf("Overall mean %s (n = %s)", fmt_num(mean(y)), fmt_n(length(y))), showlegend = FALSE)
      for (k in seq_len(nrow(d))) p <- plotly::add_segments(p, x = d$x0[k] + d$pct[k] * 0.05, xend = d$x1[k] - d$pct[k] * 0.05, y = d$mean[k], yend = d$mean[k],
          line = list(color = if (is_sel[k]) NAVY else "#5F6368", width = 3),
          hoverinfo = "text", text = paste0(tip_base[k], "<br>Mean ", fmt_num(d$mean[k])), customdata = d$leaf[k], showlegend = FALSE)
      p <- sl_layout(p, xaxis = xa, yaxis = axis_sl(c0$y_name, fixedrange = TRUE), showlegend = FALSE, hovermode = "closest", bargap = 0)
    }
    # Clicks are mapped by the x position of the pointer to the column under it (plotly's own
    # click event snaps to the nearest trace point, which can belong to another leaf).
    p %>% plotly::config(displayModeBar = FALSE) %>% htmlwidgets::onRender(LEAF_CLICK_JS)
  })
  shiny::observeEvent(input$leaf_click_x, {
    id <- leaf_at_x(leaf_gd(), input$leaf_click_x)
    if (!is.null(id) && id %in% names(rv$tree$nodes)) rv$sel <- id
  })

  # ---------- report ----------
  mt <- shiny::reactive({ metrics_table(rv$tree, ctx(), shown_sets(), event_idx(), input$threshold %||% 0.5) })
  output$metrics_table <- DT::renderDT({
    df <- mt(); for (s in setdiff(names(df), "Metric")) df[[s]] <- vapply(seq_len(nrow(df)), function(r) { v <- df[[s]][r]; if (is.na(v)) "" else if (df$Metric[r] %in% c("N", "Splits")) fmt_n(v) else formatC(v, digits = 4, format = "f") }, "")
    df$Metric <- vapply(df$Metric, metric_label, "", classification = ctx()$tree_type == "classification")
    metric_dt(df)
  })

  hist_df <- shiny::reactive({
    g <- rv$go
    if (!is.null(g) && identical(n_splits(g$tree), n_splits(rv$tree))) return(list(df = g$history, label = g$method, chosen = g$chosen))
    s <- sets(); h <- split_history(rv$tree, ctx(), s$Training, s$Validation)
    list(df = data.frame(splits = h$splits, training = h$training, criterion = h$validation), label = "Validation", chosen = NA)
  })
  output$hist_plot <- plotly::renderPlotly({
    h <- hist_df(); df <- h$df
    p <- plotly::plot_ly(df, x = ~splits) %>% plotly::add_lines(y = ~training, name = "Training", line = list(color = GREY, width = 2))
    if (any(!is.na(df$criterion))) p <- plotly::add_lines(p, y = ~criterion, name = h$label, line = list(color = NAVY, width = 3))
    if (!is.na(h$chosen)) { yv <- df$criterion[df$splits == h$chosen]; p <- plotly::add_markers(p, x = h$chosen, y = yv, name = "Go chose", marker = list(color = NAVY, size = 12, symbol = "diamond")) }
    sl_layout(p, xaxis = axis_sl("Number of splits"), yaxis = axis_sl("R-square"), legend = list(orientation = "h", y = 1.15))
  })

  output$summary_card <- shiny::renderUI({
    df <- mt(); c0 <- ctx(); ss <- shown_sets()
    hold <- if ("Test" %in% names(df)) "Test" else if ("Validation" %in% names(df)) "Validation" else "Training"
    r2 <- df[[hold]][df$Metric == "RSquare"]; n <- df[[hold]][df$Metric == "N"]
    txt <- if (c0$tree_type == "regression") sprintf("The tree explains %.0f%% of the variance in %s on %s data (n = %s).", 100 * r2, c0$y_name, hold, fmt_n(n))
           else sprintf("On %s data (n = %s) the tree misclassifies %.1f%% of rows; AUC %.2f; entropy R-square %.2f.", hold, fmt_n(n), 100 * df[[hold]][df$Metric == "Misclassification"], df[[hold]][df$Metric == "AUC"], r2)
    cav <- c(if (hold == "Training") "These are in-sample numbers: they flatter the tree.", if (n < sn()) sprintf("Fewer than %d rows: treat this with caution.", sn()),
             if (hold != "Training" && is.finite(df$Training[df$Metric == "RSquare"]) && df$Training[df$Metric == "RSquare"] - r2 > 0.1) "Training R-square is much higher than on held-out rows: the tree may be overfitting; try Go.")
    htmltools::tags$div(class = "card gcard summary", `data-gloss` = "summary_card", htmltools::tags$div(class = "card-body", htmltools::tags$p(class = "headline", txt, info("summary_card")), lapply(cav, function(x) htmltools::tags$p(class = "note", x))))
  })

  output$report_body <- shiny::renderUI({
    c0 <- ctx()
    if (c0$tree_type == "regression") bslib::layout_columns(col_widths = c(6, 6),
      gcard("Actual vs predicted", "actual_vs_pred", plotly::plotlyOutput("avp_plot", height = "300px")),
      gcard("Residuals", "residuals", plotly::plotlyOutput("resid_plot", height = "300px")))
    else htmltools::tagList(
      if (c0$K == 2) tinput(shiny::sliderInput("threshold", lab(paste0("Decision threshold for Prob[", input$event_level, "]"), "threshold"), 0.05, 0.95, shiny::isolate(input$threshold %||% 0.5), 0.01, width = "100%"), "threshold"),
      gcard("Confusion matrix by set", "confusion", shiny::uiOutput("conf_html")),
      bslib::layout_columns(col_widths = c(6, 6),
        gcard("ROC curve", "roc", plotly::plotlyOutput("roc_plot", height = "300px")),
        gcard("Lift curve", "lift", plotly::plotlyOutput("lift_plot", height = "300px"))))
  })

  output$conf_html <- shiny::renderUI({
    c0 <- ctx(); ss <- shown_sets()
    htmltools::tags$div(class = "conf-row", lapply(names(ss), function(s) {
      tab <- confusion(rv$tree, c0, ss[[s]], event_idx(), input$threshold %||% 0.5)
      htmltools::tags$div(class = "conf", htmltools::tags$h6(s, " ", n_badge(length(ss[[s]]), sn())),
        htmltools::tags$table(class = "table table-sm conf-table", htmltools::tags$tr(htmltools::tags$th(class = "gtip", `data-gloss` = "confusion", `data-bs-title` = gloss("confusion"), "Actual \\ Predicted"),
          lapply(colnames(tab), function(k) htmltools::tags$th(class = "gtip", `data-gloss` = "predicted", `data-bs-title` = gloss("predicted"), k))),
          lapply(rownames(tab), function(r) htmltools::tags$tr(htmltools::tags$th(class = "gtip", `data-gloss` = "y_var", `data-bs-title` = gloss("y_var"), r), lapply(colnames(tab), function(k) htmltools::tags$td(class = if (r == k) "diag", tab[r, k]))))))
    }))
  })

  curve_plot <- function(kind) {
    c0 <- ctx(); ss <- shown_sets(); ev <- event_idx() %||% 1L
    p <- plotly::plot_ly()
    for (s in names(ss)) {
      pr <- predict_tree(rv$tree, c0, ss[[s]]); pos <- c0$y[ss[[s]]] == ev
      if (kind == "roc") { d <- roc_points(pr$probs[, ev], pos); p <- plotly::add_lines(p, x = d$fpr, y = d$tpr, name = sprintf("%s (n=%s, AUC %.3f)", s, fmt_n(length(pos)), auc_binary(pr$probs[, ev], pos)), line = list(color = SET_COLORS[[s]], width = if (s == "Training") 2 else 3)) }
      else { d <- lift_points(pr$probs[, ev], pos); p <- plotly::add_lines(p, x = d$portion, y = d$lift, name = sprintf("%s (n=%s)", s, fmt_n(length(pos))), line = list(color = SET_COLORS[[s]], width = if (s == "Training") 2 else 3)) }
    }
    ttl <- paste0("Event: ", c0$ylev[ev])
    if (kind == "roc") sl_layout(p %>% plotly::add_segments(x = 0, xend = 1, y = 0, yend = 1, line = list(color = LIGHT, dash = "dot"), showlegend = FALSE),
      xaxis = axis_sl("False positive rate"), yaxis = axis_sl("True positive rate"), title = list(text = ttl, font = list(size = 12)), legend = list(orientation = "h", y = -0.25))
    else sl_layout(p, xaxis = axis_sl("Portion of rows (highest scores first)", tickformat = ".0%"), yaxis = axis_sl("Lift"), title = list(text = ttl, font = list(size = 12)), legend = list(orientation = "h", y = -0.25))
  }
  output$roc_plot <- plotly::renderPlotly(curve_plot("roc"))
  output$lift_plot <- plotly::renderPlotly(curve_plot("lift"))

  output$avp_plot <- plotly::renderPlotly({
    c0 <- ctx(); ss <- shown_sets(); p <- plotly::plot_ly()
    for (s in names(ss)) { pr <- predict_tree(rv$tree, c0, ss[[s]]); p <- plotly::add_markers(p, x = pr$pred, y = c0$y[ss[[s]]], name = sprintf("%s (n=%s)", s, fmt_n(length(ss[[s]]))), marker = list(color = SET_COLORS[[s]], size = 5, opacity = 0.5)) }
    rg <- range(c0$y); sl_layout(p %>% plotly::add_segments(x = rg[1], xend = rg[2], y = rg[1], yend = rg[2], line = list(color = GREY, dash = "dot"), showlegend = FALSE), xaxis = axis_sl("Predicted"), yaxis = axis_sl("Actual"))
  })
  output$resid_plot <- plotly::renderPlotly({
    c0 <- ctx(); ss <- shown_sets(); p <- plotly::plot_ly()
    for (s in names(ss)) { pr <- predict_tree(rv$tree, c0, ss[[s]]); p <- plotly::add_markers(p, x = pr$pred, y = c0$y[ss[[s]]] - pr$pred, name = s, marker = list(color = SET_COLORS[[s]], size = 5, opacity = 0.5)) }
    sl_layout(p, xaxis = axis_sl("Predicted"), yaxis = axis_sl("Actual - predicted"))
  })

  output$contrib_plot <- plotly::renderPlotly({
    cc <- column_contributions(rv$tree, ctx()); cc <- cc[cc$Splits > 0, ]
    shiny::validate(shiny::need(nrow(cc) > 0, "No splits yet."))
    cc <- cc[order(cc$Portion), ]
    plotly::plot_ly(cc, x = ~Portion, y = ~factor(Variable, levels = Variable), type = "bar", orientation = "h", marker = list(color = NAVY),
      text = ~sprintf("%.1f%% (%d split%s)", 100 * Portion, Splits, ifelse(Splits == 1, "", "s")), textposition = "outside", hoverinfo = "text") %>%
      sl_layout(xaxis = axis_sl("Share of total", tickformat = ".0%", range = c(0, 1.15)), yaxis = axis_sl(""))
  })
  output$leaf_table <- DT::renderDT({ lr <- leaf_report(rv$tree, ctx()); lr$Flag <- ifelse(lr$small, paste0("n<", sn()), ""); lr$small <- NULL; for (k in names(lr)) if (is.numeric(lr[[k]]) && k != "n") lr[[k]] <- round(lr[[k]], 4); dt_opts(lr, 8) })

  pred_frame <- function() {
    c0 <- ctx(); p <- prep_ok(); pt <- part(); all <- seq_len(nrow(p$data)); pr <- predict_tree(rv$tree, c0, all)
    df <- data.frame(Row = all, Set = as.character(pt), Leaf = pr$leaf, stringsAsFactors = FALSE)
    df[[c0$y_name]] <- p$data[[c0$y_name]]
    if (c0$tree_type == "regression") df$Predicted <- pr$pred
    else { df$Predicted <- c0$ylev[predict_class(pr$probs, c0, event_idx(), input$threshold %||% 0.5)]; for (k in seq_len(c0$K)) df[[paste0("Prob[", c0$ylev[k], "]")]] <- pr$probs[, k] }
    df
  }
  output$dl_leaves <- shiny::downloadHandler("leaf_report.csv", function(file) utils::write.csv(leaf_report(rv$tree, ctx()), file, row.names = FALSE))
  output$dl_nodes <- shiny::downloadHandler("node_rules.csv", function(file) { t <- rv$tree; ids <- names(t$nodes); ids <- ids[order(as.numeric(ids))]
    utils::write.csv(data.frame(Node = ids, Leaf = ids %in% leaf_ids(t), Rule = vapply(ids, function(i) node_path(t, i), ""), Summary = vapply(ids, function(i) node_label(t, ctx(), i), "")), file, row.names = FALSE) })
  output$dl_preds <- shiny::downloadHandler("predictions.csv", function(file) utils::write.csv(pred_frame(), file, row.names = FALSE))
  output$dl_rcode <- shiny::downloadHandler("tree_rules.R", function(file) writeLines(export_r(rv$tree, ctx()), file))
  output$dl_sql <- shiny::downloadHandler("tree_rules.sql", function(file) writeLines(export_sql(rv$tree, ctx()), file))

  # ---------- score ----------
  score_raw <- shiny::reactive({ f <- input$score_file; shiny::req(f); tryCatch(clean_columns(read_data_file(f$datapath, f$name)), error = function(e) { notify_err(e); NULL }) })
  req_vars <- shiny::reactive({ v <- tree_split_vars(rv$tree); if (!length(v)) character(0) else v })
  output$score_required <- shiny::renderUI({
    v <- req_vars()
    htmltools::tags$p(class = "note", if (length(v)) paste0("Required columns (used by the tree): ", paste(v, collapse = ", "), ".") else "The tree has no splits yet: every row gets the overall prediction.")
  })
  output$score_map <- shiny::renderUI({
    df <- score_raw(); shiny::req(df); v <- req_vars(); miss <- setdiff(v, names(df))
    if (!length(miss)) return(htmltools::tags$p(class = "note ok", "All required columns found by name."))
    htmltools::tagList(htmltools::tags$p(class = "warn", "Some columns were not found by name. Pick the matching column:"),
      lapply(seq_along(miss), function(i) tinput(shiny::selectInput(paste0("map_", i), miss[i], c("(none: treat as missing)" = "", names(df))), "column_map")))
  })
  shiny::observeEvent(input$btn_score, act({
    df <- score_raw(); shiny::req(df); c0 <- ctx(); v <- req_vars(); miss <- setdiff(v, names(df))
    map <- list(); for (i in seq_along(miss)) { m <- input[[paste0("map_", i)]]; map[[miss[i]]] <- if (!is.null(m) && nzchar(m)) m else "" }
    rv$score <- score_rows(rv$tree, c0, df, map, event_idx(), input$threshold %||% 0.5, isTRUE(input$include_probs))
    rv$score_meta <- list(file = input$score_file$name, map = map, include_probs = isTRUE(input$include_probs))
    rl_add(rv, "score", "Score a new file", input$score_file$name %||% "file", rc_score_lines(rv$score_meta), "scored")
  }))
  output$score_table <- DT::renderDT({ s <- rv$score; shiny::req(s); dt_opts(s$out, 10, data_cols = intersect(names(s$out), names(tryCatch(score_raw(), error = function(e) NULL)))) })
  output$score_summary <- shiny::renderUI({
    s <- rv$score; shiny::req(s); o <- s$out; c0 <- ctx()
    dist <- if (c0$tree_type == "regression") sprintf("Predicted %s: mean %s, range %s to %s.", c0$y_name, fmt_num(mean(o$Predicted)), fmt_num(min(o$Predicted)), fmt_num(max(o$Predicted)))
            else paste0("Predicted classes: ", paste(sprintf("%s %s (%.1f%%)", names(table(o$Predicted)), table(o$Predicted), 100 * as.numeric(table(o$Predicted)) / nrow(o)), collapse = ", "), ".")
    htmltools::tags$div(class = "card gcard summary", `data-gloss` = "score_upload", htmltools::tags$div(class = "card-body",
      htmltools::tags$p(class = "headline", sprintf("Scored %s rows. ", fmt_n(nrow(o))), n_badge(nrow(o), sn())), htmltools::tags$p(dist),
      htmltools::tags$p(htmltools::tags$span(sprintf("%d row(s) with an unseen level", sum(o$Unseen_level)), info("unseen_level")), " \u00b7 ", htmltools::tags$span(sprintf("%d row(s) used the missing rule", sum(o$Missing_X)), info("missing_flag"))),
      if (!is.null(s$met)) htmltools::tags$p("The file has Y: ", paste(sprintf("%s %s", names(s$met), vapply(s$met, function(v) formatC(v, digits = 4, format = "fg"), "")), collapse = " \u00b7 "))))
  })
  output$dl_scored <- shiny::downloadHandler("scored.csv", function(file) { s <- rv$score; shiny::req(s); utils::write.csv(s$out, file, row.names = FALSE) })

  # ---------- tab 6 ----------
  shiny::observe({
    p <- prep_ok(); t <- rv$tree; shiny::req(t)
    sv <- tree_split_vars(t)
    shiny::updateCheckboxGroupInput(session, "tv_vars", choices = p$x_vars, selected = sv)
  })
  fit_tv <- function(vars) {
    p <- prep_ok(); s <- sets(); cc <- column_contributions(rv$tree, ctx())$Variable
    shiny::withProgress(message = "Fitting the model and relative weights", value = 0.05, {
      nsub <- 2^length(vars) - 1
      prog <- function(f) shiny::setProgress(value = 0.05 + 0.9 * f, detail = sprintf("subset model %s of %s", format(round(f * nsub), big.mark = ","), format(nsub, big.mark = ",")))
      tv <- tryCatch(fit_tree_vars_model(p, s$Training, vars, event = input$event_level, other_sets = s[c("Validation", "Test")], contrib_order = cc, progress = prog), error = function(e) structure(list(msg = friendly_msg(e)), class = "tv_err"))
    })
    rv$tv <- tv; rv$tv_vars <- if (inherits(tv, "tv_err")) NULL else vars
    if (!inherits(tv, "tv_err")) rl_add(rv, "model", "Tree-variables model", sprintf("%d variable%s", length(vars), if (length(vars) == 1) "" else "s"), rc_tv_lines(vars, cc), "tv")
    if (!inherits(tv, "tv_err")) { rv$prof <- profiler_defaults(tv); shiny::updateCheckboxGroupInput(session, "prof_lock", choices = tv$vars, selected = character(0)) }
  }
  shiny::observeEvent(input$btn_refit, fit_tv(input$tv_vars %||% character(0)))
  shiny::observeEvent(list(rv$tree, input$tabs), {
    if (identical(input$tabs, "model")) { sv <- tree_split_vars(rv$tree); cur <- rv$tv
      if (is.null(cur) || inherits(cur, "tv_err") || !setequal(cur$vars, sv)) fit_tv(sv) }
  })
  tv_ok <- shiny::reactive({ tv <- rv$tv; shiny::validate(shiny::need(!is.null(tv), "Open this tab after the tree has at least one split, or choose variables and press Refit.")); shiny::validate(shiny::need(!inherits(tv, "tv_err"), if (inherits(tv, "tv_err")) tv$msg else "")); tv })

  output$tv_badge <- shiny::renderUI({
    tv <- tv_ok(); key <- switch(tv$kind, OLS = "ols", Logistic = "logistic", Multinomial = "multinomial", "polr")
    htmltools::tags$div(class = "model-badge", id = "model-badge", `data-kind` = tv$kind, htmltools::tags$span(class = "gtip", `data-gloss` = key, `data-bs-title` = gloss(key), tabindex = "0", paste("Model:", tv$kind)),
      htmltools::tags$br(), htmltools::tags$span(class = "gtip", `data-gloss` = if (tv$kind == "OLS") "lmg" else "dominance", `data-bs-title` = gloss(if (tv$kind == "OLS") "lmg" else "dominance"), tabindex = "0",
      paste("Weights:", if (tv$kind == "OLS") "LMG of R-square" else "general dominance of McFadden pseudo-R-square")))
  })
  output$tv_notices <- shiny::renderUI({ tv <- tv_ok(); if (!length(tv$notices) && !any(tv$vif$VIF > 5)) return(NULL)
    htmltools::tags$div(class = "alert alert-warning", lapply(c(tv$notices, if (any(tv$vif$VIF > 5)) "Some terms have VIF above 5: the coefficients are unstable, but the relative weights are still fair shares."), htmltools::tags$p)) })
  output$tv_fit <- DT::renderDT({
    tv <- tv_ok(); fl <- c(list(Training = tv$fit), tv$set_fit); keys <- names(tv$fit)
    df <- data.frame(Metric = keys, stringsAsFactors = FALSE)
    for (s in names(fl)) df[[s]] <- vapply(keys, function(k) { v <- fl[[s]][[k]]; if (is.null(v)) "" else if (k == "N") fmt_n(v) else formatC(v, digits = 4, format = "f") }, "")
    df$Metric <- vapply(df$Metric, metric_label, "")
    metric_dt(df)
  })
  output$weights_plot <- plotly::renderPlotly({
    tv <- tv_ok(); w <- tv$weights[order(tv$weights$pct), ]
    plotly::plot_ly(w, x = ~pct, y = ~factor(Variable, levels = Variable), type = "bar", orientation = "h", marker = list(color = NAVY),
      text = ~sprintf("%.1f%%", pct), textposition = "outside", hoverinfo = "text", hovertext = ~sprintf("%s: %.1f%% of total; raw %s share %.4f (Training n = %s)", Variable, pct, tv$stat_name, raw, fmt_n(tv$fit$N))) %>%
      sl_layout(title = list(text = sprintf("Total %s = %.3f (Training n = %s)%s", tv$stat_name, tv$total, fmt_n(tv$fit$N), if (isTRUE(tv$approx_weights)) " (approximate: separation)" else ""), font = list(size = 13)),
                xaxis = axis_sl("% of total", range = c(0, max(w$pct) * 1.25)), yaxis = axis_sl("")) %>% plotly::config(displayModeBar = FALSE)
  })
  output$weights_readout <- shiny::renderUI({ tv <- tv_ok(); w <- tv$weights[1, ]
    htmltools::tags$p(class = "readout", sprintf("%s accounts for %.0f%% of the explained %s (%s %.2f, Training n = %s).", w$Variable, w$pct, if (tv$kind == "OLS") "variance" else "fit",
      if (tv$kind == "OLS") "R-square" else "McFadden", tv$total, fmt_n(tv$fit$N)), if (tv$kind != "OLS") htmltools::tags$span(class = "note", " McFadden values of 0.2-0.4 already indicate a good fit.")) })
  output$coef_table <- DT::renderDT({ tv <- tv_ok(); cf <- tv$coef; for (k in names(cf)) if (is.numeric(cf[[k]])) cf[[k]] <- signif(cf[[k]], 4); dt_opts(cf, 8) })
  output$vif_table <- DT::renderDT({ tv <- tv_ok(); v <- tv$vif; v$VIF <- round(v$VIF, 2); dt_opts(v, 8) })

  # Profiler
  output$prof_grid <- shiny::renderUI({
    tv <- tv_ok()
    htmltools::tags$div(class = "prof-grid", id = "prof-grid", lapply(seq_along(tv$xnames), function(i) {
      v <- tv$xnames[i]; x <- tv$data[[v]]
      ctl <- if (is.factor(x)) shiny::selectInput(paste0("pin_", i), NULL, levels(x), selected = shiny::isolate(rv$prof[[v]]))
             else shiny::numericInput(paste0("pin_", i), NULL, value = signif(shiny::isolate(rv$prof[[v]]), 6), step = signif(diff(range(x)) / 40, 2))
      htmltools::tags$div(class = "prof-cell", id = paste0("prof-cell-", i), `data-gloss` = "profiler",
        htmltools::tags$div(class = "prof-title", tv$vars[i], info("current_value")),
        plotly::plotlyOutput(paste0("prof_", i), height = if (tv$kind %in% c("Multinomial", "Proportional odds")) "320px" else "220px"), tinput(ctl, "current_value"))
    }))
  })
  lapply(seq_len(WEIGHT_CAP_OLS), function(i) {
    output[[paste0("prof_", i)]] <- plotly::renderPlotly({
      tv <- tv_ok(); shiny::req(i <= length(tv$xnames)); st <- rv$prof; shiny::req(st)
      profile_cell_plot(tv, st, i, ci = isTRUE(input$prof_ci), pi = isTRUE(input$prof_pi), points = isTRUE(input$prof_points), colorize = isTRUE(input$prof_color))
    })
    shiny::observeEvent(input[[paste0("pin_", i)]], {
      tv <- rv$tv; if (is.null(tv) || inherits(tv, "tv_err") || i > length(tv$xnames)) return()
      v <- tv$xnames[i]; val <- input[[paste0("pin_", i)]]; if (is.null(val) || (is.numeric(val) && is.na(val))) return()
      if (!identical(as.character(val), as.character(rv$prof[[v]])) && !(is.numeric(val) && isTRUE(abs(val - as.numeric(rv$prof[[v]])) < 1e-9))) { st <- rv$prof; st[[v]] <- val; rv$prof <- st }
    }, ignoreInit = TRUE)
    shiny::observeEvent(input[[paste0("plotly_click-prof_", i)]], {
      ed <- tryCatch(jsonlite::fromJSON(input[[paste0("plotly_click-prof_", i)]]), error = function(e) NULL)
      tv <- rv$tv; if (is.null(ed) || is.null(tv) || inherits(tv, "tv_err")) return()
      set_prof_value(i, if (is.data.frame(ed)) ed$x[1] else ed$x[[1]])
    })
    shiny::observeEvent(input[[paste0("plotly_relayout-prof_", i)]], {
      ed <- tryCatch(jsonlite::fromJSON(input[[paste0("plotly_relayout-prof_", i)]]), error = function(e) NULL)
      x0 <- ed[["shapes[0].x0"]]; tv <- rv$tv; if (is.null(x0) || is.null(tv) || inherits(tv, "tv_err")) return()
      set_prof_value(i, x0)
    })
  })
  set_prof_value <- function(i, x) {
    tv <- rv$tv; v <- tv$xnames[i]
    if (v %in% make.names(input$prof_lock %||% character(0))) { shiny::showNotification(paste(tv$vars[i], "is locked."), type = "warning"); return() }
    xx <- tv$data[[v]]; st <- rv$prof
    if (is.factor(xx)) { lv <- levels(xx); st[[v]] <- if (is.character(x)) x else lv[max(1, min(length(lv), round(as.numeric(x)) + 1))] }
    else { val <- min(max(as.numeric(x), min(xx)), max(xx)); if (all(xx == round(xx)) && length(unique(xx)) <= 10) val <- round(val); st[[v]] <- val }
    rv$prof <- st
    if (is.factor(xx)) shiny::updateSelectInput(session, paste0("pin_", i), selected = st[[v]]) else shiny::updateNumericInput(session, paste0("pin_", i), value = signif(st[[v]], 6))
  }
  sync_pins <- function() { tv <- rv$tv; for (i in seq_along(tv$xnames)) { v <- tv$xnames[i]; if (is.factor(tv$data[[v]])) shiny::updateSelectInput(session, paste0("pin_", i), selected = rv$prof[[v]]) else shiny::updateNumericInput(session, paste0("pin_", i), value = signif(rv$prof[[v]], 6)) } }
  shiny::observeEvent(input$prof_reset, { tv <- tv_ok(); d <- profiler_defaults(tv); st <- rv$prof; lk <- make.names(input$prof_lock %||% character(0))
    for (v in tv$xnames) if (!(v %in% lk)) st[[v]] <- d[[v]]; rv$prof <- st; sync_pins() })
  shiny::observeEvent(input$prof_setrow, { tv <- tv_ok(); i <- round(input$prof_row %||% 1)
    if (i < 1 || i > nrow(tv$data)) { shiny::showNotification(sprintf("Row must be between 1 and %d (the model's Training rows).", nrow(tv$data)), type = "warning"); return() }
    rv$prof <- settings_from_row(tv, i, rv$prof, make.names(input$prof_lock %||% character(0))); sync_pins() })
  prof_pred <- shiny::reactive({ tv <- tv_ok(); st <- rv$prof; shiny::req(st); profiler_predict(tv, settings_frame(tv, st)) })
  output$prof_prediction <- shiny::renderUI({
    tv <- tv_ok(); pp <- prof_pred(); lev <- leverage_check(tv, rv$prof)
    txt <- if (tv$kind == "OLS") sprintf("Predicted %s = %s (95%% CI %s to %s; prediction interval %s to %s)", tv$y_orig, fmt_num(pp$fit), fmt_num(pp$ci_lo), fmt_num(pp$ci_hi), fmt_num(pp$pi_lo), fmt_num(pp$pi_hi))
           else if (tv$kind == "Logistic") sprintf("Prob[%s] = %.3f (95%% CI %.3f to %.3f)", tv$levels[2], pp$fit, pp$ci_lo, pp$ci_hi)
           else paste0(paste(sprintf("Prob[%s] = %.3f", names(pp), as.numeric(pp[1, ])), collapse = " \u00b7 "), " (no bands for this model in v1.0)")
    htmltools::tags$div(class = "prof-pred", id = "prof-pred", `data-pred` = paste(signif(as.numeric(pp[1, if (tv$kind %in% c("OLS", "Logistic")) 1 else seq_len(ncol(pp))]), 12), collapse = ","),
      htmltools::tags$span(class = "gtip", `data-gloss` = "predicted", `data-bs-title` = gloss("predicted"), tabindex = "0", txt), " ", n_badge(tv$fit$N, sn()),
      if (!is.null(lev) && lev$warn) htmltools::tags$span(class = "badge-small gtip", `data-gloss` = "extrapolation", `data-bs-title` = gloss("extrapolation"), tabindex = "0", sprintf("Possible extrapolation (leverage %.3f > %.3f)", lev$h, lev$limit)))
  })
  shiny::observeEvent(input$prof_remember, { tv <- tv_ok(); pp <- prof_pred()
    row <- data.frame(Scenario = input$scen_name %||% "Scenario", t(unlist(lapply(rv$prof, as.character))), check.names = FALSE, stringsAsFactors = FALSE)
    names(row)[-1] <- tv$vars
    if (tv$kind %in% c("OLS", "Logistic")) row$Prediction <- signif(pp$fit, 6) else for (k in names(pp)) row[[paste0("Prob[", k, "]")]] <- signif(pp[[k]], 6)
    rv$scen <- if (is.null(rv$scen) || !identical(names(rv$scen), names(row))) row else rbind(rv$scen, row)
    shiny::updateTextInput(session, "scen_name", value = paste("Scenario", nrow(rv$scen) + 1)) })
  output$scen_table <- DT::renderDT({ shiny::req(rv$scen); dt_opts(rv$scen, 8, data_cols = names(rv$scen)[!names(rv$scen) %in% names(COLUMN_KEYS) & !startsWith(names(rv$scen), "Prob[")]) })
  output$dl_scen <- shiny::downloadHandler("scenarios.csv", function(file) utils::write.csv(rv$scen %||% data.frame(), file, row.names = FALSE))

  # ---------- v1.3 R Code tab (AT27) ----------
  rcode_state <- shiny::reactive({
    shiny::req(rv$spec, rv$src, rv$tree)
    p <- prep_ok(); sp <- rv$spec; hv <- hx$hv
    eda <- if (isTRUE(rv$visited[["eda"]]) && !is.null(input$eda_vars)) { fv <- input$eda_filter_var %||% ""
      list(vars = input$eda_vars, filter_var = fv, range = if (nzchar(fv) && is.numeric(p$data[[fv]])) input$eda_filter_range else NULL,
           levels = if (nzchar(fv) && !is.numeric(p$data[[fv]])) (input$eda_filter_levels %||% character(0)) else NULL,
           cor_method = input$eda_cor_method %||% "pearson", cor_order = input$eda_cor_order %||% "sorted", dist_var = input$eda_dist_var %||% p$y,
           dist_type = input$eda_dist_type %||% "hist", pair_x = input$eda_pair_x %||% p$y, pair_y = input$eda_pair_y %||% p$y, plots = rv$eda_plots) }
    list(src = rv$src, dlog = rv$dlog, final = list(assigned = stats::setNames(sp$assigned, sp$column), role = stats::setNames(sp$role, sp$column)),
         y_var = input$y_var, event_level = if (p$tree_type == "classification") input$event_level else NULL, lump = isTRUE(input$lump),
         part = rv$part, settings0 = if (length(rv$tlog)) rv$tlog[[1]]$settings else cur_settings(), settings = cur_settings(), tlog = rv$tlog, tlog_all = rl_tree_steps(rv), runlog = rv$runlog,
         threshold = input$threshold %||% 0.5, tv_vars = if (!is.null(rv$tv) && !inherits(rv$tv, "tv_err")) rv$tv_vars else NULL,
         score = if (!is.null(rv$score)) rv$score_meta else NULL,
         hier_blocks = if (!is.null(hv$res) && !inherits(hv$res, "hier_err")) hv$fit_blocks else NULL, eda = eda, indirect = rv$ie_code, autodash = rv$ad_code, othermethods = rv$om_code, othermethods_si = rv$om_si_code, othermethods_cmp = rv$om_cmp_code, othermethods_er = rv$om_er_code, othermethods_ex = rv$om_ex_code)
  })
  rcode_lines <- shiny::reactive(rcode_build(rcode_state()))
  output$rcode_view <- shiny::renderUI({
    L <- rcode_lines(); eng <- grep("^# Engine: ", L); hdr <- grep("^# Step [0-9]+\\. ", L)
    esc <- function(x) htmltools::htmlEscape(x)
    hl <- function(lines) htmltools::HTML(paste(vapply(lines, function(l) {
      if (grepl("^# Step [0-9]+\\. ", l)) sprintf('<span class="rc-h" id="rc-step-%s">%s</span>', sub("^# Step ([0-9]+)\\..*", "\\1", l), esc(l))
      else if (grepl("^\\s*#", l)) sprintf('<span class="rc-c">%s</span>', esc(l))
      else { m <- regexpr("\\s+#\\s[^\"']*$", l); if (m > 0) paste0(esc(substr(l, 1, m - 1)), '<span class="rc-c">', esc(substring(l, m)), "</span>") else esc(l) }
    }, ""), collapse = "\n"))
    e1 <- eng[1] - 1L; e2 <- hdr[1] - 2L
    head_l <- L[seq_len(e1 - 1L)]; eng_l <- L[e1:e2]; steps_l <- L[(e2 + 1L):length(L)]
    titles <- sub("^# Step [0-9]+\\. ", "", L[hdr])
    pre <- function(lines) htmltools::HTML(paste0('<pre class="rc-pre"><code>', hl(lines), "\n</code></pre>"))   # raw HTML: no indentation inside <pre>
    htmltools::tagList(
      htmltools::tags$nav(class = "rc-outline", `aria-label` = "Script steps", lapply(seq_along(titles), function(k)
        htmltools::tags$a(href = paste0("#rc-step-", k), class = "rc-step-link gtip", `data-gloss` = "rcode_step", `data-bs-title` = gloss("rcode_step"), htmltools::tags$span(class = "rc-num", k), titles[k]))),
      htmltools::tags$div(class = "rc-code", id = "rcode_box", `data-lines` = length(L),
        pre(head_l),
        htmltools::tags$details(class = "rc-engine", htmltools::tags$summary(class = "gtip", `data-gloss` = "rcode_engine", `data-bs-title` = gloss("rcode_engine"),
          `data-label` = sprintf("Engine: %d app functions (%s lines), copied verbatim so the numbers match. Included in Copy and Download.", rcode_engine()$n, fmt_n(length(eng_l)))),
          pre(eng_l)),
        pre(steps_l)))
  })
  output$rcode_summary <- shiny::renderUI({
    st <- rcode_state(); n_t <- length(st$tlog_all %||% st$tlog); n_d <- length(st$dlog)
    htmltools::tags$p(class = "rc-sum", htmltools::tags$span(class = "rc-chip", sprintf("%d data step%s", n_d, if (n_d == 1) "" else "s")),
      htmltools::tags$span(class = "rc-chip", sprintf("%d tree step%s", n_t, if (n_t == 1) "" else "s")),
      htmltools::tags$span(class = "rc-chip", sprintf("%d split%s", n_splits(rv$tree), if (n_splits(rv$tree) == 1) "" else "s")),
      if (!is.null(st$tv_vars)) htmltools::tags$span(class = "rc-chip", "model"), if (!is.null(st$score)) htmltools::tags$span(class = "rc-chip", "scoring"),
      htmltools::tags$span(class = "rc-chip", sprintf("%d logged run%s", length(st$runlog), if (length(st$runlog) == 1) "" else "s")),
      if (!is.null(st$hier_blocks)) htmltools::tags$span(class = "rc-chip", "hierarchical"), if (!is.null(st$eda)) htmltools::tags$span(class = "rc-chip", "EDA"))
  })
  output$dl_session_r <- shiny::downloadHandler("decision_tree_pro_session.R", function(file) writeLines(rcode_lines(), file, useBytes = TRUE))
  output$dl_session_rmd <- shiny::downloadHandler("decision_tree_pro_session.Rmd", function(file) writeLines(rcode_rmd(rcode_lines()), file, useBytes = TRUE))

  # ---------- v1.3 step navigation progress (AT29) ----------
  shiny::observeEvent(input$tabs, { v <- rv$visited %||% list(); v[[input$tabs]] <- TRUE; rv$visited <- v })
  shiny::observe({
    done <- c(data = !is.null(rv$raw), eda = isTRUE(rv$visited[["eda"]]), partition = !is.null(rv$raw) && !inherits(prep(), "prep_error"),
              tree = !is.null(rv$tree) && n_splits(rv$tree) > 0, report = !is.null(rv$tree) && n_splits(rv$tree) > 0,
              model = !is.null(rv$tv) && !inherits(rv$tv, "tv_err"), score = !is.null(rv$score),
              hier = !is.null(hx$hv$res) && !inherits(hx$hv$res, "hier_err"), indirect = !is.null(ixs$res()),
              othermethods = !is.null(omx$rules()) || !is.null(omx$si()) || !is.null(omx$er()) || !is.null(omx$cmp()), predictive = !is.null(pdx$res()), whatif = !is.null(wix$res()), causal = !is.null(cfx$res()), autodash = !is.null(adx$res()), ai_studio = !is.null(aix$res()), ai_summary = !is.null(aisx$res()),
              rcode = isTRUE(rv$visited[["rcode"]]))
    session$sendCustomMessage("dtp_progress", list(done = as.list(done)))
  })

  # test hook
  shiny::exportTestValues(n_splits = n_splits(rv$tree), tree_type = ctx()$tree_type, sel = rv$sel,
                          set_sizes = vapply(sets(), length, integer(1)), tv_kind = if (!is.null(rv$tv) && !inherits(rv$tv, "tv_err")) rv$tv$kind else NA)
  hx <- hier_eda_server(input, output, session, rv, prep_ok, shiny::reactive(input$event_level))
  adx <- autodash_server(input, output, session, rv, prep_ok, sets, ctx, shiny::reactive(input$event_level), sn)
  ixs <- indirect_server(input, output, session, rv, prep_ok, shiny::reactive(input$event_level))
  omx <- othermethods_server(input, output, session, rv, prep_ok, sets, sn, shiny::reactive(input$event_level))
  pdx <- predictive_server(input, output, session, rv, prep_ok, sets, sn, shiny::reactive(input$event_level))   # AT42 hook (M3)
  project_snapshot <- function() {
    shiny::req(rv$raw, rv$spec)
    state <- shiny::reactiveValuesToList(rv)
    inputs <- stats::setNames(lapply(DTP_PROJECT_INPUTS, function(nm) input[[nm]]), DTP_PROJECT_INPUTS)
    dtp_project_create(state, inputs, sets(), pdx$snapshot(), input$tree_offsets %||% list())
  }
  output$project_save <- shiny::downloadHandler(filename = function() "decision_tree_project.dtp.rds", content = function(file) saveRDS(project_snapshot(), file, version = 3))
  shiny::outputOptions(output, "project_save", suspendWhenHidden = FALSE)
  project_start_load <- function(f) {
    obj <- tryCatch(dtp_project_read(f$datapath), error = function(e) e)
    if (inherits(obj, "error")) { rv$project_message <- conditionMessage(obj); rv$project_error <- TRUE; return() }
    # Validate the prepared frame and split before changing the live session.
    ins <- obj$tree$inputs
    prepared <- tryCatch(prepare_model_data(obj$dataset$raw, obj$dataset$spec, ins$y_var, obj$dataset$levels, lump = isTRUE(ins$lump)), error = function(e) NULL)
    ix <- sort(unlist(obj$partition$indices, use.names = FALSE))
    if (is.null(prepared) || !identical(as.integer(ix), seq_len(nrow(prepared$data)))) { rv$project_message <- "Could not load this project. Its data and partition do not match."; rv$project_error <- TRUE; return() }
    models <- tryCatch(dtp_project_unpack_models(obj$predictive$models), error = function(e) e)
    if (inherits(models, "error")) { rv$project_message <- "Could not load this project. A fitted model could not be restored."; rv$project_error <- TRUE; return() }
    rv$project_loading <- TRUE; rv$project_message <- NULL; rv$project_error <- FALSE; rv$tree <- NULL
    for (nm in names(obj$dataset)) rv[[nm]] <- obj$dataset[[nm]]
    rv$part <- obj$partition$config; rv$project_indices <- obj$partition$indices
    rv$project_signature <- list(raw = rv$raw, spec = rv$spec, levels = rv$levels, y = ins$y_var, lump = ins$lump, part = rv$part)
    choices <- rv$spec$column[rv$spec$assigned != "Excluded"]
    shiny::updateSelectInput(session, "y_var", choices = choices, selected = ins$y_var)
    shiny::updateSelectInput(session, "part_col", choices = c("(choose)" = "", rv$spec$column), selected = ins$part_col)
    for (nm in intersect(c("criterion", "event_level", "focus_class"), names(ins))) if (!is.null(ins[[nm]])) shiny::updateSelectInput(session, nm, selected = ins[[nm]])
    for (nm in intersect(c("algorithm", "part_mode"), names(ins))) if (!is.null(ins[[nm]])) shiny::updateRadioButtons(session, nm, selected = ins[[nm]])
    for (nm in intersect(c("small_n", "seed", "kfold", "min_size", "max_depth", "min_logworth", "cp", "alpha", "chaid_alpha_split", "chaid_alpha_merge", "chaid_bins"), names(ins))) if (!is.null(ins[[nm]])) shiny::updateNumericInput(session, nm, value = ins[[nm]])
    for (nm in intersect(c("test_pct", "valid_pct", "pm_threshold"), names(ins))) if (!is.null(ins[[nm]])) shiny::updateSliderInput(session, nm, value = ins[[nm]])
    for (nm in intersect(c("lump", "add_valid", "stratify", "one_se"), names(ins))) if (!is.null(ins[[nm]])) shiny::updateCheckboxInput(session, nm, value = ins[[nm]])
    rv$project_pending <- obj
  }
  shiny::observeEvent(input$project_load_sidebar, project_start_load(input$project_load_sidebar))
  shiny::observeEvent(input$project_load_data, project_start_load(input$project_load_data))
  shiny::observe({
    obj <- rv$project_pending; shiny::req(obj)
    ins <- obj$tree$inputs
    shiny::req(identical(input$y_var, ins$y_var), identical(input$lump, ins$lump), identical(input$algorithm, ins$algorithm))
    if (!is.null(ins$event_level)) shiny::req(identical(input$event_level, ins$event_level))
    shiny::isolate({
      for (nm in c("tree", "algo", "algo_states", "undo", "redo", "sel", "go", "tlog")) rv[[nm]] <- obj$tree[[nm]]
      rv$runlog <- obj$rcode$runlog; rv$run_seq <- obj$rcode$run_seq
      pdx$restore(obj$predictive)
      rl_add(rv, "project_load", "Project loaded", "Saved workspace", "# A saved project was loaded into this session.", sub = as.character(Sys.time()))
      session$sendCustomMessage("dtp_project_offsets", obj$tree$offsets)
      skey <- ""; if (identical(rv$src$kind, "sample")) for (k in names(SAMPLES)) if (identical(SAMPLES[[k]]$label, rv$src$label)) skey <- k
      session$sendCustomMessage("dtp_dataset", list(key = skey))
      n_pm <- length(obj$predictive$models)
      n_lv <- if (is.null(rv$tree)) 0L else length(leaf_ids(rv$tree))
      rv$project_message <- sprintf("Restored %s: n = %s, %s tree with %d %s, %d predictive model%s.", rv$name, fmt_n(nrow(rv$raw)), algo_label(rv$algo), n_lv, if (n_lv == 1L) "leaf" else "leaves", n_pm, if (n_pm == 1L) "" else "s")
      rv$project_pending <- NULL
      session$onFlushed(function() { rv$project_loading <- FALSE }, once = TRUE)
    })
  })
  output$project_message <- shiny::renderUI({ shiny::req(rv$project_message); htmltools::tags$div(id = "project_restored", class = if (isTRUE(rv$project_error)) "alert alert-danger" else "alert alert-success", role = "status", rv$project_message) })
  wix <- what_if_server(input, output, session, rv, prep_ok, pdx, sn)                                           # AT45 hook
  cfx <- causal_forest_server(input, output, session, rv, prep_ok, sn)                                          # AT44 hook
  aix <- ai_studio_server(input, output, session, rv, prep_ok, sets, ctx, pdx, cfx, sn)                          # AT43 hook
  aisx <- ai_summary_server(input, output, session, rv, prep_ok, sets, ctx, hx, ixs, pdx, wix, cfx, omx, adx, aix, sn) # AT46 hook
}

# One profiler cell (plotly). Continuous X: curve with bands; nominal X: points with error bars.
profile_cell_plot <- function(tv, st, i, ci = TRUE, pi = FALSE, points = FALSE, colorize = TRUE) {
  v <- tv$xnames[i]; tr <- profile_trace(tv, st, v); isf <- is.factor(tv$data[[v]])
  cur_x <- st[[v]]
  wpct <- tv$weights$pct[match(tv$vars[i], tv$weights$Variable)]
  bg <- if (colorize && !is.na(wpct)) sprintf("rgba(31,58,95,%.3f)", 0.03 + 0.17 * wpct / max(tv$weights$pct)) else "#FFFFFF"
  pp <- profiler_predict(tv, settings_frame(tv, st))
  vline <- list(type = "line", x0 = if (isf) match(cur_x, levels(tv$data[[v]])) - 1 else cur_x, x1 = if (isf) match(cur_x, levels(tv$data[[v]])) - 1 else cur_x,
                y0 = 0, y1 = 1, yref = "paper", line = list(color = "#A4262C", dash = "dot", width = 2), editable = !isf)
  one <- function(yname, ylab, lo = NULL, hi = NULL, plo = NULL, phi = NULL, curv, showx) {
    p <- plotly::plot_ly(source = paste0("prof_", i))
    xs <- tr$x
    if (!isf) {
      if (!is.null(plo) && pi) p <- plotly::add_ribbons(p, x = xs, ymin = tr[[plo]], ymax = tr[[phi]], fillcolor = "rgba(46,125,50,0.15)", line = list(width = 0), name = "Prediction band", hoverinfo = "skip")
      if (!is.null(lo) && ci) p <- plotly::add_ribbons(p, x = xs, ymin = tr[[lo]], ymax = tr[[hi]], fillcolor = "rgba(31,90,160,0.22)", line = list(width = 0), name = "Confidence band", hoverinfo = "skip")
      if (points && tv$kind == "OLS") p <- plotly::add_markers(p, x = tv$data[[v]], y = tv$data[[1]], marker = list(color = "rgba(154,160,166,0.35)", size = 3), hoverinfo = "skip", name = "Data")
      p <- plotly::add_lines(p, x = xs, y = tr[[yname]], line = list(color = "#222222", width = 2), name = ylab, hovertemplate = paste0(v, " %{x:.4g}<br>", ylab, " %{y:.4g}<extra></extra>"))
    } else {
      ey <- if (!is.null(lo) && ci) list(type = "data", symmetric = FALSE, array = tr[[hi]] - tr[[yname]], arrayminus = tr[[yname]] - tr[[lo]], color = "#1F5AA0") else NULL
      p <- plotly::add_markers(p, x = xs, y = tr[[yname]], error_y = ey, marker = list(color = "#222222", size = 9), name = ylab, hovertemplate = paste0("%{x}<br>", ylab, " %{y:.4g}<extra></extra>"))
    }
    p <- plotly::add_lines(p, x = if (isf) xs else range(xs), y = rep(curv, if (isf) length(xs) else 2), line = list(color = "#A4262C", dash = "dot", width = 1), hoverinfo = "skip", showlegend = FALSE)
    plotly::layout(p, yaxis = list(title = list(text = sprintf("%s<br><span style='color:#A4262C'>%s</span>", ylab, formatC(curv, digits = 4, format = "fg")), font = list(size = 11)), gridcolor = "#EEF0F2", fixedrange = TRUE),
                   xaxis = list(title = if (showx) list(text = sprintf("%s = <span style='color:#A4262C'>%s</span>", tv$vars[i], if (isf) cur_x else formatC(as.numeric(cur_x), digits = 4, format = "fg")), font = list(size = 11)) else "",
                                type = if (isf) "category" else "linear", gridcolor = "#EEF0F2", fixedrange = TRUE, showticklabels = showx), showlegend = FALSE)
  }
  if (tv$kind == "OLS") p <- one("fit", tv$y_orig, "ci_lo", "ci_hi", "pi_lo", "pi_hi", pp$fit, TRUE)
  else if (tv$kind == "Logistic") p <- one("fit", paste0("Prob[", tv$levels[2], "]"), "ci_lo", "ci_hi", curv = pp$fit, showx = TRUE) %>% plotly::layout(yaxis = list(range = c(0, 1)))
  else {
    cls <- names(pp)
    subs <- lapply(seq_along(cls), function(k) one(cls[k], paste0("P[", cls[k], "]"), curv = pp[[cls[k]]], showx = k == length(cls)) %>% plotly::layout(yaxis = list(range = c(0, 1))))
    p <- plotly::subplot(subs, nrows = length(cls), shareX = TRUE, titleY = TRUE)
  }
  p %>% plotly::layout(shapes = list(vline), paper_bgcolor = bg, plot_bgcolor = "rgba(255,255,255,0.85)", margin = list(l = 60, r = 8, t = 8, b = 45), dragmode = FALSE) %>%
    plotly::config(displayModeBar = FALSE, edits = list(shapePosition = TRUE)) %>%
    plotly::event_register("plotly_click") %>% plotly::event_register("plotly_relayout")
}
