# Decision Tree Pro v1.4: Other methods tab (AT36): rule mining, SIRUS-style rules, rules vs a tree, model error slicing, SHAP / DALEX.
# (a) Rule mining: searches combinations of conditions (category levels; numbers cut into three readable ranges) and ranks the groups
#     by outcome rate (or mean for a numeric Y), lift against the baseline, adjusted significance and size. The search uses the nuggets
#     package (CRAN, needs R >= 4.4) when it is installed and an in-app search otherwise; both give the same table.
#     Views: an "anatomy" dot matrix (rules x conditions, rate bar, baseline line, lift), a ComplexUpset view of how the groups overlap, and a table.
# (b) SIRUS-style rules (in-app): stable rules read from a shallow random forest (ranger). The sirus package was archived on CRAN in
#     January 2026, so the app does not depend on it; the rules are extracted here in the same spirit (frequent splits of depth-2 trees).
# Groups below the minimum group size are never searched or shown; rules under the small-group setting are flagged and never accented.

OM_ACCENT <- "#1F3A5F"; OM_GREY <- "#9AA0A6"; OM_LIGHT <- "#D5D8DC"; OM_DARK <- "#5F6368"
OM_MAX_LEVELS <- 12L       # most levels of one category used as conditions
OM_MAX_RULES <- 20000L     # most rules examined in one search

om_has_nuggets <- function() isTRUE(getRversion() >= "4.4.0") && requireNamespace("nuggets", quietly = TRUE)
om_has_upset <- function() requireNamespace("ComplexUpset", quietly = TRUE) && requireNamespace("ggplot2", quietly = TRUE)
om_note_missing <- function() {
  m <- character(0)
  if (!om_has_nuggets()) m <- c(m, "Rule search uses the built-in search because the nuggets package (needs R 4.4 or later) is not installed; install.packages(\"nuggets\") adds it. Results are the same.")
  if (!om_has_upset()) m <- c(m, "The overlap view needs the ComplexUpset package: install.packages(\"ComplexUpset\").")
  m
}

om_fmt <- function(v) { a <- abs(v); if (!is.finite(v)) return("NA"); if (a >= 1000) format(round(v), big.mark = ",", trim = TRUE) else if (a >= 10) format(round(v, 1), trim = TRUE) else format(signif(v, 3), trim = TRUE) }

# Conditions: one TRUE/FALSE column per category level or numeric range. rows = the rows used (the Training rows).
om_conditions <- function(data, x_vars, rows = seq_len(nrow(data)), bins = 3L) {
  out <- list()
  for (v in x_vars) {
    z <- data[[v]][rows]
    if (is.numeric(z) && length(unique(z[!is.na(z)])) > 5) {
      br <- unique(stats::quantile(z, probs = seq(0, 1, length.out = bins + 1L), na.rm = TRUE, names = FALSE))
      if (length(br) < 3) next
      for (i in seq_len(length(br) - 1L)) {
        inb <- if (i == 1L) z <= br[2] else z > br[i] & z <= br[i + 1L]
        nm <- if (i == 1L) sprintf("%s <= %s", v, om_fmt(br[2])) else if (i == length(br) - 1L) sprintf("%s > %s", v, om_fmt(br[i])) else sprintf("%s %s-%s", v, om_fmt(br[i]), om_fmt(br[i + 1L]))
        out[[nm]] <- !is.na(inb) & inb; attr(out[[nm]], "var") <- v
      }
    } else {
      zc <- as.character(z); tb <- sort(table(zc), decreasing = TRUE)
      for (lv in utils::head(names(tb), OM_MAX_LEVELS)) { nm <- sprintf("%s = %s", v, lv); out[[nm]] <- !is.na(zc) & zc == lv; attr(out[[nm]], "var") <- v }
    }
  }
  vars <- vapply(out, function(z) attr(z, "var"), "")
  m <- as.data.frame(lapply(out, as.logical), check.names = FALSE)
  attr(m, "vars") <- unname(vars)
  m
}

# Outcome for the rule statistics: 0/1 indicator of the focus class, or the numeric value.
om_outcome <- function(data, y, rows, focus = NULL) {
  yv <- data[[y]][rows]
  if (is.numeric(yv) && length(unique(yv[!is.na(yv)])) > 2) return(list(v = as.numeric(yv), numeric = TRUE, focus = NULL))
  yc <- as.character(yv); lv <- sort(unique(yc[!is.na(yc)]))
  if (is.null(focus) || !focus %in% lv) focus <- lv[length(lv)]
  list(v = as.numeric(yc == focus), numeric = FALSE, focus = focus)
}

# In-app search: every combination of up to max_len conditions from different columns with at least min_n rows.
om_search_inapp <- function(cm, min_n, max_len) {
  vars <- attr(cm, "vars"); M <- as.matrix(cm)
  keep1 <- which(colSums(M) >= min_n)
  res <- lapply(keep1, function(j) j); frontier <- res
  if (max_len >= 2) for (len in 2:max_len) {
    nxt <- list()
    for (r in frontier) {
      last <- r[length(r)]; base <- if (length(r) == 1) M[, r] else rowSums(M[, r, drop = FALSE]) == length(r)
      for (j in keep1[keep1 > last]) {
        if (vars[j] %in% vars[r]) next
        if (sum(base & M[, j]) >= min_n) nxt[[length(nxt) + 1L]] <- c(r, j)
        if (length(res) + length(nxt) >= OM_MAX_RULES) break
      }
      if (length(res) + length(nxt) >= OM_MAX_RULES) break
    }
    res <- c(res, nxt); frontier <- nxt
    if (!length(nxt) || length(res) >= OM_MAX_RULES) break
  }
  unname(lapply(res, as.integer))
}

# nuggets search: nuggets::dig() enumerates the condition combinations (C++), the callback returns the column indices.
om_search_nuggets <- function(cm, min_n, max_len) {
  vars <- attr(cm, "vars")
  disj <- match(vars, unique(vars))
  r <- nuggets::dig(cm, f = function(condition) list(unname(as.integer(condition))), min_length = 1L, max_length = as.integer(max_len),
                    min_support = min_n / nrow(cm), disjoint = disj)
  out <- lapply(r, function(z) sort(as.integer(z[[1]])))
  out[vapply(out, length, 1L) > 0]
}

# Mine rules. Returns a data frame (one row per rule) plus the condition matrix and settings as attributes.
om_rules <- function(data, y, x_vars, rows = seq_len(nrow(data)), focus = NULL, min_n = 30L, max_len = 2L, small_n = 30L, engine = c("auto", "nuggets", "inapp")) {
  engine <- match.arg(engine)
  x_vars <- setdiff(intersect(x_vars, names(data)), y)
  if (!length(x_vars)) stop("Rule mining needs at least one predictor column.")
  rows <- as.integer(rows); ok <- !is.na(data[[y]][rows]); rows <- rows[ok]
  min_n <- max(2L, as.integer(min_n)); max_len <- max(1L, min(3L, as.integer(max_len)))
  if (length(rows) < 2 * min_n) stop(sprintf("Only %d rows with a known Y: too few for groups of at least %d.", length(rows), min_n))
  oc <- om_outcome(data, y, rows, focus); yv <- oc$v
  cm <- om_conditions(data, x_vars, rows)
  if (!ncol(cm)) stop("No usable conditions: every predictor is constant.")
  use_nug <- (engine == "nuggets") || (engine == "auto" && om_has_nuggets())
  combos <- if (use_nug) tryCatch(om_search_nuggets(cm, min_n, max_len), error = function(e) NULL) else NULL
  used <- if (!is.null(combos)) "nuggets" else "in-app"
  if (is.null(combos)) combos <- om_search_inapp(cm, min_n, max_len)
  if (!length(combos)) stop(sprintf("No group of at least %d rows was found. Lower the minimum group size or allow fewer conditions.", min_n))
  M <- as.matrix(cm); N <- length(yv); base <- mean(yv)
  st <- lapply(combos, function(cc) {
    inr <- if (length(cc) == 1) M[, cc] else rowSums(M[, cc, drop = FALSE]) == length(cc)
    n <- sum(inr); y1 <- yv[inr]; y0 <- yv[!inr]; m1 <- mean(y1)
    p <- if (n < 2 || n >= N - 1) NA_real_ else if (oc$numeric) tryCatch(stats::t.test(y1, y0)$p.value, error = function(e) NA_real_) else {
      p0 <- mean(y0); se <- sqrt(base * (1 - base) * (1 / n + 1 / (N - n))); if (se > 0) 2 * stats::pnorm(-abs(m1 - p0) / se) else NA_real_ }
    c(n = n, value = m1, p = p)
  })
  st <- do.call(rbind, st)
  df <- data.frame(rule = vapply(combos, function(cc) paste(names(cm)[cc], collapse = " AND "), ""), conditions = vapply(combos, length, 1L),
                   n = as.integer(st[, "n"]), share = st[, "n"] / N, value = st[, "value"], stringsAsFactors = FALSE)
  df$diff <- df$value - base; df$lift <- if (!oc$numeric && base > 0) df$value / base else NA_real_
  df$p_adj <- stats::p.adjust(st[, "p"], method = "BH")
  df$small <- df$n < small_n
  df$standout <- !df$small & !is.na(df$p_adj) & df$p_adj < 0.05
  attr(df, "combos") <- combos; attr(df, "cm") <- cm
  attr(df, "info") <- list(y = y, numeric = oc$numeric, focus = oc$focus, base = base, N = N, min_n = min_n, max_len = max_len, small_n = small_n, engine = used, n_conditions = ncol(cm), capped = length(combos) >= OM_MAX_RULES)
  df
}

# Sort the rules for display. by = "lift" (or the mean difference for a numeric Y), "value", "n", "p"; direction "high" or "low" for lift.
om_sort <- function(df, by = "lift", direction = "high", small_last = TRUE) {
  info <- attr(df, "info")
  key <- switch(by, lift = df$diff, value = df$value, n = df$n, p = -df$p_adj, df$diff)
  if (identical(by, "lift") && identical(direction, "low")) key <- -key
  # The table keeps very small groups last. The anatomy and overlap charts pass small_last = FALSE
  # so those groups follow the chosen sort and can appear inside the chart's top 15.
  o <- if (isTRUE(small_last)) order(df$small, -key, df$conditions, -df$n, na.last = TRUE) else order(-key, df$conditions, -df$n, na.last = TRUE)
  out <- df[o, , drop = FALSE]
  attr(out, "info") <- info; attr(out, "combos") <- attr(df, "combos")[o]; attr(out, "cm") <- attr(df, "cm"); rownames(out) <- NULL
  out
}

om_title <- function(df) {
  info <- attr(df, "info"); s <- df[!df$small & df$standout, , drop = FALSE]
  if (!nrow(s)) return(sprintf("No large group stands out from the baseline %s", if (info$numeric) sprintf("mean of %s (%s)", info$y, om_fmt(info$base)) else sprintf("%s = %s rate (%.0f%%)", info$y, info$focus, 100 * info$base)))
  top <- s[1, ]
  if (info$numeric) sprintf("%s: %s averages %s (overall %s)", top$rule, info$y, om_fmt(top$value), om_fmt(info$base))
  else sprintf("%s: %.0f%% %s = %s, %.1fx the baseline", top$rule, 100 * top$value, info$y, info$focus, top$lift)
}
om_note <- function(df) {
  info <- attr(df, "info"); n <- function(z) format(z, big.mark = ",", trim = TRUE)
  c(sprintf("n = %s Training rows; %d conditions; %s groups of at least %s rows with up to %d condition%s (search: %s).", n(info$N), info$n_conditions, n(nrow(df)), n(info$min_n), info$max_len, if (info$max_len == 1) "" else "s", info$engine),
    if (info$numeric) sprintf("Baseline: mean %s = %s. Difference = group mean minus baseline.", info$y, om_fmt(info$base)) else sprintf("Baseline: %.1f%% of rows are %s = %s. Lift = group rate / baseline.", 100 * info$base, info$y, info$focus),
    sprintf("Groups can overlap (unlike tree nodes). p values are adjusted for the many groups tested (Benjamini-Hochberg), so a group that only looks striking because so many were tried is not trusted. Groups under %d rows are flagged and never highlighted.", info$small_n),
    if (isTRUE(info$capped)) sprintf("The search stopped at %s groups; raise the minimum group size for a full search.", n(OM_MAX_RULES)),
    OM_NOT_CAUSAL)
}
OM_NOT_CAUSAL <- "Model-based patterns, not causes: a group that stands out is worth a closer look, not proof that its conditions change the outcome."
OM_SMALL_LABEL <- "Very small group, results unreliable"
# Keep all rules table rows in full normal color (AT48: never grey out smaller samples).
om_grey_small <- function(dt) dt

# Display table (rounded, plain column names).
om_table <- function(df) {
  info <- attr(df, "info")
  out <- data.frame(Rule = df$rule, Conditions = df$conditions, n = df$n, Share = round(100 * df$share, 1), stringsAsFactors = FALSE, check.names = FALSE)
  if (info$numeric) { out[[paste("Mean", info$y)]] <- signif(df$value, 4); out[["Difference"]] <- signif(df$diff, 3) }
  else { out[[sprintf("Rate %s = %s (%%)", info$y, info$focus)]] <- round(100 * df$value, 1); out[["Lift"]] <- round(df$lift, 2) }
  names(out)[4] <- "Share (%)"
  out[["Adj. p"]] <- signif(df$p_adj, 2); out[["Flag"]] <- ifelse(df$small, OM_SMALL_LABEL, ifelse(df$standout, "stands out", ""))
  out
}

# Anatomy chart: a dot matrix of conditions (columns) for the top rules (rows), the rate (or mean) bar, a dashed baseline, lift and n.
om_anatomy <- function(df, top = 8L, phone = FALSE, show_title = TRUE) {
  info <- attr(df, "info"); combos <- attr(df, "combos"); cm <- attr(df, "cm")
  keep <- utils::head(seq_len(nrow(df)), top); if (!length(keep)) stop("No group to draw.")   # AT48/S2: small groups the user allowed (min_n) are drawn too, in full colour
  d <- df[keep, , drop = FALSE]; cc <- combos[keep]
  conds <- unique(unlist(lapply(cc, function(z) names(cm)[z]))); K <- length(conds); R <- nrow(d)
  cl <- function(z) if (phone && nchar(z) > 18) paste0(substr(z, 1, 17), "..") else z
  dots <- do.call(rbind, lapply(seq_len(R), function(i) data.frame(row = i, x = seq_len(K), on = conds %in% names(cm)[cc[[i]]])))
  segs <- do.call(rbind, lapply(seq_len(R), function(i) { xs <- which(conds %in% names(cm)[cc[[i]]]); if (length(xs) < 2) NULL else data.frame(row = i, x1 = min(xs), x2 = max(xs)) }))
  vmax <- if (info$numeric) max(c(d$value, info$base)) * 1.05 else max(c(d$value, info$base)) * 1.1; vmin <- if (info$numeric) min(0, min(d$value)) else 0
  bw <- max(3, K * 0.9); x0 <- K + 0.9; sc <- function(v) x0 + (v - vmin) / (vmax - vmin) * bw
  d$row <- seq_len(R); d$fill <- ifelse(d$standout & d$diff > 0, OM_ACCENT, OM_GREY); d$xe <- sc(d$value)
  lab_v <- if (info$numeric) vapply(d$value, om_fmt, "") else sprintf("%.0f%%", 100 * d$value)
  lab_l <- if (info$numeric) sprintf("%+.3g", d$diff) else sprintf("%.1fx", d$lift)
  g <- ggplot2::ggplot() +
    ggplot2::geom_rect(data = d, ggplot2::aes(xmin = x0, xmax = x0 + bw, ymin = row - 0.32, ymax = row + 0.32), fill = "#EEF0F2") +
    ggplot2::geom_rect(data = d, ggplot2::aes(xmin = x0, xmax = xe, ymin = row - 0.32, ymax = row + 0.32, fill = fill)) + ggplot2::scale_fill_identity() +
    ggplot2::geom_vline(xintercept = sc(info$base), linetype = "dashed", colour = OM_DARK, linewidth = 0.4) +
    ggplot2::geom_point(data = dots, ggplot2::aes(x = x, y = row), colour = OM_LIGHT, size = if (phone) 2.4 else 3.2)
  if (!is.null(segs) && nrow(segs)) g <- g + ggplot2::geom_segment(data = segs, ggplot2::aes(x = x1, xend = x2, y = row, yend = row), colour = OM_DARK, linewidth = 0.6)
  g <- g + ggplot2::geom_point(data = dots[dots$on, ], ggplot2::aes(x = x, y = row), colour = OM_ACCENT, size = if (phone) 2.4 else 3.2) +
    ggplot2::annotate("text", x = x0 + bw + 0.15, y = d$row, label = lab_v, hjust = 0, size = if (phone) 3 else 3.4, colour = "#1E2A38") +
    ggplot2::annotate("text", x = x0 + bw + bw * 0.3, y = d$row, label = lab_l, hjust = 0, size = if (phone) 3 else 3.4, colour = OM_DARK) +
    ggplot2::annotate("text", x = x0 + bw + bw * 0.55, y = d$row, label = paste0("n=", format(d$n, big.mark = ",", trim = TRUE)), hjust = 0, size = if (phone) 2.7 else 3.1, colour = OM_DARK) +
    ggplot2::annotate("text", x = c(x0, x0 + bw + bw * 0.3), y = 0.2, label = c(if (info$numeric) paste("Mean", info$y) else sprintf("%s = %s rate", info$y, info$focus), if (info$numeric) "Diff." else "Lift"), size = if (phone) 3 else 3.4, fontface = "bold", colour = "#1E2A38", hjust = 0) +
    ggplot2::scale_x_continuous(breaks = seq_len(K), labels = if (phone) as.character(seq_len(K)) else vapply(conds, cl, ""), expand = ggplot2::expansion(add = c(0.6, bw * 0.8)), position = "top") +
    ggplot2::scale_y_reverse(breaks = NULL, expand = ggplot2::expansion(add = c(0.4, 0.4))) +
    ggplot2::labs(x = NULL, y = NULL, title = om_title(df),
                  caption = paste(strwrap(paste0(if (phone) paste0("Columns: ", paste(sprintf("%d = %s", seq_len(K), conds), collapse = "; "), ". ") else "", sprintf("Filled dots = the conditions a group needs; other columns are unrestricted. Dashed line = baseline (%s). Accent = large group clearly above it. n = %s rows.",
                                    if (info$numeric) om_fmt(info$base) else sprintf("%.0f%%", 100 * info$base), format(info$N, big.mark = ","))), if (phone) 70 else 140), collapse = "\n")) +
    ggplot2::theme_minimal(base_size = if (phone) 10 else 12) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.x.top = if (phone) ggplot2::element_text(angle = 0, hjust = 0.5, vjust = 0, face = "bold", colour = "#1E2A38") else ggplot2::element_text(angle = 45, hjust = 0, vjust = 0, colour = "#1E2A38"),
                   plot.title = ggplot2::element_text(face = "bold", size = if (phone) 11 else 14, colour = "#1E2A38"), plot.title.position = "plot",
                   plot.caption = ggplot2::element_text(colour = OM_DARK, hjust = 0, size = if (phone) 7.5 else 9), plot.caption.position = "plot", plot.margin = ggplot2::margin(8, 12, 8, 8))
  if (phone) g <- g + ggplot2::labs(title = paste(strwrap(om_title(df), 48), collapse = "\n"))
  if (!isTRUE(show_title)) g <- g + ggplot2::labs(title = NULL)   # in the app the same takeaway is the HTML title right above
  g
}

# Overlap view (ComplexUpset): which of the top groups' conditions occur together, with intersection sizes (only sizes of at least min_n are drawn).
om_upset <- function(df, top = 6L, phone = FALSE) {
  if (!om_has_upset()) stop("The overlap view needs the ComplexUpset package.")
  info <- attr(df, "info"); combos <- attr(df, "combos"); cm <- attr(df, "cm")
  keep <- utils::head(seq_len(nrow(df)), top); conds <- unique(unlist(lapply(combos[keep], function(z) names(cm)[z])))   # AT48/S2: include small groups the user allowed
  conds <- utils::head(conds, if (phone) 5L else 7L)
  dd <- cm[, conds, drop = FALSE]; short <- if (phone) ifelse(nchar(conds) > 18, paste0(substr(conds, 1, 17), ".."), conds) else conds
  short <- make.unique(short); names(dd) <- short
  ttl <- sprintf("How the top groups' conditions overlap (sizes of at least %d rows; n = %s)", info$min_n, format(info$N, big.mark = ","))
  ComplexUpset::upset(dd, short, min_size = info$min_n, width_ratio = if (phone) 0.32 else 0.25, name = "Conditions", sort_sets = FALSE, min_degree = 1,
    base_annotations = list("Rows" = ComplexUpset::intersection_size(counts = TRUE, fill = OM_GREY, text = list(size = if (phone) 2.6 else 3.2))),
    set_sizes = ComplexUpset::upset_set_size(geom = ggplot2::geom_bar(fill = OM_GREY)) + ggplot2::ylab("Rows") + (if (phone) ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5, size = 7))),
    matrix = ComplexUpset::intersection_matrix(geom = ggplot2::geom_point(size = if (phone) 2 else 2.8), segment = ggplot2::geom_segment(colour = OM_DARK)) +
      ggplot2::scale_color_manual(values = c("TRUE" = OM_ACCENT, "FALSE" = OM_LIGHT), guide = "none"),
    themes = ComplexUpset::upset_default_themes(text = ggplot2::element_text(size = if (phone) 9 else 11))) +
    patchwork::plot_annotation(title = if (phone) paste(strwrap(ttl, 48), collapse = "\n") else ttl,
                               theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = if (phone) 11 else 14, colour = "#1E2A38")))
}

# ---------- (b) SIRUS-style rules, in-app ----------
# Fit many depth-2 trees (ranger, max.depth = 2) on numbers snapped to their deciles, so the same split recurs across trees.
# Every node of every tree is a candidate rule (1 or 2 conditions); rules that appear in at least p0 of the trees are kept (stable),
# rules covering the same rows are dropped, and each rule gets its n, coverage and outcome inside and outside.
om_sirus <- function(data, y, x_vars, rows = seq_len(nrow(data)), focus = NULL, trees = 300L, p0 = 0.04, min_n = 30L, small_n = 30L, seed = 1L, max_rules = 12L) {
  if (!requireNamespace("ranger", quietly = TRUE)) stop("SIRUS-style rules need the ranger package: install.packages(\"ranger\").")
  x_vars <- setdiff(intersect(x_vars, names(data)), y); rows <- as.integer(rows)
  cc <- stats::complete.cases(data[rows, c(y, x_vars), drop = FALSE]); rows <- rows[cc]
  if (length(rows) < 2 * min_n) stop(sprintf("Only %d complete rows: too few for rules of at least %d rows.", length(rows), min_n))
  oc <- om_outcome(data, y, rows, focus); yv <- oc$v
  X <- data[rows, x_vars, drop = FALSE]
  for (v in names(X)) {
    if (is.numeric(X[[v]]) && length(unique(X[[v]])) > 10) { q <- unique(stats::quantile(X[[v]], probs = seq(0.1, 0.9, by = 0.1), names = FALSE, type = 1)); X[[v]] <- q[pmax(1L, findInterval(X[[v]], q))] }
    else if (is.character(X[[v]]) || is.logical(X[[v]])) X[[v]] <- factor(X[[v]])
  }
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE); old <- if (had) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (had) assign(".Random.seed", old, envir = globalenv()), add = TRUE)
  fit <- ranger::ranger(x = X, y = yv, num.trees = as.integer(trees), max.depth = 2L, min.node.size = max(5L, as.integer(min_n)), seed = as.integer(seed), respect.unordered.factors = "partition")
  pieces <- list(); cuts <- list()
  for (t in seq_len(fit$num.trees)) {
    ti <- ranger::treeInfo(fit, t); paths <- list("0" = character(0))
    for (i in seq_len(nrow(ti))) {
      r <- ti[i, ]; if (isTRUE(r$terminal)) next
      p <- paths[[as.character(r$nodeID)]]; v <- r$splitvarName; s <- r$splitval
      if (is.factor(X[[v]])) {
        lv <- levels(X[[v]]); ids <- as.integer(strsplit(as.character(s), ",")[[1]]); left <- lv[ids]
        fl <- function(l) if (length(l) == 1) sprintf("%s = %s", v, l) else sprintf("%s in {%s}", v, paste(l, collapse = ", "))
        lc <- fl(left); rc <- fl(setdiff(lv, left))
      } else {   # numbers were snapped to deciles, so "snapped <= split" is the same as "raw value < the next decile": show and use that cut
        u <- sort(unique(X[[v]])); thr <- u[u > as.numeric(s)][1]; if (is.na(thr)) thr <- as.numeric(s)
        lc <- sprintf("%s < %s", v, om_fmt(thr)); rc <- sprintf("%s >= %s", v, om_fmt(thr)); cuts[[lc]] <- thr; cuts[[rc]] <- thr
      }
      paths[[as.character(r$leftChild)]] <- c(p, lc); paths[[as.character(r$rightChild)]] <- c(p, rc)
    }
    for (p in paths) if (length(p)) pieces[[length(pieces) + 1L]] <- paste(sort(p), collapse = " AND ")
  }
  freq <- sort(table(unlist(pieces)) / fit$num.trees, decreasing = TRUE)
  cand <- names(freq)[freq >= p0]
  if (!length(cand)) cand <- utils::head(names(freq), max_rules)
  dfx <- data[rows, x_vars, drop = FALSE]
  eval_cond <- function(cs) om_rule_mask(dfx, cs, cuts)
  out <- list(); seen <- character(0)
  for (cs in cand) {
    m <- eval_cond(cs); n <- sum(m)
    if (n < min_n || n > length(m) - min_n) next
    sig <- paste(which(m), collapse = ","); if (sig %in% seen) next; seen <- c(seen, sig, paste(which(!m), collapse = ","))   # a rule and its complement say the same thing: keep the more frequent one
    out[[length(out) + 1L]] <- data.frame(rule = cs, frequency = as.numeric(freq[cs]), n = n, coverage = n / length(m), inside = mean(yv[m]), outside = mean(yv[!m]), stringsAsFactors = FALSE)
    if (length(out) >= max_rules) break
  }
  if (!length(out)) stop(sprintf("No stable rule covers at least %d rows. Lower the minimum group size or the stability threshold.", min_n))
  res <- do.call(rbind, out); res$small <- res$n < small_n
  attr(res, "cuts") <- cuts
  attr(res, "info") <- list(y = y, numeric = oc$numeric, focus = oc$focus, base = mean(yv), N = length(yv), trees = fit$num.trees, p0 = p0, seed = as.integer(seed), min_n = min_n, small_n = small_n)
  res
}

# TRUE/FALSE mask of the rows a SIRUS-style rule covers. cuts = exact numeric thresholds by condition text (attr(s, "cuts")).
om_rule_mask <- function(dfx, cs, cuts) {
  m <- rep(TRUE, nrow(dfx))
  for (c1 in strsplit(cs, " AND ", fixed = TRUE)[[1]]) {
    if (grepl(" in \\{", c1)) { v <- sub(" in \\{.*$", "", c1); lv <- strsplit(sub("^.* in \\{(.*)\\}$", "\\1", c1), ", ", fixed = TRUE)[[1]]; m <- m & as.character(dfx[[v]]) %in% lv }
    else if (grepl(" >= ", c1, fixed = TRUE)) { v <- sub(" >= .*$", "", c1); m <- m & dfx[[v]] >= cuts[[c1]] }
    else if (grepl(" < ", c1, fixed = TRUE)) { v <- sub(" < .*$", "", c1); m <- m & dfx[[v]] < cuts[[c1]] }
    else { v <- sub(" = .*$", "", c1); m <- m & as.character(dfx[[v]]) == sub("^[^=]* = ", "", c1) }
  }
  !is.na(m) & m
}

om_sirus_table <- function(s) {
  info <- attr(s, "info"); f <- function(v) if (info$numeric) signif(v, 4) else round(100 * v, 1)
  out <- data.frame(Rule = s$rule, Trees = round(100 * s$frequency), n = s$n, Coverage = round(100 * s$coverage, 1), Inside = f(s$inside), Outside = f(s$outside),
                    Flag = ifelse(s$small, OM_SMALL_LABEL, ""), check.names = FALSE, stringsAsFactors = FALSE)
  out <- out[order(s$small), , drop = FALSE]; rownames(out) <- NULL   # very small groups last
  names(out) <- c("Rule", "In % of trees", "n", "Coverage (%)", if (info$numeric) c(paste("Mean", info$y, "inside"), "Outside") else c("Rate inside (%)", "Rate outside (%)"), "Flag")
  out
}
om_sirus_note <- function(s) {
  info <- attr(s, "info")
  sprintf("SIRUS-style rules (in-app): %d stable rules that recur in at least %.0f%% of %d depth-2 trees (ranger, seed %d), each covering at least %d rows. n = %s Training rows. %s",
          nrow(s), 100 * info$p0, info$trees, info$seed, info$min_n, format(info$N, big.mark = ","),
          if (info$numeric) sprintf("Inside / Outside = mean %s for rows the rule covers / does not cover (overall %s).", info$y, om_fmt(info$base)) else sprintf("Inside / Outside = %s = %s rate for rows the rule covers / does not cover (overall %.1f%%).", info$y, info$focus, 100 * info$base))
}

# ---------- (c) Model error slicing (AT36 part 2) ----------
# A random forest (ranger) is cross-validated on the Training rows (capped sample), so every row gets a prediction from a forest that
# never saw it. Category Y: predicted probability of the focus class; a "confident miss" is a focus row with a low probability or
# another row with a high one. Numeric Y: residual = actual - predicted; a "large miss" is a residual in the largest share of |residuals|.
OM_ERR_CAP <- 5000L        # most Training rows used for the error forest
OM_SHAP_CAP <- 100L        # rows explained with SHAP values (kernelshap)
OM_SHAP_BG <- 30L          # background rows for kernelshap
OM_SHAP_VARS <- 8L         # SHAP values for at most this many columns (the most important by permutation importance)

om_has_shap <- function() requireNamespace("shapviz", quietly = TRUE) && requireNamespace("kernelshap", quietly = TRUE)
om_has_dalex <- function() requireNamespace("DALEX", quietly = TRUE)

om_with_seed <- function(seed, expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE); old <- if (had) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (had) assign(".Random.seed", old, envir = globalenv()) else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv()), add = TRUE)
  set.seed(seed); expr
}

om_model_frame <- function(data, y, x_vars, rows) {
  X <- data[rows, x_vars, drop = FALSE]
  for (v in names(X)) if (is.character(X[[v]]) || is.logical(X[[v]])) X[[v]] <- factor(X[[v]])
  X
}

om_errors <- function(data, y, x_vars, rows = seq_len(nrow(data)), focus = NULL, folds = 5L, trees = 200L, seed = 1L, cap = OM_ERR_CAP, lo = 0.2, hi = 0.8, big = 0.1) {
  if (!requireNamespace("ranger", quietly = TRUE)) stop("Model error slicing needs the ranger package: install.packages(\"ranger\").")
  x_vars <- setdiff(intersect(x_vars, names(data)), y); if (!length(x_vars)) stop("Model error slicing needs at least one predictor column.")
  rows <- as.integer(rows); rows <- rows[stats::complete.cases(data[rows, c(y, x_vars), drop = FALSE])]
  folds <- max(2L, min(10L, as.integer(folds)))
  if (length(rows) < 10L * folds) stop(sprintf("Only %d complete Training rows: too few for %d-fold cross-validation.", length(rows), folds))
  om_with_seed(as.integer(seed), {
    if (length(rows) > cap) rows <- sort(sample(rows, cap))
    oc <- om_outcome(data, y, rows, focus)
    X <- om_model_frame(data, y, x_vars, rows)
    fid <- sample(rep(seq_len(folds), length.out = length(rows)))
    pred <- rep(NA_real_, length(rows))
    for (k in seq_len(folds)) {
      tr <- fid != k
      yy <- if (oc$numeric) oc$v[tr] else factor(oc$v[tr], levels = c(0, 1))
      fit <- ranger::ranger(x = X[tr, , drop = FALSE], y = yy, num.trees = as.integer(trees), probability = !oc$numeric, seed = as.integer(seed) + k, num.threads = 1L)
      pp <- stats::predict(fit, data = X[!tr, , drop = FALSE], num.threads = 1L)$predictions
      pred[!tr] <- if (oc$numeric) pp else pp[, "1"]
    }
  })
  act <- oc$v
  if (oc$numeric) {
    res <- act - pred; cut <- stats::quantile(abs(res), 1 - big, names = FALSE)
    miss <- abs(res) >= cut & abs(res) > 0
    type <- ifelse(!miss, "ok", ifelse(res > 0, "under-predicted", "over-predicted"))
    err <- abs(res)
    r2 <- 1 - sum(res^2) / sum((act - mean(act))^2)
    score <- list(name = "Cross-validated R-squared", value = r2, rmse = sqrt(mean(res^2)), cut = cut)
  } else {
    miss <- (act == 1 & pred < lo) | (act == 0 & pred > hi)
    type <- ifelse(!miss, "ok", ifelse(act == 1, sprintf("missed %s", oc$focus), sprintf("false %s", oc$focus)))
    err <- abs(act - pred)
    score <- list(name = "Cross-validated AUC", value = om_auc(act, pred), accuracy = mean((pred >= 0.5) == (act == 1)), lo = lo, hi = hi)
  }
  out <- data.frame(row = rows, actual = act, predicted = pred, error = err, miss = miss, type = type, stringsAsFactors = FALSE)
  if (oc$numeric) out$residual <- res
  attr(out, "info") <- list(y = y, x_vars = x_vars, numeric = oc$numeric, focus = oc$focus, N = length(rows), folds = folds, trees = as.integer(trees), seed = as.integer(seed),
                            capped = length(rows) >= cap, score = score, lo = lo, hi = hi, big = big, n_miss = sum(miss), base = mean(act))
  out
}

om_auc <- function(a, p) { a <- as.numeric(a); n1 <- sum(a == 1); n0 <- sum(a == 0); if (!n1 || !n0) return(NA_real_); r <- rank(p); (sum(r[a == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }

om_err_title <- function(e) {
  i <- attr(e, "info"); pc <- 100 * i$n_miss / i$N
  if (i$numeric) sprintf("The model misses %s rows by more than %s (%.0f%% of rows)", format(i$n_miss, big.mark = ","), om_fmt(i$score$cut), pc)
  else sprintf("%s of %s rows (%.1f%%) are confident misses: the model was sure and wrong", format(i$n_miss, big.mark = ","), format(i$N, big.mark = ","), pc)
}
om_err_note <- function(e) {
  i <- attr(e, "info"); n <- function(z) format(z, big.mark = ",", trim = TRUE)
  c(sprintf("n = %s Training rows%s; %d-fold cross-validated random forest (ranger, %d trees, seed %d): every prediction comes from a forest that never saw that row.", n(i$N), if (isTRUE(i$capped)) " (random sample)" else "", i$folds, i$trees, i$seed),
    if (i$numeric) sprintf("%s = %s (RMSE %s). Large miss = |actual - predicted| in the top %.0f%% (at least %s).", i$score$name, format(round(i$score$value, 3), nsmall = 3), om_fmt(i$score$rmse), 100 * i$big, om_fmt(i$score$cut))
    else sprintf("%s = %s; accuracy at 0.5 = %.1f%%. Confident miss = %s = %s with predicted probability under %.2f, or another class above %.2f.", i$score$name, format(round(i$score$value, 3), nsmall = 3), 100 * i$score$accuracy, i$y, i$focus, i$lo, i$hi))
}

# Exception explorer: predicted (x) against actual (y), jittered; the confident / large misses carry the one accent colour.
om_exception_plot <- function(e, phone = FALSE, show_title = TRUE) {
  i <- attr(e, "info"); d <- e; d$col <- ifelse(d$miss, "miss", "ok")
  ttl <- om_err_title(e); ttl <- if (phone) paste(strwrap(ttl, 46), collapse = "\n") else ttl
  th <- ggplot2::theme_minimal(base_size = if (phone) 10 else 12) + ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_blank(), legend.position = "none",
    plot.title = ggplot2::element_text(face = "bold", colour = "#1E2A38", size = if (phone) 11 else 14), plot.subtitle = ggplot2::element_text(colour = OM_DARK), axis.text = ggplot2::element_text(colour = OM_DARK))
  pal <- c(miss = OM_ACCENT, ok = OM_LIGHT)
  sub <- sprintf("n = %s rows; %s misses highlighted", format(i$N, big.mark = ","), format(i$n_miss, big.mark = ","))
  if (i$numeric) {
    g <- ggplot2::ggplot(d, ggplot2::aes(x = predicted, y = actual, colour = col)) +
      ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = OM_GREY) +
      ggplot2::geom_point(data = d[!d$miss, ], alpha = 0.6, size = if (phone) 1 else 1.4) + ggplot2::geom_point(data = d[d$miss, ], alpha = 0.9, size = if (phone) 1.3 else 1.8) +
      ggplot2::scale_colour_manual(values = pal) + ggplot2::labs(title = ttl, subtitle = sub, x = sprintf("Predicted %s", i$y), y = sprintf("Actual %s", i$y)) + th
  } else {
    lab_yes <- sprintf("%s = %s", i$y, i$focus); lab_no <- "Other"
    d$cls <- factor(ifelse(d$actual == 1, lab_yes, lab_no), levels = c(lab_no, lab_yes))
    d$jy <- as.numeric(d$cls) + om_with_seed(1L, stats::runif(nrow(d), -0.28, 0.28))
    g <- ggplot2::ggplot(d, ggplot2::aes(x = predicted, y = jy, colour = col)) +
      ggplot2::annotate("rect", xmin = 0, xmax = i$lo, ymin = 1.6, ymax = 2.4, fill = "#F1F3F4") + ggplot2::annotate("rect", xmin = i$hi, xmax = 1, ymin = 0.6, ymax = 1.4, fill = "#F1F3F4") +
      ggplot2::geom_point(data = d[!d$miss, ], alpha = 0.55, size = if (phone) 0.9 else 1.3) + ggplot2::geom_point(data = d[d$miss, ], alpha = 0.95, size = if (phone) 1.3 else 1.9) +
      ggplot2::scale_colour_manual(values = pal) + ggplot2::scale_y_continuous(breaks = 1:2, labels = c(lab_no, lab_yes)) +
      ggplot2::scale_x_continuous(labels = function(z) paste0(round(100 * z), "%"), limits = c(0, 1), expand = c(0.01, 0.01)) +
      ggplot2::labs(title = ttl, subtitle = sub, x = sprintf("Predicted probability of %s", lab_yes), y = NULL) + th
  }
  if (!isTRUE(show_title)) g <- g + ggplot2::labs(title = NULL)
  g
}

# Rows the model gets most wrong (for the table). Category Y: sorted by |actual - probability|; numeric Y: by |residual|.
om_err_table <- function(e, data, top = 20L) {
  i <- attr(e, "info"); o <- e[order(-e$error), , drop = FALSE]; o <- o[o$miss, , drop = FALSE]; o <- utils::head(o, top)
  base <- data.frame(Row = o$row, stringsAsFactors = FALSE, check.names = FALSE)
  if (i$numeric) { base[[paste("Actual", i$y)]] <- signif(o$actual, 4); base[["Predicted"]] <- signif(o$predicted, 4); base[["Residual"]] <- signif(o$residual, 3) }
  else { base[[sprintf("Actual %s = %s", i$y, i$focus)]] <- ifelse(o$actual == 1, "Yes", "No"); base[["Predicted probability (%)"]] <- round(100 * o$predicted, 1) }
  base[["Miss"]] <- o$type
  cbind(base, data[o$row, utils::head(i$x_vars, 4), drop = FALSE], stringsAsFactors = FALSE)
}

# Where error concentrates: the rule search (om_rules) run with "model missed" as the outcome.
om_error_groups <- function(data, e, min_n = 30L, max_len = 2L, small_n = 30L) {
  i <- attr(e, "info"); d <- data[e$row, i$x_vars, drop = FALSE]
  d[["Model_error"]] <- ifelse(e$miss, "Miss", "Right")
  if (sum(e$miss) < 2) stop("The model has almost no misses at these thresholds, so there is nothing to slice.")
  r <- om_rules(d, "Model_error", i$x_vars, focus = "Miss", min_n = min_n, max_len = max_len, small_n = small_n)
  om_sort(r, "lift", "high")
}

# SHAP (kernelshap + shapviz, on a capped sample) and DALEX permutation importance for a forest fitted on the same rows.
om_explain <- function(data, e, trees = 200L, seed = 1L, n_shap = OM_SHAP_CAP, n_bg = OM_SHAP_BG) {
  i <- attr(e, "info"); X <- om_model_frame(data, i$y, i$x_vars, e$row); yv <- e$actual
  out <- list(info = i, n_shap = 0L)
  om_with_seed(as.integer(seed), {
    fit <- ranger::ranger(x = X, y = if (i$numeric) yv else factor(yv, levels = c(0, 1)), num.trees = as.integer(trees), probability = !i$numeric, seed = as.integer(seed), num.threads = 1L)
    pf <- if (i$numeric) function(m, newdata) stats::predict(m, data = newdata, num.threads = 1L)$predictions else function(m, newdata) stats::predict(m, data = newdata, num.threads = 1L)$predictions[, "1"]
    if (om_has_dalex()) {
      ex <- DALEX::explain(fit, data = X, y = yv, predict_function = pf, verbose = FALSE, label = "ranger")
      mp <- DALEX::model_parts(ex, B = 3, N = min(1000L, nrow(X)), loss_function = if (i$numeric) DALEX::loss_root_mean_square else DALEX::loss_one_minus_auc)
      mp <- as.data.frame(mp); mp <- mp[mp$permutation == 0 & !mp$variable %in% c("_full_model_", "_baseline_"), ]
      out$dalex <- data.frame(variable = mp$variable, drop = mp$dropout_loss, stringsAsFactors = FALSE)
    }
    if (om_has_shap()) {
      ns <- min(as.integer(n_shap), nrow(X)); xs <- X[sample(nrow(X), ns), , drop = FALSE]; bg <- X[sample(nrow(X), min(as.integer(n_bg), nrow(X))), , drop = FALSE]
      fv <- if (!is.null(out$dalex)) utils::head(out$dalex$variable[order(-out$dalex$drop)], OM_SHAP_VARS) else utils::head(names(X), OM_SHAP_VARS)
      ks <- suppressMessages(kernelshap::kernelshap(fit, X = xs, bg_X = bg, pred_fun = pf, feature_names = fv, verbose = FALSE))
      out$sv <- shapviz::shapviz(ks); out$n_shap <- ns
    }
  })
  out
}
om_dalex_plot <- function(x, phone = FALSE, top = 10L) {
  d <- x$dalex; i <- x$info; d$gain <- d$drop - min(d$drop); d <- utils::head(d[order(-d$drop), ], top)
  d$variable <- factor(d$variable, levels = rev(d$variable)); d$col <- ifelse(seq_len(nrow(d)) == 1, "top", "rest")
  ggplot2::ggplot(d, ggplot2::aes(x = drop, y = variable, fill = col)) + ggplot2::geom_col(width = 0.65) +
    ggplot2::scale_fill_manual(values = c(top = OM_ACCENT, rest = OM_GREY)) +
    ggplot2::labs(title = (function(z) if (phone) paste(strwrap(z, 36), collapse = "\n") else z)(sprintf("%s matters most to the forest", as.character(d$variable[1]))), subtitle = sprintf("Permutation importance (DALEX), n = %s rows; loss after shuffling each column", format(i$N, big.mark = ",")),
                  x = if (i$numeric) "RMSE after shuffling" else "1 - AUC after shuffling", y = NULL) +
    ggplot2::theme_minimal(base_size = if (phone) 10 else 12) + ggplot2::theme(legend.position = "none", panel.grid.major.y = ggplot2::element_blank(), panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(face = "bold", colour = "#1E2A38", size = if (phone) 11 else 14), plot.subtitle = ggplot2::element_text(colour = OM_DARK, size = if (phone) 8 else 10))
}
om_shap_plot <- function(x, phone = FALSE, top = 10L) {
  i <- x$info
  g <- shapviz::sv_importance(x$sv, kind = "beeswarm", max_display = top, viridis_args = list(begin = 0.15, end = 0.85, option = "cividis"))
  m <- colMeans(abs(shapviz::get_shap_values(x$sv))); topv <- names(m)[which.max(m)]
  sub <- sprintf("SHAP values (kernelshap + shapviz) for a random sample of n = %d rows%s", x$n_shap, if (i$numeric) "" else sprintf("; scale = probability of %s = %s", i$y, i$focus))
  if (phone) sub <- paste(strwrap(sub, 60), collapse = "\n")
  ttl <- sprintf("SHAP: %s moves single predictions most", topv); if (phone) ttl <- paste(strwrap(ttl, 40), collapse = "\n")
  g <- g + ggplot2::labs(title = ttl, subtitle = sub) +
    ggplot2::theme_minimal(base_size = if (phone) 9 else 11) + ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", colour = "#1E2A38", size = if (phone) 11 else 14), plot.subtitle = ggplot2::element_text(colour = OM_DARK, size = if (phone) 8 else 10), legend.position = if (phone) "bottom" else "right")
  if (phone) g <- g + ggplot2::guides(colour = ggplot2::guide_colourbar(direction = "horizontal")) + ggplot2::theme(legend.key.width = grid::unit(0.9, "cm"), legend.key.height = grid::unit(0.25, "cm"), legend.title = ggplot2::element_text(size = 8))
  g
}

# Cross-validated comparison: SIRUS-style rules (rule indicators + a regression, refitted inside each fold) against a single tree (rpart, CART, 1-SE pruned).
om_compare <- function(data, y, x_vars, rows = seq_len(nrow(data)), focus = NULL, folds = 5L, trees = 150L, p0 = 0.04, min_n = 30L, seed = 1L) {
  rows <- as.integer(rows); x_vars <- setdiff(intersect(x_vars, names(data)), y); rows <- rows[stats::complete.cases(data[rows, c(y, x_vars), drop = FALSE])]
  oc <- om_outcome(data, y, rows, focus); folds <- max(2L, min(10L, as.integer(folds)))
  ps <- rep(NA_real_, length(rows)); pt <- ps; nr <- integer(0)
  om_with_seed(as.integer(seed), {
    fid <- sample(rep(seq_len(folds), length.out = length(rows)))
    for (k in seq_len(folds)) {
      tr <- rows[fid != k]; te <- rows[fid == k]
      s <- tryCatch(om_sirus(data, y, x_vars, rows = tr, focus = oc$focus, trees = trees, p0 = p0, min_n = min_n, small_n = min_n, seed = seed + k), error = function(e) NULL)
      ytr <- oc$v[fid != k]
      if (!is.null(s)) {
        Mtr <- sapply(s$rule, function(cs) om_rule_mask(data[tr, , drop = FALSE], cs, attr(s, "cuts"))) * 1; Mte <- sapply(s$rule, function(cs) om_rule_mask(data[te, , drop = FALSE], cs, attr(s, "cuts"))) * 1
        Mtr <- matrix(Mtr, nrow = length(tr)); Mte <- matrix(Mte, nrow = length(te)); colnames(Mtr) <- colnames(Mte) <- paste0("r", seq_len(ncol(Mtr)))
        fit <- suppressWarnings(stats::glm(y ~ ., data = data.frame(y = ytr, Mtr), family = if (oc$numeric) stats::gaussian() else stats::binomial()))
        ps[fid == k] <- suppressWarnings(stats::predict(fit, newdata = data.frame(Mte), type = "response")); nr <- c(nr, nrow(s))
      } else ps[fid == k] <- mean(ytr)
      dtr <- om_model_frame(data, y, x_vars, tr); dtr$.y <- if (oc$numeric) ytr else factor(ytr, levels = c(0, 1))
      rp <- rpart::rpart(.y ~ ., data = dtr, method = if (oc$numeric) "anova" else "class", control = rpart::rpart.control(minbucket = max(5L, as.integer(min_n) %/% 3L), cp = 0.001, xval = 5))
      ct <- rp$cptable; j <- which(ct[, "xerror"] <= min(ct[, "xerror"]) + ct[which.min(ct[, "xerror"]), "xstd"])[1]; rp <- rpart::prune(rp, cp = ct[j, "CP"])
      dte <- om_model_frame(data, y, x_vars, te); pr <- stats::predict(rp, newdata = dte)
      pt[fid == k] <- if (oc$numeric) pr else pr[, "1"]
    }
  })
  a <- oc$v
  met <- function(p) if (oc$numeric) c(main = 1 - sum((a - p)^2) / sum((a - mean(a))^2), second = sqrt(mean((a - p)^2))) else c(main = om_auc(a, p), second = mean((p >= 0.5) == (a == 1)))
  ms <- met(ps); mt <- met(pt)
  out <- data.frame(Model = c("SIRUS-style rules (in-app)", "Single tree (CART, 1-SE pruned)"), main = c(ms[["main"]], mt[["main"]]), second = c(ms[["second"]], mt[["second"]]), stringsAsFactors = FALSE)
  attr(out, "info") <- list(y = y, numeric = oc$numeric, focus = oc$focus, N = length(rows), folds = folds, seed = as.integer(seed), rules = if (length(nr)) round(mean(nr), 1) else NA_real_)
  out
}
om_compare_table <- function(cmp) {
  i <- attr(cmp, "info")
  out <- data.frame(Model = cmp$Model, a = round(cmp$main, 3), b = if (i$numeric) signif(cmp$second, 4) else round(100 * cmp$second, 1), n = i$N, check.names = FALSE, stringsAsFactors = FALSE)
  names(out) <- c("Model", if (i$numeric) "CV R-squared" else "CV AUC", if (i$numeric) "CV RMSE" else "CV accuracy (%)", "n")
  out
}
om_compare_note <- function(cmp) {
  i <- attr(cmp, "info"); w <- cmp$Model[which.max(cmp$main)]; d <- abs(diff(cmp$main))
  sprintf("%s: %s %s (%d-fold cross-validation on n = %s Training rows, seed %d; the rules are re-found inside every fold, about %s rules per fold). %s",
          if (d < 0.01) "The two score about the same" else sprintf("%s score higher", w), if (i$numeric) "R-squared" else "AUC",
          paste(sprintf("%.3f vs %.3f", cmp$main[1], cmp$main[2])), i$folds, format(i$N, big.mark = ","), i$seed, format(i$rules),
          if (cmp$main[1] >= cmp$main[2] - 0.01) "The rules are short statements you can read and check, at no loss of accuracy here." else "The rules trade some accuracy for short statements you can read and check.")
}

om_error_groups_title <- function(g) {
  i <- attr(g, "info"); s <- g[!g$small & g$standout & g$diff > 0, , drop = FALSE]
  if (!nrow(s)) return(sprintf("Misses are spread out: no large group has a clearly higher miss rate than the %.1f%% overall", 100 * i$base))
  sprintf("Misses concentrate where %s: %.0f%% missed against %.1f%% overall (n = %s)", s$rule[1], 100 * s$value[1], 100 * i$base, format(s$n[1], big.mark = ","))
}
