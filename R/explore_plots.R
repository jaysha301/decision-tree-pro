# Decision Tree Pro v1.4: extra Explore views of the same selected columns (AT35).
# Every view draws from one prepared object (explore_prepare), so the app, the PNG download and the R Code script agree.
# Only numeric columns enter the correlation views (the Cramer's V table covers category pairs); the scatterplot matrix takes any type.
# ggcorrplot, qgraph, circlize, GGally (CRAN) and ComplexHeatmap (Bioconductor) are loaded only when their view is used.

EXPLORE_KINDS <- list(
  heatmap = list(label = "Interactive heatmap", short = "Heatmap", key = "explore_heatmap", pkg = NULL, aspect = 0.8),
  ggcorrplot = list(label = "Correlogram (ggcorrplot)", short = "Correlogram", key = "explore_ggcorrplot", pkg = "ggcorrplot", aspect = 0.85),
  complexheatmap = list(label = "Clustered heatmap (ComplexHeatmap)", short = "Clustered", key = "explore_complexheatmap", pkg = "ComplexHeatmap", aspect = 0.85),
  qgraph = list(label = "Network (qgraph)", short = "Network", key = "explore_qgraph", pkg = "qgraph", aspect = 0.9),
  circlize = list(label = "Chord diagram (circlize)", short = "Chord", key = "explore_circlize", pkg = "circlize", aspect = 1),
  ggpairs = list(label = "Scatterplot matrix (GGally)", short = "Pairs", key = "explore_ggpairs", pkg = "GGally", aspect = 1))
EXPLORE_PKGS <- c("ggcorrplot", "ComplexHeatmap", "qgraph", "circlize", "GGally", "ggplot2")
EXPLORE_GREY <- "#8A9099"
EXPLORE_CAP <- 10000L       # most rows used by the correlation views
EXPLORE_PAIRS_CAP <- 600L  # most rows drawn in the scatterplot matrix

explore_opts <- function(shape = "square", type = "lower", coef = FALSE, sig = FALSE, threshold = 0.3, layout = "spring", focus = NULL, max_cols = 8L) {
  list(shape = if (shape %in% c("square", "circle")) shape else "square", type = if (type %in% c("lower", "full")) type else "lower", coef = isTRUE(coef), sig = isTRUE(sig),
       threshold = min(0.95, max(0.05, as.numeric(threshold)[1])), layout = if (layout %in% c("spring", "circle")) layout else "spring", focus = focus, max_cols = as.integer(max_cols))
}

# The plain install note for a missing package (ComplexHeatmap is on Bioconductor, the rest on CRAN).
explore_install_hint <- function(pkg) {
  if (identical(pkg, "ComplexHeatmap")) return("The clustered heatmap needs the ComplexHeatmap package (Bioconductor). Install it once with BiocManager::install(\"ComplexHeatmap\"), then restart the app.")
  sprintf("This view needs the %s package. Install it once with install.packages(\"%s\"), then restart the app.", pkg, pkg)
}
# Why a view cannot be drawn here (NULL when it can): the package is not installed.
explore_missing <- function(kind) {
  pk <- EXPLORE_KINDS[[kind]]$pkg
  if (is.null(pk) || requireNamespace(pk, quietly = TRUE)) NULL else explore_install_hint(pk)
}

# Prepare the selected columns: numeric columns for the correlation views, a capped row sample, pairwise n, and r kept for every pair (AT48/S1: small pairs are drawn in full colour and marked *).
explore_prepare <- function(df, vars, y = NULL, method = "pearson", order = "sorted", small_n = 30L, cap = EXPLORE_CAP, seed = 1L) {
  vars <- intersect(vars, names(df)); n_total <- nrow(df)
  isn <- vapply(vars, function(v) is.numeric(df[[v]]), logical(1))
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE); old <- if (had) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (had) assign(".Random.seed", old, envir = globalenv()), add = TRUE)
  d <- df
  if (n_total > cap) { set.seed(seed); d <- df[sort(sample.int(n_total, cap)), , drop = FALSE] }
  cr <- if (sum(isn) >= 2) eda_cor(d, vars[isn], method, order) else NULL
  r <- NULL; p <- NULL; blanked <- 0L; small <- NULL
  if (!is.null(cr)) {
    r <- cr$r; nn <- cr$n; diag(r) <- NA_real_
    small <- nn < small_n; small[is.na(small)] <- TRUE; diag(small) <- FALSE
    blanked <- sum(small[upper.tri(small)] & !is.na(r[upper.tri(r)]))
    # AT48/S1: keep r for small pairs (drawn in full colour, marked * with their pairwise n)
    tt <- r * sqrt(pmax(nn - 2, 1) / pmax(1 - r^2, 1e-12)); p <- 2 * stats::pt(-abs(tt), pmax(nn - 2, 1)); p[is.na(r)] <- NA_real_
  }
  list(data = d, vars = vars, numeric = vars[isn], left_out = vars[!isn], y = y, method = method, order = order, small_n = small_n, n_total = n_total, n_used = nrow(d),
       sampled = n_total > cap, cap = cap, seed = seed, r = r, p = p, n_pair = if (!is.null(cr)) cr$n else NULL, blanked = blanked, small_pair = small,
       n_min = if (!is.null(cr)) min(cr$n[upper.tri(cr$n)]) else NA_real_)
}

# Pairs (lower triangle) with a value, strongest first.
explore_links <- function(ex) {
  if (is.null(ex$r)) return(NULL)
  r <- ex$r; k <- nrow(r); ix <- which(lower.tri(r), arr.ind = TRUE)
  out <- data.frame(a = rownames(r)[ix[, 1]], b = colnames(r)[ix[, 2]], r = r[ix], stringsAsFactors = FALSE)
  out <- out[!is.na(out$r), , drop = FALSE]
  out[order(-abs(out$r)), , drop = FALSE]
}

# One takeaway sentence that names the finding (used as the plot title and in the PNG).
explore_title <- function(kind, ex, opts = explore_opts()) {
  nm <- length(ex$numeric); lk <- explore_links(ex)
  if (kind == "ggpairs") {
    d <- explore_pairs_cols(ex, opts)
    if (length(d$numeric) >= 2) { l2 <- explore_links(explore_prepare(d$data, d$numeric, method = ex$method, small_n = ex$small_n, cap = EXPLORE_PAIRS_CAP, seed = ex$seed))
      if (!is.null(l2) && nrow(l2)) return(if (abs(l2$r[1]) >= 0.3) sprintf("%s vs %s is the strongest pair (r = %s); check its shape, since one r can hide curves and groups", l2$a[1], l2$b[1], fmt_fix(l2$r[1], 2))
        else sprintf("No pair is strongly linked (largest |r| is %s); look for groups and curves instead", fmt_fix(abs(l2$r[1]), 2))) }
    return(sprintf("Each panel pairs two of %d columns, so look for groups and curves that one number hides", length(d$cols)))
  }
  if (is.null(lk)) return("Pick at least two numeric columns to see how they move together")
  if (!nrow(lk)) return("Every pair has too few rows to compare")
  thr <- if (kind %in% c("qgraph", "circlize")) opts$threshold else 0.5
  yv <- ex$y; ylk <- if (!is.null(yv) && yv %in% ex$numeric) lk[lk$a == yv | lk$b == yv, , drop = FALSE] else NULL
  lead <- if (!is.null(ylk) && nrow(ylk)) { o <- ifelse(ylk$a[1] == yv, ylk$b[1], ylk$a[1]); sprintf("%s is the column most related to %s (r = %s)", o, yv, fmt_fix(ylk$r[1], 2)) }
          else sprintf("%s and %s %s (r = %s)", lk$a[1], lk$b[1], if (lk$r[1] < 0) "move in opposite directions" else "move together", fmt_fix(lk$r[1], 2))
  k <- sum(abs(lk$r) >= thr)
  if (k == 0) return(sprintf("No pair reaches |r| of %s; the strongest is %s", fmt_fix(thr, 2), sprintf("%s and %s (r = %s)", lk$a[1], lk$b[1], fmt_fix(lk$r[1], 2))))
  sprintf("%s; %d of %d pairs %s |r| of %s", lead, k, nrow(lk), if (k == 1) "reaches" else "reach", fmt_fix(thr, 2))
}

# A note under the plot: n, what was left out, which pairs are small (marked *).
explore_note <- function(kind, ex, opts = explore_opts()) {
  out <- character(0)
  if (kind == "ggpairs") {
    d <- explore_pairs_cols(ex, opts)
    out <- c(out, sprintf("n = %s rows drawn%s; %d of %d selected columns shown%s.", fmt_n(nrow(d$data)), if (nrow(d$data) < ex$n_total) sprintf(" (a random sample of %s, seed %d)", fmt_n(ex$n_total), ex$seed) else "", length(d$cols), length(ex$vars),
      if (length(d$cols) < length(ex$vars)) sprintf("; pick fewer columns to choose which (the most that stay readable is %d)", opts$max_cols) else ""))
    if (!is.null(d$colour)) out <- c(out, sprintf("Colour: %s (accent = %s, greys = the other groups).", ex$y, d$focus))
    return(out)
  }
  out <- c(out, sprintf("n = %s rows%s; %s correlation of %d numeric columns (each pair uses the rows where both have a value, fewest = %s).", fmt_n(ex$n_used),
    if (ex$sampled) sprintf(" (a random sample of %s, seed %d)", fmt_n(ex$n_total), ex$seed) else "", if (ex$method == "spearman") "Spearman" else "Pearson", length(ex$numeric), fmt_n(ex$n_min)))
  if (length(ex$left_out)) out <- c(out, sprintf("Left out (not numeric): %s. Category pairs are in the Cramer's V table below.", paste(ex$left_out, collapse = ", ")))
  if (ex$blanked > 0) {
    out <- c(out, sprintf("%d pair(s) with fewer than %d rows are drawn in full colour and marked *%s.", ex$blanked, ex$small_n,
      if (kind %in% c("qgraph", "circlize")) "; this view draws links, so see the heatmap for each pair's r and n" else ""))
    if (!(kind %in% c("qgraph", "circlize")) && !is.null(ex$small_pair) && !is.null(ex$n_pair)) {
      sm <- ex$small_pair; nn <- ex$n_pair
      idx <- which(upper.tri(sm) & sm & !is.na(ex$r), arr.ind = TRUE)
      if (nrow(idx)) {
        bits <- sprintf("%s vs %s n = %s", rownames(sm)[idx[, 1]], colnames(sm)[idx[, 2]], nn[idx])
        out <- c(out, paste0("Pairwise n for pairs marked *: ", paste(bits, collapse = "; "), "."))
      }
    }
  }
  out
}

# AT48/S1: mark small-n pairs with * (as the main heatmap does) and, when coefficients are shown, add the pairwise n.
explore_mark_small <- function(gp, ex, opts = explore_opts()) {
  sm <- ex$small_pair
  if (is.null(sm) || is.null(ex$r) || !any(sm & !is.na(ex$r))) return(gp)
  b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(gp)))
  pp <- b$layout$panel_params[[1]]
  xl <- pp$x$get_labels(); yl <- pp$y$get_labels()
  if (is.null(xl) || is.null(yl)) return(gp)
  cells <- b$data[[1]]
  li <- which(vapply(b$data, function(z) "label" %in% names(z), logical(1)))
  lab <- if (length(li)) b$data[[li[1]]] else NULL
  vx <- xl[cells$x]; vy <- yl[cells$y]
  ii <- match(vx, rownames(ex$r)); jj <- match(vy, colnames(ex$r))
  ok <- !is.na(ii) & !is.na(jj)
  is_small <- rep(FALSE, nrow(cells))
  is_small[ok] <- sm[cbind(ii[ok], jj[ok])] & !is.na(ex$r[cbind(ii[ok], jj[ok])]) & vx[ok] != vy[ok]
  if (!any(is_small)) return(gp)
  nn <- rep(NA_real_, nrow(cells)); nn[ok] <- ex$n_pair[cbind(ii[ok], jj[ok])]
  if (isTRUE(opts$coef) && !is.null(lab) && nrow(lab) == nrow(cells)) {
    # keep the cell compact: coefficient plus *, on a small white pad that covers the plain coefficient.
    # The pairwise n is listed in the note under the plot, so the label stays inside the cell.
    d <- data.frame(x = cells$x[is_small], y = cells$y[is_small], label = paste0(lab$label[is_small], "*"), col = lab$colour[is_small], stringsAsFactors = FALSE)
    gp + ggplot2::geom_label(data = d, ggplot2::aes(x = x, y = y, label = label), inherit.aes = FALSE, colour = d$col, fill = "#FFFFFF", linewidth = 0, label.padding = grid::unit(0.02, "lines"), size = 3)
  } else {
    # numbers are off: mark the small pair with * only, so the mark fits the cell
    d <- data.frame(x = cells$x[is_small], y = cells$y[is_small], stringsAsFactors = FALSE)
    gp + ggplot2::geom_text(data = d, ggplot2::aes(x = x, y = y), inherit.aes = FALSE, label = "*", colour = "#3C4043", size = 4, vjust = 0.75)
  }
}

explore_wrap <- function(title, width = 70) if (is.null(title)) NULL else paste(strwrap(title, width), collapse = "\n")

explore_text_plot <- function(msg, title = NULL) {
  graphics::par(mar = c(1, 1, if (is.null(title)) 1 else 3, 1)); graphics::plot.new()
  graphics::text(0.5, 0.5, paste(strwrap(msg, 46), collapse = "\n"), col = "#5F6368", cex = 1.1)
  if (!is.null(title)) graphics::title(main = title, adj = 0, cex.main = 1, font.main = 2)
  invisible(NULL)
}

# Columns and sample for the scatterplot matrix: the Y first (when selected), at most max_cols, and a capped row sample.
explore_pairs_cols <- function(ex, opts = explore_opts()) {
  cols <- ex$vars; mx <- max(2L, opts$max_cols)
  if (length(cols) > mx) { keep <- if (!is.null(ex$y) && ex$y %in% cols) c(ex$y, setdiff(cols, ex$y)) else cols; cols <- keep[seq_len(mx)] }
  d <- ex$data[, cols, drop = FALSE]
  if (nrow(d) > EXPLORE_PAIRS_CAP) { had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE); old <- if (had) get(".Random.seed", envir = globalenv()) else NULL
    set.seed(ex$seed); d <- d[sort(sample.int(nrow(d), EXPLORE_PAIRS_CAP)), , drop = FALSE]; if (had) assign(".Random.seed", old, envir = globalenv()) }
  for (v in cols) if (!is.numeric(d[[v]])) { f <- factor(as.character(d[[v]])); if (nlevels(f) > 12) f <- factor(f, levels = names(sort(table(f), decreasing = TRUE))[1:12]); d[[v]] <- f }
  colour <- NULL; focus <- NULL
  if (!is.null(ex$y) && ex$y %in% cols && !is.numeric(d[[ex$y]]) && nlevels(d[[ex$y]]) <= 6) {
    colour <- ".y_group"; d[[colour]] <- d[[ex$y]]; lv <- levels(d[[ex$y]])
    focus <- if (!is.null(opts$focus) && opts$focus %in% lv) opts$focus else lv[length(lv)] }
  list(cols = cols, data = d, numeric = cols[vapply(cols, function(v) is.numeric(d[[v]]), logical(1))], colour = colour, focus = focus)
}

# Draw one view on the current device. title = NULL on screen (the app shows it as text above the plot); the PNG and the script pass it.
explore_draw <- function(kind, ex, opts = explore_opts(), title = NULL, caption = NULL) {
  narrow <- identical(kind, "ggpairs") && opts$max_cols <= 4L   # phone-width scatterplot matrix: shorter lines and names so nothing is clipped
  title <- explore_wrap(title, if (narrow) 38 else if (kind %in% c("circlize", "qgraph")) 64 else 72)
  miss <- explore_missing(kind); if (!is.null(miss)) return(explore_text_plot(miss, title))
  if (kind != "ggpairs" && is.null(ex$r)) return(explore_text_plot("Pick at least two numeric columns.", title))
  if (kind == "ggpairs" && length(ex$vars) < 2) return(explore_text_plot("Pick at least two columns.", title))
  cap_txt <- if (is.null(caption)) NULL else paste(strwrap(caption, if (narrow) 56 else 110), collapse = "\n")
  grey <- EXPLORE_GREY
  if (kind == "ggcorrplot") {
    gp <- ggcorrplot::ggcorrplot(ex$r, method = opts$shape, type = opts$type, hc.order = FALSE, lab = opts$coef, lab_size = 3, colors = c("#7A8088", "#FFFFFF", NAVY), outline.color = "#FFFFFF",
      p.mat = if (opts$sig) ex$p else NULL, sig.level = 0.05, insig = "pch", pch = 4, pch.col = "#5F6368", pch.cex = 4, ggtheme = ggplot2::theme_minimal(base_size = 12), legend.title = "r")
    gp <- explore_mark_small(gp, ex, opts)
    gp <- gp + ggplot2::theme(panel.grid = ggplot2::element_blank(), plot.title = ggplot2::element_text(face = "bold", hjust = 0, size = 13), plot.title.position = "plot", axis.text.x = ggplot2::element_text(size = 10, colour = "#3C4043"), axis.text.y = ggplot2::element_text(size = 10, colour = "#3C4043"))
    if (!is.null(title) || !is.null(cap_txt)) gp <- gp + ggplot2::labs(title = title, caption = cap_txt)
    suppressWarnings(suppressMessages(print(gp)))
  } else if (kind == "complexheatmap") {
    m <- ex$r; f <- m; f[is.na(f)] <- 0; diag(f) <- 1; hc <- stats::hclust(stats::as.dist(1 - abs(f)), method = "average")
    sm <- ex$small_pair
    cf <- if (ncol(m) <= 14) function(j, i, x, y, w, h, fill) { z <- m[i, j]; if (!is.na(z)) { star <- !is.null(sm) && isTRUE(sm[i, j]); grid::grid.text(paste0(heat_label(z), if (star) paste0("* n=", ex$n_pair[i, j]) else ""), x, y, gp = grid::gpar(fontsize = if (star) 6.5 else 8, col = heat_text_color(z))) } } else NULL
    ht <- ComplexHeatmap::Heatmap(m, name = "r", col = circlize::colorRamp2(c(-1, 0, 1), c("#7A8088", "#FFFFFF", NAVY)), na_col = "#FFFFFF", cluster_rows = hc, cluster_columns = hc,
      row_dend_width = grid::unit(14, "mm"), column_dend_height = grid::unit(12, "mm"), rect_gp = grid::gpar(col = "#FFFFFF", lwd = 1), cell_fun = cf,
      row_names_gp = grid::gpar(fontsize = 9), column_names_gp = grid::gpar(fontsize = 9), heatmap_legend_param = list(title = "r", at = c(-1, -0.5, 0, 0.5, 1)))
    if (is.null(title)) ComplexHeatmap::draw(ht, padding = grid::unit(c(2, 2, 2, 2), "mm"))
    else ComplexHeatmap::draw(ht, column_title = title, column_title_gp = grid::gpar(fontsize = 12, fontface = "bold"), padding = grid::unit(c(2, 2, 2, 2), "mm"))
  } else if (kind == "qgraph") {
    m <- ex$r; m[is.na(m)] <- 0; diag(m) <- 0
    if (!any(abs(m) >= opts$threshold)) return(explore_text_plot(sprintf("No pair reaches |r| of %s. Lower the cut-off to see links.", fmt_fix(opts$threshold, 2)), title))
    set.seed(ex$seed); circ <- identical(opts$layout, "circle")
    graphics::par(mar = c(1, 1, if (is.null(title)) 1 else 3, 1))
    L <- qgraph::qgraph(abs(m), layout = opts$layout, DoNotPlot = TRUE)$layout
    L <- sweep(L, 2, pmax(apply(abs(L), 2, max), 1e-9), "/") * (if (circ) 0.5 else 0.62)   # nodes use the plot area; room is left for the names
    qgraph::qgraph(m, graph = "default", layout = L, rescale = FALSE, threshold = opts$threshold, labels = FALSE, posCol = NAVY, negCol = grey, color = "#C9CED6", border.color = grey,
      vsize = 3.5, maximum = 1, minimum = 0, esize = 8, mar = c(2, 2, 2, 2))
    nm <- colnames(m); nm <- ifelse(nchar(nm) > 20, paste0(substr(nm, 1, 18), ".."), nm)
    pos <- if (circ) ifelse(L[, 1] > 0.05, 4, ifelse(L[, 1] < -0.05, 2, ifelse(L[, 2] >= 0, 3, 1))) else rep(3, nrow(L))
    graphics::par(xpd = NA)
    graphics::text(L[, 1], L[, 2], nm, pos = pos, offset = 0.7, cex = 0.8, col = "#202124")
    if (!is.null(title)) graphics::title(main = title, adj = 0, cex.main = 1.1, font.main = 2)
  } else if (kind == "circlize") {
    m <- ex$r; m[is.na(m)] <- 0; diag(m) <- 0; m[abs(m) < opts$threshold] <- 0
    keep <- rowSums(abs(m)) > 0
    if (!any(keep)) return(explore_text_plot(sprintf("No pair reaches |r| of %s. Lower the cut-off to see links.", fmt_fix(opts$threshold, 2)), title))
    m <- m[keep, keep, drop = FALSE]
    short <- make.unique(ifelse(nchar(colnames(m)) > 20, paste0(substr(colnames(m), 1, 18), ".."), colnames(m))); dimnames(m) <- list(short, short)
    cc <- grDevices::col2rgb(ifelse(m < 0, "#8A9099", NAVY)); cm <- matrix(grDevices::rgb(cc[1, ], cc[2, ], cc[3, ], alpha = 255 * (0.25 + 0.6 * abs(m)), maxColorValue = 255), nrow(m), dimnames = dimnames(m))   # stronger link = deeper colour
    graphics::par(mar = c(1, 1, if (is.null(title)) 1 else 3, 1)); graphics::plot.new()
    few <- ncol(m) <= 3   # with 2-3 sectors the names sit at the poles: draw them along the arc (flat) so they take little radial room and are never clipped
    tw <- if (few) 0.16 else max(graphics::strwidth(colnames(m), cex = 0.8, units = "inches")) * 1.12 / (min(graphics::par("pin")) / 2)   # the longest name, in circle radii
    circlize::circos.clear(); on.exit(circlize::circos.clear(), add = TRUE)
    circlize::circos.par(gap.after = 4, track.margin = c(0.01, 0.01))
    circlize::chordDiagram(abs(m), symmetric = TRUE, col = cm, grid.col = stats::setNames(rep("#C9CED6", ncol(m)), colnames(m)), transparency = 0, annotationTrack = "grid",
      preAllocateTracks = list(track.height = min(0.6, max(0.12, tw))), annotationTrackHeight = 0.04, link.sort = TRUE, link.decreasing = TRUE)
    circlize::circos.track(track.index = 1, bg.border = NA, panel.fun = function(x, y) {
      if (few) circlize::circos.text(circlize::CELL_META$xcenter, circlize::CELL_META$ylim[1], circlize::CELL_META$sector.index, facing = "bending.inside", niceFacing = TRUE, adj = c(0.5, 0), cex = 0.8, col = "#202124")
      else circlize::circos.text(circlize::CELL_META$xcenter, circlize::CELL_META$ylim[1], circlize::CELL_META$sector.index, facing = "clockwise", niceFacing = TRUE, adj = c(0, 0.5), cex = 0.8, col = "#202124") })
    if (!is.null(title)) graphics::title(main = title, adj = 0, cex.main = 1.1, font.main = 2)
  } else if (kind == "ggpairs") {
    d <- explore_pairs_cols(ex, opts); cols <- d$cols
    if (narrow) { sh <- make.unique(ifelse(nchar(cols) > 9, abbreviate(cols, 9, method = "both.sides"), cols)); names(d$data)[match(cols, names(d$data))] <- sh; cols <- sh }
    pal <- NULL
    if (!is.null(d$colour)) { lv <- levels(d$data[[ex$y]]); pal <- stats::setNames(rep(c("#C9CED6", "#9AA0A6", "#7A8088", "#B0B7C3", "#5F6368"), length.out = length(lv)), lv); pal[d$focus] <- NAVY }
    mp <- if (!is.null(d$colour)) ggplot2::aes(colour = .y_group, fill = .y_group) else NULL
    gp <- suppressWarnings(suppressMessages(GGally::ggpairs(d$data, columns = match(cols, names(d$data)), mapping = mp, progress = FALSE,
      upper = list(continuous = GGally::wrap("cor", size = 3, colour = "#3C4043", stars = FALSE), combo = GGally::wrap("box_no_facet", alpha = 0.5), discrete = GGally::wrap("count", size = 3)),
      lower = list(continuous = GGally::wrap("points", alpha = 0.35, size = 0.8), combo = GGally::wrap("facethist", bins = 15), discrete = GGally::wrap("facetbar")),
      diag = list(continuous = GGally::wrap("densityDiag", alpha = 0.45), discrete = GGally::wrap("barDiag")))))
    th <- ggplot2::theme_minimal(base_size = 10) + ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), strip.text = ggplot2::element_text(size = if (narrow) 7 else 8, face = "bold"), axis.text = ggplot2::element_text(size = if (narrow) 6 else 7, colour = "#3C4043"),
      plot.title = ggplot2::element_text(face = "bold", hjust = 0, size = if (narrow) 11 else 13), plot.caption = ggplot2::element_text(size = if (narrow) 6 else 8, hjust = 0), plot.title.position = "plot", legend.position = "none")
    gp <- gp + th
    if (!is.null(pal)) gp <- gp + ggplot2::scale_colour_manual(values = pal) + ggplot2::scale_fill_manual(values = pal)
    if (!is.null(title) || !is.null(cap_txt)) gp <- gp + ggplot2::labs(title = title, caption = cap_txt)
    suppressWarnings(suppressMessages(print(gp)))
  }
  if (!is.null(cap_txt) && kind %in% c("complexheatmap", "qgraph", "circlize")) {
    if (kind == "complexheatmap") grid::grid.text(cap_txt, x = grid::unit(2, "mm"), y = grid::unit(2, "mm"), just = c("left", "bottom"), gp = grid::gpar(fontsize = 7, col = "#5F6368"))
    else graphics::mtext(cap_txt, side = 1, line = -0.5, adj = 0, cex = 0.55, col = "#5F6368")
  }
  invisible(NULL)
}
