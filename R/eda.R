# Decision Tree Pro: exploratory data analysis helpers (full data).

# Correlation matrix of numeric columns with pairwise n, ordered "sorted" (by mean absolute
# correlation, high to low) or "clustered" (hierarchical clustering on 1 - |r|).
eda_cor <- function(df, vars, method = "pearson", order = "sorted") {
  vars <- vars[vapply(vars, function(v) is.numeric(df[[v]]), logical(1))]
  if (length(vars) < 2) return(NULL)
  X <- as.matrix(df[, vars, drop = FALSE])
  r <- suppressWarnings(stats::cor(X, method = method, use = "pairwise.complete.obs"))
  ok <- !is.na(X); nn <- crossprod(ok * 1)
  ord <- if (order == "clustered" && length(vars) > 2) {
    dd <- 1 - abs(r); dd[is.na(dd)] <- 1; stats::hclust(stats::as.dist(dd), method = "average")$order
  } else order(-rowMeans(abs(r) - diag(length(vars)), na.rm = TRUE))
  list(r = r[ord, ord, drop = FALSE], n = nn[ord, ord, drop = FALSE], method = method, order = order)
}

# Cramer's V for two categorical vectors (complete pairs), with chi-square p and n.
cramers_v <- function(x, y) {
  ok <- !is.na(x) & !is.na(y); tab <- table(droplevels(as.factor(x[ok])), droplevels(as.factor(y[ok])))
  if (min(dim(tab)) < 2) return(list(v = NA_real_, p = NA_real_, n = sum(ok), table = tab))
  cs <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
  list(v = sqrt(unname(cs$statistic) / (sum(tab) * (min(dim(tab)) - 1))), p = cs$p.value, n = sum(tab), table = tab)
}

cramers_table <- function(df, vars) {
  cv <- vars[!vapply(vars, function(v) is.numeric(df[[v]]), logical(1))]
  if (length(cv) < 2) return(NULL)
  pr <- utils::combn(cv, 2)
  out <- do.call(rbind, lapply(seq_len(ncol(pr)), function(j) { c2 <- cramers_v(df[[pr[1, j]]], df[[pr[2, j]]])
    data.frame(`Variable 1` = pr[1, j], `Variable 2` = pr[2, j], `Cramer's V` = c2$v, `Chi-square p` = c2$p, n = c2$n, check.names = FALSE, stringsAsFactors = FALSE) }))
  out[order(-out$`Cramer's V`), , drop = FALSE]
}

missing_summary <- function(df, vars) {
  m <- vapply(vars, function(v) sum(is.na(df[[v]])), numeric(1))
  out <- data.frame(Variable = vars, Missing = m, `% missing` = 100 * m / max(1, nrow(df)), `Non-missing n` = nrow(df) - m, check.names = FALSE, stringsAsFactors = FALSE)
  out <- out[order(-out$Missing, out$Variable), , drop = FALSE]; rownames(out) <- NULL
  attr(out, "complete_rows") <- sum(stats::complete.cases(df[, vars, drop = FALSE]))
  out
}

# Keep rows matching one filter: levels for a categorical column, a [lo, hi] range for a numeric one.
eda_filter <- function(df, var = NULL, levels = NULL, range = NULL) {
  if (is.null(var) || !nzchar(var) || !var %in% names(df)) return(df)
  x <- df[[var]]
  keep <- if (is.numeric(x)) { if (length(range) == 2) !is.na(x) & x >= range[1] & x <= range[2] else rep(TRUE, length(x)) }
          else if (length(levels)) !is.na(x) & as.character(x) %in% levels else rep(TRUE, length(x))
  df[keep, , drop = FALSE]
}

cramers_display <- function(ct) { ct$`Cramer's V` <- fmt_fix(ct$`Cramer's V`, 3); names(ct)[names(ct) == "Cramer's V"] <- "Cramer's V (uncorrected)"; ct$`Chi-square p` <- fmt_pv(ct$`Chi-square p`); ct$n <- fmt_n(ct$n); ct }
missing_display <- function(ms) { ms$Missing <- fmt_n(ms$Missing); ms$`% missing` <- fmt_fix(ms$`% missing`, 1); ms$`Non-missing n` <- fmt_n(ms$`Non-missing n`); ms }

# Heatmap cell colour (grey -1 .. white 0 .. navy +1) and a readable text colour chosen by luminance.
HEAT_STOPS <- list(neg = c(122, 128, 136), mid = c(255, 255, 255), pos = c(31, 58, 95))
heat_rgb <- function(r) { t <- abs(r); end <- if (r < 0) HEAT_STOPS$neg else HEAT_STOPS$pos; HEAT_STOPS$mid + (end - HEAT_STOPS$mid) * t }
rel_lum <- function(rgb) { c <- rgb / 255; c <- ifelse(c <= 0.03928, c / 12.92, ((c + 0.055) / 1.055)^2.4); sum(c(0.2126, 0.7152, 0.0722) * c) }
contrast_ratio <- function(l1, l2) (max(l1, l2) + 0.05) / (min(l1, l2) + 0.05)
heat_text_color <- function(r) {
  if (is.na(r)) return(NA_character_)
  L <- rel_lum(heat_rgb(r))
  # White or black, whichever contrasts more; with these two the worse case is still about 4.6:1 (WCAG AA).
  if (contrast_ratio(L, 1) >= contrast_ratio(L, 0)) "#FFFFFF" else "#000000"
}

# S2: rows with a missing Y never reach the prepared data, so say so next to the missing summary.
missing_y_line <- function(dropped, n_kept, y) {
  if (!length(dropped) || is.na(dropped) || dropped == 0) return(NULL)
  sprintf("%s row(s) with a missing Y (%s) are not included (the file has %s rows), so %s shows 0 missing here.", fmt_n(dropped), y, fmt_n(n_kept + dropped), y)
}
# S1: groups with fewer than 30 rows in a category view.
small_groups <- function(x, cut = 30L) { tab <- table(as.character(x[!is.na(x)])); tab[tab < cut] }
small_line <- function(sm, cut = 30L) if (!length(sm)) NULL else sprintf("Groups with fewer than %d rows: %s.", as.integer(cut), paste(sprintf("%s (n = %s)", names(sm), fmt_n(as.numeric(sm))), collapse = ", "))

# Heatmap cell label: 2 decimals, and a tiny negative r is shown as 0.00, never -0.00.
heat_label <- function(r) sprintf("%.2f", ifelse(abs(r) < 0.005, 0, r))
