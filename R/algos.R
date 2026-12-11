# Decision Tree Pro v1.4: tree algorithms (AT30-AT33).
#   partition  JMP-style LogWorth engine (default, engine.R)
#   cart       rpart-equivalent search: Gini (classification) / ANOVA SS (regression) improvement, binary splits, cp stop
#   ctree      partykit::ctree conditional-inference test per X, Bonferroni across X, binary splits, alpha stop
#   chaid      in-app CHAID (not on CRAN): chi-square merge of categories, Bonferroni-adjusted p, multiway splits
#   c50        in-app C5.0-style search: gain ratio, multiway splits on nominals (validated against C50 when installed)
# Every algorithm returns the same split object as the Partition engine plus crit (rank key, bigger is better),
# crit_name, p_adj (where a test exists) and, for multiway splits, kind = "multi" with k children.

ALGOS <- list(
  partition = list(label = "Partition (JMP-style, LogWorth)", short = "Partition", crit_name = "LogWorth", multiway = FALSE),
  cart = list(label = "CART (rpart)", short = "CART", crit_name = "Gini improvement", multiway = FALSE),
  ctree = list(label = "Conditional inference (ctree)", short = "ctree", crit_name = "1 - adjusted p", multiway = FALSE),
  chaid = list(label = "CHAID (multiway)", short = "CHAID", crit_name = "Adjusted chi-square p", multiway = TRUE),
  c50 = list(label = "C5.0-style (in-app)", short = "C5.0", crit_name = "Gain ratio", multiway = TRUE))
MULTIWAY_B <- 12L
algo_ids <- function() names(ALGOS)
algo_choices <- function() stats::setNames(names(ALGOS), vapply(ALGOS, function(a) a$label, ""))
algo_label <- function(a) if (is.null(ALGOS[[a]])) a else ALGOS[[a]]$label
algo_crit_name <- function(ctx) {
  a <- ctx$settings$algorithm %||% "partition"
  if (a == "partition") return(if (identical(ctx$settings$criterion, "gini")) "Gini improvement" else "LogWorth")
  if (a == "cart") return(if (ctx$tree_type == "regression") "SS (ANOVA) improvement" else "Gini improvement")
  ALGOS[[a]]$crit_name
}
algo_default_settings <- function(a) switch(a,
  partition = list(), cart = list(cp = 0.01, one_se = FALSE), ctree = list(alpha = 0.05),
  chaid = list(chaid_alpha_split = 0.05, chaid_alpha_merge = 0.05, chaid_bins = 10L),
  c50 = list(c50_min_gain = 1e-6), list())

if (!exists("%||%", mode = "function")) "%||%" <- function(a, b) if (is.null(a)) b else a

tree_B <- function(tree) if (is.null(tree$B)) 2L else as.integer(tree$B)
kid_ids <- function(tree, id) {
  num <- as.numeric(id); B <- tree_B(tree)
  k <- format(B * num + (0:(B - 1)), scientific = FALSE, trim = TRUE)
  k[k %in% names(tree$nodes)]
}
parent_id <- function(tree, id) format(floor(as.numeric(id) / tree_B(tree)), scientific = FALSE, trim = TRUE)
split_k <- function(sp) if (identical(sp$kind, "multi")) length(sp$child_n) else 2L

# Ordinal predictors are stored as level codes 1..k inside the app, while multiway groups hold level names
# (so rules, R and SQL exports show real values). Map codes to names before comparing with the groups.
split_x_labels <- function(sp, x) {
  if (identical(sp$xtype, "Ordinal") && !is.null(sp$ord_levels) && !is.factor(x) && !is.character(x)) return(sp$ord_levels[as.integer(x)])
  as.character(x)
}

# Which child (1..k) each x goes to. Binary splits: 1 = left, 2 = right.
child_index <- function(sp, x) {
  if (!identical(sp$kind, "multi")) {
    g <- goes_left(sp, x)
    return(list(child = ifelse(g$left, 1L, 2L), unseen = g$unseen, missing = g$missing))
  }
  miss <- is.na(x); unseen <- rep(FALSE, length(x))
  ch <- rep(NA_integer_, length(x))
  if (!is.null(sp$cuts)) {
    xv <- if (is.factor(x)) as.integer(x) else as.numeric(x)
    ch[!miss] <- findInterval(xv[!miss], sp$cuts) + 1L
  } else {
    xc <- split_x_labels(sp, x)
    for (j in seq_along(sp$groups)) ch[!miss & xc %in% sp$groups[[j]]] <- j
    unseen <- !miss & is.na(ch)
  }
  big <- sp$miss_child %||% which.max(sp$child_n)
  ch[is.na(ch)] <- big
  list(child = ch, unseen = unseen, missing = miss)
}

# Rule text for child j of a split ("" for the edge into the root).
child_rule <- function(sp, j) {
  if (!identical(sp$kind, "multi")) { r <- split_rules(sp); return(if (j == 1) r$left else r$right) }
  ml <- if (isTRUE(sp$has_missing) && j == (sp$miss_child %||% 0)) paste0(" (or missing, n = ", format(sp$n_missing, big.mark = ","), ")") else ""
  if (!is.null(sp$cuts) && is.null(sp$groups)) {
    k <- length(sp$cuts) + 1L
    r <- if (j == 1) paste0(sp$var, " < ", fmt_num(sp$cuts[1])) else if (j == k) paste0(sp$var, " >= ", fmt_num(sp$cuts[k - 1]))
         else paste0(fmt_num(sp$cuts[j - 1]), " <= ", sp$var, " < ", fmt_num(sp$cuts[j]))
  } else r <- paste0(sp$var, " in {", paste(sp$groups[[j]], collapse = ", "), "}")
  paste0(r, ml)
}
all_child_rules <- function(sp) vapply(seq_len(split_k(sp)), function(j) child_rule(sp, j), "")

# Stop rule per algorithm (TRUE = do not split).
algo_stop <- function(ctx, tree, sp) {
  s <- ctx$settings; a <- s$algorithm %||% "partition"
  if (a == "partition") {
    if (s$criterion == "logworth" && sp$logworth < s$min_logworth) return(TRUE)
    return(sp$stat <= 0)
  }
  if (isTRUE(sp$stat <= 0)) return(TRUE)
  switch(a,
    cart = { r <- tree$nodes[["1"]]$rows; y <- ctx$y[r]
             tot <- if (ctx$tree_type == "regression") sum((y - mean(y))^2) else length(y) - max(tabulate(y, ctx$K))
             # growth stop as in rpart: the node's own risk is already within cp of the root risk (cp then prunes after growth, see cart_cp_prune)
             sp$gini <= 0 || (!is.null(sp$node_risk) && sp$node_risk <= (s$cp %||% 0.01) * tot) },
    ctree = !is.finite(sp$p_adj) || sp$p_adj >= (s$alpha %||% 0.05),
    chaid = !is.finite(sp$p_adj) || sp$p_adj >= (s$chaid_alpha_split %||% 0.05),
    c50 = !is.finite(sp$gain) || sp$gain <= (s$c50_min_gain %||% 1e-6),
    FALSE)
}

# ---- dispatcher ---------------------------------------------------------------
best_split_var <- function(ctx, rows, v) {
  a <- ctx$settings$algorithm %||% "partition"
  if (a == "partition") return(partition_best_split_var(ctx, rows, v))
  sp <- switch(a, cart = cart_best_split(ctx, rows, v), ctree = ctree_best_split(ctx, rows, v),
               chaid = chaid_best_split(ctx, rows, v), c50 = c50_best_split(ctx, rows, v), NULL)
  if (!is.null(sp)) sp$crit_name <- algo_crit_name(ctx)
  sp
}

cart_best_split <- function(ctx, rows, v) {
  c2 <- ctx; c2$settings$criterion <- "gini"
  sp <- partition_best_split_var(c2, rows, v)
  if (!is.null(sp)) {
    sp$crit <- sp$gini; sp$p_adj <- NA_real_
    # rpart's growth stop uses the drop in risk (misclassifications for a categorical Y, squared error for a numeric Y), not the Gini gain
    sp$risk_gain <- if (ctx$tree_type == "regression") sp$gini else {
      y <- ctx$y[rows]; gl <- goes_left(sp, ctx$X[[v]][rows])$left
      risk <- function(yy) length(yy) - max(tabulate(yy, ctx$K))
      risk(y) - risk(y[gl]) - risk(y[!gl])
    }
    sp$node_risk <- if (ctx$tree_type == "regression") { y <- ctx$y[rows]; sum((y - mean(y))^2) } else { yy <- ctx$y[rows]; length(yy) - max(tabulate(yy, ctx$K)) }
  }
  sp
}

# Sufficient stats of a (possibly multi-group) assignment, shared by CHAID / C5.0 builders.
group_stats <- function(ctx, y, g, k) {
  if (ctx$tree_type == "regression")
    list(n = tabulate(g, k), s = as.numeric(tapply(y, factor(g, 1:k), sum, default = 0)), q = as.numeric(tapply(y * y, factor(g, 1:k), sum, default = 0)))
  else list(n = tabulate(g, k), C = matrix(as.numeric(table(factor(g, 1:k), factor(y, seq_len(ctx$K)))), k, ctx$K))
}
# test of independence between k groups and Y. Returns list(stat, log10p, gain) (gain = Gini / SS improvement)
group_test <- function(ctx, st) {
  k <- length(st$n); n <- sum(st$n)
  if (ctx$tree_type == "regression") {
    mu <- sum(st$s) / n; ssb <- sum(ifelse(st$n > 0, st$s^2 / st$n, 0)) - n * mu^2
    ssw <- sum(st$q) - sum(ifelse(st$n > 0, st$s^2 / st$n, 0))
    if (k < 2 || n - k < 1 || ssw <= 1e-12 * max(sum(st$q), 1e-300)) return(list(stat = if (ssb > 0) Inf else 0, log10p = if (ssb > 0) -300 else 0, gain = max(ssb, 0)))
    Fv <- (ssb / (k - 1)) / (ssw / (n - k))
    list(stat = Fv, log10p = stats::pf(Fv, k - 1, n - k, lower.tail = FALSE, log.p = TRUE) / log(10), gain = max(ssb, 0))
  } else {
    C <- st$C[st$n > 0, colSums(st$C) > 0, drop = FALSE]
    gini <- function(M) { m <- rowSums(M); sum(m * (1 - rowSums((M / pmax(m, 1))^2))) }
    gain <- n * (1 - sum((colSums(st$C) / n)^2)) - gini(st$C[st$n > 0, , drop = FALSE])
    if (nrow(C) < 2 || ncol(C) < 2) return(list(stat = 0, log10p = 0, gain = 0))
    E <- outer(rowSums(C), colSums(C)) / n
    x2 <- sum((C - E)^2 / E); df <- (nrow(C) - 1) * (ncol(C) - 1)
    list(stat = x2, log10p = stats::pchisq(x2, df, lower.tail = FALSE, log.p = TRUE) / log(10), gain = max(gain, 0))
  }
}

# Build a multiway split object from a group assignment g (1..k, over non-missing rows of x).
multi_sp <- function(ctx, rows, v, g, k, groups = NULL, cuts = NULL, extra = list()) {
  x <- ctx$X[[v]][rows]; y <- ctx$y[rows]; miss <- is.na(x)
  st <- group_stats(ctx, y[!miss], g, k)
  big <- which.max(st$n)
  cn <- st$n; if (any(miss)) cn[big] <- cn[big] + sum(miss)
  sp <- list(var = v, xtype = ctx$xtypes[[v]], kind = "multi", groups = groups, cuts = cuts, child_n = cn,
             has_missing = any(miss), n_missing = sum(miss), miss_child = big, n_candidates = 1L,
             nL = cn[1], nR = sum(cn[-1]), miss_left = FALSE)
  if (identical(sp$xtype, "Ordinal")) sp$ord_levels <- ctx$levels[[v]]
  tt <- group_test(ctx, st)
  sp$stat <- tt$stat; sp$gini <- tt$gain; sp$log10p <- tt$log10p
  sp$logworth <- min(max(-tt$log10p, 0), LOGWORTH_CAP)
  for (nm in names(extra)) sp[[nm]] <- extra[[nm]]
  sp
}

# Custom multiway split chosen by the user: groups = list of level vectors (nominal) or cuts = sorted cut points (numeric).
specific_multi <- function(ctx, rows, v, groups = NULL, cuts = NULL) {
  x <- ctx$X[[v]][rows]; xt <- ctx$xtypes[[v]]; miss <- is.na(x); xo <- x[!miss]
  if (!is.null(cuts) && identical(xt, "Ordinal")) {
    # cut points typed in level positions (e.g. 2.5) become contiguous groups of level names
    lv <- ctx$levels[[v]]; cuts <- sort(unique(as.numeric(cuts)))
    gl <- findInterval(seq_along(lv), cuts) + 1L
    groups <- Filter(length, lapply(sort(unique(gl)), function(j) lv[gl == j])); cuts <- NULL
  }
  if (!is.null(cuts)) {
    cuts <- sort(unique(as.numeric(cuts))); g <- findInterval(as.numeric(xo), cuts) + 1L; k <- length(cuts) + 1L
    sp <- multi_sp(ctx, rows, v, g, k, cuts = cuts)
  } else {
    g <- rep(NA_integer_, length(xo)); xc <- if (identical(xt, "Ordinal") && !is.character(xo) && !is.factor(xo)) ctx$levels[[v]][as.integer(xo)] else as.character(xo)
    for (j in seq_along(groups)) g[xc %in% groups[[j]]] <- j
    if (anyNA(g)) stop("Every level must be in one of the groups.")
    sp <- multi_sp(ctx, rows, v, g, length(groups), groups = groups)
  }
  if (any(sp$child_n == 0)) stop("A group is empty.")
  if (length(sp$child_n) > MULTIWAY_B) stop("At most 12 branches are allowed.")
  sp$user <- TRUE; sp$crit <- NA_real_; sp$p_adj <- NA_real_
  sp
}

# ---- ctree --------------------------------------------------------------------
ctree_best_split <- function(ctx, rows, v) {
  x <- ctx$X[[v]][rows]; y <- ctx$y[rows]; xt <- ctx$xtypes[[v]]
  ok <- !is.na(x); if (sum(ok) < 2 * ctx$settings$min_size || length(unique(x[ok])) < 2) return(NULL)
  if (!requireNamespace("partykit", quietly = TRUE)) stop("Package partykit is needed for the conditional inference tree.")
  numeric_like <- xt %in% c("Continuous", "Ordinal")
  df <- data.frame(y = if (ctx$tree_type == "classification") factor(y[ok], levels = seq_len(ctx$K)) else y[ok],
                   x = if (numeric_like) as.numeric(x[ok]) else droplevels(factor(as.character(x[ok]))))
  fit <- tryCatch(partykit::ctree(y ~ x, data = df, control = partykit::ctree_control(maxdepth = 1L, alpha = 1, mincriterion = 0, minbucket = as.integer(ctx$settings$min_size))),
                  error = function(e) NULL)
  if (is.null(fit)) return(NULL)
  nd <- partykit::node_party(fit)
  if (partykit::is.terminal(nd)) return(NULL)
  s <- partykit::split_node(nd); p <- as.numeric(partykit::info_node(nd)$p.value)
  if (!is.finite(p)) return(NULL)
  nv <- length(ctx$x_vars)
  sp <- tryCatch({
    if (numeric_like) {
      b <- s$breaks[1]; xs <- sort(unique(as.numeric(x[ok]))); nxt <- xs[xs > b][1]
      cut <- if (is.na(nxt)) b else (b + nxt) / 2
      if (xt == "Ordinal") { lvs <- ctx$levels[[v]]; specific_split(ctx, rows, v, left_levels = lvs[seq_len(floor(cut))]) }
      else specific_split(ctx, rows, v, cut = cut)
    } else {
      lv <- levels(df$x); specific_split(ctx, rows, v, left_levels = lv[s$index == 1L])
    }
  }, error = function(e) NULL)
  if (is.null(sp)) return(NULL)
  sp$user <- NULL
  sp$p_raw <- p; sp$p_adj <- min(1, p * nv)
  sp$crit <- -log10(max(sp$p_adj, 1e-300))
  sp$logworth <- min(max(-log10(max(p, 1e-300)), 0), LOGWORTH_CAP)
  sp
}

# ---- CHAID --------------------------------------------------------------------
chaid_log10_mult <- function(cc, r, ordered) {
  if (r < 2) return(0)
  if (ordered) return(lchoose(cc - 1, r - 1) / log(10))
  if (cc > 20) return((cc * log(r) - lfactorial(r)) / log(10))
  i <- 0:(r - 1); m <- sum((-1)^i * (r - i)^cc / (factorial(i) * factorial(r - i)))
  log10(max(m, 1))
}

# Categories of x on non-missing rows: integer code per row, labels per category, ordered flag, numeric edges (continuous).
chaid_categories <- function(ctx, xo, v) {
  xt <- ctx$xtypes[[v]]
  if (xt == "Continuous") {
    nb <- as.integer(ctx$settings$chaid_bins %||% 10L)
    qs <- unique(stats::quantile(as.numeric(xo), probs = seq(0, 1, length.out = nb + 1)[-c(1, nb + 1)], type = 1, names = FALSE))
    qs <- qs[qs > min(xo)]
    code <- findInterval(as.numeric(xo), qs) + 1L
    return(list(code = code, k = length(qs) + 1L, ordered = TRUE, edges = qs, labels = NULL))
  }
  if (xt == "Ordinal") { lv <- ctx$levels[[v]]; return(list(code = as.integer(xo), k = length(lv), ordered = TRUE, edges = NULL, labels = lv)) }
  lv <- sort(unique(as.character(xo)))
  list(code = match(as.character(xo), lv), k = length(lv), ordered = FALSE, edges = NULL, labels = lv)
}

chaid_best_split <- function(ctx, rows, v) {
  x <- ctx$X[[v]][rows]; y <- ctx$y[rows]; s <- ctx$settings
  miss <- is.na(x); xo <- x[!miss]; yo <- y[!miss]
  if (length(unique(xo)) < 2L) return(NULL)
  ct <- chaid_categories(ctx, xo, v)
  present <- sort(unique(ct$code)); k0 <- length(present)
  if (k0 < 2L) return(NULL)
  code <- match(ct$code, present)
  st0 <- group_stats(ctx, yo, code, k0)
  grp <- as.list(seq_len(k0))                       # each group = vector of original categories (compact index)
  agg <- function(idx) { out <- list(n = sum(st0$n[idx])); if (!is.null(st0$s)) { out$s <- sum(st0$s[idx]); out$q <- sum(st0$q[idx]) } else out$C <- colSums(st0$C[idx, , drop = FALSE]); out }
  stk <- function(gs) { L <- lapply(gs, agg); out <- list(n = vapply(L, function(a) a$n, 0)); if (!is.null(L[[1]]$s)) { out$s <- vapply(L, function(a) a$s, 0); out$q <- vapply(L, function(a) a$q, 0) } else out$C <- do.call(rbind, lapply(L, function(a) a$C)); out }
  pair_lp <- function(gs, i, j) { st <- stk(gs[c(i, j)]); group_test(ctx, st)$log10p }
  pairs_of <- function(m) if (ct$ordered) cbind(seq_len(m - 1), seq_len(m - 1) + 1L) else t(utils::combn(m, 2))
  merge_two <- function(gs, i, j) { gs[[i]] <- c(gs[[i]], gs[[j]]); gs[[j]] <- NULL; gs }
  a_merge <- log10(s$chaid_alpha_merge %||% 0.05)
  while (length(grp) > 2L) {
    pr <- pairs_of(length(grp)); lp <- vapply(seq_len(nrow(pr)), function(r) pair_lp(grp, pr[r, 1], pr[r, 2]), 0)
    w <- which.max(lp)
    if (lp[w] <= a_merge && length(grp) <= MULTIWAY_B) break      # every remaining pair is significant
    grp <- merge_two(grp, pr[w, 1], pr[w, 2])
  }
  # groups under the minimum size are merged into their most similar neighbour
  repeat {
    ns <- vapply(grp, function(g) sum(st0$n[g]), 0)
    if (length(grp) <= 2L || min(ns) >= s$min_size) break
    i <- which.min(ns); cand <- if (ct$ordered) setdiff(c(i - 1L, i + 1L), c(0L, length(grp) + 1L)) else setdiff(seq_along(grp), i)
    lp <- vapply(cand, function(j) pair_lp(grp, i, j), 0); j <- cand[which.max(lp)]
    grp <- merge_two(grp, min(i, j), max(i, j))
  }
  r <- length(grp); ns <- vapply(grp, function(g) sum(st0$n[g]), 0)
  if (r < 2L || min(ns) < s$min_size) return(NULL)
  gi <- integer(k0); for (j in seq_len(r)) gi[grp[[j]]] <- j
  g <- gi[code]
  tt <- group_test(ctx, group_stats(ctx, yo, g, r))
  lm <- chaid_log10_mult(k0, r, ct$ordered)
  lpadj <- min(0, tt$log10p + lm)
  ex <- list(p_adj = 10^lpadj, log10p_adj = lpadj, crit = -lpadj, n_categories = k0, n_merged = k0 - r, ordered = ct$ordered)
  if (ct$ordered && !is.null(ct$edges)) {
    # contiguous bins: cut points between groups (a data value, rule is x < cut)
    cuts <- vapply(seq_len(r - 1), function(j) ct$edges[max(grp[[j]])], 0)
    sp <- multi_sp(ctx, rows, v, g, r, cuts = cuts, extra = ex)
  } else {
    lab <- if (!is.null(ct$labels)) ct$labels[present] else as.character(present)
    sp <- multi_sp(ctx, rows, v, g, r, groups = lapply(grp, function(ix) lab[ix]), extra = ex)
  }
  sp$log10m <- lm; sp$n_candidates <- 1
  sp$logworth <- min(max(-lpadj, 0), LOGWORTH_CAP)
  sp
}

# ---- C5.0 ---------------------------------------------------------------------
c50_entropy <- function(counts) { n <- sum(counts); if (n == 0) return(0); p <- counts[counts > 0] / n; -sum(p * log2(p)) }
c50_best_split <- function(ctx, rows, v) {
  if (ctx$tree_type != "classification") return(NULL)       # C5.0 is a classification method
  x <- ctx$X[[v]][rows]; y <- ctx$y[rows]; xt <- ctx$xtypes[[v]]; ms <- ctx$settings$min_size
  miss <- is.na(x); xo <- x[!miss]; yo <- y[!miss]; n <- length(yo)
  if (length(unique(xo)) < 2L) return(NULL)
  H0 <- c50_entropy(tabulate(yo, ctx$K))
  if (xt == "Continuous") {
    o <- order(xo); xs <- as.numeric(xo[o]); ys <- yo[o]; m <- n
    pos <- which(xs[-m] != xs[-1L]); pos <- pos[pos >= ms & (m - pos) >= ms]
    if (!length(pos)) return(NULL)
    oh <- matrix(0, m, ctx$K); oh[cbind(seq_len(m), ys)] <- 1; cs <- apply(oh, 2, cumsum)
    tot <- cs[m, ]
    gains <- vapply(pos, function(p) H0 - (p / m) * c50_entropy(cs[p, ]) - ((m - p) / m) * c50_entropy(tot - cs[p, ]), 0)
    j <- which.max(gains); cut <- (xs[pos[j]] + xs[pos[j] + 1L]) / 2
    sp <- specific_split(ctx, rows, v, cut = cut); sp$user <- NULL
    si <- c50_entropy(c(pos[j], m - pos[j])); gain <- gains[j]
  } else {
    if (identical(xt, "Ordinal")) {     # stored codes -> level names, kept in level order
      lva <- ctx$levels[[v]]; xl <- lva[as.integer(xo)]; lv <- lva[lva %in% xl]; code <- match(xl, lv)
    } else { lv <- sort(unique(as.character(xo))); code <- match(as.character(xo), lv) }
    cnt <- tabulate(code, length(lv)); small <- which(cnt < ms)
    g0 <- seq_along(lv); if (length(small) > 1L) g0[small] <- min(small)                    # pool small levels together
    if (length(small) >= 1L && sum(cnt[small]) < ms) g0[small] <- which.max(cnt)        # still small: into the largest level
    gl <- as.integer(factor(g0)); r <- max(gl)
    while (r > MULTIWAY_B) { cs <- tabulate(gl, r); i <- order(cs)[1:2]; gl[gl == i[2]] <- i[1]; gl <- as.integer(factor(gl)); r <- max(gl) }
    if (r < 2L) return(NULL)
    g <- gl[code]
    if (r == 2L && !identical(xt, "Binary") && FALSE) NULL
    st <- group_stats(ctx, yo, g, r)
    gain <- H0 - sum(st$n / n * apply(st$C, 1, c50_entropy)); si <- c50_entropy(st$n)
    groups <- lapply(seq_len(r), function(j) lv[gl == j])
    sp <- multi_sp(ctx, rows, v, g, r, groups = groups)
  }
  if (si <= 0) return(NULL)
  sp$gain <- gain; sp$split_info <- si; sp$gain_ratio <- gain / si
  sp$crit <- sp$gain_ratio; sp$p_adj <- NA_real_
  lpv <- if (is.null(sp$log10p)) 0 else sp$log10p
  sp$logworth <- min(max(-lpv, 0), LOGWORTH_CAP)
  if (!is.finite(sp$logworth)) sp$logworth <- 0
  sp
}

# ---- display helpers ----------------------------------------------------------
crit_col_name <- function(ctx) {
  a <- ctx$settings$algorithm %||% "partition"
  switch(a, partition = "LogWorth", cart = if (ctx$tree_type == "regression") "SS improvement" else "Gini improvement",
         ctree = "Adjusted p", chaid = "Adjusted chi-square p", c50 = "Gain ratio", "LogWorth")
}
crit_gloss_key <- function(ctx) {
  a <- ctx$settings$algorithm %||% "partition"
  switch(a, partition = "logworth", cart = "crit_gini", ctree = "crit_ctree", chaid = "crit_chaid", c50 = "crit_gainratio", "logworth")
}
crit_display <- function(ctx, sp) {
  a <- ctx$settings$algorithm %||% "partition"
  v <- switch(a, partition = sp$logworth, cart = sp$gini, ctree = sp$p_adj, chaid = sp$p_adj, c50 = sp$gain_ratio, sp$logworth)
  if (is.null(v) || length(v) != 1L) NA_real_ else as.numeric(v)
}
crit_is_p <- function(ctx) (ctx$settings$algorithm %||% "partition") %in% c("ctree", "chaid")
fmt_crit <- function(ctx, x) {
  if (is.na(x)) return("n/a")
  if (crit_is_p(ctx)) { if (x < 1e-4) formatC(x, format = "e", digits = 1) else formatC(x, format = "g", digits = 2) }
  else if ((ctx$settings$algorithm %||% "partition") == "cart") fmt_num(x) else sprintf("%.2f", x)
}
# One-line text of a candidate's best split: left rule for binary splits, all branches for multiway.
split_rules_text <- function(sp) if (identical(sp$kind, "multi")) paste0(split_k(sp), " branches: ", paste(all_child_rules(sp), collapse = " | ")) else split_rules(sp)$left

# rpart-style cost-complexity pruning after growth: repeatedly remove the weakest link
# g(t) = (R(t) - R(subtree)) / (leaves - 1) while g < cp * R(root). Risk is misclassifications (categorical Y) or squared error (numeric Y).
# Manual (user) splits and locked nodes are never pruned.
cart_cp_prune <- function(tree, ctx, cp = ctx$settings$cp %||% 0.01) {
  risk_of <- function(id) { rr <- tree$nodes[[id]]$rows; y <- ctx$y[rr]
    if (!length(y)) 0 else if (ctx$tree_type == "regression") sum((y - mean(y))^2) else length(y) - max(tabulate(y, ctx$K)) }
  alpha <- cp * risk_of("1")
  repeat {
    ints <- internal_ids(tree); if (!length(ints)) break
    g <- vapply(ints, function(i) {
      sub <- c(i, descendants(tree, i)); lv <- sub[vapply(sub, function(j) is.null(tree$nodes[[j]]$split), logical(1))]
      prot <- any(vapply(sub, function(j) isTRUE(tree$nodes[[j]]$locked) || isTRUE(tree$nodes[[j]]$split$user), logical(1)))
      if (prot) Inf else (risk_of(i) - sum(vapply(lv, risk_of, 0))) / max(length(lv) - 1, 1)
    }, 0)
    if (!is.finite(min(g)) || min(g) >= alpha) break
    tree <- prune_below(tree, ints[which.min(g)])
  }
  tree
}
