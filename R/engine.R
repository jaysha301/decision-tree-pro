# Decision Tree Pro: JMP-like partition engine for any Y.
#
# Split statistics (documented formula, "JMP-like", not identical to JMP):
#   Regression:      SS = SS(parent) - SS(left) - SS(right)
#                    p  = upper tail of F(1, n - 2) at F = SS / ((SS(parent) - SS) / (n - 2))
#   Classification:  G^2 = 2 * sum obs * log(obs / expected) over the 2 x K child-by-class table
#                    p  = upper tail of chi-square(K - 1) at G^2
#   LogWorth = -log10(min(1, m * p)), m = number of candidate cuts (or level groupings)
#              evaluated for that X at that node (a Bonferroni-style adjustment).
# Each X's best split maximizes G^2 / SS (or the Gini gain when Gini is selected);
# the node splits on the X with the largest LogWorth (default) or the largest
# criterion value. Continuous X: one cut, left is "< cut". Ordinal X: contiguous
# cuts only. Nominal X: exact over all 2^(L-1) - 1 groupings for L <= 12, otherwise
# levels are ordered by Y mean / event rate (first class share for 3+ classes).
# Missing X (JMP Informative Missing): missing rows go to whichever child gives the
# larger statistic, and the rule says "(or missing)".

LOGWORTH_CAP <- 999

xlogx <- function(v) { out <- v * log(v); out[!is.finite(out)] <- 0; out }

# ---- context -------------------------------------------------------------
make_ctx <- function(prep, settings = list()) {
  d <- prep$data
  yv <- d[[prep$y]]
  tt <- prep$tree_type
  ctx <- list(tree_type = tt, y_name = prep$y, y_type = prep$y_type,
              x_vars = prep$x_vars, xtypes = prep$types[prep$x_vars],
              levels = prep$levels)
  if (tt == "classification") {
    ctx$ylev <- levels(yv)
    ctx$y <- as.integer(yv)
    ctx$K <- length(ctx$ylev)
  } else {
    ctx$y <- as.numeric(yv)
  }
  X <- list()
  for (v in prep$x_vars) {
    x <- d[[v]]
    X[[v]] <- if (ctx$xtypes[[v]] == "Ordinal") as.integer(x) else x
  }
  ctx$X <- X
  def <- list(criterion = "logworth", min_size = 5L, max_depth = 6L, min_logworth = 2,
              max_splits = 60L, missing_own_group = FALSE, small_n = 30L)
  def$algorithm <- "partition"
  for (nm in names(settings)) def[[nm]] <- settings[[nm]]
  if (is.null(ALGOS[[def$algorithm]])) stop("Unknown algorithm.")
  for (nm in names(algo_default_settings(def$algorithm))) if (is.null(settings[[nm]])) def[[nm]] <- algo_default_settings(def$algorithm)[[nm]]
  ctx$settings <- def
  ctx$B <- if (isTRUE(ALGOS[[def$algorithm]]$multiway)) MULTIWAY_B else 2L
  ctx
}

# ---- vectorised scoring of many candidate splits ------------------------
# L: list(n=, s=, q=) for regression or list(n=, C= matrix) for classification
score_candidates <- function(ctx, L, tot) {
  nL <- L$n; n <- tot$n; nR <- n - nL
  if (ctx$tree_type == "regression") {
    ssf <- function(cnt, s, q) ifelse(cnt > 0, q - s * s / cnt, 0)
    ssP <- tot$q - tot$s^2 / n
    ssL <- ssf(nL, L$s, L$q); ssR <- ssf(nR, tot$s - L$s, tot$q - L$q)
    stat <- pmax(ssP - ssL - ssR, 0)
    resid <- pmax(ssP - stat, 0)
    Fv <- ifelse(resid > 1e-12 * max(ssP, 1e-300), stat / (resid / max(n - 2, 1)), Inf)
    lp <- stats::pf(Fv, 1, max(n - 2, 1), lower.tail = FALSE, log.p = TRUE) / log(10)
    list(stat = stat, gini = stat, log10p = lp)
  } else {
    CL <- L$C; CR <- matrix(tot$C, nrow(CL), ncol(CL), byrow = TRUE) - CL
    g2 <- 2 * (rowSums(xlogx(CL)) - xlogx(nL) + rowSums(xlogx(CR)) - xlogx(nR) -
                 (sum(xlogx(tot$C)) - xlogx(n)))
    g2 <- pmax(g2, 0)
    gini <- function(C, m) ifelse(m > 0, 1 - rowSums((C / pmax(m, 1))^2), 0)
    giniP <- 1 - sum((tot$C / n)^2)
    gg <- n * (giniP - (nL / n) * gini(CL, nL) - (nR / n) * gini(CR, nR))
    lp <- stats::pchisq(g2, df = ctx$K - 1, lower.tail = FALSE, log.p = TRUE) / log(10)
    list(stat = g2, gini = gg, log10p = lp)
  }
}

suff_stats <- function(ctx, y) {
  if (ctx$tree_type == "regression") list(n = length(y), s = sum(y), q = sum(y * y))
  else list(n = length(y), C = tabulate(y, ctx$K))
}

add_stats <- function(a, b, sign = 1) {
  out <- a
  out$n <- a$n + sign * b$n
  if (!is.null(a$s)) { out$s <- a$s + sign * b$s; out$q <- a$q + sign * b$q }
  if (!is.null(a$C)) out$C <- if (is.matrix(a$C)) a$C + sign * matrix(b$C, nrow(a$C), ncol(a$C), byrow = TRUE) else a$C + sign * b$C
  out
}

# Given left stats for candidates (non-missing rows only) and the missing stats,
# score with missing sent left and right, keep the better per candidate.
score_with_missing <- function(ctx, Lnm, tot, M) {
  min_size <- ctx$settings$min_size
  use_gini <- ctx$settings$criterion == "gini"
  sA <- score_candidates(ctx, Lnm, tot)            # missing go right
  nLa <- Lnm$n
  res <- list(stat = sA$stat, gini = sA$gini, log10p = sA$log10p, nL = nLa, miss_left = rep(FALSE, length(nLa)))
  if (M$n > 0) {
    Lb <- add_stats(Lnm, M, 1)
    sB <- score_candidates(ctx, Lb, tot)
    keyA <- if (use_gini) sA$gini else sA$stat
    keyB <- if (use_gini) sB$gini else sB$stat
    okA <- nLa >= min_size & (tot$n - nLa) >= min_size
    okB <- Lb$n >= min_size & (tot$n - Lb$n) >= min_size
    b <- (okB & !okA) | (okB == okA & keyB > keyA)
    res$stat[b] <- sB$stat[b]; res$gini[b] <- sB$gini[b]; res$log10p[b] <- sB$log10p[b]
    res$nL[b] <- Lb$n[b]; res$miss_left <- b
  }
  res$ok <- res$nL >= min_size & (tot$n - res$nL) >= min_size
  res
}

# Best split for one X on node rows. Returns NULL or a split object.
partition_best_split_var <- function(ctx, rows, v) {
  x <- ctx$X[[v]][rows]; y <- ctx$y[rows]
  xt <- ctx$xtypes[[v]]
  miss <- is.na(x)
  tot <- suff_stats(ctx, y)
  M <- suff_stats(ctx, y[miss])
  xo <- x[!miss]; yo <- y[!miss]
  if (length(unique(xo)) < 2L) return(NULL)
  numeric_like <- xt %in% c("Continuous", "Ordinal")
  if (numeric_like) {
    o <- order(xo); xs <- as.numeric(xo[o]); ys <- yo[o]; m <- length(xs)
    pos <- which(xs[-m] != xs[-1L])
    if (ctx$tree_type == "regression") {
      L <- list(n = pos, s = cumsum(ys)[pos], q = cumsum(ys * ys)[pos])
    } else {
      oh <- matrix(0, m, ctx$K); oh[cbind(seq_len(m), ys)] <- 1
      L <- list(n = pos, C = apply(oh, 2, cumsum)[pos, , drop = FALSE])
      if (!is.matrix(L$C)) L$C <- matrix(L$C, nrow = length(pos))
    }
    cuts <- (xs[pos] + xs[pos + 1L]) / 2
  } else {
    xf <- droplevels(factor(xo))
    lv <- levels(xf); Lk <- length(lv)
    li <- as.integer(xf)
    if (ctx$tree_type == "regression") {
      ls <- list(n = tabulate(li, Lk), s = as.numeric(tapply(yo, li, sum)), q = as.numeric(tapply(yo * yo, li, sum)))
    } else {
      ls <- list(n = tabulate(li, Lk), C = as.matrix(table(factor(li, levels = seq_len(Lk)), factor(yo, levels = seq_len(ctx$K)))))
      ls$C <- matrix(as.numeric(ls$C), Lk, ctx$K)
    }
    if (Lk <= 12L) {
      nm <- 2^(Lk - 1L) - 1
      masks <- matrix(0, nm, Lk)
      for (j in seq_len(Lk - 1L)) masks[, j] <- (seq_len(nm) %/% 2^(j - 1L)) %% 2
    } else {
      key <- if (ctx$tree_type == "regression") ls$s / ls$n else ls$C[, 1] / pmax(ls$n, 1)
      if (ctx$tree_type == "classification" && ctx$K == 2L) key <- ls$C[, 2] / pmax(ls$n, 1)
      ordl <- order(key)
      masks <- matrix(0, Lk - 1L, Lk)
      for (j in seq_len(Lk - 1L)) masks[j, ordl[seq_len(j)]] <- 1
    }
    L <- list(n = as.numeric(masks %*% ls$n))
    if (ctx$tree_type == "regression") { L$s <- as.numeric(masks %*% ls$s); L$q <- as.numeric(masks %*% ls$q) }
    else L$C <- masks %*% ls$C
  }
  if (!length(L$n)) return(NULL)
  sc <- score_with_missing(ctx, L, tot, M)
  if (!any(sc$ok)) return(NULL)
  mcount <- sum(sc$ok)
  # Nominal X with more than 12 levels: only L-1 cuts of the outcome-ordered levels are
  # scored, but ordering by the outcome is itself a search over all groupings, so the
  # adjustment uses m = 2^(L-1) - 1 as on the exact path (computed in log10).
  log10m <- if (!numeric_like && Lk > 12L) (Lk - 1) * log10(2) + log10(1 - 2^(-(Lk - 1))) else log10(mcount)
  key <- if (ctx$settings$criterion == "gini") sc$gini else sc$stat
  key[!sc$ok] <- -Inf
  j <- which.max(key)
  lw <- -(sc$log10p[j] + log10m)
  lw <- if (is.finite(lw)) min(max(lw, 0), LOGWORTH_CAP) else LOGWORTH_CAP
  sp <- list(var = v, xtype = xt, logworth = lw, stat = sc$stat[j], gini = sc$gini[j],
             miss_left = sc$miss_left[j], has_missing = M$n > 0, n_missing = M$n, n_candidates = mcount, log10m = log10m,
             nL = sc$nL[j], nR = tot$n - sc$nL[j])
  if (numeric_like) {
    sp$kind <- "cut"; sp$cut <- cuts[j]
    if (xt == "Ordinal") {
      lvs <- ctx$levels[[v]]
      sp$left_levels <- lvs[seq_len(floor(cuts[j]))]
      sp$right_levels <- lvs[-seq_len(floor(cuts[j]))]
    }
  } else {
    sp$kind <- "set"
    sp$left_levels <- lv[masks[j, ] == 1]
    sp$right_levels <- lv[masks[j, ] == 0]
  }
  sp
}

split_rank_key <- function(ctx, sp) {
  if (!is.null(ctx$settings$algorithm) && ctx$settings$algorithm != "partition" && !is.null(sp$crit) && is.finite(sp$crit)) return(sp$crit)
  switch(ctx$settings$criterion, logworth = sp$logworth, gini = sp$gini, sp$stat)
}

# Candidate table for a node: every X's best split.
node_candidates <- function(ctx, rows) {
  sps <- lapply(ctx$x_vars, function(v) best_split_var(ctx, rows, v))
  names(sps) <- ctx$x_vars
  sps
}

candidates_table <- function(ctx, rows) {
  sps <- node_candidates(ctx, rows)
  out <- lapply(ctx$x_vars, function(v) {
    sp <- sps[[v]]
    if (is.null(sp)) return(data.frame(Variable = v, Type = ctx$xtypes[[v]], Split = "(no eligible split)",
      LogWorth = NA_real_, Stat = NA_real_, n_left = NA_integer_, n_right = NA_integer_, key = -Inf, stringsAsFactors = FALSE))
    r <- split_rules_text(sp)
    data.frame(Variable = v, Type = ctx$xtypes[[v]], Split = r, LogWorth = signif(crit_display(ctx, sp), 4),
               Stat = signif(sp$stat, 6), n_left = sp$nL, n_right = sp$nR, key = split_rank_key(ctx, sp), stringsAsFactors = FALSE)
  })
  tab <- do.call(rbind, out)
  names(tab)[names(tab) == "Stat"] <- if (ctx$tree_type == "regression") "SS" else "G^2"
  tab <- tab[order(-ifelse(is.na(tab$key) | !is.finite(tab$key), -Inf, tab$key)), , drop = FALSE]
  tab$key <- NULL
  attr(tab, "crit_name") <- crit_col_name(ctx)
  tab
}

# Evaluate a user-specified split (Split Specific). left_levels for nominal/ordinal or cut for continuous.
specific_split <- function(ctx, rows, v, cut = NULL, left_levels = NULL) {
  x <- ctx$X[[v]][rows]; y <- ctx$y[rows]; xt <- ctx$xtypes[[v]]
  miss <- is.na(x)
  if (xt == "Continuous") { if (is.null(cut) || !is.finite(cut)) stop("Enter a numeric cut point."); goL <- x < cut }
  else if (xt == "Ordinal") {
    lvs <- ctx$levels[[v]]
    k <- if (!is.null(left_levels)) max(match(left_levels, lvs)) else floor(cut)
    cut <- k + 0.5; goL <- x < cut
    left_levels <- lvs[seq_len(k)]
  } else {
    if (!length(left_levels)) stop("Choose at least one level for the left branch.")
    goL <- as.character(x) %in% left_levels
  }
  goL[miss] <- FALSE
  tot <- suff_stats(ctx, y); M <- suff_stats(ctx, y[miss])
  Lnm <- suff_stats(ctx, y[!miss & goL])
  if (!is.null(Lnm$C)) Lnm$C <- matrix(Lnm$C, nrow = 1)
  sc <- score_with_missing(ctx, Lnm, tot, M)
  if (sc$nL[1] == 0 || sc$nL[1] == tot$n) stop("That split leaves one side empty.")
  lw <- -(sc$log10p[1]); lw <- if (is.finite(lw)) min(max(lw, 0), LOGWORTH_CAP) else LOGWORTH_CAP
  # The same split as if it had been found by searching every eligible cut of v at this node
  # (the adjustment the menu and the automatic search use): LogWorth - log10(m).
  bs <- partition_best_split_var(ctx, rows, v)
  log10m_search <- if (is.null(bs)) NA_real_ else bs$log10m
  lw_adj <- if (is.na(log10m_search)) NA_real_ else { la <- -(sc$log10p[1] + log10m_search); if (is.finite(la)) min(max(la, 0), LOGWORTH_CAP) else LOGWORTH_CAP }
  sp <- list(var = v, xtype = xt, logworth = lw, logworth_adj = lw_adj, log10m_search = log10m_search,
             n_search = if (is.null(bs)) NA_real_ else bs$n_candidates, stat = sc$stat[1], gini = sc$gini[1],
             miss_left = sc$miss_left[1], has_missing = M$n > 0, n_missing = M$n, n_candidates = 1L,
             nL = sc$nL[1], nR = tot$n - sc$nL[1], user = TRUE)
  if (xt %in% c("Continuous", "Ordinal")) { sp$kind <- "cut"; sp$cut <- cut } else sp$kind <- "set"
  if (xt != "Continuous") {
    all_l <- if (xt == "Ordinal") ctx$levels[[v]] else unique(as.character(x[!miss]))
    sp$left_levels <- left_levels; sp$right_levels <- setdiff(all_l, left_levels)
  }
  sp
}

# A user split whose smaller child is under the Minimum size split setting (the automatic search never makes one).
min_size_issue <- function(ctx, sp) {
  ms <- ctx$settings$min_size
  small <- if (!is.null(sp$child_n) && length(sp$child_n) > 2L) stats::setNames(sp$child_n, paste("Branch", seq_along(sp$child_n))) else c(Left = sp$nL, Right = sp$nR)
  bad <- small[small < ms]
  if (!length(bad)) return(NULL)
  sprintf("%s child n = %s is below the Minimum size split (%s).", paste(names(bad), collapse = " and "), paste(fmt_n(bad), collapse = " and "), fmt_n(ms))
}

# ---- rules -----------------------------------------------------------------
fmt_num <- function(z) {
  if (length(z) != 1 || is.na(z)) return("")
  if (abs(z - round(z)) < 1e-8) format(round(z), big.mark = ",", trim = TRUE, scientific = FALSE)
  else format(signif(z, 4), big.mark = ",", trim = TRUE, scientific = FALSE)
}

split_rules <- function(sp) {
  ml <- if (isTRUE(sp$has_missing)) paste0(" (or missing", if (!is.null(sp$n_missing)) paste0(", n = ", format(sp$n_missing, big.mark = ",")), ")") else ""
  if (sp$kind == "cut" && sp$xtype == "Continuous") {
    l <- paste0(sp$var, " < ", fmt_num(sp$cut)); r <- paste0(sp$var, " >= ", fmt_num(sp$cut))
  } else {
    l <- paste0(sp$var, " in {", paste(sp$left_levels, collapse = ", "), "}")
    r <- paste0(sp$var, " in {", paste(sp$right_levels, collapse = ", "), "}")
  }
  if (isTRUE(sp$miss_left)) l <- paste0(l, ml) else r <- paste0(r, ml)
  list(left = l, right = r)
}

# Which rows of x go left (with flags for missing / unseen levels).
goes_left <- function(sp, x) {
  miss <- is.na(x)
  unseen <- rep(FALSE, length(x))
  if (sp$kind == "cut") {
    xv <- if (is.factor(x)) as.integer(x) else as.numeric(x)
    gl <- xv < sp$cut
  } else {
    xc <- as.character(x)
    gl <- xc %in% sp$left_levels
    unseen <- !miss & !(xc %in% c(sp$left_levels, sp$right_levels))
    gl[unseen] <- sp$nL >= sp$nR
  }
  gl[miss] <- isTRUE(sp$miss_left)
  list(left = gl, unseen = unseen, missing = miss)
}

# ---- tree ------------------------------------------------------------------
node_summary <- function(ctx, rows) {
  y <- ctx$y[rows]
  if (ctx$tree_type == "regression") list(n = length(y), mean = if (length(y)) mean(y) else NA, sd = if (length(y) > 1) stats::sd(y) else NA)
  else list(n = length(y), counts = tabulate(y, ctx$K))
}

new_tree <- function(ctx, train_rows) {
  root <- list(id = 1, parent = NA, depth = 0L, rows = train_rows, split = NULL, locked = FALSE)
  root$summary <- node_summary(ctx, train_rows)
  y0 <- ctx$y[train_rows]
  prior <- if (ctx$tree_type == "classification") tabulate(y0, ctx$K) / length(y0) else mean(y0)
  list(nodes = list(`1` = root), order = 0L, prior = prior, tree_type = ctx$tree_type, B = ctx$B %||% 2L, algorithm = ctx$settings$algorithm %||% "partition")
}

leaf_ids <- function(tree) {
  ids <- names(tree$nodes)
  ids[vapply(tree$nodes, function(nd) is.null(nd$split), logical(1))]
}

internal_ids <- function(tree) setdiff(names(tree$nodes), leaf_ids(tree))
n_splits <- function(tree) length(internal_ids(tree))

apply_split <- function(tree, ctx, id, sp) {
  id <- as.character(id)
  nd <- tree$nodes[[id]]
  if (is.null(nd)) stop("Unknown node.")
  if (!is.null(nd$split)) tree <- prune_below(tree, id)
  nd <- tree$nodes[[id]]
  ci <- child_index(sp, ctx$X[[sp$var]][nd$rows])$child
  tree$order <- tree$order + 1L
  sp$order <- tree$order
  nd$split <- sp
  tree$nodes[[id]] <- nd
  num <- as.numeric(id); B <- tree_B(tree)
  k <- split_k(sp)
  if (k > B) stop("This split has more branches than the tree allows.")
  for (j in seq_len(k)) {
    cid <- B * num + (j - 1)
    r <- nd$rows[ci == j]
    ch <- list(id = cid, parent = num, depth = nd$depth + 1L, rows = r, split = NULL, locked = FALSE)
    ch$summary <- node_summary(ctx, r)
    tree$nodes[[format(cid, scientific = FALSE, trim = TRUE)]] <- ch
  }
  tree
}

descendants <- function(tree, id) {
  num <- as.numeric(id); out <- character(0); frontier <- num
  while (length(frontier)) {
    B <- tree_B(tree)
    kids <- as.vector(outer(0:(B - 1), B * frontier, function(j, f) f + j))
    kc <- format(kids, scientific = FALSE, trim = TRUE)
    kc <- kc[kc %in% names(tree$nodes)]
    out <- c(out, kc); frontier <- as.numeric(kc)
  }
  out
}

prune_below <- function(tree, id) {
  id <- as.character(id)
  d <- descendants(tree, id)
  tree$nodes[d] <- NULL
  tree$nodes[[id]]$split <- NULL
  tree
}

# Locked nodes that a prune at id would remove or unsplit (id itself if locked and split, or any locked descendant).
locks_affected <- function(tree, id) {
  id <- as.character(id); ids <- c(if (!is.null(tree$nodes[[id]]$split)) id, descendants(tree, id))
  ids[vapply(ids, function(i) isTRUE(tree$nodes[[i]]$locked), logical(1))]
}
prune_last_target <- function(tree) {
  ints <- internal_ids(tree); if (!length(ints)) return(NULL)
  lv <- leaf_ids(tree)
  ok <- ints[vapply(ints, function(i) all(kid_ids(tree, i) %in% lv), logical(1))]
  ord <- vapply(ok, function(i) tree$nodes[[i]]$split$order, numeric(1))
  ok[which.max(ord)]
}

# Prune: remove the most recent split whose children are both leaves.
prune_last <- function(tree) {
  ints <- internal_ids(tree)
  if (!length(ints)) return(tree)
  lv <- leaf_ids(tree)
  ok <- ints[vapply(ints, function(i) all(kid_ids(tree, i) %in% lv), logical(1))]
  ord <- vapply(ok, function(i) tree$nodes[[i]]$split$order, numeric(1))
  prune_below(tree, ok[which.max(ord)])
}

prune_to_order <- function(tree, max_order) {
  repeat {
    ints <- internal_ids(tree)
    big <- ints[vapply(ints, function(i) tree$nodes[[i]]$split$order > max_order, logical(1))]
    if (!length(big)) break
    dep <- vapply(big, function(i) tree$nodes[[i]]$depth, numeric(1))
    tree <- prune_below(tree, big[which.min(dep)])
  }
  tree
}

# Best eligible split for a leaf (cached on the node).
# A node is frozen when it or any ancestor is locked: Go, Split and auto-split never grow it.
node_frozen <- function(tree, id) {
  a <- as.numeric(id)
  while (a >= 1) { nd <- tree$nodes[[format(a, scientific = FALSE, trim = TRUE)]]; if (!is.null(nd) && isTRUE(nd$locked)) return(TRUE); a <- floor(a / tree_B(tree)) }
  FALSE
}
leaf_best <- function(tree, ctx, id) {
  nd <- tree$nodes[[id]]
  if (node_frozen(tree, id) || nd$depth >= ctx$settings$max_depth || length(nd$rows) < 2 * ctx$settings$min_size) return(NULL)
  sps <- node_candidates(ctx, nd$rows)
  sps <- Filter(Negate(is.null), sps)
  if (!length(sps)) return(NULL)
  keys <- vapply(sps, function(s) split_rank_key(ctx, s), numeric(1))
  sp <- sps[[which.max(keys)]]
  if (algo_stop(ctx, tree, sp)) return(NULL)
  sp
}

# Split: the best split at the best leaf. Returns the tree unchanged if none.
split_best_leaf <- function(tree, ctx, cache = NULL) {
  best <- NULL; best_id <- NULL; best_key <- -Inf
  for (id in leaf_ids(tree)) {
    sp <- if (!is.null(cache) && exists(id, envir = cache, inherits = FALSE)) get(id, envir = cache) else {
      s <- leaf_best(tree, ctx, id); if (!is.null(cache)) assign(id, s, envir = cache); s }
    if (is.null(sp)) next
    k <- split_rank_key(ctx, sp)
    if (k > best_key) { best_key <- k; best <- sp; best_id <- id }
  }
  if (is.null(best)) return(structure(tree, split_made = FALSE))
  t2 <- apply_split(tree, ctx, best_id, best)
  attr(t2, "split_made") <- TRUE
  t2
}

grow_tree <- function(tree, ctx, max_splits = ctx$settings$max_splits) {
  cache <- new.env()
  start <- n_splits(tree)
  while (n_splits(tree) - start < max_splits) {
    t2 <- split_best_leaf(tree, ctx, cache)
    if (!isTRUE(attr(t2, "split_made"))) break
    tree <- t2
  }
  attr(tree, "split_made") <- NULL
  if (identical(ctx$settings$algorithm, "cart")) tree <- cart_cp_prune(tree, ctx)
  tree
}

# Route any data (list/data.frame of X columns, same coding as ctx$X) to leaves.
route <- function(tree, Xnew) {
  n <- length(Xnew[[1]])
  at <- rep(1, n)
  unseen <- rep(FALSE, n); missing_used <- rep(FALSE, n)
  ids <- names(tree$nodes)
  ids <- ids[order(as.numeric(ids))]
  for (id in ids) {
    sp <- tree$nodes[[id]]$split
    if (is.null(sp)) next
    num <- as.numeric(id)
    idx <- which(at == num)
    if (!length(idx)) next
    g <- child_index(sp, Xnew[[sp$var]][idx])
    at[idx] <- tree_B(tree) * num + (g$child - 1)
    unseen[idx] <- unseen[idx] | g$unseen
    missing_used[idx] <- missing_used[idx] | g$missing
  }
  list(leaf = format(at, scientific = FALSE, trim = TRUE), unseen = unseen, missing = missing_used)
}

# Leaf predictions. Classification probabilities follow JMP's Prob convention:
# Prob[k] = (n_k + prior_k) / (n + 1), prior from the Training root. They sum to 1.
leaf_prob <- function(tree, id) {
  s <- tree$nodes[[id]]$summary
  (s$counts + tree$prior) / (s$n + 1)
}

predict_tree <- function(tree, ctx, rows = NULL, Xnew = NULL) {
  if (is.null(Xnew)) Xnew <- lapply(ctx$X, function(x) x[rows])
  r <- route(tree, Xnew)
  lv <- unique(r$leaf)
  if (ctx$tree_type == "regression") {
    m <- vapply(lv, function(i) tree$nodes[[i]]$summary$mean, numeric(1))
    list(leaf = r$leaf, pred = unname(m[r$leaf]), unseen = r$unseen, missing = r$missing)
  } else {
    P <- t(vapply(lv, function(i) leaf_prob(tree, i), numeric(ctx$K)))
    if (ctx$K == 1) P <- t(P)
    rownames(P) <- lv
    probs <- P[r$leaf, , drop = FALSE]; rownames(probs) <- NULL; colnames(probs) <- ctx$ylev
    list(leaf = r$leaf, probs = probs, unseen = r$unseen, missing = r$missing)
  }
}

# R-square on a set: regression 1 - SSE/SST (own mean); classification entropy R-square.
set_rsquare <- function(tree, ctx, rows, prior = tree$prior) {
  if (!length(rows)) return(NA_real_)
  p <- predict_tree(tree, ctx, rows)
  y <- ctx$y[rows]
  if (ctx$tree_type == "regression") {
    sst <- sum((y - mean(y))^2); if (sst <= 0) return(NA_real_)
    1 - sum((y - p$pred)^2) / sst
  } else {
    ll <- sum(log(pmax(p$probs[cbind(seq_along(y), y)], 1e-12)))
    ll0 <- sum(log(pmax(prior[y], 1e-12)))
    if (ll0 == 0) return(NA_real_)
    1 - ll / ll0
  }
}

# ---- Lock skeleton and Go ---------------------------------------------------
# The skeleton is the set of splits on locked nodes' ancestors (kept by Go).
skeleton_splits <- function(tree) {
  locked <- names(tree$nodes)[vapply(tree$nodes, function(nd) isTRUE(nd$locked), logical(1))]
  keep <- character(0)
  for (id in locked) {
    num <- as.numeric(id)
    while (num > 1) { num <- floor(num / tree_B(tree)); keep <- c(keep, format(num, scientific = FALSE, trim = TRUE)) }
    # a locked node keeps its own split and everything below it
    sub <- c(id, descendants(tree, id)); keep <- c(keep, sub[vapply(sub, function(i) !is.null(tree$nodes[[i]]$split), logical(1))])
  }
  # a manual split (user = TRUE: custom, menu or Split Best on a chosen node) stays fixed, with the path to it;
  # the nodes below it stay growable
  user <- names(tree$nodes)[vapply(tree$nodes, function(nd) isTRUE(nd$split$user), logical(1))]
  for (id in user) {
    num <- as.numeric(id); keep <- c(keep, id)
    while (num > 1) { num <- floor(num / tree_B(tree)); keep <- c(keep, format(num, scientific = FALSE, trim = TRUE)) }
  }
  keep <- unique(keep)
  keep <- keep[order(as.numeric(keep))]
  list(splits = lapply(keep, function(i) tree$nodes[[i]]$split), ids = keep, locked = locked, user = user)
}

rebuild_skeleton <- function(ctx, rows, skel) {
  t <- new_tree(ctx, rows)
  for (k in seq_along(skel$ids)) {
    if (skel$ids[k] %in% names(t$nodes)) t <- apply_split(t, ctx, skel$ids[k], skel$splits[[k]])
  }
  for (id in skel$locked) if (id %in% names(t$nodes)) t$nodes[[id]]$locked <- TRUE
  t
}

# Go: grow on Training, then choose the number of splits by Validation R-square
# (if valid_rows) or by k-fold CV on Training. Test rows are never passed in.
tree_go <- function(ctx, train_rows, valid_rows = integer(0), current = NULL, k = 5L, seed = 1L) {
  skel <- if (is.null(current)) list(splits = list(), ids = character(0), locked = character(0)) else skeleton_splits(current)
  base <- rebuild_skeleton(ctx, train_rows, skel)
  base_order <- base$order
  full <- grow_tree(base, ctx)
  S <- full$order - base_order
  sizes <- 0:S
  train_r2 <- vapply(sizes, function(s) set_rsquare(prune_to_order(full, base_order + s), ctx, train_rows), numeric(1))
  if (length(valid_rows)) {
    crit <- vapply(sizes, function(s) set_rsquare(prune_to_order(full, base_order + s), ctx, valid_rows, prior = full$prior), numeric(1))
    method <- "Validation"
    cv_sd <- rep(NA_real_, length(sizes))
  } else {
    folds <- make_folds(ctx$y[train_rows], ctx$tree_type, k, seed)
    M <- matrix(NA_real_, k, length(sizes))
    for (f in seq_len(k)) {
      tr <- train_rows[folds != f]; ho <- train_rows[folds == f]
      fb <- rebuild_skeleton(ctx, tr, skel)
      fo <- fb$order
      ft <- grow_tree(fb, ctx)
      for (j in seq_along(sizes)) {
        M[f, j] <- set_rsquare(prune_to_order(ft, fo + min(sizes[j], ft$order - fo)), ctx, ho, prior = ft$prior)
      }
    }
    crit <- colMeans(M, na.rm = TRUE)
    cv_sd <- apply(M, 2, stats::sd, na.rm = TRUE)
    method <- sprintf("%d-fold CV on Training", k)
  }
  crit2 <- ifelse(is.na(crit), -Inf, round(crit, 12))
  best <- sizes[which(crit2 == max(crit2))[1]]
  # CART 1-SE rule: the smallest tree whose cross-validated fit is within one standard error of the best (CV only; Validation has no SE).
  one_se <- isTRUE(ctx$settings$one_se) && identical(ctx$settings$algorithm, "cart")
  if (one_se && !length(valid_rows) && is.finite(cv_sd[match(best, sizes)])) {
    jb <- match(best, sizes); thr <- crit2[jb] - cv_sd[jb] / sqrt(k)
    best <- sizes[which(crit2 >= thr)[1]]
    method <- paste0(method, ", 1-SE rule")
  } else if (one_se) method <- paste0(method, " (1-SE rule needs cross-validation)")
  chosen <- prune_to_order(full, base_order + best)
  hist <- data.frame(splits = sizes + length(skel$ids), training = train_r2, criterion = crit, criterion_sd = cv_sd)
  list(tree = chosen, history = hist, method = method, chosen = best + length(skel$ids), kept_user = length(skel$user), kept = length(skel$ids))
}

# Split history for the current tree (prefixes by split order).
split_history <- function(tree, ctx, train_rows, valid_rows = integer(0)) {
  ords <- sort(vapply(internal_ids(tree), function(i) tree$nodes[[i]]$split$order, numeric(1)))
  sizes <- c(0, ords)
  data.frame(splits = seq_along(sizes) - 1,
             training = vapply(sizes, function(o) set_rsquare(prune_to_order(tree, o), ctx, train_rows), numeric(1)),
             validation = if (length(valid_rows)) vapply(sizes, function(o) set_rsquare(prune_to_order(tree, o), ctx, valid_rows), numeric(1)) else NA_real_)
}

column_contributions <- function(tree, ctx) {
  ints <- internal_ids(tree)
  df <- data.frame(Variable = ctx$x_vars, Splits = 0L, Stat = 0, stringsAsFactors = FALSE)
  for (i in ints) {
    sp <- tree$nodes[[i]]$split
    j <- match(sp$var, df$Variable)
    df$Splits[j] <- df$Splits[j] + 1L; df$Stat[j] <- df$Stat[j] + sp$stat
  }
  tot <- sum(df$Stat)
  df$Portion <- if (tot > 0) df$Stat / tot else 0
  names(df)[3] <- if (ctx$tree_type == "regression") "SS" else "G^2"
  df[order(-df$Portion, df$Variable), , drop = FALSE]
}

tree_split_vars <- function(tree) {
  ints <- internal_ids(tree)
  unique(vapply(ints, function(i) tree$nodes[[i]]$split$var, character(1)))
}

# Node path rule (plain language).
node_path <- function(tree, id) {
  num <- as.numeric(id); parts <- character(0)
  while (num > 1) {
    B <- tree_B(tree); par <- floor(num / B); pid <- format(par, scientific = FALSE, trim = TRUE)
    parts <- c(child_rule(tree$nodes[[pid]]$split, num - B * par + 1), parts)
    num <- par
  }
  if (!length(parts)) "All rows" else paste(parts, collapse = " AND ")
}

node_label <- function(tree, ctx, id, event = NULL) {
  s <- tree$nodes[[id]]$summary
  if (ctx$tree_type == "regression") sprintf("n = %s, mean %s (SD %s)", format(s$n, big.mark = ","), fmt_num(s$mean), fmt_num(s$sd))
  else {
    pr <- s$counts / max(s$n, 1)
    sprintf("n = %s; %s", format(s$n, big.mark = ","), paste(sprintf("%s %d (%.1f%%)", ctx$ylev, s$counts, 100 * pr), collapse = ", "))
  }
}

leaf_report <- function(tree, ctx) {
  lv <- leaf_ids(tree); lv <- lv[order(as.numeric(lv))]
  rows <- lapply(lv, function(i) {
    s <- tree$nodes[[i]]$summary
    base <- data.frame(Leaf = i, Rule = node_path(tree, i), n = s$n, stringsAsFactors = FALSE)
    if (ctx$tree_type == "regression") { base$Mean <- s$mean; base$SD <- s$sd }
    else { p <- leaf_prob(tree, i); for (k in seq_len(ctx$K)) base[[paste0("Prob[", ctx$ylev[k], "]")]] <- p[k] }
    base$small <- s$n < small_cut(ctx)
    base
  })
  do.call(rbind, rows)
}

# The small-group threshold (default 30, set in Tree settings; kept in ctx$settings$small_n).
SMALL_N_DEFAULT <- 30L
small_cut <- function(ctx) { z <- ctx$settings$small_n; if (is.numeric(z) && length(z) == 1L && is.finite(z)) as.integer(z) else SMALL_N_DEFAULT }

# Label for the n<30 badge: names every shown set under 30, e.g. "Test n<30 (21)".
# `counts` is a named numeric vector (Training, and Validation / Test when shown).
small_set_label <- function(counts, cut = SMALL_N_DEFAULT) {
  counts <- counts[!is.na(counts)]
  w <- which(counts < cut)
  if (!length(w)) return(NULL)
  paste(sprintf("%s n<%d (%s)", names(counts)[w], as.integer(cut), format(counts[w], big.mark = ",", trim = TRUE)), collapse = "; ")
}

# Data for the JMP-style partition graph (Training rows). One column per leaf, width
# proportional to its n, sorted high to low by the rate of `sort_level` (classification)
# or by the leaf mean (regression). x0/x1 are the column edges on a 0-1 axis.
# set_n: optional named list of other-set counts by node id (as from the Tree tab);
# a leaf is small if Training n < 30 or any of those sets has n < 30 (same rule as the node badge).
leaf_graph_data <- function(tree, ctx, sort_level = NULL, set_n = NULL) {
  lv <- leaf_ids(tree)
  d <- data.frame(leaf = lv, rule = vapply(lv, function(i) node_path(tree, i), ""),
                  n = vapply(lv, function(i) tree$nodes[[i]]$summary$n, numeric(1)), stringsAsFactors = FALSE)
  if (ctx$tree_type == "classification") {
    sh <- t(vapply(lv, function(i) { s <- tree$nodes[[i]]$summary; s$counts / max(1, s$n) }, numeric(ctx$K)))
    if (ctx$K == 1L) sh <- t(sh)
    colnames(sh) <- ctx$ylev; rownames(sh) <- NULL
    k <- if (!is.null(sort_level) && sort_level %in% ctx$ylev) match(sort_level, ctx$ylev) else 1L
    d$sort_value <- sh[, k]; d$share <- I(sh); attr(d, "sort_level") <- ctx$ylev[k]
  } else {
    d$mean <- vapply(lv, function(i) tree$nodes[[i]]$summary$mean, numeric(1)); d$sort_value <- d$mean
  }
  o <- order(-d$sort_value, as.numeric(d$leaf)); d <- d[o, , drop = FALSE]
  if (ctx$tree_type == "classification") d$share <- I(sh[o, , drop = FALSE])
  d$pct <- d$n / sum(d$n); d$x1 <- cumsum(d$pct); d$x0 <- d$x1 - d$pct; d$xmid <- (d$x0 + d$x1) / 2
  d$small <- FALSE; note <- character(nrow(d))
  for (i in seq_len(nrow(d))) {
    counts <- c(Training = d$n[i])
    if (length(set_n)) {
      for (sn in names(set_n)) {
        v <- set_n[[sn]][d$leaf[i]]
        counts[[sn]] <- if (length(v) != 1L || is.na(v)) 0 else unname(v)
      }
    }
    lab <- small_set_label(counts, small_cut(ctx))
    d$small[i] <- !is.null(lab)
    note[i] <- if (is.null(lab)) "" else lab
  }
  d$small_note <- note
  rownames(d) <- NULL
  d
}


# ---- node menu (v1.2) --------------------------------------------------------
# Candidate splits at a node, most to least significant by the active criterion.
menu_candidates <- function(ctx, rows) {
  sps <- Filter(Negate(is.null), node_candidates(ctx, rows))
  if (!length(sps)) return(list(table = NULL, splits = list()))
  key <- vapply(sps, function(sp) split_rank_key(ctx, sp), numeric(1))
  sps <- sps[order(-key)]
  tab <- data.frame(Variable = names(sps), Type = vapply(sps, function(sp) sp$xtype, ""),
    `Best split` = vapply(sps, split_rules_text, ""), LogWorth = vapply(sps, function(sp) crit_display(ctx, sp), 0),
    Stat = vapply(sps, function(sp) sp$stat, 0), n_left = vapply(sps, function(sp) as.numeric(sp$nL), 0), n_right = vapply(sps, function(sp) as.numeric(sp$nR), 0),
    check.names = FALSE, stringsAsFactors = FALSE)
  tab$n_text <- vapply(sps, function(sp) paste(fmt_n(if (identical(sp$kind, "multi")) sp$child_n else c(sp$nL, sp$nR)), collapse = " / "), "")
  tab$n_min <- vapply(sps, function(sp) min(if (identical(sp$kind, "multi")) sp$child_n else c(sp$nL, sp$nR)), 0)
  names(tab)[names(tab) == "Stat"] <- if (ctx$tree_type == "regression") "SS" else "G^2"
  attr(tab, "crit_name") <- crit_col_name(ctx)
  list(table = tab, splits = sps)
}

# Child summaries for a (custom) split at a node: n, and rates (classification) or mean / SD (regression).
split_preview <- function(ctx, rows, sp) {
  ci <- child_index(sp, ctx$X[[sp$var]][rows])$child
  one <- function(rr, side, rule) {
    y <- ctx$y[rr]; out <- data.frame(Child = side, Rule = rule, n = length(rr), stringsAsFactors = FALSE)
    if (ctx$tree_type == "regression") { out$Mean <- if (length(y)) mean(y) else NA_real_; out$SD <- if (length(y) > 1) stats::sd(y) else NA_real_ }
    else { cnt <- tabulate(y, ctx$K); for (k in seq_len(ctx$K)) out[[paste0("Rate ", ctx$ylev[k])]] <- cnt[k] / max(1, length(y)) }
    out
  }
  k <- split_k(sp)
  do.call(rbind, lapply(seq_len(k), function(j) one(rows[ci == j], if (k == 2L) c("Left", "Right")[j] else paste("Branch", j), child_rule(sp, j))))
}
