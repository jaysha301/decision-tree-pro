# Training / Validation / Test assignment (brief Tab 1 "Partition").
# Stratified by the Y class (classification) or Y quintile bins (regression).
# Rows are shuffled within strata (seeded), strata are laid end to end, and each
# position goes to the set with the largest deficit against its target share.
# Totals are exact to +/- 1 row, and each stratum keeps its share to within a row.

SET_NAMES <- c("Training", "Validation", "Test")

y_strata <- function(y, tree_type) {
  if (tree_type == "regression") {
    q <- unique(stats::quantile(y, probs = seq(0, 1, 0.2), na.rm = TRUE, names = FALSE))
    if (length(q) < 2L) return(rep(1L, length(y)))
    as.integer(cut(y, breaks = q, include.lowest = TRUE))
  } else {
    as.integer(factor(y))
  }
}

make_partition <- function(y, tree_type, train = 0.7, valid = 0, test = 0.3, seed = 1L, stratify = TRUE) {
  n <- length(y)
  shares <- c(train, valid, test)
  shares <- shares / sum(shares)
  set.seed(seed)
  strata <- if (stratify) y_strata(y, tree_type) else rep(1L, n)
  rnd <- stats::runif(n)
  ord <- order(strata, rnd)
  lab <- integer(n)
  cnt <- c(0, 0, 0)
  active <- which(shares > 0)
  for (i in seq_len(n)) {
    deficit <- shares * i - cnt
    k <- active[which.max(deficit[active])]
    cnt[k] <- cnt[k] + 1
    lab[ord[i]] <- k
  }
  factor(SET_NAMES[lab], levels = SET_NAMES)
}

# Honor an uploaded column holding 0/1/2 or Training/Validation/Test.
partition_from_column <- function(v) {
  s <- tolower(trimws(as.character(v)))
  out <- ifelse(s %in% c("0", "training", "train"), "Training",
         ifelse(s %in% c("1", "validation", "valid"), "Validation",
         ifelse(s %in% c("2", "test"), "Test", NA)))
  if (anyNA(out)) stop("The validation column must hold 0/1/2 or Training/Validation/Test in every row.")
  factor(out, levels = SET_NAMES)
}

make_folds <- function(y, tree_type, k = 5L, seed = 1L) {
  set.seed(seed)
  strata <- y_strata(y, tree_type)
  ord <- order(strata, stats::runif(length(y)))
  f <- integer(length(y))
  f[ord] <- rep_len(seq_len(k), length(y))
  f
}
