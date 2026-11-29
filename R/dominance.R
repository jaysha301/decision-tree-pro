# Decision Tree Pro: in-house general dominance (Budescu 1993; Azen & Traxel 2009).
# fit_fun(vars) returns the fit statistic for a model with those variables
# (OLS R-square or McFadden pseudo-R-square); fit_fun(character(0)) is 0.
# General dominance of X_i = average over subset sizes k = 0..p-1 of the mean
# increment from adding X_i to the subsets of size k without X_i.
# With the OLS R-square this equals LMG.

all_subset_fits <- function(vars, fit_fun, progress = NULL) {
  p <- length(vars); nsub <- 2^p
  stat <- numeric(nsub)
  for (m in seq_len(nsub - 1)) {
    inc <- bitwAnd(m, 2^(0:(p - 1))) > 0
    stat[m + 1] <- fit_fun(vars[inc])
    if (!is.null(progress)) progress(m / (nsub - 1))
  }
  stat
}

general_dominance <- function(vars, fit_fun, stat = NULL, progress = NULL) {
  p <- length(vars)
  if (p == 0) return(numeric(0))
  if (is.null(stat)) stat <- all_subset_fits(vars, fit_fun, progress)
  masks <- 0:(2^p - 1)
  size <- vapply(masks, function(m) sum(bitwAnd(m, 2^(0:(p - 1))) > 0), numeric(1))
  gd <- numeric(p)
  for (i in seq_len(p)) {
    bit <- 2^(i - 1)
    without <- masks[bitwAnd(masks, bit) == 0]
    inc <- stat[without + bit + 1] - stat[without + 1]
    sz <- size[without + 1]
    gd[i] <- mean(tapply(inc, sz, mean))
  }
  names(gd) <- vars
  gd
}
