# Engine and server acceptance tests (AT1-6, 8-16, 22 static). Run from the app folder:
#   Rscript tests/test_engine_at.R
source("tests/at_lib.R"); load_app_code()
suppressMessages({ library(shiny); library(rpart) })
D <- function(f) file.path("data", f)
IBM <- D("WA_Fn-UseC_-HR-Employee-Attrition.csv")
split3 <- function(prep, ...) { P <- make_partition(prep$data[[prep$y]], prep$tree_type, ...); list(P = P, tr = which(P == "Training"), va = which(P == "Validation"), te = which(P == "Test")) }

# ---- AT1 any-Y routing ----
cases <- list(list(IBM, "Attrition", list(), "classification", "Logistic"),
              list(D("penguins.csv"), "species", list(), "classification", "Multinomial"),
              list(IBM, "JobSatisfaction", list(JobSatisfaction = "Ordinal"), "classification", c("Proportional odds", "Multinomial")),
              list(D("concrete.csv"), "strength", list(), "regression", "OLS"),
              list(D("diamonds_5k.csv"), "price", SAMPLES$diamonds$types, "regression", "OLS"))
for (cs in cases) {
  try_chk("AT1", paste("routing", cs[[2]]), {
    pr <- prep_for(cs[[1]], cs[[2]], cs[[3]], if (cs[[2]] == "price") SAMPLES$diamonds$levels else list()); ctx <- make_ctx(pr); s <- split3(pr)
    t <- grow_tree(new_tree(ctx, s$tr), ctx, 4)
    mt <- metrics_table(t, ctx, list(Training = s$tr, Test = s$te), if (ctx$tree_type == "classification" && ctx$K == 2) 2L else NULL)
    want_metrics <- if (cs[[4]] == "regression") c("RSquare", "RMSE") else c("Misclassification", "AUC")
    tv <- fit_tree_vars_model(pr, s$tr, tree_split_vars(t), other_sets = list(Test = s$te))
    chk("AT1", paste("routing", cs[[2]]), pr$tree_type == cs[[4]] && all(want_metrics %in% mt$Metric) && tv$kind %in% cs[[5]],
        sprintf("%s tree, report has %s, model %s", pr$tree_type, paste(want_metrics, collapse = "/"), tv$kind))
  })
}

# ---- AT2 type override ----
try_chk("AT2", "JobSatisfaction overrides", {
  pc <- prep_for(IBM, "JobSatisfaction", list(JobSatisfaction = "Continuous")); cc <- make_ctx(pc)
  t <- grow_tree(new_tree(cc, seq_len(nrow(pc$data))), cc, 2); lr <- leaf_report(t, cc)
  po <- prep_for(IBM, "JobSatisfaction", list(JobSatisfaction = "Ordinal")); co <- make_ctx(po)
  to <- grow_tree(new_tree(co, seq_len(nrow(po$data))), co, 2); lo <- leaf_report(to, co)
  chk("AT2", "JobSatisfaction Continuous -> regression with leaf means", pc$tree_type == "regression" && "Mean" %in% names(lr))
  chk("AT2", "JobSatisfaction Ordinal -> classification with 4 Prob columns", po$tree_type == "classification" && sum(grepl("^Prob\\[", names(lo))) == 4)
  pb <- prep_for(D("edge_cases.csv"), "churned", list(churned = "Binary")); cb <- make_ctx(pb)
  tb <- grow_tree(new_tree(cb, seq_len(nrow(pb$data))), cb, 2); cm <- confusion(tb, cb, seq_len(nrow(pb$data)), 2L)
  chk("AT2", "numeric 0/1 set to Binary -> classification + confusion matrix", pb$tree_type == "classification" && all(dim(cm) == c(2, 2)))
})

# ---- AT3 edge-case file ----
try_chk("AT3", "edge-case file", {
  raw <- clean_columns(read_data_file(D("edge_cases.csv"))); spec <- detect_column_types(raw)
  chk("AT3", "ID column flagged and excluded", grepl("ID", spec$flags[spec$column == "customer_id"]) && spec$role[spec$column == "customer_id"] == "Ignore")
  chk("AT3", "constant column flagged and excluded", spec$assigned[spec$column == "plan_constant"] == "Excluded" && spec$role[spec$column == "plan_constant"] == "Ignore")
  chk("AT3", "currency text parsed as Continuous", is.numeric(raw$spend) && spec$assigned[spec$column == "spend"] == "Continuous", paste(attr(raw, "notes"), collapse = " "))
  pr <- prepare_model_data(raw, spec, "churned"); ctx <- make_ctx(pr)
  chk("AT3", "missing-Y rows dropped and counted", pr$dropped_missing_y == 15 && nrow(pr$data) == 585, paste(pr$dropped_missing_y, "dropped"))
  chk("AT3", "120-level column triggers the lump warning", any(grepl("over 50 levels", pr$notes)), pr$notes[grepl("levels", pr$notes)][1])
  pr2 <- prepare_model_data(raw, spec, "churned", lump = FALSE); c2 <- make_ctx(pr2)
  tm <- system.time(sp <- best_split_var(c2, seq_len(nrow(pr2$data)), "region_code"))[["elapsed"]]
  chk("AT3", "120-level column (unlumped) still splits within 3 s", !is.null(sp) && tm < 3, sprintf("%.2f s", tm))
  ss <- specific_split(ctx, seq_len(nrow(pr$data)), "usage_share", cut = 0.5)
  r <- split_rules(ss)
  chk("AT3", "missing X shows '(or missing, n = k)' on the rule", grepl(sprintf("(or missing, n = %d)", sum(is.na(pr$data$usage_share))), paste(r$left, r$right), fixed = TRUE), paste(r$left, "|", r$right))
  t <- grow_tree(new_tree(ctx, seq_len(nrow(pr$data))), ctx, 5)
  chk("AT3", "no unhandled error growing the edge-case tree", n_splits(t) >= 1)
})

# ---- AT4 regression engine vs rpart ----
try_chk("AT4", "concrete vs rpart", {
  pr <- prep_for(D("concrete.csv"), "strength"); ctx <- make_ctx(pr, list(min_size = 7L)); all <- seq_len(nrow(pr$data))
  sp <- leaf_best(new_tree(ctx, all), ctx, "1")
  r <- rpart(strength ~ ., data = pr$data, method = "anova", control = rpart.control(cp = 0, maxdepth = 1, minsplit = 14, minbucket = 7, xval = 0))
  ssr <- r$frame$dev[1] - sum(r$frame$dev[-1])
  chk("AT4", "first split variable and cut match rpart", sp$var == rownames(r$splits)[1] && abs(sp$cut - r$splits[1, "index"]) < 1e-9, sprintf("%s < %s vs rpart %s < %s", sp$var, sp$cut, rownames(r$splits)[1], r$splits[1, "index"]))
  chk("AT4", "SS reduction matches to 1e-6 relative", abs(sp$stat - ssr) / ssr < 1e-6, sprintf("%.6f vs %.6f", sp$stat, ssr))
})

# ---- AT5 classification statistic ----
try_chk("AT5", "IBM root G^2", {
  pr <- prep_for(IBM, "Attrition"); ctx <- make_ctx(pr); all <- seq_len(nrow(pr$data))
  sp <- best_split_var(ctx, all, "OverTime")
  tab <- table(pr$data$OverTime, pr$data$Attrition); E <- outer(rowSums(tab), colSums(tab)) / sum(tab)
  g2 <- 2 * sum(tab * log(tab / E))
  chk("AT5", "root G^2 equals hand 2x2 likelihood-ratio chi-square (1e-6)", abs(sp$stat - g2) < 1e-6, sprintf("%.8f vs %.8f", sp$stat, g2))
  lw <- -log10(min(1, sp$n_candidates * pchisq(g2, 1, lower.tail = FALSE)))
  chk("AT5", "LogWorth = -log10(m * p) as documented", abs(sp$logworth - lw) < 1e-6, sprintf("%.6f vs %.6f (m = %d)", sp$logworth, lw, sp$n_candidates))
  gl <- glm(Attrition ~ OverTime, data = pr$data, family = binomial)
  chk("AT5", "G^2 also equals glm deviance drop", abs((gl$null.deviance - gl$deviance) - g2) < 1e-6)
})

# ---- AT6 ordinal vs nominal ----
try_chk("AT6", "ordinal contiguity", {
  pr <- prep_for(D("diamonds_5k.csv"), "price", SAMPLES$diamonds$types, SAMPLES$diamonds$levels); ctx <- make_ctx(pr)
  lv <- pr$levels$color; ok <- TRUE; tested <- 0
  t <- grow_tree(new_tree(ctx, seq_len(nrow(pr$data))), ctx, 8)
  for (id in names(t$nodes)) { sp <- best_split_var(ctx, t$nodes[[id]]$rows, "color"); if (is.null(sp)) next; tested <- tested + 1
    idx <- match(sp$left_levels, lv); ok <- ok && identical(idx, seq_len(length(idx))) }
  chk("AT6", "ordinal color splits are always contiguous in the user order", ok && tested >= 5, paste(tested, "nodes checked"))
  set.seed(3); n <- 400; g <- sample(c("A", "B", "C", "D"), n, TRUE); y <- ifelse(g %in% c("A", "C"), 10, 0) + rnorm(n)
  d <- data.frame(g = g, y = y); spec <- detect_column_types(d)
  pn <- prepare_model_data(d, spec, "y"); cn <- make_ctx(pn); spn <- best_split_var(cn, seq_len(n), "g")
  chk("AT6", "a nominal X can group non-adjacent levels", setequal(spn$left_levels, c("A", "C")) || setequal(spn$right_levels, c("A", "C")), paste(spn$left_levels, collapse = ","))
})

# ---- AT8 Go ----
try_chk("AT8", "Go", {
  pr <- prep_for(IBM, "Attrition"); ctx <- make_ctx(pr); s <- split3(pr)
  g <- tree_go(ctx, s$tr, integer(0), k = 5, seed = 1)
  best <- g$history$splits[which.max(round(g$history$criterion, 12))]
  chk("AT8", "(a) default uses 5-fold CV on Training", grepl("5-fold CV", g$method), g$method)
  chk("AT8", "(a) chosen size = max mean CV R-square in Split History", g$chosen == best, paste(g$chosen, "vs", best))
  pz <- ctx; set.seed(99); pz$y[s$te] <- sample(pz$y[s$te]); for (v in names(pz$X)) pz$X[[v]][s$te] <- pz$X[[v]][sample(s$te)]
  pz$y[s$te] <- NA_integer_
  gz <- tryCatch(tree_go(pz, s$tr, integer(0), k = 5, seed = 1), error = function(e) NULL)
  chk("AT8", "(a) Test rows never read during Go (poisoned Test rows give the same tree)", !is.null(gz) && identical(gz$history, g$history) && gz$chosen == g$chosen)
  s3 <- split3(pr, train = .6, valid = .2, test = .2)
  gv <- tree_go(ctx, s3$tr, s3$va)
  chk("AT8", "(b) with Validation, Go picks max Validation R-square", gv$method == "Validation" && gv$chosen == gv$history$splits[which.max(round(gv$history$criterion, 12))])
  g2 <- tree_go(ctx, s$tr, integer(0), k = 5, seed = 1)
  chk("AT8", "(c) seed 1 repeated runs give an identical tree", identical(leaf_report(g$tree, ctx), leaf_report(g2$tree, ctx)))
  f1 <- make_folds(ctx$y[s$tr], "classification", 5, 1); f2 <- make_folds(ctx$y[s$tr], "classification", 5, 2)
  P2 <- make_partition(pr$data$Attrition, "classification", seed = 2)
  chk("AT8", "(c) changing the seed changes the folds and the sets", !identical(f1, f2) && !identical(P2, s$P))
})

# ---- AT9 partition ----
try_chk("AT9", "partition", {
  pr <- prep_for(IBM, "Attrition"); P <- make_partition(pr$data$Attrition, "classification")
  n <- length(P); tb <- table(P)
  chk("AT9", "(a) default 70/30 +/- 1 row, seed 1, no Validation", abs(tb[["Training"]] - 0.7 * n) <= 1 && abs(tb[["Test"]] - 0.3 * n) <= 1 && tb[["Validation"]] == 0, paste(tb, collapse = "/"))
  pct <- prop.table(table(P, pr$data$Attrition)[c("Training", "Test"), ], 1)[, "Yes"]
  pc <- prep_for(D("concrete.csv"), "strength"); Pc <- make_partition(pc$data$strength, "regression"); q <- y_strata(pc$data$strength, "regression")
  qs <- prop.table(table(Pc, q)[c("Training", "Test"), ], 1)
  chk("AT9", "(b) stratified: class % and Y-quintile shares within 2 points", abs(diff(pct)) < 0.02 && max(abs(qs[1, ] - qs[2, ])) < 0.02, sprintf("class diff %.4f; max quintile diff %.4f", abs(diff(pct)), max(abs(qs[1, ] - qs[2, ]))))
  P8 <- table(make_partition(pr$data$Attrition, "classification", .8, 0, .2)); P6 <- table(make_partition(pr$data$Attrition, "classification", .6, .2, .2))
  chk("AT9", "(c) 80/20 and 60/20/20 sizes +/- 1 row", abs(P8[["Training"]] - .8 * n) <= 1 && all(abs(P6 - c(.6, .2, .2) * n) <= 1), paste(paste(P8, collapse = "/"), paste(P6, collapse = "/")))
  v <- rep(c(0, 1, 2), length.out = 30); pv <- partition_from_column(v)
  chk("AT9", "(e) an uploaded 0/1/2 column is honored exactly", identical(as.character(pv), c("Training", "Validation", "Test")[v + 1]))
})

# ---- AT10 metrics per set vs independent recomputation ----
try_chk("AT10", "metrics", {
  pr <- prep_for(D("concrete.csv"), "strength"); ctx <- make_ctx(pr); s <- split3(pr, .6, .2, .2)
  t <- grow_tree(new_tree(ctx, s$tr), ctx, 8); ok <- TRUE
  for (nm in c("tr", "va", "te")) { r <- s[[nm]]; y <- ctx$y[r]
    lf <- route(t, lapply(ctx$X, function(x) x[r]))$leaf; mu <- vapply(lf, function(i) mean(ctx$y[t$nodes[[i]]$rows]), 0)
    m <- set_metrics(t, ctx, r); ok <- ok && abs(m$RSquare - (1 - sum((y - mu)^2) / sum((y - mean(y))^2))) < 1e-6 && abs(m$RMSE - sqrt(mean((y - mu)^2))) < 1e-6 && m$N == length(r) }
  chk("AT10", "regression R-square/RMSE/N per set match (1e-6)", ok)
  pr <- prep_for(IBM, "Attrition"); ctx <- make_ctx(pr); s <- split3(pr, .6, .2, .2)
  t <- grow_tree(new_tree(ctx, s$tr), ctx, 5); ok <- TRUE
  for (nm in c("tr", "va", "te")) { r <- s[[nm]]; y <- ctx$y[r]
    lf <- route(t, lapply(ctx$X, function(x) x[r]))$leaf
    pyes <- vapply(lf, function(i) { cnt <- tabulate(ctx$y[t$nodes[[i]]$rows], 2); (cnt[2] + mean(ctx$y[s$tr] == 2)) / (sum(cnt) + 1) }, 0)
    cls <- ifelse(pyes >= 0.5, 2, 1)
    pos <- pyes[y == 2]; neg <- pyes[y == 1]; auc <- mean(outer(pos, neg, ">") + 0.5 * outer(pos, neg, "=="))
    m <- set_metrics(t, ctx, r, 2L, 0.5); cm <- confusion(t, ctx, r, 2L, 0.5)
    ok <- ok && abs(m$Misclassification - mean(cls != y)) < 1e-6 && abs(m$AUC - auc) < 1e-6 && sum(diag(cm)) == sum(cls == y) && m$N == length(r) }
  chk("AT10", "classification misclassification/AUC/confusion per set match (1e-6)", ok)
  rp <- roc_points(pyes, y == 2); lp <- lift_points(pyes, y == 2)
  chk("AT10", "ROC and lift curves computed per set", nrow(rp) > 2 && abs(utils::tail(lp$lift, 1) - 1) < 1e-9)
})

# ---- AT12 / AT13 tree-variables model and weights ----
mcf <- function(m, y) { tab <- table(y); ll0 <- sum(tab * log(tab / sum(tab))); 1 - as.numeric(logLik(m)) / ll0 }
nag <- function(m, y) { tab <- table(y); ll0 <- sum(tab * log(tab / sum(tab))); ll1 <- as.numeric(logLik(m)); n <- length(y); (1 - exp((2 / n) * (ll0 - ll1))) / (1 - exp((2 / n) * ll0)) }
brute_gd <- function(d, yname, xs, statf) {
  p <- length(xs); sapply(xs, function(v) { others <- setdiff(xs, v)
    mean(sapply(0:(p - 1), function(k) { subs <- if (k == 0) list(character(0)) else combn(others, k, simplify = FALSE)
      mean(sapply(subs, function(S) statf(c(S, v)) - (if (length(S)) statf(S) else 0))) })) }) }
try_chk("AT12", "models", {
  pr <- prep_for(D("concrete.csv"), "strength"); ctx <- make_ctx(pr); s <- split3(pr)
  t <- grow_tree(new_tree(ctx, s$tr), ctx, 6); sv <- tree_split_vars(t)
  tv <- fit_tree_vars_model(pr, s$tr, sv)
  chk("AT12", "variable list equals the tree's split variables", setequal(tv$vars, sv), paste(sv, collapse = ","))
  t2 <- prune_last(prune_last(t)); chk("AT12", "list updates after Prune", setequal(fit_tree_vars_model(pr, s$tr, tree_split_vars(t2))$vars, tree_split_vars(t2)) && length(tree_split_vars(t2)) <= length(sv))
  chk("AT12", "Concrete: lm and R-square equals summary(lm)$r.squared", inherits(tv$model, "lm") && !inherits(tv$model, "glm") && abs(tv$fit$RSquare - summary(lm(strength ~ ., data = tv$data))$r.squared) < 1e-12)
  li <- relaimpo::calc.relimp(lm(strength ~ ., data = tv$data), type = "lmg", rela = TRUE)@lmg
  chk("AT13", "(a) continuous: bars equal relaimpo LMG (1e-6)", max(abs(tv$weights$pct / 100 - li[make.names(tv$weights$Variable)])) < 1e-6)
  chk("AT13", "(c) in-house dominance with OLS R-square reproduces LMG (1e-6)", max(abs(tv$weights$pct - tv$weights$pct_lmg)) < 1e-6)
  pa <- prep_for(IBM, "Attrition"); ca <- make_ctx(pa); sa <- split3(pa); ta <- tree_go(ca, sa$tr)$tree
  tva <- fit_tree_vars_model(pa, sa$tr, union(tree_split_vars(ta), "Department"), event = "Yes")
  chk("AT12", "IBM Attrition: glm binomial", inherits(tva$model, "glm") && tva$model$family$family == "binomial")
  chk("AT12", "McFadden and Nagelkerke match the formulas (logistic, 1e-6)", abs(tva$fit$McFadden - mcf(tva$model, tva$data[[1]])) < 1e-6 && abs(tva$fit$Nagelkerke - nag(tva$model, tva$data[[1]])) < 1e-6)
  statf <- function(S) { m <- glm(reformulate(S, names(tva$data)[1]), data = tva$data, family = binomial); mcf(m, tva$data[[1]]) }
  bg <- brute_gd(tva$data, names(tva$data)[1], names(tva$data)[-1], statf)
  chk("AT13", "(b) categorical: bars equal brute-force general dominance of McFadden (1e-6)", max(abs(tva$weights$raw - bg[make.names(tva$weights$Variable)])) < 1e-6)
  chk("AT13", "(d) nominal X dummies form one bar (Department)", sum(tva$weights$Variable == "Department") == 1 && nrow(tva$weights) == length(tva$vars))
  pp <- prep_for(D("penguins.csv"), "species"); cp <- make_ctx(pp); sp <- split3(pp); tp <- tree_go(cp, sp$tr)$tree
  tvp <- fit_tree_vars_model(pp, sp$tr, tree_split_vars(tp))
  chk("AT12", "penguins species: multinom", inherits(tvp$model, "multinom"))
  chk("AT12", "McFadden matches the formula (multinomial, 1e-6)", abs(tvp$fit$McFadden - mcf(tvp$model, tvp$data[[1]])) < 1e-6)
  pj <- prep_for(IBM, "JobSatisfaction", list(JobSatisfaction = "Ordinal")); cj <- make_ctx(pj); sj <- split3(pj)
  tvj <- fit_tree_vars_model(pj, sj$tr, c("EnvironmentSatisfaction", "Attrition", "JobLevel"))
  chk("AT12", "JobSatisfaction Ordinal: polr or multinomial fallback with a notice", (inherits(tvj$model, "polr") && tvj$kind == "Proportional odds") || (tvj$kind == "Multinomial" && any(grepl("fell back", tvj$notices))), tvj$kind)
  chk("AT12", "no linear probability model for any categorical Y", !any(vapply(list(tva, tvp, tvj), function(x) class(x$model)[1] == "lm", logical(1))))
  chk("AT12", "ordinal X enter as a single numeric-score term", is.numeric(tvj$data$JobLevel) && sum(grepl("JobLevel", tvj$coef$Term)) == 1 && is.numeric(tvj$data$EnvironmentSatisfaction))
  for (x in list(tv, tva, tvp, tvj)) if (!chk("AT13", paste("(d) sorted, sum to 100% -", x$kind), !is.unsorted(rev(x$weights$pct)) && abs(sum(x$weights$pct) - 100) < 0.1)) break
  assign("TVS", list(ols = tv, logit = tva, multi = tvp, ord = tvj), envir = globalenv())
})

# ---- AT14 profiler maths ----
try_chk("AT14", "profiler", {
  tv <- TVS$ols; st <- profiler_defaults(tv); st[[tv$xnames[1]]] <- st[[tv$xnames[1]]] * 1.1; nd <- settings_frame(tv, st)
  pp <- profiler_predict(tv, nd); ci <- predict(tv$model, nd, interval = "confidence"); pi <- predict(tv$model, nd, interval = "prediction")
  chk("AT14", "OLS prediction equals predict(lm) (1e-8) and CI/PI bands match", abs(pp$fit - ci[1]) < 1e-8 && max(abs(c(pp$ci_lo, pp$ci_hi) - ci[2:3])) < 1e-8 && max(abs(c(pp$pi_lo, pp$pi_hi) - pi[2:3])) < 1e-8)
  tr <- profile_trace(tv, st, tv$xnames[2]); nd2 <- settings_frame(tv, st, nrow(tr)); nd2[[tv$xnames[2]]] <- tr$x
  chk("AT14", "every trace point equals predict() (1e-8)", max(abs(tr$fit - predict(tv$model, nd2))) < 1e-8)
  tl <- TVS$logit; sl <- profiler_defaults(tl); pl <- profiler_predict(tl, settings_frame(tl, sl)); lk <- predict(tl$model, settings_frame(tl, sl), type = "link", se.fit = TRUE)
  chk("AT14", "logistic Prob equals predict(type='response') and CI is the back-transformed logit CI", abs(pl$fit - predict(tl$model, settings_frame(tl, sl), type = "response")) < 1e-8 && abs(pl$ci_lo - plogis(lk$fit - qnorm(.975) * lk$se.fit)) < 1e-8)
  for (k in c("multi", "ord")) { tm <- TVS[[k]]; sm <- profiler_defaults(tm); pm <- profiler_predict(tm, settings_frame(tm, sm))
    chk("AT14", paste(k, "probabilities equal predict(type='probs') and sum to 1"), max(abs(as.numeric(pm[1, ]) - as.numeric(predict(tm$model, settings_frame(tm, sm), type = "probs")))) < 1e-8 && abs(sum(pm[1, ]) - 1) < 1e-9) }
  ext <- st; for (v in tv$xnames) if (!is.factor(tv$data[[v]])) ext[[v]] <- max(tv$data[[v]]) * 3
  lv <- leverage_check(tv, ext); lv0 <- leverage_check(tv, profiler_defaults(tv))
  chk("AT14", "OLS extrapolation warning when h > 3p/n (and not at the means)", isTRUE(lv$warn) && !isTRUE(lv0$warn), sprintf("h %.3f vs limit %.3f", lv$h, lv$limit))
  s2 <- settings_from_row(tv, 5, st, locked = tv$xnames[1])
  chk("AT14", "Set to row copies the row and respects locks", s2[[tv$xnames[1]]] == st[[tv$xnames[1]]] && s2[[tv$xnames[2]]] == tv$data[[tv$xnames[2]]][5])
})

# ---- AT15 labels and fallbacks ----
try_chk("AT15", "fallback and cap notices", {
  set.seed(5); n <- 900; x <- rnorm(n); u <- runif(n)
  y <- ifelse(x > 0, ifelse(u < .5, "1", "3"), "2")            # strongly non-proportional ordinal
  d <- data.frame(y = y, x = x, z = rnorm(n)); spec <- detect_column_types(d); spec$assigned[1] <- "Ordinal"
  pr <- prepare_model_data(d, spec, "y"); tv <- fit_tree_vars_model(pr, seq_len(n), c("x", "z"))
  chk("AT15", "polr -> multinom fallback shows a visible notice", tv$kind == "Multinomial" && any(grepl("fell back", tv$notices)), tv$notices[1])
  dd <- as.data.frame(matrix(rnorm(300 * 14), 300)); names(dd) <- c("y", paste0("x", 1:13)); sp2 <- detect_column_types(dd)
  pr2 <- prepare_model_data(dd, sp2, "y"); tv2 <- fit_tree_vars_model(pr2, 1:300, paste0("x", 1:13))
  chk("AT15", "above the variable cap the top-variables notice appears", length(tv2$vars) == 12 && any(grepl("More than 12", tv2$notices)))
  chk("AT15", "model and fit statistic are named", tv2$stat_name == "R-square" && TVS$logit$stat_name == "McFadden pseudo-R-square")
  set.seed(7); xs <- c(rnorm(100, -2), rnorm(100, 2)); ys <- factor(ifelse(xs > 0, "b", "a")); ds <- data.frame(y = ys, x = xs)
  sps <- detect_column_types(ds); prs <- prepare_model_data(ds, sps, "y"); tvs <- fit_tree_vars_model(prs, 1:200, "x")
  chk("AT15", "separation shows a visible notice", any(grepl("separation|converge", tvs$notices)), paste(tvs$notices, collapse = " "))
})

# ---- AT11 scoring + AT7/9d/14/16 server logic via testServer ----
try_chk("AT11", "scoring via server", {
  testServer(app_server, {
    session$setInputs(sample = "ibm", load_sample = 1, lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5, threshold = 0.5, include_probs = TRUE)
    session$setInputs(y_var = "Attrition", event_level = "Yes")
    session$setInputs(btn_go = 1)
    f <- normalizePath("tests/fixtures/ibm_score_200.csv")
    session$setInputs(score_file = data.frame(name = "ibm_score_200.csv", size = file.size(f), type = "text/csv", datapath = f, stringsAsFactors = FALSE))
    session$setInputs(btn_score = 1)
    o <- rv$score$out
    chk("AT11", "IBM 200-row file: 200 rows, predicted class, Prob[Yes]+Prob[No] = 1 (1e-9)", nrow(o) == 200 && "Predicted" %in% names(o) && max(abs(o[["Prob[Yes]"]] + o[["Prob[No]"]] - 1)) < 1e-9)
    tmp <- output$dl_scored; dl <- read.csv(tmp, check.names = FALSE)
    chk("AT11", "download matches the screen", nrow(dl) == nrow(o) && isTRUE(all.equal(dl[["Prob[Yes]"]], o[["Prob[Yes]"]])))
    fm <- normalizePath("tests/fixtures/ibm_score_messy.csv")
    session$setInputs(score_file = data.frame(name = "m.csv", size = file.size(fm), type = "text/csv", datapath = fm, stringsAsFactors = FALSE))
    session$setInputs(map_1 = "Over_Time", btn_score = 2)
    om <- rv$score$out
    chk("AT11", "unseen levels and missing X are flagged per row (renamed column mapped)", all(om$Unseen_level[1:5]) && any(om$Missing_X[6:15]) && !any(om$Unseen_level[16:200]), sprintf("%d unseen, %d missing", sum(om$Unseen_level), sum(om$Missing_X)))
    # AT9d downloads
    s <- sets(); dtr <- read.csv(output$dl_train); dte <- read.csv(output$dl_test); dal <- read.csv(output$dl_all)
    chk("AT9", "(d) each set downloads with the right row count", nrow(dtr) == length(s$Training) && nrow(dte) == length(s$Test) && nrow(dal) == length(unlist(s)), sprintf("%d/%d/%d", nrow(dtr), nrow(dte), nrow(dal)))
    # AT7 interactive controls (server logic)
    session$setInputs(btn_reset = 1); n0 <- n_splits(rv$tree)
    session$setInputs(btn_split = 1); n1 <- n_splits(rv$tree)
    session$setInputs(btn_prune = 1); n2 <- n_splits(rv$tree)
    session$setInputs(btn_undo = 1); n3 <- n_splits(rv$tree)
    session$setInputs(btn_redo = 1); n4 <- n_splits(rv$tree)
    session$setInputs(btn_undo = 2, sel_node = "2", btn_split_specific = 1, ss_var = "Age", ss_cut = 30, ss_apply = 1)
    n5 <- n_splits(rv$tree); spec_ok <- rv$tree$nodes[["2"]]$split$var == "Age" && rv$tree$nodes[["2"]]$split$cut == 30
    session$setInputs(sel_node = "2", btn_lock = 1); locked <- isTRUE(rv$tree$nodes[["2"]]$locked)
    session$setInputs(btn_prune_below = 1); session$setInputs(prune_confirm = 1); n6 <- n_splits(rv$tree)   # pruning a locked node asks first (v1.2.1)
    chk("AT7", "Split, Prune, Undo, Redo, Split Specific, Lock, Prune Below after confirming (server)", n0 == 0 && n1 == 1 && n2 == 0 && n3 == 1 && n4 == 0 && n5 == 2 && spec_ok && locked && n6 == 1, paste(n0, n1, n2, n3, n4, n5, n6, locked))
    session$setInputs(btn_go = 2)
    chk("AT7", "Lock: Go keeps the path to the locked node and does not split it", "2" %in% names(rv$tree$nodes) && is.null(rv$tree$nodes[["2"]]$split))
  })
  testServer(app_server, {
    session$setInputs(sample = "penguins", load_sample = 1, lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5, include_probs = TRUE)
    session$setInputs(y_var = "species", btn_go = 1)
    f <- normalizePath("tests/fixtures/penguins_score_200.csv")
    session$setInputs(score_file = data.frame(name = "p.csv", size = file.size(f), type = "text/csv", datapath = f, stringsAsFactors = FALSE), btn_score = 1)
    chk("AT11", "penguins file returns 3 probability columns", sum(grepl("^Prob\\[", names(rv$score$out))) == 3)
  })
  testServer(app_server, {
    session$setInputs(sample = "concrete", load_sample = 1, lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5)
    session$setInputs(y_var = "strength", btn_go = 1)
    f <- normalizePath("tests/fixtures/concrete_score_200.csv")
    session$setInputs(score_file = data.frame(name = "c.csv", size = file.size(f), type = "text/csv", datapath = f, stringsAsFactors = FALSE), btn_score = 1)
    o <- rv$score$out; mu <- vapply(o$Leaf_ID, function(i) mean(ctx()$y[rv$tree$nodes[[i]]$rows]), 0)
    chk("AT11", "regression predictions equal the leaf means", max(abs(o$Predicted - mu)) < 1e-9)
    # AT14 profiler controls via server
    session$setInputs(tabs = "model", prof_ci = TRUE, prof_pi = TRUE, prof_lock = character(0))
    tv <- rv$tv; v1 <- tv$xnames[1]; v2 <- tv$xnames[2]; d0 <- profiler_defaults(tv)
    session$setInputs(pin_1 = d0[[v1]] + 1); moved <- abs(rv$prof[[v1]] - (d0[[v1]] + 1)) < 1e-9
    session$setInputs(prof_lock = tv$vars[1], prof_reset = 1); lock_ok <- abs(rv$prof[[v1]] - (d0[[v1]] + 1)) < 1e-9 && abs(rv$prof[[v2]] - d0[[v2]]) < 1e-9
    session$setInputs(prof_lock = character(0), prof_reset = 2); reset_ok <- abs(rv$prof[[v1]] - d0[[v1]]) < 1e-9
    session$setInputs(prof_row = 7, prof_setrow = 1); row_ok <- abs(rv$prof[[v2]] - tv$data[[v2]][7]) < 1e-9
    session$setInputs(scen_name = "A", prof_remember = 1); session$setInputs(scen_name = "B", prof_remember = 2); rem_ok <- nrow(rv$scen) == 2
    pred_ok <- abs(prof_pred()$fit - predict(tv$model, settings_frame(tv, rv$prof))) < 1e-8
    chk("AT14", "setting a factor, Lock, Reset, Set to row, Remember Settings (server)", moved && lock_ok && reset_ok && row_ok && rem_ok && pred_ok, paste(moved, lock_ok, reset_ok, row_ok, rem_ok, pred_ok))
    t0 <- Sys.time(); session$setInputs(pin_2 = tv$data[[v2]][3]); invisible(prof_pred()); dt <- as.numeric(Sys.time() - t0, units = "secs")
    chk("AT14", "a factor change recomputes the prediction within 500 ms (server side)", dt < 0.5, sprintf("%.0f ms", 1000 * dt))
  })
})

# ---- Partition graph (mosaic / jittered plot) ----
try_chk("AT10", "partition graph", {
  pr <- prep_for(IBM, "Attrition"); cx <- make_ctx(pr); s <- split3(pr); t <- grow_tree(new_tree(cx, s$tr), cx, 5)
  d <- leaf_graph_data(t, cx, "Yes")
  chk("AT10", "mosaic column widths are proportional to leaf n", isTRUE(all.equal(d$x1 - d$x0, d$n / sum(d$n))) && abs(max(d$x1) - 1) < 1e-12 && sum(d$n) == length(s$tr), paste(sprintf("%s:%d", d$leaf, d$n), collapse = " "))
  chk("AT10", "mosaic columns sorted from highest to lowest share of the chosen class", !is.unsorted(rev(d$sort_value)) && isTRUE(all.equal(d$sort_value, as.numeric(d$share[, "Yes"]))), paste(round(d$sort_value, 3), collapse = " "))
  d2 <- leaf_graph_data(t, cx, "No")
  chk("AT10", "the sort-level control reverses the order (No vs Yes)", identical(d2$leaf, rev(d$leaf)) || !is.unsorted(rev(d2$sort_value)) && !identical(d2$leaf, d$leaf), paste(d2$leaf, collapse = " "))
  pc <- prep_for(D("concrete.csv"), "strength"); cc <- make_ctx(pc); sc <- split3(pc); tc <- grow_tree(new_tree(cc, sc$tr), cc, 5); dc <- leaf_graph_data(tc, cc)
  chk("AT10", "jittered plot: widths proportional to n and leaves sorted by mean (high to low)", isTRUE(all.equal(dc$x1 - dc$x0, dc$n / sum(dc$n))) && !is.unsorted(rev(dc$mean)), paste(round(dc$mean, 1), collapse = " "))
  suppressMessages(library(plotly))
  testServer(app_server, {
    session$setInputs(sample = "ibm", load_sample = 1, lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5, threshold = 0.5)
    session$setInputs(y_var = "Attrition", event_level = "Yes")
    session$setInputs(btn_split = 1); session$setInputs(btn_split = 2); session$setInputs(btn_split = 3)
    session$setInputs(leaf_sort_level = "Yes"); a <- leaf_gd()$leaf
    pj <- jsonlite::fromJSON(output$leaf_plot, simplifyVector = FALSE)
    is_data <- function(a) isFALSE(isTRUE(a$showlegend)) && !is.null(a$width) && length(unlist(a$width)) > 1
    wl <- Filter(Negate(is.null), lapply(pj$x$attrs, function(a) if (is_data(a)) a$width else NULL))
    ok_plot <- length(wl) >= 2 && all(vapply(wl, function(w) isTRUE(all.equal(as.numeric(unlist(w)), leaf_gd()$pct)), logical(1)))
    session$setInputs(leaf_sort_level = "No"); b <- leaf_gd()$leaf
    chk("AT10", "server: the sort-level control re-sorts the mosaic; bar widths = n share", ok_plot && length(a) >= 3 && identical(b, rev(a)), paste(paste(a, collapse = ","), "->", paste(b, collapse = ",")))
    g <- leaf_gd(); target <- g$leaf[nrow(g)]
    session$setInputs(leaf_click_x = g$x0[nrow(g)] + 0.01)
    ok1 <- identical(rv$sel, target)
    hits <- vapply(seq_len(nrow(g)), function(k) { session$setInputs(leaf_click_x = g$x0[k] + 0.999 * g$pct[k]); identical(rv$sel, g$leaf[k]) }, logical(1))
    chk("AT10", "a click is mapped by x position to the column under it (server)", ok1 && all(hits), paste("selected", rv$sel, "; per column", paste(hits, collapse = ",")))
    s0 <- .Random.seed; invisible(output$leaf_plot); chk("AT10", "the jitter/plot code leaves the global random stream untouched", identical(s0, .Random.seed))
  })
})

# ---- QA B3: LogWorth adjustment for nominal X with more than 12 levels (null simulation) ----
try_chk("AT5", "30-level noise nominal X: LogWorth >= 2 in under 5% of runs", {
  hits <- 0; R <- 200; lw <- numeric(R)
  for (r in seq_len(R)) {
    set.seed(1000 + r)
    df <- data.frame(y = sample(c("No", "Yes"), 600, TRUE), x = sample(sprintf("L%02d", 1:30), 600, TRUE), stringsAsFactors = FALSE)
    spec <- detect_column_types(df); spec$assigned[spec$column == "x"] <- "Nominal"; spec$role[spec$column == "x"] <- "X"
    pr <- prepare_model_data(df, spec, "y"); cx <- make_ctx(pr)
    sp <- best_split_var(cx, seq_len(nrow(pr$data)), "x"); lw[r] <- if (is.null(sp)) 0 else sp$logworth
  }
  share <- mean(lw >= 2)
  chk("AT5", "30-level noise nominal X: LogWorth >= 2 in under 5% of 200 null runs (m = 2^(L-1)-1)", share < 0.05, sprintf("%.1f%% of runs; median LogWorth %.2f", 100 * share, stats::median(lw)))
})

# ---- QA S2/S3/S6/m5 ----
try_chk("AT15", "QA fixes", {
  pp <- prep_for(D("penguins.csv"), "species"); s <- split3(pp)
  tvp <- fit_tree_vars_model(pp, s$tr, c("bill_len", "flipper_len", "island"))
  chk("AT15", "multinomial quasi-separation shows a visible notice", any(grepl("separation", tvp$notices)), paste(tvp$notices, collapse = " "))
  chk("AT15", "no approximate-weights note on non-separated fits (IBM logistic; concrete OLS)", !isTRUE(TVS$logit$approx_weights) && !(WEIGHTS_APPROX_NOTE %in% TVS$logit$notices) &&
      { pcn <- prep_for(D("concrete.csv"), "strength"); sco <- split3(pcn); to <- fit_tree_vars_model(pcn, sco$tr, c("cement", "age", "water")); !isTRUE(to$approx_weights) && !(WEIGHTS_APPROX_NOTE %in% to$notices) }, paste(TVS$logit$notices, collapse = " "))
  chk("AT15", "separation: Tab 6 notice says the relative weights are approximate", isTRUE(tvp$approx_weights) && WEIGHTS_APPROX_NOTE %in% tvp$notices &&
      WEIGHTS_APPROX_NOTE == "The relative weights are approximate: treat differences of less than about 1 percentage point between bars as noise.", paste(tvp$notices, collapse = " "))
  suppressMessages(library(plotly))
  shiny::testServer(app_server, {
    session$setInputs(sample = "penguins", load_sample = 1, lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5)
    session$setInputs(y_var = "species")
    fit_tv(c("bill_len", "flipper_len", "island")); session$flushReact()
    ttl <- jsonlite::fromJSON(output$weights_plot)$x$layout$title$text
    chk("AT15", "separation: weights chart title ends with '(approximate: separation)' (server render)", grepl("(approximate: separation)", ttl, fixed = TRUE), ttl)
  })
  v2 <- c("bill_dep", "body_mass", "sex"); ta <- fit_tree_vars_model(pp, s$tr, v2); tb <- fit_tree_vars_model(pp, s$tr, rev(v2))
  d2 <- model_frame_tv(pp, s$tr, v2, NULL)
  m <- nnet::multinom(species ~ ., data = d2, trace = FALSE, maxit = 20000, reltol = 1e-14, abstol = 1e-14); m0 <- nnet::multinom(species ~ 1, data = d2, trace = FALSE)
  mcf <- 1 - as.numeric(stats::logLik(m)) / as.numeric(stats::logLik(m0))
  chk("AT13", "multinomial McFadden matches a tightly converged independent fit and does not depend on term order (1e-6)", abs(ta$total - mcf) < 1e-6 && abs(ta$total - tb$total) < 1e-6, sprintf("app %.9f vs %.9f; reversed order diff %.1e", ta$total, mcf, ta$total - tb$total))
  set.seed(7); df <- data.frame(y = character(600), x = sample(sprintf("L%02d", 1:30), 600, TRUE), stringsAsFactors = FALSE)
  df$y <- ifelse(stats::runif(600) < ifelse(df$x %in% sprintf("L%02d", 1:15), 0.7, 0.3), "Yes", "No")
  spec <- detect_column_types(df); spec$assigned[spec$column == "x"] <- "Nominal"; spec$role[spec$column == "x"] <- "X"
  prs <- prepare_model_data(df, spec, "y"); sps <- best_split_var(make_ctx(prs), seq_len(600), "x")
  chk("AT5", "30-level nominal X with a real effect still reaches LogWorth >= 2", !is.null(sps) && sps$logworth >= 2, sprintf("LogWorth %.2f", if (is.null(sps)) NA else sps$logworth))
  nmiss <- sum(!stats::complete.cases(pp$data[s$tr, c("species", "bill_len", "flipper_len", "island")]))
  chk("AT16", "Tab 6 notice when Training rows with missing values are left out", nmiss == 0 || any(grepl("missing values in the model variables were left out", tvp$notices)), sprintf("%d rows dropped; %s", nmiss, paste(tvp$notices, collapse = " ")))
  chk("AT22", "Flag and Level headers are mapped; unmapped headers get a key outside the glossary", col_key("Flag") == "small_n" && col_key("Level") == "level" && col_key("NoSuchHeader") == "unmapped" && !("unmapped" %in% GLOSSARY$key) && "separation" %in% GLOSSARY$key)
  chk("AT22", "plain metric labels", metric_label("RSquare", TRUE) == "R-square (entropy)" && metric_label("BalancedAccuracy") == "Balanced accuracy" && metric_label("LogLoss") == "Log-loss" && all(vapply(c("R-square (entropy)", "Balanced accuracy", "Log-loss", "Misclassification rate"), col_key, "") %in% GLOSSARY$key))
  chk("AT16", "small-group wording 'Very small group, results unreliable'", startsWith(gloss("small_n"), "Very small group, results unreliable"))
  df <- data.frame(y = rep(1:25, 8), x = rnorm(200)); spec <- detect_column_types(df); spec$assigned[spec$column == "y"] <- "Ordinal"
  e <- tryCatch(prepare_model_data(df, spec, "y"), error = function(e) e)
  chk("AT2", "Ordinal Y above 20 classes is blocked like Nominal", inherits(e, "prep_error") || inherits(e, "error"), class(e)[1])
})

# ---- AT24 hierarchical regression (full data) ----
try_chk("AT24", "hierarchical regression", {
  pc <- prep_for(D("concrete.csv"), "strength")
  r <- hier_fit(pc, list(c("cement", "water"), "age", c("slag", "fly_ash"))); d <- r$data
  m0 <- lm(strength ~ 1, d); m1 <- lm(strength ~ cement + water, d); m2 <- update(m1, . ~ . + age); m3 <- update(m2, . ~ . + slag + fly_ash)
  a <- do.call(rbind, lapply(list(list(m0, m1), list(m1, m2), list(m2, m3)), function(z) as.data.frame(anova(z[[1]], z[[2]]))[2, ]))   # each step vs the step before
  a <- rbind(NA, a); r2 <- c(summary(m1)$r.squared, summary(m2)$r.squared, summary(m3)$r.squared)
  chk("AT24", "OLS: F change, df and p match anova() for every step (1e-10)", max(abs(r$steps$`F change` - a$F[-1]), abs(r$steps$`p (change)` - a$`Pr(>F)`[-1]) / pmax(a$`Pr(>F)`[-1], 1e-300)) < 1e-10 && all(r$steps$df1 == a$Df[-1]) && all(r$steps$df2 == a$Res.Df[-1]),
      paste(signif(r$steps$`F change`, 6), collapse = " "))
  hand <- ((sum(resid(m1)^2) - sum(resid(m2)^2)) / 1) / (sum(resid(m2)^2) / m2$df.residual)
  chk("AT24", "OLS: step-2 F change equals the hand formula ((RSS1-RSS2)/df1)/(RSS2/df2)", abs(hand - r$steps$`F change`[2]) < 1e-9, sprintf("%.6f vs %.6f", hand, r$steps$`F change`[2]))
  chk("AT24", "OLS: R-square, adjusted R-square and R-square change match summary(lm)", max(abs(r$steps$`R-square` - r2), abs(r$steps$`R-square change` - diff(c(0, r2))), abs(r$steps$`Adj. R-square`[3] - summary(m3)$adj.r.squared)) < 1e-12)
  chk("AT24", "OLS: step-1 F change equals the overall F of the block-1 model", abs(r$steps$`F change`[1] - summary(m1)$fstatistic[["value"]]) < 1e-9)
  chk("AT24", "OLS: coefficient table per step equals coef(summary(lm))", length(r$coefs) == 3 && max(abs(r$coefs[[3]]$Estimate - coef(m3))) < 1e-12 && max(abs(r$coefs[[2]]$SE - coef(summary(m2))[, 2])) < 1e-12)
  chk("AT24", "verdict in plain language (explains N% more, is significant)", grepl("^Step 2: adding age explains 14.2% more of the variation in strength and is statistically significant", r$verdicts[2]), r$verdicts[2])
  pi <- prep_for(IBM, "MonthlyIncome")
  ri <- hier_fit(pi, list(c("TotalWorkingYears", "Age"), "Gender", "Department")); di <- ri$data
  mi <- list(lm(MonthlyIncome ~ TotalWorkingYears + Age, di), lm(MonthlyIncome ~ TotalWorkingYears + Age + Gender, di), lm(MonthlyIncome ~ TotalWorkingYears + Age + Gender + Department, di))
  ai <- rbind(NA, as.data.frame(anova(mi[[1]], mi[[2]]))[2, ], as.data.frame(anova(mi[[2]], mi[[3]]))[2, ])
  chk("AT24", "OLS with category blocks (salary ~ controls, then gender): df1 = levels - 1 and F matches anova()", all(ri$steps$df1[2:3] == c(1, 2)) && max(abs(ri$steps$`F change`[2:3] - ai$F[-1])) < 1e-9,
      paste(ri$verdicts[2]))
  chk("AT24", "a non-significant block is called not significant", grepl("is not statistically significant", ri$verdicts[2]) == (ri$steps$`p (change)`[2] >= 0.05), sprintf("p = %.3f", ri$steps$`p (change)`[2]))
  pa <- prep_for(IBM, "Attrition"); ra <- hier_fit(pa, list(c("Age", "MonthlyIncome"), "OverTime", "JobRole"), event = "Yes"); da <- ra$data
  g0 <- glm(Attrition ~ 1, binomial, da); g1 <- glm(Attrition ~ Age + MonthlyIncome, binomial, da); g2 <- update(g1, . ~ . + OverTime); g3 <- update(g2, . ~ . + JobRole)
  lt <- anova(g0, g1, g2, g3, test = "Chisq"); ll <- sapply(list(g0, g1, g2, g3), function(m) as.numeric(logLik(m)))
  nag <- (1 - exp((2 / nrow(da)) * (ll[1] - ll[-1]))) / (1 - exp((2 / nrow(da)) * ll[1]))
  chk("AT24", "logistic: LR chi-square, df and p match anova(glm, test = 'Chisq')", max(abs(ra$steps$`LR chi-square` - lt$Deviance[-1])) < 1e-8 && all(ra$steps$df == lt$Df[-1]) && max(abs(ra$steps$`p (change)` - lt$`Pr(>Chi)`[-1]) / lt$`Pr(>Chi)`[-1]) < 1e-6,
      paste(signif(ra$steps$`LR chi-square`, 6), collapse = " "))
  chk("AT24", "logistic: McFadden, McFadden change and Nagelkerke match the hand formulas", max(abs(ra$steps$McFadden - (1 - ll[-1] / ll[1])), abs(ra$steps$`McFadden change` - diff(1 - ll / ll[1])), abs(ra$steps$Nagelkerke - nag)) < 1e-10)
  pp <- prep_for(D("penguins.csv"), "species"); rp <- hier_fit(pp, list("bill_len", "island")); dp <- rp$data
  n1 <- nnet::multinom(species ~ bill_len, dp, trace = FALSE, maxit = 5000, reltol = 1e-14, abstol = 1e-14); n2 <- nnet::multinom(species ~ bill_len + island, dp, trace = FALSE, maxit = 5000, reltol = 1e-14, abstol = 1e-14)
  lrp <- 2 * (as.numeric(logLik(n2)) - as.numeric(logLik(n1)))
  chk("AT24", "multinomial: LR chi-square matches independent multinom fits (1e-4) with df = (classes - 1) x new terms", abs(rp$steps$`LR chi-square`[2] - lrp) < 1e-4 && rp$steps$df[2] == 4, sprintf("%.6f vs %.6f", rp$steps$`LR chi-square`[2], lrp))
  pe <- prep_for(D("edge_cases.csv"), "churned"); re <- hier_fit(pe, list("tenure", c("usage_share", "spend")))
  cc_all <- sum(stats::complete.cases(pe$data[, c("churned", "tenure", "usage_share", "spend")]))
  chk("AT24", "same listwise sample at every step (complete cases on Y and all block variables); per-step complete cases shown", all(re$steps$`n used` == cc_all) && re$steps$`Complete cases`[1] >= cc_all && any(grepl("same", re$notes)),
      sprintf("n used %d; complete cases %s", cc_all, paste(re$steps$`Complete cases`, collapse = "/")))
  rb <- hier_fit(pc, list("cement", "water", "age", "slag", "fly_ash", "superplasticizer", "coarse_aggregate", c("fine_aggregate", "cement")))
  chk("AT24", "unlimited blocks (8 here); a variable repeated in a later block is dropped with a note", nrow(rb$steps) == 8 && any(grepl("already entered", rb$notes)), paste(nrow(rb$steps), "steps"))
  rs <- hier_fit(prepare_model_data(pc$data[1:25, ], detect_column_types(pc$data[1:25, ]), "strength"), list("cement", "age"))
  chk("AT24", "n<30 gives the 'Very small group, results unreliable' notice", any(grepl("Very small group, results unreliable", rs$notes)))
  pe2 <- prep_for(IBM, "Attrition"); sm <- pe2; sm$data <- sm$data[1:150, ]
  rv2 <- hier_fit(sm, list(c("Age", "MonthlyIncome"), "JobRole"))
  chk("AT24", "low events per variable gives a warning", any(grepl("events per variable", rv2$warnings)), paste(rv2$warnings, collapse = " "))
  chk("AT24", "no interaction terms: only main effects enter the models", !any(grepl(":", unlist(lapply(r$coefs, function(x) x$Term)))) && !any(grepl("interact", names(formals(hier_fit)))))
})

# ---- v1.1 polish: number formatting, separation flags, heatmap contrast ----
try_chk("AT24", "v1.1 polish", {
  enot <- function(df) any(grepl("[0-9]e[-+]?[0-9]", unlist(lapply(df, as.character)), ignore.case = TRUE))
  pa <- prep_for(IBM, "Attrition"); ra <- hier_fit(pa, list(c("Age", "MonthlyIncome"), "JobRole"), event = "Yes")
  pm <- prep_for(IBM, "MonthlyIncome"); rm_ <- hier_fit(pm, list(c("TotalWorkingYears", "Age"), "Gender"))
  pp <- prep_for(D("penguins.csv"), "species"); rp <- hier_fit(pp, list("bill_len", "island"))
  tabs <- c(list(hier_steps_display(ra), hier_steps_display(rm_), hier_steps_display(rp)), lapply(1:2, function(k) hier_coef_display(ra, k)), lapply(1:2, function(k) hier_coef_display(rm_, k)),
            lapply(1:2, function(k) hier_coef_display(rp, k)), list(cramers_display(cramers_table(pa$data, c("Attrition", "OverTime", "JobRole", "Gender"))), missing_display(missing_summary(pa$data, names(pa$data)))))
  chk("AT24", "no e-notation in any hierarchical or EDA table (steps, LR / F change, coefficients, Cramer's V, missing)", !any(vapply(tabs, enot, logical(1))))
  cd <- hier_coef_display(rm_, 2); pv <- hier_coef_display(ra, 2)$p
  chk("AT24", "p shown as '< 0.001' below 0.001 and with 3 decimals otherwise; estimates with 3 significant digits", all(grepl("^(< 0\\.001|[01]\\.[0-9]{3})$", pv)) && any(pv == "< 0.001") &&
      fmt_est(0.00004713) == "0.0000471" && fmt_est(-1.600741) == "-1.60" && fmt_est(1234.6) == "1,235" && fmt_p(0.0004) == "< 0.001", paste(head(pv, 4), collapse = " "))
  cp <- hier_coef_display(rp, 2); un <- rp$coefs[[2]]$Unreliable
  chk("AT24", "separation: affected coefficient rows flagged 'Unreliable: groups perfectly separated' (islandTorgersen included), intercepts never", any(un) && !is.null(cp$Note) &&
      all(cp$Note[un] == "Unreliable: groups perfectly separated") && any(grepl("islandTorgersen", cp$Term[un])) && !any(grepl("Intercept", cp$Term[un])), paste(cp$Term[un], collapse = ", "))
  chk("AT24", "no separation flags when separation does not fire", is.null(hier_coef_display(ra, 2)$Note) && !any(rp$coefs[[1]]$Unreliable) && "separated_coef" %in% GLOSSARY$key)
  rg <- seq(-1, 1, by = 0.01); tc <- vapply(rg, heat_text_color, "")
  cr_ <- vapply(seq_along(rg), function(i) contrast_ratio(rel_lum(heat_rgb(rg[i])), if (tc[i] == "#FFFFFF") 1 else 0), numeric(1))
  chk("AT25", "heatmap text colour by luminance: white on dark cells (navy end), black on light cells, WCAG-AA (>= 4.5:1) on every cell, both signs incl. the #7A8088 end", tc[rg == 1] == "#FFFFFF" && tc[rg == 0] == "#000000" && min(cr_) >= 4.5 && any(tc[rg < 0] == "#FFFFFF" | tc[rg < 0] == "#000000"),
      sprintf("min contrast %.2f; r=-1 -> %s (%.2f); r=1 -> %s", min(cr_), tc[1], cr_[1], tc[length(tc)]))
  # QA v4 follow-ups
  stp <- hier_steps_display(list(steps = data.frame(Step = 1:2, `R-square change` = c(0.31, 0.00003), `McFadden change` = c(0.2, 0.00002), `p (change)` = c(0.0001, 0.0004), check.names = FALSE)))
  chk("AT24", "rounding: a non-zero R-square / McFadden change is never shown as 0.0000 (shows '< 0.0001') next to a significant p", stp$`R-square change`[2] == "< 0.0001" && stp$`McFadden change`[2] == "< 0.0001" && stp$`p (change)`[2] == "< 0.001" && fmt_chg(0) == "0.0000",
      paste(stp$`R-square change`, collapse = " "))
  ce <- hier_coef_display(rm_, 2)
  chk("AT24", "tiny coefficients keep 3 significant digits (signif-based), e.g. -0.00004713 -> -0.0000471; odds ratios near 1 keep digits", fmt_est(-0.00004713) == "-0.0000471" && fmt_est(0.00005671) == "0.0000567" &&
      !any(grepl("^-?0(\\.0+)?$", c(ce$Estimate, ce$SE))) && fmt_or(0.99997) != "1.00" && fmt_or(exp(-0.00004713)) == "0.9999529" && !any(hier_coef_display(ra, 2)$`Odds ratio` %in% c("1.00", "1")), paste(fmt_or(0.99997), hier_coef_display(ra, 2)$`Odds ratio`[3]))
  trm <- rp$coefs[[2]]$Term
  chk("AT24", "separation greying hits only the separated island dummies in penguins step 2, never bill_len; warning count equals the greyed rows", !any(un[grepl("bill_len", trm)]) && all(un[grepl("islandTorgersen|Gentoo: islandDream", trm)]) &&
      grepl(sprintf(" %d coefficient row", sum(un)), paste(rp$warnings, collapse = " ")), paste(trm[un], collapse = ", "))
  set.seed(7); nn <- 240; g <- sample(c("A", "B", "C"), nn, TRUE); x1 <- rnorm(nn); yy <- ifelse(g == "A", "yes", ifelse(runif(nn) < plogis(0.5 * x1), "yes", "no"))
  tf <- tempfile(fileext = ".csv"); utils::write.csv(data.frame(y = yy, x1 = x1, g = g), tf, row.names = FALSE)
  pl <- prep_for(tf, "y"); rl <- hier_fit(pl, list("x1", "g"), event = "yes"); ul <- rl$coefs[[2]]$FlagNote == SEPARATED_NOTE
  pc <- prep_for(D("concrete.csv"), "strength"); rc <- hier_fit(pc, list(c("cement", "water"), "age", c("slag", "fly_ash", "superplasticizer")))
  chk("AT24", "planted perfect predictor (logistic): its dummies are greyed, x1 is not; non-separated fits (IBM logistic, Concrete OLS) grey nothing", any(ul) && all(grepl("^g", rl$coefs[[2]]$Term[ul])) && !ul[rl$coefs[[2]]$Term == "x1"] &&
      is.null(hier_coef_display(ra, 1)$Note) && is.null(hier_coef_display(ra, 2)$Note) && all(vapply(1:3, function(k) is.null(hier_coef_display(rc, k)$Note), logical(1))), paste(rl$coefs[[2]]$Term[ul], collapse = ", "))
  # R1: level columns and odds ratios never show a zero for a non-zero value
  dd <- utils::read.csv(D("diamonds_5k.csv")); set.seed(2); z <- stats::rnorm(nrow(dd)); z <- stats::residuals(stats::lm(z ~ dd$price)); dd$noise <- z / stats::sd(z) + 0.004 * as.numeric(scale(dd$price))
  tfd <- tempfile(fileext = ".csv"); utils::write.csv(dd, tfd, row.names = FALSE); pdn <- prep_for(tfd, "price"); rdn <- hier_fit(pdn, list("noise", "carat")); sdn <- hier_steps_display(rdn)
  r2 <- rdn$steps$`R-square`[1]
  chk("AT24", "R1: R-square / Adj. R-square / McFadden / Nagelkerke show '< 0.0001' for non-zero values below 0.0001 (diamonds noise block), never 0.0000; tiny negative changes show 0.0000; fmt_est never prints all zeros",
      r2 > 0 && r2 < 5e-5 && sdn$`R-square`[1] == "< 0.0001" && sdn$`R-square change`[1] == "< 0.0001" && !any(unlist(lapply(c(list(sdn), lapply(list(ra, rp, rm_), hier_steps_display)), function(df) unlist(df[grepl("square|McFadden|Nagelkerke", names(df))]))) %in% c("0.0000", "-0.0000")) &&
      fmt_chg(-1e-9) == "0.0000" && !grepl("^-?0(\\.0+)?$", fmt_est(1e-13)) && hier_steps_display(list(steps = data.frame(McFadden = 3e-6, Nagelkerke = 2e-6)))$McFadden == "< 0.0001",
      sprintf("R2 = %.2e shown as '%s'", r2, sdn$`R-square`[1]))
  orp <- cp$`Odds ratio`
  chk("AT24", "R1: odds ratios below 0.001 show '< 0.001' (penguins intercepts), above 1000 show '> 1000', never '0.00'", all(orp[grepl("Intercept", cp$Term)] == "< 0.001") && !any(orp %in% c("0.00", "0.000", "0")) &&
      fmt_or(0.0004) == "< 0.001" && fmt_or(2e5) == "> 1000" && fmt_or(0.0012) == "0.00120" && fmt_or(3.95) == "3.95" && fmt_or(0.99997) == "0.9999700", paste(orp, collapse = " "))
  # R2: scale-free separation flags
  pm2 <- pp; pm2$data$bill_len <- pm2$data$bill_len / 1000; rpm <- hier_fit(pm2, list("bill_len", "island")); fm <- rpm$coefs[[2]]
  chk("AT24", "R2: scale-free flag: bill_len in metres is never greyed, the island terms still are (same as in mm)", !any(fm$Unreliable[grepl("bill_len", fm$Term)]) && all(fm$FlagNote[grepl("island", fm$Term)] == SEPARATED_NOTE) &&
      identical(fm$Unreliable, rp$coefs[[2]]$Unreliable), paste(fm$Term[fm$Unreliable], collapse = ", "))
  dl <- utils::read.csv(IBM); dl$Leak <- ifelse(dl$Attrition == "Yes", "B", "A"); tfl <- tempfile(fileext = ".csv"); utils::write.csv(dl, tfl, row.names = FALSE)
  rlk <- hier_fit(prep_for(tfl, "Attrition"), list(c("Age", "OverTime"), "Leak"), event = "Yes"); fl2 <- stats::setNames(rlk$coefs[[2]]$FlagNote, rlk$coefs[[2]]$Term)
  chk("AT24", "m13: planted Leak = Attrition: LeakB is 'separated'; Age and OverTimeYes (SE inflated) are 'unstable', not 'separated'; glossary entry", fl2[["LeakB"]] == SEPARATED_NOTE && fl2[["Age"]] == UNSTABLE_NOTE &&
      fl2[["OverTimeYes"]] == UNSTABLE_NOTE && fl2[["(Intercept)"]] == "" && any(GLOSSARY$key == "unstable_coef") && grepl("3 coefficient row", paste(rlk$warnings, collapse = " ")), paste(names(fl2), fl2, sep = "=", collapse = "; "))
  chk("AT24", "S3: a multiple-testing caveat appears with 3+ steps (not with 2), and in the p (change) glossary", MULTI_TEST_NOTE %in% rc$notes && !(MULTI_TEST_NOTE %in% ra$notes) && grepl("arise by chance", gloss("p_change")))
  chk("AT24", "m3/m5/m11: McFadden verdict says 'raises McFadden pseudo-R-square by'; coefficient glossary says association; header 'Odds ratio'", grepl("raises McFadden pseudo-R-square by 0\\.[0-9]{3}", ra$verdicts[2]) && grepl("association", gloss("hier_coef")) &&
      "Odds ratio" %in% names(hier_coef_display(ra, 2)) && col_key("Odds ratio") == "odds_ratio", ra$verdicts[2])
  chk("AT24", "'Unreliable' has a glossary entry (and the full row note too)", any(GLOSSARY$term == "Unreliable") && any(GLOSSARY$term == SEPARATED_NOTE))
  pe <- prep_for(D("edge_cases.csv"), "churned"); ml <- missing_y_line(pe$dropped_missing_y, nrow(pe$data), pe$y)
  chk("AT25", "S2: the missing summary states that rows with a missing Y are excluded (edge_cases: 15 of 600)", pe$dropped_missing_y == 15 && grepl("^15 row\\(s\\) with a missing Y \\(churned\\) are not included \\(the file has 600 rows\\)", ml) && is.null(missing_y_line(0, 10, "y")), ml)
  sg <- small_groups(pa$data$EducationField)
  chk("AT25", "S1: Explore data flags groups with n<30 (IBM EducationField 'Human Resources', n = 27)", identical(as.numeric(sg[["Human Resources"]]), 27) && all(sg < 30) && grepl("Human Resources \\(n = 27\\)", small_line(sg)), small_line(sg))
  chk("AT25", "m2/m6/m7: df1 notes ordered scores; heatmap glossary says pairwise complete rows; Cramer's V labelled uncorrected", grepl("ordered categories enter as one numeric score", gloss("df1")) && grepl("pairwise complete", gloss("corr_heatmap")) &&
      grepl("Uncorrected", gloss("cramers_v")) && "Cramer's V (uncorrected)" %in% names(cramers_display(cramers_table(pa$data, c("OverTime", "JobRole")))))
})

# ---- AT25 EDA helpers (full data) ----
try_chk("AT25", "EDA", {
  pc <- prep_for(D("concrete.csv"), "strength"); v <- c("strength", "cement", "water", "age", "slag")
  cp <- eda_cor(pc$data, v, "pearson", "sorted"); cs <- eda_cor(pc$data, v, "spearman", "clustered")
  ref <- cor(pc$data[, v]); refs <- cor(pc$data[, v], method = "spearman")
  chk("AT25", "Pearson and Spearman heatmap values equal cor()", max(abs(cp$r - ref[rownames(cp$r), colnames(cp$r)])) < 1e-12 && max(abs(cs$r - refs[rownames(cs$r), colnames(cs$r)])) < 1e-12)
  ma <- rowMeans(abs(cp$r) - diag(length(v)))
  chk("AT25", "sorted order is by mean |r| (high to low); clustered order is a permutation of the variables", !is.unsorted(rev(ma)) && setequal(rownames(cs$r), v), paste(rownames(cp$r), collapse = ","))
  pe <- prep_for(D("edge_cases.csv"), "churned"); e <- pe$data
  ce <- eda_cor(e, c("usage_share", "spend", "tenure"))
  chk("AT25", "heatmap hover n is the pairwise complete count", ce$n["usage_share", "spend"] == sum(!is.na(e$usage_share) & !is.na(e$spend)))
  pa <- prep_for(IBM, "Attrition"); cv <- cramers_v(pa$data$OverTime, pa$data$Attrition)
  tb <- table(pa$data$OverTime, pa$data$Attrition); chi <- suppressWarnings(chisq.test(tb, correct = FALSE))
  chk("AT25", "Cramer's V = sqrt(chi2 / (n (k-1))) and its p match chisq.test", abs(cv$v - sqrt(chi$statistic / sum(tb))) < 1e-12 && abs(cv$p - chi$p.value) < 1e-15, sprintf("V = %.4f", cv$v))
  ms <- missing_summary(e, names(e))
  chk("AT25", "missing-data summary counts equal is.na() and complete rows equal complete.cases()", all(ms$Missing == vapply(ms$Variable, function(z) sum(is.na(e[[z]])), numeric(1))) && attr(ms, "complete_rows") == sum(complete.cases(e)))
  f1 <- eda_filter(pa$data, "OverTime", levels = "Yes"); f2 <- eda_filter(pc$data, "age", range = c(28, 90))
  chk("AT25", "filter keeps the chosen categories or range", all(f1$OverTime == "Yes") && nrow(f1) == sum(pa$data$OverTime == "Yes") && all(f2$age >= 28 & f2$age <= 90))
  ui <- as.character(app_ui())
  chk("AT25", "Hierarchical and EDA tabs have no train/full toggle; no interaction picker", !grepl('id="(hier|eda)_(rows|set|data_set|toggle)"', ui) && !grepl("hier_inter", ui) && grepl('data-value="hier"', ui) && grepl('data-value="eda"', ui))
  suppressMessages(library(plotly))
  testServer(app_server, {
    session$setInputs(sample = "ibm", load_sample = 1, lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5, threshold = 0.5)
    session$setInputs(y_var = "Attrition", event_level = "Yes"); session$setInputs(btn_split = 1); session$setInputs(btn_split = 2)
    p <- prep_ok(); b1 <- hx$hv$sel[[1]]
    chk("AT24", "server: Block 1 defaults to the tree's split variables", setequal(b1, tree_split_vars(rv$tree)), paste(b1, collapse = ","))
    for (i in 1:5) session$setInputs(hier_add = i)
    chk("AT24", "server: Add block has no cap (7 blocks after 5 clicks)", hx$hv$nb == 7L)
    session$setInputs(hier_remove = 1); chk("AT24", "server: Remove last block", hx$hv$nb == 6L)
    session$setInputs(hier_block_1 = b1, hier_block_2 = "Gender", hier_block_3 = NULL); session$setInputs(hier_fit = 1)
    res <- hx$hv$res
    chk("AT24", "server: steps fit on the FULL data (n used = all complete rows, not Training)", !inherits(res, "hier_err") && res$n == nrow(p$data) && res$n > length(sets()$Training), if (inherits(res, "hier_err")) res$msg else paste(res$n, "rows"))
    lbl <- as.character(output$hier_n_label$html)
    chk("AT24", "label reads 'Full data, n = ...'", grepl(sprintf("Full data, n = %s", fmt_n(nrow(p$data))), lbl, fixed = TRUE), lbl)
    session$setInputs(eda_vars = c("Attrition", "Age", "MonthlyIncome", "OverTime"), eda_filter_var = "")
    chk("AT25", "server: EDA uses the full data and labels it", nrow(hx$edf()) == nrow(p$data) && grepl("Full data, n = ", as.character(output$eda_n_label$html), fixed = TRUE))
    session$setInputs(eda_filter_var = "OverTime", eda_filter_levels = "Yes")
    chk("AT25", "server: filter narrows the rows and the label shows both n", nrow(hx$edf()) == sum(p$data$OverTime == "Yes") && grepl("filtered to n = ", as.character(output$eda_n_label$html), fixed = TRUE))
  })
})

# ---- AT26 v1.2 node menu, custom split, lock (engine and server) ----
try_chk("V12", "v1.2 node menu", {
  pi <- prep_for(IBM, "Attrition"); ci <- make_ctx(pi); all_i <- seq_len(nrow(pi$data)); ev <- match("Yes", ci$ylev)
  # custom continuous split vs a manual calculation
  sp <- specific_split(ci, all_i, "Age", cut = 33.7); pv <- split_preview(ci, all_i, sp)
  x <- pi$data$Age; y <- pi$data$Attrition; L <- x < 33.7
  O <- rbind(table(factor(y[L], levels = ci$ylev)), table(factor(y[!L], levels = ci$ylev))); E <- outer(rowSums(O), colSums(O)) / sum(O)
  g2 <- 2 * sum(ifelse(O > 0, O * log(O / E), 0)); lw <- -stats::pchisq(g2, ci$K - 1, lower.tail = FALSE, log.p = TRUE) / log(10)
  chk("V12", "custom continuous split (IBM Age < 33.7): child n, rates, G^2 and LogWorth equal a manual calculation", all(pv$n == rowSums(O)) && sp$nL == sum(L) &&
      isTRUE(all.equal(pv[[paste0("Rate ", ci$ylev[ev])]], unname(O[, ev] / rowSums(O)), tolerance = 1e-12)) && isTRUE(all.equal(sp$stat, g2, tolerance = 1e-10)) && isTRUE(all.equal(sp$logworth, lw, tolerance = 1e-10)),
      sprintf("n %d/%d; G2 %.6f vs %.6f; LogWorth %.6f vs %.6f", pv$n[1], pv$n[2], sp$stat, g2, sp$logworth, lw))
  # custom nominal grouping vs manual
  jl <- c("Sales Representative", "Laboratory Technician", "Human Resources"); spn <- specific_split(ci, all_i, "JobRole", left_levels = jl); pvn <- split_preview(ci, all_i, spn)
  Ln <- as.character(pi$data$JobRole) %in% jl; On <- rbind(table(factor(y[Ln], levels = ci$ylev)), table(factor(y[!Ln], levels = ci$ylev))); En <- outer(rowSums(On), colSums(On)) / sum(On)
  g2n <- 2 * sum(ifelse(On > 0, On * log(On / En), 0))
  chk("V12", "custom nominal grouping (JobRole left group of 3 levels): child n, rates and G^2 equal a manual calculation", all(pvn$n == rowSums(On)) && isTRUE(all.equal(spn$stat, g2n, tolerance = 1e-10)) &&
      isTRUE(all.equal(pvn[[paste0("Rate ", ci$ylev[ev])]], unname(On[, ev] / rowSums(On)), tolerance = 1e-12)), sprintf("G2 %.6f vs %.6f", spn$stat, g2n))
  # regression: custom cut vs manual SS / LogWorth and means
  pc2 <- prep_for(D("concrete.csv"), "strength"); cc <- make_ctx(pc2); all_c <- seq_len(nrow(pc2$data)); yc <- pc2$data$strength; xc <- pc2$data$water
  spc <- specific_split(cc, all_c, "water", cut = 180); pvc <- split_preview(cc, all_c, spc); Lc <- xc < 180
  ssr <- sum((yc - mean(yc))^2) - sum((yc[Lc] - mean(yc[Lc]))^2) - sum((yc[!Lc] - mean(yc[!Lc]))^2); Fv <- ssr / ((sum((yc - mean(yc))^2) - ssr) / (length(yc) - 2))
  lwc <- -stats::pf(Fv, 1, length(yc) - 2, lower.tail = FALSE, log.p = TRUE) / log(10)
  chk("V12", "custom regression cut (Concrete water < 180): child n, means, SS and LogWorth equal a manual calculation", all(pvc$n == c(sum(Lc), sum(!Lc))) && isTRUE(all.equal(pvc$Mean, c(mean(yc[Lc]), mean(yc[!Lc])), tolerance = 1e-12)) &&
      isTRUE(all.equal(spc$stat, ssr, tolerance = 1e-9)) && isTRUE(all.equal(spc$logworth, lwc, tolerance = 1e-9)), sprintf("SS %.4f vs %.4f", spc$stat, ssr))
  # menu candidates: sorted by LogWorth; a forced non-best split equals rpart with the same rule
  mc <- menu_candidates(cc, all_c)
  chk("V12", "menu candidates are sorted from most to least significant (LogWorth) and show type, best split, LogWorth, SS and child n", !is.unsorted(rev(mc$table$LogWorth)) && all(c("Variable", "Type", "Best split", "LogWorth", "SS", "n_left", "n_right") %in% names(mc$table)), paste(utils::head(mc$table$Variable, 3), collapse = " > "))
  v2 <- mc$table$Variable[3]; sp2 <- mc$splits[[v2]]; t2 <- apply_split(new_tree(cc, all_c), cc, "1", sp2)
  ind <- goes_left(sp2, cc$X[[v2]])$left; dfr <- data.frame(y = yc, g = factor(ifelse(ind, "L", "R")))
  rp <- rpart::rpart(y ~ g, data = dfr, method = "anova", control = rpart::rpart.control(maxdepth = 1, cp = 0, minsplit = 2, minbucket = 1, xval = 0))
  fr <- rp$frame[rp$frame$var == "<leaf>", ]; lf <- rp$where; mL <- mean(yc[ind]); rpL <- fr$yval[abs(fr$yval - mL) < 1e-9]
  chk("V12", sprintf("forced non-best split (3rd candidate, %s) matches a single-split rpart on the same rule (child n, means, SS)", v2), nrow(fr) == 2 && length(rpL) == 1 &&
      setequal(fr$n, c(t2$nodes[["2"]]$summary$n, t2$nodes[["3"]]$summary$n)) && isTRUE(all.equal(sort(fr$yval), sort(c(t2$nodes[["2"]]$summary$mean, t2$nodes[["3"]]$summary$mean)), tolerance = 1e-10)) &&
      isTRUE(all.equal(rp$frame$dev[1] - sum(fr$dev), sp2$stat, tolerance = 1e-8)), sprintf("rpart n %s; SS %.4f vs %.4f", paste(fr$n, collapse = "/"), rp$frame$dev[1] - sum(fr$dev), sp2$stat))
  # classification forced split vs rpart (class counts)
  spg <- best_split_var(ci, all_i, "Gender"); tg <- apply_split(new_tree(ci, all_i), ci, "1", spg); indg <- goes_left(spg, ci$X[["Gender"]])$left
  rpg <- rpart::rpart(y ~ g, data = data.frame(y = y, g = factor(ifelse(indg, "L", "R"))), method = "class", control = rpart::rpart.control(maxdepth = 1, cp = -1, minsplit = 2, minbucket = 1, xval = 0))
  frg <- rpg$frame[rpg$frame$var == "<leaf>", ]; cnt_rp <- frg$yval2[, 2:(1 + ci$K)]
  chk("V12", "forced non-best classification split (Gender) matches a single-split rpart (class counts per child)", all(apply(cnt_rp, 1, function(r) any(vapply(c("2", "3"), function(k) all(tg$nodes[[k]]$summary$counts == r), logical(1))))), paste(apply(cnt_rp, 1, paste, collapse = "/"), collapse = " | "))
  # validation stats follow a forced split the same way as any split
  Pv <- make_partition(pc2$data$strength, "regression", train = 0.6, valid = 0.2, test = 0.2); trn <- which(Pv == "Training"); vld <- which(Pv == "Validation")
  if (!length(vld)) vld <- which(Pv != "Training")
  tv <- apply_split(new_tree(cc, trn), cc, "1", specific_split(cc, trn, "water", cut = 180)); pr <- predict_tree(tv, cc, rows = vld)
  manual <- ifelse(xc[vld] < 180, mean(yc[trn][xc[trn] < 180]), mean(yc[trn][xc[trn] >= 180]))
  chk("V12", "validation/test rows follow a forced custom split exactly like any split (predictions equal the Training child means by rule)", isTRUE(all.equal(as.numeric(if (is.list(pr)) pr$pred else pr), manual, tolerance = 1e-10)))
  # lock blocks Go (and keeps a locked node's own subtree)
  t0 <- apply_split(new_tree(cc, trn), cc, "1", best_split_var(cc, trn, "cement")); gA <- tree_go(cc, trn, vld, current = t0)
  t0l <- t0; t0l$nodes[["2"]]$locked <- TRUE; gB <- tree_go(cc, trn, vld, current = t0l)
  t1 <- apply_split(t0, cc, "2", best_split_var(cc, t0$nodes[["2"]]$rows, "age")); t1$nodes[["2"]]$locked <- TRUE; gC <- tree_go(cc, trn, vld, current = t1)
  kidsC <- descendants(gC$tree, "2")
  chk("V12", "lock blocks Go: a locked leaf is never split; a locked internal node keeps exactly its own subtree; Split skips frozen nodes", length(descendants(gA$tree, "2")) > 0 && is.null(gB$tree$nodes[["2"]]$split) &&
      setequal(kidsC, c("4", "5")) && identical(gC$tree$nodes[["2"]]$split$var, "age") && node_frozen(gC$tree, "4") && is.null(leaf_best(gC$tree, cc, "4")),
      sprintf("unlocked Go: %d nodes under 2; locked: %d; locked subtree: %s", length(descendants(gA$tree, "2")), length(descendants(gB$tree, "2")), paste(kidsC, collapse = ",")))
  # v1.1.1 S4: a very strong, well-estimated numeric predictor is not called separated
  set.seed(11); nn <- 3000; xs <- stats::rnorm(nn); ys <- ifelse(stats::runif(nn) < stats::plogis(-1 + 12 * xs), "yes", "no"); gs <- sample(c("a", "b", "c"), nn, TRUE)
  tfs <- tempfile(fileext = ".csv"); utils::write.csv(data.frame(y = ys, x = xs, g = gs), tfs, row.names = FALSE); rs <- hier_fit(prep_for(tfs, "y"), list("x", "g"), event = "yes")
  ovl <- max(xs[ys == "no"]) > min(xs[ys == "yes"])
  chk("AT24", "S4: a 12 log-odds/SD predictor (not separated, z large) is not flagged; the warning says 'possible separation, or a very strong predictor'", ovl && !any(rs$coefs[[1]]$Unreliable) && !any(rs$coefs[[2]]$Unreliable[rs$coefs[[2]]$Term == "x"]) &&
      (length(rs$warnings) == 0 || all(grepl("or a very strong predictor", rs$warnings[grepl("probability near 1", rs$warnings)]))), paste(rs$warnings, collapse = " | "))
  chk("AT25", "m17: heatmap labels never show -0.00", heat_label(-0.003) == "0.00" && heat_label(0.004) == "0.00" && heat_label(-0.006) == "-0.01" && heat_label(0.5) == "0.50")
})
testServer(app_server, {
  session$setInputs(sample = "ibm", load_sample = 1, lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5, threshold = 0.5)
  session$setInputs(y_var = "Attrition", event_level = "Yes", btn_reset = 1)
  session$setInputs(ctx_node = list(id = "1", nonce = 1)); html <- as.character(output$node_menu_ui$html)
  mc <- menu_candidates(ctx(), rv$tree$nodes[["1"]]$rows); third <- mc$table$Variable[3]
  chk("V12", "server: right-click/long-press input opens the menu for that node (root) with every candidate, top first", rv$menu_node == "1" && grepl(sprintf('data-var="%s"', mc$table$Variable[1]), html, fixed = TRUE) &&
      regexpr(sprintf('data-var="%s"', mc$table$Variable[1]), html) < regexpr(sprintf('data-var="%s"', third), html) && grepl("Show node details", html) && grepl("Prune below", html))
  session$setInputs(menu_split = list(node = "1", var = third, nonce = 1))
  chk("V12", "server: clicking a non-top variable in the menu splits the node on that variable's best split", identical(rv$tree$nodes[["1"]]$split$var, third) && isTRUE(all.equal(rv$tree$nodes[["1"]]$split$stat, mc$splits[[third]]$stat)), third)
  session$setInputs(menu_custom = list(node = "2", var = "JobRole", nonce = 1), ss_var = "JobRole")
  session$setInputs(ss_levels = c("Sales Representative", "Human Resources")); session$setInputs(ss_toggle = list(level = "Laboratory Technician", nonce = 1)); session$setInputs(ss_apply = 1)
  spn <- rv$tree$nodes[["2"]]$split
  chk("V12", "server: custom nominal split from the menu (Left/Right groups with move buttons) is applied to that node", identical(spn$var, "JobRole") && setequal(spn$left_levels, c("Sales Representative", "Human Resources", "Laboratory Technician")))
  session$setInputs(menu_custom = list(node = "3", var = "Age", nonce = 2), ss_var = "Age"); session$setInputs(ss_cut_slider = 41.5); session$setInputs(ss_apply = 2)
  chk("V12", "server: custom continuous split via the draggable cut point is applied (cut 41.5)", identical(rv$tree$nodes[["3"]]$split$var, "Age") && rv$tree$nodes[["3"]]$split$cut == 41.5)
  session$setInputs(menu_action = list(node = "2", act = "prune_below", nonce = 1))
  chk("V12", "server: Prune below from the menu removes the node's subtree", is.null(rv$tree$nodes[["2"]]$split) && !("4" %in% names(rv$tree$nodes)) && !is.null(rv$tree$nodes[["3"]]$split))
  session$setInputs(menu_action = list(node = "2", act = "lock", nonce = 2)); session$setInputs(menu_split = list(node = "2", var = "Age", nonce = 2))
  chk("V12", "server: Lock from the menu locks the node, shows the lock icon, and blocks splitting it", isTRUE(rv$tree$nodes[["2"]]$locked) && is.null(rv$tree$nodes[["2"]]$split) && grepl("lockico", as.character(output$tree_html$html)))
  session$setInputs(btn_go = 1)
  chk("V12", "server: Go after a menu lock does not grow the locked node", "2" %in% names(rv$tree$nodes) && is.null(rv$tree$nodes[["2"]]$split))
})

# ---- AT27 v1.2.1: manual splits through Go, separation rule, icons, custom-split minimum size, two LogWorths, prune confirmation ----
try_chk("V122", "v1.2.1 engine", {
  pc3 <- prep_for(D("concrete.csv"), "strength"); c3 <- make_ctx(pc3)
  P3 <- make_partition(pc3$data$strength, "regression", train = 0.6, valid = 0.2, test = 0.2); tr3 <- which(P3 == "Training"); va3 <- which(P3 == "Validation")
  u0 <- apply_split(new_tree(c3, tr3), c3, "1", best_split_var(c3, tr3, "cement"))
  u1 <- apply_split(u0, c3, "2", specific_split(c3, u0$nodes[["2"]]$rows, "water", cut = 180))
  sa <- best_split_var(c3, u1$nodes[["3"]]$rows, "age"); sa$user <- TRUE; u2 <- apply_split(u1, c3, "3", sa)
  for (mode in c("validation", "cv")) {
    g <- if (mode == "validation") tree_go(c3, tr3, va3, current = u2) else tree_go(c3, tr3, current = u2, k = 5, seed = 3)
    gt <- g$tree; below2 <- setdiff(descendants(gt, "2"), c("4", "5")); below3 <- setdiff(descendants(gt, "3"), c("6", "7"))
    chk("V122", sprintf("S5: Go (%s) keeps manual splits fixed (custom water < 180 at node 2, menu-chosen age at node 3, the path to them) and still grows below them, without locking", mode),
      identical(gt$nodes[["1"]]$split$var, "cement") && gt$nodes[["1"]]$split$cut == u0$nodes[["1"]]$split$cut && identical(gt$nodes[["2"]]$split$var, "water") && gt$nodes[["2"]]$split$cut == 180 && isTRUE(gt$nodes[["2"]]$split$user) &&
      identical(gt$nodes[["3"]]$split$var, "age") && gt$nodes[["3"]]$split$cut == sa$cut && g$kept_user == 2 && length(below2) + length(below3) > 0 && !any(vapply(gt$nodes, function(nd) isTRUE(nd$locked), logical(1))) && !node_frozen(gt, "4"),
      sprintf("kept %d manual; %d nodes grown below node 2, %d below node 3; Go chose %d splits", g$kept_user, length(below2), length(below3), g$chosen))
  }
  ga <- tree_go(c3, tr3, va3, current = u0)
  chk("V122", "S5: an automatic split (Split button, not manual) is still re-chosen by Go; Go history counts the kept splits", is.null(u0$nodes[["1"]]$split$user) && ga$kept_user == 0 && ga$kept == 0)
  # m18: |z| < 2 alone
  set.seed(20); nn <- 3000; xs <- stats::rnorm(nn); ys <- ifelse(stats::runif(nn) < stats::plogis(-1 + 20 * xs), "yes", "no")
  tf20 <- tempfile(fileext = ".csv"); utils::write.csv(data.frame(y = ys, x = xs), tf20, row.names = FALSE); r20 <- hier_fit(prep_for(tf20, "y"), list("x"), event = "yes")
  xsep <- stats::runif(400); ysep <- ifelse(xsep > 0.3, "yes", "no"); tfs2 <- tempfile(fileext = ".csv"); utils::write.csv(data.frame(y = ysep, x = xsep), tfs2, row.names = FALSE)
  rsep <- suppressWarnings(hier_fit(prep_for(tfs2, "y"), list("x"), event = "yes"))
  z20 <- with(r20$coefs[[1]][r20$coefs[[1]]$Term == "x", ], Estimate / SE)
  chk("V122", "m18: a 20 log-odds/SD predictor (z about 14, not separated) is not flagged; complete separation still is", max(xs[ys == "no"]) > min(xs[ys == "yes"]) && abs(z20) > 2 && !any(r20$coefs[[1]]$Unreliable) && any(rsep$coefs[[1]]$Unreliable[rsep$coefs[[1]]$Term == "x"]),
      sprintf("z = %.1f", z20))
  # m21 / m22 on IBM
  pi <- prep_for(IBM, "Attrition"); ci <- make_ctx(pi); ri <- seq_len(nrow(pi$data))
  sm <- specific_split(ci, ri, "MonthlyIncome", cut = 1051)
  chk("V122", "m21: a custom split with a child under the Minimum size split is reported (n = 1 < 5); a normal one is not", grepl("below the Minimum size split \\(5\\)", min_size_issue(ci, sm)) && grepl("Left child n = 1", min_size_issue(ci, sm)) &&
      is.null(min_size_issue(ci, specific_split(ci, ri, "Age", cut = 33.5))), min_size_issue(ci, sm))
  mc1 <- menu_candidates(ci, ri)
  lw_ok <- vapply(c("MonthlyIncome", "Age", "JobRole", "OverTime"), function(v) { b <- mc1$splits[[v]]
    cs <- if (is.null(b$left_levels) || ci$xtypes[[v]] == "Ordinal") specific_split(ci, ri, v, cut = b$cut) else specific_split(ci, ri, v, left_levels = b$left_levels)
    abs(cs$logworth_adj - b$logworth) < 1e-9 && abs((cs$logworth - cs$logworth_adj) - b$log10m) < 1e-9 && cs$n_search == b$n_candidates }, logical(1))
  chk("V122", "m22: the custom split reports both LogWorths; for the best split the adjusted one equals the menu value and the gap is log10(m)", all(lw_ok), paste(names(lw_ok)[!lw_ok], collapse = ","))
  # m23 helper
  tl <- u2; tl$nodes[["2"]]$locked <- TRUE
  chk("V122", "m23: prunes that would remove or unsplit a locked node are detected (node itself, an ancestor, the Prune target)", identical(locks_affected(tl, "2"), "2") && identical(locks_affected(tl, "1"), "2") && length(locks_affected(tl, "3")) == 0 &&
      identical(prune_last_target(u2), "3"))
  # m19 static
  ui_src <- paste(readLines("R/ui_main.R"), collapse = "\n"); srv_src <- paste(readLines("R/server.R"), collapse = "\n"); bh <- as.character(htmltools::tagList(app_ui()))
  chk("V122", "m19: the Split and lock icons are inline SVG (no U+2442 or emoji font needed)", !grepl("\\u2442", ui_src, fixed = TRUE) && !grepl("\\U0001F512", srv_src, fixed = TRUE) && grepl('id="btn_split"[^>]*>\\s*(<span class="action-label">\\s*)?<span class="bico"[^>]*>\\s*<svg', bh))
})
testServer(app_server, {
  session$setInputs(sample = "ibm", load_sample = 1, lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5, threshold = 0.5)
  session$setInputs(y_var = "Attrition", event_level = "Yes", btn_reset = 1)
  mc <- menu_candidates(ctx(), rv$tree$nodes[["1"]]$rows); third <- mc$table$Variable[3]
  session$setInputs(ctx_node = list(id = "1", nonce = 1)); session$setInputs(menu_split = list(node = "1", var = third, nonce = 1))
  session$setInputs(btn_go = 1)
  chk("V122", "S5 server: a menu-click split is marked manual (user = TRUE), Go keeps it at the root, grows below it, says so, and the node shows a manual tag", isTRUE(rv$tree$nodes[["1"]]$split$user) && identical(rv$tree$nodes[["1"]]$split$var, third) && n_splits(rv$tree) > 1 &&
      grepl("kept your 1 manual split", as.character(output$go_status$html)) && grepl("manual-tag", as.character(output$tree_html$html)), sprintf("%s; %d splits", third, n_splits(rv$tree)))
  gs <- as.character(output$go_status$html)
  chk("V122", "v1.3.1: Go status says 'split' or 'splits', never 'split(s)'", grepl("Go chose [0-9]+ splits? using", gs) && !grepl("split\\(s\\)", gs), gs)
  th <- as.character(output$tree_html$html)
  chk("V122", "S6 server: the tree badge names the small set (Test n<30 (k)) and does not use a bare n<30 label", grepl("Test n&lt;30 (", th, fixed = TRUE) && !grepl(">n&lt;30<", th, fixed = TRUE),
      substr(paste(regmatches(th, gregexpr(">[^<]*n(&lt;|<)30[^<]*<", th))[[1]], collapse = " "), 1, 160))
  session$setInputs(btn_reset = 2); session$setInputs(menu_custom = list(node = "1", var = "MonthlyIncome", nonce = 1), ss_var = "MonthlyIncome"); session$setInputs(ss_cut = 1051)
  ctl <- as.character(output$ss_controls$html)
  chk("V122", "server: the custom split controls render (numeric cut and a slider with its tooltip placed above the preview)", grepl('id="ss_cut_slider"', ctl, fixed = TRUE) && grepl('data-bs-placement="top"', ctl, fixed = TRUE) && grepl('id="ss_cut"', ctl, fixed = TRUE))
  pv <- as.character(output$ss_preview$html); session$setInputs(ss_apply = 1)
  chk("V122", "m21 server: the custom preview says the child is below the Minimum size split and Apply is blocked", grepl("ss_minsize", pv) && grepl("below the Minimum size split (5)", pv, fixed = TRUE) && n_splits(rv$tree) == 0)
  session$setInputs(ss_cut = 5000); pv2 <- as.character(output$ss_preview$html)
  chk("V122", "m22 server: the custom preview shows both LogWorths, each labelled (unadjusted; adjusted with the number of candidate splits searched)", grepl("unadjusted (this exact split)", pv2, fixed = TRUE) && grepl("adjusted (as if found by searching", pv2, fixed = TRUE) && grepl("logworth_adj", pv2) && grepl("logworth_unadj", pv2))
  session$setInputs(ss_apply = 2); session$setInputs(menu_split = list(node = "2", var = "Age", nonce = 3)); session$setInputs(menu_action = list(node = "2", act = "lock", nonce = 3))
  ns0 <- n_splits(rv$tree); session$setInputs(menu_action = list(node = "1", act = "prune_below", nonce = 4))
  asked <- identical(rv$prune_pending, "1") && n_splits(rv$tree) == ns0
  session$setInputs(prune_confirm = 1)
  chk("V122", "m23 server: Prune below over a locked subtree asks first (nothing removed), and prunes only after Prune anyway", asked && n_splits(rv$tree) == 0 && is.null(rv$prune_pending), sprintf("%d splits before", ns0))
  session$setInputs(btn_undo = 1); ns1 <- n_splits(rv$tree); session$setInputs(btn_prune = 1)
  chk("V122", "m23 server: the Prune button asks too when its target is a locked node; an unlocked prune runs at once", identical(rv$prune_pending, "2") && n_splits(rv$tree) == ns1, sprintf("pending %s", rv$prune_pending %||% "none"))
  session$setInputs(menu_action = list(node = "2", act = "lock", nonce = 5)); session$setInputs(btn_prune = 2)
  chk("V122", "m23 server: after unlocking, Prune removes the split at once", n_splits(rv$tree) == ns1 - 1)
})

# ---- AT27 S6 / m25: n<30 set labels and run_all failure exit ----
try_chk("V122", "S6 small-set labels and m25 harness", {
  chk("V122", "S6: small_set_label names the set and its n", identical(small_set_label(c(Training = 54, Test = 21)), "Test n<30 (21)") &&
      identical(small_set_label(c(Training = 11, Validation = 40, Test = 3)), "Training n<30 (11); Test n<30 (3)") &&
      is.null(small_set_label(c(Training = 54, Test = 40))) && is.null(small_set_label(c(Training = 30))))
  pr <- prep_for(IBM, "Attrition"); ctx <- make_ctx(pr); s <- split3(pr)
  tr <- grow_tree(new_tree(ctx, s$tr), ctx, 6)
  d0 <- leaf_graph_data(tr, ctx)
  big <- d0$leaf[d0$n >= 30][1]; stopifnot(length(big) == 1L)
  set_n <- list(Test = setNames(rep(40, nrow(d0)), d0$leaf)); set_n$Test[[big]] <- 21
  d1 <- leaf_graph_data(tr, ctx, set_n = set_n)
  i0 <- match(big, d0$leaf); i1 <- match(big, d1$leaf)
  chk("V122", "S6: the mosaic flags a leaf as small when Test n<30 even if Training n is 30 or more, with the set label",
      d0$n[i0] >= 30 && !isTRUE(d0$small[i0]) && isTRUE(d1$small[i1]) && identical(d1$small_note[i1], "Test n<30 (21)"))
  keep <- d0$leaf[d0$n >= 30 & d0$leaf != big][1]; stopifnot(length(keep) == 1L)
  chk("V122", "S6: a leaf with Training n>=30 and Test n>=30 stays unflagged; Training n<30 stays flagged when no other sets are given",
      !isTRUE(d1$small[d1$leaf == keep]) && identical(d0$small, d0$n < 30) && all(d0$small_note[d0$small] == paste0("Training n<30 (", format(d0$n[d0$small], big.mark = ",", trim = TRUE), ")")))
  src <- paste(readLines("tests/run_all.R"), collapse = "\n")
  chk("V122", "m25: run_all.R exits with status 1 if any check fails", grepl("nfail > 0L || !isTRUE\\(lk_pass\\)", src) && (grepl("quit\\(status\\s*=\\s*1\\)", src) || grepl("quit\\(status\\s*=\\s*exit\\)", src)))
})

# ---- AT22 static glossary checks ----
try_chk("AT22", "glossary static", {
  need <- c("logworth", "g2", "rsquare", "rmse", "auc", "lift", "mcfadden", "nagelkerke", "lmg", "dominance", "ci_band", "pi_band", "training", "test", "validation", "continuous", "binary", "nominal", "ordinal")
  chk("AT22", "glossary defines every required term", all(need %in% GLOSSARY$key) && all(nchar(GLOSSARY$definition) > 20), paste(setdiff(need, GLOSSARY$key), collapse = ","))
  src <- paste(unlist(lapply(list.files("R", full.names = TRUE), readLines)), collapse = "\n")
  lit <- unique(c(unlist(regmatches(src, gregexpr('(?<=(info|gloss)\\(")[a-z0-9_]+(?="\\))', src, perl = TRUE))),
                  unlist(regmatches(src, gregexpr('(?<=`data-gloss` = ")[a-z0-9_]+', src, perl = TRUE))),
                  unlist(regmatches(src, gregexpr('(?<=, ")[a-z0-9_]+(?="\\)(,|\\)|$| ))', src, perl = TRUE)))))
  helper_keys <- intersect(lit, GLOSSARY$key)
  ui_html <- as.character(app_ui())   # gloss() stops on any unknown key while the UI renders
  ui_keys <- unique(unlist(regmatches(ui_html, gregexpr('(?<=data-gloss=")[a-z0-9_]+', ui_html, perl = TRUE))))
  bad <- setdiff(c(ui_keys, unlist(regmatches(src, gregexpr('(?<=(info|gloss)\\(")[a-z0-9_]+(?="\\))', src, perl = TRUE)))), GLOSSARY$key)
  chk("AT22", "every tooltip key in the code and the rendered UI exists in the glossary", length(bad) == 0, sprintf("%d keys in rendered UI; bad: %s", length(ui_keys), paste(bad, collapse = ",")))
  html <- as.character(tab_help())
  chk("AT22", "Help tab renders every glossary term with identical wording", all(vapply(seq_len(nrow(GLOSSARY)), function(i) grepl(paste0('data-gloss-term="', GLOSSARY$key[i], '"'), html, fixed = TRUE) && grepl(htmltools::htmlEscape(GLOSSARY$definition[i]), html, fixed = TRUE), logical(1))))
})

write_results(file.path(Sys.getenv("DTP_TEST_OUT", "test_output"), "at_engine_results.csv"))
cat(sprintf("\nEngine/server checks: %d pass, %d fail\n", sum(AT$res$pass), sum(!AT$res$pass)))
if (any(!AT$res$pass)) quit(status = 1)   # a failed check makes the script exit nonzero on its own (the suite also counts the CSV rows)
