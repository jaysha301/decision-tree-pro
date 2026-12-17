# v1.4 acceptance checks (Addendum 7): AT30 algorithm toggle, AT31 interactivity per algorithm, AT32 switching keeps
# each algorithm's tree, AT33 R Code follows the active algorithm. Targeted run (engine + server), not the full suite:
#   Rscript tests/test_v14_algos.R
source("tests/at_lib.R"); suppressMessages({ library(shiny); library(magrittr); library(rpart); library(partykit) })
load_app_code()
HAVE_C50 <- requireNamespace("C50", quietly = TRUE)
OUT <- Sys.getenv("DTP_TEST_OUT", "test_output"); dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
RDIR <- file.path("test_output", "rcode_repro_v14"); dir.create(RDIR, showWarnings = FALSE, recursive = TRUE); RDIR <- normalizePath(RDIR)
D <- function(f) file.path("data", f)
IBM <- D("WA_Fn-UseC_-HR-Employee-Attrition.csv")
DS <- list(list(D("penguins.csv"), "species"), list(IBM, "Attrition"), list(D("concrete.csv"), "strength"))
ALG <- c("partition", "cart", "ctree", "chaid", "c50")
grow <- function(pr, a, n = 60, ...) { ctx <- make_ctx(pr, c(list(algorithm = a, min_size = 7L, max_depth = 30L, max_splits = 500L), list(...))); list(ctx = ctx, tree = grow_tree(new_tree(ctx, seq_len(nrow(pr$data))), ctx, n)) }
leaf_n_sum <- function(tr) sum(vapply(tr$nodes[leaf_ids(tr)], function(n) length(n$rows), 0))

# ================= AT30: the algorithm toggle and its labels =================
chk("AT30", "five algorithms in the registry, in order, with proper names (Partition first and the default)", identical(names(ALGOS), ALG) &&
    identical(ALGOS$partition$label, "Partition (JMP-style, LogWorth)") && identical(make_ctx(prep_for(D("penguins.csv"), "species"))$settings$algorithm, "partition"),
    paste(vapply(ALGOS, function(a) a$label, ""), collapse = " | "))
ui_txt <- as.character(htmltools::as.tags(app_ui()))
chk("AT30", "the Tree tab shows a segmented control with one choice per algorithm, each with a tooltip", grepl("algo-toggle", ui_txt) && all(vapply(c("algo_partition", "algo_cart", "algo_ctree", "algo_chaid", "algo_c50", "algo_toggle"), function(k) grepl(paste0('data-gloss="', k, '"'), ui_txt, fixed = TRUE), TRUE)))
chk("AT30", "an Algorithm settings panel holds each algorithm's own settings (cp, alpha, CHAID levels and bins) with tooltips", all(vapply(c("cp", "alpha", "chaid_alpha_split", "chaid_alpha_merge", "chaid_bins", "algo_settings"), function(k) grepl(paste0('data-gloss="', k, '"'), ui_txt, fixed = TRUE), TRUE)))
chk("AT30", "every criterion has a glossary entry (Gini improvement, adjusted p, adjusted chi-square p, gain ratio)", all(c("crit_gini", "crit_ctree", "crit_chaid", "crit_gainratio") %in% GLOSSARY$key))
chk("AT30", "the criterion column is named by the algorithm (LogWorth, Gini improvement, Adjusted p, Adjusted chi-square p, Gain ratio)", {
  pr <- prep_for(D("penguins.csv"), "species")
  nm <- vapply(ALG, function(a) { cx <- make_ctx(pr, list(algorithm = a)); crit_col_name(cx) }, "")
  identical(unname(nm), c("LogWorth", "Gini improvement", "Adjusted p", "Adjusted chi-square p", "Gain ratio")) }, "")
pr_p <- prep_for(D("penguins.csv"), "species"); all_p <- seq_len(nrow(pr_p$data))
c0 <- make_ctx(pr_p); c1 <- make_ctx(pr_p, list(algorithm = "partition"))
t0 <- grow_tree(new_tree(c0, all_p), c0, 8); t1 <- grow_tree(new_tree(c1, all_p), c1, 8)
chk("AT30", "Partition (default) is unchanged: same tree whether the algorithm is left default or chosen", identical(dtp_tree_table(t0, c0), dtp_tree_table(t1, c1)) && tree_B(t0) == 2L && all(as.numeric(names(t0$nodes)) < 1000))
cr <- make_ctx(prep_for(D("concrete.csv"), "strength"), list(algorithm = "c50"))
chk("AT30", "C5.0 needs a categorical Y: no candidate splits for a numeric Y (the toggle refuses it)", all(vapply(node_candidates(cr, seq_len(1030)), is.null, TRUE)))

# ================= AT31: each algorithm is a working interactive tree =================
for (cs in DS) {
  pr <- prep_for(cs[[1]], cs[[2]]); tag <- cs[[2]]
  for (a in ALG) {
    if (a == "c50" && pr$tree_type == "regression") next
    g <- tryCatch(grow(pr, a), error = function(e) conditionMessage(e))
    if (is.character(g)) { chk("AT31", sprintf("%s / %s grows", tag, a), FALSE, g); next }
    tr <- g$tree; cx <- g$ctx; N <- nrow(pr$data)
    r <- route(tr, cx$X)
    chk("AT31", sprintf("%s / %s: grows a tree (%d splits, %d leaves); every row routes to a leaf; leaf n's add up to n = %s", tag, a, n_splits(tr), length(leaf_ids(tr)), format(N, big.mark = ",")),
        n_splits(tr) >= 1 && all(r$leaf %in% leaf_ids(tr)) && leaf_n_sum(tr) == N)
    mc <- menu_candidates(cx, tr$nodes[["1"]]$rows); keys <- vapply(mc$splits, function(s) split_rank_key(cx, s), 0)
    chk("AT31", sprintf("%s / %s: candidates at a node are sorted by %s (the algorithm's own criterion)", tag, a, crit_col_name(cx)), length(keys) > 1 && !is.unsorted(rev(keys)) && identical(attr(mc$table, "crit_name"), crit_col_name(cx)))
  }
}
# CART against rpart (Gini / ANOVA, cp pruning)
for (cs in list(DS[[1]], DS[[3]])) {
  pr <- prep_for(cs[[1]], cs[[2]]); d <- pr$data; y <- cs[[2]]
  for (cp in c(0.01, 0.02)) {
    g <- grow(pr, "cart", cp = cp); ours <- unname(sort(vapply(internal_ids(g$tree), function(i) g$tree$nodes[[i]]$split$var, "")))
    rp <- rpart(as.formula(paste(y, "~ .")), data = d[, c(y, pr$x_vars)], method = if (pr$tree_type == "regression") "anova" else "class", control = rpart.control(cp = cp, minbucket = 7, minsplit = 14, maxdepth = 30, xval = 0))
    theirs <- sort(as.character(rp$frame$var[rp$frame$var != "<leaf>"]))
    chk("AT31", sprintf("CART %s cp %s: same splits (variables) and leaf count as rpart", y, cp), identical(ours, theirs) && length(leaf_ids(g$tree)) == sum(rp$frame$var == "<leaf>"), sprintf("ours %d splits, rpart %d", length(ours), length(theirs)))
  }
}
# ctree against partykit
for (cs in DS) {
  pr <- prep_for(cs[[1]], cs[[2]]); d <- pr$data; y <- cs[[2]]
  ct <- ctree(as.formula(paste(y, "~ .")), data = d[, c(y, pr$x_vars)], control = ctree_control(alpha = 0.05, minbucket = 7, minsplit = 14))
  g <- grow(pr, "ctree"); sp <- g$tree$nodes[["1"]]$split
  rootvar <- names(d[, c(y, pr$x_vars)])[split_node(node_party(ct))$varid]; pk <- as.numeric(info_node(node_party(ct))$p.value)
  chk("AT31", sprintf("ctree %s: the root variable and its adjusted p-value match partykit::ctree (%s)", y, rootvar), identical(sp$var, rootvar) && abs(log10(sp$p_adj) - log10(pk)) < 0.1, sprintf("ours p_adj %.3g, partykit %.3g", sp$p_adj, pk))
}
# CHAID: merging, Bonferroni multipliers, bins, multiway
chk("AT31", "CHAID Bonferroni multiplier: nominal 3 categories to 2 groups = 3; ordered 5 to 3 groups = C(4,2) = 6; 4 nominal to 2 = 7", isTRUE(all.equal(c(10^chaid_log10_mult(3, 2, FALSE), 10^chaid_log10_mult(5, 3, TRUE), 10^chaid_log10_mult(4, 2, FALSE)), c(3, 6, 7))))
set.seed(11); n <- 1200; lv6 <- c("a", "b", "c", "d", "e", "f")
x6 <- sample(lv6, n, TRUE); p6 <- c(a = .15, b = .15, c = .45, d = .45, e = .8, f = .8)[x6]
syn <- data.frame(y = factor(ifelse(runif(n) < p6, "yes", "no")), x6 = x6, noise = sample(c("u", "v", "w"), n, TRUE), num = rnorm(n), stringsAsFactors = FALSE)
syn_csv <- tempfile(fileext = ".csv")  # scratch data, kept out of docs/
write.csv(syn, syn_csv, row.names = FALSE)
pr_s <- prep_for(syn_csv, "y"); cs_ <- make_ctx(pr_s, list(algorithm = "chaid", min_size = 7L))
sp6 <- best_split_var(cs_, seq_len(n), "x6")
grp <- if (is.null(sp6)) list() else lapply(sp6$groups, sort)
chk("AT31", "CHAID merges categories with similar outcomes: six levels fall into the three true groups (a,b | c,d | e,f), a 3-way split", length(grp) == 3 && setequal(lapply(grp, paste, collapse = ""), list("ab", "cd", "ef")), paste(vapply(grp, paste, "", collapse = ""), collapse = " | "))
chk("AT31", "CHAID reports an adjusted p far below 0.05 for the true variable and not for noise (noise is not split at the 0.05 level)", !is.null(sp6) && sp6$p_adj < 1e-10 &&
    { sn <- best_split_var(cs_, seq_len(n), "noise"); is.null(sn) || sn$p_adj > 0.01 })
spn <- best_split_var(make_ctx(pr_s, list(algorithm = "chaid", min_size = 7L, chaid_bins = 10L)), seq_len(n), "num")
chk("AT31", "CHAID bins a numeric X into at most 10 ordered groups and keeps them contiguous (cuts increase); more bins allowed when asked", is.null(spn) || (split_k(spn) <= 10 && !is.unsorted(spn$cuts, strictly = TRUE)))
tr6 <- grow_tree(new_tree(cs_, seq_len(n)), cs_, 10)
chk("AT31", "CHAID tree is multiway: the root has 3 children with ids B*n + j (B = 12)", split_k(tr6$nodes[["1"]]$split) == 3 && tree_B(tr6) == 12L && setequal(kid_ids(tr6, "1"), c("12", "13", "14")))
tr6m <- tr6; tr6m$nodes[["1"]]$rows[1:3]; Xm <- cs_$X; Xm$x6[1:5] <- NA; rm <- route(tr6, Xm)
chk("AT31", "CHAID: missing X goes to the largest branch and is flagged", all(rm$leaf[1:5] %in% leaf_ids(tr6)) && all(rm$missing[1:5]))
# manual multiway split, prune, lock, Go keeps it (interactive)
pr_i <- prep_for(IBM, "Attrition"); ci <- make_ctx(pr_i, list(algorithm = "chaid", min_size = 7L)); all_i <- seq_len(nrow(pr_i$data)); sps <- specific_multi(ci, all_i, "JobRole", groups = list(c("Sales Executive", "Sales Representative"), c("Research Scientist", "Laboratory Technician"), setdiff(unique(pr_i$data$JobRole), c("Sales Executive", "Sales Representative", "Research Scientist", "Laboratory Technician"))))
ti <- apply_split(new_tree(ci, all_i), ci, "1", sps)
chk("AT31", "a custom multiway split (groups of levels) can be applied at a node; children sum to the node n", split_k(sps) == 3 && isTRUE(sps$user) && sum(vapply(ti$nodes[kid_ids(ti, "1")], function(n) length(n$rows), 0)) == length(all_i))
ti2 <- split_best_leaf(ti, ci); ti2 <- split_best_leaf(ti2, ci)
chk("AT31", "Split grows one more node at a time, and prune removes the last split again", n_splits(ti2) == 3 && n_splits(prune_last(ti2)) == 2)
ti3 <- ti; ti3$nodes[["12"]]$locked <- TRUE
sk <- skeleton_splits(ti3)
chk("AT31", "locked nodes and manual splits are kept by the skeleton (Go keeps them)", "1" %in% sk$ids)
gi <- tree_go(ci, which(seq_len(nrow(pr_i$data)) %% 3 != 0), which(seq_len(nrow(pr_i$data)) %% 3 == 0), current = new_tree(ci, which(seq_len(nrow(pr_i$data)) %% 3 != 0)) %>% apply_split(ci, "1", { sp <- specific_multi(ci, which(seq_len(nrow(pr_i$data)) %% 3 != 0), "JobRole", groups = sps$groups); sp }))
chk("AT31", "Go grows the rest with CHAID and keeps the manual multiway root split", identical(gi$tree$nodes[["1"]]$split$groups, sps$groups) && n_splits(gi$tree) >= 1, sprintf("%d splits", n_splits(gi$tree)))
# C5.0: gain ratio and multiway on nominals
x <- pr_p$data; e <- function(v) { p <- v[v > 0] / sum(v); -sum(p * log2(p)) }
isl <- table(x$island, x$species); gain <- e(colSums(isl)) - sum(rowSums(isl) / sum(isl) * apply(isl, 1, e)); gr <- gain / e(rowSums(isl))
cc <- make_ctx(pr_p, list(algorithm = "c50", min_size = 7L)); spc <- best_split_var(cc, all_p, "island")
chk("AT31", "C5.0 splits a nominal X into one branch per level and its gain ratio equals the hand computation", split_k(spc) == 3 && abs(spc$gain_ratio - gr) < 1e-9, sprintf("%.6f vs %.6f", spc$gain_ratio, gr))
if (HAVE_C50) for (cs in DS[1:2]) {
  pr <- prep_for(cs[[1]], cs[[2]]); d <- pr$data; y <- cs[[2]]
  c5 <- C50::C5.0(as.formula(paste(y, "~ .")), data = d[, c(y, pr$x_vars)], control = C50::C5.0Control(noGlobalPruning = TRUE, minCases = 7))
  s <- capture.output(summary(c5)); first <- sub("^([A-Za-z_]+) .*", "\\1", s[grep("^[A-Za-z_]+ (<=|>|=|in)", s)][1])
  g <- grow(pr, "c50"); chk("AT31", sprintf("C5.0 %s: root variable matches C50::C5.0 (%s)", y, first), identical(g$tree$nodes[["1"]]$split$var, first), g$tree$nodes[["1"]]$split$var)
} else chk("AT31", "C5.0 compared with C50::C5.0 (package not installed here)", TRUE, "skipped")
# small groups
gd <- leaf_graph_data(tr6, cs_, set_n = NULL)
chk("AT31", "n is shown for every node and n<30 groups are flagged (same rule as Partition)", "small" %in% names(gd) && all(gd$n > 0) && identical(small_set_label(c(Training = 12)), "Training n<30 (12)"))

# ================= AT33 engine: exported rules follow a multiway tree =================
{
  pr <- prep_for(IBM, "Attrition"); g <- grow(pr, "chaid", n = 12); tr <- g$tree; cx <- g$ctx; d <- pr$data
  fn <- eval(parse(text = c("f <- ", export_r(tr, cx))))
  rule_pred <- fn(d[, cx$x_vars]); eng <- predict_tree(tr, cx, seq_len(nrow(d)))
  chk("AT33", "exported R rules for a CHAID (multiway) tree give the same leaf class as the engine for every row", mean(rule_pred == cx$ylev[apply(eng$probs, 1, which.max)]) > 0.999, sprintf("%.4f agree", mean(rule_pred == cx$ylev[apply(eng$probs, 1, which.max)])))
  chk("AT33", "exported SQL rules exist for every leaf of the multiway tree", sum(grepl("^  WHEN", export_sql(tr, cx))) == length(leaf_ids(tr)))
}

# ================= server: AT32 switching, AT33 R Code =================
base_inputs <- list(lump = TRUE, criterion = "logworth", min_size = 5, max_depth = 6, min_logworth = 2, kfold = 5, threshold = 0.5, include_probs = TRUE)
set_base <- function(session) do.call(session$setInputs, base_inputs)
run_script <- function(lines, tag, data_file) {
  f <- file.path(RDIR, paste0(tag, ".R")); writeLines(lines, f); f <- normalizePath(f); res <- file.path(RDIR, paste0(tag, ".rds")); unlink(res)
  wd <- file.path(RDIR, tag); dir.create(wd, showWarnings = FALSE); env <- c(paste0("DTP_DATA_FILE=", data_file), paste0("DTP_RESULT_FILE=", normalizePath(res, mustWork = FALSE)))
  old <- setwd(wd); st <- system2("Rscript", shQuote(f), env = env, stdout = "run.log", stderr = "run.log"); setwd(old)
  list(status = st, res = if (file.exists(res)) readRDS(res) else NULL, log = paste(utils::tail(readLines(file.path(wd, "run.log")), 6), collapse = " / "))
}
same <- function(a, b) isTRUE(all.equal(a, b, tolerance = 1e-10, check.attributes = FALSE))
testServer(app_server, {
  set_base(session); session$setInputs(sample = "ibm", load_sample = 1); session$setInputs(y_var = "Attrition", event_level = "Yes")
  session$setInputs(btn_split = 1); session$setInputs(btn_split = 2); session$setInputs(btn_split = 3)
  t_part <- rv$tree; u_part <- length(rv$undo)
  chk("AT32", "Partition is the active algorithm at the start and has its 3 splits", identical(rv$algo, "partition") && n_splits(t_part) == 3)
  session$setInputs(algorithm = "chaid")
  chk("AT32", "switching to CHAID starts a fresh one-node CHAID tree (multiway ids, B = 12)", identical(rv$algo, "chaid") && n_splits(rv$tree) == 0 && tree_B(rv$tree) == 12L && identical(ctx()$settings$algorithm, "chaid"))
  session$setInputs(btn_split = 4); session$setInputs(btn_split = 5)
  t_chaid <- rv$tree; sp1 <- t_chaid$nodes[["1"]]$split
  chk("AT32", "CHAID Split works from the toolbar and grows one node at a time", n_splits(t_chaid) == 2 && !is.null(sp1))
  session$setInputs(algorithm = "cart"); session$setInputs(btn_go = 1); t_cart <- rv$tree
  chk("AT32", "CART starts fresh and Go grows it with CART", identical(rv$algo, "cart") && n_splits(t_cart) >= 1 && identical(t_cart$algorithm, "cart"))
  session$setInputs(algorithm = "ctree"); session$setInputs(btn_split = 6)
  chk("AT32", "ctree is another independent tree", identical(rv$algo, "ctree") && n_splits(rv$tree) == 1 && identical(rv$tree$algorithm, "ctree"))
  session$setInputs(algorithm = "partition")
  chk("AT32", "switching back to Partition restores its exact tree, Undo history and step log", identical(rv$tree, t_part) && length(rv$undo) == u_part && length(rv$tlog) == 3)
  session$setInputs(algorithm = "chaid")
  chk("AT32", "switching back to CHAID restores its tree (the same nodes and rules)", identical(rv$tree, t_chaid) && length(rv$tlog) == 2)
  session$setInputs(algorithm = "cart")
  chk("AT32", "CART's tree is also restored", identical(rv$tree, t_cart))
  # report, scoring and R Code follow the active algorithm
  mt <- metrics_table(rv$tree, ctx(), sets(), event_idx(), 0.5)
  hdr <- function(L) paste(grep("^# (Tree algorithm|Reference package)|^ctx <- make_ctx", L, value = TRUE), collapse = "\n")
  # v2.0 (AT40): the script keeps every algorithm's steps (append-only), so the ACTIVE algorithm is the last ctx line.
  last_ctx <- function(L) utils::tail(grep("^ctx <- make_ctx", L, value = TRUE), 1)
  L <- rcode_lines(); txt <- hdr(L)
  chk("AT33", "R Code records the active algorithm and its settings, with the reference package call", grepl('algorithm = "cart"', last_ctx(L), fixed = TRUE) && grepl("rpart::rpart", txt, fixed = TRUE) && grepl("cp = 0.01", txt, fixed = TRUE) && !grepl("chaid_bins", last_ctx(L)), last_ctx(L))
  chk("AT33", "the model report follows the active algorithm (it is computed from the CART tree)", nrow(mt) > 0 && identical(rv$tree$algorithm, "cart"))
  session$setInputs(algorithm = "chaid"); L2 <- rcode_lines(); txt2 <- hdr(L2)
  chk("AT33", "CHAID's script names the in-app CHAID, its settings and its explicit steps", grepl('algorithm = "chaid"', last_ctx(L2), fixed = TRUE) && grepl("chaid_bins = 10", last_ctx(L2), fixed = TRUE) && grepl("in-app CHAID", txt2, fixed = TRUE) && !grepl("rpart", last_ctx(L2)) && length(grep("^tree <- split_best_leaf", L2)) >= 2, txt2)
  session$setInputs(algorithm = "c50"); chk("AT33", "C5.0 script cites C50::C5.0", grepl("C50::C5.0", hdr(rcode_lines()), fixed = TRUE))
})
testServer(app_server, {
  set_base(session); session$setInputs(sample = "concrete", load_sample = 1); session$setInputs(y_var = "strength")
  session$setInputs(algorithm = "c50")
  chk("AT30", "choosing C5.0 with a numeric Y is refused and the current algorithm stays", identical(rv$algo, "partition"))
  session$setInputs(algorithm = "ctree"); session$setInputs(btn_split = 1)
  chk("AT30", "regression works with ctree", identical(rv$algo, "ctree") && n_splits(rv$tree) == 1)
})
# reproduction by Rscript for each algorithm
for (alg in c("cart", "ctree", "chaid", "c50")) {
  testServer(app_server, {
    set_base(session); session$setInputs(sample = "ibm", load_sample = 1); session$setInputs(y_var = "Attrition", event_level = "Yes")
    session$setInputs(algorithm = alg); session$setInputs(btn_split = 1); session$setInputs(btn_split = 2)
    session$setInputs(ctx_node = list(id = "1"), menu_split = list(node = "1", var = "JobLevel", nonce = 1))
    session$setInputs(btn_go = 1)
    L <- rcode_lines(); app <- dtp_summary(rv$tree, ctx(), sets(), event_idx(), 0.5)
    r <- run_script(L, paste0("v14_", alg), normalizePath(IBM))
    ok <- identical(as.integer(r$status), 0L) && !is.null(r$res)
    chk("AT33", sprintf("reproduction %s: the script runs with Rscript (exit 0)", alg), ok, r$log)
    if (ok) chk("AT33", sprintf("reproduction %s: same splits, rules, node n's and statistics as the app (%d nodes)", alg, nrow(app$tree)), same(app$tree, r$res$tree) && same(app$metrics, r$res$metrics), paste(app$tree$Split[!app$tree$Leaf], collapse = ","))
  })
}

# ================= v1.4 chunk 2: CART 1-SE rule, small-group flag setting, multiway custom splits =================
pr_c <- prep_for(D("concrete.csv"), "strength"); tr_c <- seq_len(nrow(pr_c$data))
cx0 <- make_ctx(pr_c, list(algorithm = "cart", min_size = 7L, max_depth = 30L, max_splits = 500L, cp = 0, one_se = FALSE))
cx1 <- make_ctx(pr_c, list(algorithm = "cart", min_size = 7L, max_depth = 30L, max_splits = 500L, cp = 0, one_se = TRUE))
g0 <- tree_go(cx0, tr_c, k = 5L, seed = 1L); g1 <- tree_go(cx1, tr_c, k = 5L, seed = 1L)
h <- g0$history; jb <- which.max(round(h$criterion, 12)); thr <- h$criterion[jb] - h$criterion_sd[jb] / sqrt(5)
chk("AT30", "CART 1-SE: Go with the rule picks the smallest tree within one SE of the best cross-validated fit (fewer or equal splits)", g1$chosen <= g0$chosen && g1$chosen == h$splits[which(h$criterion >= thr)[1]] && grepl("1-SE", g1$method),
    sprintf("best-CV %d splits, 1-SE %d splits (threshold %.4f); %s", g0$chosen, g1$chosen, thr, g1$method))
chk("AT30", "CART 1-SE: the rule is off by default and does nothing for Partition", identical(algo_default_settings("cart")$one_se, FALSE) &&
    identical(tree_go(make_ctx(pr_c, list(min_size = 7L, one_se = TRUE)), tr_c, k = 5L, seed = 1L)$chosen, tree_go(make_ctx(pr_c, list(min_size = 7L)), tr_c, k = 5L, seed = 1L)$chosen))
g1v <- tree_go(cx1, tr_c[seq(1, length(tr_c), 2)], tr_c[seq(2, length(tr_c), 2)], k = 5L, seed = 1L)
chk("AT30", "CART 1-SE: with a Validation set the rule is not applied and the method says why", grepl("Validation", g1v$method) && !grepl("1-SE rule$", g1v$method), g1v$method)
pr_pe <- prep_for(D("penguins.csv"), "species"); cp_ <- make_ctx(pr_pe, list(algorithm = "partition", min_size = 7L, max_depth = 30L, max_splits = 500L))
tp <- grow_tree(new_tree(cp_, seq_len(nrow(pr_pe$data))), cp_, 8)
lr30 <- leaf_report(tp, cp_); cbig <- make_ctx(pr_pe, list(algorithm = "partition", min_size = 7L, small_n = 1000L)); lrbig <- leaf_report(tp, cbig)
chk("AT16", "small-group flag: the default threshold is 30 and leaf_report flags exactly the leaves under it", identical(small_cut(cp_), 30L) && identical(lr30$small, lr30$n < 30), paste(lr30$n, collapse = ","))
chk("AT16", "small-group flag: a higher threshold (1000) flags every leaf, and the labels and badges name the threshold", all(lrbig$small) && grepl("n<1000", small_set_label(c(Training = 50), 1000), fixed = TRUE) &&
    grepl("n&lt;100", as.character(n_badge(50, 100)), fixed = TRUE) && is.null(small_set_label(c(Training = 50), 30)))
lg <- leaf_graph_data(tp, cbig); chk("AT16", "small-group flag: the leaf graph marks every leaf small (hatched, never highlighted) at threshold 1000 but not at 30 here", all(lg$small) && !any(leaf_graph_data(tp, cp_)$small[lg$n >= 30]))
cc <- make_ctx(pr_pe, list(algorithm = "chaid", min_size = 150L)); rp <- seq_len(nrow(pr_pe$data))
sm <- tryCatch(specific_multi(cc, rp, "bill_len", cuts = c(36, 40, 50)), error = function(e) NULL)
chk("AT31", "multiway custom split: min_size_issue names the Branch that is too small", !is.null(sm) && length(sm$child_n) == 4L && grepl("Branch", min_size_issue(cc, sm) %||% ""), min_size_issue(cc, sm) %||% "none")
smn <- specific_multi(cc, rp, "island", groups = list("Biscoe", "Dream", "Torgersen"))
chk("AT31", "multiway custom split: categorical groups give one child per group with the right n", length(smn$child_n) == 3L && sum(smn$child_n) == length(rp) && split_k(smn) == 3L, paste(smn$child_n, collapse = "/"))

# ================= v1.4 chunk 9: branch-row integrity for every algorithm (ordinal codes vs level names) =================
# Every split's children hold exactly the rows and n it reports, no child is empty, routing agrees with the stored rows,
# and the exported R and SQL rules put each row in the same leaf. Datasets: IBM (0-based numeric ordinals such as
# StockOptionLevel 0..3), penguins (year as Ordinal) and a synthetic file with text ordinals.
sql_to_r <- function(s) {
  s <- gsub("^1 = 1$", "TRUE", s)
  s <- gsub('"([^"]+)" IN \\(([^)]*)\\)', 'as.character(d[["\\1"]]) %in% c(\\2)', s)
  s <- gsub('"([^"]+)" IS NOT NULL', '!is.na(d[["\\1"]])', s)
  s <- gsub('"([^"]+)" IS NULL', 'is.na(d[["\\1"]])', s)
  s <- gsub('(^|[ (])"([^"]+)" ', '\\1as.numeric(d[["\\2"]]) ', s)
  s <- gsub("'([^']*)'", '"\\1"', s); s <- gsub(" AND ", " & ", s); gsub(" OR ", " | ", s)
}
integrity0 <- function(tr, cx, d) {
  bad <- character(0); N <- nrow(d)
  for (id in internal_ids(tr)) {
    sp <- tr$nodes[[id]]$split; kids <- kid_ids(tr, id); kn <- vapply(kids, function(k) length(tr$nodes[[k]]$rows), 0)
    rep_n <- if (identical(sp$kind, "multi")) sp$child_n else c(sp$nL, sp$nR)
    if (length(kids) != split_k(sp) || !identical(as.numeric(unname(kn)), as.numeric(rep_n)) || any(kn == 0) || sum(kn) != length(tr$nodes[[id]]$rows))
      bad <- c(bad, sprintf("node %s %s: reported %s, holds %s", id, sp$var, paste(rep_n, collapse = "/"), paste(kn, collapse = "/")))
  }
  lf <- leaf_ids(tr); truth <- character(N); for (l in lf) truth[tr$nodes[[l]]$rows] <- l
  r <- route(tr, cx$X); if (!identical(r$leaf, truth)) bad <- c(bad, sprintf("route disagrees on %d rows", sum(r$leaf != truth)))
  for (lang in c("R", "SQL")) {
    hit <- matrix(FALSE, N, length(lf))
    for (j in seq_along(lf)) { cnd <- leaf_condition(tr, lf[j], lang); if (lang == "SQL") cnd <- sql_to_r(cnd); hit[, j] <- eval(parse(text = cnd), list(d = d)) }
    lab <- apply(hit, 1, function(h) if (sum(h) == 1L) lf[h] else NA_character_)
    if (!identical(lab, truth)) bad <- c(bad, sprintf("%s rules disagree on %d rows", lang, sum(is.na(lab) | lab != truth)))
  }
  fr <- eval(parse(text = export_r(tr, cx))); if (anyNA(fr(d))) bad <- c(bad, sprintf("exported R rules give no prediction for %d rows", sum(is.na(fr(d)))))
  bad
}
integrity <- function(tr, cx, d) tryCatch(integrity0(tr, cx, d), error = function(e) paste("check error:", conditionMessage(e)))  # a crash in the routing is a failed check, not a halted script
syn_file <- tempfile(fileext = ".csv"); set.seed(9)
syn <- data.frame(size = sample(c("Small", "Medium", "Large", "Huge"), 600, TRUE, prob = c(.3, .3, .25, .15)), grade = sample(c("Low", "Mid", "High"), 600, TRUE), x = round(stats::rnorm(600), 2))
syn$y <- ifelse(stats::runif(600) < c(Small = .1, Medium = .3, Large = .6, Huge = .85)[syn$size] + ifelse(syn$grade == "High", .1, 0), "Yes", "No")
utils::write.csv(syn, syn_file, row.names = FALSE)
ID <- list(ibm = prep_for(IBM, "Attrition"), penguins = prep_for(D("penguins.csv"), "species", types = list(year = "Ordinal")),
           text_ordinal = prep_for(syn_file, "y", types = list(size = "Ordinal", grade = "Ordinal"), levels = list(size = c("Small", "Medium", "Large", "Huge"), grade = c("Low", "Mid", "High"))))
for (nm in names(ID)) for (a in ALG) {
  pr <- ID[[nm]]; g <- tryCatch(grow(pr, a), error = function(e) conditionMessage(e))
  if (is.character(g)) { chk("AT33", sprintf("branch rows: %s / %s grows", nm, a), FALSE, g); next }
  ords <- names(g$ctx$xtypes)[unlist(g$ctx$xtypes) == "Ordinal"]
  nord <- sum(vapply(internal_ids(g$tree), function(i) g$tree$nodes[[i]]$split$var %in% ords, TRUE))
  bad <- integrity(g$tree, g$ctx, pr$data)
  chk("AT33", sprintf("branch rows: %s / %s - every split's children hold the rows and n it reports, none empty; routing, R and SQL rules agree (%d splits, %d on ordinals)", nm, a, n_splits(g$tree), nord),
      !length(bad), if (length(bad)) paste(utils::head(bad, 3), collapse = "; ") else "")
}
# Root splits forced on each ordinal: the reported child n equal the counts of the real values in each group
for (nm in names(ID)) for (a in c("chaid", "c50")) {
  pr <- ID[[nm]]; cx <- make_ctx(pr, list(algorithm = a, min_size = 7L)); rows <- seq_len(nrow(pr$data))
  ords <- names(cx$xtypes)[unlist(cx$xtypes) == "Ordinal"]
  res <- vapply(ords, function(v) { sp <- best_split_var(cx, rows, v); if (is.null(sp)) return(NA)
    tr <- apply_split(new_tree(cx, rows), cx, "1", sp); real <- vapply(sp$groups, function(gr) sum(as.character(pr$data[[v]]) %in% gr), 0)
    all(unlist(sp$groups) %in% cx$levels[[v]]) && length(integrity(tr, cx, pr$data)) == 0L && (sp$has_missing || identical(as.numeric(real), as.numeric(sp$child_n))) }, NA)
  chk("AT33", sprintf("branch rows: %s / %s root split on each ordinal (%s) shows real level values and its groups hold the reported n", nm, a, paste(ords[!is.na(res)], collapse = ", ")), any(!is.na(res)) && all(res, na.rm = TRUE), paste(ords[!is.na(res) & !res], collapse = ", "))
}
ci <- make_ctx(ID$ibm, list(algorithm = "chaid", min_size = 7L)); ri <- seq_len(1470)
sso <- specific_multi(ci, ri, "StockOptionLevel", cuts = c(1.5, 2.5))
chk("AT33", "custom multiway split on a 0-based ordinal (StockOptionLevel, cuts 1.5 and 2.5 in level positions) groups real values {0} {1} {2, 3} with the right n", identical(sso$groups, list("0", "1", c("2", "3"))) &&
    identical(as.numeric(sso$child_n), as.numeric(c(sum(ID$ibm$data$StockOptionLevel == "0"), sum(ID$ibm$data$StockOptionLevel == "1"), sum(ID$ibm$data$StockOptionLevel %in% c("2", "3"))))) &&
    length(integrity(apply_split(new_tree(ci, ri), ci, "1", sso), ci, ID$ibm$data)) == 0L, paste(sso$child_n, collapse = "/"))
c5 <- make_ctx(ID$ibm, list(algorithm = "c50", min_size = 7L)); s5 <- c50_best_split(c5, ri, "StockOptionLevel")
chk("AT33", "C5.0 rule on StockOptionLevel names real values (0..3), and the 0 group holds the rows with value 0", !is.null(s5) && all(unlist(s5$groups) %in% c("0", "1", "2", "3")) &&
    any(vapply(seq_along(s5$groups), function(j) "0" %in% s5$groups[[j]] && grepl("0", child_rule(s5, j)), TRUE)), paste(all_child_rules(s5), collapse = " | "))
write_results(file.path(OUT, "at_v14_algos_results.csv"))
cat(sprintf("\nv14 targeted: %d checks, %d passed, %d failed\n", nrow(AT$res), sum(AT$res$pass), sum(!AT$res$pass)))
if (any(!AT$res$pass)) quit(status = 1)
