# Decision Tree Pro: export the tree as R code and SQL CASE WHEN rules.

cond_for <- function(sp, side, lang) {
  v <- sp$var
  vq <- if (lang == "R") paste0("d[[\"", v, "\"]]") else paste0("\"", gsub("\"", "\"\"", v), "\"")
  isna <- if (lang == "R") paste0("is.na(", vq, ")") else paste0(vq, " IS NULL")
  lit <- function(x) if (lang == "R") paste0("\"", gsub("\"", "\\\\\"", x), "\"") else paste0("'", gsub("'", "''", x), "'")
  if (identical(sp$kind, "multi")) {   # side is the branch number
    j <- side; k <- split_k(sp)
    if (!is.null(sp$cuts) && is.null(sp$groups)) {
      xn <- if (lang == "R") paste0("as.numeric(", vq, ")") else vq
      lo <- if (j > 1) paste0(xn, " >= ", format(sp$cuts[j - 1], digits = 15)); hi <- if (j < k) paste0(xn, " < ", format(sp$cuts[j], digits = 15))
      base <- paste(c(lo, hi), collapse = if (lang == "R") " & " else " AND ")
    } else {
      lv <- sp$groups[[j]]
      base <- if (lang == "R") paste0(vq, " %in% c(", paste(vapply(lv, lit, ""), collapse = ", "), ")") else paste0(vq, " IN (", paste(vapply(lv, lit, ""), collapse = ", "), ")")
    }
    goes_missing <- j == (sp$miss_child %||% 0)
    if (lang == "R") return(if (goes_missing) paste0("(", isna, " | (", base, "))") else paste0("(!", isna, " & (", base, "))"))
    return(if (goes_missing) paste0("(", isna, " OR (", base, "))") else paste0("(", vq, " IS NOT NULL AND ", base, ")"))
  }
  if (sp$kind == "cut" && sp$xtype == "Continuous") {
    base <- paste0(vq, if (side == "L") " < " else " >= ", format(sp$cut, digits = 15))
  } else {
    lv <- if (side == "L") sp$left_levels else sp$right_levels
    base <- if (lang == "R") paste0(vq, " %in% c(", paste(vapply(lv, lit, ""), collapse = ", "), ")")
            else paste0(vq, " IN (", paste(vapply(lv, lit, ""), collapse = ", "), ")")
  }
  goes_missing <- (side == "L") == isTRUE(sp$miss_left)
  if (lang == "R") {
    if (goes_missing) paste0("(", isna, " | (", base, "))") else paste0("(!", isna, " & (", base, "))")
  } else {
    if (goes_missing) paste0("(", isna, " OR (", base, "))") else paste0("(", vq, " IS NOT NULL AND ", base, ")")
  }
}

leaf_condition <- function(tree, id, lang) {
  num <- as.numeric(id); parts <- character(0)
  while (num > 1) {
    B <- tree_B(tree); par <- floor(num / B); sp <- tree$nodes[[format(par, scientific = FALSE, trim = TRUE)]]$split
    j <- num - B * par + 1
    parts <- c(cond_for(sp, if (identical(sp$kind, "multi")) j else if (j == 1) "L" else "R", lang), parts)
    num <- par
  }
  if (!length(parts)) (if (lang == "R") "rep(TRUE, nrow(d))" else "1 = 1") else paste(parts, collapse = if (lang == "R") " & " else " AND ")
}

leaf_value <- function(tree, ctx, id) {
  s <- tree$nodes[[id]]$summary
  if (ctx$tree_type == "regression") format(s$mean, digits = 15) else ctx$ylev[which.max(leaf_prob(tree, id))]
}

export_r <- function(tree, ctx) {
  lv <- leaf_ids(tree); lv <- lv[order(as.numeric(lv))]
  reg <- ctx$tree_type == "regression"
  lines <- c("# Decision Tree Pro: tree rules as R code. d is a data.frame with the predictor columns.",
             "# Ordinal predictors are compared by level name.",
             "predict_tree_rules <- function(d) {",
             if (reg) "  out <- rep(NA_real_, nrow(d))" else "  out <- rep(NA_character_, nrow(d))")
  for (id in lv) {
    val <- leaf_value(tree, ctx, id)
    lines <- c(lines, sprintf("  # Leaf %s (n = %d)", id, tree$nodes[[id]]$summary$n),
               sprintf("  out[%s] <- %s", leaf_condition(tree, id, "R"), if (reg) val else paste0("\"", val, "\"")))
  }
  c(lines, "  out", "}")
}

export_sql <- function(tree, ctx) {
  lv <- leaf_ids(tree); lv <- lv[order(as.numeric(lv))]
  reg <- ctx$tree_type == "regression"
  c("-- Decision Tree Pro: tree rules as SQL", "CASE",
    vapply(lv, function(id) sprintf("  WHEN %s THEN %s  -- leaf %s, n = %d", leaf_condition(tree, id, "SQL"),
      if (reg) leaf_value(tree, ctx, id) else paste0("'", leaf_value(tree, ctx, id), "'"), id, tree$nodes[[id]]$summary$n), ""),
    "END AS predicted")
}
