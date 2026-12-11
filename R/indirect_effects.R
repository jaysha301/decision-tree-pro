# Decision Tree Pro v1.5: Indirect Effects (mediation and path analysis) core.
# Three methods share one data prep and one result shape:
#   "sobel"     Classic regression steps (c, a, b, c') with the analytical Sobel test.
#   "mediation" Bootstrap causal mediation (mediation package: ACME, ADE, total, proportion mediated).
#   "lavaan"    Path analysis / SEM (lavaan) with one or more mediators (parallel or serial) and controls.
# build_indirect_svg() draws the path diagram, build_indirect_decomp_plot() the effect decomposition chart.
# R 4.0 compatible (no native pipe, no backslash lambdas). mediation and lavaan are optional (Suggests).

IE_COL <- list(pos = "#1B365D", neg = "#C2410C", ns = "#94A3B8", ink = "#1F2937", mute = "#64748B", line = "#CBD5E1", soft = "#F1F5F9")
IE_MAX_SIMS <- 2000L        # mediation package bootstrap cap
IE_MAX_BOOT_LAVAAN <- 1000L # lavaan bootstrap cap
IE_MAX_MEDIATORS <- 4L
IE_ARROW <- "\u2192"; IE_TIMES <- "\u00d7"

# ---------------- small helpers ----------------
ie_stars <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "***", ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", ""))))
ie_num <- function(x, digits = NULL) {
  vapply(x, function(v) {
    if (is.null(v) || length(v) != 1L || is.na(v) || !is.finite(v)) return("n/a")
    d <- if (!is.null(digits)) digits else if (v == 0) 2 else if (abs(v) >= 100) 1 else if (abs(v) >= 1) 2 else if (abs(v) >= 0.01) 3 else 4
    formatC(v, format = "f", digits = d)
  }, "")
}
ie_pfmt <- function(p) ifelse(is.na(p), "n/a", ifelse(p < 0.001, "< 0.001", formatC(p, format = "f", digits = 3)))
ie_n <- function(n) format(n, big.mark = ",", trim = TRUE)
ie_xml <- function(s) { s <- gsub("&", "&amp;", as.character(s), fixed = TRUE); s <- gsub("<", "&lt;", s, fixed = TRUE); s <- gsub(">", "&gt;", s, fixed = TRUE); gsub("\"", "&quot;", s, fixed = TRUE) }
ie_trunc <- function(s, n = 20L) ifelse(nchar(s) > n, paste0(substr(s, 1, n - 1L), "\u2026"), s)
ie_join <- function(v) if (length(v) <= 1L) paste(v) else paste0(paste(v[-length(v)], collapse = ", "), " and ", v[length(v)])
ie_mk <- function(...) as.data.frame(list(...), stringsAsFactors = FALSE)
ie_with_seed <- function(seed, expr) {
  if (is.null(seed) || is.na(seed)) return(expr)
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv()) else NULL
  on.exit({ if (had) assign(".Random.seed", old, envir = globalenv()) else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv()) }, add = TRUE)
  set.seed(seed)
  force(expr)
}

# ---------------- 1. validation and complete-case prep ----------------
# Encodes one variable: continuous, or binary coded 0/1 (event level = 1). Returns list(values, type, event, ref).
ie_encode <- function(v, nm, event = NULL) {
  if (is.logical(v)) return(list(values = as.numeric(v), type = "binary", event = "TRUE", ref = "FALSE"))
  if (is.numeric(v)) {
    u <- sort(unique(v[!is.na(v)]))
    if (length(u) < 2L) stop("'", nm, "' has fewer than two distinct values, so it cannot be analysed.", call. = FALSE)
    if (length(u) == 2L) {
      ev <- suppressWarnings(as.numeric(event))
      ev <- if (length(ev) == 1L && !is.na(ev) && ev %in% u) ev else u[2]
      return(list(values = as.numeric(v == ev), type = "binary", event = format(ev), ref = format(setdiff(u, ev))))
    }
    return(list(values = as.numeric(v), type = "continuous", event = NA_character_, ref = NA_character_))
  }
  f <- factor(as.character(v)); lv <- levels(f)
  if (length(lv) < 2L) stop("'", nm, "' has fewer than two distinct values, so it cannot be analysed.", call. = FALSE)
  if (length(lv) > 2L) return(list(values = f, type = "multi", event = NA_character_, ref = lv[1], levels = lv))
  ev <- if (!is.null(event) && length(event) == 1L && as.character(event) %in% lv) as.character(event)
        else if (any(grepl("^(yes|y|true|1)$", lv, ignore.case = TRUE))) lv[grepl("^(yes|y|true|1)$", lv, ignore.case = TRUE)][1] else lv[2]
  list(values = as.numeric(as.character(v) == ev), type = "binary", event = ev, ref = setdiff(lv, ev))
}

prep_indirect_data <- function(df, x, mediators, y, covariates = NULL, method = c("sobel", "mediation", "lavaan"),
                               path_mode = c("parallel", "serial"), y_event = NULL, m_event = NULL) {
  method <- match.arg(method); path_mode <- match.arg(path_mode)
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  mediators <- unique(as.character(mediators)); mediators <- mediators[nzchar(mediators)]
  covariates <- unique(as.character(covariates)); covariates <- covariates[nzchar(covariates)]
  if (length(x) != 1L || !nzchar(x)) stop("Pick one predictor (X).", call. = FALSE)
  if (length(y) != 1L || !nzchar(y)) stop("Pick one outcome (Y).", call. = FALSE)
  if (!length(mediators)) stop("Pick at least one mediator (M).", call. = FALSE)
  allv <- c(x, mediators, y, covariates)
  if (anyDuplicated(allv)) stop("The predictor, mediator(s), outcome and controls must all be different columns (repeated: ", paste(unique(allv[duplicated(allv)]), collapse = ", "), ").", call. = FALSE)
  miss <- setdiff(allv, names(df)); if (length(miss)) stop("Column(s) not found in the data: ", paste(miss, collapse = ", "), ".", call. = FALSE)
  if (method != "lavaan" && length(mediators) > 1L) stop("This method takes one mediator. Use Path analysis (lavaan) for several mediators.", call. = FALSE)
  if (length(mediators) > IE_MAX_MEDIATORS) stop("Use at most ", IE_MAX_MEDIATORS, " mediators.", call. = FALSE)
  mi <- paste0("M", seq_along(mediators))
  dat <- data.frame(X = rep(NA_real_, nrow(df))); types <- character(0); events <- list(); labels <- character(0); notes <- character(0)
  add <- function(id, orig, enc, role) {
    dat[[id]] <<- enc$values; types[id] <<- enc$type; labels[id] <<- orig
    if (enc$type == "binary") {
      events[[id]] <<- list(event = enc$event, ref = enc$ref)
      notes <<- c(notes, sprintf("%s '%s' is binary: coded 1 = %s, 0 = %s.", role, orig, enc$event, enc$ref))
    }
  }
  ex <- ie_encode(df[[x]], x); if (ex$type == "multi") stop("The predictor '", x, "' has more than two categories. Use a numeric or two-level predictor.", call. = FALSE); add("X", x, ex, "Predictor")
  for (i in seq_along(mediators)) {
    ev <- if (!is.null(names(m_event)) && mediators[i] %in% names(m_event)) m_event[[mediators[i]]] else if (length(m_event) >= 1L && is.null(names(m_event))) m_event[1] else NULL
    em <- ie_encode(df[[mediators[i]]], mediators[i], ev)
    if (em$type == "multi") stop("The mediator '", mediators[i], "' has more than two categories. Use a numeric or two-level mediator.", call. = FALSE)
    add(mi[i], mediators[i], em, "Mediator")
  }
  ey <- ie_encode(df[[y]], y, y_event); if (ey$type == "multi") stop("The outcome '", y, "' has more than two categories. Use a numeric or two-level outcome.", call. = FALSE); add("Y", y, ey, "Outcome")
  ci <- character(0)
  for (cv in covariates) {
    ec <- ie_encode(df[[cv]], cv)
    if (ec$type == "multi") {
      for (lv in ec$levels[-1]) {
        id <- paste0("C", length(ci) + 1L); ci <- c(ci, id)
        dat[[id]] <- as.numeric(ec$values == lv); types[id] <- "binary"; labels[id] <- paste0(cv, " = ", lv)
      }
      notes <- c(notes, sprintf("Control '%s' has %d categories: dummy-coded against '%s'.", cv, length(ec$levels), ec$ref))
    } else { id <- paste0("C", length(ci) + 1L); ci <- c(ci, id); add(id, cv, ec, "Control") }
  }
  n_total <- nrow(df); keep <- stats::complete.cases(dat); n_complete <- sum(keep); n_dropped <- n_total - n_complete
  d <- dat[keep, , drop = FALSE]; rownames(d) <- NULL
  if (n_complete < max(5L, length(ci) + length(mediators) + 4L)) stop("Only ", n_complete, " complete rows: too few to fit these models.", call. = FALSE)
  for (id in names(d)) if (stats::sd(d[[id]]) == 0) stop("'", labels[[id]], "' has no variation among the complete rows, so it cannot be analysed.", call. = FALSE)
  if (n_dropped > 0L) notes <- c(notes, sprintf("%s of %s rows had a missing value in these columns and were left out (complete cases only).", ie_n(n_dropped), ie_n(n_total)))
  list(data = d, labels = labels, types = types, events = events, x = "X", mediators = mi, y = "Y", covariates = ci,
       method = method, path_mode = path_mode, n_total = n_total, n_complete = n_complete, n_dropped = n_dropped,
       small_n_warning = n_complete < 30L, notes = notes)
}

# ---------------- shared model helpers ----------------
ie_fit <- function(lhs, rhs, d, type) {
  f <- stats::as.formula(paste(lhs, "~", paste(rhs, collapse = " + ")))
  # do.call keeps the formula and data inside the call, so mediation::mediate can refit the models on bootstrap samples
  if (type != "binary") return(do.call(stats::lm, list(formula = f, data = d)))
  warns <- character(0)
  fit <- withCallingHandlers(do.call(stats::glm, list(formula = f, data = d, family = stats::binomial())),
                             warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") })
  # Separation or non-convergence gives huge, meaningless coefficients: stop with a plain message instead.
  fp <- stats::fitted(fit); se <- suppressWarnings(summary(fit)$coefficients[, 2])
  bad <- !isTRUE(fit$converged) || any(!is.finite(fp)) || any(fp < 1e-8 | fp > 1 - 1e-8) || any(!is.finite(se)) || any(se > 1e3, na.rm = TRUE) ||
    any(grepl("fitted probabilities numerically 0 or 1|did not converge", warns))
  if (bad) stop("Logistic model could not be reliably estimated (complete or quasi-complete separation or non-convergence). Try a different variable, add or remove controls, or check for a near-identical predictor and outcome.", call. = FALSE)
  fit
}
# Low event count: a binary outcome or mediator with fewer than 20 events or fewer than 20 non-events.
ie_low_event_notes <- function(prep) {
  out <- character(0)
  for (id in c(prep$mediators, prep$y)) if (identical(prep$types[[id]], "binary")) {
    v <- prep$data[[id]]; k1 <- sum(v == 1); k0 <- sum(v == 0)
    if (min(k1, k0) < 20L) out <- c(out, sprintf("Low event count in %s '%s' (only %s %s and %s %s): logistic estimates and confidence intervals may be unstable.",
      if (id == prep$y) "binary outcome" else "binary mediator", prep$labels[[id]], ie_n(k1), if (k1 == 1L) "event" else "events", ie_n(k0), if (k0 == 1L) "non-event" else "non-events"))
  }
  out
}
# One coefficient with SE, test statistic, p, 95% CI (t for lm, Wald z for glm) and a standardized beta.
ie_coef <- function(model, term, d) {
  s <- summary(model)$coefficients
  est <- s[term, 1]; se <- s[term, 2]; stat <- s[term, 3]; p <- s[term, 4]
  if (inherits(model, "glm")) {
    z <- stats::qnorm(0.975); lo <- est - z * se; hi <- est + z * se
    sd_out <- sqrt(stats::var(stats::predict(model, type = "link")) + pi^2 / 3)
  } else {
    ci <- stats::confint(model)[term, ]; lo <- ci[[1]]; hi <- ci[[2]]; sd_out <- stats::sd(model$model[[1]])
  }
  ie_mk(est = est, se = se, stat = stat, p = p, lo = lo, hi = hi, std = est * stats::sd(d[[term]]) / sd_out)
}
# Percent mediated with guards. Returns list(value, note, suppression).
ie_pct <- function(ind, direct, total, scale_ok = TRUE, guard_sign = TRUE) {
  if (!scale_ok) return(list(value = NA_real_, note = "Percent mediated is not reported because the mediator is binary (its path is on a different scale).", suppression = FALSE))
  if (!all(is.finite(c(ind, total)))) return(list(value = NA_real_, note = NULL, suppression = FALSE))
  if (abs(total) < 1e-8 * max(1, abs(ind), abs(direct), na.rm = TRUE)) return(list(value = NA_real_, note = "Percent mediated is not reported because the total effect is essentially zero.", suppression = FALSE))
  if (guard_sign && is.finite(direct) && direct != 0 && sign(ind) != sign(direct))
    return(list(value = NA_real_, note = "The indirect and direct effects have opposite signs (inconsistent mediation or suppression), so percent mediated is not meaningful.", suppression = TRUE))
  v <- 100 * ind / total
  if (guard_sign && (v < -0.001 || v > 100.001)) return(list(value = NA_real_, note = "Percent mediated falls outside 0-100% on this scale, so it is not reported.", suppression = FALSE))
  list(value = v, note = NULL, suppression = FALSE)
}
ie_drow <- function(effect, kind, estimate, std = NA_real_, se = NA_real_, stat = NA_real_, p = NA_real_, lo = NA_real_, hi = NA_real_, pct = NA_real_, pct_lo = NA_real_, pct_hi = NA_real_)
  ie_mk(effect = effect, kind = kind, estimate = estimate, std = std, se = se, stat = stat, p = p, lo = lo, hi = hi, pct = pct, pct_lo = pct_lo, pct_hi = pct_hi)
ie_prow <- function(from, to, label, display, r) ie_mk(from = from, to = to, label = label, display = display, est = r$est, std = r$std, se = r$se, stat = r$stat, p = r$p, lo = r$lo, hi = r$hi)

ie_finish <- function(method, prep, paths, decomp, equations = NULL, extra = list(), effect_scale = "units of the outcome") {
  dc <- decomp; ind <- dc[dc$kind == "indirect_total", ][1, ]; dir <- dc[dc$kind == "direct", ][1, ]
  supp <- is.finite(ind$estimate) && is.finite(dir$estimate) && ind$estimate != 0 && dir$estimate != 0 && sign(ind$estimate) != sign(dir$estimate)
  res <- c(list(method = method, n_total = prep$n_total, n_complete = prep$n_complete, n_dropped = prep$n_dropped, small_n_warning = prep$small_n_warning,
                labels = list(x = prep$labels[["X"]], y = prep$labels[["Y"]], m = unname(prep$labels[prep$mediators]), covs = unname(prep$labels[prep$covariates])),
                mediators = prep$mediators, covariates = prep$covariates, path_mode = prep$path_mode, types = prep$types, events = prep$events,
                paths = paths, decomp = decomp, equations = equations, suppression = supp, effect_scale = effect_scale, notes = prep$notes), extra)
  res$low_event_notes <- ie_low_event_notes(prep)
  res$takeaway <- ie_takeaway(res)
  res
}

# ---------------- plain-language takeaway ----------------
ie_takeaway <- function(res) {
  dc <- res$decomp; lab <- res$labels
  ind <- dc[dc$kind == "indirect_total", ][1, ]; dir <- dc[dc$kind == "direct", ][1, ]; tot <- dc[dc$kind == "total", ][1, ]
  sig <- function(p) !is.na(p) && p < 0.05
  nm <- length(lab$m)
  through <- if (nm == 1L) lab$m else paste0(nm, " mediators (", ie_join(lab$m), ")")
  ci_txt <- function(r) sprintf("95%% CI %s to %s", ie_num(r$lo), ie_num(r$hi))
  headline <- if (isTRUE(res$suppression) && sig(ind$p)) sprintf("The indirect and direct effects of %s on %s pull in opposite directions (inconsistent mediation).", lab$x, lab$y)
    else if (sig(ind$p) && sig(dir$p)) sprintf("Part of the effect of %s on %s runs through %s, and %s still has a direct effect.", lab$x, lab$y, through, lab$x)
    else if (sig(ind$p)) sprintf("The effect of %s on %s runs mainly through %s; no clear direct effect remains.", lab$x, lab$y, through)
    else sprintf("No clear indirect effect of %s on %s through %s.", lab$x, lab$y, through)
  pct_txt <- if (is.finite(ind$pct)) sprintf(" About %.0f%% of the total effect is indirect.", ind$pct) else ""
  summary <- sprintf("Indirect effect %s (%s, p %s %s); direct effect %s (p %s %s); total effect %s (p %s %s). Based on %s complete cases.%s",
                     ie_num(ind$estimate), ci_txt(ind), if (is.na(ind$p) || ind$p < 0.001) "" else "=", ie_pfmt(ind$p),
                     ie_num(dir$estimate), if (is.na(dir$p) || dir$p < 0.001) "" else "=", ie_pfmt(dir$p),
                     ie_num(tot$estimate), if (is.na(tot$p) || tot$p < 0.001) "" else "=", ie_pfmt(tot$p), ie_n(res$n_complete), pct_txt)
  summary <- gsub("p  ", "p ", summary, fixed = TRUE)
  warn <- character(0)
  if (isTRUE(res$small_n_warning)) warn <- c(warn, sprintf("Very small group, results unreliable: only n = %d complete cases.", res$n_complete))
  warn <- c(warn, res$low_event_notes)
  if (isTRUE(res$suppression)) warn <- c(warn, "The indirect and direct effects have opposite signs (inconsistent mediation or suppression), so percent mediated is not reported.")
  keep <- c("Statistical mediation shows a pattern that fits a causal story; it does not prove causation, especially with data collected at one point in time.", res$method_notes, res$notes)
  list(headline = headline, summary = summary, warnings = warn, keep_in_mind = unique(keep[nzchar(keep)]))
}

# ---------------- 2. Classic regression + Sobel ----------------
run_indirect_sobel <- function(prep) {
  d <- prep$data; cv <- prep$covariates; tM <- prep$types[["M1"]]; tY <- prep$types[["Y"]]
  mc <- ie_fit("Y", c("X", cv), d, tY); ma <- ie_fit("M1", c("X", cv), d, tM); mb <- ie_fit("Y", c("X", "M1", cv), d, tY)
  cc <- ie_coef(mc, "X", d); aa <- ie_coef(ma, "X", d); bb <- ie_coef(mb, "M1", d); cp <- ie_coef(mb, "X", d)
  lb <- prep$labels; ctl <- if (length(cv)) paste0(" + controls (", length(cv), ")") else ""
  mod <- function(type) if (type == "binary") "Logistic (glm)" else "Linear (lm)"
  eq <- function(step, title, path, term, f, type, r) cbind(ie_mk(step = step, title = title, path = path, term = term, equation = f, model = mod(type)), r, ie_mk(n = nrow(d)))
  equations <- rbind(
    eq(1, "Total effect", "c", lb[["X"]], paste0(lb[["Y"]], " ~ ", lb[["X"]], ctl), tY, cc),
    eq(2, "Predictor to mediator", "a", lb[["X"]], paste0(lb[["M1"]], " ~ ", lb[["X"]], ctl), tM, aa),
    eq(3, "Mediator to outcome", "b", lb[["M1"]], paste0(lb[["Y"]], " ~ ", lb[["X"]], " + ", lb[["M1"]], ctl), tY, bb),
    eq(3, "Direct effect", "c'", lb[["X"]], paste0(lb[["Y"]], " ~ ", lb[["X"]], " + ", lb[["M1"]], ctl), tY, cp))
  rownames(equations) <- NULL
  ind <- aa$est * bb$est; se <- sqrt(bb$est^2 * aa$se^2 + aa$est^2 * bb$se^2); z <- ind / se; p <- 2 * stats::pnorm(-abs(z))
  zc <- stats::qnorm(0.975); lo <- ind - zc * se; hi <- ind + zc * se; ind_std <- aa$std * bb$std
  scale_ok <- tM == "continuous"
  pc <- ie_pct(ind, cp$est, cc$est, scale_ok)
  mnotes <- character(0)
  if (tY == "binary" || tM == "binary") mnotes <- c(mnotes, if (tY == "binary" && tM == "continuous") "The outcome is binary, so paths b, c and c' are log-odds from logistic regression and a is in mediator units. The indirect effect a x b is in log-odds and only approximately equals c - c'."
    else "A binary mediator and/or outcome makes the paths sit on different scales (log-odds or mediator units). The Sobel product a x b is an approximation here; Bootstrap causal mediation puts everything on the outcome scale.")
  else mnotes <- c(mnotes, "With a continuous outcome and mediator and the same rows in every step, the total effect equals the direct effect plus a x b exactly.")
  if (!is.null(pc$note)) mnotes <- c(mnotes, pc$note)
  mnotes <- c(mnotes, "The Sobel test assumes the indirect effect is normally distributed, which is often not true in smaller samples. Check it against the bootstrap methods.")
  decomp <- rbind(
    ie_drow("Direct effect (c')", "direct", cp$est, cp$std, cp$se, cp$stat, cp$p, cp$lo, cp$hi),
    ie_drow(paste0("Indirect effect (a ", IE_TIMES, " b)"), "indirect_total", ind, ind_std, se, z, p, lo, hi, pct = pc$value),
    ie_drow("Total effect (c)", "total", cc$est, cc$std, cc$se, cc$stat, cc$p, cc$lo, cc$hi))
  paths <- rbind(ie_prow("X", "M1", "a", "a", aa), ie_prow("M1", "Y", "b", "b", bb), ie_prow("X", "Y", "c_prime", "c'", cp))
  ie_finish("sobel", prep, paths, decomp, equations,
            extra = list(sobel = list(indirect = ind, se = se, z = z, p = p, lo = lo, hi = hi, c_minus_cprime = cc$est - cp$est), method_notes = mnotes, models = list(total = mc, a = ma, b = mb)),
            effect_scale = if (tY == "binary") "log-odds of the outcome" else "units of the outcome")
}

# ---------------- 3. Bootstrap causal mediation (mediation package) ----------------
run_indirect_mediation <- function(prep, sims = 500, seed = 2026) {
  if (!requireNamespace("mediation", quietly = TRUE)) stop("The 'mediation' package is not installed. Install it with install.packages(\"mediation\") to use Bootstrap causal mediation.", call. = FALSE)
  sims <- as.integer(max(20L, min(IE_MAX_SIMS, round(as.numeric(sims)))))
  d <- prep$data; cv <- prep$covariates; tM <- prep$types[["M1"]]; tY <- prep$types[["Y"]]
  ma <- ie_fit("M1", c("X", cv), d, tM); mb <- ie_fit("Y", c("X", "M1", cv), d, tY)
  # Continuous X: compare the sample mean with mean + 1 (the package default 0 vs 1 can fall outside the data).
  contrast <- NULL
  if (identical(prep$types[["X"]], "continuous")) {
    mu <- mean(d$X, na.rm = TRUE); contrast <- list(control = mu, treat = mu + 1)
    md <- ie_with_seed(seed, suppressWarnings(suppressMessages(mediation::mediate(ma, mb, treat = "X", mediator = "M1", control.value = mu, treat.value = mu + 1, boot = TRUE, sims = sims))))
  } else md <- ie_with_seed(seed, suppressWarnings(suppressMessages(mediation::mediate(ma, mb, treat = "X", mediator = "M1", boot = TRUE, sims = sims))))
  se_of <- function(s) if (is.null(s)) NA_real_ else stats::sd(s)
  cp <- ie_coef(mb, "X", d); aa <- ie_coef(ma, "X", d); bb <- ie_coef(mb, "M1", d)
  sdx <- stats::sd(d$X); sdy <- stats::sd(d$Y); stdz <- function(v) if (tY == "continuous") v * sdx / sdy else NA_real_
  pct <- 100 * md$n.avg; pct_ci <- 100 * md$n.avg.ci
  ctxt <- if (!is.null(contrast)) sprintf(" Contrast: %s from its mean (%s) to mean + 1 (%s).", prep$labels[["X"]], ie_num(contrast$control, 1), ie_num(contrast$treat, 1))
    else sprintf(" Contrast: %s from %s (0) to %s (1).", prep$labels[["X"]], prep$events$X$ref, prep$events$X$event)
  mnotes <- c(paste0(sprintf("Bootstrap causal mediation with %s simulations (percentile 95%% intervals; seed %s). Effects are for a 1-unit increase in the predictor, on the outcome scale.", ie_n(sims), seed), ctxt),
              if (tY == "binary") "The outcome is binary, so ACME, ADE and the total effect are differences in probability. The path labels a, b and c' in the diagram come from the underlying regression models (log-odds where the model is logistic)."
              else "The a, b and c' labels in the diagram come from the underlying regression models.")
  sgn_bad <- is.finite(md$d.avg) && is.finite(md$z.avg) && md$d.avg != 0 && md$z.avg != 0 && sign(md$d.avg) != sign(md$z.avg)
  if (sgn_bad) { mnotes <- c(mnotes, "The indirect and direct effects have opposite signs (inconsistent mediation or suppression), so percent mediated is not meaningful."); pct <- NA_real_; pct_ci <- c(NA_real_, NA_real_) }
  decomp <- rbind(
    ie_drow("Direct effect (ADE)", "direct", md$z.avg, stdz(md$z.avg), se_of(md$z.avg.sims), NA_real_, md$z.avg.p, md$z.avg.ci[[1]], md$z.avg.ci[[2]]),
    ie_drow("Indirect effect (ACME)", "indirect_total", md$d.avg, stdz(md$d.avg), se_of(md$d.avg.sims), NA_real_, md$d.avg.p, md$d.avg.ci[[1]], md$d.avg.ci[[2]], pct, pct_ci[[1]], pct_ci[[2]]),
    ie_drow("Total effect", "total", md$tau.coef, stdz(md$tau.coef), se_of(md$tau.sims), NA_real_, md$tau.p, md$tau.ci[[1]], md$tau.ci[[2]]))
  paths <- rbind(ie_prow("X", "M1", "a", "a", aa), ie_prow("M1", "Y", "b", "b", bb), ie_prow("X", "Y", "c_prime", "c'", cp))
  ie_finish("mediation", prep, paths, decomp, NULL,
            extra = list(sims = sims, seed = seed, contrast = contrast, prop_mediated = list(value = pct, lo = pct_ci[[1]], hi = pct_ci[[2]], p = md$n.avg.p), method_notes = mnotes, mediate = md),
            effect_scale = if (tY == "binary") "probability (difference)" else "units of the outcome")
}

# ---------------- 4. Path analysis / SEM (lavaan) ----------------
ie_lavaan_spec <- function(prep, path_mode) {
  m <- prep$mediators; k <- length(m); cv <- prep$covariates; ctl <- if (length(cv)) paste0(" + ", paste(cv, collapse = " + ")) else ""
  a <- paste0("a", seq_len(k)); b <- paste0("b", seq_len(k))
  lines <- character(0); dl <- list()
  for (i in seq_len(k)) {
    rhs <- paste0(a[i], "*X")
    if (path_mode == "serial" && i > 1L) for (j in seq_len(i - 1L)) { rhs <- paste0(rhs, " + d", j, i, "*", m[j]); dl[[length(dl) + 1L]] <- c(m[j], m[i], paste0("d", j, i)) }
    lines <- c(lines, paste0(m[i], " ~ ", rhs, ctl))
  }
  lines <- c(lines, paste0("Y ~ c_prime*X + ", paste(paste0(b, "*", m), collapse = " + "), ctl))
  if (path_mode == "parallel" && k > 1L) for (i in seq_len(k - 1L)) for (j in (i + 1L):k) lines <- c(lines, paste0(m[i], " ~~ ", m[j]))
  routes <- list()
  if (path_mode == "parallel") for (i in seq_len(k)) routes[[i]] <- list(id = paste0("ind_", m[i]), mids = m[i], expr = paste0(a[i], "*", b[i]))
  else for (s in seq_len(2^k - 1L)) {
    idx <- which(bitwAnd(s, 2^(seq_len(k) - 1L)) > 0)
    expr <- paste0(a[idx[1]]); if (length(idx) > 1L) for (q in 2:length(idx)) expr <- paste0(expr, "*d", idx[q - 1L], idx[q])
    routes[[length(routes) + 1L]] <- list(id = paste0("ind_", paste(m[idx], collapse = "_")), mids = m[idx], expr = paste0(expr, "*", b[idx[length(idx)]]))
  }
  ord <- order(vapply(routes, function(r) length(r$mids), 0L)); routes <- routes[ord]
  for (r in routes) lines <- c(lines, paste0(r$id, " := ", r$expr))
  lines <- c(lines, paste0("total_indirect := ", paste(vapply(routes, function(r) r$id, ""), collapse = " + ")),
             "total_effect := c_prime + total_indirect", "prop_mediated := total_indirect / total_effect")
  list(syntax = paste(lines, collapse = "\n"), routes = routes, d = dl)
}
ie_lavaan_fit <- function(fit) {
  fm <- tryCatch(lavaan::fitMeasures(fit, c("cfi", "tli", "rmsea", "srmr", "chisq", "df", "pvalue")), error = function(e) NULL)
  if (is.null(fm)) return(list(saturated = NA, indices = NULL, note = "Fit indices could not be computed."))
  df0 <- unname(fm[["df"]])
  if (isTRUE(df0 == 0)) return(list(saturated = TRUE, indices = NULL, note = "Saturated model (df = 0): it reproduces the data exactly, so fit indices are not informative."))
  list(saturated = FALSE, indices = as.list(round(fm, 4)), note = NULL)
}

run_indirect_lavaan <- function(prep, path_mode = prep$path_mode, ci_type = c("standard", "bootstrap"), sims = 200, seed = 2026) {
  if (!requireNamespace("lavaan", quietly = TRUE)) stop("The 'lavaan' package is not installed. Install it with install.packages(\"lavaan\") to use Path analysis.", call. = FALSE)
  ci_type <- match.arg(ci_type); sims <- as.integer(max(20L, min(IE_MAX_BOOT_LAVAAN, round(as.numeric(sims)))))
  d <- prep$data; m <- prep$mediators; k <- length(m); lb <- prep$labels
  sp <- ie_lavaan_spec(prep, path_mode)
  fit <- suppressMessages(suppressWarnings(if (ci_type == "bootstrap") ie_with_seed(seed, lavaan::sem(sp$syntax, data = d, se = "bootstrap", bootstrap = sims)) else lavaan::sem(sp$syntax, data = d)))
  if (!isTRUE(lavaan::lavInspect(fit, "converged"))) stop("The path model did not converge. Try fewer mediators or controls.", call. = FALSE)
  pe <- suppressWarnings(lavaan::parameterEstimates(fit, ci = TRUE, level = 0.95, boot.ci.type = "perc", standardized = TRUE))
  g <- function(nm) { r <- pe[pe$label == nm & pe$op %in% c("~", ":="), , drop = FALSE]; if (!nrow(r)) stop("Parameter '", nm, "' missing from the lavaan output.", call. = FALSE)
    r <- r[1, ]; list(est = r$est, se = r$se, stat = r$z, p = r$pvalue, lo = r$ci.lower, hi = r$ci.upper, std = r$std.all) }
  asr <- function(r) ie_mk(est = r$est, std = r$std, se = r$se, stat = r$stat, p = r$p, lo = r$lo, hi = r$hi)
  disp <- function(sym, i) if (k == 1L) sym else paste0(sym, i)
  paths <- rbind(ie_prow("X", "Y", "c_prime", "c'", asr(g("c_prime"))))
  for (i in seq_len(k)) { paths <- rbind(paths, ie_prow("X", m[i], paste0("a", i), disp("a", i), asr(g(paste0("a", i)))), ie_prow(m[i], "Y", paste0("b", i), disp("b", i), asr(g(paste0("b", i))))) }
  for (dd in sp$d) paths <- rbind(paths, ie_prow(dd[1], dd[2], dd[3], dd[3], asr(g(dd[3]))))
  rownames(paths) <- NULL
  dir <- g("c_prime"); ti <- g("total_indirect"); te <- g("total_effect"); pm <- g("prop_mediated")
  pc <- ie_pct(ti$est, dir$est, te$est, TRUE)
  rt <- function(ids) paste(c(lb[["X"]], unname(lb[ids]), lb[["Y"]]), collapse = paste0(" ", IE_ARROW, " "))
  rows <- list(ie_drow("Direct effect (c')", "direct", dir$est, dir$std, dir$se, dir$stat, dir$p, dir$lo, dir$hi))
  if (k > 1L) for (r in sp$routes) { s <- g(r$id); rows[[length(rows) + 1L]] <- ie_drow(paste0("Indirect: ", rt(r$mids)), "indirect_specific", s$est, s$std, s$se, s$stat, s$p, s$lo, s$hi, pct = ie_pct(s$est, NA, te$est, TRUE, guard_sign = FALSE)$value) }
  rows[[length(rows) + 1L]] <- ie_drow(if (k > 1L) "Total indirect" else paste0("Indirect effect (a ", IE_TIMES, " b)"), "indirect_total", ti$est, ti$std, ti$se, ti$stat, ti$p, ti$lo, ti$hi,
                                       pct = pc$value, pct_lo = if (is.finite(pc$value)) 100 * pm$lo else NA_real_, pct_hi = if (is.finite(pc$value)) 100 * pm$hi else NA_real_)
  rows[[length(rows) + 1L]] <- ie_drow("Total effect", "total", te$est, te$std, te$se, te$stat, te$p, te$lo, te$hi)
  decomp <- do.call(rbind, rows); rownames(decomp) <- NULL
  fi <- ie_lavaan_fit(fit)
  bin <- any(prep$types[c("X", m, "Y")] == "binary")
  mnotes <- c(if (k > 1L) sprintf("%s mediators: %s", if (path_mode == "serial") "Serial" else "Parallel", if (path_mode == "serial") "each mediator can also affect the ones after it (paths d)." else "mediators are allowed to be correlated with each other (residual covariances)."),
              if (ci_type == "bootstrap") sprintf("Bootstrap 95%% percentile intervals from %s resamples (seed %s); p-values use the bootstrap standard error.", ie_n(sims), seed) else "Standard (normal-theory) 95% intervals. Indirect effects are products of paths, so consider the bootstrap option for small or skewed samples.",
              if (bin) "Binary variables are treated as numeric 0/1 (linear probability), so effects are in 0/1 units.",
              fi$note)
  ie_finish("lavaan", prep, paths, decomp, NULL,
            extra = list(fit = fi, ci_type = ci_type, sims = if (ci_type == "bootstrap") sims else NA_integer_, syntax = sp$syntax, routes = lapply(sp$routes, function(r) list(id = r$id, mediators = r$mids)), method_notes = mnotes, lavaan_fit = fit),
            effect_scale = if (bin) "units of the outcome (binary variables coded 0/1)" else "units of the outcome")
}

# ---------------- 5. unified wrapper ----------------
run_indirect_effects <- function(df, x, mediators, y, covariates = NULL, method = c("sobel", "mediation", "lavaan"),
                                 path_mode = c("parallel", "serial"), y_event = NULL, m_event = NULL, sims = NULL, seed = 2026, ci_type = c("standard", "bootstrap")) {
  method <- match.arg(method); path_mode <- match.arg(path_mode); ci_type <- match.arg(ci_type)
  prep <- prep_indirect_data(df, x, mediators, y, covariates, method, path_mode, y_event, m_event)
  switch(method,
         sobel = run_indirect_sobel(prep),
         mediation = run_indirect_mediation(prep, sims = if (is.null(sims)) 500 else sims, seed = seed),
         lavaan = run_indirect_lavaan(prep, path_mode = path_mode, ci_type = ci_type, sims = if (is.null(sims)) 200 else sims, seed = seed))
}

# ---------------- 6. SVG path diagram ----------------
ie_edge_col <- function(p, est) if (is.na(p) || p >= 0.05) IE_COL$ns else if (est >= 0) IE_COL$pos else IE_COL$neg
ie_edge_w <- function(std, stat) { w <- if (is.finite(std)) min(1, abs(std) / 0.5) else if (is.finite(stat)) min(1, abs(stat) / 10) else 0.2; round(1.5 + 6.5 * w, 2) }
ie_bez <- function(p0, c1, c2, p3, t = 0.5) { u <- 1 - t; c(u^3 * p0[1] + 3 * u^2 * t * c1[1] + 3 * u * t^2 * c2[1] + t^3 * p3[1], u^3 * p0[2] + 3 * u^2 * t * c1[2] + 3 * u * t^2 * c2[2] + t^3 * p3[2]) }
ie_tip <- function(...) paste(c(...), collapse = "\n")
ie_attr <- function(s) gsub("\n", "&#10;", ie_xml(s), fixed = TRUE)
ie_stat_tip <- function(r, n, title, res) {
  tst <- if (is.finite(r$stat)) paste0(if (res$method == "sobel" || res$method == "lavaan") "z/t = " else "stat = ", ie_num(r$stat)) else NULL
  ie_tip(title, paste0("Estimate: ", ie_num(r$est), ie_stars(r$p)), if (is.finite(r$std)) paste0("Standardized beta: ", ie_num(r$std)) else "Standardized beta: n/a (binary outcome)",
         paste0("SE: ", ie_num(r$se)), tst, paste0("p: ", ie_pfmt(r$p)), paste0("95% CI: [", ie_num(r$lo), ", ", ie_num(r$hi), "]"), paste0("n = ", ie_n(n)))
}

build_indirect_svg <- function(res, id_prefix = "ie", badge_value = c("std", "est")) {
  badge_value <- match.arg(badge_value)
  m <- res$mediators; k <- length(m); lab <- c(X = res$labels$x, setNames(res$labels$m, m), Y = res$labels$y)
  serial <- k > 1L && identical(res$path_mode, "serial") && identical(res$method, "lavaan")
  CW <- 150; CH <- 58
  # ---- layout: node centres ----
  if (serial) {
    gap <- 210; W <- 200 + gap * (k + 1L); my <- if (k >= 3L) 150 else 105; xy <- my + 190
    pos <- list(X = c(100, xy), Y = c(W - 100, xy)); for (i in seq_len(k)) pos[[m[i]]] <- c(100 + gap * i, my)
  } else {
    W <- 760; sp <- 96; my1 <- 70; xy <- my1 + (k - 1L) * sp + 160
    pos <- list(X = c(110, xy), Y = c(650, xy)); for (i in seq_len(k)) pos[[m[i]]] <- c(380, my1 + (i - 1L) * sp)
  }
  hasc <- length(res$covariates) > 0L
  H <- xy + (if (serial) 85 else 45) + (if (hasc) 50 else 0) + 52
  # ---- edges ----
  edges <- list(); P <- res$paths
  add_edge <- function(from, to, label, p0, c1, c2, p3, t = 0.5) edges[[length(edges) + 1L]] <<- list(from = from, to = to, label = label, p0 = p0, c1 = c1, c2 = c2, p3 = p3, t = t)
  px <- pos$X; py <- pos$Y
  add_edge("X", "Y", "c_prime", c(px[1] + CW / 2, px[2]), c(px[1] + CW / 2, px[2]), c(py[1] - CW / 2, py[2]), c(py[1] - CW / 2, py[2]))
  for (i in seq_len(k)) {
    pm <- pos[[m[i]]]
    if (serial) {
      xi <- pm[1]; ox <- (i - 1L) * 12; oy <- (k - i) * 12
      add_edge("X", m[i], paste0("a", i), c(px[1] + ox - 20, px[2] - CH / 2), c(px[1] + ox - 20, xy - 95), c(xi - 35, my + 95), c(xi - 35, pm[2] + CH / 2), 0.84)
      add_edge(m[i], "Y", paste0("b", i), c(xi + 35, pm[2] + CH / 2), c(xi + 35, my + 95), c(py[1] - oy + 20 - 12 * (k - 1L), xy - 95), c(py[1] - oy + 20 - 12 * (k - 1L), py[2] - CH / 2), 0.42)
    } else {
      add_edge("X", m[i], paste0("a", i), c(px[1], px[2] - CH / 2), c(px[1], pm[2]), c(px[1] + 90, pm[2]), c(pm[1] - CW / 2, pm[2]))
      add_edge(m[i], "Y", paste0("b", i), c(pm[1] + CW / 2, pm[2]), c(py[1] - 90, pm[2]), c(py[1], pm[2]), c(py[1], py[2] - CH / 2))
    }
  }
  if (serial) for (j in seq_len(k - 1L)) for (i in (j + 1L):k) {
    a <- pos[[m[j]]]; b <- pos[[m[i]]]
    if (i == j + 1L) add_edge(m[j], m[i], paste0("d", j, i), c(a[1] + CW / 2, a[2]), c(a[1] + CW / 2, a[2]), c(b[1] - CW / 2, b[2]), c(b[1] - CW / 2, b[2]), -1)
    else { h <- 40 * (i - j); add_edge(m[j], m[i], paste0("d", j, i), c(a[1], a[2] - CH / 2), c(a[1], a[2] - CH / 2 - h * 1.3), c(b[1], b[2] - CH / 2 - h * 1.3), c(b[1], b[2] - CH / 2)) }
  }
  # ---- svg pieces ----
  cols <- c(IE_COL$pos, IE_COL$neg, IE_COL$ns); mk_id <- function(col) paste0(id_prefix, "-arrow-", substring(col, 2))
  defs <- paste0("<defs>", paste(vapply(cols, function(cl) sprintf("<marker id=\"%s\" viewBox=\"0 0 12 12\" refX=\"11\" refY=\"6\" markerWidth=\"12\" markerHeight=\"12\" markerUnits=\"userSpaceOnUse\" orient=\"auto\"><path d=\"M1,1 L11,6 L1,11 z\" fill=\"%s\"/></marker>", mk_id(cl), cl), ""), collapse = ""), "</defs>")
  badge <- function(cx, cy, txt, col, fill = "#FFFFFF", bold = FALSE) {
    w <- nchar(txt) * 8.6 + 20
    sprintf("<g class=\"ie-badge\"><rect x=\"%.1f\" y=\"%.1f\" width=\"%.1f\" height=\"26\" rx=\"13\" fill=\"%s\" stroke=\"%s\" stroke-width=\"1.5\"/><text x=\"%.1f\" y=\"%.1f\" text-anchor=\"middle\" font-size=\"15\" font-weight=\"%s\" fill=\"%s\">%s</text></g>",
            cx - w / 2, cy - 13, w, fill, col, cx, cy + 5.5, if (bold) "700" else "600", col, ie_xml(txt))
  }
  val <- function(r) if (badge_value == "std" && is.finite(r$std)) r$std else r$est
  edge_svg <- vapply(edges, function(e) {
    r <- P[P$from == e$from & P$to == e$to, ][1, ]
    col <- ie_edge_col(r$p, r$est); w <- ie_edge_w(r$std, r$stat); dash <- if (col == IE_COL$ns) " stroke-dasharray=\"7 6\"" else ""
    d <- sprintf("M%.1f,%.1f C%.1f,%.1f %.1f,%.1f %.1f,%.1f", e$p0[1], e$p0[2], e$c1[1], e$c1[2], e$c2[1], e$c2[2], e$p3[1], e$p3[2])
    mid <- ie_bez(e$p0, e$c1, e$c2, e$p3, if (e$t < 0) 0.5 else e$t); if (e$t < 0) mid[2] <- mid[2] - 44
    title <- paste0(lab[[e$from]], " ", IE_ARROW, " ", lab[[e$to]], " (path ", r$display, ")")
    tip <- ie_stat_tip(r, res$n_complete, title, res)
    btxt <- paste0(r$display, " = ", ie_num(val(r), 2), ie_stars(r$p))
    paste0(sprintf("<g class=\"ie-edge\" data-path=\"%s\" data-tooltip=\"%s\" tabindex=\"0\"><title>%s</title>", ie_xml(r$label), ie_attr(tip), ie_xml(tip)),
           sprintf("<path d=\"%s\" fill=\"none\" stroke=\"%s\" stroke-width=\"%s\" stroke-linecap=\"round\"%s marker-end=\"url(#%s)\"/>", d, col, w, dash, mk_id(col)),
           sprintf("<path d=\"%s\" fill=\"none\" stroke=\"transparent\" stroke-width=\"22\"/>", d), badge(mid[1], mid[2], btxt, col), "</g>")
  }, "")
  node_svg <- vapply(c("X", m, "Y"), function(id) {
    ps <- pos[[id]]; role <- if (id == "X") "PREDICTOR" else if (id == "Y") "OUTCOME" else if (k > 1L) paste0("MEDIATOR ", match(id, m)) else "MEDIATOR"
    ty <- res$types[[id]]; ev <- res$events[[id]]
    tip <- ie_tip(paste0(lab[[id]], " (", tolower(role), ")"), paste0("Type: ", ty), if (ty == "binary" && !is.null(ev)) paste0("Coded 1 = ", ev$event, ", 0 = ", ev$ref), paste0("n = ", ie_n(res$n_complete), " complete cases"), if (res$small_n_warning) "Very small group, results unreliable")
    edge_col <- if (id == "Y") IE_COL$pos else IE_COL$line
    paste0(sprintf("<g class=\"ie-node\" data-node=\"%s\" data-tooltip=\"%s\" tabindex=\"0\"><title>%s</title>", id, ie_attr(tip), ie_xml(tip)),
           sprintf("<rect x=\"%.1f\" y=\"%.1f\" width=\"%d\" height=\"%d\" rx=\"12\" fill=\"%s\" stroke=\"%s\" stroke-width=\"%s\"/>", ps[1] - CW / 2, ps[2] - CH / 2, CW, CH, if (grepl("^M", id)) IE_COL$soft else "#FFFFFF", edge_col, if (id == "Y") 2 else 1.5),
           sprintf("<text x=\"%.1f\" y=\"%.1f\" text-anchor=\"middle\" font-size=\"11\" letter-spacing=\"1\" fill=\"%s\">%s</text>", ps[1], ps[2] - 10, IE_COL$mute, role),
           sprintf("<text x=\"%.1f\" y=\"%.1f\" text-anchor=\"middle\"%s font-size=\"16\" font-weight=\"700\" fill=\"%s\">%s</text></g>", ps[1], ps[2] + 14, if (nchar(lab[[id]]) > 15L) " lengthAdjust=\"spacingAndGlyphs\" textLength=\"128\"" else "", IE_COL$ink, ie_xml(ie_trunc(lab[[id]], 20))))
  }, "")
  # indirect callout
  dc <- res$decomp; ind <- dc[dc$kind == "indirect_total", ][1, ]
  ind_col <- ie_edge_col(ind$p, ind$estimate)
  ind_v <- if (badge_value == "std" && is.finite(ind$std)) ind$std else ind$estimate
  ctxt <- paste0(if (k == 1L) paste0("a", IE_TIMES, "b") else "Total indirect", " = ", ie_num(ind_v, 2), ie_stars(ind$p))
  spec <- dc[dc$kind == "indirect_specific", ]
  tip <- ie_tip(paste0(ind$effect, ": ", lab[["X"]], " ", IE_ARROW, " ", ie_join(unname(lab[m])), " ", IE_ARROW, " ", lab[["Y"]]), paste0("Estimate: ", ie_num(ind$estimate), ie_stars(ind$p)), if (is.finite(ind$std)) paste0("Standardized: ", ie_num(ind$std)),
                paste0("SE: ", ie_num(ind$se)), paste0("p: ", ie_pfmt(ind$p)), paste0("95% CI: [", ie_num(ind$lo), ", ", ie_num(ind$hi), "]"),
                if (is.finite(ind$pct)) sprintf("Percent mediated: %.0f%%", ind$pct), if (nrow(spec)) paste0("Route: ", spec$effect, " = ", vapply(spec$estimate, ie_num, ""), ie_stars(spec$p)), paste0("n = ", ie_n(res$n_complete)))
  cy <- if (serial) xy + 58 else xy - 64
  callout <- paste0(sprintf("<g class=\"ie-callout\" data-tooltip=\"%s\" tabindex=\"0\"><title>%s</title>", ie_attr(tip), ie_xml(tip)), badge(W / 2, cy, ctxt, ind_col, fill = "#F8FAFC", bold = TRUE), "</g>")
  # controls pill and legend
  ctl <- ""
  if (hasc) {
    ctxt2 <- paste0("Controls: ", ie_trunc(ie_join(res$labels$covs), 46)); w <- nchar(ctxt2) * 7.6 + 28; cyy <- xy + (if (serial) 110 else 62)
    ctip <- ie_tip("Control variables (held constant)", res$labels$covs, paste0("n = ", ie_n(res$n_complete)))
    ctl <- sprintf("<g class=\"ie-controls\" data-tooltip=\"%s\" tabindex=\"0\"><title>%s</title><rect x=\"%.1f\" y=\"%.1f\" width=\"%.1f\" height=\"30\" rx=\"15\" fill=\"#FFFFFF\" stroke=\"%s\" stroke-dasharray=\"4 4\"/><text x=\"%.1f\" y=\"%.1f\" text-anchor=\"middle\" font-size=\"13\" fill=\"%s\">%s</text></g>",
                   ie_attr(ctip), ie_xml(ctip), W / 2 - w / 2, cyy - 15, w, IE_COL$mute, W / 2, cyy + 4.5, IE_COL$mute, ie_xml(ctxt2))
  }
  ly <- H - 22
  legend <- paste0(sprintf("<g class=\"ie-legend\" font-size=\"13\" fill=\"%s\">", IE_COL$mute),
    sprintf("<text x=\"24\" y=\"%d\" font-weight=\"600\">n = %s%s</text>", ly, ie_n(res$n_complete), if (res$small_n_warning) " \u00b7 Very small group, results unreliable" else ""),
    sprintf("<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"%s\" stroke-width=\"4\"/><text x=\"%d\" y=\"%d\">positive</text>", W - 360, ly - 4, W - 336, ly - 4, IE_COL$pos, W - 328, ly),
    sprintf("<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"%s\" stroke-width=\"4\"/><text x=\"%d\" y=\"%d\">negative</text>", W - 262, ly - 4, W - 238, ly - 4, IE_COL$neg, W - 230, ly),
    sprintf("<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"%s\" stroke-width=\"3\" stroke-dasharray=\"5 4\"/><text x=\"%d\" y=\"%d\">p &#8805; 0.05</text>", W - 160, ly - 4, W - 136, ly - 4, IE_COL$ns, W - 128, ly),
    sprintf("<text x=\"24\" y=\"%d\" font-size=\"11\">Line width = size of the standardized effect. * p&lt;0.05, ** p&lt;0.01, *** p&lt;0.001</text></g>", ly + 16))
  aria <- paste0("Path diagram: ", lab[["X"]], " to ", lab[["Y"]], " through ", ie_join(unname(lab[m])))
  paste0(sprintf("<svg xmlns=\"http://www.w3.org/2000/svg\" class=\"ie-svg\" viewBox=\"0 0 %d %d\" width=\"100%%\" preserveAspectRatio=\"xMidYMid meet\" role=\"img\" aria-label=\"%s\" font-family=\"Inter, -apple-system, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif\" style=\"max-width:100%%;height:auto;background:#FFFFFF\">", W, H, ie_xml(aria)),
         "<title>", ie_xml(aria), "</title>", defs, sprintf("<rect width=\"%d\" height=\"%d\" fill=\"#FFFFFF\"/>", W, H),
         paste(edge_svg, collapse = ""), paste(node_svg, collapse = ""), callout, ctl, legend, "</svg>")
}

# ---------------- 7. effect decomposition chart ----------------
build_indirect_decomp_plot <- function(res) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("ggplot2 is required for the decomposition chart.", call. = FALSE)
  d <- res$decomp
  d <- rbind(d[d$kind == "direct", ], d[d$kind == "indirect_specific", ], d[d$kind == "indirect_total", ], d[d$kind == "total", ])
  d$effect <- ie_trunc(d$effect, 140); d$row <- factor(d$effect, levels = rev(unique(d$effect)))
  d$grp <- ifelse(d$kind == "indirect_total" & !is.na(d$p) & d$p < 0.05, "accent", "gray")
  d$lbl <- sprintf("%s  [%s, %s]%s", ie_num(d$estimate), ie_num(d$lo), ie_num(d$hi), ie_stars(d$p))
  tk <- if (is.null(res$takeaway)) ie_takeaway(res) else res$takeaway
  ind <- d[d$kind == "indirect_total", ][1, ]
  sub <- if (is.finite(ind$pct)) sprintf("%.0f%% mediated%s", ind$pct, if (is.finite(ind$pct_lo)) sprintf(" (95%% CI %.0f%% to %.0f%%)", ind$pct_lo, ind$pct_hi) else "") else "% mediated: not reported (see notes)"
  ggplot2::ggplot(d, ggplot2::aes(y = row)) +
    ggplot2::geom_vline(xintercept = 0, colour = "#CBD5E1", linewidth = 0.6) +
    ggplot2::geom_segment(ggplot2::aes(x = lo, xend = hi, yend = row, colour = grp), linewidth = 1.6, lineend = "round") +
    ggplot2::geom_point(ggplot2::aes(x = estimate, colour = grp), size = 3.6) +
    ggplot2::geom_text(ggplot2::aes(x = estimate, label = lbl, colour = grp), vjust = -1.3, size = 3.7, fontface = "bold") +
    ggplot2::scale_y_discrete(labels = function(v) vapply(strwrap(v, 40, simplify = FALSE), paste, "", collapse = "\n")) +
    ggplot2::scale_colour_manual(values = c(accent = IE_COL$pos, gray = "#6B7280"), guide = "none") +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.12, 0.12))) +
    ggplot2::labs(title = paste(strwrap(tk$headline, 70), collapse = "\n"), subtitle = sub, x = paste0("Effect on ", res$labels$y, " (", res$effect_scale, "), with 95% CI"), y = NULL,
                  caption = sprintf("n = %s complete cases%s. Method: %s.", ie_n(res$n_complete), if (res$small_n_warning) ". Very small group, results unreliable" else "", c(sobel = "Regression + Sobel", mediation = "Bootstrap causal mediation", lavaan = "Path analysis (lavaan)")[[res$method]])) +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "#FFFFFF", colour = NA), panel.grid = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_line(colour = "#EEF2F6"),
                   plot.title = ggplot2::element_text(face = "bold", colour = "#1F2937", size = 14, hjust = 0), plot.subtitle = ggplot2::element_text(colour = IE_COL$pos, face = "bold"),
                   plot.caption = ggplot2::element_text(colour = "#64748B", hjust = 0), axis.text.y = ggplot2::element_text(colour = "#1F2937", size = 11), axis.text.x = ggplot2::element_text(colour = "#64748B"),
                   axis.title.x = ggplot2::element_text(colour = "#64748B", size = 11), plot.title.position = "plot", plot.caption.position = "plot")
}
