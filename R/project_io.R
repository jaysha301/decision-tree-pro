# Workspace files contain only the explicitly selected state below. Environments in
# fitted formulae can retain session credentials, so they are never serialized.
DTP_PROJECT_FIELDS <- c("dtp_project_version", "dataset", "partition", "tree", "predictive", "rcode")
DTP_PROJECT_INPUTS <- c("y_var", "event_level", "lump", "small_n", "part_mode", "test_pct", "add_valid", "valid_pct", "stratify", "seed", "part_col", "kfold", "algorithm", "criterion", "min_size", "max_depth", "min_logworth", "cp", "one_se", "alpha", "chaid_alpha_split", "chaid_alpha_merge", "chaid_bins", "focus_class", "pm_threshold")
DTP_PROJECT_RV <- c("raw", "spec", "name", "notes", "levels", "preset_y", "src", "dlog", "part", "tree", "algo", "algo_states", "undo", "redo", "sel", "go", "tlog", "runlog", "run_seq")

dtp_project_scrub <- function(x) {
  if (is.environment(x) || is.function(x) || typeof(x) %in% c("externalptr", "weakref")) stop("A project contains unsupported session state.")
  if (is.list(x)) {
    nm <- names(x)
    if (!is.null(nm)) {
      bad <- grepl("(^|[._-])(api[._-]?key|access[._-]?token|secret|password|credential|token)([._-]|$)", nm, ignore.case = TRUE)
      if (any(bad) && inherits(x, "data.frame")) stop("Remove credential columns before saving the project.")
      if (any(bad)) x <- x[!bad]
    }
    for (i in seq_along(x)) x[i] <- list(dtp_project_scrub(x[[i]]))
  }
  a <- attributes(x)
  if (length(a)) {
    anm <- names(a)
    if (!is.null(anm)) {
      drop <- !is.na(anm) & (grepl("(^|[._-])(api[._-]?key|access[._-]?token|secret|password|credential|token)([._-]|$)", anm, ignore.case = TRUE) | grepl("key$", anm, ignore.case = TRUE))
      if (any(drop)) a <- a[!drop]
    }
    for (nm in names(a)) {
      if (identical(nm, ".Environment")) a[[nm]] <- baseenv()
      else if (is.environment(a[[nm]]) || is.function(a[[nm]]) || typeof(a[[nm]]) %in% c("externalptr", "weakref")) a[[nm]] <- NULL
      else a[[nm]] <- dtp_project_scrub(a[[nm]])
    }
    attributes(x) <- a
  }
  x
}

dtp_project_pack_models <- function(models) {
  lapply(models, function(m) {
    if (identical(m$algo, "tree")) m$fit$functions <- NULL
    if (identical(m$algo, "reg") && identical(m$task, "binary")) m$fit$family <- list(dtp_family = "binomial")
    if (identical(m$algo, "xgb")) {
      if (!requireNamespace("xgboost", quietly = TRUE)) stop("XGBoost is needed to save this fitted model.")
      m$fit <- list(dtp_xgb_raw = xgboost::xgb.save.raw(m$fit))
    }
    dtp_project_scrub(m)
  })
}
dtp_project_unpack_models <- function(models) {
  lapply(models, function(m) {
    if (identical(m$algo, "reg") && identical(m$task, "binary")) {
      if (!identical(m$fit$family$dtp_family, "binomial")) stop("Invalid fitted model.")
      m$fit$family <- stats::binomial()
    }
    if (identical(m$algo, "xgb")) {
      if (!requireNamespace("xgboost", quietly = TRUE)) stop("Install XGBoost to load this project.")
      if (!is.list(m$fit) || !is.raw(m$fit$dtp_xgb_raw)) stop("Invalid fitted model.")
      m$fit <- xgboost::xgb.load.raw(m$fit$dtp_xgb_raw)
    }
    m
  })
}
dtp_project_create <- function(state, inputs, indices, predictive, offsets = list()) {
  state <- state[intersect(DTP_PROJECT_RV, names(state))]
  inputs <- inputs[intersect(DTP_PROJECT_INPUTS, names(inputs))]
  models <- dtp_project_pack_models(predictive$models %||% list())
  obj <- structure(list(dtp_project_version = "2.3.0", dataset = dtp_project_scrub(state[c("raw", "spec", "name", "notes", "levels", "preset_y", "src", "dlog")]),
    partition = dtp_project_scrub(list(config = state$part, indices = indices)),
    tree = dtp_project_scrub(c(state[c("tree", "algo", "algo_states", "undo", "redo", "sel", "go", "tlog")], list(offsets = offsets, inputs = inputs))),
    predictive = dtp_project_scrub(list(models = models, selected = predictive$selected, leaderboard = predictive$leaderboard, shap_cache = predictive$shap_cache, shap_result = predictive$shap_result)),
    rcode = dtp_project_scrub(state[c("runlog", "run_seq")])), class = "dtp_project")
  dtp_project_validate(obj)
}
# Reject session objects and executable closures before any restored state is applied.
dtp_project_language <- function(x) !is.null(x) && (is.call(x) || is.expression(x) || is.symbol(x) || is.pairlist(x) || typeof(x) %in% c("language", "symbol", "expression", "pairlist"))
dtp_project_safe <- function(x, depth = 0L, allow_lang = FALSE) {
  if (depth > 100L || is.function(x) || typeof(x) %in% c("externalptr", "weakref")) return(FALSE)
  if (is.environment(x)) return(identical(x, baseenv()) || identical(x, emptyenv()))
  if (dtp_project_language(x) && !allow_lang) return(FALSE)
  a <- attributes(x)
  if (length(a) && !all(vapply(a, function(z) dtp_project_safe(z, depth + 1L, allow_lang), logical(1)))) return(FALSE)
  if (is.list(x) || is.call(x) || is.expression(x) || is.pairlist(x)) {
    y <- if (is.list(x)) unclass(x) else as.list(x)
    if (!all(vapply(y, function(z) dtp_project_safe(z, depth + 1L, allow_lang), logical(1)))) return(FALSE)
  }
  TRUE
}
# Language objects are kept only in a fitted model's terms, formula and recorded call.
dtp_project_model_language_ok <- function(m) {
  if (!is.list(m)) return(FALSE)
  others <- m[setdiff(names(m), "fit")]
  if (length(others) && !dtp_project_safe(others)) return(FALSE)
  fit <- m$fit
  if (is.null(fit) || dtp_project_language(fit)) return(!dtp_project_language(fit))
  if (!is.list(fit)) return(dtp_project_safe(fit))
  allowed <- c("terms", "formula", "call")
  nms <- names(fit)
  if (is.null(nms)) return(dtp_project_safe(fit))
  for (nm in nms) {
    ok <- if (nm %in% allowed) dtp_project_safe(fit[[nm]], allow_lang = TRUE) else if (identical(nm, "model")) dtp_project_model_frame_ok(fit[[nm]]) else dtp_project_safe(fit[[nm]])
    if (!ok) return(FALSE)
  }
  a <- attributes(fit)
  if (length(a)) {
    for (nm in names(a)) {
      ok <- if (!is.null(nm) && nm %in% allowed) dtp_project_safe(a[[nm]], allow_lang = TRUE) else dtp_project_safe(a[[nm]])
      if (!ok) return(FALSE)
    }
  }
  TRUE
}
dtp_project_model_frame_ok <- function(mf) {
  if (dtp_project_language(mf)) return(FALSE)
  a <- attributes(mf)
  if (length(a)) {
    for (nm in names(a)) {
      ok <- if (!is.null(nm) && identical(nm, "terms")) dtp_project_safe(a[[nm]], allow_lang = TRUE) else dtp_project_safe(a[[nm]])
      if (!ok) return(FALSE)
    }
  }
  if (is.list(mf)) {
    y <- unclass(mf)
    if (!all(vapply(y, function(z) dtp_project_safe(z), logical(1)))) return(FALSE)
  }
  TRUE
}
dtp_project_xgb_raw_ok <- function(raw) {
  if (!is.raw(raw) || !length(raw) || !requireNamespace("xgboost", quietly = TRUE)) return(FALSE)
  tryCatch({ suppressWarnings(suppressMessages(xgboost::xgb.load.raw(raw))); TRUE }, error = function(e) FALSE)
}
# Studio formulas contain only direct column references, with no transformations.
# Restrict both the formula and the model-frame variables before predictions can use them.
dtp_project_terms_safe <- function(tt, predictors) {
  if (!identical(class(tt), c("terms", "formula")) || !is.call(tt)) return(FALSE)
  allowed <- c(".y", predictors)
  safe_formula <- function(z) {
    if (is.symbol(z)) return(as.character(z) %in% allowed)
    if (!is.call(z) || !(as.character(z[[1]]) %in% c("~", "+"))) return(FALSE)
    parts <- as.list(z); attributes(parts) <- NULL
    all(vapply(parts[-1], safe_formula, logical(1)))
  }
  safe_variables <- function(z) {
    if (!is.call(z) || !identical(z[[1]], as.name("list"))) return(FALSE)
    all(vapply(as.list(z)[-1], function(v) is.symbol(v) && as.character(v) %in% allowed, logical(1)))
  }
  pv <- attr(tt, "predvars")
  safe_formula(tt) && safe_variables(attr(tt, "variables")) && (is.null(pv) || safe_variables(pv))
}
dtp_project_model_safe <- function(m, columns) {
  if (!is.list(m) || !identical(class(m), "dtp_pm") || !is.character(m$algo) || length(m$algo) != 1L || !is.character(m$x_vars) || anyDuplicated(m$x_vars) || !all(m$x_vars %in% columns)) return(FALSE)
  if (!dtp_project_model_language_ok(m)) return(FALSE)
  if (identical(m$algo, "xgb")) return(is.list(m$fit) && dtp_project_xgb_raw_ok(m$fit$dtp_xgb_raw))
  if (identical(m$algo, "rf")) return(identical(class(m$fit), "ranger"))
  if (identical(m$algo, "tree")) return(identical(class(m$fit), "rpart") && dtp_project_terms_safe(m$fit$terms, m$x_vars))
  if (identical(m$algo, "reg")) return((identical(class(m$fit), "lm") || identical(class(m$fit), c("glm", "lm")) || identical(class(m$fit), c("multinom", "nnet"))) && dtp_project_terms_safe(m$fit$terms, m$x_vars))
  FALSE
}
# Language objects may appear only in a fitted model's terms, formula, recorded call, or model-frame terms.
dtp_project_language_places_ok <- function(x) {
  walk <- function(z, allow = FALSE) {
    if (dtp_project_language(z) && !allow) return(FALSE)
    a <- attributes(z)
    if (length(a)) {
      for (nm in names(a)) if (!walk(a[[nm]], allow || (!is.null(nm) && identical(nm, "terms") && allow))) return(FALSE)
    }
    if (is.list(z) && !is.data.frame(z)) {
      for (i in seq_along(z)) if (!walk(z[[i]], allow)) return(FALSE)
    } else if (is.data.frame(z)) {
      for (i in seq_along(z)) if (!walk(z[[i]], FALSE)) return(FALSE)
    } else if (allow && (is.call(z) || is.expression(z) || is.pairlist(z))) {
      y <- as.list(z)
      for (i in seq_along(y)) if (!walk(y[[i]], TRUE)) return(FALSE)
    }
    TRUE
  }
  top <- x
  for (nm in names(top)) {
    if (identical(nm, "predictive")) next
    if (!walk(top[[nm]], FALSE)) return(FALSE)
  }
  pred <- x$predictive
  if (!is.list(pred)) return(FALSE)
  for (nm in setdiff(names(pred), "models")) if (!walk(pred[[nm]], FALSE)) return(FALSE)
  models <- pred$models
  if (!is.list(models)) return(is.null(models) || !length(models))
  for (m in models) {
    if (!is.list(m)) return(FALSE)
    for (nm in setdiff(names(m), "fit")) if (!walk(m[[nm]], FALSE)) return(FALSE)
    fit <- m$fit
    if (is.null(fit)) next
    if (!is.list(fit)) { if (!walk(fit, FALSE)) return(FALSE); next }
    for (nm in names(fit)) {
      allow <- !is.null(nm) && nm %in% c("terms", "formula", "call")
      if (identical(nm, "model")) {
        mf <- fit[[nm]]
        a <- attributes(mf)
        if (length(a)) for (an in names(a)) if (!walk(a[[an]], !is.null(an) && identical(an, "terms"))) return(FALSE)
        if (is.list(mf)) for (i in seq_along(mf)) if (!walk(mf[[i]], FALSE)) return(FALSE)
      } else if (!walk(fit[[nm]], allow)) return(FALSE)
    }
    a <- attributes(fit)
    if (length(a)) for (an in names(a)) if (!walk(a[[an]], !is.null(an) && an %in% c("terms", "formula", "call"))) return(FALSE)
  }
  TRUE
}
dtp_project_validate <- function(x) {
  bad <- function() stop("This file is not a valid Decision Tree Pro 2.3.0 project.", call. = FALSE)
  if (!identical(class(x), "dtp_project") || !identical(names(x), DTP_PROJECT_FIELDS) || !identical(x$dtp_project_version, "2.3.0")) bad()
  if (!all(vapply(x[-1], is.list, logical(1)))) bad()
  if (!dtp_project_safe(x, allow_lang = TRUE)) bad()
  if (!dtp_project_language_places_ok(x)) bad()
  d <- x$dataset; p <- x$partition; t <- x$tree; m <- x$predictive; r <- x$rcode
  if (!identical(class(d$raw), "data.frame") || !identical(class(d$spec), "data.frame") || !is.character(d$name) || length(d$name) != 1L || !is.list(p$config) || !is.list(p$indices) || !identical(names(p$indices), c("Training", "Validation", "Test"))) bad()
  allowed_col <- function(z) { cl <- class(z); is.atomic(z) && (is.null(attr(z, "class")) || identical(cl, "factor") || identical(cl, c("ordered", "factor")) || identical(cl, "Date") || identical(cl, c("POSIXct", "POSIXt"))) }
  if (!all(vapply(d$raw, allowed_col, logical(1))) || !all(vapply(d$spec, allowed_col, logical(1)))) bad()
  ix <- unlist(p$indices, use.names = FALSE)
  if (!is.numeric(ix) || anyNA(ix) || any(ix < 1 | ix != floor(ix)) || anyDuplicated(ix) || !is.list(t$inputs) || !is.list(t$offsets) || !is.list(m$models) || !is.list(m$shap_cache) || !is.list(r$runlog)) bad()
  if (!is.null(t$algo) && !(t$algo %in% c("partition", "cart", "ctree", "chaid", "c50"))) bad()
  if (length(m$models) && !all(vapply(m$models, dtp_project_model_safe, logical(1), columns = names(d$raw)))) bad()
  x
}
dtp_project_read <- function(path) {
  tryCatch(dtp_project_validate(readRDS(path)), error = function(e) stop("Could not load this project. The file is damaged or has an unsupported format.", call. = FALSE))
}
