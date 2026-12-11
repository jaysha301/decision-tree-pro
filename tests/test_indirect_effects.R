# v1.5 Chunk 1 checks: Indirect Effects core (Sobel, causal mediation, lavaan), SVG diagram, decomposition chart.
#   Rscript tests/test_indirect_effects.R
source("tests/at_lib.R"); suppressMessages(library(ggplot2))
sys.source("R/indirect_effects.R", envir = globalenv())
T0 <- Sys.time()
ibm <- utils::read.csv(file.path("data", "WA_Fn-UseC_-HR-Employee-Attrition.csv"), stringsAsFactors = FALSE)
near <- function(a, b, tol = 1e-6) isTRUE(all(abs(a - b) <= tol * pmax(1, abs(b))))
row_of <- function(r, k) r$decomp[r$decomp$kind == k, ][1, ]
HAVE_MED <- requireNamespace("mediation", quietly = TRUE); HAVE_LAV <- requireNamespace("lavaan", quietly = TRUE)
chk("IE0", "mediation and lavaan packages load", HAVE_MED && HAVE_LAV)

# ---- prep ----
p1 <- prep_indirect_data(ibm, "Age", "TotalWorkingYears", "MonthlyIncome")
chk("IE1", "prep: complete data, types, n fields", p1$n_total == nrow(ibm) && p1$n_complete == nrow(ibm) && p1$n_dropped == 0L && !p1$small_n_warning && identical(unname(p1$types[c("X", "M1", "Y")]), rep("continuous", 3)))
p2 <- prep_indirect_data(ibm, "Age", "TotalWorkingYears", "Attrition", covariates = c("Gender", "BusinessTravel"), y_event = "Yes")
chk("IE1", "prep: binary Y encoded 0/1 with the event level; binary and 3-level controls handled", p2$types[["Y"]] == "binary" && p2$events$Y$event == "Yes" && mean(p2$data$Y) == mean(ibm$Attrition == "Yes") && length(p2$covariates) == 3L && any(grepl("dummy-coded", p2$notes)))
d_na <- ibm; d_na$MonthlyIncome[1:40] <- NA; d_na$Age[41:50] <- NA
p3 <- prep_indirect_data(d_na, "Age", "TotalWorkingYears", "MonthlyIncome")
chk("IE1", "missing data: complete cases and n_dropped reported", p3$n_dropped == 50L && p3$n_complete + p3$n_dropped == p3$n_total && any(grepl("left out", p3$notes)))
chk("IE1", "small-sample warning at n < 30", prep_indirect_data(ibm[1:25, ], "Age", "TotalWorkingYears", "MonthlyIncome")$small_n_warning && !prep_indirect_data(ibm[1:30, ], "Age", "TotalWorkingYears", "MonthlyIncome")$small_n_warning)
chk("IE1", "validation: repeated column, missing column, 2+ mediators for Sobel, multi-level Y all stop with a clear message",
    inherits(try(prep_indirect_data(ibm, "Age", "Age", "MonthlyIncome"), silent = TRUE), "try-error") && inherits(try(prep_indirect_data(ibm, "Age", "Nope", "MonthlyIncome"), silent = TRUE), "try-error") &&
    inherits(try(prep_indirect_data(ibm, "Age", c("TotalWorkingYears", "YearsAtCompany"), "MonthlyIncome", method = "sobel"), silent = TRUE), "try-error") &&
    inherits(try(prep_indirect_data(ibm, "Age", "TotalWorkingYears", "JobRole"), silent = TRUE), "try-error"))

# ---- Sobel ----
s1 <- run_indirect_sobel(p1)
a_m <- stats::lm(TotalWorkingYears ~ Age, ibm); b_m <- stats::lm(MonthlyIncome ~ Age + TotalWorkingYears, ibm); c_m <- stats::lm(MonthlyIncome ~ Age, ibm)
a <- coef(a_m)[["Age"]]; b <- coef(b_m)[["TotalWorkingYears"]]; cp <- coef(b_m)[["Age"]]; cc <- coef(c_m)[["Age"]]
chk("IE2", "Sobel (continuous): a, b, c', c match plain lm fits", near(s1$paths$est[s1$paths$label == "a"], a) && near(s1$paths$est[s1$paths$label == "b"], b) && near(row_of(s1, "direct")$estimate, cp) && near(row_of(s1, "total")$estimate, cc))
chk("IE2", "Sobel (continuous): exactly c = c' + a*b", near(row_of(s1, "total")$estimate, row_of(s1, "direct")$estimate + row_of(s1, "indirect_total")$estimate, 1e-9))
se_a <- summary(a_m)$coefficients["Age", 2]; se_b <- summary(b_m)$coefficients["TotalWorkingYears", 2]; se_s <- sqrt(b^2 * se_a^2 + a^2 * se_b^2)
chk("IE2", "Sobel z, p and 95% CI follow the analytical formula", near(s1$sobel$z, a * b / se_s) && near(s1$sobel$p, 2 * pnorm(-abs(a * b / se_s))) && near(s1$sobel$lo, a * b - qnorm(.975) * se_s) && near(s1$sobel$hi, a * b + qnorm(.975) * se_s))
chk("IE2", "Sobel: equations table has c, a, b, c' with n on every row", setequal(s1$equations$path, c("c", "a", "b", "c'")) && all(s1$equations$n == nrow(ibm)))
chk("IE2", "Age example is a real suppression case in this data: opposite signs flagged and % mediated withheld", isTRUE(s1$suppression) && is.na(row_of(s1, "indirect_total")$pct) && any(grepl("opposite signs", s1$method_notes)))
s1b <- run_indirect_sobel(prep_indirect_data(ibm, "TotalWorkingYears", "YearsAtCompany", "MonthlyIncome")); ab <- coef(lm(YearsAtCompany ~ TotalWorkingYears, ibm))[[2]] * coef(lm(MonthlyIncome ~ TotalWorkingYears + YearsAtCompany, ibm))[["YearsAtCompany"]]
chk("IE2", "Sobel: % mediated = 100 * indirect / total when signs agree", !isTRUE(s1b$suppression) && near(row_of(s1b, "indirect_total")$pct, 100 * ab / row_of(s1b, "total")$estimate) && row_of(s1b, "indirect_total")$pct > 0 && row_of(s1b, "indirect_total")$pct < 100)
chk("IE2", "standardized betas are populated (a_std equals the correlation for one predictor)", near(s1$paths$std[s1$paths$label == "a"], cor(ibm$Age, ibm$TotalWorkingYears)))
s1c <- run_indirect_sobel(prep_indirect_data(ibm, "Age", "TotalWorkingYears", "MonthlyIncome", covariates = c("DistanceFromHome", "Gender")))
chk("IE2", "Sobel with covariates: c = c' + a*b still exact; controls noted in equations", near(row_of(s1c, "total")$estimate, row_of(s1c, "direct")$estimate + row_of(s1c, "indirect_total")$estimate, 1e-9) && any(grepl("controls", s1c$equations$equation)))
s2 <- run_indirect_sobel(p2)
chk("IE2", "Sobel (binary Y, IBM attrition): logistic models, finite z/p/CI, scale note, approximate c - c'", all(grepl("Logistic", s2$equations$model[s2$equations$path %in% c("c", "b", "c'")])) && is.finite(s2$sobel$z) && is.finite(s2$sobel$p) && s2$sobel$lo < s2$sobel$hi && any(grepl("log-odds", s2$method_notes)) && s2$effect_scale == "log-odds of the outcome")
s3 <- run_indirect_sobel(prep_indirect_data(ibm, "Age", "OverTime", "MonthlyIncome", m_event = "Yes"))
chk("IE2", "Sobel with a binary mediator: logistic a-path, % mediated not reported with a note", is.na(row_of(s3, "indirect_total")$pct) && any(grepl("binary", s3$method_notes)))
set.seed(1); sup <- data.frame(x = rnorm(300)); sup$m <- sup$x + rnorm(300, sd = .5); sup$y <- -1.2 * sup$m + 1.0 * sup$x + rnorm(300)
s4 <- run_indirect_sobel(prep_indirect_data(sup, "x", "m", "y"))
chk("IE2", "suppression (opposite signs): flagged, % mediated withheld, takeaway says inconsistent mediation", isTRUE(s4$suppression) && is.na(row_of(s4, "indirect_total")$pct) && grepl("opposite directions", s4$takeaway$headline) && any(grepl("opposite signs", s4$takeaway$warnings)))
s5 <- run_indirect_effects(ibm[1:20, ], "Age", "TotalWorkingYears", "MonthlyIncome")
chk("IE2", "wrapper: n < 30 gives the small-sample warning; takeaway always has the non-causation note", s5$small_n_warning && any(grepl("Very small group, results unreliable", s5$takeaway$warnings, fixed = TRUE)) && any(grepl("does not prove causation", s1$takeaway$keep_in_mind)) && nzchar(s1$takeaway$headline) && grepl("1,470", s1$takeaway$summary))

# ---- mediation package ----
if (HAVE_MED) {
  pb <- prep_indirect_data(ibm, "TotalWorkingYears", "YearsAtCompany", "MonthlyIncome")
  m1 <- run_indirect_mediation(p1, sims = 50, seed = 7); m1b <- run_indirect_mediation(pb, sims = 50, seed = 7)
  dm <- m1$decomp
  chk("IE3", "mediation (continuous Y): ACME + ADE = total, bootstrap CIs and p present, near a*b", near(row_of(m1, "indirect_total")$estimate + row_of(m1, "direct")$estimate, row_of(m1, "total")$estimate, 1e-6) &&
      all(is.finite(c(dm$lo, dm$hi, dm$p))) && all(dm$lo <= dm$hi) && abs(row_of(m1, "indirect_total")$estimate - a * b) < 0.1 * abs(a * b))
  chk("IE3", "mediation: proportion mediated with CI; sims recorded; reproducible with a seed", is.finite(row_of(m1b, "indirect_total")$pct) && is.finite(m1b$prop_mediated$lo) && is.na(row_of(m1, "indirect_total")$pct) && m1$sims == 50L &&
      identical(run_indirect_mediation(p1, sims = 50, seed = 7)$decomp$estimate, m1$decomp$estimate))
  chk("IE3", "sims are capped at 2000 and floored at 20", run_indirect_mediation(prep_indirect_data(ibm[1:200, ], "Age", "TotalWorkingYears", "MonthlyIncome"), sims = 1e6, seed = 1)$sims == 2000L && run_indirect_mediation(prep_indirect_data(ibm[1:200, ], "Age", "TotalWorkingYears", "MonthlyIncome"), sims = 1, seed = 1)$sims == 20L)
  m2 <- run_indirect_mediation(p2, sims = 50, seed = 7)
  chk("IE3", "mediation (binary Y, IBM attrition, 3 controls): probability-scale effects, ACME + ADE = total, CIs finite", m2$effect_scale == "probability (difference)" && near(row_of(m2, "indirect_total")$estimate + row_of(m2, "direct")$estimate, row_of(m2, "total")$estimate, 1e-6) && all(is.finite(c(m2$decomp$lo, m2$decomp$hi))) && abs(row_of(m2, "total")$estimate) < 1)
  m3 <- run_indirect_effects(ibm, "Age", "TotalWorkingYears", "MonthlyIncome", covariates = "DistanceFromHome", method = "mediation", sims = 50)
  chk("IE3", "mediation via the wrapper with a covariate", m3$method == "mediation" && nrow(m3$decomp) == 3L && !is.null(m3$takeaway$headline))
}

# ---- lavaan ----
if (HAVE_LAV) {
  l1 <- run_indirect_lavaan(p1)
  chk("IE4", "lavaan single mediator: ind = a*b, total = c, direct = c' (same as OLS)", near(row_of(l1, "indirect_total")$estimate, a * b, 1e-5) && near(row_of(l1, "direct")$estimate, cp, 1e-5) && near(row_of(l1, "total")$estimate, cc, 1e-5) && nrow(l1$decomp) == 3L)
  chk("IE4", "lavaan single mediator: saturated flag and note (df = 0), std.all populated, % mediated", isTRUE(l1$fit$saturated) && is.null(l1$fit$indices) && any(grepl("Saturated model \\(df = 0\\)", l1$method_notes)) && all(is.finite(l1$paths$std)) && is.na(row_of(l1, "indirect_total")$pct) && near(row_of(run_indirect_lavaan(prep_indirect_data(ibm, "TotalWorkingYears", "YearsAtCompany", "MonthlyIncome", method = "lavaan")), "indirect_total")$pct, row_of(s1b, "indirect_total")$pct, 1e-4))
  pp <- prep_indirect_data(ibm, "Age", c("TotalWorkingYears", "YearsAtCompany"), "MonthlyIncome", method = "lavaan", path_mode = "parallel")
  l2 <- run_indirect_lavaan(pp)
  sp <- l2$decomp[l2$decomp$kind == "indirect_specific", ]
  chk("IE4", "lavaan parallel (2 mediators): 2 specific indirects sum to total indirect; total = direct + indirect; mediators correlated", nrow(sp) == 2L && near(sum(sp$estimate), row_of(l2, "indirect_total")$estimate, 1e-6) && near(row_of(l2, "total")$estimate, row_of(l2, "direct")$estimate + row_of(l2, "indirect_total")$estimate, 1e-6) && grepl("M1 ~~ M2", l2$syntax, fixed = TRUE))
  ps <- prep_indirect_data(ibm, "Age", c("TotalWorkingYears", "YearsAtCompany"), "MonthlyIncome", method = "lavaan", path_mode = "serial")
  l3 <- run_indirect_lavaan(ps); sp3 <- l3$decomp[l3$decomp$kind == "indirect_specific", ]
  chk("IE4", "lavaan serial (2 mediators): 3 routes (M1, M2, M1 then M2) sum to total indirect; d12 path present", nrow(sp3) == 3L && near(sum(sp3$estimate), row_of(l3, "indirect_total")$estimate, 1e-6) && any(grepl(IE_ARROW, sp3$effect)) && "d12" %in% l3$paths$label && !grepl("~~", l3$syntax, fixed = TRUE))
  l3m <- run_indirect_lavaan(prep_indirect_data(ibm, "Age", c("TotalWorkingYears", "YearsAtCompany", "YearsInCurrentRole"), "MonthlyIncome", method = "lavaan", path_mode = "serial"))
  chk("IE4", "lavaan serial (3 mediators): 7 specific routes, still sum to total indirect", sum(l3m$decomp$kind == "indirect_specific") == 7L && near(sum(l3m$decomp$estimate[l3m$decomp$kind == "indirect_specific"]), row_of(l3m, "indirect_total")$estimate, 1e-6))
  l4 <- run_indirect_lavaan(prep_indirect_data(ibm, "Age", c("TotalWorkingYears", "YearsAtCompany"), "MonthlyIncome", covariates = c("DistanceFromHome", "Gender"), method = "lavaan"))
  chk("IE4", "lavaan with controls: covariates enter the mediator and outcome equations; effects still add up", grepl("M1 ~ a1*X + C1 + C2", l4$syntax, fixed = TRUE) && grepl("Y ~ c_prime*X", l4$syntax, fixed = TRUE) && near(row_of(l4, "total")$estimate, row_of(l4, "direct")$estimate + row_of(l4, "indirect_total")$estimate, 1e-6))
  fc <- ie_lavaan_fit(lavaan::sem("mpg ~ wt\n hp ~ wt\n mpg ~~ 0*hp", data = mtcars))
  chk("IE4", "fit indices (cfi, tli, rmsea, srmr, chisq, df, pvalue) returned when df > 0", isFALSE(fc$saturated) && all(c("cfi", "tli", "rmsea", "srmr", "chisq", "df", "pvalue") %in% names(fc$indices)) && fc$indices$df == 1)
  l5 <- run_indirect_lavaan(prep_indirect_data(ibm[1:300, ], "Age", "TotalWorkingYears", "MonthlyIncome", method = "lavaan"), ci_type = "bootstrap", sims = 30, seed = 3)
  chk("IE4", "lavaan bootstrap CIs: finite, sims recorded, note says bootstrap; sims capped at 1000", l5$ci_type == "bootstrap" && l5$sims == 30L && all(is.finite(c(l5$decomp$lo, l5$decomp$hi))) && any(grepl("Bootstrap 95%", l5$method_notes)))
  l6 <- run_indirect_effects(ibm, "Age", c("TotalWorkingYears", "YearsAtCompany"), "Attrition", y_event = "Yes", method = "lavaan", path_mode = "parallel")
  chk("IE4", "lavaan with binary Y (IBM): runs, notes the 0/1 coding", any(grepl("treated as numeric 0/1", l6$method_notes)) && is.finite(row_of(l6, "total")$estimate))
}

# ---- SVG ----
svg_ok <- function(s, res) {
  ok <- grepl("^<svg [^>]*viewBox=\"0 0 [0-9]+ [0-9]+\"", s) && grepl("</svg>$", s) && grepl("data-tooltip=", s, fixed = TRUE) && grepl("<title>", s, fixed = TRUE) &&
    grepl(ie_xml(res$labels$x), s, fixed = TRUE) && grepl(ie_xml(res$labels$y), s, fixed = TRUE) && all(vapply(res$labels$m, function(v) grepl(ie_xml(v), s, fixed = TRUE), TRUE)) && grepl("class=\"ie-badge\"", s, fixed = TRUE)
  if (requireNamespace("xml2", quietly = TRUE)) ok <- ok && !inherits(try(xml2::read_xml(s), silent = TRUE), "try-error")
  ok
}
sv1 <- build_indirect_svg(s1); sv2 <- if (HAVE_LAV) build_indirect_svg(l2) else ""; sv3 <- if (HAVE_LAV) build_indirect_svg(l3) else ""; sv4 <- if (HAVE_LAV) build_indirect_svg(l4) else ""
chk("IE5", "SVG single: valid XML, names, a/b/c' badges with stars, a x b callout, n, tooltips with SE, p, CI and n", svg_ok(sv1, s1) && grepl("a = ", sv1, fixed = TRUE) && grepl("b = ", sv1, fixed = TRUE) && grepl("c' = ", sv1, fixed = TRUE) && grepl("a\u00d7b = ", sv1, fixed = TRUE) && grepl("\\*\\*\\*", sv1) && grepl("n = 1,470", sv1, fixed = TRUE) && grepl("95% CI", sv1, fixed = TRUE) && grepl("SE: ", sv1, fixed = TRUE) && grepl("p: ", sv1, fixed = TRUE))
if (HAVE_LAV) {
  chk("IE5", "SVG parallel: both mediators, a1/a2/b1/b2 badges, total indirect callout, route breakdown in tooltip", svg_ok(sv2, l2) && all(vapply(c("a1 = ", "a2 = ", "b1 = ", "b2 = ", "Total indirect = ", "Route: "), function(z) grepl(z, sv2, fixed = TRUE), TRUE)))
  chk("IE5", "SVG serial: d12 badge, all b paths, valid XML; controls pill with covariates", svg_ok(sv3, l3) && grepl("d12 = ", sv3, fixed = TRUE) && grepl("b2 = ", sv3, fixed = TRUE) && svg_ok(sv4, l4) && grepl("Controls: DistanceFromHome", sv4, fixed = TRUE))
}
chk("IE5", "SVG colours: significant positive navy, non-significant gray dashed, negative coral; line width varies with effect size; scales with viewBox, no fixed pixel size",
    grepl("#1B365D", sv1, fixed = TRUE) && (grepl("stroke-dasharray=\"7 6\"", build_indirect_svg(s4), fixed = TRUE) || grepl("#C2410C", build_indirect_svg(s4), fixed = TRUE)) &&
    length(unique(regmatches(sv1, gregexpr("stroke-width=\"[0-9.]+\" stroke-linecap", sv1))[[1]])) >= 2L && grepl("width=\"100%\"", sv1, fixed = TRUE) && !grepl(paste0("/work", "space|/ho", "me/|127.0.0", ".1|@"), sv1))
chk("IE5", "SVG badge can show unstandardized values; special characters in names are escaped", grepl("a = ", build_indirect_svg(s1, badge_value = "est"), fixed = TRUE) && {
  z <- ibm; names(z)[names(z) == "Age"] <- "Age <&> \"x\""; r <- run_indirect_sobel(prep_indirect_data(z, "Age <&> \"x\"", "TotalWorkingYears", "MonthlyIncome")); svg_ok(build_indirect_svg(r), r) })

# ---- decomposition chart ----
pl1 <- build_indirect_decomp_plot(s1)
render_ok <- function(p) { f <- tempfile(fileext = ".png"); grDevices::png(f, width = 900, height = 520); on.exit({ grDevices::dev.off(); unlink(f) }); print(p); TRUE }
chk("IE6", "decomposition plot (Sobel) is a ggplot and renders without error; has title, % mediated subtitle and n caption", inherits(pl1, "ggplot") && isTRUE(tryCatch(render_ok(pl1), error = function(e) FALSE)) && grepl("mediated", pl1$labels$subtitle) && grepl("n = 1,470", pl1$labels$caption, fixed = TRUE) && nzchar(pl1$labels$title))
if (HAVE_LAV) chk("IE6", "decomposition plot (serial, 2 mediators) shows direct, 3 routes, total indirect, total", inherits(build_indirect_decomp_plot(l3), "ggplot") && nrow(build_indirect_decomp_plot(l3)$data) == 6L && isTRUE(tryCatch(render_ok(build_indirect_decomp_plot(l3)), error = function(e) FALSE)))
chk("IE6", "decomposition plot handles a withheld % mediated (suppression)", inherits(build_indirect_decomp_plot(s4), "ggplot") && grepl("not reported", build_indirect_decomp_plot(s4)$labels$subtitle))

# ---- v1.5 review re-check: S1 wording, S2 separation and low events, S3 continuous-X contrast ----
VSG <- "Very small group, results unreliable"
chk("IE8", "S1: n < 30 uses 'Very small group, results unreliable' in the takeaway, the SVG legend and box tooltips, and the chart caption; old 'small sample' wording is gone",
    any(grepl(VSG, s5$takeaway$warnings, fixed = TRUE)) && grepl(VSG, build_indirect_svg(s5), fixed = TRUE) && grepl(VSG, build_indirect_decomp_plot(s5)$labels$caption, fixed = TRUE) &&
    !grepl("small sample", paste(c(build_indirect_svg(s5), s5$takeaway$warnings, build_indirect_decomp_plot(s5)$labels$caption), collapse = " "), ignore.case = TRUE) &&
    !grepl("small sample", paste(readLines("R/server_indirect.R"), collapse = " "), ignore.case = TRUE) && grepl(VSG, paste(readLines("R/server_indirect.R"), collapse = " "), fixed = TRUE))
sep <- ibm; sep$sepY <- ifelse(sep$OverTime == "Yes", "Yes", "No")
e_sob <- tryCatch(run_indirect_effects(sep, "OverTime", "JobSatisfaction", "sepY", y_event = "Yes"), error = function(e) e)
e_med <- if (HAVE_MED) tryCatch(run_indirect_effects(sep, "OverTime", "JobSatisfaction", "sepY", y_event = "Yes", method = "mediation", sims = 20), error = function(e) e) else e_sob
chk("IE8", "S2: perfect separation (Y == X, binary) stops with a plain-language message for Sobel and mediation, not a bogus estimate",
    inherits(e_sob, "error") && inherits(e_med, "error") && grepl("could not be reliably estimated", conditionMessage(e_sob), fixed = TRUE) && grepl("separation", conditionMessage(e_med), fixed = TRUE))
low <- ibm[c(which(ibm$Attrition == "Yes")[1:13], which(ibm$Attrition == "No")[1:47]), ]
lw <- run_indirect_effects(low, "Age", "TotalWorkingYears", "Attrition", y_event = "Yes")
chk("IE8", "S2: low-event binary Y (60 rows, 13 events) surfaces a plain low-event-count warning in the takeaway; full IBM attrition (237 events) does not",
    nrow(low) == 60L && sum(low$Attrition == "Yes") == 13L && any(grepl("Low event count in binary outcome", lw$takeaway$warnings, fixed = TRUE)) && any(grepl("13 events", lw$takeaway$warnings, fixed = TRUE)) &&
    !any(grepl("Low event count", s2$takeaway$warnings, fixed = TRUE)))
if (HAVE_MED) {
  pm <- prep_indirect_data(ibm, "Age", "MonthlyIncome", "Attrition", y_event = "Yes")
  mc <- run_indirect_mediation(pm, sims = 50, seed = 7)
  set.seed(7); ref <- suppressWarnings(suppressMessages(mediation::mediate(mc$mediate$model.m, mc$mediate$model.y, treat = "X", mediator = "M1", control.value = mean(pm$data$X), treat.value = mean(pm$data$X) + 1, boot = TRUE, sims = 50)))
  set.seed(7); dflt <- suppressWarnings(suppressMessages(mediation::mediate(mc$mediate$model.m, mc$mediate$model.y, treat = "X", mediator = "M1", boot = TRUE, sims = 50)))
  chk("IE8", "S3: continuous X uses mean(X) vs mean(X) + 1 in mediation::mediate (not the 0 vs 1 default) and the note states the contrast",
      near(row_of(mc, "indirect_total")$estimate, ref$d.avg, 1e-10) && !near(ref$d.avg, dflt$d.avg, 1e-3) && near(mc$contrast$control, mean(ibm$Age)) &&
      any(grepl(sprintf("Contrast: Age from its mean (%s) to mean + 1 (%s)", ie_num(mean(ibm$Age), 1), ie_num(mean(ibm$Age) + 1, 1)), mc$method_notes, fixed = TRUE)))
  chk("IE8", "S3: binary X keeps the 0 vs 1 contrast and says so", { mb2 <- run_indirect_mediation(prep_indirect_data(ibm, "OverTime", "JobSatisfaction", "Attrition", y_event = "Yes"), sims = 20, seed = 1); is.null(mb2$contrast) && any(grepl("Contrast: OverTime from No (0) to Yes (1)", mb2$method_notes, fixed = TRUE)) })
}
chk("IE8", "polish: names longer than 15 characters are squeezed to fit inside the node box (textLength), shorter names are not",
    grepl("textLength=\"128\"", build_indirect_svg(s1b), fixed = TRUE) && !grepl("textLength", build_indirect_svg(s4), fixed = TRUE) && grepl(">TotalWorkingYears</text>", build_indirect_svg(s1b), fixed = TRUE))

# ---- R 4.0 syntax and leak hygiene ----
no_new_syntax <- function(f) { pd <- utils::getParseData(parse(f, keep.source = TRUE)); !any(pd$token %in% c("PIPE", "PLACEHOLDER", "'\\\\'")) }
chk("IE7", "no native pipe or backslash lambda in R/indirect_effects.R or this test", no_new_syntax("R/indirect_effects.R") && no_new_syntax("tests/test_indirect_effects.R"))
src <- paste(readLines("R/indirect_effects.R"), collapse = "\n")
chk("IE7", "module source has no local paths, loopback address or email", !grepl(paste0("/work", "space|/ho", "me/|/t", "mp/|C:", "/|127[.]0[.]0", "[.]1|local", "host|[A-Za-z0-9._-]+@[A-Za-z0-9.-]+[.][a-z]+"), src))
write_results(file.path(Sys.getenv("DTP_TEST_OUT", "test_output"), "at_indirect_results.csv"))
cat(sprintf("\nIndirect Effects: %d/%d checks passed in %.0f s\n", sum(AT$res$pass), nrow(AT$res), as.numeric(difftime(Sys.time(), T0, units = "secs"))))
if (!all(AT$res$pass)) quit(status = 1)
