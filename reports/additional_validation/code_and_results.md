# 조은 추가 분석: 실행 코드와 집계 출력

민서의 [후진제거 0단계(#47)](https://github.com/jodkeun-dotcom/SeoulGwaCheonan/pull/47)는 제출됐으며, 민서의 독립 재리뷰에서 이 PR의 시작 모형 진단과 수치가 일치함을 확인했다. 1단계 이후는 팀 확인 후 실행 예정이므로 축소 모형 검증과 제거 과정 교차 리뷰는 미완료다.

## 실행 코드

```r
# 조은 #32: 확정된 새 표본에서 시작 모형 진단과 기존 모형 3 재적합.
# 후진제거 결과가 아직 없으므로 축소 모형을 임의로 만들지 않는다.
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
source("R/run_week3_model3_ppo.R", encoding = "UTF-8")

additional_capture <- function(expr) {
  warnings <- character()
  value <- withCallingHandlers(expr, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
  })
  list(value = value, warnings = unique(warnings))
}

# 설명변수 설계행렬의 가중상관 기반 GVIF. PPO 설계분산 기반 검정값이 아니다.
additional_gvif <- function(formula, dat, w) {
  X <- model.matrix(formula, dat)
  groups <- attr(X, "assign")[-1L]; X <- X[, -1L, drop = FALSE]
  w <- w / sum(w)
  X <- sweep(X, 2, colSums(X * w), "-")
  S <- crossprod(X * sqrt(w)); R <- cov2cor(S)
  stopifnot(all(is.finite(R)), qr(R, tol = 1e-10)$rank == ncol(R))
  ld <- function(M) if (!length(M)) 0 else {
    z <- determinant(M, logarithm = TRUE)
    stopifnot(z$sign > 0); as.numeric(z$modulus)
  }
  labs <- attr(terms(formula), "term.labels")
  do.call(rbind, lapply(seq_along(labs), function(k) {
    a <- which(groups == k); b <- which(groups != k)
    v <- exp(ld(R[a, a, drop = FALSE]) + ld(R[b, b, drop = FALSE]) - ld(R))
    data.frame(variable = labs[k], Df = length(a), GVIF = v,
      adjusted_GVIF = v^(1 / (2 * length(a))),
      scope = "weighted predictor design correlation; descriptive, no automatic deletion")
  }))
}

additional_po_diagnostic <- function(raw, xs, label) {
  stack <- rbind(transform(raw,
    threshold = factor("above_normal", c("above_normal", "diabetes")),
    y_high = as.integer(dm_stage) > 1), transform(raw,
    threshold = factor("diabetes", c("above_normal", "diabetes")),
    y_high = as.integer(dm_stage) > 2))
  sd <- subset(survey::svydesign(ids = ~psu, strata = ~kstrata,
    weights = ~wt_itvex, data = stack, nest = TRUE), additional_complete)
  z <- additional_capture(survey::svyglm(reformulate(
    paste0("threshold * (", paste(xs, collapse = " + "), ")"), "y_high"),
    design = sd, family = quasibinomial()))
  f <- z$value
  stopifnot(f$converged, !length(z$warnings), all(is.finite(c(coef(f), vcov(f)))),
    f$rank == length(coef(f)), f$df.residual > 0,
    f$df.residual == survey::degf(sd) - (f$rank - 1L))
  test <- function(v, role) {
    r <- survey::regTermTest(f, reformulate(paste0("threshold:", v)),
      method = "Wald", df = f$df.residual)
    data.frame(model = label, test = role, F = as.numeric(r$Ftest),
      numerator_df = r$df, denominator_df = r$ddf, p = as.numeric(r$p),
      signal_at_005 = as.numeric(r$p) < .05, diagnostic_rank = f$rank,
      design_df = survey::degf(sd), warnings = paste(z$warnings, collapse = "; "))
  }
  # 개별 결과를 전체 제약 진단 대신 쓰지 않고 탐색용으로 모두 저장한다.
  tests <- rbind(test("dm_fh", "family_relaxation"),
    test(setdiff(xs, "dm_fh"), "remaining_joint"), test(xs, "all"),
    do.call(rbind, lapply(setdiff(xs, "dm_fh"), function(v) test(v, paste0("exploratory:", v)))))
  list(tests = tests, fit = f)
}

run_additional_validation <- function(out_dir = "reports/additional_validation") {
  source("R/finalize_candidates.R", encoding = "UTF-8")
  oldopt <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(oldopt), add = TRUE)
  tmp <- tempfile("additional_candidates_"); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  z <- finalize_candidates(out_dir = tmp)
  raw <- read_knhanes_2024(); a <- set_model_references(make_analysis_data(raw))
  # 원래 월간음주 정의를 보존하고, 시작 모형의 고위험음주로 대체하지 않는다.
  raw$dr_month <- a$dr_month; raw$dm_stage <- a$dm_stage
  for (v in names(z$values)) raw[[v]] <- z$values[[v]]
  raw$additional_complete <- z$complete
  design <- subset(make_knhanes_design(raw), additional_complete)
  dat <- design$variables; w <- as.numeric(weights(design))
  stopifnot(nrow(dat) == 3914L, sum(z$complete & !a$analysis_complete) == 0L,
    !anyNA(dat[, c("dm_stage", names(z$values), "dr_month")]),
    identical(levels(dat$dm_stage), c("정상", "당뇨병 전단계", "당뇨병")))
  xs <- list(start19 = names(z$values),
    original_model3 = c("obesity_type", "age", "sex", "dm_fh", "pa_aerobic",
      "smk3", "dr_month", "ho_incm", "edu"))
  slopes <- function(m) names(coef(m))[!grepl("^\\(Intercept\\)", names(coef(m)))]
  ddf <- function(m) survey::degf(design) - length(slopes(m))
  fits <- lapply(xs, function(v) additional_capture(svyVGAM::svy_vglm(
    reformulate(v, "dm_stage"), design = design,
    family = VGAM::cumulative(parallel = FALSE ~ dm_fh, reverse = TRUE),
    control = VGAM::vglm.control(maxit = 100, epsilon = 1e-9))))
  models <- lapply(fits, `[[`, "value")
  diagnostics <- lapply(names(xs), function(nm) additional_po_diagnostic(raw, xs[[nm]], nm))
  names(diagnostics) <- names(xs)
  po <- do.call(rbind, lapply(diagnostics, `[[`, "tests"))
  gvif <- do.call(rbind, lapply(names(xs), function(nm) {
    d <- additional_gvif(reformulate(xs[[nm]]), dat, w); d$model <- nm; d
  }))
  stability <- do.call(rbind, lapply(names(models), function(nm) {
    m <- models[[nm]]; b <- coef(m); V <- vcov(m)
    p <- VGAM::fitted(m$fit); eta <- VGAM::predict(m$fit)
    min_eig <- min(eigen(V, symmetric = TRUE, only.values = TRUE)$values)
    D <- ppo_prediction_design(m, dat)
    delta_builtin <- max(abs(ppo_probabilities(b, D) - p))
    cs <- VGAM::constraints(m$fit); fh <- grep("^dm_fh", names(cs), value = TRUE)
    structure_ok <- length(fh) == 2L &&
      all(vapply(cs[fh], function(x) identical(unname(x), diag(2)), TRUE)) &&
      all(vapply(cs[setdiff(names(cs), c("(Intercept)", fh))],
        function(x) identical(unname(x), matrix(1, 2, 1)), TRUE))
    ok <- m$fit@iter < 100 && !length(fits[[nm]]$warnings) &&
      all(is.finite(c(b, V, p))) && min_eig > 0 && ddf(m) > 0 &&
      min(p) >= -1e-8 && max(p) <= 1 + 1e-8 &&
      max(abs(rowSums(p) - 1)) <= 1e-8 && all(eta[, 1] >= eta[, 2] - 1e-8) &&
      delta_builtin < 1e-10 && structure_ok
    stopifnot(ok)
    data.frame(model = nm, n = nrow(dat), predictors = length(xs[[nm]]),
      slopes = length(slopes(m)), design_df = survey::degf(design), denominator_df = ddf(m),
      iterations = m$fit@iter, warnings = length(fits[[nm]]$warnings),
      min_cov_eigen = min_eig, min_probability = min(p), max_probability = max(p),
      rowsum_error = max(abs(rowSums(p) - 1)), prediction_builtin_error = delta_builtin,
      structure_ok = structure_ok, numerical_checks_pass = ok)
  }))
  stopifnot(identical(as.integer(stability$slopes), c(37L, 19L)))
  restart <- do.call(rbind, lapply(names(xs), function(nm) {
    b <- coef(models[[nm]])
    po_fit <- additional_capture(svyVGAM::svy_vglm(reformulate(xs[[nm]], "dm_stage"),
      design = design, family = VGAM::cumulative(parallel = TRUE, reverse = TRUE),
      control = VGAM::vglm.control(maxit = 100, epsilon = 1e-9)))
    bp <- coef(po_fit$value)
    st <- vapply(names(b), function(k) {
      base <- sub(":[12]$", "", k)
      if (k %in% names(bp)) bp[[k]] else bp[[base]]
    }, 0)
    starts <- list(po = st, po_half = st / 2)
    do.call(rbind, lapply(names(starts), function(sn) {
      rr <- additional_capture(svyVGAM::svy_vglm(reformulate(xs[[nm]], "dm_stage"),
        design = design, family = VGAM::cumulative(parallel = FALSE ~ dm_fh, reverse = TRUE),
        control = VGAM::vglm.control(maxit = 100, epsilon = 1e-9), coefstart = unname(starts[[sn]])))
      mm <- rr$value; pp <- VGAM::fitted(mm$fit); vv <- vcov(mm); bb <- coef(mm)
      stopifnot(identical(names(bb), names(b)))
      pass <- mm$fit@iter < 100 && !length(rr$warnings) && all(is.finite(c(bb, vv, pp))) &&
        min(eigen(vv, symmetric = TRUE, only.values = TRUE)$values) > 0 &&
        min(pp) >= -1e-8 && max(pp) <= 1 + 1e-8 &&
        max(abs(rowSums(pp) - 1)) <= 1e-8 &&
        all(VGAM::predict(mm$fit)[, 1] >= VGAM::predict(mm$fit)[, 2] - 1e-8) &&
        max(abs(bb - b)) < 1e-5
      stopifnot(pass)
      data.frame(model = nm, start = sn, max_coef_difference = max(abs(bb - b)), pass = pass)
    }))
  }))
  obesity <- do.call(rbind, lapply(names(models), function(nm) {
    m <- models[[nm]]; take <- grep("^obesity_type", names(coef(m)), value = TRUE)
    b <- coef(m)[take]; se <- sqrt(diag(vcov(m)))[take]; crit <- qt(.975, ddf(m))
    stopifnot(length(take) == 3L)
    data.frame(model = nm, contrast = take, log_OR = unname(b), SE = unname(se),
      OR = unname(exp(b)), lower = unname(exp(b - crit * se)),
      upper = unname(exp(b + crit * se)), denominator_df = ddf(m))
  }))
  probs <- do.call(rbind, lapply(names(models), function(nm)
    ppo_standardized(models[[nm]], dat, w, nm, ddf(models[[nm]]))))
  signals <- po[po$test == "remaining_joint", c("model", "p", "signal_at_005")]
  annotate <- function(x) {
    x$remaining_PO_signal <- signals$signal_at_005[match(x$model, signals$model)]
    x$interpretation <- ifelse(x$remaining_PO_signal,
      "provisional: remaining PO constraints flagged; not a validated final model",
      "no remaining joint diagnostic signal; not proof of equivalence")
    x
  }
  obesity <- annotate(obesity); probs <- annotate(probs)
  comparison <- merge(stability, signals, by = "model", sort = FALSE)
  comparison$drinking <- ifelse(comparison$model == "start19", "high-risk drinking", "original monthly drinking")
  comparison$role <- "preliminary refit; reduced model not yet supplied"
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  save <- function(x, file) {
    con <- file(file.path(out_dir, file), "wb"); on.exit(close(con))
    write.csv(x, con, row.names = FALSE)
  }
  tables <- list(model_comparison = comparison, proportional_odds_diagnostic = po,
    predictor_design_gvif = gvif, restart_stability = restart,
    obesity_OR = obesity, standardized_probabilities = probs)
  for (nm in names(tables)) save(tables[[nm]], paste0(nm, ".csv"))
  versions <- data.frame(package = c("R", "survey", "VGAM", "svyVGAM"),
    version = c(as.character(getRversion()), vapply(c("survey", "VGAM", "svyVGAM"),
      function(p) as.character(packageVersion(p)), "")))
  save(versions, "package_versions.csv")
  additional_plots(obesity, probs, out_dir)
  cat("Same new sample: 3914; original model3 slopes: 19; start model slopes: 37\n")
  print(comparison); print(po[po$test %in% c("family_relaxation", "remaining_joint"), ])
  cat("GVIF: weighted predictor-design diagnostic only; no automatic deletion.\n")
  print(gvif[, c("model", "variable", "Df", "GVIF", "adjusted_GVIF")])
  cat("REDUCED MODEL / REMOVAL CROSS-REVIEW: pending Minseo's fitted results and step log.\n")
  invisible(list(tables = tables, models = models, design = design, diagnostics = diagnostics))
}

additional_plots <- function(ors, probs, out_dir) {
  open <- function(name, width, height) {
    path <- file.path(out_dir, paste0(name, ".png"))
    grDevices::png(path, width = width, height = height, res = 140)
  }
  labels <- c("Neither obese", "BMI only", "Both obese")
  open("obesity_OR", width = 1400, height = 850)
  par(mar = c(5, 10, 5, 2))
  r <- range(c(ors$lower, ors$upper, 1))
  plot(NA, xlim = r, ylim = c(.5, 3.7), log = "x", yaxt = "n", ylab = "",
    xlab = "Odds ratio (95% CI); reference: waist-only obesity",
    main = "Same 3,914 adults: preliminary model comparison")
  axis(2, at = 1:3, labels = labels, las = 1); abline(v = 1, lty = 2, col = "grey")
  for (i in 1:2) {
    d <- ors[ors$model == c("original_model3", "start19")[i], ]
    y <- 1:3 + c(-.08, .08)[i]
    segments(d$lower, y, d$upper, y, col = c("#3269a8", "#d07024")[i], lwd = 2)
    points(d$OR, y, pch = c(16, 17)[i], col = c("#3269a8", "#d07024")[i])
  }
  legend("topright", legend = c("Original model 3 (9 X)", "Start model (19 X)"),
    col = c("#3269a8", "#d07024"), pch = c(16, 17), bty = "n")
  mtext("PO diagnostic flags are recorded in CSV. Reduced model and final adoption pending.", side = 3, line = .2, cex = .8)
  dev.off()
  open("adjusted_probabilities", width = 1800, height = 700)
  par(mfrow = c(1, 3), mar = c(6, 4, 5, 1), oma = c(0, 0, 2, 0))
  for (j in 1:3) {
    p <- probs[as.character(probs$stage) == c("정상", "당뇨병 전단계", "당뇨병")[j], ]
    plot(NA, xlim = c(.7, 4.3), ylim = c(0, 1), xaxt = "n", xlab = "", ylab = "Adjusted probability",
      main = c("Normal", "Prediabetes", "Diabetes")[j])
    axis(1, at = 1:4, labels = c("Waist only", "Neither", "BMI only", "Both"), las = 2)
    for (i in 1:2) {
      d <- p[p$model == c("original_model3", "start19")[i], ]; xx <- 1:4 + c(-.06, .06)[i]
      segments(xx, d$lower, xx, d$upper, col = c("#3269a8", "#d07024")[i])
      points(xx, d$probability, pch = c(16, 17)[i], col = c("#3269a8", "#d07024")[i])
    }
    if (j == 1) legend("topright", c("Original model 3", "Start 19"),
      col = c("#3269a8", "#d07024"), pch = c(16, 17), bty = "n", cex = .8)
  }
  mtext("Preliminary standardization on the same 3,914 adults; reduced model pending", outer = TRUE)
  dev.off()
}
```

## 실제 집계 출력

```text
Same new sample: 3914; original model3 slopes: 19; start model slopes: 37
            model    n predictors slopes design_df denominator_df iterations
1         start19 3914         19     37       161            124          6
2 original_model3 3914          9     19       161            142          6
  warnings min_cov_eigen min_probability max_probability rowsum_error
1        0  2.038820e-07     0.007174331       0.9308396 2.220446e-16
2        0  2.676568e-07     0.011560787       0.8943455 2.220446e-16
  prediction_builtin_error structure_ok numerical_checks_pass         p
1             8.171241e-14         TRUE                  TRUE 0.2289571
2             1.866285e-13         TRUE                  TRUE 0.2384208
  signal_at_005                  drinking
1         FALSE        high-risk drinking
2         FALSE original monthly drinking
                                               role
1 preliminary refit; reduced model not yet supplied
2 preliminary refit; reduced model not yet supplied
                            model              test         F numerator_df
start19.1                 start19 family_relaxation 17.629622            2
start19.2                 start19   remaining_joint  1.219886           33
original_model3.1 original_model3 family_relaxation 18.166931            2
original_model3.2 original_model3   remaining_joint  1.258452           15
                  denominator_df            p signal_at_005 diagnostic_rank
start19.1                     90 3.463159e-07          TRUE              72
start19.2                     90 2.289571e-01         FALSE              72
original_model3.1            126 1.168341e-07          TRUE              36
original_model3.2            126 2.384208e-01         FALSE              36
                  design_df warnings
start19.1               161         
start19.2               161         
original_model3.1       161         
original_model3.2       161         
GVIF: weighted predictor-design diagnostic only; no automatic deletion.
             model     variable Df     GVIF adjusted_GVIF
1          start19 obesity_type  3 1.140991      1.022226
2          start19          age  1 2.192702      1.480777
3          start19          sex  1 2.209474      1.486430
4          start19      ho_incm  3 1.691983      1.091606
5          start19          edu  3 2.281630      1.147381
6          start19        marri  3 2.174547      1.138225
7          start19        alone  1 1.617877      1.271958
8          start19         occp  6 2.348142      1.073727
9          start19         town  1 1.156357      1.075340
10         start19      allownc  1 1.133775      1.064789
11         start19        dm_fh  2 1.046104      1.011332
12         start19         smk3  2 2.074468      1.200126
13         start19      dr_high  1 1.158223      1.076208
14         start19   pa_aerobic  1 1.108495      1.052851
15         start19    pa_muscle  1 1.112245      1.054630
16         start19    sit_hours  1 1.175926      1.084401
17         start19        sleep  2 1.084898      1.020580
18         start19    mh_stress  1 1.145088      1.070088
19         start19        phq10  1 1.104316      1.050864
20 original_model3 obesity_type  3 1.098222      1.015738
21 original_model3          age  1 1.777354      1.333174
22 original_model3          sex  1 1.957963      1.399272
23 original_model3        dm_fh  2 1.027620      1.006835
24 original_model3   pa_aerobic  1 1.039980      1.019794
25 original_model3         smk3  2 1.938100      1.179897
26 original_model3     dr_month  1 1.186213      1.089134
27 original_model3      ho_incm  3 1.333507      1.049138
28 original_model3          edu  3 1.871711      1.110128
REDUCED MODEL / REMOVAL CROSS-REVIEW: pending Minseo's fitted results and step log.
```
