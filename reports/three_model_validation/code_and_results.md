# 세 모형 독립 검증: 실행 코드와 실제 집계 출력

실행: report_three_model_validation(). 원자료·개인별 예측값·모형 객체는 저장하지 않는다.
보조 함수는 저장소 R/run_additional_validation.R 및 R/run_week3_model3_ppo.R를 source한다.

## R/run_three_model_validation.R

```r
# PR #49 f4154d2의 공개 집계 스냅샷을 고정해 독립 검증한다. 원래 산출물은 보존한다.
# 재실행은 저장소 루트에서 source 후 run_three_model_validation(). 모형 객체는 저장하지 않는다.
source("R/run_additional_validation.R", encoding = "UTF-8")
source("R/plot_three_models.R", encoding = "UTF-8")

run_three_model_validation <- function(out_dir = "reports/three_model_validation",
    input_dir = "reports/three_model_validation/source_pr49") {
  source("R/finalize_candidates.R", encoding = "UTF-8")
  source("R/effect_change_decision.R", encoding = "UTF-8")
  old <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(old), add = TRUE)
  tmp <- tempfile(); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  pin <- file.path(dirname(input_dir), "input_provenance.csv")
  if (file.exists(pin)) {
    manifest <- read.csv(pin, stringsAsFactors = FALSE)
    stopifnot(all(unname(tools::md5sum(file.path(input_dir, manifest$file))) == manifest$snapshot_md5))
  }
  z <- finalize_candidates(out_dir = tmp)
  rd <- function(f) read.csv(file.path(input_dir, f), fileEncoding = "UTF-8", check.names = FALSE)
  sm <- rd("summary.csv"); steps <- rd("step_models.csv"); tt <- rd("step_variable_tests.csv")
  attempts <- rd("step_attempts.csv"); changes <- rd("step_effect_changes.csv")
  step_or <- rd("step_obesity_or.csv"); final_tests <- rd("final_variable_tests.csv")
  final_or <- rd("final_model_or.csv"); final_diag <- rd("final_po_diagnostic.csv")
  stop_type <- sm$value[sm$item == "종료 종류(stop_type)"]
  # 이 검증은 제출된 '12개 제거·보호 없음·정상 종료' 실행을 대상으로 한다.
  # 다른 실행/누적 중단을 같은 결과로 자동 대체하지 않고 새 검토를 요구한다.
  stopifnot(identical(stop_type, "normal_end"), nrow(attempts) == 12L,
    all(attempts$action == "제거 채택"), all(attempts$attempt == 1L),
    identical(steps$step, 0:12), all(steps$n == 3914), all(steps$design_df == 161),
    all(steps$df2 == 161 - steps$slope_parameters), !any(tt$role == "교란 보호"))
  raw <- read_knhanes_2024(); a <- set_model_references(make_analysis_data(raw))
  raw$dm_stage <- a$dm_stage; raw$dr_month <- a$dr_month
  for (v in names(z$values)) raw[[v]] <- z$values[[v]]
  raw$additional_complete <- z$complete
  design <- subset(make_knhanes_design(raw), additional_complete)
  dat <- design$variables; w <- as.numeric(weights(design)); ddf_design <- survey::degf(design)
  stopifnot(nrow(dat) == 3914L, ddf_design == 161, !any(z$complete & !a$analysis_complete))
  slopes <- function(m) names(coef(m))[!grepl("^\\(Intercept\\)", names(coef(m)))]
  df2 <- function(m) ddf_design - length(slopes(m))
  fit <- function(xs, start = NULL) additional_capture(svyVGAM::svy_vglm(
    reformulate(xs, "dm_stage"), design = design,
    family = VGAM::cumulative(parallel = if ("dm_fh" %in% xs) FALSE ~ dm_fh else TRUE, reverse = TRUE),
    control = VGAM::vglm.control(maxit = 100, epsilon = 1e-9), coefstart = start))
  check <- function(f, xs) {
    m <- f$value; b <- coef(m); V <- vcov(m)[names(b), names(b), drop = FALSE]
    p <- VGAM::fitted(m$fit); eta <- VGAM::predict(m$fit); ss <- slopes(m)
    stopifnot(!length(f$warnings), m$fit@iter < 100, df2(m) > 0,
      all(is.finite(c(b, V, p, eta))), min(eigen(V, symmetric = TRUE, only.values = TRUE)$values) > 0)
    X <- VGAM::model.matrix(m$fit, type = "vlm")
    stopifnot(qr(X)$rank == ncol(X))
    groups <- lapply(xs, function(v) ss[startsWith(ss, v)])
    stopifnot(setequal(unlist(groups), ss), !anyDuplicated(unlist(groups)),
      all(vapply(groups, function(s) qr(V[s, s, drop = FALSE], tol = 1e-10)$rank == length(s), TRUE)),
      min(p) >= -1e-8, max(p) <= 1 + 1e-8, max(abs(rowSums(p) - 1)) <= 1e-8,
      all(eta[, 1] >= eta[, 2] - 1e-8))
    cs <- VGAM::constraints(m$fit); fh <- grep("^dm_fh", names(cs), value = TRUE)
    stopifnot(length(fh) == 2L,
      all(vapply(cs[fh], function(x) identical(unname(x), diag(2)), TRUE)),
      all(vapply(cs[setdiff(names(cs), c("(Intercept)", fh))],
        function(x) identical(unname(x), matrix(1, 2, 1)), TRUE)))
    prediction_error <- max(abs(ppo_probabilities(b, ppo_prediction_design(m, dat)) - p))
    stopifnot(prediction_error < 1e-10)
    data.frame(n = nrow(dat), predictors = length(xs), slopes = length(ss), design_df = ddf_design,
      denominator_df = df2(m), iterations = m$fit@iter, warnings = length(f$warnings),
      min_cov_eigen = min(eigen(V, symmetric = TRUE, only.values = TRUE)$values),
      min_probability = min(p), max_probability = max(p), rowsum_error = max(abs(rowSums(p) - 1)),
      prediction_builtin_error = prediction_error, numerical_checks_pass = TRUE)
  }
  wald <- function(m, xs) do.call(rbind, lapply(xs, function(v) {
    s <- slopes(m)[startsWith(slopes(m), v)]; b <- coef(m)[s]; V <- vcov(m)[s, s, drop = FALSE]
    q <- length(s); F <- drop(crossprod(b, solve(V, b))) / q
    data.frame(variable = v, q = q, F = F, numerator_df = q, denominator_df = df2(m),
      p = pf(F, q, df2(m), lower.tail = FALSE))
  }))
  same <- function(x, y, tol = 1e-7) stopifnot(isTRUE(all.equal(unname(x), unname(y), tolerance = tol)))
  rowvars <- lapply(steps$variables, function(s) strsplit(s, ", ", fixed = TRUE)[[1]])
  forced <- c("obesity_type", "age", "sex")
  stopifnot(identical(rowvars[[1]], names(z$values)), all(forced %in% final_tests$variable))
  stage_fits <- lapply(rowvars, fit)
  stage_checks <- lapply(seq_along(stage_fits), function(i) check(stage_fits[[i]], rowvars[[i]]))
  audit <- list(); start_b <- coef(stage_fits[[1]]$value)[grep("^obesity_type", names(coef(stage_fits[[1]]$value)))]
  for (i in seq_along(stage_fits)) {
    m <- stage_fits[[i]]$value; xs <- rowvars[[i]]; expected <- tt[tt$step == i, ]
    wt <- wald(m, xs); expected <- expected[match(wt$variable, expected$variable), ]
    stopifnot(!anyNA(expected$variable)); same(wt$F, expected$F); same(wt$p, expected$p)
    ob <- coef(m)[names(start_b)]; oo <- step_or[step_or$step == i - 1L, ]
    same(ob, oo$log_OR[match(names(ob), oo$contrast)])
    same(length(slopes(m)), steps$slope_parameters[i]); same(df2(m), steps$df2[i])
    if (i <= nrow(attempts)) {
      attempt <- attempts[i, ]; eligible <- wt[!wt$variable %in% forced & wt$p > .05, ]
      stopifnot(nrow(eligible) > 0, !attempt$variable %in% forced,
        abs(max(eligible$p) - attempt$p) < 1e-8,
        identical(rowvars[[i + 1L]], setdiff(xs, attempt$variable)))
      trial <- coef(stage_fits[[i + 1L]]$value)[names(start_b)]
      ec <- effect_change_decision(start_b, ob, trial)
      stopifnot(ec$action == attempt$effect_action, ec$reason == attempt$effect_reason)
      ch <- changes[changes$step == i, ]; ch <- ch[match(names(start_b), ch$contrast), ]
      same(ch$log_OR_start, start_b); same(ch$log_OR_current, ob); same(ch$log_OR_trial, trial)
      for (k in c("step_change_pct", "current_cumulative_change_pct", "trial_cumulative_change_pct"))
        same(ec$changes[[k]], ch[[k]])
    } else stopifnot(!any(wt$p[!wt$variable %in% forced] > .05))
    audit[[i]] <- cbind(data.frame(step = i - 1L, recorded_decision_step = i,
      max_F_abs_difference = max(abs(wt$F - expected$F)),
      max_p_abs_difference = max(abs(wt$p - expected$p)), cross_review_pass = TRUE), stage_checks[[i]])
  }
  reduced_vars <- rowvars[[length(rowvars)]]
  stopifnot(identical(reduced_vars, final_tests$variable), length(reduced_vars) == 7L)
  xs <- list(start19 = rowvars[[1]], reduced7 = reduced_vars,
    original_model3 = c("obesity_type", "age", "sex", "dm_fh", "pa_aerobic", "smk3", "dr_month", "ho_incm", "edu"))
  fits <- list(start19 = stage_fits[[1]], reduced7 = tail(stage_fits, 1)[[1]], original_model3 = fit(xs$original_model3))
  models <- lapply(fits, `[[`, "value")
  stability <- do.call(rbind, lapply(names(xs), function(nm) cbind(model = nm, check(fits[[nm]], xs[[nm]]))))
  gvif <- do.call(rbind, lapply(names(xs), function(nm)
    cbind(model = nm, additional_gvif(reformulate(xs[[nm]]), dat, w))))
  diags <- lapply(names(xs), function(nm) additional_po_diagnostic(raw, xs[[nm]], nm)); names(diags) <- names(xs)
  po <- do.call(rbind, lapply(diags, `[[`, "tests"))
  rdiag <- diags$reduced7$tests; rdiag$test <- sub("^exploratory:", "", rdiag$test)
  rdiag$test[rdiag$test == "family_relaxation"] <- "family"
  fd <- final_diag[match(rdiag$test, final_diag$test), ]; stopifnot(!anyNA(fd$test))
  for (k in c("F", "numerator_df", "denominator_df", "p")) same(rdiag[[k]], fd[[k]])
  rm <- models$reduced7
  same(coef(rm)[final_or$coefficient], final_or$log_OR)
  rs <- sqrt(diag(vcov(rm)))[final_or$coefficient]; rb <- coef(rm)[final_or$coefficient]
  rc <- qt(.975, df2(rm))
  reduced_or <- data.frame(variable = final_or$variable, coefficient = final_or$coefficient,
    log_OR = unname(rb), SE = unname(rs), OR = unname(exp(rb)),
    lower = unname(exp(rb - rc * rs)), upper = unname(exp(rb + rc * rs)), denominator_df = df2(rm))
  for (k in c("SE", "OR", "lower", "upper", "denominator_df")) same(reduced_or[[k]], final_or[[k]])
  rw <- wald(rm, reduced_vars); same(rw$F, final_tests$F); same(rw$p, final_tests$p)
  restart <- do.call(rbind, lapply(names(xs), function(nm) {
    m <- models[[nm]]; b <- coef(m)
    pom <- additional_capture(svyVGAM::svy_vglm(reformulate(xs[[nm]], "dm_stage"), design = design,
      family = VGAM::cumulative(parallel = TRUE, reverse = TRUE),
      control = VGAM::vglm.control(maxit = 100, epsilon = 1e-9)))
    stopifnot(!length(pom$warnings)); bp <- coef(pom$value)
    st <- vapply(names(b), function(n) { base <- sub(":[12]$", "", n)
      if (n %in% names(bp)) bp[[n]] else bp[[base]] }, 0)
    do.call(rbind, lapply(c(1, .5), function(mult) {
      f <- fit(xs[[nm]], unname(st) * mult); check(f, xs[[nm]])
      stopifnot(identical(names(coef(f$value)), names(b)))
      delta <- max(abs(coef(f$value) - b)); stopifnot(delta < 1e-5)
      data.frame(model = nm, start = if (mult == 1) "PO" else "PO_half", max_coef_difference = delta, pass = TRUE)
    }))
  }))
  ors <- do.call(rbind, lapply(names(xs), function(nm) {
    m <- models[[nm]]; s <- grep("^obesity_type", names(coef(m)), value = TRUE)
    b <- coef(m)[s]; se <- sqrt(diag(vcov(m)))[s]; crit <- qt(.975, df2(m))
    data.frame(model = nm, contrast = s, log_OR = unname(b), SE = unname(se), OR = unname(exp(b)),
      lower = unname(exp(b - crit * se)), upper = unname(exp(b + crit * se)), denominator_df = df2(m))
  }))
  probs <- do.call(rbind, lapply(names(xs), function(nm) {
    m <- models[[nm]]
    for (ob in levels(dat$obesity_type)) {
      scenario <- dat; scenario$obesity_type <- factor(ob, levels = levels(dat$obesity_type))
      pr <- ppo_probabilities(coef(m), ppo_prediction_design(m, scenario))
      stopifnot(all(is.finite(pr)), min(pr) >= -1e-8, max(pr) <= 1 + 1e-8,
        max(abs(rowSums(pr) - 1)) <= 1e-8)
    }
    ppo_standardized(m, dat, w, nm, df2(m))
  }))
  joint <- po[po$test == "remaining_joint", c("model", "F", "numerator_df", "denominator_df", "p")]
  names(joint)[-1] <- paste0("diagnostic_", names(joint)[-1])
  comparison <- merge(stability, joint, by = "model", sort = FALSE)
  comparison <- comparison[match(names(xs), comparison$model), ]; rownames(comparison) <- NULL
  comparison$stop_type <- c("not_applicable", stop_type, "not_applicable")
  comparison$drinking <- c("고위험음주", "모형에 없음", "월간음주")
  comparison$adoption <- c("보조: 후보 확장", "보조: 후진제거 민감도", "보조: 같은 새 표본 비교 기준")
  tables <- list(model_comparison = comparison, stage_cross_review = do.call(rbind, audit),
    predictor_design_gvif = gvif, proportional_odds_diagnostic = po, restart_stability = restart,
    obesity_OR = ors, standardized_probabilities = probs, reduced_variable_tests = rw, reduced_model_OR = reduced_or)
  # 이전 검증 결과와 현재 재적합 값도 대조한다(음주 정의 보존).
  old_or <- read.csv("reports/additional_validation/obesity_OR.csv", fileEncoding = "UTF-8")
  old_p <- read.csv("reports/additional_validation/standardized_probabilities.csv", fileEncoding = "UTF-8")
  for (nm in c("start19", "original_model3")) {
    same(ors$OR[ors$model == nm], old_or$OR[old_or$model == nm])
    same(probs$probability[probs$model == nm], old_p$probability[old_p$model == nm])
  }
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  save <- function(d, file) { con <- file(file.path(out_dir, file), "wb"); on.exit(close(con)); write.csv(d, con, row.names = FALSE) }
  for (nm in names(tables)) save(tables[[nm]], paste0(nm, ".csv"))
  input_files <- list.files(input_dir, pattern = "[.]csv$", full.names = TRUE)
  provenance <- data.frame(file = basename(input_files), snapshot_md5 = unname(tools::md5sum(input_files)),
    repository = "jodkeun-dotcom/SeoulGwaCheonan", PR = 49L,
    commit = "f4154d203087432e10a3b6a77f51f10057e0d5fd")
  save(provenance, "input_provenance.csv")
  save(data.frame(package = c("R", "survey", "VGAM", "svyVGAM"), version = c(as.character(getRversion()),
    vapply(c("survey", "VGAM", "svyVGAM"), function(x) as.character(packageVersion(x)), ""))), "package_versions.csv")
  plot_three_models(ors, probs, out_dir)
  cat("동일 새 공통표본: 3,914명; 원래 3,968명 결과 보존\n")
  cat("단계별 독립 재적합: 시작+12회 제거 = 13개, 전체 변수 검정·OR·효과 변화·최대 p 대조 PASS\n")
  print(comparison); print(rw); print(restart)
  cat("최대 조정 GVIF\n"); print(aggregate(adjusted_GVIF ~ model, gvif, max))
  print(ors[, c("model", "contrast", "OR", "lower", "upper")])
  print(probs[, c("model", "obesity_type", "stage", "probability", "lower", "upper")])
  cat("후진제거 결과 모형의 선택 후 p·CI는 탐색적 결과; 비유의 진단은 가정 충족 증명이 아님; 주 분석은 기존 모형 3·3,968명, 이 비교는 보조 분석\n")
  invisible(list(tables = tables))
}
```

## R/plot_three_models.R

```r
# 실제 독립 재적합 결과만 그린다. 축소 모형은 최종 채택과 구분한다.
plot_three_models <- function(ors, probs, out_dir, font_family = NULL) {
  ids <- c("start19", "reduced7", "original_model3")
  labels <- c("시작 모형 (19개)", "후진제거 결과 (7개)", "기존 모형 3 (9개)")
  cols <- c("#D16B24", "#167C60", "#3269A8"); symbols <- c(17, 15, 16)
  ob <- c("BMI 비만 아님·복부비만", "BMI 비만 아님·복부비만 아님",
    "BMI 비만·복부비만 아님", "BMI 비만·복부비만")
  stages <- c("정상", "당뇨병 전단계", "당뇨병")
  stopifnot(nrow(ors) == 9L, nrow(probs) == 36L)
  if (is.null(font_family)) font_family <- if (Sys.info()[["sysname"]] == "Darwin") "AppleGothic" else
    if (.Platform$OS.type == "windows") "Malgun Gothic" else "sans"
  open <- function(name, width, height) {
    args <- list(filename = file.path(out_dir, name), width = width, height = height, res = 160)
    if (Sys.info()[["sysname"]] == "Darwin") args$type <- "quartz"
    do.call(grDevices::png, args)
  }
  open("three_model_OR.png", 2400, 1250)
  tryCatch({
    layout(matrix(1:2, nrow = 1), widths = c(.67, .33))
    par(family = font_family, mar = c(7, 11, 6, 2))
    plot(NA, xlim = c(.29, 2.15), ylim = c(.5, 4.1), log = "x", xaxt = "n", yaxt = "n", ylab = "",
      xlab = "오즈비와 95% 신뢰구간 (기준: 복부비만만 있음)", main = "같은 3,914명에서 세 모형의 비만 유형 비교")
    ticks <- c(.3, .5, 1, 1.5, 2); axis(1, at = ticks, labels = sprintf("%.2f", ticks))
    axis(2, at = 3:1, labels = c("둘 다 없음", "BMI 비만만 있음", "둘 다 있음"), las = 1)
    abline(v = 1, col = "grey60", lty = 2)
    for (i in 1:3) {
      d <- ors[ors$model == ids[i], ]; d <- d[match(paste0("obesity_type", ob[-1]), d$contrast), ]
      yy <- 3:1 + c(.16, 0, -.16)[i]
      segments(d$lower, yy, d$upper, yy, col = cols[i], lwd = 2)
      points(d$OR, yy, col = cols[i], pch = symbols[i], cex = 1.2)
    }
    legend("topright", labels, col = cols, pch = symbols, bty = "n", cex = .95)
    mtext("보조 분석: 후보 확장·후진제거 민감도 / 주 분석 모형 3은 원래 3,968명", side = 3, line = .8, cex = .85)
    mtext("후진제거 결과 모형의 CI는 선택 후 값: 변수 선택 과정을 보정한 확증적 결과가 아님", side = 1, line = 5, cex = .78)
    par(family = font_family, mar = c(7, 1, 6, 1))
    plot.new(); plot.window(xlim = c(0, 1), ylim = c(.5, 4.1), yaxs = "r")
    text(.02, 3.7, "모형  /  OR (95% 신뢰구간)", adj = 0, font = 2)
    for (i in 1:3) {
      d <- ors[ors$model == ids[i], ]; d <- d[match(paste0("obesity_type", ob[-1]), d$contrast), ]
      text(.02, 3:1 + c(.16, 0, -.16)[i], paste0(c("시작", "축소", "기존 3")[i], "  ",
        sprintf("%.2f (%.2f–%.2f)", d$OR, d$lower, d$upper)), adj = 0, col = cols[i], cex = .95)
    }
  }, finally = dev.off())
  open("three_model_probabilities.png", 2500, 1150)
  tryCatch({
    ymax <- max(.66, ceiling(max(probs$upper) * 100) / 100)
    par(family = font_family, mfrow = c(1, 3), mar = c(8, 5, 4, 1), oma = c(4, 0, 5, 0))
    for (j in 1:3) {
      plot(NA, xlim = c(.5, 4.5), ylim = c(0, ymax), xaxt = "n", yaxt = "n", xlab = "",
        ylab = "보정 예측확률", main = stages[j])
      ticks <- seq(0, floor(ymax * 10) / 10, .1)
      axis(2, at = ticks, labels = paste0(round(ticks * 100), "%"), las = 1)
      axis(1, at = 1:4, labels = FALSE, tick = FALSE)
      mtext(c("복부비만만\n있음", "둘 다\n없음", "BMI 비만만\n있음", "둘 다\n있음"), side = 1, at = 1:4, line = 2.6, cex = .95)
      for (i in 1:3) {
        d <- probs[probs$model == ids[i] & probs$stage == stages[j], ]
        d <- d[match(ob, d$obesity_type), ]; xx <- 1:4 + c(-.12, 0, .12)[i]
        segments(xx, d$lower, xx, d$upper, col = cols[i], lwd = 2)
        points(xx, d$probability, col = cols[i], pch = symbols[i], cex = 1.25)
      }
      if (j == 1) legend("topright", labels, col = cols, pch = symbols, bty = "n", cex = .85)
    }
    mtext("같은 3,914명의 공변량 분포에서 보정한 세 모형 예측확률", outer = TRUE, line = 2.5, cex = 1.2, font = 2)
    mtext("단면자료의 보정 확률 · 미래 발병 위험이나 인과효과가 아님", outer = TRUE, line = 1, cex = .9)
    mtext("점: 보정 확률 / 선: 95% CI · 관측 공변량·가중치 분포 고정, 계수 델타 방법", side = 1, outer = TRUE, line = 1, cex = .85)
    mtext("후진제거 결과 모형의 CI는 선택 후 값: 변수 선택 과정을 보정한 확증적 결과가 아님", side = 1, outer = TRUE, line = 2.3, cex = .85)
  }, finally = dev.off())
}
```

## 실제 집계 출력

```text
동일 새 공통표본: 3,914명; 원래 3,968명 결과 보존
단계별 독립 재적합: 시작+12회 제거 = 13개, 전체 변수 검정·OR·효과 변화·최대 p 대조 PASS
            model    n predictors slopes design_df denominator_df iterations
1         start19 3914         19     37       161            124          6
2        reduced7 3914          7     15       161            146          6
3 original_model3 3914          9     19       161            142          6
  warnings min_cov_eigen min_probability max_probability rowsum_error
1        0  2.038820e-07     0.007174331       0.9308396 2.220446e-16
2        0  3.058445e-07     0.010512173       0.9029981 2.220446e-16
3        0  2.676568e-07     0.011560787       0.8943455 2.220446e-16
  prediction_builtin_error numerical_checks_pass diagnostic_F
1             8.171241e-14                  TRUE     1.219886
2             1.876277e-13                  TRUE     1.009534
3             1.866285e-13                  TRUE     1.258452
  diagnostic_numerator_df diagnostic_denominator_df diagnostic_p      stop_type
1                      33                        90    0.2289571 not_applicable
2                      11                       134    0.4414418     normal_end
3                      15                       126    0.2384208 not_applicable
     drinking                     adoption
1  고위험음주              보조: 후보 확장
2 모형에 없음        보조: 후진제거 민감도
3    월간음주 보조: 같은 새 표본 비교 기준
      variable q          F numerator_df denominator_df            p
1 obesity_type 3  68.290211            3            146 1.184693e-27
2          age 1 235.283086            1            146 3.081300e-32
3          sex 1  21.164339            1            146 9.072819e-06
4          edu 3   5.278505            3            146 1.745366e-03
5        dm_fh 4  40.866488            4            146 6.029414e-23
6         smk3 2   3.702973            2            146 2.699470e-02
7    pa_muscle 1   7.937270            1            146 5.513759e-03
            model   start max_coef_difference pass
1         start19      PO        7.232640e-07 TRUE
2         start19 PO_half        5.400151e-07 TRUE
3        reduced7      PO        2.602342e-07 TRUE
4        reduced7 PO_half        1.785147e-07 TRUE
5 original_model3      PO        3.210746e-07 TRUE
6 original_model3 PO_half        2.474114e-07 TRUE
최대 조정 GVIF
            model adjusted_GVIF
1 original_model3      1.399272
2        reduced7      1.394251
3         start19      1.486430
            model                                contrast        OR     lower
1         start19 obesity_typeBMI 비만 아님·복부비만 아님 0.4605472 0.3552869
2         start19      obesity_typeBMI 비만·복부비만 아님 0.6705753 0.4676707
3         start19           obesity_typeBMI 비만·복부비만 1.3357094 0.9923202
4        reduced7 obesity_typeBMI 비만 아님·복부비만 아님 0.4685463 0.3632150
5        reduced7      obesity_typeBMI 비만·복부비만 아님 0.6735976 0.4678079
6        reduced7           obesity_typeBMI 비만·복부비만 1.3622304 1.0136860
7 original_model3 obesity_typeBMI 비만 아님·복부비만 아님 0.4619971 0.3569731
8 original_model3      obesity_typeBMI 비만·복부비만 아님 0.6636392 0.4610301
9 original_model3           obesity_typeBMI 비만·복부비만 1.3616863 1.0105099
      upper
1 0.5969929
2 0.9615124
3 1.7979273
4 0.6044234
5 0.9699146
6 1.8306180
7 0.5979199
8 0.9552892
9 1.8349048
             model                obesity_type         stage probability
1          start19      BMI 비만 아님·복부비만          정상   0.3778167
2          start19      BMI 비만 아님·복부비만 당뇨병 전단계   0.4039393
3          start19      BMI 비만 아님·복부비만        당뇨병   0.2182439
4          start19 BMI 비만 아님·복부비만 아님          정상   0.5406244
5          start19 BMI 비만 아님·복부비만 아님 당뇨병 전단계   0.3360220
6          start19 BMI 비만 아님·복부비만 아님        당뇨병   0.1233535
7          start19      BMI 비만·복부비만 아님          정상   0.4607049
8          start19      BMI 비만·복부비만 아님 당뇨병 전단계   0.3748097
9          start19      BMI 비만·복부비만 아님        당뇨병   0.1644854
10         start19           BMI 비만·복부비만          정상   0.3213038
11         start19           BMI 비만·복부비만 당뇨병 전단계   0.4151690
12         start19           BMI 비만·복부비만        당뇨병   0.2635273
13        reduced7      BMI 비만 아님·복부비만          정상   0.3802913
14        reduced7      BMI 비만 아님·복부비만 당뇨병 전단계   0.4036462
15        reduced7      BMI 비만 아님·복부비만        당뇨병   0.2160625
16        reduced7 BMI 비만 아님·복부비만 아님          정상   0.5410280
17        reduced7 BMI 비만 아님·복부비만 아님 당뇨병 전단계   0.3356853
18        reduced7 BMI 비만 아님·복부비만 아님        당뇨병   0.1232866
19        reduced7      BMI 비만·복부비만 아님          정상   0.4631440
20        reduced7      BMI 비만·복부비만 아님 당뇨병 전단계   0.3738350
21        reduced7      BMI 비만·복부비만 아님        당뇨병   0.1630210
22        reduced7           BMI 비만·복부비만          정상   0.3193290
23        reduced7           BMI 비만·복부비만 당뇨병 전단계   0.4160781
24        reduced7           BMI 비만·복부비만        당뇨병   0.2645928
25 original_model3      BMI 비만 아님·복부비만          정상   0.3783329
26 original_model3      BMI 비만 아님·복부비만 당뇨병 전단계   0.4044546
27 original_model3      BMI 비만 아님·복부비만        당뇨병   0.2172125
28 original_model3 BMI 비만 아님·복부비만 아님          정상   0.5421669
29 original_model3 BMI 비만 아님·복부비만 아님 당뇨병 전단계   0.3352529
30 original_model3 BMI 비만 아님·복부비만 아님        당뇨병   0.1225802
31 original_model3      BMI 비만·복부비만 아님          정상   0.4643669
32 original_model3      BMI 비만·복부비만 아님 당뇨병 전단계   0.3735321
33 original_model3      BMI 비만·복부비만 아님        당뇨병   0.1621010
34 original_model3           BMI 비만·복부비만          정상   0.3175269
35 original_model3           BMI 비만·복부비만 당뇨병 전단계   0.4165812
36 original_model3           BMI 비만·복부비만        당뇨병   0.2658919
       lower     upper
1  0.3271787 0.4312685
2  0.3815207 0.4267663
3  0.1819676 0.2594584
4  0.5158002 0.5652487
5  0.3163951 0.3562320
6  0.1119698 0.1357177
7  0.4057735 0.5166076
8  0.3476055 0.4028283
9  0.1334986 0.2009964
10 0.2983414 0.3451641
11 0.3964301 0.4341565
12 0.2435630 0.2845124
13 0.3296476 0.4336818
14 0.3809267 0.4267867
15 0.1802493 0.2567626
16 0.5157320 0.5661144
17 0.3156960 0.3562814
18 0.1119052 0.1356488
19 0.4071690 0.5200636
20 0.3460101 0.4025203
21 0.1318479 0.1998677
22 0.2963091 0.3432650
23 0.3973522 0.4350495
24 0.2441659 0.2860819
25 0.3271331 0.4323966
26 0.3817090 0.4276181
27 0.1808701 0.2585522
28 0.5167551 0.5673613
29 0.3152926 0.3558201
30 0.1111015 0.1350647
31 0.4081248 0.5215301
32 0.3455544 0.4023822
33 0.1309206 0.1990071
34 0.2945627 0.3414148
35 0.3978906 0.4355146
36 0.2454047 0.2874381
후진제거 결과 모형의 선택 후 p·CI는 탐색적 결과; 비유의 진단은 가정 충족 증명이 아님; 주 분석은 기존 모형 3·3,968명, 이 비교는 보조 분석
```

단계별 대조 및 추론 수치는 CSV에 반올림 전 값으로 함께 보존한다. #52 합의: 주 분석은 기존 모형 3·3,968명, 이 산출물의 세 모형 비교는 같은 새 3,914명의 보조 분석이다.
