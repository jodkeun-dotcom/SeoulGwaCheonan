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
