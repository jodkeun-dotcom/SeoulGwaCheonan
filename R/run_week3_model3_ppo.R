# 조은 3주차: 확정 기준에 따른 가족력 부분 비례오즈 모형 3와 모형 2 비교.
# 공통표본·원자료·기준 범주를 유지한다. 최종 채택은 독립 리뷰와 팀 합의로 남긴다.
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
source("R/read_knhanes_2024.R", encoding = "UTF-8")
source("R/make_analysis_data.R", encoding = "UTF-8")
source("R/set_model_references.R", encoding = "UTF-8")
source("R/make_survey_design.R", encoding = "UTF-8")

# VGAM 제약 행렬을 두 누적 로짓의 설계행렬로 펼친다. 계수 순서에 의존하지 않는다.
ppo_prediction_design <- function(model, newdata) {
  fit <- model$fit; beta <- coef(model); cons <- VGAM::constraints(fit)
  nd <- newdata
  for (v in names(nd)) if (is.factor(nd[[v]])) attr(nd[[v]], "contrasts") <- NULL
  X <- model.matrix(delete.response(terms(formula(fit))), nd, contrasts.arg = fit@contrasts)
  stopifnot(identical(colnames(X), names(cons)))
  D <- lapply(1:2, function(j) matrix(0, nrow(X), length(beta), dimnames = list(NULL, names(beta))))
  for (v in colnames(X)) {
    cm <- cons[[v]]
    bn <- if (ncol(cm) == 1L) v else paste0(v, ":", seq_len(ncol(cm)))
    stopifnot(all(bn %in% names(beta)))
    for (j in 1:2) D[[j]][, bn] <- outer(X[, v], cm[j, ])
  }
  D
}
ppo_probabilities <- function(beta, D) {
  q1 <- plogis(drop(D[[1]] %*% beta)); q2 <- plogis(drop(D[[2]] %*% beta))
  cbind(1 - q1, q1 - q2, q2)
}
ppo_standardized <- function(model, dat, weights, label, ddf) {
  b <- coef(model); V <- vcov(model)[names(b), names(b), drop = FALSE]
  w <- weights / sum(weights)
  do.call(rbind, lapply(levels(dat$obesity_type), function(g) {
    nd <- dat; nd$obesity_type <- factor(rep(g, nrow(nd)), levels = levels(dat$obesity_type))
    D <- ppo_prediction_design(model, nd)
    p <- ppo_probabilities(b, D)
    nd2 <- nd
    for (v in names(nd2)) if (is.factor(nd2[[v]])) attr(nd2[[v]], "contrasts") <- NULL
    builtin <- VGAM::predictvglm(model$fit, newdata = nd2, type = "response")
    stopifnot(max(abs(p - builtin)) < 1e-10, all(is.finite(p)), min(p) >= 0,
              max(p) <= 1, max(abs(rowSums(p) - 1)) < 1e-10)
    q1 <- plogis(drop(D[[1]] %*% b)); q2 <- plogis(drop(D[[2]] %*% b))
    A <- colSums(D[[1]] * (w * q1 * (1 - q1)))
    B <- colSums(D[[2]] * (w * q2 * (1 - q2)))
    G <- rbind(-A, A - B, B)
    est <- colSums(p * w); se <- sqrt(pmax(diag(G %*% V %*% t(G)), 0))
    crit <- qt(.975, ddf); logit_se <- se / (est * (1 - est))
    data.frame(model = label, obesity_type = g, stage = levels(dat$dm_stage), probability = est,
      SE = se, lower = plogis(qlogis(est) - crit * logit_se), upper = plogis(qlogis(est) + crit * logit_se),
      denominator_df = ddf, CI_scope = "coefficient delta; observed covariate/weight distribution fixed",
      row.names = NULL)
  }))
}

run_week3_model3_ppo <- function(zip_path = NULL, out_dir = "reports/week3_model3_ppo/local") {
  for (p in c("haven", "survey", "VGAM", "svyVGAM"))
    if (!requireNamespace(p, quietly = TRUE)) stop("먼저 setup_week3.R을 실행하세요.")
  old <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(old), add = TRUE)
  if (is.null(zip_path)) {
    zip_path <- "data/raw/HN24_ALL(SAS).zip"
    if (!file.exists(zip_path)) zip_path <- "data/HN24_ALL(SAS).zip"
  }
  raw <- read_knhanes_2024(zip_path); a <- set_model_references(make_analysis_data(raw))
  refs <- c(obesity_type = "BMI 비만 아님·복부비만", sex = "남자", dm_fh = "없음",
    pa_aerobic = "실천", smk3 = "비흡연", dr_month = "월간음주 아님", ho_incm = "상", edu = "대졸 이상")
  stopifnot(nrow(a) == 6997L, sum(a$analysis_complete) == 3968L,
    all(vapply(names(refs), function(v) levels(a[[v]])[1] == refs[[v]], logical(1))))
  for (v in c(model_vars, "analysis_complete")) raw[[v]] <- a[[v]]
  design <- subset(make_knhanes_design(raw), analysis_complete)
  dat <- design$variables; weights <- as.numeric(weights(design))
  stopifnot(survey::degf(design) == 161, nrow(dat) == 3968L)
  x2 <- c("obesity_type", "age", "sex", "dm_fh", "pa_aerobic", "smk3", "dr_month")
  x3 <- c(x2, "ho_incm", "edu")
  f2 <- reformulate(x2, "dm_stage"); f3 <- reformulate(x3, "dm_stage")
  warnings <- character()
  capture <- function(expr) withCallingHandlers(expr, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
  })
  fit <- function(f, parallel, ...) capture(svyVGAM::svy_vglm(f, design = design,
    family = VGAM::cumulative(parallel = parallel, reverse = TRUE),
    control = VGAM::vglm.control(maxit = 100, epsilon = 1e-9), ...))
  ppo2 <- fit(f2, FALSE ~ dm_fh); ppo3 <- fit(f3, FALSE ~ dm_fh)
  po3 <- fit(f3, TRUE)
  models <- list(model2_ppo = ppo2, model3_ppo = ppo3, model3_po_supplementary = po3)
  slopes <- function(m) names(coef(m))[!grepl("^\\(Intercept\\)", names(coef(m)))]
  ddf <- function(m) survey::degf(design) - length(slopes(m))
  stopifnot(length(slopes(ppo2)) == 13L, length(slopes(ppo3)) == 19L,
    ddf(ppo2) == 148, ddf(ppo3) == 142, ddf(po3) == 144)
  # 실제 제약 구조 검증: 가족력 두 대비만 두 계수, 나머지 기울기는 공통.
  for (m in list(ppo2, ppo3)) {
    cons <- VGAM::constraints(m$fit); sn <- setdiff(names(cons), "(Intercept)")
    fh <- grep("^dm_fh", sn, value = TRUE)
    stopifnot(length(fh) == 2L,
      all(vapply(cons[fh], function(z) identical(unname(z), diag(2)), logical(1))),
      all(vapply(cons[setdiff(sn, fh)], function(z) identical(unname(z), matrix(1, 2, 1)), logical(1))))
  }
  # 큰 모형의 추가 소득·교육 계수를 0으로 두면 같은 링크·제약의 모형 2를 재현해야 한다.
  constrained_beta <- coef(ppo3)
  common <- intersect(names(coef(ppo2)), names(constrained_beta))
  constrained_beta[] <- 0; constrained_beta[common] <- coef(ppo2)[common]
  D3 <- ppo_prediction_design(ppo3, dat)
  nested_error <- max(abs(ppo_probabilities(constrained_beta, D3) - VGAM::fitted(ppo2$fit)))
  stopifnot(nested_error < 1e-10)

  or_table <- function(m, label) {
    s <- slopes(m); b <- coef(m)[s]; se <- sqrt(diag(vcov(m)))[s]; crit <- qt(.975, ddf(m))
    data.frame(model = label, coefficient = s, estimate = unname(b), SE = unname(se), OR = unname(exp(b)),
      lower = unname(exp(b - crit * se)), upper = unname(exp(b + crit * se)),
      p = unname(2 * pt(-abs(b / se), ddf(m))), denominator_df = ddf(m), row.names = NULL)
  }
  ors <- do.call(rbind, Map(or_table, models, names(models)))
  wald <- function(m, C, label) {
    b <- coef(m); V <- vcov(m)[names(b), names(b), drop = FALSE]
    stopifnot(identical(colnames(C), names(b)))
    z <- drop(C %*% b); S <- C %*% V %*% t(C); q <- nrow(C)
    stopifnot(qr(C)$rank == q, qr(S)$rank == q)
    Fst <- drop(crossprod(z, solve(S, z))) / q
    data.frame(test = label, F = Fst, numerator_df = q, denominator_df = ddf(m),
      p = pf(Fst, q, ddf(m), lower.tail = FALSE), row.names = NULL)
  }
  select <- function(m, pattern) {
    b <- coef(m); ii <- grep(pattern, names(b)); stopifnot(length(ii) > 0)
    C <- diag(length(b))[ii, , drop = FALSE]; colnames(C) <- names(b); C
  }
  tests <- rbind(
    wald(ppo3, select(ppo3, "^(ho_incm|edu)"), "model2_to_model3_add_income_education"),
    wald(ppo3, select(ppo3, "^ho_incm"), "model3_income_adjusted_for_education"),
    wald(ppo3, select(ppo3, "^edu"), "model3_education_adjusted_for_income"),
    wald(ppo3, select(ppo3, "^obesity_type"), "model3_obesity_overall"))
  stopifnot(identical(tests$numerator_df, c(6L, 3L, 3L, 3L)))
  # 가족력 경계 차이(적합된 부분 비례오즈 자체의 2df 공동 Wald)는 보조 결과로 구분.
  Cfh <- matrix(0, 2, length(coef(ppo3)), dimnames = list(NULL, names(coef(ppo3))))
  for (j in 1:2) {
    term <- c("dm_fh있음", "dm_fh모름")[j]
    Cfh[j, paste0(term, ":1")] <- 1; Cfh[j, paste0(term, ":2")] <- -1
  }
  family_test <- wald(ppo3, Cfh, "supplementary_PPO_family_boundary_difference")

  # 확정 기준 §2: 모든 경계별 기울기를 허용한 별도의 진단 모형.
  stack <- rbind(transform(raw, threshold = factor("above_normal", c("above_normal", "diabetes")),
    y_high = as.integer(dm_stage) > 1), transform(raw,
    threshold = factor("diabetes", c("above_normal", "diabetes")), y_high = as.integer(dm_stage) > 2))
  sd <- subset(survey::svydesign(ids = ~psu, strata = ~kstrata, weights = ~wt_itvex,
    data = stack, nest = TRUE), analysis_complete)
  diagnostic_fit <- capture(survey::svyglm(reformulate(paste0("threshold * (", paste(x3, collapse = " + "), ")"),
    "y_high"), sd, family = quasibinomial()))
  stopifnot(diagnostic_fit$converged, diagnostic_fit$rank == 36L,
    diagnostic_fit$df.residual == survey::degf(sd) - (diagnostic_fit$rank - 1L), diagnostic_fit$df.residual == 126)
  diagnose <- function(vars, label, role) {
    t <- survey::regTermTest(diagnostic_fit, reformulate(paste0("threshold:", vars)),
      method = "Wald", df = diagnostic_fit$df.residual)
    data.frame(test = label, role = role, F = as.numeric(t$Ftest), numerator_df = t$df,
      denominator_df = t$ddf, p = as.numeric(t$p), row.names = NULL)
  }
  po_diag <- rbind(diagnose("dm_fh", "family", "protocol: family relaxation"),
    diagnose(setdiff(x3, "dm_fh"), "remaining_joint", "protocol: remaining constraints with free family"),
    diagnose(x3, "all", "original overall diagnostic"),
    do.call(rbind, lapply(setdiff(x3, "dm_fh"), function(v) diagnose(v, v, "exploratory only"))))
  stopifnot(identical(po_diag$numerator_df[1:3], c(2L, 15L, 17L)))

  stability <- do.call(rbind, lapply(c("model2_ppo", "model3_ppo"), function(label) {
    m <- models[[label]]; b <- coef(m); V <- vcov(m)
    form <- if (label == "model2_ppo") f2 else f3
    shifted <- fit(form, FALSE ~ dm_fh, coefstart = b * .5)
    probs <- VGAM::fitted(m$fit); eta <- VGAM::predict(m$fit)
    scenarios <- do.call(rbind, lapply(levels(dat$obesity_type), function(g) {
      nd <- dat; nd$obesity_type <- factor(rep(g, nrow(nd)), levels = levels(dat$obesity_type))
      ppo_probabilities(b, ppo_prediction_design(m, nd))
    }))
    tol <- 1e-10; min_eigen <- min(eigen(V, symmetric = TRUE)$values)
    difference <- max(abs(coef(shifted) - b))
    stopifnot(m$fit@iter < 100, shifted$fit@iter < 100, all(is.finite(c(b, coef(shifted), V))),
      min_eigen > 0, all(diag(V) > 0), all(is.finite(probs)), min(probs) > 0, max(probs) < 1,
      max(abs(rowSums(probs) - 1)) < tol, all(eta[, 1] >= eta[, 2]),
      all(is.finite(scenarios)), min(scenarios) > 0, max(scenarios) < 1,
      max(abs(rowSums(scenarios) - 1)) < tol, difference < 1e-5)
    data.frame(model = label, n = nrow(dat), design_df = survey::degf(design),
      slope_parameters = length(slopes(m)), inference_df = ddf(m), iterations = m$fit@iter,
      all_finite = TRUE, min_cov_eigenvalue = min_eigen, obs_min_probability = min(probs),
      obs_max_probability = max(probs), obs_max_rowsum_error = max(abs(rowSums(probs) - 1)),
      obs_monotonicity_violations = sum(eta[, 1] < eta[, 2]),
      scenario_min_probability = min(scenarios), scenario_max_probability = max(scenarios),
      scenario_max_rowsum_error = max(abs(rowSums(scenarios) - 1)),
      scenario_monotonicity_violations = sum(scenarios[, 2] < 0),
      shifted_iterations = shifted$fit@iter, shifted_max_coefficient_difference = difference,
      probability_tolerance = tol, row.names = NULL)
  }))
  stopifnot(po3$fit@iter < 100, all(is.finite(c(coef(po3), vcov(po3)))))
  probabilities <- capture(do.call(rbind, Map(function(m, n) ppo_standardized(m, dat, weights, n, ddf(m)),
    models, names(models))))
  m2 <- ors[ors$model == "model2_ppo" & grepl("^obesity_type", ors$coefficient), ]
  m3 <- ors[ors$model == "model3_ppo" & grepl("^obesity_type", ors$coefficient), ]
  stopifnot(identical(m2$coefficient, m3$coefficient))
  obesity_comparison <- data.frame(coefficient = m2$coefficient, model2_OR = m2$OR, model2_lower = m2$lower,
    model2_upper = m2$upper, model2_p = m2$p, model3_OR = m3$OR, model3_lower = m3$lower,
    model3_upper = m3$upper, model3_p = m3$p, log_OR_change = m3$estimate - m2$estimate)
  p2 <- probabilities[probabilities$model == "model2_ppo", ]; p3 <- probabilities[probabilities$model == "model3_ppo", ]
  probability_change <- data.frame(obesity_type = p2$obesity_type, stage = p2$stage,
    model2_probability = p2$probability, model3_probability = p3$probability,
    change_percentage_points = 100 * (p3$probability - p2$probability),
    CI_scope = "point difference only; cross-model covariance not estimated")
  references <- data.frame(variable = names(refs), reference = unname(refs))
  sample <- data.frame(raw_n = nrow(raw), analysis_n = nrow(dat), design_df = survey::degf(design),
    weighted_total = sum(weights), nested_probability_max_error = nested_error)
  versions <- data.frame(package = c("R", "survey", "VGAM", "svyVGAM"),
    version = c(as.character(getRversion()), vapply(c("survey", "VGAM", "svyVGAM"),
      function(p) as.character(utils::packageVersion(p)), character(1))))
  outputs <- list(odds_ratios = ors, model_comparison = tests, proportional_odds_diagnostic = po_diag,
    family_boundary_wald = family_test, fit_stability = stability, standardized_probabilities = probabilities,
    obesity_model2_vs_model3 = obesity_comparison, probability_change = probability_change,
    references = references, sample_check = sample, package_versions = versions)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  for (name in names(outputs)) write.csv(outputs[[name]], file.path(out_dir, paste0(name, ".csv")),
    row.names = FALSE, fileEncoding = "UTF-8", eol = "\n")
  writeLines(if (length(warnings)) unique(warnings) else "No warnings captured.", file.path(out_dir, "warnings.txt"))
  message("모형 3 부분 비례오즈: 3,968명, 모형 2 비교·진단·안정성·표준화 확률 저장: ", out_dir)
  invisible(list(outputs = outputs, models = models, diagnostic_fit = diagnostic_fit, design = design,
    warnings = warnings, nested_probability_error = nested_error))
}
