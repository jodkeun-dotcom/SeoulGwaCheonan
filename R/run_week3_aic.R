# 강의의 AIC 원리를 복합표본 순서형 모형에 적용한 수동 dAIC 보조 계산.
# svyolr의 공식 AIC 메서드가 아니다. 모든 절단점과 기울기를 포함한다.
# 근거·공식·제약: docs/lecture_analysis_alignment.md
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
source("R/read_knhanes_2024.R", encoding = "UTF-8")
source("R/make_analysis_data.R", encoding = "UTF-8")
source("R/set_model_references.R", encoding = "UTF-8")
source("R/make_survey_design.R", encoding = "UTF-8")

design_aic_svyolr <- function(model, numerical_check = TRUE) {
  if (!inherits(model, "svyolr") || model$method != "logistic" || model$convergence != 0L)
    stop("수렴한 logistic svyolr 모형이 필요합니다.")
  design <- model$survey.design; w <- as.numeric(weights(design))
  if (any(!is.finite(w) | w <= 0)) stop("양의 유한 가중치가 필요합니다.")
  wn <- w / mean(w) # 모든 후보에서 가중치 합을 같은 실제 표본 수로 정규화.
  b <- c(model$coefficients, model$zeta)
  V <- vcov(model)[names(b), names(b), drop = FALSE]
  # svyolr가 저장한 정보행렬은 원 가중치 척도이므로 우도와 같은 척도로 바꾼다.
  info <- model$Hessian[names(b), names(b), drop = FALSE] / mean(w)
  if (any(!is.finite(info)) || min(eigen(info, symmetric = TRUE)$values) <= 0)
    stop("정보행렬이 양정치가 아닙니다.")
  X <- model.matrix(delete.response(terms(model)), design$variables, contrasts.arg = model$contrasts)
  X <- X[, names(model$coefficients), drop = FALSE]
  y <- as.integer(model.response(model.frame(formula(model), design$variables)))
  nb <- length(model$coefficients)
  nll <- function(theta) {
    eta <- drop(X %*% theta[seq_len(nb)])
    p1 <- plogis(theta[nb + 1] - eta); p2 <- plogis(theta[nb + 2] - eta)
    p <- cbind(p1, p2 - p1, 1 - p2)[cbind(seq_along(y), y)]
    if (any(p <= 0) || any(!is.finite(p))) return(Inf)
    -sum(wn * log(p))
  }
  minus2loglik <- 2 * nll(b)
  stopifnot(isTRUE(all.equal(minus2loglik, model$deviance, tolerance = 1e-7)))
  effective_parameters <- sum(diag(info %*% V))
  if (!is.finite(effective_parameters) || effective_parameters <= 0)
    stop("dAIC 벌점 계산을 확인하세요.")
  # 저장된 Hessian의 척도·파라미터화를 독립적인 수치 미분으로 대조한다.
  info_error <- penalty_error <- NA_real_
  if (numerical_check) {
    numeric_info <- optimHess(b, nll, control = list(ndeps = rep(1e-5, length(b))))
    info_error <- max(abs(numeric_info - info)) / max(abs(info))
    penalty_error <- abs(sum(diag(numeric_info %*% V)) - effective_parameters)
    stopifnot(info_error < .005, penalty_error < .02)
  }
  data.frame(n = length(w), slope_parameters = nb, threshold_parameters = length(model$zeta),
    total_parameters = length(b), minus2_normalized_loglik = minus2loglik,
    effective_parameters = effective_parameters,
    design_adjusted_AIC = minus2loglik + 2 * effective_parameters,
    numerical_information_relative_error = info_error, numerical_penalty_error = penalty_error)
}

# 강의의 소문자 anova(..., test='LRT') 역할: 복합표본 Rao-Scott 보정으로 구현.
survey_lrt_svyolr <- function(full_model, added_terms) {
  if (!inherits(full_model, "svyolr")) stop("svyolr 객체가 필요합니다.")
  normalized <- full_model
  mean_weight <- mean(as.numeric(weights(full_model$survey.design)))
  normalized$Hessian <- full_model$Hessian / mean_weight
  normalized$survey.design$prob <- full_model$survey.design$prob * mean_weight
  # 가중 deviance와 정보행렬 모두 가중치 합=n 척도로 일치시킨다.
  survey::regTermTest(normalized, added_terms, method = "LRT")
}

# X의 가중 상관 구조를 이용하는 기하학적 GVIF 진단이다. 가설검정이 아니다.
weighted_predictor_gvif <- function(model) {
  dat <- model$survey.design$variables
  mm <- model.matrix(delete.response(terms(model)), dat, contrasts.arg = model$contrasts)
  assignment <- attr(mm, "assign")
  mm <- mm[, assignment != 0, drop = FALSE]; assignment <- assignment[assignment != 0]
  w <- as.numeric(weights(model$survey.design)); w <- w / sum(w)
  centered <- sweep(mm, 2, colSums(mm * w), "-")
  S <- crossprod(centered * sqrt(w)); R <- cov2cor(S)
  logdet <- function(x) {
    if (!nrow(x)) return(0)
    ans <- determinant(x, logarithm = TRUE)
    if (ans$sign <= 0) stop("설계행렬 상관행렬이 특이합니다.")
    as.numeric(ans$modulus)
  }
  terms <- attr(terms(model), "term.labels")
  do.call(rbind, lapply(seq_along(terms), function(i) {
    keep <- assignment == i; k <- sum(keep)
    gvif <- exp(logdet(R[keep, keep, drop = FALSE]) +
      logdet(R[!keep, !keep, drop = FALSE]) - logdet(R))
    data.frame(variable = terms[i], df = k, weighted_GVIF = gvif,
      adjusted_GVIF = gvif^(1/(2*k)),
      interpretation = "weighted predictor geometry; no survey hypothesis test")
  }))
}

run_week3_aic <- function(zip_path = NULL, out_dir = "reports/week3_model3/local") {
  old <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(old), add = TRUE)
  if (is.null(zip_path)) {
    zip_path <- "data/raw/HN24_ALL(SAS).zip"
    if (!file.exists(zip_path)) zip_path <- "data/HN24_ALL(SAS).zip"
  }
  raw <- read_knhanes_2024(zip_path)
  a <- set_model_references(make_analysis_data(raw))
  for (v in c(model_vars, "analysis_complete")) raw[[v]] <- a[[v]]
  design <- subset(make_knhanes_design(raw), analysis_complete)
  stopifnot(nrow(design$variables) == 3968L)
  forms <- list(model1 = dm_stage ~ obesity_type + age + sex,
    model2 = dm_stage ~ obesity_type + age + sex + dm_fh + pa_aerobic + smk3 + dr_month,
    model3 = dm_stage ~ obesity_type + age + sex + dm_fh + pa_aerobic + smk3 + dr_month + ho_incm + edu)
  models <- lapply(forms, function(f) {
    m <- survey::svyolr(f, design, method = "logistic")
    # 위치 인수와 이름 인수가 중복되지 않게 전체 call을 명시한다.
    m$call <- as.call(list(quote(survey::svyolr), formula = f, design = quote(design), method = "logistic"))
    m
  })
  for (m in models) stopifnot(identical(m$survey.design$variables$ID, design$variables$ID),
    identical(as.numeric(weights(m$survey.design)), as.numeric(weights(design))))
  result <- do.call(rbind, lapply(names(models), function(nm)
    cbind(model = nm, design_aic_svyolr(models[[nm]]))))
  result$delta_dAIC <- result$design_adjusted_AIC - min(result$design_adjusted_AIC)
  result$rank <- rank(result$design_adjusted_AIC, ties.method = "min")
  type3 <- do.call(rbind, lapply(names(models), function(nm) {
    m <- models[[nm]]
    do.call(rbind, lapply(attr(terms(m), "term.labels"), function(v) {
      tt <- survey::regTermTest(m, reformulate(v), method = "Wald")
      data.frame(model = nm, variable = v, F = as.numeric(tt$Ftest),
        numerator_df = tt$df, denominator_df = tt$ddf, p = tt$p)
    }))
  }))
  gvif <- do.call(rbind, lapply(names(models), function(nm)
    cbind(model = nm, weighted_predictor_gvif(models[[nm]]))))
  pairs <- list(model1_to_model2 = list(full = "model2", reduced = "model1",
      added = ~dm_fh + pa_aerobic + smk3 + dr_month),
    model2_to_model3 = list(full = "model3", reduced = "model2", added = ~ho_incm + edu))
  lrt_objects <- lapply(pairs, function(p) survey_lrt_svyolr(models[[p$full]], p$added))
  lrt <- do.call(rbind, lapply(names(pairs), function(nm) {
    p <- pairs[[nm]]; tt <- lrt_objects[[nm]]
    direct_difference <- models[[p$reduced]]$deviance - models[[p$full]]$deviance
    stopifnot(abs(tt$chisq - direct_difference) < .001)
    data.frame(comparison = nm, raw_2logLR = as.numeric(tt$chisq),
      working_2logLR = as.numeric(tt$chisq) / mean(tt$lambda),
      numerator_df = tt$df, denominator_df = tt$ddf, p = tt$p,
      lambda_min = min(tt$lambda), lambda_max = max(tt$lambda),
      method = "Rao-Scott working likelihood ratio; weights sum=n")
  }))
  # 강의 4.6 분류표: 세 범주의 최대 예측확률 분류. 같은 표본의 겉보기 성능이다.
  apparent <- as.matrix(predict(models$model3, type = "probs"))
  actual <- design$variables$dm_stage
  predicted <- factor(max.col(apparent, ties.method = "first"), levels = 1:3, labels = levels(actual))
  weight <- as.numeric(weights(design)); weight <- weight / sum(weight)
  classification <- as.data.frame(table(actual = actual, predicted = predicted))
  weighted_classification <- as.data.frame(xtabs(weight ~ actual + predicted))
  stopifnot(identical(classification[c("actual", "predicted")],
    weighted_classification[c("actual", "predicted")]))
  names(classification)[3] <- "unweighted_n"
  classification$weighted_proportion <- weighted_classification$Freq
  # 관찰 분포와 같은 공변량에서 적합한 확률을 비교하는 집단별 기술적 잔차 요약.
  # 표준화 예측확률(집단을 가상 변경한 값)과 섞지 않으며, 정식 적합도 검정은 아니다.
  calibration <- do.call(rbind, lapply(levels(design$variables$obesity_type), function(g) {
    keep <- design$variables$obesity_type == g
    ww <- weight[keep] / sum(weight[keep])
    observed <- vapply(levels(actual), function(s) sum(ww * (actual[keep] == s)), 0.0)
    fitted <- colSums(apparent[keep, , drop = FALSE] * ww)
    data.frame(obesity_type = g, stage = levels(actual), n_group = sum(keep),
      observed_weighted_probability = observed, fitted_weighted_probability = fitted,
      observed_minus_fitted = observed - fitted,
      scope = "descriptive apparent calibration; no chi-square goodness-of-fit p")
  }))
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  write.csv(result, file.path(out_dir, "design_aic.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(type3, file.path(out_dir, "type3_adjusted_wald.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(gvif, file.path(out_dir, "weighted_predictor_gvif.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(lrt, file.path(out_dir, "nested_model_lrt.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(classification, file.path(out_dir, "apparent_classification.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(calibration, file.path(out_dir, "apparent_group_fit.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  transcript <- c("# R 실행 코드와 실제 집계 출력 (개인별 자료는 출력하지 않음)",
    "> source('R/run_week3_aic.R', encoding='UTF-8')", "> comparison <- run_week3_aic()", "",
    "> comparison$table", capture.output(print(result, row.names = FALSE, digits = 6)), "",
    "# 소문자 anova의 모형 비교 역할: 복합표본 보정 LRT", "> comparison$lrt",
    capture.output(print(lrt, row.names = FALSE, digits = 6)), "",
    "# 다른 X를 모두 보정한 Type III 역할의 공동 Wald 검정", "> comparison$type3",
    capture.output(print(type3, row.names = FALSE, digits = 6)), "",
    "# 가중 설계행렬의 중복 진단: GVIF는 가설검정이 아니며 자동 변수 삭제에 사용하지 않음",
    "> comparison$gvif", capture.output(print(gvif, row.names = FALSE, digits = 6)), "",
    "# 같은 표본의 겉보기 분류표: 외부검증·미래발병 예측 성능 아님", "> comparison$classification",
    capture.output(print(classification, row.names = FALSE, digits = 6)), "",
    "# 관찰값-적합값 차이: 기술적 집계, 적합도 검정 아님", "> comparison$calibration",
    capture.output(print(calibration, row.names = FALSE, digits = 6)), "",
    "# 주 분석 결과 출력", "> read.csv('reports/week3_model3/primary_ordinal_odds_ratios.csv')",
    capture.output(print(read.csv("reports/week3_model3/primary_ordinal_odds_ratios.csv"), row.names = FALSE, digits = 6)),
    "", "# 전체 비례오즈 진단 위반 신호는 유지됨. dAIC 최솟값으로 가정 충족을 주장하지 않음.")
  writeLines(trimws(transcript, which = "right"), file.path(out_dir, "code_and_results.txt"))
  message("모형 1~3의 dAIC·보정 LRT·Type III 역할 Wald·가중 GVIF와 코드/출력 기록 완료")
  invisible(list(table = result, models = models, type3 = type3, gvif = gvif, lrt = lrt,
    lrt_objects = lrt_objects, classification = classification, calibration = calibration))
}
