local({
  source("R/run_week3_aic.R", encoding = "UTF-8")
  out <- tempfile("aic_validation_")
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  old <- options()[c("survey.lonely.psu", "survey.adjust.domain.lonely")]
  result <- run_week3_aic(out_dir = out)
  stopifnot(identical(options()[names(old)], old), all(result$table$n == 3968),
    min(result$table$delta_dAIC) == 0, all(is.finite(result$table$design_adjusted_AIC)))
  model <- result$models$model3
  base <- design_aic_svyolr(model, numerical_check = FALSE)
  # 가중치 단위(원 가중치 vs 상수배)를 바꾸어도 정규화된 지표는 같아야 한다.
  scaled <- model
  scaled$survey.design$prob <- model$survey.design$prob / 7
  scaled$Hessian <- model$Hessian * 7
  scaled_result <- design_aic_svyolr(scaled, numerical_check = FALSE)
  stopifnot(isTRUE(all.equal(base, scaled_result, tolerance = 1e-8)))
  # V가 모형 기반 정보행렬의 역행렬이면 trace 벌점은 모수 수로 환원된다.
  ideal <- model
  info <- model$Hessian / mean(as.numeric(weights(model$survey.design)))
  ideal$var <- solve(info)
  check <- design_aic_svyolr(ideal, numerical_check = FALSE)
  stopifnot(abs(check$effective_parameters - check$total_parameters) < 1e-6)
  snapshot <- "reports/week3_model3/design_aic.csv"
  if (file.exists(snapshot)) stopifnot(isTRUE(all.equal(read.csv(snapshot), result$table,
    tolerance = 1e-6, check.attributes = FALSE)))
  stopifnot(nrow(result$type3) == 19L,
    result$type3$numerator_df[result$type3$model == "model3" & result$type3$variable == "obesity_type"] == 3,
    result$type3$numerator_df[result$type3$model == "model3" & result$type3$variable == "edu"] == 3,
    all(result$gvif$weighted_GVIF >= 1 - 1e-8),
    sum(result$classification$unweighted_n) == 3968,
    abs(sum(result$classification$weighted_proportion) - 1) < 1e-8,
    nrow(result$calibration) == 12L)
  tt1 <- survey_lrt_svyolr(model, ~ho_incm + edu)
  tt2 <- survey_lrt_svyolr(scaled, ~ho_incm + edu)
  stopifnot(abs(tt1$p - tt2$p) < 1e-6)
  for (name in c("type3_adjusted_wald.csv", "weighted_predictor_gvif.csv", "nested_model_lrt.csv",
      "apparent_classification.csv", "apparent_group_fit.csv")) {
    fixed <- file.path("reports/week3_model3", name)
    if (file.exists(fixed)) stopifnot(isTRUE(all.equal(read.csv(fixed),
      read.csv(file.path(out, name)), tolerance = 1e-6, check.attributes = FALSE)))
  }
  message("dAIC 검증 통과: 수치 Hessian, 동일 ID/가중치, 상수배 불변성, 모형 기반 AIC 환원, CSV 재현")
})
