# 공식 원시자료 필요. 개인별 자료는 메모리에서만 사용한다.
local({
  source("R/run_week3_model1.R", encoding = "UTF-8")
  previous <- options()[c("survey.lonely.psu", "survey.adjust.domain.lonely")]
  destination <- tempfile("week3_model1_")
  on.exit(unlink(destination, recursive = TRUE), add = TRUE)
  result <- run_week3_model1(out_dir = destination)
  stopifnot(identical(options()[names(previous)], previous), result$stability$n == 3968L)
  # #26 결과와 교차 확인: 모형 1 이탈도·비만 유형 Wald F
  aic <- read.csv("reports/week3_model3/design_aic.csv")
  t3 <- read.csv("reports/week3_model3/type3_adjusted_wald.csv")
  stopifnot(abs(result$stability$deviance - aic$minus2_normalized_loglik[aic$model == "model1"]) < 1e-3,
            abs(result$tests$F[1] - t3[t3[[1]] == "model1" & t3[[2]] == "obesity_type", 3]) < 1e-3)
  for (name in c("odds_ratios.csv", "wald_tests.csv", "fit_stability.csv",
                 "proportional_odds_diagnostic.csv", "threshold_specific_or.csv")) {
    actual <- read.csv(file.path(destination, name), check.names = FALSE)
    expected <- read.csv(file.path("reports/week3_model1", name), check.names = FALSE)
    stopifnot(isTRUE(all.equal(actual, expected, tolerance = 1e-6, check.attributes = FALSE)))
  }
  message("모형 1 검증 통과: 3,968명, #26 이탈도·Wald F 일치, 재실행 CSV 일치, 옵션 복구")
})
