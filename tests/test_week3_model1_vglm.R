# 공식 원시자료 필요. 개인별 자료는 메모리에서만 사용한다.
local({
  source("R/run_week3_model1_vglm.R", encoding = "UTF-8")
  previous <- options()[c("survey.lonely.psu", "survey.adjust.domain.lonely")]
  destination <- tempfile("week3_model1_vglm_")
  on.exit(unlink(destination, recursive = TRUE), add = TRUE)
  result <- run_week3_model1_vglm(out_dir = destination)
  stopifnot(identical(options()[names(previous)], previous))
  # #27 svyolr 결과와 같은 점추정(엔진만 다름)
  ol <- read.csv("reports/week3_model1/odds_ratios.csv")
  ol <- ol[ol$model == "model1", ]
  stopifnot(max(abs(result$odds_ratios$OR - ol$OR[match(result$odds_ratios$coefficient, ol$coefficient)])) < 1e-4)
  for (name in c("integration_svy_vglm_or.csv", "integration_svy_vglm_wald.csv")) {
    actual <- read.csv(file.path(destination, name), check.names = FALSE)
    expected <- read.csv(file.path("reports/week3_model1", name), check.names = FALSE)
    stopifnot(isTRUE(all.equal(actual, expected, tolerance = 1e-6, check.attributes = FALSE)))
  }
  message("모형 1 svy_vglm 검증 통과: #27 점추정 일치, 재실행 CSV 일치, 옵션 복구")
})
