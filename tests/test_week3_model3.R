# 공식 원시자료 필요. 개인별 자료는 메모리에서만 사용한다.
local({
  source("R/run_week3_model3.R", encoding = "UTF-8")
  previous <- options()[c("survey.lonely.psu", "survey.adjust.domain.lonely")]
  destination <- tempfile("week3_validation_")
  on.exit(unlink(destination, recursive = TRUE), add = TRUE)
  result <- run_week3_model3(out_dir = destination)
  stopifnot(identical(options()[names(previous)], previous),
    all(result$diagnostics$n == 3968L), all(result$diagnostics$min_cov_eigenvalue > 0),
    all(is.finite(result$probabilities$SE)), all(result$probabilities$SE > 0),
    all(result$probabilities$lower < result$probabilities$probability),
    all(result$probabilities$upper > result$probabilities$probability),
    file.size(file.path(destination, "predicted_probabilities.png")) > 1000)
  sums <- aggregate(probability ~ model + obesity_type, result$probabilities, sum)
  stopifnot(all(abs(sums$probability - 1) < 1e-10))
  # 고정 결과를 덮어쓰지 않고 재계산 CSV와 대조한다.
  snapshot <- "reports/week3_model3"
  files <- c("odds_ratios.csv", "model_comparison.csv", "hypothesis_tests.csv",
    "secondary_pairwise.csv", "proportional_odds_diagnostic.csv", "standardized_probabilities.csv",
    "diagnostics.csv", "age_band_counts_before.csv", "age_band_counts_after.csv", "references.csv",
    "primary_ordinal_odds_ratios.csv")
  for (name in files) {
    actual <- read.csv(file.path(destination, name), check.names = FALSE)
    expected <- read.csv(file.path(snapshot, name), check.names = FALSE)
    stopifnot(isTRUE(all.equal(actual, expected, tolerance = 1e-6, check.attributes = FALSE)))
  }
  message("3주차 검증 통과: 표본·가중치 동일, 확률 합 1, 양의 분산, 재실행 CSV 일치, 실행 옵션 복구")
})
