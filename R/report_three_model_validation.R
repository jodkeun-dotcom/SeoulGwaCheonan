report_three_model_validation <- function(out_dir = "reports/three_model_validation",
    input_dir = "reports/three_model_validation/source_pr49") {
  source("R/run_three_model_validation.R", encoding = "UTF-8")
  result <- NULL
  printed <- capture.output(result <- run_three_model_validation(out_dir, input_dir))
  cat(printed, sep = "\n")
  src <- c("R/run_three_model_validation.R", "R/plot_three_models.R")
  text <- c("# 세 모형 독립 검증: 실행 코드와 실제 집계 출력", "",
    "실행: report_three_model_validation(). 원자료·개인별 예측값·모형 객체는 저장하지 않는다.",
    "보조 함수는 저장소 R/run_additional_validation.R 및 R/run_week3_model3_ppo.R를 source한다.", "")
  for (path in src) text <- c(text, paste0("## ", path), "", "```r",
    readLines(path, encoding = "UTF-8", warn = FALSE), "```", "")
  text <- c(text, "## 실제 집계 출력", "", "```text", printed, "```", "",
    "단계별 대조 및 추론 수치는 CSV에 반올림 전 값으로 함께 보존한다. 최종 모형 채택은 팀 공동 결정 전이다.")
  con <- file(file.path(out_dir, "code_and_results.md"), "wb"); on.exit(close(con))
  writeLines(enc2utf8(text), con, useBytes = TRUE)
  invisible(result)
}
