# 교수님 코드처럼 실행 코드와 실제 집계 출력을 한 문서에 보관한다.
report_additional_validation <- function(out_dir = "reports/additional_validation") {
  source("R/run_additional_validation.R", encoding = "UTF-8")
  result <- NULL
  printed <- capture.output(result <- run_additional_validation(out_dir))
  # 콘솔에도 출력하고 UTF-8 LF 텍스트로 저장한다. 개인별 값·모형 객체는 저장하지 않는다.
  cat(printed, sep = "\n")
  src <- readLines("R/run_additional_validation.R", encoding = "UTF-8", warn = FALSE)
  text <- c("# 조은 추가 분석: 실행 코드와 집계 출력", "",
    "민서의 [후진제거 0단계(#47)](https://github.com/jodkeun-dotcom/SeoulGwaCheonan/pull/47)는 제출됐으며, 민서의 독립 재리뷰에서 이 PR의 시작 모형 진단과 수치가 일치함을 확인했다. 1단계 이후는 팀 확인 후 실행 예정이므로 축소 모형 검증과 제거 과정 교차 리뷰는 미완료다.", "",
    "## 실행 코드", "", "```r", src, "```", "", "## 실제 집계 출력", "", "```text", printed, "```")
  con <- file(file.path(out_dir, "code_and_results.md"), "wb")
  on.exit(close(con))
  writeLines(enc2utf8(text), con, useBytes = TRUE)
  invisible(result)
}
