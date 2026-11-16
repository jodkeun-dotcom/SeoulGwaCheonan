# 교수님 코드처럼 실행 코드와 실제 집계 출력을 한 문서에 보관한다.
report_additional_validation <- function(out_dir = "reports/additional_validation") {
  source("R/run_additional_validation.R", encoding = "UTF-8")
  result <- NULL
  printed <- capture.output(result <- run_additional_validation(out_dir))
  # 콘솔에도 출력하고 UTF-8 LF 텍스트로 저장한다. 개인별 값·모형 객체는 저장하지 않는다.
  cat(printed, sep = "\n")
  src <- readLines("R/run_additional_validation.R", encoding = "UTF-8", warn = FALSE)
  text <- c("# 조은 추가 분석: 실행 코드와 집계 출력", "",
    "축소 모형과 민서의 제거 기록은 아직 없어 비교·교차 리뷰를 완료하지 않았다.", "",
    "## 실행 코드", "", "```r", src, "```", "", "## 실제 집계 출력", "", "```text", printed, "```")
  con <- file(file.path(out_dir, "code_and_results.md"), "wb")
  on.exit(close(con))
  writeLines(enc2utf8(text), con, useBytes = TRUE)
  invisible(result)
}
