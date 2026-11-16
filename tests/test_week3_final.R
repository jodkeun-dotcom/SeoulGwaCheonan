# 통합 산출물의 수치·포함 범위·기존 결과 보존 검사
local({
  source("R/report_week3_final.R", encoding="UTF-8")
  original <- list.files("reports", pattern="[.]csv$", full.names=TRUE, recursive=TRUE)
  original <- original[!grepl("/local/",original,fixed=TRUE)]
  before <- tools::md5sum(original)
  dest <- tempfile("final_report_test_"); on.exit(unlink(dest,recursive=TRUE),add=TRUE)
  result <- report_week3_final(dest)
  stopifnot(identical(before,tools::md5sum(original)), nrow(result$odds_ratios)==37L,
    result$comparison$n==3968L, result$comparison$slopes==c(5L,13L,19L),
    result$added$numerator_df==c(8L,6L))
  for(nm in c("model_comparison","added_block_wald","all_odds_ratios","obesity_odds_ratios","model3_probabilities")) {
    a <- read.csv(file.path(dest,paste0(nm,".csv")))
    b <- read.csv(file.path("reports/week3_final",paste0(nm,".csv")))
    stopifnot(isTRUE(all.equal(a,b,tolerance=1e-6)))
  }
  for(nm in c("01_model_comparison.png","02_obesity_OR_models123.png","03_model3_probabilities.png")) {
    con <- file(file.path(dest,nm),"rb"); sig <- readBin(con,"raw",8); close(con)
    stopifnot(identical(as.integer(sig),c(137L,80L,78L,71L,13L,10L,26L,10L)),file.info(file.path(dest,nm))$size>1000)
  }
  message("최종 통합 검증 PASS: 수치 재현·변수 수·공통 인원·기존 결과 보존·PNG 생성")
})
