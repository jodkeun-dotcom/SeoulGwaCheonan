# 실제 공식 ZIP 필요. 재실행이 검토 스냅숏을 바꾸지 않고 기존 옵션을 복구하는지 검증한다.
source("R/check_week2_basic.R", encoding = "UTF-8")
run_week2_checks <- function() {
  snapshots <- list.files("reports", recursive = TRUE, full.names = TRUE)
  snapshots <- snapshots[!grepl("/local/", snapshots)]
  before <- tools::md5sum(snapshots)
  prior <- options(survey.lonely.psu = "adjust", survey.adjust.domain.lonely = TRUE)
  on.exit(options(prior), add = TRUE)
  r <- run_week2_basic()
  stopifnot(identical(getOption("survey.lonely.psu"), "adjust"),
    identical(getOption("survey.adjust.domain.lonely"), TRUE),
    identical(before, tools::md5sum(snapshots)))
  # 최종 표본·Y 집단 인원 및 자료형·행 유지 검증.
  ad <- r$analysis_design$variables
  stopifnot(nrow(ad) == 3968L, identical(as.integer(table(ad$dm_stage)), c(1699L, 1494L, 775L)),
    nrow(r$design_all$variables) == 6997L, is.ordered(ad$dm_stage),
    all(vapply(ad[c("sex", "ho_incm", "edu")], is.factor, logical(1))),
    any(ad$age == 80), max(ad$age) == 80)
  # 단순비율 대신 가중평균이 들어갔는지 독립 대조한다.
  z <- r$categorical[r$categorical$scope == "전체" & r$categorical$variable == "sex" &
    r$categorical$category == "여자", ]
  manual <- 100 * sum(weights(r$analysis_design) * (ad$sex == "여자")) / sum(weights(r$analysis_design))
  stopifnot(abs(z$weighted_pct - manual) < 1e-8,
    abs(z$weighted_pct - z$pct_unweighted) > 1)
  # 출력 중 오류가 나도 함수의 on.exit가 옵션을 복구해야 한다.
  invalid_output <- tempfile("week2_not_a_directory_")
  file.create(invalid_output)
  on.exit(unlink(invalid_output), add = TRUE)
  failed <- tryCatch({suppressWarnings(run_week2_basic(invalid_output)); FALSE}, error = function(e) TRUE)
  stopifnot(failed, identical(getOption("survey.lonely.psu"), "adjust"),
    identical(getOption("survey.adjust.domain.lonely"), TRUE),
    identical(before, tools::md5sum(snapshots)))
  cat("통과: 실제 표본·가중계산·스냅숏 보존·정상/오류 시 옵션 복구\n")
}
run_week2_checks()
