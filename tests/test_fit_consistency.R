# 세은 적합 단계 일치 확인(#32 공동 완료 기준) 재현 검사.
# 1) 커밋된 표와 다시 만든 표가 같고 모두 통과하는지,
# 2) 입력 값을 바꾸면 해당 검사가 실제로 실패하는지(음성 대조)를 확인한다.
local({
  source("R/check_fit_consistency.R", encoding = "UTF-8")
  dest <- tempfile("fit_consistency_"); on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  r <- check_fit_consistency(out_dir = dest)
  rd <- function(p) read.csv(p, fileEncoding = "UTF-8", stringsAsFactors = FALSE, colClasses = "character")
  for (f in c("consistency_checks.csv", "pending_stages.csv"))
    stopifnot(identical(rd(file.path(dest, f)), rd(file.path("reports/fit_consistency", f))))
  stopifnot(nrow(r$checks) == 30L, all(r$checks$pass), all(r$pending$status == "대조 완료(5절)"))

  # 복사본의 CSV 하나를 고쳐 실행하고, 지정한 검사만 실패하는지 본다.
  fit_item <- "적합 점검: #44 필수 점검 · #45 단순 회귀 19개 · #46 두 모형"
  mutate <- function(path, edit, expect_fail) {
    fake <- tempfile("fit_consistency_fake_"); on.exit(unlink(fake, recursive = TRUE), add = TRUE)
    dir.create(fake); file.copy("reports", fake, recursive = TRUE)
    p <- file.path(fake, path)
    x <- read.csv(p, fileEncoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE)
    write.csv(edit(x), p, row.names = FALSE, fileEncoding = "UTF-8")
    ch <- suppressMessages(check_fit_consistency(out_dir = file.path(fake, "out"), root = fake))$checks
    failed <- ch$item[!ch$pass]
    stopifnot(setequal(failed, expect_fail))
  }
  # (가) #45 표본 하나를 3,913으로: 공통표본 검사 2개만 실패
  mutate("reports/univariate_association/univariate_tests.csv", function(x) { x$n[5] <- 3913L; x },
         c("모든 적합의 분석 인원", "단순 회귀 19개 모두 같은 표본"))
  # (나) 조은 리뷰 사례: #44 필수 점검 '반복 수(최대 100)'를 FALSE로 → 적합 점검 실패
  mutate("reports/start_model_check/start_model_checks.csv",
         function(x) { x$pass[x$check == "반복 수(최대 100)"] <- FALSE; x }, fit_item)
  # (다) #44 필수 점검이 NA여도 실패(참고 행이 아닌 경우)
  mutate("reports/start_model_check/start_model_checks.csv",
         function(x) { x$pass[x$check == "적합 경고 수"] <- NA; x }, fit_item)
  # (라) #44 참고 행의 NA는 허용: 아무 검사도 실패하지 않음
  mutate("reports/start_model_check/start_model_checks.csv",
         function(x) { x$pass[x$check == "기울기 절댓값 최댓값"] <- NA; x }, character())
  # (마) #45 단순 회귀 한 후보의 점검 판정이 NA → 실패
  mutate("reports/univariate_association/univariate_tests.csv",
         function(x) { x$all_checks_pass[3] <- NA; x }, fit_item)
  # (바) #46 기존 모형 3의 수치 점검이 FALSE → 실패
  mutate("reports/additional_validation/model_comparison.csv",
         function(x) { x$numerical_checks_pass[x$model == "original_model3"] <- FALSE; x }, fit_item)
  # (사) #49 한 단계의 인원을 3,913으로 → 후진제거 단계 인원 검사만 실패
  mutate("reports/backward_elimination/elimination/step_models.csv",
         function(x) { x$n[7] <- 3913L; x }, "모든 단계 분석 인원")
  # (아) #49 한 단계의 분모 df를 1 줄이면 → 분모 df 규칙 검사만 실패
  mutate("reports/backward_elimination/elimination/step_models.csv",
         function(x) { x$df2[4] <- x$df2[4] - 1L; x }, "단계별 분모 df = 161 − 그 단계 기울기 수")
  message("적합 단계 일치 확인 재현 PASS: 30개 검사 통과, 음성 대조 8가지(표본·#44 FALSE/NA·참고 행 NA 허용·#45 NA·#46 FALSE·#49 단계 n·df2)")
})
