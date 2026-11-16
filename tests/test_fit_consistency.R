# 세은 적합 단계 일치 확인(#32 공동 완료 기준) 재현 검사.
# 1) 커밋된 표와 다시 만든 표가 같고 모두 통과하는지, 2) 값을 하나 바꾸면 실제로 실패하는지(음성 대조).
local({
  source("R/check_fit_consistency.R", encoding = "UTF-8")
  dest <- tempfile("fit_consistency_"); on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  r <- check_fit_consistency(out_dir = dest)
  rd <- function(p) read.csv(p, fileEncoding = "UTF-8", stringsAsFactors = FALSE, colClasses = "character")
  for (f in c("consistency_checks.csv", "pending_stages.csv"))
    stopifnot(identical(rd(file.path(dest, f)), rd(file.path("reports/fit_consistency", f))))
  stopifnot(nrow(r$checks) == 21L, all(r$checks$pass))

  # 음성 대조: 복사본에서 #45 단순 회귀 표본 하나를 3,913으로 바꾸면 공통표본 검사가 실패해야 한다.
  fake <- tempfile("fit_consistency_fake_"); on.exit(unlink(fake, recursive = TRUE), add = TRUE)
  dir.create(file.path(fake, "reports"), recursive = TRUE)
  file.copy("reports", fake, recursive = TRUE)
  p <- file.path(fake, "reports/univariate_association/univariate_tests.csv")
  u <- read.csv(p, fileEncoding = "UTF-8", check.names = FALSE); u$n[5] <- 3913L
  write.csv(u, p, row.names = FALSE, fileEncoding = "UTF-8")
  bad <- suppressMessages(check_fit_consistency(out_dir = file.path(fake, "out"), root = fake))$checks
  stopifnot(!bad$pass[bad$item == "모든 적합의 분석 인원"], !bad$pass[bad$item == "단순 회귀 19개 모두 같은 표본"])
  message("적합 단계 일치 확인 재현 PASS: 21개 검사 통과, 값 변경 시 실패(음성 대조) 확인")
})
