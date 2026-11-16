# 세은 후보별 단순 회귀(#32 3단계) 재현 검사: 임시 폴더에 다시 만들어 커밋본과 대조하고,
# 한 후보에서 오류가 나도 19개 행이 모두 남고 다음 후보가 처리되는지 모의 주입으로 확인한다.
local({
  source("R/run_univariate_association.R", encoding = "UTF-8")
  before <- options()[c("survey.lonely.psu", "survey.adjust.domain.lonely")]
  dest <- tempfile("univariate_"); on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  r <- run_univariate_association(out_dir = dest)
  stopifnot(identical(options()[names(before)], before))      # 설계 옵션 복구
  rd <- function(p) read.csv(p, fileEncoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
  for (f in c("univariate_or.csv", "univariate_tests.csv")) {
    a <- rd(file.path(dest, f)); b <- rd(file.path("reports/univariate_association", f))
    num <- vapply(a, is.numeric, TRUE)
    stopifnot(identical(names(a), names(b)), identical(a[!num], b[!num]),
              isTRUE(all.equal(a[num], b[num], tolerance = 1e-6, check.attributes = FALSE)))
  }
  t <- r$tests; o <- r$or
  stopifnot(nrow(t) == 19L, all(t$n == 3914L), all(t$design_df == 161L), all(t$status == "정상"),
    all(t$denominator_df == 161L - t$slope_parameters),          # 분모 df = 설계 df − 기울기 수
    t$slope_parameters[t$variable == "dm_fh"] == 4L, is.na(t$po_p[t$variable == "dm_fh"]),
    sum(o$variable == "dm_fh") == 4L, sum(t$slope_parameters) == 37L,   # #39 시작 모형 기울기 수와 같음
    !any(o$n_level_unweighted %in% 1:4))

  # 모의 오류 주입: edu는 적합 단계, sleep은 비례오즈 점검 단계에서 오류를 낸다.
  dest2 <- tempfile("univariate_inject_"); on.exit(unlink(dest2, recursive = TRUE), add = TRUE)
  x <- suppressMessages(run_univariate_association(out_dir = dest2, inject = list(edu = "fit", sleep = "po")))
  ti <- x$tests; oi <- x$or
  row <- function(v) ti[ti$variable == v, ]
  stopifnot(nrow(ti) == 19L, identical(ti$variable, t$variable),
    # edu: 추정 실패로 기록, 검정값·OR은 NA, 실패 단계·사유 남김
    row("edu")$status == "추정 실패", row("edu")$failed_stage == "fit", grepl("주입 오류", row("edu")$failure_detail),
    is.na(row("edu")$p), is.na(row("edu")$F), all(is.na(oi$OR_보정없음[oi$variable == "edu"])),
    # 바로 다음 후보(marri)와 나머지는 원래 결과 그대로
    row("marri")$status == "정상", isTRUE(all.equal(row("marri")$p, t$p[t$variable == "marri"])),
    # sleep: 적합 결과는 유효, 비례오즈 점검만 실패로 구분
    row("sleep")$status == "비례오즈 점검 실패", row("sleep")$failed_stage == "po",
    is.na(row("sleep")$po_p), isTRUE(all.equal(row("sleep")$p, t$p[t$variable == "sleep"])),
    !anyNA(oi$OR_보정없음[oi$variable == "sleep"]),
    sum(ti$status == "정상") == 17L)
  message("후보별 단순 회귀 재현 PASS: 19개, 3,914명, 분모 df 규칙, 가족력 4계수, 작은 칸 없음, ",
          "오류 주입 시에도 19행 유지·다음 후보 처리·실패 단계 구분")
})
