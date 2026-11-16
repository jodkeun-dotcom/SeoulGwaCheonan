# 민서 #32 3단계 후진제거 0단계 재현 검사: 임시 폴더에 다시 만들어 커밋본과 대조한다(원자료 필요).
# 1단계(변수 단위 제거 검정)는 실행하지 않았는지도 확인한다.
local({
  source("R/run_backward_step0.R", encoding = "UTF-8")
  old <- options()[c("survey.lonely.psu", "survey.adjust.domain.lonely")]
  dest <- tempfile("backward_step0_"); on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  r <- run_backward_step0(out_dir = dest)
  stopifnot(identical(options()[names(old)], old), length(r$warnings) == 0L,
    r$diagnostic_rank == 72L, r$diagnostic_df == 90, nrow(r$start_or) == 3L,
    identical(r$po$numerator_df[1:3], c(2L, 33L, 35L)))
  committed <- "reports/backward_elimination/step0"
  # 0단계 산출물만 있어야 한다(제거 단계 기록 없음).
  stopifnot(setequal(list.files(committed), c("README.md", "step0_summary.csv", "po_diagnostic.csv", "start_obesity_or.csv")),
    setequal(list.files(committed), list.files(dest)))
  rd <- function(d, f) utils::read.csv(file.path(d, f), fileEncoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
  # 수치 열(F·p·log OR·OR·CI)은 운영체제·BLAS 차이를 고려해 상대 1e-6, 나머지는 그대로 비교한다.
  for (f in setdiff(list.files(committed, pattern = "[.]csv$"), character())) {
    a <- rd(dest, f); b <- rd(committed, f)
    stopifnot(identical(names(a), names(b)), nrow(a) == nrow(b))
    for (k in names(a)) {
      if (is.numeric(a[[k]]) && is.numeric(b[[k]])) stopifnot(isTRUE(all.equal(a[[k]], b[[k]], tolerance = 1e-6)))
      else stopifnot(identical(as.character(a[[k]]), as.character(b[[k]])))
    }
  }
  s <- rd(committed, "step0_summary.csv")
  stopifnot(s$value[s$item == "0단계 결과"] %in% c("step0_passed_await_team_check", "assumption_review_stop"))
  for (f in list.files(dest)) {
    bytes <- readBin(file.path(dest, f), "raw", file.size(file.path(dest, f)))
    stopifnot(!any(bytes == as.raw(13)))
  }
  message("후진제거 0단계 재현 PASS: ", s$value[s$item == "0단계 결과"],
    ", 진단 rank 72·분모 df 90, 1단계 산출물 없음, LF 줄바꿈")
})
