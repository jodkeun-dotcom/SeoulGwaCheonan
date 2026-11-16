# 민서 #32 2단계 시작 모형 점검 재현 검사: 임시 폴더에 다시 만들어 커밋본과 대조한다(원자료 필요).
local({
  source("R/check_start_model.R", encoding = "UTF-8")
  old <- options()[c("survey.lonely.psu", "survey.adjust.domain.lonely")]
  dest <- tempfile("start_model_check_"); on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  r <- check_start_model(out_dir = dest)
  stopifnot(identical(options()[names(old)], old), r$all_pass, length(r$warnings) == 0L,
    r$design_df == 161, r$df2 == 124, nrow(r$variables) == 19L, sum(r$variables$q) == 37L)
  committed <- "reports/start_model_check"
  stopifnot(setequal(list.files(committed), list.files(dest)))
  rd <- function(d, f) utils::read.csv(file.path(d, f), fileEncoding = "UTF-8", stringsAsFactors = FALSE,
    colClasses = "character")
  # 부동소수 요약값(4자리 유효숫자)은 상대 1e-3, 재시작 계수 차이는 기준(1e-5) 미만만 확인한다.
  # 운영체제·BLAS에 따라 마지막 자리가 달라질 수 있기 때문이다. 나머지 열은 글자까지 같아야 한다.
  close_num <- function(a, b) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-3))
  a <- rd(dest, "start_model_checks.csv"); b <- rd(committed, "start_model_checks.csv")
  stopifnot(identical(a[, c("area", "check", "criterion", "pass")], b[, c("area", "check", "criterion", "pass")]))
  float_rows <- grepl("고유값|최댓값|범위|오차|계수 차이", a$check)
  stopifnot(identical(a$result[!float_rows], b$result[!float_rows]), !("FALSE" %in% b$pass))
  a <- rd(dest, "variable_rank_check.csv"); b <- rd(committed, "variable_rank_check.csv")
  stopifnot(identical(a[, c("variable", "q", "rank", "n_large_se", "pass")], b[, c("variable", "q", "rank", "n_large_se", "pass")]),
    close_num(a$cor_eigen_ratio, b$cor_eigen_ratio), close_num(a$max_se, b$max_se))
  a <- rd(dest, "restart_stability.csv"); b <- rd(committed, "restart_stability.csv")
  stopifnot(identical(a[, c("start", "warnings", "passes_fit_checks", "pass")], b[, c("start", "warnings", "passes_fit_checks", "pass")]),
    all(as.numeric(a$max_coef_difference) < 1e-5))
  for (f in list.files(dest)) {
    bytes <- readBin(file.path(dest, f), "raw", file.size(file.path(dest, f)))
    stopifnot(!any(bytes == as.raw(13)))
  }
  message("시작 모형 점검 재현 PASS: 모든 점검 통과, 3,914명·기울기 37개·설계 df 161·분모 df 124, LF 줄바꿈")
})
