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
  # 비교 허용오차(운영체제·BLAS에 따라 마지막 자리가 달라질 수 있음):
  # - 4자리 유효숫자로 저장한 일반 요약값(고유값·고유값 비·계수/SE 최댓값·확률 범위의 두 값): 상대 1e-3
  #   (저장 자릿수 한계에 맞춘 값이며, 값 크기와 관계없이 상대 기준을 씀)
  # - 기계 오차 수준인 확률 행 합 오차: 상대 비교가 무의미하므로 두 값 모두 절대 1e-12 이하인지 확인
  # - 재시작 최대 계수 차이: 판정 기준(1e-5) 미만인지 확인
  # 정수·문자 결과(인원·자유도·rank·반복 수 등)와 기준·판정 열은 글자까지 같아야 한다.
  close_num <- function(a, b) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-3))
  a <- rd(dest, "start_model_checks.csv"); b <- rd(committed, "start_model_checks.csv")
  stopifnot(identical(a[, c("area", "check", "criterion", "pass")], b[, c("area", "check", "criterion", "pass")]),
    !("FALSE" %in% b$pass))
  rel_rows <- c("공분산 최소 고유값", "기울기 절댓값 최댓값", "기울기 SE 최댓값",
    "공분산 상관행렬 고유값 비(최소/최대, 절편 포함)", "공분산 상관행렬 고유값 비(기울기만)")
  range_row <- "적합 확률 범위 [최소, 최대]"; abs_row <- "확률 행 합 최대 오차"; restart_row <- "재시작 3회 최대 계수 차이"
  stopifnot(all(c(rel_rows, range_row, abs_row, restart_row) %in% a$check))
  for (k in rel_rows) stopifnot(close_num(a$result[a$check == k], b$result[b$check == k]))
  rng <- function(s) as.numeric(strsplit(gsub("[][ ]", "", s), ",")[[1]])
  stopifnot(close_num(rng(a$result[a$check == range_row]), rng(b$result[b$check == range_row])),
    all(as.numeric(c(a$result[a$check == abs_row], b$result[b$check == abs_row])) <= 1e-12),
    all(as.numeric(c(a$result[a$check == restart_row], b$result[b$check == restart_row])) < 1e-5))
  exact <- !a$check %in% c(rel_rows, range_row, abs_row, restart_row)
  stopifnot(identical(a$result[exact], b$result[exact]))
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
