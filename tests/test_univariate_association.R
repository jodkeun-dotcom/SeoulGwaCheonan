# 세은 후보별 단순 회귀(#32 3단계) 재현 검사: 임시 폴더에 다시 만들어 커밋본과 대조한다.
local({
  source("R/run_univariate_association.R", encoding = "UTF-8")
  old <- options(); on.exit(options(old), add = TRUE)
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
  stopifnot(nrow(t) == 19L, all(t$n == 3914L), all(t$design_df == 161L),
    all(t$denominator_df == 161L - t$slope_parameters),          # 분모 df = 설계 df − 기울기 수
    t$slope_parameters[t$variable == "dm_fh"] == 4L, is.na(t$po_p[t$variable == "dm_fh"]),
    sum(o$variable == "dm_fh") == 4L, all(grepl("^(OR|lower|upper)_보정없음$", grep("보정없음", names(o), value = TRUE))),
    sum(t$slope_parameters) == 37L,                               # #39 시작 모형 기울기 수와 같음
    !any(o$n_level_unweighted %in% 1:4))
  message("후보별 단순 회귀 재현 PASS: 19개, 3,914명, 분모 df 규칙, 가족력 경계별 4계수, 작은 칸 없음")
})
