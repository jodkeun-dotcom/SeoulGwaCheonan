# 세은 후보 변수 점검(#32) 재현 검사: 임시 폴더에 다시 만들어 커밋된 집계표와 비교한다.
local({
  source("R/check_candidate_demographic.R", encoding = "UTF-8")
  old <- options(); on.exit(options(old), add = TRUE)
  dest <- tempfile("candidate_demographic_"); dir.create(dest)
  on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  file.copy("reports/candidate_demographic/candidate_list.csv", dest)
  r <- check_candidate_demographic(out_dir = dest)
  for (f in c("missingness.csv", "category_counts.csv", "continuous_summary.csv", "overlap_checks.csv")) {
    a <- read.csv(file.path(dest, f), fileEncoding = "UTF-8", stringsAsFactors = FALSE)
    b <- read.csv(file.path("reports/candidate_demographic", f), fileEncoding = "UTF-8", stringsAsFactors = FALSE)
    stopifnot(isTRUE(all.equal(a, b, tolerance = 1e-8, check.attributes = FALSE)))
  }
  m <- r$missingness
  # 각 범위에서 응답·비해당·모름·NA가 분모와 정확히 맞고, 후보 모집단 범주 합이 4,488명이어야 한다.
  stopifnot(all(m$n_valid + m$n_not_applicable + m$n_unknown_refused + m$n_NA == m$denominator),
            all(m$denominator[m$scope == "candidate_pool"] == 4488L),
            all(tapply(r$categories$n, r$categories$variable, sum) == 4488L),
            nrow(read.csv("reports/candidate_demographic/candidate_list.csv", fileEncoding = "UTF-8")) == 27L)
  message("세은 후보 변수 점검 재현 PASS: 집계표 4개 일치, 분모·범주 합 확인")
})
