# 세은 후보 변수 점검(#32) 재현 검사: 임시 폴더에 다시 만들어 커밋된 집계표와 비교하고, 작은 칸 공개 기준을 확인한다.
local({
  source("R/check_candidate_demographic.R", encoding = "UTF-8")
  dest <- tempfile("candidate_demographic_"); dir.create(dest)
  on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  r <- check_candidate_demographic(out_dir = dest)
  files <- c("missingness.csv", "category_counts.csv", "continuous_summary.csv", "overlap_checks.csv")
  rd <- function(p) read.csv(p, fileEncoding = "UTF-8", stringsAsFactors = FALSE, colClasses = "character")
  for (f in files) stopifnot(identical(rd(file.path(dest, f)), rd(file.path("reports/candidate_demographic", f))))

  # 공개 표에 1~4명인 숫자가 남지 않아야 한다(0명은 허용).
  num <- function(x) suppressWarnings(as.numeric(x))
  m <- r$missingness; k <- r$categories
  for (col in c("n_valid", "n_not_applicable", "n_missing")) stopifnot(!any(num(m[[col]]) %in% 1:4))
  stopifnot(!any(num(k$n) %in% 1:4), all(is.na(k$weighted_pct[k$n %in% c("<5", "보조 가림")])))
  # 한 변수에서 한 칸만 가려 합계로 역산되는 경우가 없어야 한다.
  hidden <- tapply(k$n %in% c("<5", "보조 가림"), k$variable, sum)
  stopifnot(!any(hidden == 1L))
  # 가리지 않은 결측표는 응답 + 비해당 + 결측 = 분모, 범주표는 가리지 않은 변수의 합 = 4,488명.
  full <- !(m$n_valid == "가림" | m$n_not_applicable == "<5" | m$n_missing == "<5")
  stopifnot(all(num(m$n_valid[full]) + num(m$n_not_applicable[full]) + num(m$n_missing[full]) == m$denominator[full]),
            all(m$denominator[m$scope == "candidate_pool"] == 4488L))
  open <- names(hidden)[hidden == 0L]
  stopifnot(all(tapply(num(k$n[k$variable %in% open]), k$variable[k$variable %in% open], sum) == 4488L))
  # 근로시간·교대근무: 현재 미취업이면서 최근 1년 근로시간을 응답한 사람이 있음(비해당 ≠ 현재 미취업).
  stopifnot(grepl("241명", r$overlap$result[r$overlap$pair == "EC1_1 vs EC_wht_23"]),
            nrow(read.csv("reports/candidate_demographic/candidate_list.csv", fileEncoding = "UTF-8")) == 27L)
  message("세은 후보 변수 점검 재현 PASS: 집계표 4개 일치, 5명 미만 칸·보조 가림, 분모·범주 합 확인")
})
