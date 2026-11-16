# 세은 단계별 제외표(#32) 재현 검사: 임시 폴더에 다시 만들어 커밋본과 대조하고 기존 흐름과 맞는지 본다.
local({
  source("R/build_exclusion_flow.R", encoding = "UTF-8")
  dest <- tempfile("exclusion_flow_"); on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  r <- build_exclusion_flow(out_dir = dest)
  rd <- function(p) read.csv(p, fileEncoding = "UTF-8", stringsAsFactors = FALSE, colClasses = "character")
  for (f in c("exclusion_flow.csv", "sample_relation.csv"))
    stopifnot(identical(rd(file.path(dest, f)), rd(file.path("reports/exclusion_flow", f))))
  f <- r$flow; d <- r$detail
  stopifnot(f$n_remaining[1] == 6997, f$n_remaining[f$step == 3] == 4488, tail(f$n_remaining, 1) == 3914,
    all(f$n_remaining[-1] == head(f$n_remaining, -1) - f$n_excluded[-1]),
    # 기존 #16 선정 흐름과 같은 35세 이상·후보 모집단 인원
    identical(as.numeric(read.csv("reports/age35_sample/selection_flow.csv")$n_remaining[c(2, 4)]), c(5015, 4488)),
    # 묶음 단계 = 변수별 순차표의 묶음 합, 순차표 마지막 = 3,914
    all(tapply(d$n_new_excluded, d$block, sum)[unique(d$block)] == f$n_excluded[f$step >= 4]),
    tail(d$n_remaining, 1) == 3914, nrow(d) == 18L,
    # 공개표에 1–4명 칸 없음
    !any(c(f$n_excluded, f$n_remaining, r$relation$n) %in% 1:4),
    r$relation$n[r$relation$item == "기존 표본 중 새 표본에서 빠짐"] == 54)
  message("단계별 제외표 재현 PASS: 6,997 → 4,488 → 3,914, 묶음 합 일치, 공개표 작은 칸 없음")
})
