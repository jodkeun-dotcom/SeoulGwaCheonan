# 세은 최종 변수 선정 흐름표(#32 3단계) 재현 검사: 임시 폴더에 다시 만들어 커밋본과 대조하고 흐름의 산술을 확인한다.
local({
  source("R/build_selection_flow.R", encoding = "UTF-8")
  dest <- tempfile("selection_flow_"); on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  r <- build_selection_flow(out_dir = dest)
  rd <- function(p) read.csv(p, fileEncoding = "UTF-8", stringsAsFactors = FALSE, colClasses = "character")
  for (f in c("variable_selection_flow.csv", "flow_summary.csv", "stage2_exclusion_reasons.csv", "variable_definition_changes.csv"))
    stopifnot(identical(rd(file.path(dest, f)), rd(file.path("reports/selection_flow", f))))
  f <- r$flow
  stopifnot(nrow(f) == 77L,                                         # 후보 76행 + 비만 유형
    sum(f$stage2_decision == "제외") == 58L, sum(r$reasons$n_rows) == 58L,
    sum(f$stage2_decision == "최종 후보") == 19L,
    sum(f$stage3_backward == "필수 유지") == 3L, sum(grepl("단계 제거$", f$stage3_backward)) == 12L,
    sum(f$stage3_backward == "유지(p ≤ 0.05)") == 4L, sum(f$in_reduced7) == 7L,
    all(as.numeric(f$removed_p[grepl("단계 제거$", f$stage3_backward)]) > 0.05),
    all(as.numeric(f$final_model_p[f$stage3_backward == "유지(p ≤ 0.05)"]) <= 0.05),
    sum(r$defs$main_model3) == 9L, sum(r$defs$start19) == 19L, sum(r$defs$reduced7) == 7L,
    # 주 분석 포함 여부는 추가 후보 채택과 따로: 흐름표와 정의 변경표가 같은 9개, 월간음주는 '제외'이면서 주 분석 포함
    sum(f$in_main_model3 == "TRUE") == 9L,
    setequal(f$candidate[f$in_main_model3 == "TRUE"], r$defs$variable[r$defs$main_model3]),
    f$in_main_model3[f$candidate == "dr_month"] == "TRUE", f$stage2_decision[f$candidate == "dr_month"] == "제외")
  message("최종 변수 선정 흐름표 재현 PASS: 76행 → 19개 → 12개 제거 → 7개, 제외 사유 58행, 정의 변경 20개 변수")
})
