# 세은 #32 2단계: 분석 실행 기록에 쓸 단계별 제외 순서·제외 인원표.
# 원자료 6,997명 → 35세 이상 → Y 유효 → 비만 유형 유효(4,488) → 최종 후보 19개 완전사례(3,914)를
# 미리 정한 순서로 한 단계씩 적용해, 각 단계에서 "새로" 빠지는 인원과 남는 인원을 센다.
# 후보 코딩은 #39 finalize_candidates()의 값을 그대로 쓴다(코딩을 다시 만들지 않음).
# 공개표는 변수 묶음 단위(1–4명 칸 없음). 변수별 순차표는 작은 칸이 있어 local/에만 둔다.
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))

# 제외 순서(실행 전에 고정). 변수 순서는 #39 final_candidate_list.csv 순서와 같다.
exclusion_blocks <- list(
  "기본 특성(필수 유지)" = c("age", "sex"),
  "사회경제" = c("ho_incm", "edu", "marri", "alone", "occp", "town", "allownc"),
  "당뇨병 가족력" = "dm_fh",
  "생활습관·정신건강" = c("smk3", "dr_high", "pa_aerobic", "pa_muscle", "sit_hours", "sleep", "mh_stress", "phq10"))

build_exclusion_flow <- function(out_dir = "reports/exclusion_flow") {
  source("R/finalize_candidates.R", encoding = "UTF-8")
  tmp <- tempfile("candidate_final_"); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  z <- finalize_candidates(out_dir = tmp)
  raw <- read_knhanes_2024(); a <- make_analysis_data(raw)
  v <- z$values
  stopifnot(identical(unlist(exclusion_blocks, use.names = FALSE), names(v)[-1]),
            identical(a$step_obesity, z$pool), nrow(a) == 6997L)

  # 1) 선정 단계(기존 #16 흐름과 같은 정의) + 2) 후보 묶음 단계
  steps <- list(list(label = "2024 전체 자료", keep = rep(TRUE, nrow(a)), vars = ""),
    list(label = "만 35세 미만 또는 연령 결측 제외", keep = a$step_age, vars = "age"),
    list(label = "Y(당뇨병 단계) 결측 제외", keep = a$step_y, vars = "HE_DM_HbA1c"),
    list(label = "비만 유형 결측 제외 → 후보 모집단", keep = a$step_obesity, vars = "HE_BMI, HE_wc"))
  keep <- a$step_obesity; detail <- list()
  for (b in names(exclusion_blocks)) {
    for (k in exclusion_blocks[[b]]) {
      before <- sum(keep); keep <- keep & !is.na(v[[k]])
      detail[[length(detail) + 1L]] <- data.frame(block = b, variable = k, n_before = before,
        n_new_excluded = before - sum(keep), n_remaining = sum(keep),
        n_missing_in_pool = sum(z$pool & is.na(v[[k]])))
    }
    steps[[length(steps) + 1L]] <- list(label = paste0(b, " 후보 결측 제외"), keep = keep,
                                        vars = paste(exclusion_blocks[[b]], collapse = ", "))
  }
  stopifnot(identical(keep, z$complete), sum(keep) == z$n, z$n == 3914L)

  n <- vapply(steps, function(s) sum(s$keep), numeric(1))
  stopifnot(all(diff(n) <= 0))
  flow <- data.frame(step = seq_along(steps) - 1L, stage = c("선정", "선정", "선정", "선정",
      rep("최종 후보 완전사례", length(exclusion_blocks))),
    reason = vapply(steps, `[[`, "", "label"), variables = vapply(steps, `[[`, "", "vars"),
    n_excluded = c(NA, head(n, -1) - n[-1]), n_remaining = n,
    # 보고서에 그대로 옮기도록 원값에서 한 번 반올림한 소수 둘째 자리 문자열로 저장한다.
    pct_excluded_of_previous = c(NA, sprintf("%.2f", 100 * (head(n, -1) - n[-1]) / head(n, -1))))
  # 기존 공통표본 3,968명과의 관계(비교용 기존 모형 3 재적합에 필요)
  old <- a$analysis_complete
  relation <- data.frame(item = c("기존 공통표본(9X, 월간음주)", "새 공통표본(19X)", "새 표본 중 기존 표본에 속함",
      "기존 표본 중 새 표본에서 빠짐", "새 표본 중 기존 표본 밖"),
    n = c(sum(old), sum(keep), sum(keep & old), sum(old & !keep), sum(keep & !old)))

  # 공개 기준: 1–4명 칸이 있으면 멈춘다(변수별 순차표는 local/에만).
  pub <- c(flow$n_excluded, flow$n_remaining, relation$n)
  if (any(pub %in% 1:4)) stop("공개 제외표에 1–4명 칸이 있습니다. 묶음을 다시 정해 주세요.")
  detail <- do.call(rbind, detail)

  dir.create(file.path(out_dir, "local"), recursive = TRUE, showWarnings = FALSE)
  save <- function(d, f) { con <- file(file.path(out_dir, f), open = "wb"); on.exit(close(con))
    utils::write.csv(d, con, row.names = FALSE, fileEncoding = "UTF-8") }
  save(flow, "exclusion_flow.csv"); save(relation, "sample_relation.csv")
  save(detail, "local/exclusion_by_variable.csv")
  message("단계별 제외표: 6,997 → ", format(sum(keep), big.mark = ","), "명. 공개 ", nrow(flow),
          "단계, 변수별 순차표는 ", file.path(out_dir, "local"), "에만 저장")
  invisible(list(flow = flow, relation = relation, detail = detail))
}
