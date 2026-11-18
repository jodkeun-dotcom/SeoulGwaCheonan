# 세은 #32 3단계: 최종 변수 선정 흐름표·변수 정의 변경 기록.
# 머지된 집계 CSV만 읽는다(원자료·재적합 없음). 새 판단을 추가하지 않고, 각 단계에서 이미 정한 결정과 사유를 한 표로 잇는다.
#   1단계 후보 76행(#35·#36·#37 통합, #37) → 2단계 최종 후보 19개(#39) → 3단계 후진제거 12개 제거·7개(#49)
#   주 분석은 기존 모형 3(9개, 원래 3,968명, #30·#31), #52 합의.

build_selection_flow <- function(out_dir = "reports/selection_flow", root = ".") {
  rd <- function(p) utils::read.csv(file.path(root, p), fileEncoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
  dec <- rd("reports/candidate_final/all_candidate_decisions.csv")          # 76행 결정·사유(#39)
  spec <- rd("reports/candidate_final/final_candidate_list.csv")            # 최종 19개·코딩·근거(#39)
  att <- rd("reports/backward_elimination/elimination/step_attempts.csv")   # 제거 단계(#49)
  fin <- rd("reports/backward_elimination/elimination/final_variable_tests.csv")
  sm <- rd("reports/backward_elimination/elimination/summary.csv")
  stopifnot(nrow(dec) == 76L, nrow(spec) == 19L, nrow(fin) == 7L,
            sm$value[sm$item == "종료 종류(stop_type)"] == "normal_end")

  # 최종 변수 ↔ 1단계 후보 이름(#39 source 열: "세은 #35 marri_2" → marri_2)
  spec$candidate <- ifelse(spec$variable == "obesity_type", NA, sub("\\(.*$", "", sub("^.*#[0-9]+\\s+", "", spec$source)))
  map <- setNames(spec$variable, spec$candidate)[!is.na(spec$candidate)]
  stopifnot(all(names(map) %in% dec$candidate))

  removed <- att[att$action == "제거 채택", c("step", "variable", "p")]
  stopifnot(nrow(removed) == 12L, !any(att$action == "교란 보호"))
  required <- c("obesity_type", "age", "sex")
  main3 <- c("obesity_type", "age", "sex", "dm_fh", "pa_aerobic", "smk3", "dr_month", "ho_incm", "edu")

  group_reason <- function(r) ifelse(grepl("^최종 변수", r), "최종 후보",
    ifelse(grepl("구성상 중복", r), "구성상 중복(대표 지표 하나만)",
    ifelse(grepl("대상 제한", r), "대상 제한(해당자만 응답)",
    ifelse(grepl("결과일 수 있음", r), "비만·당뇨의 결과일 수 있음",
    ifelse(grepl("^보류", r), "근거 미확인·보류", "기타")))))

  be_outcome <- function(v) {
    if (is.na(v)) return(c("", "", ""))
    if (v %in% required) return(c("필수 유지", "", sprintf("%.3g", fin$p[fin$variable == v])))
    if (v %in% removed$variable) { r <- removed[removed$variable == v, ]
      return(c(paste0(r$step, "단계 제거"), sprintf("%.3f", r$p), "")) }
    if (v %in% fin$variable) return(c("유지(p ≤ 0.05)", "", sprintf("%.3g", fin$p[fin$variable == v])))
    stop("후진제거 결과에 없는 최종 후보: ", v)
  }

  # 1) 후보별 흐름표(76행 + 핵심 노출 비만 유형 1행)
  rows <- lapply(seq_len(nrow(dec)), function(i) {
    d <- dec[i, ]; fv <- if (d$final == "최종 후보") unname(map[d$candidate]) else NA
    be <- be_outcome(fv)
    data.frame(owner = d$owner, candidate = d$candidate, meaning = d$meaning,
      stage1_note = d$phase1_note, stage2_decision = d$final, stage2_reason_group = group_reason(d$reason),
      stage2_reason = d$reason, final_variable = if (is.na(fv)) "" else fv,
      stage3_backward = be[1], removed_p = be[2], final_model_p = be[3],
      in_reduced7 = !is.na(fv) && fv %in% fin$variable,
      # 주 분석 포함 여부는 추가 후보 채택과 따로 본다(예: 월간음주는 추가 후보에서 제외됐지만 주 분석에 포함).
      in_main_model3 = d$candidate %in% main3, row.names = NULL)
  })
  ob <- data.frame(owner = "공통", candidate = "obesity_type", meaning = "비만 유형(핵심 노출)",
    stage1_note = "연구 질문의 핵심 X", stage2_decision = "최종 후보", stage2_reason_group = "핵심 노출(고정)",
    stage2_reason = "연구 질문", final_variable = "obesity_type", stage3_backward = "필수 유지", removed_p = "",
    final_model_p = sprintf("%.3g", fin$p[fin$variable == "obesity_type"]), in_reduced7 = TRUE, in_main_model3 = TRUE)
  flow <- rbind(ob, do.call(rbind, rows))
  stopifnot(sum(flow$in_main_model3) == 9L, setequal(flow$candidate[flow$in_main_model3], main3),
            sum(flow$stage2_decision == "최종 후보") == 19L, sum(flow$in_reduced7) == 7L,
            length(unique(flow$final_variable[flow$final_variable != ""])) == 19L)

  # 2) 단계별 인원(후보 수) 요약
  ids <- length(unique(dec$candidate))
  n_rem <- 16L
  summary <- data.frame(stage = c("1단계 후보 검토", "1단계 후보 검토", "2단계 최종 후보", "3단계 후진제거 시작",
                                  "3단계 후진제거", "3단계 결과 모형"),
    item = c("세 사람 후보표 행", "서로 다른 후보 ID(tins·npins 중복 합침)", "최종 후보(비만 유형 포함)",
             "필수 유지 / 제거 검토 대상", "제거(한 단계에 하나씩)", "남은 변수(교란 보호 0개, normal_end)"),
    n = c(nrow(dec), ids, 19L, paste0(length(required), " / ", n_rem), nrow(removed), nrow(fin)),
    source = c("#37", "#37", "#39", "#40·#41", "#49", "#49"))
  stopifnot(19L - length(required) == n_rem, n_rem - nrow(removed) + length(required) == nrow(fin))

  # 2단계 제외 사유 요약(행 기준)
  ex <- flow[flow$stage2_decision == "제외", ]
  reasons <- as.data.frame(table(stage2_reason_group = ex$stage2_reason_group), stringsAsFactors = FALSE)
  names(reasons)[2] <- "n_rows"
  reasons <- reasons[order(-reasons$n_rows), ]

  # 3) 변수 정의 변경 기록: 주 분석 모형 3(9개) 대비 시작 19개·결과 7개
  allv <- unique(c(main3, spec$variable))
  coding <- setNames(spec$coding, spec$variable)
  change <- function(v) {
    if (v == "dr_month") return("주 분석 정의(월간음주). 후보 확장에서는 같은 영역의 대표 지표로 고위험음주(dr_high)로 대체(구성상 중복이라 하나만, #39)")
    if (v == "dr_high") return("새 정의: 월간음주 대신 양·빈도를 함께 반영한 지침서 공식 고위험음주(#39). 후진제거 3단계에서 제거")
    if (v %in% main3) return("주 분석과 같은 정의·기준 범주")
    paste0("새 후보(#39). 1단계 원변수 ", names(map)[map == v])
  }
  defs <- data.frame(variable = allv, main_model3 = allv %in% main3, start19 = allv %in% spec$variable,
    reduced7 = allv %in% fin$variable,
    coding = ifelse(allv %in% names(coding), coding[allv], "월간음주 아님 기준 / 월간음주(기존 정의)"),
    change = vapply(allv, change, ""), row.names = NULL)
  stopifnot(sum(defs$main_model3) == 9L, sum(defs$start19) == 19L, sum(defs$reduced7) == 7L)

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  save <- function(x, f) { con <- file(file.path(out_dir, f), open = "wb"); on.exit(close(con))
    utils::write.csv(x, con, row.names = FALSE, fileEncoding = "UTF-8") }
  save(flow, "variable_selection_flow.csv"); save(summary, "flow_summary.csv")
  save(reasons, "stage2_exclusion_reasons.csv"); save(defs, "variable_definition_changes.csv")
  message("변수 선정 흐름: 후보 ", nrow(dec), "행(", ids, " ID) → 최종 후보 19개 → 제거 ", nrow(removed),
          "개 → 결과 모형 ", nrow(fin), "개. 저장: ", out_dir)
  invisible(list(flow = flow, summary = summary, reasons = reasons, defs = defs, removed = removed))
}
