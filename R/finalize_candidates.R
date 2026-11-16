# 저장소 루트에서 source("R/finalize_candidates.R", encoding = "UTF-8") 후 finalize_candidates() 실행
# #32 2단계: 연구 질문에 따른 최종 후보 목록. 세 사람 후보(#35·#36·#37 통합 76행)에서
# 미리 정한 기준(교란변수 여부·결과 가능성·대상 제한·구성상 중복)만으로 고르고 p값·OR은 보지 않는다.
# 회귀분석·후진제거는 하지 않는다. 새 공통표본 크기와 계수 수(실행 가능성)만 계산한다.
# 개인별 자료는 저장하지 않고 비가중 집계만 저장한다. 1–4명 칸은 "<5"로 가린다.

finalize_candidates <- function(out_dir = file.path("reports", "candidate_final")) {
  if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
  source("R/merge_candidate_reviews.R", encoding = "UTF-8")
  z <- merge_candidate_reviews(out_dir = tempfile("candidate_merge_"))
  v <- z$values; pool <- z$scopes$candidate_pool; old <- z$scopes$current_sample
  stopifnot(sum(pool) == 4488, sum(old) == 3968, nrow(z$catalog) == 76)
  raw <- read_knhanes_2024(); a <- make_analysis_data(raw)
  stopifnot(identical(a$step_obesity, pool))

  # 1. 최종 후보 19개(비만 유형 포함)와 분석용 코딩 ------------------------------------------
  fx <- function(x, map) factor(unname(map[as.character(x)]), levels = unique(unname(map)))
  sleep <- v[["민서:sleep_wk"]]
  final <- list(
    obesity_type = stats::relevel(factor(a$obesity_type, ordered = FALSE), ref = "BMI 비만 아님·복부비만"),
    age = as.numeric(v[["세은:age"]]),
    sex = fx(v[["세은:sex"]], c(`1` = "남자", `2` = "여자")),
    ho_incm = fx(v[["세은:ho_incm"]], c(`4` = "상", `1` = "하", `2` = "중하", `3` = "중상")),
    edu = fx(v[["세은:edu"]], c(`4` = "대졸 이상", `1` = "초졸 이하", `2` = "중졸", `3` = "고졸")),
    marri = fx(v[["세은:marri_2"]], c(`1` = "유배우", `2` = "유배우", `3` = "사별", `4` = "이혼", `88` = "미혼")),
    alone = fx(v[["세은:cfam"]], c(`2` = "아니오", `3` = "아니오", `4` = "아니오", `5` = "아니오", `6` = "아니오", `1` = "예")),
    occp = fx(v[["세은:occp"]], c(`1` = "관리자·전문가", `2` = "사무", `3` = "서비스·판매", `4` = "농림어업",
      `5` = "기능·기계조작", `6` = "단순노무", `7` = "무직")),
    town = fx(v[["세은:town_t"]], c(`1` = "동", `2` = "읍·면")),
    allownc = fx(v[["세은:allownc"]], c(`20` = "없음", `10` = "있음")),
    dm_fh = factor(v[["조은:dm_fh"]], levels = c("없음", "있음", "모름")),
    smk3 = factor(v[["민서:smk3"]], levels = c("비흡연", "과거흡연", "현재흡연")),
    dr_high = factor(v[["민서:dr_high"]], levels = c("아니오", "예")),
    pa_aerobic = factor(v[["민서:pa_aerobic"]], levels = c("실천", "미실천")),
    pa_muscle = factor(ifelse(is.na(v[["민서:pa_muscle"]]), NA, ifelse(v[["민서:pa_muscle"]] == "예", "실천", "미실천")),
      levels = c("실천", "미실천")),
    sit_hours = as.numeric(v[["민서:sit_hours"]]),
    sleep = factor(ifelse(is.na(sleep), NA, ifelse(sleep < 7, "7시간 미만", ifelse(sleep <= 8, "7–8시간", "8시간 초과"))),
      levels = c("7–8시간", "7시간 미만", "8시간 초과")),
    mh_stress = factor(v[["민서:mh_stress"]], levels = c("아니오", "예")),
    phq10 = factor(v[["민서:phq10"]], levels = c("아니오", "예")))
  for (k in names(final)) {             # 원래 값이 있는데 코딩에서 NA가 되면 매핑 누락이다.
    src <- switch(k, obesity_type = a$obesity_type, age = v[["세은:age"]], sex = v[["세은:sex"]],
      ho_incm = v[["세은:ho_incm"]], edu = v[["세은:edu"]], marri = v[["세은:marri_2"]], alone = v[["세은:cfam"]],
      occp = v[["세은:occp"]], town = v[["세은:town_t"]], allownc = v[["세은:allownc"]], dm_fh = v[["조은:dm_fh"]],
      smk3 = v[["민서:smk3"]], dr_high = v[["민서:dr_high"]], pa_aerobic = v[["민서:pa_aerobic"]],
      pa_muscle = v[["민서:pa_muscle"]], sit_hours = v[["민서:sit_hours"]], sleep = sleep,
      mh_stress = v[["민서:mh_stress"]], phq10 = v[["민서:phq10"]])
    stopifnot(identical(is.na(final[[k]]), is.na(src)))
  }
  stopifnot(identical(as.character(final$dm_fh), as.character(a$dm_fh)),
    identical(as.character(final$smk3), as.character(a$smk3)))

  spec <- read_final_spec()
  stopifnot(identical(spec$variable, names(final)))
  n_coef <- vapply(names(final), function(k) if (is.factor(final[[k]])) nlevels(final[[k]]) - 1L else 1L, integer(1))
  n_coef[["dm_fh"]] <- 2L * n_coef[["dm_fh"]]                 # 부분 비례오즈: 가족력 2대비 × 두 경계
  spec$n_coef <- unname(n_coef)
  spec$evidence <- c("연구 질문", "기존 분석·선행연구 P1·P3 보정", "기존 분석·선행연구 P1·P3 보정",
    "기존 분석·선행연구 P3 Covariates", "기존 분석·선행연구 P3 교육 4범주", "선행연구 P1 혼인 공변량",
    "팀 탐색 제안(논문 근거 미확인)", "선행연구 P1 직업·경제활동 공변량", "팀 탐색 제안(논문 근거 미확인)",
    "팀 탐색 제안(논문 근거 미확인)", "기존 분석·선행연구 P3 가족력(복합) 참고", "기존 분석·선행연구 P1·P3 흡연",
    "선행연구 P3 음주(1회 5잔 이상) 영역. 절단값은 지침서 42쪽", "기존 분석·선행연구 P3 신체활동",
    "지침서 42쪽 공식 지표. 논문 근거 미확인", "팀 탐색 제안(논문 근거 미확인)", "선행연구 P3 수면 7–8시간",
    "선행연구 P1 스트레스 보정", "지침서 42쪽 공식 지표. 논문 근거 미확인")

  # 2. 새 공통표본(후보 모집단 4,488명 중 19개 모두 유효) ------------------------------------------
  mask <- function(n) ifelse(n %in% 1:4, "<5", format(n, big.mark = ",", trim = TRUE))
  ok <- pool; for (k in names(final)) ok <- ok & !is.na(final[[k]])
  marginal <- vapply(names(final), function(k) sum(pool & is.na(final[[k]])), integer(1))
  flow <- data.frame(step = c("Y·비만 유형 유효(후보 모집단)", "최종 후보 19개 모두 유효(새 공통표본)",
      "새 공통표본 중 기존 3,968명에 속함", "기존 3,968명 중 새 표본에서 빠짐"),
    n = c(sum(pool), sum(ok), sum(ok & old), sum(old & !ok)))
  stopifnot(sum(ok) == sum(ok & old))                          # 새 표본은 기존 표본 안에 있다
  marg <- data.frame(variable = names(marginal), missing_in_4488 = mask(unname(marginal)),
    note = "변수별 결측. 겹치므로 더해서 총 제외 인원으로 쓰지 않음")
  counts <- do.call(rbind, lapply(names(final)[vapply(final, is.factor, TRUE)], function(k) {
    tb <- table(final[[k]][ok]); data.frame(variable = k, category = names(tb), n = as.integer(tb),
      reference = names(tb) == levels(final[[k]])[1]) }))
  stopifnot(!any(counts$n %in% 1:4))                          # 주변 인원(각 범주 총인원)만 확인
  min_marginal <- min(counts$n)
  # 범주형 X × 당뇨병 단계(Y) 교차 빈도: 작은 칸·빈 칸 점검(비가중). 공개 시 1–4명은 <5, 역산 방지 보조 가림
  dm <- factor(as.numeric(raw$HE_DM_HbA1c), 1:3, c("정상", "당뇨병 전단계", "당뇨병"))
  xy <- do.call(rbind, lapply(names(final)[vapply(final, is.factor, TRUE)], function(k) {
    tb <- table(final[[k]][ok], dm[ok])
    data.frame(variable = k, category = rep(rownames(tb), 3), dm_stage = rep(colnames(tb), each = nrow(tb)),
      n = as.integer(tb)) }))
  stopifnot(all(tapply(xy$n, xy$variable, sum) == sum(ok)))
  xy_check <- do.call(rbind, lapply(split(xy, xy$variable), function(d) data.frame(variable = d$variable[1],
    min_cell = min(d$n), n_cells_under_10 = sum(d$n < 10), n_zero_cells = sum(d$n == 0))))
  xy_check <- xy_check[match(unique(xy$variable), xy_check$variable), ]
  xy_pub <- xy; small <- xy$n %in% 1:4
  for (k in unique(xy$variable[small])) {                      # 한 변수에서 한 칸만 가려지면 다음으로 작은 칸도 가림
    i <- which(xy$variable == k); if (sum(small[i]) == 1) small[i[order(xy$n[i])][2]] <- TRUE }
  xy_pub$n <- ifelse(small, ifelse(xy$n %in% 1:4, "<5", "보조 가림"), format(xy$n, big.mark = ",", trim = TRUE))
  xy_check$min_cell <- ifelse(xy_check$min_cell %in% 1:4, "<5", as.character(xy_check$min_cell))
  counts$n <- format(counts$n, big.mark = ",", trim = TRUE)
  cont <- do.call(rbind, lapply(c("age", "sit_hours"), function(k) { x <- final[[k]][ok]
    q <- stats::quantile(x, c(.25, .5, .75)); data.frame(variable = k, n = sum(ok), mean = round(mean(x), 2),
      sd = round(stats::sd(x), 2), p25 = round(q[[1]], 2), median = round(q[[2]], 2), p75 = round(q[[3]], 2)) }))
  # 새 공통표본의 실제 설계 자유도: 원자료 전체로 wt_itvex·kstrata·psu 설계를 만든 뒤 subset
  source("R/make_survey_design.R", encoding = "UTF-8")
  old_opt <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE); on.exit(options(old_opt), add = TRUE)
  dd <- raw; dd$final_complete <- ok
  design_df <- survey::degf(subset(make_knhanes_design(dd), final_complete))
  slopes <- sum(n_coef); df <- design_df - slopes               # 참고 계산(3주차 §6 규칙). 실제 추론 자유도는 적합·검정 방법에서 확인

  # 3. 76행 전체의 결정과 사유 --------------------------------------------------------------
  decision <- read_candidate_decisions()
  cat76 <- z$catalog[, c("owner", "candidate", "meaning", "decision")]
  names(cat76)[4] <- "phase1_note"
  cat76 <- merge(cat76, decision, by.x = "candidate", by.y = "candidate", all.x = TRUE, sort = FALSE)
  stopifnot(!anyNA(cat76$final), nrow(cat76) == 76)
  cat76 <- cat76[order(match(cat76$owner, c("세은", "민서", "조은")), cat76$candidate), ]

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  # 운영체제와 상관없이 같은 파일이 나오도록 줄바꿈을 LF로 고정한다(바이너리 연결은 줄바꿈 변환 없음).
  save <- function(d, f) { con <- file(file.path(out_dir, f), open = "wb"); on.exit(close(con))
    utils::write.csv(d, con, row.names = FALSE) }
  save(spec, "final_candidate_list.csv"); save(cat76, "all_candidate_decisions.csv")
  save(flow, "sample_flow.csv"); save(marg, "missing_by_variable.csv")
  save(counts, "final_sample_category_counts.csv"); save(cont, "final_sample_continuous.csv")
  save(xy_pub, "final_sample_category_by_dm_stage.csv"); save(xy_check, "final_sample_xy_cell_check.csv")
  write_final_readme(out_dir, spec, cat76, flow, marg, counts, cont, slopes, df, design_df, min_marginal, xy_check)
  message("최종 후보 19개, 새 공통표본 ", sum(ok), "명, 기울기 ", slopes, "개(추론 자유도 약 ", df, ")")
  invisible(list(spec = spec, decisions = cat76, flow = flow, counts = counts, n = sum(ok), slopes = slopes,
    values = final, pool = pool, complete = ok))
}

read_final_spec <- function() data.frame(stringsAsFactors = FALSE,
  variable = c("obesity_type", "age", "sex", "ho_incm", "edu", "marri", "alone", "occp", "town", "allownc",
    "dm_fh", "smk3", "dr_high", "pa_aerobic", "pa_muscle", "sit_hours", "sleep", "mh_stress", "phq10"),
  label = c("비만 유형", "나이", "성별", "가구소득 4분위", "교육수준", "결혼상태", "1인 가구", "직업", "거주 지역",
    "기초생활수급 경험", "당뇨병 가족력", "흡연", "고위험음주", "유산소 신체활동", "근력운동", "좌식시간",
    "주중 수면시간", "스트레스 인지", "우울(PHQ-9 ≥ 10)"),
  role = c("핵심 X(고정)", "필수 유지", "필수 유지", rep("후보", 16)),
  existing = c(rep("기존", 5), rep("새 후보", 5), "기존", "기존", "새 후보(기존 월간음주 대체)", "기존",
    rep("새 후보", 5)),
  source = c("make_analysis_data()", "세은 #35 age", "세은 #35 sex", "세은 #35 ho_incm", "세은 #35 edu",
    "세은 #35 marri_2", "세은 #35 cfam", "세은 #35 occp", "세은 #35 town_t", "세은 #35 allownc",
    "조은 #37 dm_fh(기존 정의)", "민서 #36 smk3", "민서 #36 dr_high", "민서 #36 pa_aerobic", "민서 #36 pa_muscle",
    "민서 #36 sit_hours", "민서 #36 sleep_wk", "민서 #36 mh_stress", "민서 #36 phq10"),
  coding = c("4집단(기준 복부비만 단독군)", "연속형(80 = 80세 이상)", "남자 기준", "상 기준 4범주", "대졸 이상 기준 4범주",
    "유배우(동거·별거) 기준 / 사별 / 이혼 / 미혼(88)", "아니오 기준 / 예(가구원 1명)",
    "관리자·전문가 기준 / 사무 / 서비스·판매 / 농림어업 / 기능·기계조작 / 단순노무 / 무직", "동 기준 / 읍·면",
    "없음 기준 / 있음", "없음 기준 / 있음 / 모름(부분 비례오즈: 두 경계별)", "비흡연 기준 / 과거 / 현재", "아니오 기준 / 예",
    "실천 기준 / 미실천", "실천(주 2일 이상) 기준 / 미실천", "연속형(시간)",
    "7–8시간 기준 / 7시간 미만 / 8시간 초과", "아니오 기준 / 예", "아니오 기준 / 예"),
  reason = c("연구 질문의 핵심 노출", "비만·혈당 모두와 관련된 기본 교란 요인(기존 모형 1부터 유지)",
    "비만·혈당 모두와 관련된 기본 교란 요인(기존 모형 1부터 유지)",
    "사회경제 교란 요인. 소득 지표 중 기존 대표 지표", "사회경제 교란 요인. 교육 지표 중 공식 재분류",
    "사회·생활환경 요인. 미혼을 범주로 포함한 결혼상태(marri_1 대체)", "가구 구성. cfam·genertn 중 1인 가구 하나로 요약",
    "직업·경제활동. EC1_1·EC_occp를 포함한 대표 지표", "거주 지역. 시도(16개 더미) 대신 동/읍면",
    "저소득 지표. 건강보험 종류(의료이용 경계·혼합 코드)보다 정의가 분명",
    "기존 보정변수. 경계별 차이는 11/11 진단 기준대로 부분 비례오즈", "기존 보정변수(흡연 3범주, 100개비 기준)",
    "음주 지표 중 양과 빈도를 함께 반영한 지침서 공식 지표(월간음주·빈도·음주량·폭음과 구성상 중복이라 하나만)",
    "기존 보정변수(유산소)", "유산소와 다른 측면(근력)", "신체활동과 다른 측면(좌식)",
    "수면. P3의 적정 수면 7–8시간을 기준 범주로", "정신건강. P1 보정변수(스트레스)",
    "정신건강. 지침서 우울장애 지표(GAD-7과 같은 영역이라 하나만)"))

read_candidate_decisions <- function() {
  final_keys <- c(age = "age", sex = "sex", ho_incm = "ho_incm", edu = "edu", marri_2 = "marri", cfam = "alone",
    occp = "occp", town_t = "town", allownc = "allownc", dm_fh = "dm_fh", smk3 = "smk3", dr_high = "dr_high",
    pa_aerobic = "pa_aerobic", pa_muscle = "pa_muscle", sit_hours = "sit_hours", sleep_wk = "sleep",
    mh_stress = "mh_stress", phq10 = "phq10")
  out <- list(
    `구성상 중복(대표 지표 하나만)` = c("incm", "ho_incm5", "ainc", "educ", "marri_1", "genertn", "EC1_1", "EC_occp",
      "region", "sm_t", "ecig", "dr_month", "dr_freq", "dr_amount", "binge", "pa_walk", "mh_GAD_S", "tins"),
    `비만·당뇨의 결과일 수 있음(매개·역인과)` = c("DI1_dg", "DI2_dg", "DN1_dg", "DI3_dg", "DI4_dg", "D_1_1", "D_2_1",
      "LQ4_00", "BH1", "BH2_61", "M_2_yr", "mt_nontrt", "MH1_yr", "MO1_wk", "npins", "HE_HP", "HE_sbp", "HE_dbp",
      "HE_HCHOL", "HE_HTG", "HE_chol", "HE_HDL_st2", "HE_TG", "mh_counsel"),
    `대상 제한(해당자만 응답)` = c("shs_work", "EC_stt_1", "EC_wht_0", "EC_wht_23", "EC_wht_5", "EC_pedu_1"),
    `보류: 당뇨병 가족력이 이미 있고 질환별 추가 근거 없음(P3는 여러 질환을 합친 가족력)` = c("hp_fh", "hl_fh", "ihd_fh", "str_fh"),
    `보류: 직접 흡연(smk3)과 같은 영역이고 코드 해석(BS9_2 2·3) 미확인` = c("shs_home", "shs_public"),
    `보류: 소득·수급·지역과 같은 사회경제 정보가 겹침` = c("house", "live_t"))
  d <- rbind(data.frame(candidate = names(final_keys), final = "최종 후보", reason = paste("최종 변수", final_keys)),
    do.call(rbind, lapply(names(out), function(r) data.frame(candidate = out[[r]], final = "제외", reason = r))))
  stopifnot(!anyDuplicated(d$candidate))
  d
}

write_final_readme <- function(out_dir, spec, cat76, flow, marg, counts, cont, slopes, df, design_df, min_marginal, xy_check) {
  md <- function(d) {
    d[] <- lapply(d, function(x) gsub("|", "\\|", as.character(x), fixed = TRUE))
    c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", strrep("---|", ncol(d))),
      apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
  }
  sp <- spec[, c("label", "role", "existing", "coding", "n_coef", "reason", "evidence")]
  names(sp) <- c("변수", "역할", "기존·새", "코딩(기준 범주)", "계수 수", "넣는 이유", "근거")
  ex <- cat76[cat76$final == "제외", ]
  ex_sum <- aggregate(candidate ~ reason, ex, function(x) paste(unique(x), collapse = ", "))
  names(ex_sum) <- c("제외 사유", "후보")
  fl <- flow; fl$n <- format(fl$n, big.mark = ",", trim = TRUE); names(fl) <- c("단계", "인원")
  rep <- c("# 최종 후보 목록 (#32 2단계)", "",
    "세 사람 후보 76행(#35 세은·#36 민서·#37 조은 통합, 후보 ID 74개)에서 연구 질문에 따라 최종 후보를 정했다. 팀 논의로 교수님 확인 단계는 생략하고 진행한다.",
    "**회귀분석·후진제거는 하지 않았다.** 이 목록은 후진제거의 시작 모형 후보이며, p값·OR은 보지 않고 아래 기준으로만 골랐다. 기존 9개 변수 모형 3은 비교용으로 보존한다. 기존 결과를 본 뒤 추가하는 탐색적 분석이다.", "",
    "## 1. 고르는 기준", "",
    "연구 질문은 '나이·성별·가족력·생활습관·사회경제 요인 등을 고려해도 비만 유형에 따라 당뇨병 단계가 다른가'다. 보정변수는 비만과 혈당 모두에 영향을 줄 수 있으면서 그보다 앞서는 요인(교란 요인)으로 한정했다.", "",
    "1. Y(혈당·당화혈색소·당뇨 진단·치료)와 비만 유형(BMI·허리둘레)을 만든 변수는 넣지 않는다.",
    "2. 비만이나 당뇨의 결과일 수 있는 변수(동반 질환 진단, 혈압·지질 수치, 주관적 건강, 의료이용 등)는 보정하면 비만 효과의 일부를 지울 수 있어 넣지 않는다.",
    "3. 해당자만 응답하는 대상 제한 문항(직장·취업자 전용, 공복 조건, 의료 필요자, 64세 이하 문항)은 넣지 않는다. 비해당을 '없음'으로 바꾸지 않는다.",
    "4. 다른 후보로 만든 지표(구성상 중복)는 대표 지표 하나만 넣는다. 같은 영역의 다른 측면(유산소·근력·좌식, 스트레스·우울)은 따로 본다.",
    "5. 선행연구 근거는 후보마다 '근거' 열에 따로 표시했다. 논문 근거를 확인하지 못한 후보(1인 가구·동/읍면·기초생활수급·근력운동·좌식시간·우울)도 1–4 기준을 통과하고 이미 들어간 변수와 정보가 겹치지 않으면 **탐색 후보**로 포함했다. 반대로 같은 영역에 대표 변수가 이미 있거나 정의 해석이 불확실한 후보는 보류했다(5절).", "",
    "## 2. 최종 후보 19개 (비만 유형 포함)", "", md(sp), "",
    paste0("- 기울기 계수 합계 ", slopes, "개(가족력은 두 경계별 4개). 새 공통표본으로 원자료 전체 설계를 subset한 설계 자유도는 ", design_df, "이고, 3주차 §6 규칙(설계 자유도 − 기울기 수)으로 계산한 추론 자유도는 약 ", df, "이다. 이는 계수 수의 사전 집계에 따른 참고 계산이며, 실제 적합 가능성과 추론 자유도는 시작 모형 적합·검정 방법에서 후속 점검한다."),
    "- 기존 9개 변수 중 8개는 그대로 포함된다. 음주만 월간음주 대신 고위험음주를 쓴다(구성상 중복이라 하나만 선택).",
    "- 필수 유지(후진제거에서 빼지 않음): 비만 유형, 나이, 성별. 나머지 16개가 제거 검토 대상이다. 제거 규칙(유의수준 0.05, 교란 판단)은 다음 단계에서 정한다.", "",
    "## 3. 새 공통표본", "", md(fl), "",
    "- 새 공통표본은 모두 기존 3,968명 안에 있다. 새 시작 모형·후진제거 각 단계·축소 모형·기존 모형 3 재적합을 모두 이 표본에서 비교한다.",
    "- 변수별 결측(후보 모집단 4,488명 기준, 겹침 있음):", "", md(marg[, 1:2]), "",
    "## 4. 새 공통표본의 범주별 인원 (비가중)", "", md(counts), "", md(cont), "",
    paste0("- 각 범주의 총인원은 ", min_marginal, "명 이상이다(주변 인원 기준). 이것만으로 희소 범주가 없다고 확정하지 않는다."), "",
    "범주형 X × 당뇨병 단계 교차 빈도 점검(새 공통표본, 비가중). 전체 표는 `final_sample_category_by_dm_stage.csv`(1–4명 `<5`, 역산 방지 보조 가림):", "",
    md(setNames(xy_check, c("변수", "가장 작은 칸", "10명 미만 칸 수", "빈 칸 수"))), "",
    "- Y와의 교차에서 작은 칸·분리·추정 안정성은 회귀 실행 전에 시작 모형 적합과 함께 다시 점검한다.", "",
    "## 5. 제외한 후보 (76행 중)", "", md(ex_sum), "",
    "후보별 결정과 사유 전체는 `all_candidate_decisions.csv`에 있다.", "",
    "## 결정 기록 (실행 전)", "",
    "- 음주: 고위험음주(양·빈도 결합 공식 지표). 저소득 지표: 기초생활수급(건강보험 종류는 의료이용 경계·혼합 코드라 제외).",
    "- 좌식시간 포함(신체활동과 다른 측면, 추가 결측 40명 수준). 수면은 P3의 적정 수면 7–8시간 기준 3범주.",
    "- 보류: 다른 가족력 4개(당뇨병 가족력이 이미 있고 P3는 여러 질환을 합친 가족력만 사용), 간접흡연 2개(직접 흡연과 같은 영역, BS9_2 코드 2·3 해석 미확인), 주택소유·주택형태(소득·수급·지역과 사회경제 정보 겹침). 근거가 없다는 이유만으로 뺀 것이 아니다.",
    "- 비교용 기존 모형 3은 같은 새 표본(3,914명)에서 **원래 정의(월간음주 포함 9개 변수)**로 재적합한다.",
    "- 팀원이 다른 의견이 있으면 회귀 실행 전에 이 문서를 고친다.", "",
    "## 해석 주의", "",
    "- 단면자료라 일부 보정변수(우울·스트레스·수면·무직·기초생활수급 등)는 당뇨병의 원인이 아니라 결과일 수 있다. 기준 2는 명백히 결과일 가능성이 큰 변수(동반 질환 진단·검사 수치·의료이용 등)만 뺐고, 남긴 변수의 시간 순서는 확인할 수 없다는 점을 해석·한계에 적는다.", "",
    "## 재현 검사", "", "```r", "source(\"tests/test_candidate_final.R\", encoding = \"UTF-8\")", "```", "",
    "## 재실행", "", "```r", "source(\"R/finalize_candidates.R\", encoding = \"UTF-8\")", "finalize_candidates()", "```")
  con <- file(file.path(out_dir, "README.md"), open = "wb"); on.exit(close(con)); writeLines(enc2utf8(rep), con, useBytes = TRUE)
}
