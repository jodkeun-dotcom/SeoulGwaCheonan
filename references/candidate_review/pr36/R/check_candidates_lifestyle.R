# 저장소 루트에서 source("R/check_candidates_lifestyle.R", encoding = "UTF-8") 후 check_candidates_lifestyle() 실행
# 민서 담당(#32 추가 분석 1단계): 생활습관·수면·정신건강 영역의 설명변수 후보를 찾아
# 원변수명·정의·조사대상·지침서 쪽수·선정 이유·중복 주의와 35세 이상 결측·범주별 인원을 정리한다.
# 이 단계는 후보 정리만 한다. 회귀분석·변수 선택(후진제거)은 하지 않는다.
# 개인별 자료는 저장하지 않고 집계표만 저장한다. 비가중 인원이며 1~4명 칸은 "<5"로 가린다.
# 생성변수 규칙은 2024 이용지침서 책자 42쪽(지표 정의·프로그램)을 그대로 따른다.

check_candidates_lifestyle <- function(out_dir = file.path("reports", "candidates_lifestyle")) {
  if (!file.exists("R/make_analysis_data.R")) stop("저장소 루트에서 실행해 주세요.")
  source("R/read_knhanes_2024.R", encoding = "UTF-8")
  source("R/make_analysis_data.R", encoding = "UTF-8")
  h <- read_knhanes_2024()
  a <- make_analysis_data(h)
  pick <- function(v) {
    hit <- names(h)[tolower(names(h)) == tolower(v)]
    if (length(hit) != 1L) stop("원자료에 변수가 없습니다: ", v)
    as.numeric(h[[hit]])
  }
  age <- as.numeric(h$age); sex <- as.numeric(h$sex)
  age35 <- !is.na(age) & age >= 35
  complete <- a$analysis_complete                      # 기존 공통표본 3,968명
  stopifnot(sum(age35) == 5015, sum(complete) == 3968)

  # 생성변수: 지침서 책자 42쪽 프로그램과 같은 규칙. 정의되지 않으면 NA ----------------------------
  BS12_1 <- pick("BS12_1"); BS12_2 <- pick("BS12_2"); BS12_37 <- pick("BS12_37"); BS12_47 <- pick("BS12_47")
  sm_b <- ifelse(BS12_1 %in% 1:2 & BS12_2 %in% c(1, 2, 8), as.numeric(BS12_2 == 1), NA)          # 액상형
  sm_c <- ifelse(BS12_37 %in% 1:2 & BS12_47 %in% c(1, 2, 3, 8), as.numeric(BS12_47 %in% 1:2), NA) # 궐련형
  sm_d_part <- sapply(c("BS12_41", "BS12_42", "BS12_43", "BS12_44"), function(v) {
    x <- pick(v); ifelse(x %in% c(0, 1, 8), as.numeric(x == 1), NA) })
  sm_d <- ifelse(rowSums(is.na(sm_d_part)) == 0, as.numeric(rowSums(sm_d_part) > 0), NA)         # 기타
  sm_presnt <- pick("sm_presnt")
  sm_t <- ifelse(!is.na(sm_presnt) & !is.na(sm_b) & !is.na(sm_c) & !is.na(sm_d),
                 as.numeric(sm_presnt == 1 | sm_b == 1 | sm_c == 1 | sm_d == 1), NA)
  ecig <- ifelse(!is.na(sm_b) & !is.na(sm_c), as.numeric(sm_b == 1 | sm_c == 1), NA)

  BD1_11 <- pick("BD1_11"); BD2_1 <- pick("BD2_1"); BD2_31 <- pick("BD2_31"); BD2_32 <- pick("BD2_32")
  dr_high <- ifelse((sex == 1 & BD2_31 %in% c(1:5, 8)) | (sex == 2 & BD2_32 %in% c(1:5, 8)),
    as.numeric((sex == 1 & BD1_11 %in% 5:6 & BD2_1 %in% 4:5) | (sex == 2 & BD1_11 %in% 5:6 & BD2_1 %in% 3:5)), NA)
  # 폭음 월 1회 이상: 남자 BD2_31(7잔 이상), 여자 BD2_32(5잔 이상). 비해당(8)은 최근 1년 비음주로 '아님'
  binge <- ifelse(sex == 1 & BD2_31 %in% c(1:5, 8), as.numeric(BD2_31 %in% 3:5),
           ifelse(sex == 2 & BD2_32 %in% c(1:5, 8), as.numeric(BD2_32 %in% 3:5), NA))

  BE3_31 <- pick("BE3_31"); BE3_32 <- pick("BE3_32"); BE3_33 <- pick("BE3_33")
  walk_min <- ifelse(BE3_31 %in% 2:8 & !BE3_32 %in% c(88, 99) & !is.na(BE3_32) &
                     !BE3_33 %in% c(88, 99) & !is.na(BE3_33), BE3_32 * 60 + BE3_33, NA)
  pa_walk <- ifelse(BE3_31 %in% 1 | (BE3_31 %in% 2:8 & !is.na(walk_min)),
                    as.numeric(BE3_31 %in% 6:8 & !is.na(walk_min) & walk_min >= 30), NA)
  BE5_1 <- pick("BE5_1")
  pa_muscle <- ifelse(BE5_1 %in% 1:6, as.numeric(BE5_1 %in% 3:6), NA)
  BE8_1 <- pick("BE8_1"); BE8_2 <- pick("BE8_2")
  sit_hours <- ifelse(!BE8_1 %in% c(88, 99) & !is.na(BE8_1) & !BE8_2 %in% c(88, 99) & !is.na(BE8_2),
                      BE8_1 + BE8_2 / 60, NA)

  slp <- function(bh, bm, wh, wm) {
    f <- function(x) ifelse(x %in% c(88, 99), NA, x)
    bh <- f(bh); bm <- f(bm); wh <- f(wh); wm <- f(wm)
    bh <- ifelse(!is.na(bh) & bh >= 1 & bh <= 12, bh + 24, bh)
    wh <- ifelse(!is.na(wh) & wh >= 1 & wh <= 12, wh + 24, wh)
    d <- (wh * 60 + wm) - (bh * 60 + bm)
    ifelse(!is.na(d) & d < 0, d + 1440, d) / 60
  }
  sleep_wk <- slp(pick("BP16_11"), pick("BP16_12"), pick("BP16_13"), pick("BP16_14"))

  BP1 <- pick("BP1")
  mh_stress <- pick("mh_stress")
  stopifnot(identical(is.na(mh_stress), !BP1 %in% 1:4), all(mh_stress == (BP1 %in% 1:2), na.rm = TRUE))
  mh_PHQ_S <- pick("mh_PHQ_S")
  phq10 <- ifelse(is.na(mh_PHQ_S), NA, as.numeric(mh_PHQ_S >= 10))
  mh_GAD_S <- pick("mh_GAD_S")

  recode <- function(x, map, na_codes = c(9, 99)) {
    out <- rep(NA_character_, length(x)); for (k in names(map)) out[x %in% as.numeric(k)] <- map[[k]]
    out[x %in% na_codes | is.na(x)] <- NA; out }
  smk3 <- as.character(a$smk3); dr_month <- as.character(a$dr_month); pa_aero <- as.character(a$pa_aerobic)
  yn <- function(x) ifelse(is.na(x), NA, ifelse(x == 1, "예", "아니오"))

  cand <- list(
    smk3 = list(x = smk3, type = "범주"),
    sm_t = list(x = yn(sm_t), type = "범주"),
    ecig = list(x = yn(ecig), type = "범주"),
    shs_home = list(x = recode(pick("BS9_2"), list(`1` = "예", `2` = "아니오", `3` = "가족 중 실내 흡연자 없음")), type = "범주"),
    shs_public = list(x = recode(pick("BS13"), list(`1` = "예", `2` = "아니오")), type = "범주"),
    shs_work = list(x = recode(pick("BS8_2"), list(`1` = "예", `2` = "아니오"), na_codes = c(8, 9)), type = "범주"),
    dr_month = list(x = dr_month, type = "범주"),
    dr_freq = list(x = recode(BD1_11, list(`8` = "평생 비음주", `1` = "최근 1년 안 마심", `2` = "월1회 미만",
      `3` = "월1회", `4` = "월2-4회", `5` = "주2-3회", `6` = "주4회 이상")), type = "범주"),
    dr_high = list(x = yn(dr_high), type = "범주"),
    dr_amount = list(x = recode(BD2_1, list(`8` = "최근 1년 비음주", `1` = "1-2잔", `2` = "3-4잔", `3` = "5-6잔",
      `4` = "7-9잔", `5` = "10잔 이상")), type = "범주"),
    binge = list(x = yn(binge), type = "범주"),
    pa_aerobic = list(x = pa_aero, type = "범주"),
    pa_walk = list(x = yn(pa_walk), type = "범주"),
    pa_muscle = list(x = yn(pa_muscle), type = "범주"),
    sit_hours = list(x = sit_hours, type = "연속"),
    sleep_wk = list(x = sleep_wk, type = "연속"),
    mh_stress = list(x = yn(mh_stress), type = "범주"),
    phq10 = list(x = yn(phq10), type = "범주"),
    mh_GAD_S = list(x = mh_GAD_S, type = "연속"),
    mh_counsel = list(x = recode(pick("BP7"), list(`1` = "예", `2` = "아니오")), type = "범주"))

  # 후보 설명표(원변수·정의·조사대상·쪽수·선정 이유·중복 주의) ------------------------------------------
  info <- read_candidate_info()
  stopifnot(setequal(info$candidate, names(cand)))

  # 결측을 비해당과 모름·무응답으로 나눈다(#36 조은 리뷰). 후보마다 기준 원문항(key)을 정하고,
  # 후보 값이 없을 때 key가 비해당 코드면 '비해당', 그 밖(모름·무응답 9·99, 원자료 NA,
  # 생성 규칙상 정의되지 않는 조합)은 '모름·무응답·NA'로 센다. 원자료 NA는 35세 이상에서 5명 미만이고
  # 모든 기준 문항에서 같은 사람이라 따로 공개하지 않고 모름·무응답에 합친다.
  key <- list(smk3 = "BS1_1", sm_t = "BS1_1", ecig = "BS12_1", shs_home = "BS9_2", shs_public = "BS13",
    shs_work = "BS8_2", dr_month = "BD1", dr_freq = "BD1_11", dr_high = "BD1_11", dr_amount = "BD2_1",
    binge = "BD1_11", pa_aerobic = "BE3_71", pa_walk = "BE3_31", pa_muscle = "BE5_1", sit_hours = "BE8_1",
    sleep_wk = "BP16_11", mh_stress = "BP1", phq10 = "BP_PHQ_1", mh_GAD_S = "BP_GAD_1", mh_counsel = "BP7")
  not_applicable <- list(shs_work = 8)      # 직장 없음 등(책자 163쪽). 다른 후보는 35세 이상에서 구조적 비해당 없음
  key_na <- sapply(unique(unlist(key)), function(v) is.na(pick(v)))
  stopifnot(all(apply(key_na[age35, , drop = FALSE], 1, function(r) all(r) || !any(r))))   # NA는 같은 사람
  status <- lapply(names(cand), function(k) {
    x <- cand[[k]]$x; kv <- pick(key[[k]]); na_code <- not_applicable[[k]]
    ifelse(!is.na(x), "응답", ifelse(!is.na(kv) & kv %in% na_code, "비해당", "모름·무응답·NA"))
  })
  names(status) <- names(cand)
  scopes <- list(age35 = age35, candidate_pool_4488 = a$step_obesity, current_3968 = complete)
  stopifnot(sum(scopes$candidate_pool_4488) == 4488)
  mask <- function(n) ifelse(n %in% 1:4, "<5", format(n, big.mark = ",", trim = TRUE))
  miss <- do.call(rbind, lapply(names(cand), function(k) do.call(rbind, lapply(names(scopes), function(s) {
    st <- status[[k]][scopes[[s]]]; den <- length(st)
    n_na <- sum(st == "비해당"); n_unk <- sum(st == "모름·무응답·NA")
    data.frame(candidate = k, type = cand[[k]]$type, scope = s, denominator = den,
      not_applicable = n_na, unknown_or_NA = n_unk, missing_total = n_na + n_unk,
      pct_missing_total = round(100 * (n_na + n_unk) / den, 1),
      denominator_excl_not_applicable = den - n_na,
      pct_unknown_among_eligible = round(100 * n_unk / (den - n_na), 1))
  }))))
  dist_cat <- do.call(rbind, lapply(names(cand)[vapply(cand, `[[`, "", "type") == "범주"], function(k) {
    x <- cand[[k]]$x[age35]; st <- status[[k]][age35]
    tb <- table(factor(x, levels = unique(c(info$levels_order[[k]], sort(unique(x[!is.na(x)]))))))
    extra <- c(비해당 = sum(st == "비해당"), `모름·무응답·NA` = sum(st == "모름·무응답·NA"))
    extra <- extra[extra > 0 | names(extra) == "모름·무응답·NA"]
    data.frame(candidate = k, category = c(names(tb), names(extra)), n = c(as.integer(tb), unname(extra)))
  }))
  dist_con <- do.call(rbind, lapply(names(cand)[vapply(cand, `[[`, "", "type") == "연속"], function(k) {
    x <- cand[[k]]$x[age35]; q <- stats::quantile(x, c(.05, .25, .5, .75, .95), na.rm = TRUE)
    data.frame(candidate = k, n_valid = sum(!is.na(x)), mean = round(mean(x, na.rm = TRUE), 2),
      sd = round(stats::sd(x, na.rm = TRUE), 2), p5 = round(q[[1]], 2), p25 = round(q[[2]], 2),
      median = round(q[[3]], 2), p75 = round(q[[4]], 2), p95 = round(q[[5]], 2))
  }))
  # 결측 인원도 1~4명이면 가린다. 한 행에서 한 칸만 가려지면 분모로 역산되므로 묶음 칸으로 확인한다.
  for (col in c("not_applicable", "unknown_or_NA", "missing_total")) miss[[col]] <- mask(miss[[col]])
  small <- dist_cat$n %in% 1:4
  dist_cat$n_display <- mask(dist_cat$n)
  # 가린 칸이 변수 안에서 한 칸뿐이면 합계로 역산될 수 있으므로 공개 전에 범주를 묶어야 한다.
  one_masked <- tapply(small, dist_cat$candidate, sum) == 1
  if (any(one_masked)) stop("가린 칸이 하나뿐인 후보가 있어 역산될 수 있습니다: ",
                            paste(names(one_masked)[one_masked], collapse = ", "))
  dist_cat$n <- NULL

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  save <- function(d, f) utils::write.csv(d, file.path(out_dir, f), row.names = FALSE, fileEncoding = "UTF-8")
  info_out <- info[, setdiff(names(info), "levels_order")]
  save(info_out, "candidate_list.csv"); save(miss, "candidate_missing.csv")
  save(dist_cat, "candidate_distribution_categorical.csv"); save(dist_con, "candidate_distribution_continuous.csv")
  save(read_excluded_info(), "considered_not_candidate.csv")
  write_candidate_readme(out_dir, info_out, miss, dist_cat, dist_con, read_excluded_info())
  message("민서 후보 변수 정리 완료: ", out_dir, " (후보 ", nrow(info_out), "개)")
  invisible(list(info = info_out, missing = miss, categorical = dist_cat, continuous = dist_con))
}

# 후보 설명표: 지침서 책자 쪽수는 2024 이용지침서 기준. 선행연구 근거는 이미 대조한 문서만 적고,
# 확인하지 못한 근거는 "선행연구 근거 확인 필요"로 둔다.
read_candidate_info <- function() {
  P1 <- "P1 김주희·오현숙(2023) 132쪽(흡연 4범주·음주 빈도·스트레스 보정)"
  P3 <- "P3 Oh 외(2025) Methods/Exposure(흡연 경험·1회 5잔 이상 음주·주 2.5시간 신체활동·수면 7–8시간)"
  P3a <- paste(P3, "→ 음주 영역을 고려하는 근거이며, 성별·빈도 절단값은 지침서 42쪽·팀 정의에서 가져옴(논문 정의와 같지 않음)")
  d <- data.frame(stringsAsFactors = FALSE,
    candidate = c("smk3", "sm_t", "ecig", "shs_home", "shs_public", "shs_work", "dr_month", "dr_freq", "dr_high",
      "dr_amount", "binge", "pa_aerobic", "pa_walk", "pa_muscle", "sit_hours", "sleep_wk", "mh_stress", "phq10",
      "mh_GAD_S", "mh_counsel"),
    area = c(rep("흡연", 6), rep("음주", 5), rep("신체활동", 4), "수면", rep("정신건강", 4)),
    existing = c("기존 9개", rep("", 5), "기존 9개", rep("", 4), "기존 9개", rep("", 8)),
    source_variable = c("sm_presnt, BS1_1, BS3_1", "sm_presnt, BS12_1·2·37·47, BS12_41~44", "BS12_1·2·37·47",
      "BS9_2", "BS13", "BS8_2", "dr_month(BD1, BD1_11)", "BD1_11", "BD1_11, BD2_1, BD2_31·32, sex", "BD2_1",
      "BD2_31(남)·BD2_32(여), sex", "pa_aerobic(BE3_71~94)", "BE3_31~33", "BE5_1", "BE8_1·BE8_2",
      "BP16_11~14", "mh_stress(BP1)", "mh_PHQ_S(BP_PHQ_1~9)", "mh_GAD_S(BP_GAD_1~7)", "BP7"),
    meaning = c("흡연 3범주(비흡연/과거/현재, 100개비 기준)",
      "담배제품 현재사용(궐련·궐련형·액상형·기타 중 하나라도)", "전자담배 현재사용(궐련형 또는 니코틴 액상형)",
      "가정 실내 간접흡연 노출", "공공장소 실내 간접흡연 노출", "직장 실내 간접흡연 노출",
      "월간음주(최근 1년 월 1회 이상)", "1년간 음주 빈도(7범주)", "고위험음주(남 7잔·여 5잔 이상 주 2회 이상)",
      "한 번에 마시는 음주량(6범주)", "폭음 월 1회 이상(남 7잔·여 5잔 이상)",
      "유산소 신체활동 실천(중강도 150분·고강도 75분 등)", "걷기 실천(1회 30분 이상 주 5일 이상)",
      "근력운동 실천(주 2일 이상)", "평소 하루 앉아서 보내는 시간(시간)", "주중 하루 평균 수면시간(시간)",
      "스트레스 인지(대단히 많이·많이)", "우울(PHQ-9 총점 10점 이상)", "불안 선별 총점(GAD-7, 0–21)",
      "1년간 정신문제 상담"),
    derivation = c("기존 공통 함수 make_lifestyle_vars()", "지침서 42쪽 sm_t 프로그램", "지침서 42쪽 sm_b·sm_c",
      "원변수", "원변수", "원변수(비해당 8 = 직장 없음)", "공식 생성변수", "원변수(8 비해당 = 평생 비음주)",
      "지침서 42쪽 dr_high 프로그램", "원변수(8 비해당 = 최근 1년 비음주)", "원변수 결합(남 BD2_31, 여 BD2_32 ≥ 월1회)",
      "공식 생성변수", "지침서 42쪽 pa_walk 프로그램", "지침서 42쪽 pa_muscle 프로그램", "BE8_1 + BE8_2/60",
      "지침서 42쪽 주중 수면시간 프로그램(분→시간)", "공식 생성변수(BP1 1·2)", "공식 총점 mh_PHQ_S ≥ 10(지침서 42쪽)",
      "공식 총점(지침서에 유병 기준 지표 없음)", "원변수"),
    survey_target = c("19세 이상", "19세 이상", "19세 이상", "19세 이상", "19세 이상", "19세 이상(직장인만 응답)",
      "12세 이상", "12세 이상", "12세 이상 문항(지표 분모 미확인)", "12세 이상", "남 12세 이상·여 19세 이상 문항",
      "19세 이상", "19세 이상", "12세 이상",
      "12세 이상", "12세 이상", "12세 이상", "19세 이상", "19세 이상", "12세 이상"),
    guide_page = c("41–42쪽 표 18, 156–157쪽", "42쪽, 158–160쪽", "42쪽, 158쪽", "163쪽", "163쪽", "163쪽",
      "42쪽, 142쪽", "142쪽", "42쪽, 142쪽", "142쪽", "142쪽", "43쪽 표 19, 165–167쪽", "42쪽, 169쪽", "42쪽, 169쪽",
      "167쪽", "42쪽, 150쪽", "42쪽, 154쪽", "42쪽, 152쪽", "153쪽", "154쪽"),
    reason_source = c(paste("기존 변수.", P1, "/", P3), "궐련 외 담배제품 사용까지 반영. 선행연구 근거 확인 필요",
      "전자담배 사용. 선행연구 근거 확인 필요", "간접흡연 노출. 선행연구 근거 확인 필요",
      "간접흡연 노출. 선행연구 근거 확인 필요", "간접흡연 노출. 선행연구 근거 확인 필요",
      paste("기존 변수.", P1), P1, paste("음주 영역 고려 근거.", P3a), P3a, P3a,
      paste("기존 변수.", P3), "지침서 공식 지표. 선행연구 근거 확인 필요", "지침서 공식 지표. 선행연구 근거 확인 필요",
      "좌식생활. 선행연구 근거 확인 필요", P3, P1, "지침서 공식 지표. 선행연구 근거 확인 필요",
      "선행연구 근거 확인 필요", "선행연구 근거 확인 필요"),
    overlap_caution = c(
      "[구성상 중복] sm_t는 smk3의 현재흡연(sm_presnt)을 포함. 함께 쓸지는 실제 연관성·계수 부담 확인 후 공동 결정",
      "[구성상 중복] smk3의 현재흡연과 ecig를 포함해 만든 지표",
      "[구성상 중복] sm_t의 구성요소(sm_b·sm_c)",
      "[같은 영역, 다른 측면] 노출 장소가 shs_public·shs_work와 다름. 코드 2(아니오)·3(가족 중 실내 흡연자 없음) 구분 의미 확인 필요",
      "[같은 영역, 다른 측면] 노출 장소가 shs_home·shs_work와 다름",
      "[구조적 비해당] 직장 없는 사람은 비해당(코드 8). 결측 처리와 분석대상 제한 여부를 따로 정해야 함",
      "[구성상 중복] dr_freq(BD1_11)로 만든 지표",
      "[구성상 중복] dr_month의 원문항(더 세분화)",
      "[구성상 중복] dr_freq·dr_amount로 만든 지표",
      "[구성상 중복] dr_high의 구성요소",
      "[같은 영역, 다른 측면] 폭음 빈도. dr_high와 개념이 가깝지만 문항·기준이 다름(남녀 기준도 다름)",
      "[같은 영역, 다른 측면] 걷기는 장소이동 활동과 일부 겹칠 수 있음",
      "[같은 영역, 다른 측면] pa_aerobic의 장소이동 걷기와 일부 겹칠 수 있음",
      "[같은 영역, 다른 측면] 근력운동은 유산소와 다른 측면",
      "[같은 영역, 다른 측면] 좌식시간. 응답 범위가 넓음",
      "주말 수면은 주중과 같은 내용이라 후보에서 제외",
      "[같은 영역, 다른 측면] 스트레스 인지. PHQ-9·GAD-7과 측정 대상이 다름",
      "[같은 영역, 다른 측면] 우울 선별. mh_GAD_S와 실제 연관성 확인 필요",
      "[같은 영역, 다른 측면] 불안 선별. phq10과 실제 연관성 확인 필요",
      "의료이용 성격(조은 영역과 조정 필요). 질병 진단 후 변할 수 있음"))
  d$levels_order <- list(c("비흡연", "과거흡연", "현재흡연"), c("아니오", "예"), c("아니오", "예"),
    c("아니오", "가족 중 실내 흡연자 없음", "예"), c("아니오", "예"), c("아니오", "예"),
    c("월간음주 아님", "월간음주"),
    c("평생 비음주", "최근 1년 안 마심", "월1회 미만", "월1회", "월2-4회", "주2-3회", "주4회 이상"),
    c("아니오", "예"), c("최근 1년 비음주", "1-2잔", "3-4잔", "5-6잔", "7-9잔", "10잔 이상"), c("아니오", "예"),
    c("실천", "미실천"), c("아니오", "예"), c("아니오", "예"), NULL, NULL, c("아니오", "예"), c("아니오", "예"), NULL,
    c("아니오", "예"))
  names(d$levels_order) <- d$candidate
  d
}

read_excluded_info <- function() data.frame(stringsAsFactors = FALSE,
  variable = c("BS3_2", "BS6_2·BS6_4", "BS5·BS5_1", "BD2_14", "BD7_4·BD7_5", "BE3_71~94 개별 문항", "BE9",
    "BP16_21~24", "BP16_1·BP16_2", "BP_PHQ_1~9·BP_GAD_1~7 개별 문항", "BP2", "BP5", "BP6_10", "BP6_2·BP6_31"),
  meaning = c("현재흡연자 하루 흡연량", "과거흡연자 흡연·금연 기간", "금연 시도·계획", "한 번 음주량(잔 수)",
    "절주 권고(가족·의사)", "고강도·중강도·장소이동 활동 세부", "하루 60분 이상 신체활동 일수", "주말 수면 시각",
    "주중·주말 수면시간 직접 응답", "PHQ-9·GAD-7 문항", "스트레스 원인", "2주 이상 우울감", "1년간 자살 생각",
    "1년간 자살 계획·시도"),
  reason = c("현재흡연자만 응답(구조적 결측)", "과거흡연자만 응답(구조적 결측)", "현재흡연자만 응답",
    "음주자만 응답, dr_amount와 중복", "건강상태 때문에 권고받았을 가능성(역인과)", "pa_aerobic의 구성요소(중복)",
    "2024년 성인 비해당(청소년 문항)", "주중 수면과 중복", "2022·2023년 해당, 2024년 비해당(책자 150쪽 각주)",
    "총점(mh_PHQ_S·mh_GAD_S)으로 대체", "스트레스 인지자만 응답·다범주", "2024년 비해당(책자 154쪽)",
    "2024년 비해당(책자 154쪽)", "35세 이상 응답 '예'가 각 60·25명으로 희소"),
  guide_page = c("156쪽", "156쪽", "161쪽", "142쪽", "142·144쪽", "43쪽 표 19, 165–167쪽", "169쪽", "150쪽", "150쪽",
    "152–153쪽", "154쪽", "154쪽", "154쪽", "154쪽"))

write_candidate_readme <- function(out_dir, info, miss, dist_cat, dist_con, excl) {
  md <- function(d) {
    d[] <- lapply(d, function(x) gsub("|", "\\|", as.character(x), fixed = TRUE))
    c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", strrep("---|", ncol(d))),
      apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
  }
  show_info <- info[, c("candidate", "area", "existing", "source_variable", "meaning", "survey_target", "guide_page")]
  names(show_info) <- c("후보", "영역", "기존", "원변수", "의미", "조사대상", "지침서")
  why <- info[, c("candidate", "derivation", "reason_source", "overlap_caution")]
  names(why) <- c("후보", "만드는 방법", "선정 이유·출처", "중복·주의")
  scope_lab <- c(age35 = "35세 이상", candidate_pool_4488 = "후보 모집단 4,488", current_3968 = "기존 3,968")
  ms <- miss; ms$scope <- scope_lab[ms$scope]
  names(ms) <- c("후보", "형태", "범위", "분모", "비해당", "모름·무응답·NA", "결측 합계", "결측 합계 %", "비해당 뺀 분모", "비해당 뺀 분모 중 모름 %")
  dc <- dist_cat; names(dc) <- c("후보", "범주", "인원(35세 이상)")
  rep <- c("# 민서 후보 변수: 생활습관·수면·정신건강 (#32 1단계)", "",
    "#32 추가 분석 1단계의 민서 담당이다. 처음 정한 설명변수 9개보다 넓은 후보를 검토하기 위해 생활습관·수면·정신건강 영역에서 2024 원자료에 있는 변수를 찾고, 정의·조사대상·지침서 쪽수·선정 이유·중복 주의와 35세 이상 결측·범주별 인원을 정리했다.",
    "**회귀분석과 변수 선택(후진제거)은 하지 않았다.** 후보 확정·필수 유지 변수·제거 규칙은 2단계에서 셋이 함께 정한다. 기존 9개 변수 분석(모형 3)은 그대로 보존한다.", "",
    "- 자료: 2024 국민건강영양조사 건강설문(영양조사 미사용). 원변수는 공식 코드 그대로 읽고, 생성변수는 이용지침서 책자 42쪽 프로그램을 그대로 따랐다.",
    "- 인원은 비가중이다. 1~4명 칸은 `<5`로 가린다. 결측에는 무응답(9·99), 원자료 NA, 생성 규칙상 정의되지 않는 경우가 포함된다.",
    "- 결측 수는 후보마다 따로 센 것이다. 여러 후보의 결측을 더해 총 제외 인원으로 쓰지 않는다(겹침·전체 표본 감소는 조은이 세 사람 후보를 합쳐 점검).", "",
    "## 1. 후보 목록 (20개, 기존 3개 포함)", "", md(show_info), "",
    "## 2. 만드는 방법·선정 이유·중복 주의", "", md(why), "",
    "선행연구 근거는 이미 원문으로 대조한 P1(김주희·오현숙 2023)·P3(Oh 외 2025)에서 확인된 것만 적었다. 나머지는 '선행연구 근거 확인 필요'로 두고 2단계에서 확인한다.", "",
    "## 3. 결측 (35세 이상 5,015명, 후보 모집단 4,488명, 기존 공통표본 3,968명)", "",
    "- 후보 모집단 4,488명은 35세 이상 중 Y·비만 유형이 있는 사람이다(세은 #35와 같은 분모). 기존 3,968명 행은 그 후보를 추가하면 기존 공통표본에서 추가로 빠질 수 있는 인원이다(후보 하나씩 따로 본 값).",
    "- 결측을 **비해당**(문항 대상이 아님)과 **모름·무응답·NA**로 나눴다. 모름·무응답·NA에는 무응답(9·99), 원자료 NA, 생성 규칙상 정의되지 않는 조합이 들어간다. 원자료 NA는 35세 이상에서 5명 미만이고 모든 기준 문항에서 같은 사람이라 따로 공개하지 않았다.",
    "- 비해당이 있는 후보는 shs_work뿐이다. 35세 이상 비해당(직장 없음 등) 1,832명, 모름·무응답·NA 197명이며, 비해당을 뺀 분모 3,183명 중 모름·무응답·NA는 6.2%다. 원자료 NA는 BS8_2만으로 직장 해당 여부를 알 수 없어 분모에 포함했다. 기존 3,968명에서 빠지는 1,488명은 모두 비해당이다. 비해당을 '노출 없음'으로 자동으로 바꾸지 않는다.", "",
    md(ms), "",
    "## 4. 범주별 인원 (35세 이상)", "", md(dc), "",
    "## 5. 연속형 분포 (35세 이상, 단위: 시간 또는 점수)", "", md(dist_con), "",
    "## 6. 찾았지만 후보에서 뺀 변수", "", md(excl), "",
    "## 2단계에서 같이 정할 것 (민서 영역)", "",
    "- **구성상 중복**(한 변수가 다른 변수로 만들어짐: smk3·sm_t·ecig, dr_month·dr_freq·dr_high·dr_amount)은 함께 넣을 때 해석이 겹치므로 어떤 지표를 쓸지 정하기",
    "- **같은 영역의 다른 측면**(간접흡연 장소별 shs_home·shs_public, 정신건강 mh_stress·phq10·mh_GAD_S, 신체활동 영역별, 폭음 binge)은 같은 영역이라는 이유만으로 중복으로 보지 않고, 개념·실제 연관성·계수 부담을 확인한 뒤 공동 결정",
    "- shs_work: 직장인으로 분석대상을 제한할지, 비해당을 별도 범주로 둘지와 결측 처리를 구분해서 정하기",
    "- 연속형(sit_hours·sleep_wk·mh_GAD_S)을 연속으로 넣을지, 범주로 나눌지와 기준",
    "- mh_counsel(의료이용)은 조은 영역과 중복되는지 조정", "",
    "## 재실행", "", "```r", "source(\"R/check_candidates_lifestyle.R\", encoding = \"UTF-8\")", "check_candidates_lifestyle()", "```", "",
    "원자료 ZIP을 `data/raw/`에 둔 뒤 실행한다. 다른 사람의 파일과 기존 보고서를 덮어쓰지 않는다.")
  writeLines(rep, file.path(out_dir, "README.md"), useBytes = TRUE)
}

