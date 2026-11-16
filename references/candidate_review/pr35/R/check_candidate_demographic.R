# 세은 추가 분석 1단계(#32): 인구·사회경제·직업 영역 후보 변수 점검.
# 후보를 찾고 정의·결측·범주별 인원만 정리한다. 회귀·후진제거·선별은 하지 않는다.
# 코드 정의: 국민건강영양조사 제9기(2022-2024) 원시자료 이용지침서(p.93-94 기본변수, p.98-99 가구조사, p.134-136 교육·경제활동).
# 원자료·개인별 자료는 저장하지 않고 집계표만 만든다.
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
source("R/read_knhanes_2024.R", encoding = "UTF-8")
source("R/make_analysis_data.R", encoding = "UTF-8")

# 변수별 코드 정의. valid = 응답 범주, na = 비해당/모름 코드(이용지침서).
# recode = 후보로 쓸 때 제안하는 범주(비해당을 의미 있는 범주로 바꿀 때 명시).
candidate_codes <- list(
  age      = list(type = "continuous", valid = 1:80, na = list()),
  sex      = list(valid = c(`1` = "남자", `2` = "여자"), na = list()),
  ho_incm  = list(valid = c(`1` = "하", `2` = "중하", `3` = "중상", `4` = "상"), na = list()),
  incm     = list(valid = c(`1` = "하", `2` = "중하", `3` = "중상", `4` = "상"), na = list()),
  ho_incm5 = list(valid = c(`1` = "하", `2` = "중하", `3` = "중", `4` = "중상", `5` = "상"), na = list()),
  ainc     = list(type = "continuous", valid = c(17, 1500), na = list()),
  edu      = list(valid = c(`1` = "초졸 이하", `2` = "중졸", `3` = "고졸", `4` = "대졸 이상"), na = list()),
  educ     = list(valid = c(`1` = "서당/한학", `2` = "무학", `3` = "초등학교", `4` = "중학교", `5` = "고등학교",
                            `6` = "2·3년제 대학", `7` = "4년제 대학", `8` = "대학원"),
                  na = list(`88` = "비해당(소아)", `99` = "모름·무응답")),
  marri_1  = list(valid = c(`1` = "기혼", `2` = "미혼"), na = list(`9` = "모름·무응답")),
  marri_2  = list(valid = c(`1` = "유배우·동거", `2` = "유배우·별거", `3` = "사별", `4` = "이혼", `88` = "미혼(비해당)"),
                  na = list(`8` = "응답거부", `9` = "모름", `99` = "무응답")),
  cfam     = list(valid = c(`1` = "1명", `2` = "2명", `3` = "3명", `4` = "4명", `5` = "5명", `6` = "6명 이상"),
                  na = list(`9` = "모름·무응답")),
  genertn  = list(valid = c(`1` = "1세대-1인", `2` = "1세대-부부", `3` = "1세대-기타", `4` = "2세대-부부+미혼자녀",
                            `5` = "2세대-편부모+미혼자녀", `6` = "2세대-기타", `7` = "3세대 이상"),
                  na = list(`9` = "모름·무응답")),
  EC1_1    = list(valid = c(`1` = "취업자", `2` = "실업·비경제활동"), na = list(`8` = "비해당(15세 미만)", `9` = "모름·무응답")),
  occp     = list(valid = c(`1` = "관리자·전문가", `2` = "사무", `3` = "서비스·판매", `4` = "농림어업",
                            `5` = "기능·기계조작", `6` = "단순노무", `7` = "무직(주부·학생 등)"), na = list()),
  EC_occp  = list(valid = c(`1` = "관리자", `2` = "전문가", `3` = "사무", `4` = "서비스", `5` = "판매", `6` = "농림어업",
                            `7` = "기능원", `8` = "장치·기계조작", `9` = "단순노무", `10` = "군인"),
                  na = list(`88` = "비해당(미취업)", `99` = "모름·무응답")),
  EC_stt_1 = list(valid = c(`1` = "임금근로자", `2` = "자영업(고용원 없음)", `3` = "자영업(고용원 있음)", `4` = "무급가족종사자"),
                  na = list(`8` = "비해당(미취업)", `9` = "모름·무응답")),
  EC_wht_0 = list(valid = c(`1` = "정규직", `2` = "비정규직"), na = list(`8` = "비해당(임금근로자 아님)", `9` = "모름·무응답")),
  EC_wht_23 = list(type = "continuous", valid = c(0, 168), na = list(`888` = "비해당(최근 1년 미근로)", `999` = "모름·무응답")),
  EC_wht_5 = list(valid = c(`1` = "주간", `2` = "저녁", `3` = "밤", `4` = "주야 규칙 교대", `5` = "24시간 교대",
                            `6` = "분할", `7` = "불규칙 교대", `8` = "기타"),
                  na = list(`88` = "비해당(최근 1년 미근로)", `99` = "모름·무응답")),
  town_t   = list(valid = c(`1` = "동", `2` = "읍·면"), na = list()),
  region   = list(valid = setNames(c("서울", "부산", "대구", "인천", "광주", "대전", "울산", "세종", "경기", "강원",
                                     "충북", "충남", "전북", "전남", "경북", "경남", "제주"), 1:17), na = list()),
  allownc  = list(valid = c(`10` = "수급 경험 있음", `20` = "수급 경험 없음"), na = list(`99` = "모름·무응답")),
  house    = list(valid = c(`1` = "없음", `2` = "1채", `3` = "2채 이상"), na = list(`9` = "모름·무응답")),
  live_t   = list(valid = c(`1` = "단독주택", `2` = "아파트", `3` = "연립·다세대", `4` = "기타"), na = list(`9` = "모름·무응답")),
  tins     = list(valid = c(`10` = "건강보험(지역)", `20` = "건강보험(직장)", `30` = "의료급여"),
                  na = list(`99` = "미가입·모름·무응답")),
  npins    = list(valid = c(`1` = "예", `2` = "아니오"), na = list(`9` = "모름·무응답")),
  EC_pedu_1 = list(valid = setNames(c("무학", "서당/한학", "초졸 이하", "중졸 이하", "고졸 이하", "2·3년제 졸 이하",
                                      "4년제 졸 이하", "대학원 수료 이상"), 1:8),
                   na = list(`88` = "비해당(19세 미만·65세 이상)", `99` = "모름·무응답")))

check_candidate_demographic <- function(zip_path = NULL, out_dir = "reports/candidate_demographic") {
  if (is.null(zip_path)) {
    zip_path <- "data/raw/HN24_ALL(SAS).zip"
    if (!file.exists(zip_path)) zip_path <- "data/HN24_ALL(SAS).zip"
  }
  raw <- read_knhanes_2024(zip_path)
  a <- make_analysis_data(raw)
  stopifnot(sum(a$step_age) == 5015L, sum(a$step_obesity) == 4488L, sum(a$analysis_complete) == 3968L)
  meta <- utils::read.csv("reports/candidate_demographic/candidate_list.csv", fileEncoding = "UTF-8",
                          stringsAsFactors = FALSE, check.names = FALSE)
  stopifnot(setequal(meta$variable, names(candidate_codes)), all(names(candidate_codes) %in% names(raw)))
  w <- as.numeric(raw$wt_itvex)
  scopes <- list(age35 = a$step_age, candidate_pool = a$step_obesity, current_sample = a$analysis_complete)

  status_of <- function(x, spec) {
    x <- as.numeric(x); na_codes <- as.numeric(names(spec$na))
    st <- ifelse(is.na(x), "NA(코드 없음)", ifelse(x %in% na_codes, "na_code", "valid"))
    if (identical(spec$type, "continuous")) {
      bad <- st == "valid" & (x < min(spec$valid) | x > max(spec$valid))
    } else bad <- st == "valid" & !(x %in% as.numeric(names(spec$valid)))
    if (any(bad)) stop("지침서에 없는 코드: ", paste(unique(x[bad]), collapse = ","))
    st
  }
  # 공개 저장소 작은 칸 기준(팀 기존 코드와 같음): 1~4명은 "<5"로 가리고, 합계로 역산되지 않게 보조로 한 칸 더 가린다.
  small <- function(n) n >= 1 & n <= 4

  # 1) 결측표: 비해당과 결측(모름·무응답 코드 또는 실제 NA)을 구분한다. 어느 변수도 모름 코드와 실제 NA가
  #    결측을 한 열로 두고 범위별로 missing_type에 종류를 적는다. 변수별 수치이므로 더해서 제외 인원으로 쓰지 않는다.
  miss_raw <- do.call(rbind, lapply(names(candidate_codes), function(v) {
    spec <- candidate_codes[[v]]; x <- as.numeric(raw[[v]]); st <- status_of(x, spec)
    is_na_code <- st == "na_code"
    not_app_code <- is_na_code & x %in% as.numeric(names(spec$na)[grepl("^비해당", unlist(spec$na))])
    unknown <- is_na_code & !not_app_code; raw_na <- st == "NA(코드 없음)"
    do.call(rbind, lapply(names(scopes), function(s) {
      i <- scopes[[s]]; ku <- any(unknown[i]); kn <- any(raw_na[i])
      data.frame(variable = v, scope = s, denominator = sum(i), n_valid = sum(st[i] == "valid"),
        n_not_applicable = sum(not_app_code[i]), n_missing = sum(unknown[i]) + sum(raw_na[i]),
        missing_type = if (ku && kn) "모름·무응답 코드 + 실제 NA" else if (kn) "실제 NA" else if (ku) "모름·무응답 코드" else "없음")
    }))
  }))
  # 결측 1~4명이면 결측·응답 인원과 결측 비율을 함께 가린다(분모에서 빼면 역산되므로).
  miss <- within(miss_raw, {
    hide <- small(n_missing) | small(n_not_applicable)
    pct_missing_incl_notapplicable <- ifelse(hide, NA, round(100 * (n_missing + n_not_applicable) / denominator, 2))
    pct_missing_excl_notapplicable <- ifelse(small(n_missing), NA, round(100 * n_missing / denominator, 2))
    n_valid <- ifelse(hide, "가림", as.character(n_valid))
    n_not_applicable <- ifelse(small(n_not_applicable), "<5", as.character(n_not_applicable))
    n_missing <- ifelse(small(n_missing), "<5", as.character(n_missing))
    rm(hide)
  })[, c("variable", "scope", "denominator", "n_valid", "n_not_applicable", "n_missing", "missing_type",
         "pct_missing_excl_notapplicable", "pct_missing_incl_notapplicable")]

  # 2) 범주별 인원(후보 모집단 4,488명): 비가중 n과 wt_itvex 가중 %. 0명 칸은 그대로 둔다.
  pool <- scopes$candidate_pool
  cats_raw <- do.call(rbind, lapply(names(candidate_codes), function(v) {
    spec <- candidate_codes[[v]]
    if (identical(spec$type, "continuous")) return(NULL)
    x <- as.numeric(raw[[v]])[pool]; ww <- w[pool]
    labs <- c(spec$valid, unlist(spec$na))
    codes <- as.numeric(names(labs))
    rows <- data.frame(variable = v, code = codes, label = unname(labs),
      kind = ifelse(codes %in% as.numeric(names(spec$valid)), "응답 범주", "비해당·모름 코드"),
      n = vapply(codes, function(k) sum(x == k, na.rm = TRUE), numeric(1)),
      weighted_pct = vapply(codes, function(k) 100 * sum(ww[x %in% k]) / sum(ww), numeric(1)))
    if (anyNA(x)) rows <- rbind(rows, data.frame(variable = v, code = NA, label = "NA(코드 없음)",
      kind = "실제 NA", n = sum(is.na(x)), weighted_pct = 100 * sum(ww[is.na(x)]) / sum(ww)))
    stopifnot(sum(rows$n) == sum(pool))
    # 같은 변수 안에서 작은 칸이 하나뿐이면, 남은 1명 이상 칸 중 가장 작은 칸을 보조로 가린다.
    rows$masked <- ifelse(small(rows$n), "<5", "")
    if (sum(rows$masked != "") == 1L) {
      cand <- which(rows$masked == "" & rows$n > 0); j <- cand[which.min(rows$n[cand])]
      rows$masked[j] <- "보조 가림"
    }
    rows
  }))
  cats <- transform(cats_raw,
    n = ifelse(masked == "", as.character(n), masked),
    weighted_pct = ifelse(masked == "", round(weighted_pct, 2), NA))[, c("variable", "code", "label", "kind", "n", "weighted_pct")]
  # 3) 연속형 분포(후보 모집단, 응답값만).
  cont <- do.call(rbind, lapply(names(candidate_codes), function(v) {
    spec <- candidate_codes[[v]]
    if (!identical(spec$type, "continuous")) return(NULL)
    x <- as.numeric(raw[[v]])[pool]; ok <- !is.na(x) & !(x %in% as.numeric(names(spec$na)))
    q <- stats::quantile(x[ok], c(0, .25, .5, .75, 1))
    data.frame(variable = v, n_valid = sum(ok), mean = round(mean(x[ok]), 2), sd = round(stats::sd(x[ok]), 2),
      min = q[[1]], p25 = q[[2]], median = q[[3]], p75 = q[[4]], max = q[[5]],
      n_at_top_code = sum(x[ok] == max(spec$valid)), n_at_bottom_code = sum(x[ok] == min(spec$valid)))
  }))
  # 4) 중복 점검(후보 모집단): 두 변수 모두 응답 범주인 사람끼리만 비교하고, 비교에서 뺀 인원을 함께 적는다.
  valid_of <- function(v, x) { spec <- candidate_codes[[v]]
    if (identical(spec$type, "continuous")) !is.na(x) & !(x %in% as.numeric(names(spec$na)))
    else x %in% as.numeric(names(spec$valid)) }
  xt <- function(v1, v2, f, note) { x <- as.numeric(raw[[v1]])[pool]; y <- as.numeric(raw[[v2]])[pool]
    ok <- valid_of(v1, x) & valid_of(v2, y); r <- f(x[ok], y[ok])
    data.frame(pair = paste(v1, "vs", v2), n_compared = sum(ok), n_excluded = sum(!ok),
      n_disagree = r$disagree, result = r$text, note = note) }
  agree <- function(a, b, text) list(disagree = sum(a != b), text = text)
  overlap <- rbind(
    xt("ho_incm", "incm", function(x, y) agree(x, y, sprintf("같은 분위 %.1f%%", 100 * mean(x == y))),
       "incm은 가구균등화소득(월가구소득/√가구원수)의 성·연령별 분위. 같은 가구소득 정보의 대체 지표"),
    xt("ho_incm", "ho_incm5", function(x, y) list(disagree = NA, text = sprintf("스피어만 상관 %.2f", stats::cor(x, y, method = "spearman"))),
       "4분위 vs 5분위"),
    xt("occp", "EC1_1", function(x, y) agree(x == 7, y == 2, "occp 무직(7) ↔ EC1_1 미취업(2)"), "occp가 현재 취업 여부를 포함"),
    xt("marri_1", "marri_2", function(x, y) agree(x == 2, y == 88, "marri_1 미혼(2) ↔ marri_2 비해당(88)"), "marri_2가 marri_1을 포함"),
    xt("cfam", "genertn", function(x, y) agree(x == 1, y == 1, "cfam 1명 ↔ genertn 1인 가구"), "1인 가구 정의 중복"),
    xt("allownc", "tins", function(x, y) list(disagree = NA, text = sprintf("의료급여(%d명) 중 수급경험 있음 %.1f%%", sum(y == 30), 100 * mean(x[y == 30] == 10))),
       "저소득 지표 중복"),
    xt("edu", "educ", function(x, y) list(disagree = NA, text = "edu는 educ·graduat로 만든 공식 재분류"), "같은 개념"))
  # 근로시간·교대근무는 '최근 1년' 기준이라 현재 미취업(EC1_1=2)이어도 응답할 수 있다(지침서 p.136-137).
  ec <- as.numeric(raw$EC1_1)[pool]; wh <- as.numeric(raw$EC_wht_23)[pool]; sh <- as.numeric(raw$EC_wht_5)[pool]
  work <- data.frame(pair = c("EC1_1 vs EC_wht_23", "EC1_1 vs EC_wht_5"),
    n_compared = c(sum(ec %in% 1:2 & valid_of("EC_wht_23", wh)), sum(ec %in% 1:2 & sh %in% 1:8)),
    n_excluded = NA, n_disagree = NA,
    result = sprintf("현재 미취업(EC1_1=2)이면서 응답값이 있는 사람 %d명",
                     c(sum(ec == 2 & valid_of("EC_wht_23", wh)), sum(ec == 2 & sh %in% 1:8))),
    note = "비해당은 '최근 1년 미근로'이며 '현재 미취업'과 다름. EC1_1로 덮어쓰지 않음")
  overlap <- rbind(overlap, work)
  stopifnot(all(is.na(overlap$n_disagree) | overlap$n_disagree == 0L | overlap$pair == "ho_incm vs incm"))
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  save <- function(d, f) utils::write.csv(d, file.path(out_dir, f), row.names = FALSE, fileEncoding = "UTF-8")
  save(miss, "missingness.csv"); save(cats, "category_counts.csv")
  save(cont, "continuous_summary.csv"); save(overlap, "overlap_checks.csv")
  message("세은 후보 변수 점검 완료: ", length(candidate_codes), "개 변수, 후보 모집단 4,488명. 저장: ", out_dir)
  invisible(list(missingness = miss, categories = cats, continuous = cont, overlap = overlap))
}

