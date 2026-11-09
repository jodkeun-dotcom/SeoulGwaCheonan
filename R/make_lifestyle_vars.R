# 민서 담당 공통 변수 생성 함수: 당뇨병 가족력·신체활동·흡연·음주.
# 정의는 PR #10(R/check_lifestyle_variables.R)과 최종 변수정의서(docs/variable_dictionary.md)를 따른다.
# 다른 스크립트는 source("R/make_lifestyle_vars.R", encoding = "UTF-8") 후 이 함수만 호출한다.
# 원자료를 바꾸거나 행을 지우지 않고, 원자료와 같은 행 순서의 data.frame을 돌려준다.
# 각 factor의 첫 범주가 기준 범주다(세은 PR #18 제안: 없음 / 실천 / 비흡연 / 월간음주 아님).

dm_fh_levels <- c("없음", "있음", "모름")
pa_aerobic_levels <- c("실천", "미실천")
smk3_levels <- c("비흡연", "과거흡연", "현재흡연")
dr_month_levels <- c("월간음주 아님", "월간음주")

make_lifestyle_vars <- function(data) {
  needed <- c("HE_DMfh1", "HE_DMfh2", "HE_DMfh3", "BS1_1", "BS3_1",
              "sm_presnt", "pa_aerobic", "dr_month")
  # 원자료 변수명 대소문자가 섞여 있어 소문자로 대조한다.
  pick <- function(v) {
    hit <- names(data)[tolower(names(data)) == tolower(v)]
    if (length(hit) != 1L) stop("필수 변수 없음: ", v, call. = FALSE)
    as.numeric(data[[hit]])
  }
  raw <- setNames(lapply(needed, pick), needed)
  allowed <- list(HE_DMfh1 = c(0, 1, 9), HE_DMfh2 = c(0, 1, 9), HE_DMfh3 = c(0, 1, 8, 9),
                  BS1_1 = c(1, 2, 3, 8, 9), BS3_1 = c(1, 2, 3, 8, 9),
                  sm_presnt = 0:1, pa_aerobic = 0:1, dr_month = 0:1)
  for (v in needed) {
    if (any(!is.na(raw[[v]]) & !raw[[v]] %in% allowed[[v]])) {
      stop(v, "에 지침서 코드 밖의 값이 있습니다.", call. = FALSE)
    }
  }

  # 가족력: 하나라도 1이면 있음, 1 없이 9가 있으면 모름, 0 또는 8(외동)만이면 없음.
  # 셋 다 NA이면 결측. 모름은 없음으로 합치지 않는다.
  fh <- cbind(raw$HE_DMfh1, raw$HE_DMfh2, raw$HE_DMfh3)
  dm_fh <- ifelse(rowSums(is.na(fh)) == 3, NA,
           ifelse(rowSums(fh == 1, na.rm = TRUE) > 0, "있음",
           ifelse(rowSums(fh == 9, na.rm = TRUE) > 0, "모름", "없음")))

  # 흡연: 현재흡연은 공식 sm_presnt. 지침서 프로그램(책자 41~42쪽)으로 다시 계산해 일치를 확인한다.
  bs1 <- raw$BS1_1; bs3 <- raw$BS3_1; sm <- raw$sm_presnt
  sm_check <- ifelse((bs1 %in% 1:2 & bs3 %in% 1:3) | bs1 %in% 3,
                     as.numeric(bs1 %in% 2 & bs3 %in% 1:2), NA)
  if (!identical(is.na(sm_check), is.na(sm)) || any(sm_check != sm, na.rm = TRUE)) {
    stop("sm_presnt가 지침서 프로그램 재계산값과 다릅니다.", call. = FALSE)
  }
  # sm_presnt=0 중 5갑 이상·현재 안 피움만 과거흡연, 나머지(5갑 미만 현재흡연 포함)는 비흡연.
  smk3 <- ifelse(is.na(sm), NA,
          ifelse(sm == 1, "현재흡연",
          ifelse(bs1 %in% 2 & bs3 %in% 3, "과거흡연", "비흡연")))
  if (any(!bs1[smk3 %in% "비흡연"] %in% c(1, 3))) stop("비흡연 판정 조건을 확인하세요.", call. = FALSE)

  # 신체활동·음주: 공식 생성변수 그대로. NA를 0으로 바꾸지 않는다.
  data.frame(
    dm_fh = factor(dm_fh, levels = dm_fh_levels),
    pa_aerobic = factor(raw$pa_aerobic, levels = c(1, 0), labels = pa_aerobic_levels),
    smk3 = factor(smk3, levels = smk3_levels),
    dr_month = factor(raw$dr_month, levels = c(0, 1), labels = dr_month_levels),
    stringsAsFactors = FALSE)
}
