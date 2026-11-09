# 세은 담당 공통 변수 생성 함수: 당뇨병 단계(Y)와 비만 유형.
# 정의는 PR #11(R/check_y_obesity.R)과 최종 변수정의서(docs/variable_dictionary.md)를 따른다.
# 다른 스크립트는 source("R/make_analysis_vars.R", encoding = "UTF-8") 후 이 함수만 호출한다.
# 원자료를 바꾸지 않고, 원자료와 같은 행 순서의 data.frame을 돌려준다.

dm_stage_levels <- c("정상", "당뇨병 전단계", "당뇨병")
obesity_type_levels <- c("BMI 비만 아님·복부비만 아님",
                         "BMI 비만 아님·복부비만",
                         "BMI 비만·복부비만 아님",
                         "BMI 비만·복부비만")

make_y_obesity_vars <- function(data) {
  needed <- c("sex", "HE_DM_HbA1c", "HE_BMI", "HE_wc")
  miss <- setdiff(needed, names(data))
  if (length(miss)) stop("필수 변수 없음: ", paste(miss, collapse = ", "), call. = FALSE)
  sex <- as.numeric(data$sex)
  y <- as.numeric(data$HE_DM_HbA1c)
  bmi <- as.numeric(data$HE_BMI)
  wc <- as.numeric(data$HE_wc)
  if (any(!is.na(y) & !y %in% 1:3)) stop("HE_DM_HbA1c에 1~3 밖의 값이 있습니다.", call. = FALSE)
  if (any(!is.na(sex) & !sex %in% 1:2)) stop("sex에 1~2 밖의 값이 있습니다.", call. = FALSE)

  # BMI 비만: HE_BMI >= 25. 복부비만: 남자 HE_wc >= 90cm, 여자 >= 85cm.
  # 하나라도 결측이면 비만 유형도 결측이며 '비만 아님'으로 바꾸지 않는다.
  bmi_obese <- as.integer(bmi >= 25)
  abd_obese <- as.integer(ifelse(sex == 1, wc >= 90, wc >= 85))
  type_code <- 1L + abd_obese + 2L * bmi_obese
  data.frame(
    dm_stage = factor(y, levels = 1:3, labels = dm_stage_levels, ordered = TRUE),
    bmi_obese = bmi_obese,
    abd_obese = abd_obese,
    obesity_type = factor(type_code, levels = 1:4, labels = obesity_type_levels),
    stringsAsFactors = FALSE)
}
