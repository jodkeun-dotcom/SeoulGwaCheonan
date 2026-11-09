# 2주차 공통 전처리(세은 통합): 세 담당자의 변수 생성 규칙을 한곳에서 불러 분석자료를 만든다.
#   - Y·비만 유형: R/make_analysis_vars.R (세은, #18)
#   - 가족력·신체활동·흡연·음주: R/make_lifestyle_vars.R (민서, #20)
#   - 나이·성별·가구소득·교육: 공식 원변수의 코드·라벨(조은, #8·#13·#19)
# 분석대상은 #16 기준(만 35세 이상, 모형 3 전체 변수 완전사례)이다.
# 원자료 행을 지우지 않고 같은 행 순서로 돌려주므로, 전체 복합표본 설계 뒤 subset()에 그대로 쓸 수 있다.
# 개인별 결과물은 메모리에서만 쓰고 저장하거나 업로드하지 않는다.

source("R/make_analysis_vars.R", encoding = "UTF-8")
source("R/make_lifestyle_vars.R", encoding = "UTF-8")

sex_levels <- c("남자", "여자")
ho_incm_levels <- c("하", "중하", "중상", "상")
edu_levels <- c("초졸 이하", "중졸", "고졸", "대졸 이상")
model_vars <- c("dm_stage", "obesity_type", "age", "sex", "dm_fh", "pa_aerobic",
                "smk3", "dr_month", "ho_incm", "edu")

make_analysis_data <- function(data, min_age = 35) {
  needed <- c("ID", "age", "sex", "ho_incm", "edu")
  miss <- setdiff(needed, names(data))
  if (length(miss)) stop("필수 변수 없음: ", paste(miss, collapse = ", "), call. = FALSE)
  code_ok <- function(x, allowed) all(is.na(x) | x %in% allowed)
  age <- as.numeric(data$age)
  stopifnot(code_ok(age, 1:80), code_ok(as.numeric(data$ho_incm), 1:4),
            code_ok(as.numeric(data$edu), 1:4))

  y_ob <- make_y_obesity_vars(data)
  life <- make_lifestyle_vars(data)
  out <- data.frame(
    ID = data$ID,
    y_ob,
    age = age,                                       # 연속형, 80 = 80세 이상(#13)
    sex = factor(as.numeric(data$sex), 1:2, sex_levels),
    life,
    ho_incm = factor(as.numeric(data$ho_incm), 1:4, ho_incm_levels),
    edu = factor(as.numeric(data$edu), 1:4, edu_levels),
    stringsAsFactors = FALSE)

  # 선정 단계(#16 흐름표와 같은 순서). 각 단계는 앞 단계를 통과한 사람에게만 적용한다.
  # 확정 분석은 기본값 35(#16)다. 다른 하한은 민감도 점검용이며, 선정 흐름표 설명도 같은 값으로 바뀐다.
  stopifnot(length(min_age) == 1L, is.numeric(min_age), min_age >= 19, min_age <= 80)
  attr(out, "min_age") <- min_age
  out$step_age <- !is.na(age) & age >= min_age
  out$step_y <- out$step_age & !is.na(out$dm_stage)
  out$step_obesity <- out$step_y & !is.na(out$obesity_type)     # 후보
  out$step_lifestyle <- out$step_obesity &
    stats::complete.cases(out[, c("dm_fh", "pa_aerobic", "smk3", "dr_month")])
  out$analysis_complete <- out$step_lifestyle &
    stats::complete.cases(out[, c("sex", "ho_incm", "edu")])
  stopifnot(identical(out$analysis_complete,
                      out$step_age & stats::complete.cases(out[, model_vars])))
  out
}

# 선정 흐름표: 단계별 새로 제외된 인원과 남은 인원.
selection_flow <- function(a) {
  min_age <- attr(a, "min_age")
  if (is.null(min_age)) stop("make_analysis_data()로 만든 자료를 넣어 주세요.", call. = FALSE)
  n <- c(nrow(a), sum(a$step_age), sum(a$step_y), sum(a$step_obesity),
         sum(a$step_lifestyle), sum(a$analysis_complete))
  data.frame(step = 0:5,
    reason = c("2024 전체 자료", paste0("만 ", min_age, "세 미만 또는 연령 결측 제외"), "Y 결측 제외",
               "비만 유형 결측 제외", "가족력·신체활동·흡연·음주 중 NA 제외",
               "성별·가구소득·교육 중 NA 제외"),
    n_excluded = c(NA, -diff(n)), n_remaining = n)
}
