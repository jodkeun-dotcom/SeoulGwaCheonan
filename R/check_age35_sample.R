# 저장소 루트에서 source("R/check_age35_sample.R", encoding = "UTF-8") 실행
# 기존 검증된 변수 생성 규칙을 재사용한다. 기존 생활습관 점검표도 재생성된다.
# 원자료·개인별 자료를 저장하지 않고 집계 흐름표만 저장한다. 모형은 적합하지 않는다.
if (!file.exists("R/check_lifestyle_variables.R")) stop("저장소 루트에서 실행해 주세요.")
local_vars <- new.env(parent = globalenv())
source("R/check_lifestyle_variables.R", local = local_vars, encoding = "UTF-8")
d <- local_vars$hn24
required <- c("age", "sex", "HE_DM_HbA1c", "ho_incm", "edu")
stopifnot(all(required %in% names(d)))
age_ok <- !is.na(d$age) & d$age >= 35
y_ok <- age_ok & !is.na(d$HE_DM_HbA1c)
obesity_ok <- y_ok & !is.na(local_vars$obesity_type)
lifestyle_ok <- obesity_ok & local_vars$n_miss == 0
complete_age35 <- lifestyle_ok & complete.cases(d[, c("sex", "ho_incm", "edu")])
# 가족력의 모름은 결측 NA와 구분하고 기존 3분류를 유지한다.
model_variables <- data.frame(dm_stage = as.numeric(d$HE_DM_HbA1c),
  obesity_type = local_vars$obesity_type, age = as.numeric(d$age), sex = as.numeric(d$sex),
  dm_fh = local_vars$dm_fh, pa_aerobic = local_vars$raw$pa_aerobic,
  smk3 = local_vars$smk3, dr_month = local_vars$raw$dr_month,
  ho_incm = as.numeric(d$ho_incm), edu = as.numeric(d$edu))
stopifnot(identical(complete_age35, age_ok & complete.cases(model_variables)),
  all(as.numeric(d$age[complete_age35]) >= 35))
n <- c(nrow(d), sum(age_ok), sum(y_ok), sum(obesity_ok), sum(lifestyle_ok), sum(complete_age35))
flow <- data.frame(
  step = 0:5,
  reason = c("2024 전체 자료", "만 35세 미만 또는 연령 결측 제외", "Y 결측 제외",
    "비만 유형 결측 제외", "가족력·신체활동·흡연·음주 중 NA 제외", "성별·가구소득·교육 중 NA 제외"),
  n_excluded = c(NA, -diff(n)), n_remaining = n)
stopifnot(all(diff(n) <= 0), sum(flow$n_excluded[-1]) + tail(n, 1) == nrow(d))
if (any(c(flow$n_excluded, flow$n_remaining) %in% 1:4)) {
  stop("공개 흐름표에 5명 미만 칸이 있습니다. 공개 전 묶음 범주를 검토해 주세요.")
}
out <- "reports/age35_sample"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
write.csv(flow, file.path(out, "selection_flow.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("만 35세 이상·현재 정의 기준 완전사례 공통표본:", tail(n, 1), "명\n")
print(flow)
# 복합표본 분석 시 전체 설계를 먼저 만든 뒤, 같은 행 순서의 이 표지를 설계에 추가한다.
# design_all <- update(knhanes_design, analysis_complete = complete_age35)
# analysis_design <- subset(design_all, analysis_complete)
# 모형 1~3은 모두 analysis_design 사용. 별도의 모형별 na.omit으로 표본을 바꾸지 않는다.
# 제외 대상과 유지 대상의 비교는 obesity_ok 후보를 포함하는 전체 설계에서 별도로 수행한다.
