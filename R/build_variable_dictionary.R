# 저장소 루트에서 source("R/build_variable_dictionary.R", encoding = "UTF-8") 실행
# 세 담당자의 변수정의서를 통합하고, 선정한 선행연구 4편과의 일치·차이를 기록한다.
# 원자료를 읽거나 재코딩하지 않으며, 분석대상·결측 처리 합의를 대신하지 않는다.
paths <- c(basic = "reports/basic_variables/variable_dictionary.csv",
           lifestyle = "reports/lifestyle_variables/variable_dictionary.csv",
           obesity = "reports/y_obesity/variable_dictionary.csv")
if (!all(file.exists(paths))) stop("저장소 루트에서 담당별 변수정의서를 먼저 준비해 주세요.")
read_dictionary <- function(path, required) {
  x <- read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8")
  if (!all(required %in% names(x))) stop("변수정의서 열이 변경되었습니다: ", path)
  x
}
b <- read_dictionary(paths[["basic"]], c("variable", "description", "coding", "planned_use", "note"))
l <- read_dictionary(paths[["lifestyle"]], c("new_variable", "source_variable", "definition", "coding", "missing_rule", "evidence"))
o <- read_dictionary(paths[["obesity"]], c("new_variable", "source_variable", "definition", "coding", "missing_rule", "source", "note"))
basic <- data.frame(variable = b$variable, source_variable = b$variable,
  definition = b$description, coding = b$coding,
  missing_rule = "원자료 NA 유지; 0이나 최하위 범주로 대체하지 않음",
  official_source = "2024 이용지침서 책자 93-95쪽",
  note = paste(b$planned_use, b$note, sep = "; "), stringsAsFactors = FALSE)
lifestyle <- data.frame(variable = l$new_variable, source_variable = l$source_variable,
  definition = l$definition, coding = l$coding, missing_rule = l$missing_rule,
  official_source = l$evidence, note = "기존 R/check_lifestyle_variables.R의 코딩 유지",
  stringsAsFactors = FALSE)
obesity <- data.frame(variable = o$new_variable, source_variable = o$source_variable,
  definition = o$definition, coding = o$coding, missing_rule = o$missing_rule,
  official_source = o$source, note = o$note, stringsAsFactors = FALSE)
dictionary <- rbind(obesity, basic, lifestyle)

# P1~P4의 서지사항·원문 위치는 docs/variable_reference_alignment.md 참조.
alignment <- data.frame(
  variable = c("dm_stage", "bmi_obese", "abd_obese", "obesity_type", "age", "sex",
               "ho_incm", "edu", "dm_fh", "pa_aerobic", "smk3", "dr_month"),
  role = c("Y", "X 생성용", "X 생성용", "핵심 X", rep("보정변수", 8)),
  paper_reference = c("P3: Methods/Outcome", "P1: Methods/1; P2: Abstract; P4: Diagnostic criteria",
    "P1: Methods/1; P2: Abstract; P4: Diagnostic criteria", "P2: Abstract; P1: Methods/2",
    "P1: Methods/2; P3: Methods/Covariates", "P1: Methods/2; P3: Methods/Covariates",
    "P3: Methods/Covariates, Table 1", "P3: Methods/Covariates, Table 1",
    "P3: Methods/Covariates", "P3: Methods/Exposure", "P1: Methods/2; P3: Methods/Exposure",
    "P1: Methods/2; P3: Methods/Exposure"),
  alignment_level = c("판정 기준 일부 일치; Y 구성 확장", "절단값 일치", "절단값 일치", "4집단 구조 일치",
    "변수 포함 일치; 표현 다름", "남녀 구분 일치", "4분위 구조 일치", "4범주 구조 일치",
    "부모·형제자매 범위 유사; 대상 질병 다름", "주간 유산소 활동 개념·150분 기준 유사; 산출 세부 다름",
    "변수 포함 일치; 범주 다름", "변수 포함 일치; 지표 다름"),
  adoption_note = c(
    "P3는 당뇨병 제외 후 정상/전단계 비교. 우리는 공식 HE_DM_HbA1c의 정상/전단계/당뇨병 유지; 연구목적상 확장",
    "P1·P2·P4와 BMI >=25 일치. BMI <25는 정상체중으로 부르지 않음",
    "P1·P2·P4와 남자 >=90cm, 여자 >=85cm 일치",
    "P2의 네 조합 채택. 기존 코드 1=둘 다 아님, 2=복부비만만, 3=BMI 비만만, 4=둘 다 유지; 코드 숫자는 팀 정의",
    "논문의 연령 구간을 복사하지 않음. 주 분석 연속형·80 유지; PR #13 기준. 하한 연령은 만 35세 이상(KDA 2025 선별검사 권고 참고)",
    "공식 sex 1=남자, 2=여자 유지; 성정체성으로 해석하지 않음",
    "P3처럼 가구소득 사분위 유지. ho_incm 사용; incm·월소득 연속값으로 바꾸거나 표본 안에서 재분할하지 않음",
    "P3처럼 초졸 이하/중졸/고졸/대졸 이상 유지. 원자료 edu의 학력 분류 규칙 사용",
    "우리는 당뇨병 가족력만 사용. P3는 여러 만성질환을 묶은 가족력; 동일 변수라 주장하지 않음. 모름 범주 유지",
    "공식 pa_aerobic 사용: 중강도 150분 또는 고강도 75분 또는 동등 혼합. P3의 2.5시간 설명과 산출식까지 같다고 단정하지 않음",
    "비흡연/과거/현재 3분류와 공식 100개비 기준 유지. P1은 비흡연/과거/가끔/매일, P3는 경험/비경험이므로 완전 일치 아님",
    "공식 월간음주 dr_month 유지. P1 주간 빈도, P3 1회 5잔 이상과 다른 개념이므로 변환·동일시하지 않음"),
  stringsAsFactors = FALSE)
if (anyDuplicated(dictionary$variable) || anyDuplicated(alignment$variable) ||
    !setequal(dictionary$variable, alignment$variable)) stop("변수 중복 또는 통합 누락이 있습니다.")
dictionary <- dictionary[match(alignment$variable, dictionary$variable), ]
dictionary <- cbind(dictionary, alignment[setdiff(names(alignment), "variable")])
if (anyNA(dictionary) || any(!nzchar(as.matrix(dictionary)))) stop("통합 정의서에 빈 항목이 있습니다.")
if (sum(dictionary$role == "Y") != 1L || sum(dictionary$role == "핵심 X") != 1L ||
    sum(dictionary$role == "보정변수") != 8L) stop("주 모형 변수 구성이 계획과 다릅니다.")
out <- "reports/analysis_variables"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
write.csv(dictionary, file.path(out, "variable_dictionary.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("완료: 통합 변수정의서 ", nrow(dictionary), "개 변수 (Y 1, 핵심 X 1, 보정 8, X 생성용 2)\n", sep = "")
