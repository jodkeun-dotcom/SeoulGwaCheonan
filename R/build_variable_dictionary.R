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
dictionary$measurement_type <- ifelse(dictionary$variable == "age", "연속형",
  ifelse(dictionary$variable == "dm_stage", "순서형 범주", "범주형"))
dictionary$analysis_missing_action <- ifelse(dictionary$variable == "age",
  "35세 미만 또는 실제 NA이면 제외; 80은 80세 이상으로 유지",
  ifelse(dictionary$role == "X 생성용", "결측이면 비만 유형도 결측으로 처리하여 제외",
    "실제 NA이면 공통표본에서 제외; 정의된 모름·비해당 범주는 별도 규칙 유지"))
dictionary$model_reference <- ifelse(dictionary$variable == "obesity_type",
  "BMI 비만 아님·복부비만(복부비만 단독군); 김주희·오현숙(2023) Results 2 참고",
  ifelse(dictionary$variable == "dm_stage", "정상 < 전단계 < 당뇨병; 순서형 Y는 단일 기준 범주 없음",
    ifelse(dictionary$variable == "age" | dictionary$role == "X 생성용", "해당 없음",
      "기존 제안은 참고용; 모형 적합 전 별도 확정")))
dictionary$model_reference[dictionary$variable == "sex"] <- "남자; 여자 대 남자의 비교(팀 확정)"
dictionary$model_reference[dictionary$variable == "pa_aerobic"] <- "실천; P3 Table 2의 활동 충분군 기준 방향을 적용. 공식 지표의 고강도 환산은 동일하다고 단정하지 않음"
dictionary$model_reference[dictionary$variable == "smk3"] <- "비흡연; P1 Table 2·P3 Table 2의 비흡연 기준 방향 참고. 우리 비흡연은 100개비 기준으로 never-smoker와 완전 일치하지 않음"
dictionary$model_reference[dictionary$variable == "dm_fh"] <- "없음; 2026-11-09 팀 확정. P3의 여러 만성질환 가족력과 구분하며 모름은 별도 범주 유지"
dictionary$model_reference[dictionary$variable == "dr_month"] <- "월간음주 아님; 2026-11-09 팀 확정. P1의 주간 빈도·P3의 1회 음주량과 다른 지표"
dictionary$model_reference[dictionary$variable == "ho_incm"] <- "상; 2026-11-09 팀 확정. P3의 사분위 분류를 참고하되 논문에서 회귀 기준 수준은 확인되지 않음"
dictionary$model_reference[dictionary$variable == "edu"] <- "대졸 이상; 2026-11-09 팀 확정. P3의 4범주 분류를 참고하되 논문에서 회귀 기준 수준은 확인되지 않음"
out <- "reports/analysis_variables"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
write.csv(dictionary, file.path(out, "variable_dictionary.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("완료: 통합 변수정의서 ", nrow(dictionary), "개 변수 (Y 1, 핵심 X 1, 보정 8, X 생성용 2)\n", sep = "")

# 읽기용 최종 정의서도 같은 객체에서 생성하여 CSV와 문서의 코딩을 일치시킨다.
flow_path <- "reports/age35_sample/selection_flow.csv"
if (!file.exists(flow_path)) stop("먼저 R/check_age35_sample.R로 선정 흐름표를 생성해 주세요.")
flow <- read.csv(flow_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
stopifnot(all(c("reason", "n_excluded", "n_remaining") %in% names(flow)))
md_table <- function(x) {
  x[] <- lapply(x, function(v) {
    v <- ifelse(is.na(v), "-", as.character(v))
    gsub("|", " / ", v, fixed = TRUE)
  })
  c(paste0("| ", paste(names(x), collapse = " | "), " |"),
    paste0("| ", paste(rep("---", ncol(x)), collapse = " | "), " |"),
    apply(x, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
}
main_order <- c("dm_stage", "obesity_type", "age", "sex", "dm_fh", "pa_aerobic",
                "smk3", "dr_month", "ho_incm", "edu")
main <- dictionary[match(main_order, dictionary$variable), ]
overview <- main[, c("role", "variable", "source_variable", "measurement_type", "coding")]
names(overview) <- c("역할", "분석 변수", "원자료 변수", "자료형", "정의·코딩")
details <- unlist(lapply(seq_len(nrow(dictionary)), function(i) {
  z <- dictionary[i, ]
  c(paste0("### ", z$variable, " — ", z$definition), "",
    paste0("- 역할·자료형: ", z$role, " / ", z$measurement_type),
    paste0("- 원자료 변수: `", z$source_variable, "`"),
    paste0("- 코딩: ", z$coding),
    paste0("- 원자료·생성 단계 결측 규칙: ", z$missing_rule),
    paste0("- 최종 분석 처리: ", z$analysis_missing_action),
    paste0("- 모형 기준: ", z$model_reference),
    paste0("- 공식 정의 출처: ", z$official_source),
    paste0("- 선행연구와의 관계: ", z$paper_reference, "; ", z$alignment_level),
    paste0("- 채택 이유·차이: ", z$adoption_note),
    paste0("- 유의사항: ", z$note), "")
}))
flow_table <- flow[, c("reason", "n_excluded", "n_remaining")]
names(flow_table) <- c("선정 단계", "새로 제외", "남은 인원")
document <- c(
  "# 최종 변수정의서", "",
  "주제: 비만 유형에 따른 당뇨병 단계의 차이 — BMI와 허리둘레를 중심으로", "",
  "팀에서 확정한 변수 정의와 선정 기준을 정리한 문서다. 분석 기준은 PR #16에 반영되었다. 이 최종 변수정의서의 코드·문서는 후속 PR에서 팀원 리뷰 후 머지한다. 회귀모형은 아직 적합하지 않았다.", "",
  "## 1. 분석 범위와 공통표본", "",
  "- 자료: 2024년 국민건강영양조사 기본DB의 건강설문·검진조사. 영양조사는 추가하지 않는다.",
  "- 대상: 만 35세 이상. 대한당뇨병학회 2025 지침의 선별검사 대상 연령을 참고한 연구대상 선택이다.",
  "- 주 분석에 저체중을 포함한다. BMI 25 미만을 정상체중이라고 부르지 않는다.",
  "- 최종 모형 전체 변수 중 실제 NA가 하나라도 있으면 제외한다. 가족력 모름은 별도 범주로 유지한다.",
  paste0("- 모형 1~3의 공통표본: 현재 변수 구성 기준 ", format(tail(flow$n_remaining, 1), big.mark = ",", trim = TRUE), "명(비가중 표본 수)."),
  "- 전체 자료로 wt_itvex·kstrata·psu 설계를 먼저 만들고 subset()으로 공통표본을 선택한다.", "",
  "## 2. 주 모형 변수 요약", "", md_table(overview), "",
  "비만 유형 코드 순서는 1=둘 다 아님, 2=복부비만만, 3=BMI 비만만, 4=둘 다다. 비만 유형은 명목형이며 코드 1~4를 연속 점수로 넣지 않는다. 소득·교육도 범주형 보정변수로 사용한다.", "",
  "## 3. 당뇨병 단계와 비만 유형의 판정", "",
  "Y는 공식 HE_DM_HbA1c를 그대로 사용한다. 공식 생성 조건을 만족하는 사람 중 공복혈당 126mg/dL 이상, HbA1c 6.5% 이상, 당뇨병 의사진단 또는 당뇨약·인슐린 사용 등 당뇨병 판정 조건을 우선 적용한다. 당뇨병이 아닌 사람 중 공복혈당 100-125mg/dL 또는 HbA1c 5.7-6.4%이면 전단계, 나머지는 정상이다. 실제 분류의 최종 출처는 2024 이용지침서이며 R/check_y_obesity.R에서 공식 변수와 재현값의 일치를 검증했다.",
  "임신·공복 8시간 미만·필요 검사 결측·당뇨병 설문 모름 등으로 공식 Y가 NA인 사람은 Y 결측 단계에서 한 번 제외한다. 혈당·HbA1c·진단·투약 정보를 X에 다시 넣지 않는다.", "",
  "BMI 비만은 BMI >=25kg/m², 복부비만은 남자 허리둘레 >=90cm·여자 >=85cm다. 두 여부를 결합해 네 집단을 만들며, 분류에 필요한 값이 결측이면 비만 아님으로 바꾸지 않는다. bmi_obese·abd_obese는 생성용 보조변수이고 비만 유형과 함께 주 모형에 중복 투입하지 않는다.", "",
  "## 4. 변수별 상세 정의와 근거", "", details,
  "## 5. 최종 모형과 기준 집단", "",
  "`dm_stage ~ obesity_type + age + sex + dm_fh + pa_aerobic + smk3 + dr_month + ho_incm + edu`", "",
  "- 모형 1: 비만 유형 + 나이 + 성별.",
  "- 모형 2: 모형 1 + 가족력 + 신체활동 + 흡연 + 음주.",
  "- 모형 3: 모형 2 + 가구소득 + 교육.",
  "- 회귀 기준 범주 최종 확정(2026-11-09): 비만 유형 복부비만 단독군, 성별 남자, 가족력 없음, 신체활동 실천, 흡연 비흡연, 음주 월간음주 아님, 가구소득 상, 교육 대졸 이상. 가족력·음주·소득·교육의 기준은 논문과 구분한 팀 선택이다. 흡연·신체활동의 세부 정의가 논문과 완전 일치하는 것은 아니다. 순서형 Y는 정상 < 전단계 < 당뇨병이며 단일 정상 기준 비교가 아니다.",
  "- 모형 자료에는 R/set_model_references.R의 set_model_references()를 설계 생성 직전에 적용한다. 원래 유형 생성 코드 순서와 모형 factor의 기준 수준을 구분하며, 네 집단을 합치거나 제외하지 않는다. 이후 factor를 다시 만들었다면 기준 수준과 대비행렬을 재확인한다.",
  "- 순서형 로지스틱 회귀를 우선 검토하고 가정·희소 칸·수렴을 점검한다. 모형 비교는 강의 원리를 따르되 복합표본에 맞는 검정을 적용한다.", "",
  "## 6. 선정 흐름과 결측 기록", "", md_table(flow_table), "",
  "각 제외 인원은 앞 단계에서 새로 빠진 사람 수다. 변수별 전체 결측 수는 중복될 수 있으므로 합산하지 않는다. 완전사례 분석이 결측 편향 없음을 보장하지 않으므로, 포함·제외 집단 비교는 2주차에 수행한다.", "",
  "신체활동 결측과 관련된 추가 민감도 분석은 수행하지 않는 것으로 정했다. 80세 이상에서 관찰된 결측률이 높은 점은 한계에 기록한다. P1은 신체활동을 포함하지 않았고 별도의 결측 민감도 분석을 본문에 보고하지 않았다. 추가 분석 미실시는 이를 참고한 우리 팀 결정이며 논문이 불필요성을 입증한 것은 아니다. 기존 docs/age_topcoding.md의 연령대 대체 민감도 분석은 별개로 유지한다.", "",
  "## 7. 참고문헌과 근거의 역할", "",
  "- P1 김주희·오현숙(2023). 비만 유형이 당뇨병과 고혈압에 미치는 영향. Korean J Health Promot 23(3):130-138. https://doi.org/10.15384/kjhp.2023.23.3.130 — 비만 유형·완전사례 분석·사용 영역 참고.",
  "- P2 이율의 외(2009). 한국 성인에서 체질량지수와 허리둘레를 기준으로 분류한 비만 유형에 따른 특성 비교. Korean J Nutr 42(7):631-638. https://doi.org/10.4163/kjn.2009.42.7.631 — 네 집단 조합 참고.",
  "- P3 Oh YW, Nam CM, Park EC(2025). Population-attributable Fractions of Lifestyle Factors for Prediabetes in Korea. J Prev Med Public Health 58(5):465-474. https://doi.org/10.3961/jpmph.25.030 — 전단계·공변량 구성 참고.",
  "- P4 Haam JH et al.(2023). Diagnosis of Obesity: 2022 Update of Clinical Practice Guidelines for Obesity by the Korean Society for the Study of Obesity. J Obes Metab Syndr 32(2):121-129. https://doi.org/10.7570/jomes23031 — 비만 절단값 근거.",
  "- 연령 근거: 대한당뇨병학회 2025 진료지침, Screening for diabetes 권고 2.1-2. https://doi.org/10.4093/dmj.2025.0469 — 선별검사 권고를 참고한 35세 하한 선정.",
  "- 공식 변수·결측·표본설계: 국민건강영양조사 제9기(2022-2024) 원시자료 이용지침서. https://knhanes.kdca.go.kr/knhanes/main.do", "",
  "## 8. 연결 문서와 재생성", "",
  "- [기계 판독용 통합 CSV](../reports/analysis_variables/variable_dictionary.csv)",
  "- [선행연구 대조표](variable_reference_alignment.md)",
  "- [네 논문 적용 기준과 별도 결정 항목](four_paper_decisions.md)",
  "- [분석대상·결측 처리 상세 기준](analysis_sample_policy.md)",
  "- [탑코딩·연령대 민감도 기준](age_topcoding.md)",
  "- [분석 기준 PR #16](https://github.com/jodkeun-dotcom/SeoulGwaCheonan/pull/16)", "",
  "```r", "source(\"R/check_age35_sample.R\", encoding = \"UTF-8\")",
  "source(\"R/build_variable_dictionary.R\", encoding = \"UTF-8\")", "```", "",
  "R/build_variable_dictionary.R에서 CSV와 이 문서를 같은 객체로 재생성한다. 원자료·개인별 분석자료는 GitHub나 Notion에 올리지 않는다.")
dir.create("docs", showWarnings = FALSE)
writeLines(document, "docs/variable_dictionary.md", useBytes = TRUE)
