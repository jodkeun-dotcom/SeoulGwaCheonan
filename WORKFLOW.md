# 공통 R 실행 안내

## 3주차 조은: 부분 비례오즈 모형 3 추가 분석

2026-11-16 확정 진단 기준을 적용한 부분 비례오즈 모형 3의 적합·자체 검증과 모형 2 비교를 완료했다. 최종 모형 공동 채택·독립 팀 리뷰와 구분한다. [새 분석 보고서](reports/week3_model3_ppo/README.md), [실행 코드와 실제 출력](reports/week3_model3_ppo/code_and_results.txt).

```r
source("R/run_week3_model3_ppo.R", encoding = "UTF-8")
result <- run_week3_model3_ppo() # 기본 출력: reports/week3_model3_ppo/local/
source("R/report_week3_model3_ppo.R", encoding = "UTF-8")
report_week3_model3_ppo()
source("tests/test_week3_model3_ppo.R", encoding = "UTF-8")
```

같은 3,968명·가족력만 경계별 기울기 허용·설계 기반 분산을 유지한다. 모형 2→3 비교는 소득·교육 6계수의 공동 Wald F(6,142)다. 기존 일반 순서형 LRT·dAIC는 새 부분 비례오즈 비교에 재사용하지 않는다. 반환값의 개인별 설계·모형 객체는 Git에 올리지 않는다.

## 3주차 조은: 기존 일반 순서형 모형 3 검토 초안

[가설 정의](docs/week3_hypotheses.md), [비례오즈 가정](docs/proportional_odds_assumption.md), [분석 보고서](reports/week3_model3/README.md)를 먼저 확인한다. 2026-11-09 팀 회의 합의로 순서형을 주 분석, 다항을 보조 비교로 정했다. 가설은 예비 결과 확인 후 문서화했고, 전체 비례오즈 위반 신호와 해석 한계는 유지한다.

```r
source("setup_week3.R", encoding = "UTF-8")
source("R/run_week3_model3.R", encoding = "UTF-8")
result <- run_week3_model3()
source("R/run_week3_aic.R", encoding = "UTF-8")
comparison <- run_week3_aic()
```

동일표본 모형 2·3 비교, 비만 유형 전체 가설 검정, 비례오즈 진단, 다항 대안, 보정 예측확률과 연령대 민감도를 산출한다. 재실행은 `reports/week3_model3/local/`에 저장하며 리뷰용 고정 결과를 덮어쓰지 않는다. `result`에는 개인별 모형·설계 자료가 있으므로 업로드하지 않는다. 원시자료를 준비한 뒤 `source("tests/test_week3_model3.R", encoding = "UTF-8")`로 재현성을 검증한다.

[강의 최종 대조표](docs/lecture_analysis_alignment.md)에 추가 항목의 수업 위치와 적용 한계를 정리했다. `comparison`은 같은 3,968명의 모형 1·2·3을 비교하여 dAIC·보정 LRT·Type III 역할 Wald·가중 GVIF·겉보기 분류표/집단 적합 요약을 산출한다. 검증은 `source("tests/test_week3_aic.R", encoding = "UTF-8")`, 코드와 실제 집계 출력은 `reports/week3_model3/code_and_results.txt`에서 확인한다. `comparison$models`에는 개인별 자료가 있으므로 업로드하지 않는다.

## 3주차 모형 준비: 모든 범주형 X의 회귀 기준 확정

비만 유형 기준은 **복부비만 단독군**, 성별 기준은 **남자**다. 논문 대조 후 신체활동은 **실천**, 흡연은 **비흡연** 기준 방향으로 맞춘다. 가족력 없음·음주 월간음주 아님·가구소득 상·교육 대졸 이상도 팀에서 확정했다. 흡연·신체활동의 세부 정의 차이와 팀 결정 항목은 [논문 적용 결정표](docs/four_paper_decisions.md)를 따른다. 원자료 전체 행을 유지한 공통 분석자료에서 아래 순서로 적용한다.

```r
source("R/make_analysis_data.R", encoding = "UTF-8")
source("R/set_model_references.R", encoding = "UTF-8")
source("R/make_survey_design.R", encoding = "UTF-8")
a <- set_model_references(make_analysis_data(hn24))
design_data <- hn24
for (v in c(model_vars, "analysis_complete")) design_data[[v]] <- a[[v]]
options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
analysis_design <- subset(make_knhanes_design(design_data), analysis_complete)
stopifnot(levels(analysis_design$variables$sex)[1] == "남자",
          levels(analysis_design$variables$obesity_type)[1] == "BMI 비만 아님·복부비만",
          levels(analysis_design$variables$pa_aerobic)[1] == "실천",
          levels(analysis_design$variables$smk3)[1] == "비흡연",
          levels(analysis_design$variables$dm_fh)[1] == "없음",
          levels(analysis_design$variables$dr_month)[1] == "월간음주 아님",
          levels(analysis_design$variables$ho_incm)[1] == "상",
          levels(analysis_design$variables$edu)[1] == "대졸 이상")
```

모든 범주형 X의 회귀 기준을 모형 적합 전에 확정했다. 가족력·음주·소득·교육의 기준은 논문과 구분한 팀 선택이다. 네 비만 유형과 Y 세 범주, 같은 3,968명 선정 기준은 유지한다. 신체활동 결측에 대한 추가 민감도 분석은 하지 않고 한계에 기록하며, 기존 연령 탑코딩 민감도 분석은 유지한다. 근거와 해석 범위는 [확정 기준](docs/analysis_sample_policy.md)을 따른다.

## 2주차: 조은 기본 특성·사회경제 기초분석

1주차 확정 기준은 [최종 변수정의서](docs/variable_dictionary.md)와 [분석대상 기준](docs/analysis_sample_policy.md)을 따른다. 만 35세 이상·완전사례 동일표본이며 영양조사는 사용하지 않는다. 아래의 기존 19세 이상 설계 예시는 구현 참고용으로 남긴다.

```r
source("R/check_week2_basic.R", encoding = "UTF-8")
result <- run_week2_basic()
View(result$table1)
```

집계 결과는 `reports/week2_basic/local/`에 저장된다. 검토용 고정 결과는 [2주차 보고서](reports/week2_basic/README.md)에 있다. 범주형은 비가중 n과 Y 집단 내부의 가중 %, 나이는 가중 평균과 평균의 표준오차(SE)를 구분한다. 포함·제외 집단 비교도 함께 산출한다. `result$analysis_design`에는 개인별 자료가 있으므로 업로드하지 않는다. 실행 전후 기존 survey 옵션을 복구한다.

실제 자료 검증은 `source("tests/test_week2_basic.R", encoding = "UTF-8")`로 실행한다.

## 처음 준비

1. 각자 GitHub 저장소를 내려받고 `SeoulGwaCheonan.Rproj`를 RStudio로 연다. 프로젝트가 작업 폴더를 저장소 루트로 설정한다.
2. 공식 절차로 내려받은 `HN24_ALL(SAS).zip`을 `data/raw/`에 둔다. 기존 `data/` 위치도 읽을 수 있다.
3. 콘솔에서 다음을 실행한다.

```r
source("setup.R", encoding = "UTF-8")
```

`haven`과 `survey`가 없으면 설치하고, 설치 버전과 세션 정보를 `reports/survey_design/local/`에 기록한다. 설치에는 인터넷이 필요할 수 있다.

확인한 환경은 R 4.6.1, haven 2.5.5, survey 4.5이다. R 자체의 설치는 별도로 필요하다. 패키지 버전을 강제로 고정하는 잠금 파일은 아직 도입하지 않았으므로 팀원별 실행 기록을 비교해야 한다. 현재 환경에 없는 버전을 사용했다고 주장하지 않는다.

프로젝트 설정은 이전 `.RData` 자동 복원과 세션 자동 저장을 끄고 UTF-8을 사용한다.

## 데이터 표만 열기

`open_data.R`을 열어 전체 실행한 뒤 ZIP을 선택한다. `hn24`가 생성되고 RStudio에서 표로 열린다.

## 복합표본 설계 준비

```r
source("R/check_survey_design.R", encoding = "UTF-8")
```

- `knhanes_design`: 전체 2024 건강설문·검진 자료의 설계객체
- `age19_reference_example_design`: 전체 설계에서 `subset()`으로 고른 19세 이상 참고 객체
- `reports/survey_design/local/`: 각자 실행한 최신 집계표·환경 기록. Git 추적에서 제외된다.
- `reports/survey_design/`의 커밋된 보고서는 검토용 고정 스냅숏이며, 스크립트가 덮어쓰지 않는다.

19세 기준은 하위집단 분석 구현을 확인하는 예시다. 임신·공복·검사 유효성·결측 등 최종 분석대상 기준은 아직 확정하거나 적용하지 않았다.

모형에 쓸 파생변수는 원자료 전체 행을 유지한 상태에서 생성하고, 그 자료로 전체 설계를 만든 뒤 팀이 확정한 분석영역을 `subset()`으로 선택한다. 각자 먼저 완전사례나 성인만 남긴 자료로 새 설계를 만드는 방식은 공통 절차로 사용하지 않는다.

```r
# 하위집단 선택 방식 예시 — 최종 분석대상 정의가 아님
adult_reference_example <- subset(knhanes_design, !is.na(age) & age >= 19)
```

가중치·층·집락·연도·개인 ID 문제가 있으면 함수가 멈추므로 원인을 검토한다. 자동으로 대상자를 삭제하거나 가중치를 임의로 바꾸지 않는다. 분석에 따라 단일 조사구나 분산추정 오류가 발생하면 원인과 처리 방법을 문서화해 합의한다.

최종 회귀분석 스크립트에도 분석 시작 시 아래 설정을 명시한다. 단일 조사구 처리 방식 변경이 필요하면 근거를 남기고 팀이 합의한다.

```r
options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
```

`check_survey_design.R`은 이 설정을 검증 동안만 적용하고 원래 설정으로 복구하므로, 최종 분석 코드에서 다시 명시해야 한다. `domain_psu_audit.csv`는 subset 이후 각 층에 관측된 조사구 수와 원설계 조사구 수를 구분해 기록한다. 하위집단 관측 조사구가 1개인 것과 원설계의 단일 조사구 층은 다르며, 이 수만으로 표준오차 처리 옵션을 자동 변경하지 않는다.

기본 변수 확인(PR #8)을 머지한 뒤에는 다음도 실행할 수 있다.

```r
source("R/check_basic_variables.R", encoding = "UTF-8")
```

## 코드 검증

공식 원시자료를 로컬에 준비한 뒤 `source("tests/test_model_references.R", encoding = "UTF-8")`를 실행하면 최종 8개 기준·대비행렬·복합표본 설계 및 공통표본 유지 여부를 확인한다.

```r
source("tests/test_survey_design.R", encoding = "UTF-8")
```

또는 프로젝트 루트에서 `Rscript tests/test_survey_design.R`로 실행한다. 이 검증은 합성 예제만 사용한다. 실제 파일 검증은 `R/check_survey_design.R`에서 수행한다.

실행 산출물이 스냅숏을 덮어쓰지 않는지 확인하려면 원시자료를 준비한 뒤 `source("tests/test_local_outputs.R", encoding = "UTF-8")`를 실행한다.

## 협업·공유

- 모든 전처리·분석 코드는 R로 작성하고, 변경은 브랜치에서 PR로 제출한다.
- 원본 ZIP, SAS 데이터, 개인별 파생자료, 설계객체는 공개 저장소에 올리지 않는다. 공유 대상은 코드·변수정의·집계 보고서다.
- 원시자료는 각자 확보한다. 모든 패키지·코드가 준비된 뒤에는 자료 읽기·설계 생성에 인터넷이 필요하지 않다.
- 자료나 사용 변수를 바꾸면 가중치 적합성을 다시 검토한다. 현재 확정 모형은 건강설문·검진 변수 조합이며 영양자료 가중치나 다년도 통합가중치는 적용하지 않는다.
- 지금의 보고서는 실행환경과 설계 점검 결과다. 회귀분석과 연구 결론은 팀 기준을 통합한 다음 진행한다.

## 최종 모형 검토 상태

현재 순서형 주 분석·다항 보조 비교는 예비 분석의 역할이다. **최종 분석방법·결론은 부분 비례오즈 검토 후 확정**하며, 채택 기준과 담당 변경 제안은 [검토 상태 문서](docs/week3_model_review_status.md)에 구분했다. 부분 비례오즈를 구현·검증했거나 최종 모형을 확정한 상태가 아니다.
