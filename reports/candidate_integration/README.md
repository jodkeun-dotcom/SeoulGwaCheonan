# 세 사람 후보표 통합·표본 감소 점검 (#32 1단계)

세은 27개·민서 20개·조은 29개 검토 항목을 합쳤다. 총 76행이며 동일 원변수 tins·npins 중복 2쌍을 합치면 후보 ID 74개다. 기존 8개 X와 대체·보류·제외 제안을 포함한 검토 목록이며, 기존 핵심 X 비만 유형은 별도로 유지한다. 74개 모두를 투입하는 모형이 아니다.

## 사용 버전과 범위

references/candidate_review/source_manifest.csv에 고정한 PR35 01fa1e4 및 PR36 01d7dc2 수정본을 사용했다. PR 미머지 상태에서도 재현할 수 있도록 필요한 정의 코드·표만 참조 스냅숏으로 보관했다. 원 PR의 이후 변경은 자동 반영하지 않는다. 조은 후보 코드는 이번 PR의 새 제안이다.
원자료 6,997행 중 35세 이상 5,015명, Y·비만 유형 유효 4,488명, 기존 완전사례 3,968명으로 나눈다. 영양조사·회귀·후진제거·유의성 선별은 추가하지 않았다.

## 중복·조사대상 점검

- exact_duplicates.csv: tins·npins는 범주명과 원코드를 같은 척도로 맞춰 대조했으며, 35세 이상에서 응답값·결측 패턴이 모두 같다. 통합 시 각각 한 번만 센다.
- concept_overlap_review.csv: 같은 원천/구성상 중복과 같은 영역의 다른 측면을 구분했다. 이 표로 후보를 자동 삭제하지 않는다. 개인소득 분위는 본인 소득이 아니라 가구균등화소득의 성·연령별 분위다.
- target_restrictions.csv: 현재 취업/임금근로/최근 1년 근로/연령/직장 여부의 비해당과 모름·NA를 구분했다. 모름 코드는 변수별로 지정하며 근로시간은 999만 모름이다(9시간은 유효 응답). 공개표의 n_unknown_or_NA는 모름과 실제 NA를 합친 값이다. 현재 미취업에도 최근 1년 근로시간 응답이 있을 수 있다.
- 조은 missingness.csv에는 공복시간·의료 필요자 조건으로 인한 대상 제한과 대상 여부 미확인을 별도로 기록했다. 35세 이상이라는 이유만으로 모든 변수의 대상 분모가 같지는 않다.

## 표본 감소 시나리오 (최종 후보안 아님)

표본 감소 계산을 보여주기 위해 scenario_members.csv에 명시한 조합만 가정했다. 기존 X를 유지한 예시이므로 후보 모집단 4,488명 기준과 기존 표본 기준의 최종 잔존 인원은 같다. 비만 유형은 이미 candidate_pool 조건에 포함된다. 공개표는 1~4명을 <5, 보완 가림을 *로 표시하며 작은 제외 수를 잔존 인원·결측 합에서 역산하지 못하도록 같은 시나리오의 두 범위를 함께 가렸다.

| scenario | n_start | n_remaining | n_excluded | sum_individual_missing |
|---|---|---|---|---|
| core_existing | 3968 | 3968 | 0 | 0 |
| plus_demographic | 3968 | 3961 | 7 | 7 |
| plus_lifestyle | 3968 | * | * | * |
| plus_health | 3968 | * | <5 | <5 |
| three_team_illustrative | 3968 | 3910 | 58 | 65 |
| illustrative_plus_work_smoke | 3968 | 2462 | 1506 | 1553 |
| illustrative_plus_12h_lipid | 3968 | 3548 | 420 | 430 |
| illustrative_plus_employment_items | 3968 | * | * | * |
| employment_nonapp_as_category | 3968 | * | * | * |

예시 결합 조합은 기존 3,968명에서 3,910명으로 58명 감소한다. 후보별 결측을 더하면 65이지만, 중복된 결측을 한 사람씩만 제외하면 58명이다. 이 결과는 새 최종 분석표본 확정이 아니다.
직장 간접흡연 추가 시 2,462명, 12시간 공복 지질 지표 추가 시 3,548명으로 줄어든다. 고용 문항 시나리오는 다른 시나리오와의 작은 잔존 인원 차이가 역산되지 않도록 보완 가림했다. 정확한 수치는 local/에서만 확인한다. 비해당을 별도 범주로 보존하는 가정은 결측 대체가 아니며 근로시간의 실제 범주 기준도 아직 확정하지 않았다.
각 조합은 동시에 넣을 과학적 근거·계수 부담을 확정한 모형이 아니라 표본 감소 점검용이다. 특히 정신건강 여러 지표 동시 가정도 채택 제안이 아니다.

## 파일

- combined_candidate_list.csv: 통합 정의·이유·출처·조사대상·주의와 별도 교차검토 설명.
- coverage_by_candidate.csv: 각 후보의 3범위 사용 가능/불가능 인원. unavailable은 비해당·모름·NA가 합쳐진 사용불가 수이며 대상 내 결측률로 읽지 않는다.
- scenario_members.csv: 계산에 사용한 후보 조합. sample_scenarios.csv: 두 시작 범위의 결측 합/실제 제외/잔존 인원.
- local/sequential_exclusions.csv: 작은 단계별 제외가 많아 공개하지 않는다. 순서에 따라 각 단계 귀속 수는 바뀌어도 최종 교집합은 같다. 정확한 후보별 사용 가능 수·모름/NA 분해·시나리오 집계도 local/에만 보관한다.
- exact_duplicates.csv, concept_overlap_review.csv, target_restrictions.csv: 중복·대상 조건 검토.

## 재실행 및 검증

```r
source("R/merge_candidate_reviews.R", encoding="UTF-8")
review <- merge_candidate_reviews() # 기본: reports/candidate_integration/local/
source("tests/test_candidate_integration.R", encoding="UTF-8")
```

Mac R 4.6.1에서 공개 CSV 11개 재현, 3범위 분모, 동일 원변수 대조, 가족력 경계 사례·기존 규칙 보존, 대상 제한, 근로시간 모름 코드, 제외 순서·결측 겹침과 소수 인원 보완 가림을 확인했다. 실제 참조 파일과 manifest를 CRLF로 바꾼 임시 복사본에서도 해시·후보 생성 결과가 같고, 내용 변경은 탐지되는지 확인했다. 실제 Windows R 재실행은 아직 하지 않았다. 코드와 실제 출력은 code_and_results.txt에 있다. 개인별 후보값·ID·모형객체와 local/의 상세 집계는 Git에 올리지 않는다.

재현 비교는 tests/helpers/candidate_csv_comparison.R를 사용한다. 평균·표준편차·분위수·비율 열은 가림 표시와 섞여 문자형으로 읽혀도 숫자 셀끼리 절대 허용오차 1e-10으로 비교한다. 인원·코드·범주·가림 표시·결측 위치·표 구조는 정확히 같아야 한다. Windows에서 보고된 소수점 끝자리 차이 사례는 통과하고, 허용범위 초과·인원 변경·가림 변경·NA 변경은 실패하는 회귀 검사를 추가했다. 이 수정본의 실제 Windows 재확인은 팀 리뷰에서 별도로 받는다.

고정 집계를 의도적으로 갱신할 때만 out_dir="reports/candidate_integration"를 지정한다. 보고서 갱신은 report_candidate_review()를 호출한다. 최종 후보·코딩·필수 유지·교란 기준·후진제거 규칙·새 공통표본은 docs/candidate_joint_decisions.md와 #32 2단계에서 공동 확정해야 한다.
