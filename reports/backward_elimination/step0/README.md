# 후진제거 0단계: 시작 모형 적합·안정성·정식 비례오즈 진단 (#32 3단계, 민서)

확정 기준 #40 3절 "시작 모형(0단계)에서 먼저 할 일" 1–4번만 실행한 결과다. **후진제거 1단계(변수 단위 검정·제거)는 실행하지 않았고 변수 단위 제거 검정값도 계산하지 않았다.** 0단계 결과를 조은의 독립 진단과 대조하고 팀이 확인한 뒤 1단계를 시작한다.

**0단계 결과: 시작 모형 4절 점검 통과, 가족력 외 나머지 제약 공동 진단에서 위반 신호 없음(p > 0.05). p > 0.05는 가정 충족의 증명이 아니다(3주차 진단 기준 §4). 1단계는 조은 독립 진단과 대조하고 팀이 확인한 뒤 시작한다.**

## 요약 (`step0_summary.csv`)

| 항목 | 값 |
|---|---|
| 표본 | 3,914 |
| 실제 설계 자유도 | 161 |
| 시작 모형 기울기 수 | 37 |
| 주 모형 분모 자유도 | 124 |
| 4절 점검(PR #44 코드) | 통과 |
| 진단 모형 rank | 72 |
| 진단 모형 분모 자유도 | 90 |
| 적합 경고 수 | 0 |
| 나머지 제약 공동 진단 p | 0.229 |
| 가족력 외 위반 신호(p ≤ 0.05 또는 경고) | 없음 |
| 0단계 결과 | step0_passed_await_team_check |
| 1단계 이후 | 실행 안 함(조은 진단 대조·팀 확인 후) |

- 4절 점검(rank·수렴·분리 신호·추정 안정성·추론 자유도)은 [시작 모형 점검](../../start_model_check/README.md)(PR #44)의 `check_start_model()`을 그대로 다시 실행해 통과를 확인했다.

## 정식 비례오즈 진단 (`po_diagnostic.csv`)

3주차 진단 기준 §2–§3과 같은 방법이다. 전체 6,997명에서 개인별로 `Y > 정상`, `Y = 당뇨병` 두 행을 만들고 원래 층·PSU·가중치를 공유한 설계에서 3,914명을 고른 뒤, `svyglm(y_high ~ threshold * (X 19개), quasibinomial)`을 적합해 경계×X 상호작용을 설계 기반 공동 Wald F로 검정했다. 분모 자유도는 진단 설계 `degf` − (`rank` − 1)이다.

| 검정 | 역할 | F | 분자 df | 분모 df | p |
|---|---|---:|---:|---:|---:|
| family | protocol: family relaxation | 17.63 |  2 |  90 | < 0.001 |
| remaining_joint | protocol: remaining constraints with free family | 1.22 | 33 |  90 | 0.229 |
| all | original overall diagnostic | 2.55 | 35 |  90 | < 0.001 |
| family_boundary_difference_in_fitted_PPO | supplementary | 15.92 |  2 | 124 | < 0.001 |

- `family`: 가족력 두 대비의 경계 차이(완화 필요성). `remaining_joint`: 가족력 차이를 허용한 상태에서 나머지 기울기가 두 경계에서 같은지(0단계 판정에 쓰는 검정). `all`: 원래 전체 진단(참고).
- `family_boundary_difference_in_fitted_PPO`: 적합된 부분 비례오즈 모형 안의 가족력 경계별 계수 차이(보조, 주 모형 분모 df 사용).
- 판정 경계는 α = 0.05(참고 경계, 3주차 진단 기준 §4). 나머지 제약 공동 진단 p ≤ 0.05 또는 적합 경고가 있으면 위반 신호로 보고 멈춘다.

### 변수별 경계 차이 (탐색용)

나머지 공동 진단의 원인을 살피는 탐색 자료다. 개별 비유의 결과를 모아 가정 충족을 주장하지 않고, 이 표로 구조를 바꾸지 않는다.

| 변수 | 역할 | F | 분자 df | 분모 df | p |
|---|---|---:|---:|---:|---:|
| obesity_type | exploratory only | 1.69 | 3 | 90 | 0.174 |
| age | exploratory only | 0.30 | 1 | 90 | 0.587 |
| sex | exploratory only | 0.69 | 1 | 90 | 0.407 |
| ho_incm | exploratory only | 0.29 | 3 | 90 | 0.834 |
| edu | exploratory only | 0.24 | 3 | 90 | 0.866 |
| marri | exploratory only | 1.35 | 3 | 90 | 0.264 |
| alone | exploratory only | 2.73 | 1 | 90 | 0.102 |
| occp | exploratory only | 0.58 | 6 | 90 | 0.747 |
| town | exploratory only | 0.36 | 1 | 90 | 0.549 |
| allownc | exploratory only | 0.28 | 1 | 90 | 0.598 |
| smk3 | exploratory only | 0.36 | 2 | 90 | 0.697 |
| dr_high | exploratory only | 0.00 | 1 | 90 | 0.993 |
| pa_aerobic | exploratory only | 0.69 | 1 | 90 | 0.408 |
| pa_muscle | exploratory only | 0.24 | 1 | 90 | 0.627 |
| sit_hours | exploratory only | 0.02 | 1 | 90 | 0.878 |
| sleep | exploratory only | 0.82 | 2 | 90 | 0.443 |
| mh_stress | exploratory only | 1.37 | 1 | 90 | 0.245 |
| phq10 | exploratory only | 0.26 | 1 | 90 | 0.615 |

## 시작 모형 비만 유형 OR 고정 기록 (`start_obesity_or.csv`)

#41 누적 변화율의 기준값(시작 모형)이다. CSV에는 반올림 전 log OR을 보존한다. 기준군은 BMI 비만 아님·복부비만(복부비만 단독군). 95% CI는 t(분모 df) 기준.

| 대비 | OR | 95% CI | 분모 df |
|---|---:|---|---:|
| obesity_typeBMI 비만 아님·복부비만 아님 | 0.46 | 0.36–0.60 | 124 |
| obesity_typeBMI 비만·복부비만 아님 | 0.67 | 0.47–0.96 | 124 |
| obesity_typeBMI 비만·복부비만 | 1.34 | 0.99–1.80 | 124 |

이 OR은 19개 후보를 모두 넣은 시작 모형 값이며 최종 결과가 아니다. 선택 과정을 보정한 확증적 결과로 해석하지 않는다.

적합 경고: 없음.

## 다음 단계

1. 조은의 시작 모형 정식 비례오즈 진단과 이 표(`po_diagnostic.csv`)를 대조한다.
2. 팀이 0단계 결과를 확인하면 #40 3절 1단계부터 후진제거를 실행한다(변수 단위 검정, 최대 p 후보, #41 `effect_change_decision()`).

## 재실행

```r
source("R/run_backward_step0.R", encoding = "UTF-8")
run_backward_step0()
source("tests/test_backward_step0.R", encoding = "UTF-8")
```

원시자료·모형 객체·개인별 예측값은 저장하지 않는다. 인원은 3,914명 전체만 쓴다.
