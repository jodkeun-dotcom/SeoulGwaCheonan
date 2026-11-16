# 집계 CSV만 읽어 검토용 설명서를 만든다. 회귀 적합·개인별 값 저장 없음.
report_candidate_review <- function(health_dir="reports/candidates_health",integration_dir="reports/candidate_integration") {
  read<-function(root,f) read.csv(file.path(root,f),fileEncoding="UTF-8",stringsAsFactors=FALSE,check.names=FALSE)
  md<-function(d) {
    d[]<-lapply(d,function(x) gsub("|","/",as.character(x),fixed=TRUE))
    c(paste0("| ",paste(names(d),collapse=" | ")," |"),paste0("|",paste(rep("---",ncol(d)),collapse="|"),"|"),
      apply(d,1,function(x) paste0("| ",paste(x,collapse=" | ")," |")))
  }
  info<-read(health_dir,"candidate_list.csv");p<-read(health_dir,"missingness.csv")
  p35<-p[p$scope=="age35",];p39<-p[p$scope=="current_sample",]
  j<-match(info$candidate,p35$candidate);k<-match(info$candidate,p39$candidate)
  cv<-read(integration_dir,"coverage_by_candidate.csv")
  cv<-cv[cv$scope=="current_sample",]
  extra<-cv$n_unavailable[match(paste0("조은:",info$candidate),cv$key)]
  tab<-data.frame(변수=info$candidate,의미=info$meaning,제안=info$proposed_status,
    대상35세이상=p35$n_eligible[j],대상내결측=p35$n_missing[j],대상내결측률=p35$pct_missing[j],
    기존3968명중미사용=extra,check.names=FALSE)
  writeLines(c("# 조은 후보 변수 점검: 가족력·건강상태·건강관리 (#32)","",
    "2024 건강설문·검진 자료에서 29개 항목을 검토했다. 기존 1개·우선 검토 제안 7개·대체 지표·보류·담당 간 중복이 포함된다. 29개를 모두 추가하거나 회귀에 투입한 것이 아니다. 기존 분석·모형 3 결과를 변경하지 않았다.","",
    "## 자료와 정의", "",
    "- 공식 제9기(2022-2024) 원시자료 이용지침서(255쪽, 홈페이지 게시 2025-12-30)를 대조했다. source URL과 책자/PDF 쪽수는 candidate_list.csv에 있다. PDF 쪽수는 책자보다 8 크며 범위는 양 끝 쪽수를 기록했다.",
    "- 35세 이상 5,015명, Y·비만 유형 유효 4,488명, 기존 공통표본 3,968명을 구분한다. 모든 인원·비율은 비가중 기술통계다.",
    "- 원변수명·정의·유효 범주·선정 이유·출처·조사대상·중복·주의는 candidate_list.csv에 있다. 생성 가족력 3개 원열을 독립 후보 3개로 부풀리지 않는다.",
    "- 2024 가족력은 19세 이상이다(책자 p.8 연도별 표). p.176의 일반 설문지 대상 표기보다 해당 연도 표를 우선했다. 기존 dm_fh는 공통 함수 그대로이고, 새 가족력은 있음 우선→모름→모두 0/형제 8일 때 없음으로 제안했다. 부분 NA는 임의로 없음 처리하지 않는다. 이번 원자료에는 가족력 3열 중 일부만 NA인 사례가 없었다.",
    "- 가족력 ‘모름’은 유효한 별도 범주다. 다른 범주형의 모름·무응답과 실제 NA는 결측으로 구분하며, 원자료 코드를 자동으로 유효한 응답으로 만들지 않는다.",
    "- HE_HP는 정상/주의혈압/고혈압 전단계/고혈압 4범주다. HE_HCHOL은 8시간, HE_HTG는 12시간 공복 조건을 따로 적용한다. 공복 미충족·공복시간 미상을 결측률 분모에 몰아넣지 않는다.",
    "- mt_nontrt는 M_2_yr=1,2인 의료 필요자만 해당한다. M_2_yr=3은 원응답의 유효 범주이지만 mt_nontrt의 분모에서는 비해당이다.","",
    "## 후보별 요약", "",
    "‘기존3968명중미사용’에는 결측과 대상 제한이 모두 포함된다. 결측 수·비율은 명시한 대상 분모 안에서 계산했으며 가족력 모름 범주를 결측으로 세지 않는다. 공개표는 1~4명을 <5, 역산 방지를 위한 보완 가림을 *로 표시한다. 작은 칸이 있는 후보는 모든 범위의 관련 인원·비율·통계를 함께 가렸다.","",md(tab),"",
    "## 출처와 해석 범위", "",
    "[Oh 외(2025)](https://pmc.ncbi.nlm.nih.gov/articles/PMC12530964/) Covariates의 고혈압·이상지질혈증 병력과 복합 가족력 영역을 참고했다. 질환별 가족력 분리는 우리 팀 확장 제안이다. 다른 건강관리·의료이용 항목은 직접 선행연구를 아직 확인하지 않은 탐색 제안으로 표시했다. 그 논문은 우리 후진제거의 선례가 아니다.",
    "[공식 이용지침서 목록](https://knhanes.kdca.go.kr/knhanes/dataAnlsGd/utztnGd.do)은 정의·대상의 출처이며 당뇨병과의 관련성을 입증하는 출처가 아니다. 건강상태·진단·의료이용은 당뇨병 이후 변했을 수 있어 원인·예방효과로 단정하지 않는다. 혈당·HbA1c·당뇨병 진단/치료 및 BMI·허리둘레는 새 후보에 추가하지 않았다.","",
    "## 파일과 재실행", "",
    "- missingness.csv: 3개 범위의 대상/비해당/대상 미확인/결측/유효 인원. 소수 NA·모름 세부 분해는 공개하지 않는다. 정확한 집계와 원코드별 분해는 local/에만 저장한다.",
    "- category_counts.csv: 범주별 인원·분모·비율(결측 포함); continuous_summary.csv: 유효 응답의 연속형 분포.",
    "- 반환 객체 values/a는 개인별 자료이므로 업로드하지 않는다. 생성 파일에는 집계만 있다. local/도 Git 업로드 대상에서 제외한다.","",
    "```r", "source(\"R/check_candidates_health.R\", encoding=\"UTF-8\")",
    "health <- check_candidates_health() # 기본: reports/candidates_health/local/", "```","",
    "고정 스냅숏을 의도적으로 갱신할 때만 out_dir=\"reports/candidates_health\"를 지정한다. 팀 합의 전 새 회귀분석은 실행하지 않았다."),
    file.path(health_dir,"README.md"),useBytes=TRUE)
  s<-read(integration_dir,"sample_scenarios.csv");s<-s[s$scope=="current_sample",c("scenario","n_start","n_remaining","n_excluded","sum_individual_missing")]
  writeLines(c("# 세 사람 후보표 통합·표본 감소 점검 (#32 1단계)","",
    "세은 27개·민서 20개·조은 29개 검토 항목을 합쳤다. 총 76행이며 동일 원변수 tins·npins 중복 2쌍을 합치면 후보 ID 74개다. 기존 8개 X와 대체·보류·제외 제안을 포함한 검토 목록이며, 기존 핵심 X 비만 유형은 별도로 유지한다. 74개 모두를 투입하는 모형이 아니다.","",
    "## 사용 버전과 범위", "",
    "references/candidate_review/source_manifest.csv에 고정한 PR35 01fa1e4 및 PR36 01d7dc2 수정본을 사용했다. PR 미머지 상태에서도 재현할 수 있도록 필요한 정의 코드·표만 참조 스냅숏으로 보관했다. 원 PR의 이후 변경은 자동 반영하지 않는다. 조은 후보 코드는 이번 PR의 새 제안이다.",
    "원자료 6,997행 중 35세 이상 5,015명, Y·비만 유형 유효 4,488명, 기존 완전사례 3,968명으로 나눈다. 영양조사·회귀·후진제거·유의성 선별은 추가하지 않았다.","",
    "## 중복·조사대상 점검", "",
    "- exact_duplicates.csv: tins·npins는 범주명과 원코드를 같은 척도로 맞춰 대조했으며, 35세 이상에서 응답값·결측 패턴이 모두 같다. 통합 시 각각 한 번만 센다.",
    "- concept_overlap_review.csv: 같은 원천/구성상 중복과 같은 영역의 다른 측면을 구분했다. 이 표로 후보를 자동 삭제하지 않는다. 개인소득 분위는 본인 소득이 아니라 가구균등화소득의 성·연령별 분위다.",
    "- target_restrictions.csv: 현재 취업/임금근로/최근 1년 근로/연령/직장 여부의 비해당과 모름·NA를 구분했다. 모름 코드는 변수별로 지정하며 근로시간은 999만 모름이다(9시간은 유효 응답). 공개표의 n_unknown_or_NA는 모름과 실제 NA를 합친 값이다. 현재 미취업에도 최근 1년 근로시간 응답이 있을 수 있다.",
    "- 조은 missingness.csv에는 공복시간·의료 필요자 조건으로 인한 대상 제한과 대상 여부 미확인을 별도로 기록했다. 35세 이상이라는 이유만으로 모든 변수의 대상 분모가 같지는 않다.","",
    "## 표본 감소 시나리오 (최종 후보안 아님)", "",
    "표본 감소 계산을 보여주기 위해 scenario_members.csv에 명시한 조합만 가정했다. 기존 X를 유지한 예시이므로 후보 모집단 4,488명 기준과 기존 표본 기준의 최종 잔존 인원은 같다. 비만 유형은 이미 candidate_pool 조건에 포함된다. 공개표는 1~4명을 <5, 보완 가림을 *로 표시하며 작은 제외 수를 잔존 인원·결측 합에서 역산하지 못하도록 같은 시나리오의 두 범위를 함께 가렸다.","",md(s),"",
    "예시 결합 조합은 기존 3,968명에서 3,910명으로 58명 감소한다. 후보별 결측을 더하면 65이지만, 중복된 결측을 한 사람씩만 제외하면 58명이다. 이 결과는 새 최종 분석표본 확정이 아니다.",
    "직장 간접흡연 추가 시 2,462명, 12시간 공복 지질 지표 추가 시 3,548명으로 줄어든다. 고용 문항 시나리오는 다른 시나리오와의 작은 잔존 인원 차이가 역산되지 않도록 보완 가림했다. 정확한 수치는 local/에서만 확인한다. 비해당을 별도 범주로 보존하는 가정은 결측 대체가 아니며 근로시간의 실제 범주 기준도 아직 확정하지 않았다.",
    "각 조합은 동시에 넣을 과학적 근거·계수 부담을 확정한 모형이 아니라 표본 감소 점검용이다. 특히 정신건강 여러 지표 동시 가정도 채택 제안이 아니다.","",
    "## 파일", "",
    "- combined_candidate_list.csv: 통합 정의·이유·출처·조사대상·주의와 별도 교차검토 설명.",
    "- coverage_by_candidate.csv: 각 후보의 3범위 사용 가능/불가능 인원. unavailable은 비해당·모름·NA가 합쳐진 사용불가 수이며 대상 내 결측률로 읽지 않는다.",
    "- scenario_members.csv: 계산에 사용한 후보 조합. sample_scenarios.csv: 두 시작 범위의 결측 합/실제 제외/잔존 인원.",
    "- local/sequential_exclusions.csv: 작은 단계별 제외가 많아 공개하지 않는다. 순서에 따라 각 단계 귀속 수는 바뀌어도 최종 교집합은 같다. 정확한 후보별 사용 가능 수·모름/NA 분해·시나리오 집계도 local/에만 보관한다.",
    "- exact_duplicates.csv, concept_overlap_review.csv, target_restrictions.csv: 중복·대상 조건 검토.","",
    "## 재실행 및 검증", "", "```r", "source(\"R/merge_candidate_reviews.R\", encoding=\"UTF-8\")",
    "review <- merge_candidate_reviews() # 기본: reports/candidate_integration/local/",
    "source(\"tests/test_candidate_integration.R\", encoding=\"UTF-8\")", "```","",
    "Mac R 4.6.1에서 공개 CSV 11개 재현, 3범위 분모, 동일 원변수 대조, 가족력 경계 사례·기존 규칙 보존, 대상 제한, 근로시간 모름 코드, 제외 순서·결측 겹침과 소수 인원 보완 가림을 확인했다. 실제 참조 파일과 manifest를 CRLF로 바꾼 임시 복사본에서도 해시·후보 생성 결과가 같고, 내용 변경은 탐지되는지 확인했다. 실제 Windows R 재실행은 아직 하지 않았다. 코드와 실제 출력은 code_and_results.txt에 있다. 개인별 후보값·ID·모형객체와 local/의 상세 집계는 Git에 올리지 않는다.","",
    "재현 비교는 tests/helpers/candidate_csv_comparison.R를 사용한다. 평균·표준편차·분위수·비율 열은 가림 표시와 섞여 문자형으로 읽혀도 숫자 셀끼리 절대 허용오차 1e-10으로 비교한다. 인원·코드·범주·가림 표시·결측 위치·표 구조는 정확히 같아야 한다. Windows에서 보고된 소수점 끝자리 차이 사례는 통과하고, 허용범위 초과·인원 변경·가림 변경·NA 변경은 실패하는 회귀 검사를 추가했다. 이 수정본의 실제 Windows 재확인은 팀 리뷰에서 별도로 받는다.","",
    "고정 집계를 의도적으로 갱신할 때만 out_dir=\"reports/candidate_integration\"를 지정한다. 보고서 갱신은 report_candidate_review()를 호출한다. 최종 후보·코딩·필수 유지·교란 기준·후진제거 규칙·새 공통표본은 docs/candidate_joint_decisions.md와 #32 2단계에서 공동 확정해야 한다."),file.path(integration_dir,"README.md"),useBytes=TRUE)
  invisible(TRUE)
}
