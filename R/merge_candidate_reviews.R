# #32 후보표 통합: PR35·36 코드 스냅숏의 정의를 사용한다. 회귀·변수선택 없음.
# 두 PR이 수정되면 references/candidate_review/ 스냅숏과 source_manifest.csv를 갱신하고 재검증한다.
source("R/check_candidates_health.R",encoding="UTF-8")

load_team_candidates <- function(raw,a) {
  home <- "references/candidate_review"
  manifest<-read.csv(file.path(home,"source_manifest.csv"),fileEncoding="UTF-8",stringsAsFactors=FALSE)
  stopifnot(all(file.exists(manifest$snapshot)),
    identical(unname(tools::md5sum(manifest$snapshot)),manifest$md5))
  see <- new.env(parent=globalenv())
  source(file.path(home,"pr35/R/check_candidate_demographic.R"),local=see,encoding="UTF-8")
  sm <- read.csv(file.path(home,"pr35/reports/candidate_demographic/candidate_list.csv"),fileEncoding="UTF-8",stringsAsFactors=FALSE)
  # 연속값은 정의 범위 안, 범주형은 명시된 유효코드만 사용한다. 비해당을 자동 재범주화하지 않음.
  se_values<-see$candidate_codes
  for(id in names(se_values)) {
    s<-se_values[[id]];x<-as.numeric(raw[[id]])
    ok<-if(identical(s$type,"continuous")) !is.na(x)&x>=min(s$valid)&x<=max(s$valid) else x %in% as.numeric(names(s$valid))
    x[!ok]<-NA;se_values[[id]]<-x
  }
  mi<-new.env(parent=globalenv())
  source(file.path(home,"pr36/R/check_candidates_lifestyle.R"),local=mi,encoding="UTF-8")
  # 공개 함수는 집계만 반환한다. 마지막 반환식에 메모리 후보값만 추가하며 생성·집계 코드는 변경하지 않는다.
  f<-mi$check_candidates_lifestyle
  last<-body(f)[[length(body(f))]]
  stopifnot(grepl("invisible\\(list\\(info",paste(deparse(last),collapse="")))
  body(f)[[length(body(f))]]<-quote(invisible(list(info=info_out,missing=miss,
    categorical=dist_cat,continuous=dist_con,values=cand,status=status)))
  dest<-tempfile("lifestyle_review_");on.exit(unlink(dest,recursive=TRUE),add=TRUE)
  m<-f(out_dir=dest)
  list(seeun=list(info=sm,values=se_values),
       minseo=list(info=m$info,values=lapply(m$values,`[[`,"x"),status=m$status))
}

candidate_sample_flow <- function(keys,values,start,stage) {
  keys<-unique(keys);stopifnot(all(keys %in% names(values)),!anyNA(start))
  keep<-start;out<-list()
  for(j in seq_along(keys)) {
    k<-keys[j];ok<-!is.na(values[[k]])
    before<-sum(keep);keep<-keep & ok
    out[[j]]<-data.frame(step=j,candidate=k,n_before=before,n_new_excluded=before-sum(keep),n_remaining=sum(keep))
  }
  marginal<-vapply(keys,function(k) sum(start & is.na(values[[k]])),integer(1))
  list(flow=do.call(rbind,out),keep=keep,summary=data.frame(scenario=stage,n_candidate=length(keys),
    n_start=sum(start),n_remaining=sum(keep),n_excluded=sum(start)-sum(keep),
    sum_individual_missing=sum(marginal),overlapping_missing_counts=sum(marginal)-(sum(start)-sum(keep))))
}

merge_candidate_reviews <- function(zip_path=NULL,out_dir="reports/candidate_integration/local") {
  raw<-if(is.null(zip_path)) read_knhanes_2024() else read_knhanes_2024(zip_path)
  a<-make_analysis_data(raw);h<-build_health_candidates(raw,a);teams<-load_team_candidates(raw,a)
  hi<-health_candidate_specs()
  catalog<-rbind(
    do.call(rbind,lapply(hi,function(s) data.frame(owner="조은",candidate=s$id,meaning=s$label,
      source_variables=paste(s$raw,collapse=" | "),target=s$target,reason=s$reason,
      source=s$source,decision=s$status,notes=s$caution))),
    with(teams$seeun$info,data.frame(owner="세은",candidate=variable,meaning=meaning,source_variables=variable,
      target=survey_target,reason=reason,source=paste("PR35 candidate_list.csv;",evidence),
      decision=proposal,notes=overlap_caution)),
    with(teams$minseo$info,data.frame(owner="민서",candidate=candidate,meaning=meaning,source_variables=source_variable,
      target=survey_target,reason=reason_source,source=paste("PR36; 지침서",guide_page),decision="팀 검토 필요",notes=overlap_caution)))
  # 원 PR 표는 그대로 보존하고 교차검토의 정의 보완을 별도 기록한다.
  catalog$review_correction<-""
  catalog$review_correction[catalog$candidate=="incm"]<-"본인 소득 아님: 가구균등화소득을 성·연령별 기준으로 분류. 47.6% 일치는 독립 개념의 증거가 아님"
  catalog$review_correction[catalog$candidate %in% c("EC_wht_23","EC_wht_5")]<-"현재 미취업과 최근 1년 미근로를 구분; 현재 미취업에도 유효 응답 가능"
  catalog$review_correction[catalog$candidate=="shs_work"]<-"직장 비해당과 모름/NA 구분. NA만으로 대상 여부 확인 불가"
  catalog$key<-paste(catalog$owner,catalog$candidate,sep=":")
  stopifnot(nrow(catalog)==76L,!anyDuplicated(catalog$key))
  values<-c(setNames(lapply(h,`[[`,"x"),paste0("조은:",names(h))),
    setNames(teams$seeun$values,paste0("세은:",names(teams$seeun$values))),
    setNames(teams$minseo$values,paste0("민서:",names(teams$minseo$values))))
  scopes<-list(age35=a$step_age,candidate_pool=a$step_obesity,current_sample=a$analysis_complete)
  coverage<-do.call(rbind,lapply(names(values),function(k) do.call(rbind,lapply(names(scopes),function(s) {
    i<-scopes[[s]]; data.frame(key=k,scope=s,denominator=sum(i),n_available=sum(!is.na(values[[k]][i])),
      n_unavailable=sum(is.na(values[[k]][i])),pct_unavailable=round(100*mean(is.na(values[[k]][i])),3))
  }))))
  # 동일 원변수/동일 후보 ID만 중복 확정. 같은 영역이라는 이유로 자동 삭제하지 않는다.
  dup<-do.call(rbind,lapply(unique(catalog$candidate[duplicated(catalog$candidate)]),function(id) {
    ks<-catalog$key[catalog$candidate==id];stopifnot(length(ks)==2L)
    # 조은 표의 한국어 범주명과 세은 표의 원코드를 같은 원코드 척도로 맞춘다.
    x<-values[[ks[1]]];y<-values[[ks[2]]]
    map<-h[[id]]$spec$codes
    if(startsWith(ks[1],"조은:")) x<-names(map)[match(x,unname(map))]
    if(startsWith(ks[2],"조은:")) y<-names(map)[match(y,unname(map))]
    both<-a$step_age & !is.na(x)&!is.na(y)
    data.frame(candidate=id,key_1=ks[1],key_2=ks[2],n_both=sum(both),
      n_missing_pattern_difference=sum(a$step_age & xor(is.na(x),is.na(y))),
      n_value_disagree=sum(as.character(x[both])!=as.character(y[both])),action="같은 원변수: 통합 시 1개로 계산")
  }))
  # 팀 후보 확정안이 아니라 표본 감소 계산용 명시적 조합. 새 시작모형 채택에 사용하지 않는다.
  base<-c("세은:age","세은:sex","세은:ho_incm","세은:edu","조은:dm_fh","민서:smk3","민서:dr_month","민서:pa_aerobic")
  dem<-paste0("세은:",c("marri_2","occp","town_t","cfam","allownc","tins"))
  life<-paste0("민서:",c("pa_walk","pa_muscle","sit_hours","sleep_wk","mh_stress","phq10","mh_GAD_S","mh_counsel"))
  health<-paste0("조은:",c("hp_fh","hl_fh","DI1_dg","DI2_dg","D_1_1","BH1","M_2_yr"))
  broad<-c(base,dem,life,health)
  scenarios<-list(core_existing=base,plus_demographic=c(base,dem),plus_lifestyle=c(base,life),
    plus_health=c(base,health),three_team_illustrative=broad,
    illustrative_plus_work_smoke=c(broad,"민서:shs_work"),
    illustrative_plus_12h_lipid=c(broad,"조은:HE_HTG"),
    illustrative_plus_employment_items=c(broad,paste0("세은:",c("EC_stt_1","EC_wht_23","EC_wht_5"))))
  scenarios_notes<-c("기존 9X: 비만 유형은 candidate_pool에 고정되어 목록의 8개와 합쳐 9개",
    "인구·사회경제 제안 6개를 추가한 표본 감소 예시",
    "비해당 큰 직장흡연을 빼고 생활습관·정신건강 8개를 함께 가정한 결측 점검; 동시채택안 아님",
    "조은 우선 검토 7개를 함께 가정; 선정 확정 아님",
    "세 영역의 예시 조합; 최종 후보·필수변수·계수 수 검토 전이며 분석모형 아님",
    "직장 비해당을 제외할 때의 추가 감소; 비해당을 없음으로 바꾸지 않음",
    "12시간 공복 조건이 대상 제한으로 추가되는 효과",
    "비해당을 NA로 둘 때의 감소; 현재 미취업과 최근 1년 미근로는 다름")
  summaries<-flows<-members<-list()
  for(j in seq_along(scenarios)) {
    name<-names(scenarios)[j];ks<-scenarios[[j]]
    members[[j]]<-data.frame(scenario=name,key=ks,scenario_note=scenarios_notes[j])
    for(s in c("candidate_pool","current_sample")) {
      z<-candidate_sample_flow(ks,values,scopes[[s]],name)
      z$summary$scope<-s;z$summary$note<-scenarios_notes[j];summaries[[length(summaries)+1L]]<-z$summary
      z$flow$scenario<-name;z$flow$scope<-s;flows[[length(flows)+1L]]<-z$flow
    }
  }
  # 고용 문항 비해당을 별도 범주로 둘 경우(팀 미합의)의 비교. 응답값을 대체하지 않는다.
  alternative<-values
  for(id in c("EC_stt_1","EC_wht_23","EC_wht_5")) {
    code<-if(id=="EC_stt_1") 8 else if(id=="EC_wht_23") 888 else 88
    k<-paste0("세은:",id);x<-as.character(alternative[[k]]);x[as.numeric(raw[[id]]) %in% code]<-"구조적 비해당(별도 범주 가정)";alternative[[k]]<-x
  }
  for(s in c("candidate_pool","current_sample")) {
    z<-candidate_sample_flow(scenarios$illustrative_plus_employment_items,alternative,scopes[[s]],"employment_nonapp_as_category")
    z$summary$scope<-s;z$summary$note<-"팀 미합의 시나리오: 비해당만 별도 범주로 보존. 모름/NA는 제외. 연속 근로시간의 범주화 기준은 미확정"
    summaries[[length(summaries)+1L]]<-z$summary
  }
  restriction<-do.call(rbind,lapply(c("EC_stt_1","EC_wht_0","EC_wht_23","EC_wht_5","EC_pedu_1","BS8_2"),function(v) {
    x<-as.numeric(raw[[v]]);code<-switch(v,EC_stt_1=8,EC_wht_0=8,EC_wht_23=888,EC_wht_5=88,EC_pedu_1=88,BS8_2=8)
    do.call(rbind,lapply(names(scopes),function(s) data.frame(source_variable=v,scope=s,
      denominator=sum(scopes[[s]]),n_structural_nonapp=sum(scopes[[s]] & x %in% code),
      n_unknown=sum(scopes[[s]] & x %in% candidate_unknown_code(v)),n_raw_na=sum(scopes[[s]] & is.na(x)))))
  }))
  dir.create(out_dir,recursive=TRUE,showWarnings=FALSE)
  save<-function(x,f) write.csv(x,file.path(out_dir,f),row.names=FALSE,fileEncoding="UTF-8")
  hp<-candidate_profile(h,scopes)
  # 가족력·건강 표와 같은 가림 후보를 사용해 표 사이의 역산도 방지한다.
  hc<-do.call(rbind,lapply(names(h),function(id) {
    if(h[[id]]$spec$kind!="categorical") return(NULL)
    do.call(rbind,lapply(scopes,function(i) {
      x<-h[[id]]$x[i & h[[id]]$eligible]
      tb<-table(factor(x,levels=unname(h[[id]]$spec$codes)),useNA="always")
      data.frame(candidate=id,n=as.integer(tb))
    }))
  }))
  hp_blocked<-union(candidate_small_ids(hp,"candidate",c("n_eligible","n_ineligible","n_eligibility_unknown","n_valid","n_missing")),
    candidate_small_ids(hc,"candidate","n"))
  coverage$candidate<-sub("^[^:]+:","",coverage$key)
  blocked<-union(hp_blocked,candidate_small_ids(coverage,"candidate",c("n_available","n_unavailable")))
  public_coverage<-candidate_mask_block(coverage,"candidate",blocked,c("n_available","n_unavailable"),"pct_unavailable")
  public_restriction<-restriction
  public_restriction$n_unknown_or_NA<-restriction$n_unknown+restriction$n_raw_na
  public_restriction<-public_restriction[,setdiff(names(public_restriction),c("n_unknown","n_raw_na"))]
  rb<-candidate_small_ids(public_restriction,"source_variable",c("n_structural_nonapp","n_unknown_or_NA"))
  public_restriction<-candidate_mask_block(public_restriction,"source_variable",rb,c("n_structural_nonapp","n_unknown_or_NA"))
  summaries<-do.call(rbind,summaries);flows<-do.call(rbind,flows)
  sc_counts<-c("n_remaining","n_excluded","sum_individual_missing","overlapping_missing_counts")
  sb<-candidate_scenario_blocks(summaries)
  public_summaries<-candidate_mask_block(summaries,"scenario",sb,sc_counts)
  public_dup<-candidate_mask_block(dup,"candidate",blocked,c("n_both","n_missing_pattern_difference","n_value_disagree"))
  save(catalog,"combined_candidate_list.csv");save(public_coverage,"coverage_by_candidate.csv");save(public_dup,"exact_duplicates.csv")
  concepts<-data.frame(
    candidates=c("tins / npins (세은·조은)","ho_incm / incm / ho_incm5 / ainc","edu / educ",
      "marri_1 / marri_2","occp / EC1_1 / EC_occp","cfam / genertn",
      "DI1_dg / HE_HP / HE_sbp / HE_dbp","DI2_dg / HE_HCHOL / HE_HTG / HE_chol / HE_HDL_st2 / HE_TG",
      "M_2_yr / mt_nontrt","dm_fh / hp_fh / hl_fh / ihd_fh / str_fh",
      "smk3 / sm_t / ecig","dr_month / dr_freq / dr_high / dr_amount / binge",
      "shs_home / shs_public / shs_work","mh_stress / phq10 / mh_GAD_S / mh_counsel",
      "pa_aerobic / pa_walk / pa_muscle / sit_hours","BH1 / BH2_61","MH1_yr / MO1_wk",
      "EC_stt_1 / EC_wht_0 / EC_wht_23 / EC_wht_5"),
    relation=c("같은 원변수 중복","같은 가구소득 원천의 다른 분류·척도","공식 재분류와 세부 학력",
      "혼인 여부와 상세 혼인상태","취업 여부와 직업 상세·재분류","1인 가구 지표는 중복; 상세 가구구성은 별개",
      "같은 혈압 영역의 진단·공식 분류·측정값","같은 지질 영역의 진단·유병지표·측정값; 서로 완전 동일 아님",
      "같은 원응답의 대체 지표; mt_nontrt는 의료 필요자만","같은 가족력 영역의 다른 질환; 완전 중복 아님",
      "구성상 중첩; 현재사용과 과거력은 차이","구성상 중첩 및 다른 음주 양상",
      "다른 노출 장소; 완전 중복 아님","같은 영역의 다른 증상·서비스 이용; 자동 중복 아님",
      "유산소·걷기·근력·좌식의 서로 다른 측면","다른 종류의 검진; 같은 행위 아님","다른 이용 형태·회상기간",
      "현재 취업·임금근로·최근 1년 근로의 대상 조건이 다름"),
    action=c("통합 시 각각 한 번만 계산",rep("개념·실제 연관성·추정 계수 부담을 공동 검토; 이 표로 자동 삭제하지 않음",17)),
    stringsAsFactors=FALSE)
  save(concepts,"concept_overlap_review.csv")
  save(public_summaries,"sample_scenarios.csv")
  # 단계별 제외는 작은 차이가 많으므로 로컬에만 두고 최종 집계만 공개한다.
  unlink(file.path(out_dir,"sequential_exclusions.csv"))
  private_dir<-file.path(out_dir,"local");dir.create(private_dir,recursive=TRUE,showWarnings=FALSE)
  private<-list(coverage_by_candidate.csv=coverage,target_restrictions.csv=restriction,
    sample_scenarios.csv=summaries,sequential_exclusions.csv=flows)
  for(f in names(private)) write.csv(private[[f]],file.path(private_dir,f),row.names=FALSE,fileEncoding="UTF-8")
  save(do.call(rbind,members),"scenario_members.csv");save(public_restriction,"target_restrictions.csv")
  message("세 사람 후보 통합: 76행, 같은 원변수 중복 2쌍, 후보 ID 74개. 최종 채택 목록 아님.")
  invisible(list(catalog=catalog,coverage=coverage,duplicates=dup,scenarios=summaries,
    restrictions=restriction,flows=flows,blocked=blocked,public_scenarios=public_summaries,
    values=values,scopes=scopes)) # 개인별 값은 저장하지 않는다.
}
