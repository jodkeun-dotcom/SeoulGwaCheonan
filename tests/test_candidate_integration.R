# #32: 실제 원자료·고정 집계 재현 및 표본 감소 계산의 독립 점검.
local({
  source("R/merge_candidate_reviews.R",encoding="UTF-8")
  m<-rbind(c(0,0,8),c(0,9,0),c(1,9,NA),c(0,NA,0),c(NA,NA,NA))
  stopifnot(identical(health_family(m),c("없음","모름","있음",NA_character_,NA_character_)))
  toy<-list(a=c(1,NA,1,NA),b=c(1,NA,NA,1))
  z<-candidate_sample_flow(c("a","b"),toy,rep(TRUE,4),"toy")
  zr<-candidate_sample_flow(c("b","a"),toy,rep(TRUE,4),"toy")
  stopifnot(z$summary$n_excluded==3L,z$summary$sum_individual_missing==4L,
    z$summary$overlapping_missing_counts==1L,identical(z$keep,zr$keep))
  # 작은 칸뿐 아니라 알려진 분모의 보완 인원과 비율, 다른 범위의 같은 후보도 가린다.
  toy_public<-candidate_mask_block(data.frame(id=c("a","a"),n_valid=c(3965,5000),n_missing=c(3,15),pct=c(.076,.3)),
    "id","a",c("n_valid","n_missing"),"pct")
  stopifnot(all(toy_public$n_valid=="*"),identical(toy_public$n_missing,c("<5","*")),all(toy_public$pct=="*"),
    candidate_unknown_code("EC_wht_23")==999,!9 %in% candidate_unknown_code("EC_wht_23"))
  # 참조 스냅숏의 해시를 확인한 뒤 읽는다.
  manifest<-read.csv("references/candidate_review/source_manifest.csv",fileEncoding="UTF-8",stringsAsFactors=FALSE)
  stopifnot(all(file.exists(manifest$snapshot)),identical(unname(tools::md5sum(manifest$snapshot)),manifest$md5))
  dh<-tempfile("health_");di<-tempfile("integration_")
  on.exit(unlink(c(dh,di),recursive=TRUE),add=TRUE)
  h<-check_candidates_health(out_dir=dh)
  z<-merge_candidate_reviews(out_dir=di)
  for(root in c("candidates_health","candidate_integration")) {
    dest<-if(root=="candidates_health") dh else di
    for(f in list.files(file.path("reports",root),pattern="[.]csv$")) {
      a<-read.csv(file.path(dest,f),fileEncoding="UTF-8",check.names=FALSE)
      b<-read.csv(file.path("reports",root,f),fileEncoding="UTF-8",check.names=FALSE)
      stopifnot(isTRUE(all.equal(a,b,tolerance=1e-10,check.attributes=FALSE)))
    }
  }
  stopifnot(nrow(h$info)==29L,nrow(z$catalog)==76L,length(unique(z$catalog$candidate))==74L,
    nrow(z$duplicates)==2L,all(z$duplicates$n_value_disagree==0),all(z$duplicates$n_missing_pattern_difference==0))
  p<-h$profile
  stopifnot(all(p$n_scope==p$n_eligible+p$n_ineligible+p$n_eligibility_unknown),
    all(p$n_eligible==p$n_valid+p$n_missing))
  raw<-read_knhanes_2024();a<-make_analysis_data(raw)
  # 회귀용 유효값은 유지하고 대상 제한 표의 모름 코드만 정확히 바꿨는지 원자료와 대조한다.
  wh<-as.numeric(raw$EC_wht_23)
  for(k in names(z$scopes)) {
    row<-z$restrictions[z$restrictions$source_variable=="EC_wht_23" & z$restrictions$scope==k,]
    stopifnot(row$n_unknown==sum(z$scopes[[k]] & wh %in% 999))
  }
  # 12시간 공복 조건을 충족하지 않은 사람을 분석대상 분모에 섞지 않는다.
  stopifnot(!any(h$values$HE_HTG$eligible & (is.na(raw$HE_fst)|raw$HE_fst<12)),
    !any(h$values$mt_nontrt$eligible & !raw$M_2_yr %in% 1:2),
    identical(h$values$dm_fh$x,as.character(a$dm_fh)),
    all(c("정상","주의혈압","고혈압 전단계","고혈압") %in% h$values$HE_HP$x))
  s<-z$scenarios
  stopifnot(s$n_remaining[s$scenario=="core_existing" & s$scope=="candidate_pool"]==3968L,
    s$n_remaining[s$scenario=="three_team_illustrative" & s$scope=="current_sample"]==3910L,
    all(s$n_remaining+s$n_excluded==s$n_start),all(s$sum_individual_missing>=s$n_excluded))
  # 공개 CSV에 실제 1~4명 칸을 남기지 않았는지 검사. 통계값·코드·쪽수 등은 인원으로 보지 않는다.
  for(root in c("candidates_health","candidate_integration")) {
    dest<-if(root=="candidates_health") dh else di
    for(f in list.files(dest,pattern="[.]csv$")) {
      pub<-read.csv(file.path(dest,f),fileEncoding="UTF-8",check.names=FALSE)
      cols<-grep("^(n$|n_|denominator$|sum_individual_missing$|overlapping_missing_counts$)",names(pub),value=TRUE)
      cols<-setdiff(cols,"n_candidate")
      for(v in cols) {
        num<-suppressWarnings(as.numeric(pub[[v]]))
        stopifnot(!any(num>0 & num<5,na.rm=TRUE))
      }
    }
  }
  stopifnot(!file.exists(file.path(di,"sequential_exclusions.csv")),
    file.exists(file.path(di,"local/sequential_exclusions.csv")))
  # 후보 전체 범위·표 사이의 보완 가림 확인.
  pub_profile<-read.csv(file.path(dh,"missingness.csv"),stringsAsFactors=FALSE)
  b<-h$public$blocked
  for(v in c("n_eligible","n_valid","n_missing"))
    stopifnot(all(pub_profile[[v]][pub_profile$candidate %in% b] %in% c("0","<5","*")))
  pub_cov<-read.csv(file.path(di,"coverage_by_candidate.csv"),stringsAsFactors=FALSE)
  stopifnot(all(pub_cov$n_available[pub_cov$candidate %in% z$blocked] %in% c("0","<5","*")))
  ps<-z$public_scenarios
  small_scenarios<-candidate_scenario_blocks(z$scenarios)
  stopifnot(all(ps$n_remaining[ps$scenario %in% small_scenarios] %in% c("0","<5","*")))
  for(k in unique(ps$scope)) {
    remain<-suppressWarnings(as.numeric(ps$n_remaining[ps$scope==k]))
    dif<-abs(outer(remain,remain,`-`))
    stopifnot(!any(dif>0 & dif<5,na.rm=TRUE))
  }
  cat("PASS: 가족력·기존 규칙, 결측 겹침·제외순서, 참조 해시, 공개 CSV 11개 재현, 3분모, 중복 원변수, 대상 제한, 근로시간 999 코드, 소수 인원·보완 가림, 단계별 제외 로컬 보관\n")
})
