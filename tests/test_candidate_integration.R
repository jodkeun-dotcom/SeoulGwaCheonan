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
  # 12시간 공복 조건을 충족하지 않은 사람을 분석대상 분모에 섞지 않는다.
  stopifnot(!any(h$values$HE_HTG$eligible & (is.na(raw$HE_fst)|raw$HE_fst<12)),
    !any(h$values$mt_nontrt$eligible & !raw$M_2_yr %in% 1:2),
    identical(h$values$dm_fh$x,as.character(a$dm_fh)),
    all(c("정상","주의혈압","고혈압 전단계","고혈압") %in% h$values$HE_HP$x))
  s<-z$scenarios
  stopifnot(s$n_remaining[s$scenario=="core_existing" & s$scope=="candidate_pool"]==3968L,
    s$n_remaining[s$scenario=="three_team_illustrative" & s$scope=="current_sample"]==3910L,
    all(s$n_remaining+s$n_excluded==s$n_start),all(s$sum_individual_missing>=s$n_excluded))
  cat("PASS: 가족력 경계 사례, 결측 겹침·제외순서, 참조 해시, 집계 CSV 12개 재현, 3분모, 동일 변수 중복, 대상 제한, 기존 가족력 보존\n")
})
