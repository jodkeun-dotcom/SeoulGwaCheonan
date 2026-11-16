# 팀 공개 기준: 1~4명은 <5, 보완 가림은 *.
# 단순히 작은 칸만 바꾸지 않고 같은 후보/시나리오의 모든 범위에서 관련 인원·비율을 함께 가린다.
candidate_small_ids <- function(d,id,counts) {
  if(!length(counts)||!nrow(d)) return(character())
  stopifnot(all(vapply(d[counts],is.numeric,logical(1))))
  small<-Reduce(`|`,lapply(d[counts],function(x) !is.na(x)&x>0&x<5))
  unique(as.character(d[[id]][small]))
}

candidate_mask_block <- function(d,id,blocked,counts,statistics=character()) {
  rows<-as.character(d[[id]]) %in% blocked
  for(v in counts) {
    x<-d[[v]];out<-as.character(x)
    out[rows & !is.na(x) & x>0 & x<5]<-"<5"
    out[rows & !is.na(x) & x>=5]<-"*"
    d[[v]]<-out
  }
  for(v in statistics) {x<-as.character(d[[v]]);x[rows]<-"*";d[[v]]<-x}
  d
}

health_public_tables <- function(profile,categories,continuous) {
  # 소수 NA와 모름 코드의 분해값은 비공개 local 표에만 둔다. 가족력 모름은 범주표에 남는다.
  p<-profile[,setdiff(names(profile),c("n_raw_na","n_unknown_code","n_nonapp_code")),drop=FALSE]
  counts<-c("n_eligible","n_ineligible","n_eligibility_unknown","n_valid","n_missing")
  blocked<-union(candidate_small_ids(p,"candidate",counts),candidate_small_ids(categories,"candidate","n"))
  blocked<-union(blocked,candidate_small_ids(continuous,"candidate","n_valid"))
  list(
    profile=candidate_mask_block(p,"candidate",blocked,counts,"pct_missing"),
    categories=candidate_mask_block(categories,"candidate",blocked,c("n","denominator"),"pct"),
    continuous=candidate_mask_block(continuous,"candidate",blocked,"n_valid",setdiff(names(continuous),c("candidate","scope","n_valid"))),
    blocked=blocked)
}

candidate_unknown_code <- function(variable) {
  codes<-c(EC_stt_1=9,EC_wht_0=9,EC_wht_23=999,EC_wht_5=99,EC_pedu_1=99,BS8_2=9)
  if(!variable %in% names(codes)) stop("모름 코드 정의 없음: ",variable)
  unname(codes[[variable]])
}

candidate_scenario_blocks <- function(summaries) {
  counts<-c("n_remaining","n_excluded","sum_individual_missing","overlapping_missing_counts")
  blocked<-candidate_small_ids(summaries,"scenario",counts)
  # 같은 시작표본의 잔존 인원 차이가 작은 중첩 시나리오도 보완 가림한다.
  # 먼저 제시한 기본 조합을 남기고 뒤의 추가/대체 시나리오를 가린다.
  for(scope in unique(summaries$scope)) {
    d<-summaries[summaries$scope==scope,]
    for(j in seq_len(nrow(d))) if(j>1) {
      prior<-seq_len(j-1);prior<-prior[!d$scenario[prior] %in% blocked]
      delta<-abs(d$n_remaining[j]-d$n_remaining[prior])
      if(any(delta>0 & delta<5)) blocked<-union(blocked,d$scenario[j])
    }
  }
  blocked
}
