# 조은 #32: 건강상태·가족력·의료이용 후보 점검. 회귀·선별을 실행하지 않는다.
# 원자료 전체 행을 유지하며 집계표만 저장한다. 기본 출력은 고정 보고서와 분리한다.
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
source("R/read_knhanes_2024.R", encoding = "UTF-8")
source("R/make_analysis_data.R", encoding = "UTF-8")
source("R/candidate_publication.R", encoding = "UTF-8")

health_candidate_specs <- function() {
  guide <- "https://knhanes.kdca.go.kr/knhanes/dataAnlsGd/utztnGd.do"
  paper <- "https://pmc.ncbi.nlm.nih.gov/articles/PMC12530964/"
  specs <- list()
  add <- function(id, label, raw, page, target, codes = NULL, kind = "categorical",
                  status = "탐색 보류", group = id, reason = "팀 탐색 제안; 관련 선행연구 추가 확인 필요",
                  caution = "횡단면 자료로 시간 순서·인과효과를 확인할 수 없음", source = guide,
                  transform = "raw", fast = 0, eligibility = "all") {
    specs[[id]] <<- list(id = id, label = label, raw = raw, page = page, target = target,
      codes = codes, kind = kind, status = status, group = group, reason = reason,
      caution = caution, source = source, transform = transform, fast = fast, eligibility = eligibility)
  }
  fam <- c(DM = "당뇨병", HP = "고혈압", HL = "이상지질혈증", IHD = "허혈성심장질환", STR = "뇌졸중")
  for (z in names(fam)) {
    id <- if (z == "DM") "dm_fh" else paste0(tolower(z), "_fh")
    add(id, paste(fam[z], "가족력"), paste0("HE_", z, "fh", 1:3), "8,175-176", "2024년 19세 이상",
      c(`0` = "없음", `1` = "있음", `9` = "모름"), status = if(z == "DM") "기존" else if(z %in% c("HP", "HL")) "우선 검토 제안" else "탐색 보류",
      group = "family_history", transform = if(z == "DM") "existing_family" else "family",
      reason = if(z == "STR") "가족의 심뇌혈관질환 배경을 탐색하는 팀 제안; P3 가족력 정의에 뇌졸중은 포함되지 않음" else "P3 Covariates의 만성질환 가족력 영역 참고; 질환별 분리는 우리 팀의 확장 제안",
      caution = "P3는 여러 질환을 합친 가족력이며 질환별 독립 투입의 근거는 아님. 9는 모름 범주 유지. 부모·형제 3열을 변수 3개로 세지 않음",
      source = paste(guide, paper, sep = " | "))
  }
  diag <- c(DI1_dg = "고혈압 의사진단", DI2_dg = "이상지질혈증 의사진단", DN1_dg = "콩팥병 의사진단",
            DI3_dg = "뇌졸중 의사진단", DI4_dg = "심근경색증 또는 협심증 의사진단")
  pages <- c("102", "103", "106", "107", "108")
  for (j in seq_along(diag)) {
    id <- names(diag)[j]; direct <- j <= 2
    add(id, diag[j], id, pages[j], "성인 19세 이상(소아·청소년 비해당)", c(`0` = "없음", `1` = "있음"),
      status = if(direct) "우선 검토 제안" else "탐색 보류", group = c("blood_pressure", "lipid", "kidney", "stroke", "ihd")[j],
      reason = if(direct) "P3 Covariates에서 고혈압·이상지질혈증 병력을 보정함; 우리 3단계 Y로의 확장은 팀 제안" else "동반 질환 탐색 제안; 원인으로 해석할 수 없어 주 후보 채택 보류",
      caution = if(direct) "검진 혈압·지질 지표와 중복. 진단·치료 이후 측정값 변화 및 시간 순서 주의" else "당뇨병 이후 발생했을 가능성·희소 범주·모름 응답 확인 필요",
      source = if(direct) paste(guide,paper,sep=" | ") else guide)
  }
  add("D_1_1", "주관적 건강상태", "D_1_1", "101", "1세 이상", setNames(c("매우 좋음","좋음","보통","나쁨","매우 나쁨"),1:5),
      status="우선 검토 제안", reason="건강상태의 포괄적 차이를 탐색하는 팀 제안; 직접 선행연구 근거 추가 확인",
      caution="당뇨병 진단의 결과일 수 있어 원인·예방효과로 해석하지 않음")
  add("D_2_1", "최근 2주 불편감", "D_2_1", "101", "1세 이상", c(`1`="있음",`2`="없음"))
  add("LQ4_00", "활동제한 여부", "LQ4_00", "122", "19세 이상", c(`1`="있음",`2`="없음"),
      caution="활동제한과 신체활동은 다른 개념이나 관련될 수 있음; 질병의 결과일 수 있음")
  for (z in c("BH1", "BH2_61")) add(z, if(z=="BH1") "최근 2년 건강검진" else "최근 2년 암검진",z,"121","19세 이상",
    c(`1`="받음",`2`="받지 않음"),status=if(z=="BH1") "우선 검토 제안" else "탐색 보류",group="screening",
    reason="검진·건강관리 이용 차이를 탐색하는 팀 제안; 직접 선행연구 근거 추가 확인",
    caution="진단기회·의료접근성 및 질병 이후 이용 변화와 관련될 수 있음")
  add("M_2_yr", "최근 1년 미충족 의료 경험", "M_2_yr", "118", "1세 이상",
    c(`1`="필요했으나 받지 못함",`2`="받지 못한 적 없음",`3`="진료 필요 없었음"),status="우선 검토 제안",group="unmet_care",
    reason="의료접근성 차이를 탐색하는 팀 제안; 직접 선행연구 근거 추가 확인",
    caution="3은 유효 응답이며 결측 또는 2로 자동 합치지 않음; mt_nontrt와 대체 지표")
  add("mt_nontrt", "필요 의료 미충족(공식 생성)", "mt_nontrt", "118", "1세 이상 중 의료 필요자(M_2_yr=1,2)",
    c(`0`="미충족 없음",`1`="미충족 있음"),status="대체 지표",group="unmet_care",eligibility="needed_care",
    caution="M_2_yr=3은 구조적 비해당. 분모를 의료 필요자로 제한하므로 주 후보와 동시 투입하지 않음")
  for(z in c("MH1_yr","MO1_wk")) add(z,if(z=="MH1_yr") "최근 1년 입원" else "최근 2주 외래 이용",z,"133","1세 이상",
    c(`1`="있음",`2`="없음"),group="healthcare_use",caution="질병의 결과로 이용이 증가할 수 있음. 입원·외래는 서로 다른 이용 형태")
  add("tins","건강보험 종류","tins","99","가구원 전체(가구조사 대표응답)",c(`10`="지역",`20`="직장",`30`="의료급여"),
    status="다른 담당과 중복",group="insurance",caution="세은 PR35와 같은 원변수. 99는 미가입·모름·무응답의 혼합 코드이며 단순 미가입 범주로 해석하지 않음")
  add("npins","민간의료보험 가입","npins","99","가구원 전체(가구조사 대표응답)",c(`1`="가입",`2`="미가입"),
    status="다른 담당과 중복",group="insurance",caution="세은 PR35와 같은 원변수. 진단 이후 가입 변화 가능성")
  add("HE_HP","고혈압 전단계 구분","HE_HP","178","공식 성인 19세 이상 지표",setNames(c("정상","주의혈압","고혈압 전단계","고혈압"),1:4),
    status="대체 지표",group="blood_pressure",caution="4범주이며 3을 고혈압으로 코딩하면 안 됨. DI1_dg·수축기·이완기 혈압과 중복 검토")
  for(z in c("HE_sbp","HE_dbp")) add(z,if(z=="HE_sbp") "수축기혈압(mmHg)" else "이완기혈압(mmHg)",z,"177","6세 이상",
    kind="continuous",status="대체 지표",group="blood_pressure",caution="2·3차 측정 평균. 혈압 지표·진단 이력과 중복 및 치료 영향 검토")
  for(z in c("HE_HCHOL","HE_HTG")) add(z,if(z=="HE_HCHOL") "고콜레스테롤혈증" else "고중성지방혈증",z,"180",
    if(z=="HE_HCHOL") "19세 이상·8시간 이상 공복" else "19세 이상·12시간 이상 공복",c(`0`="없음",`1`="있음"),
    status="대체 지표",group="lipid",fast=if(z=="HE_HCHOL") 8 else 12,
    caution="공식 생성 지표. 지질 연속값·진단 이력과 중복. 공복 조건 불충족은 비해당, 공복시간 미상은 대상 여부 미확인")
  for(z in c("HE_chol","HE_HDL_st2","HE_TG")) add(z,c(HE_chol="총콜레스테롤(mg/dL)",HE_HDL_st2="HDL콜레스테롤(mg/dL)",HE_TG="중성지방(mg/dL)")[z],z,"180","혈액검사 10세 이상",
    kind="continuous",status="대체 지표",group="lipid",caution="원 연속값 탐색용. 공식 유병지표·진단과 중복 검토; 공복시간 조건은 후보 확정 시 별도 합의")
  stopifnot(length(specs)==29L)
  specs
}

# 추가 가족력의 없음은 모든 원응답이 0/8일 때만 제안한다. 부분 NA를 없음으로 만들지 않는다.
health_family <- function(m) {
  stopifnot(is.matrix(m), ncol(m)==3L,
    all(is.na(m[,1:2]) | m[,1:2] %in% c(0,1,9)), all(is.na(m[,3]) | m[,3] %in% c(0,1,8,9)))
  yes <- rowSums(m==1,na.rm=TRUE)>0; unk <- rowSums(m==9,na.rm=TRUE)>0
  no <- rowSums(is.na(m))==0 & rowSums(m==0 | m==8)==3
  ifelse(yes,"있음",ifelse(unk,"모름",ifelse(no,"없음",NA_character_)))
}

build_health_candidates <- function(raw, a=make_analysis_data(raw)) {
  specs <- health_candidate_specs()
  lapply(specs, function(s) {
    stopifnot(all(s$raw %in% names(raw)))
    x <- as.numeric(raw[[s$raw[1]]]); original <- x
    eligible <- rep(TRUE,nrow(raw)); eligibility_unknown <- rep(FALSE,nrow(raw))
    if (s$fast>0) {
      f <- as.numeric(raw$HE_fst); eligibility_unknown <- is.na(f)
      eligible <- !is.na(f) & f>=s$fast
    }
    if (s$eligibility=="needed_care") {
      need <- as.numeric(raw$M_2_yr); eligible <- need %in% 1:2
      eligibility_unknown <- is.na(need) | need %in% 9
    }
    if (s$transform %in% c("existing_family","family")) {
      m <- as.matrix(raw[s$raw]); storage.mode(m)<-"numeric"
      original <- ifelse(rowSums(is.na(m))==3,NA,0)
      x <- if(s$transform=="existing_family") as.character(a$dm_fh) else health_family(m)
      unknown <- !is.na(x) & x=="모름"; notapp <- rep(FALSE,nrow(raw))
    } else if(s$kind=="categorical") {
      valid <- x %in% as.numeric(names(s$codes)); unknown <- !is.na(x) & x %in% c(9,99)
      notapp <- !is.na(x) & x %in% c(8,88)
      if(any(!is.na(x) & !valid & !unknown & !notapp)) stop("미정의 코드: ",s$id)
      x <- unname(s$codes[match(x,as.numeric(names(s$codes)))])
    } else {
      unknown<-notapp<-rep(FALSE,nrow(raw))
      stopifnot(all(is.na(x) | is.finite(x)))
    }
    x[!eligible] <- NA
    list(x=x,eligible=eligible,eligibility_unknown=eligibility_unknown,
      unknown=unknown,notapp=notapp,raw_na=is.na(original),spec=s)
  })
}

candidate_profile <- function(values, scopes) {
  do.call(rbind,lapply(names(values),function(id) {
    v<-values[[id]]
    do.call(rbind,lapply(names(scopes),function(k) {
      i<-scopes[[k]]; e<-i & v$eligible; n<-sum(e)
      valid<-sum(!is.na(v$x[e])); miss<-sum(is.na(v$x[e]))
      data.frame(candidate=id,scope=k,n_scope=sum(i),n_eligible=n,
        n_ineligible=sum(i & !v$eligible & !v$eligibility_unknown),
        n_eligibility_unknown=sum(i & v$eligibility_unknown),
        n_valid=valid,n_missing=miss,pct_missing=if(n) round(100*miss/n,3) else NA_real_,
        n_raw_na=sum(v$raw_na[e]),n_unknown_code=sum(v$unknown[e]),
        n_nonapp_code=sum(v$notapp[e]),unknown_is_valid_category=v$spec$transform %in% c("existing_family","family"))
    }))
  }))
}

check_candidates_health <- function(zip_path=NULL,out_dir="reports/candidates_health/local") {
  raw<-if(is.null(zip_path)) read_knhanes_2024() else read_knhanes_2024(zip_path)
  a<-make_analysis_data(raw); values<-build_health_candidates(raw,a)
  scopes<-list(age35=a$step_age,candidate_pool=a$step_obesity,current_sample=a$analysis_complete)
  stopifnot(sum(scopes$age35)==5015,sum(scopes$candidate_pool)==4488,sum(scopes$current_sample)==3968)
  info<-do.call(rbind,lapply(health_candidate_specs(),function(s) data.frame(
    candidate=s$id,owner="조은",meaning=s$label,source_variables=paste(s$raw,collapse=" | "),
    kind=s$kind,proposed_status=s$status,guide_book_pages=s$page,
    guide_pdf_pages=paste(as.integer(unlist(strsplit(gsub("-",",",s$page),",")))+8,collapse=","),
    survey_target=s$target,valid_categories=if(is.null(s$codes)) "연속값" else paste(names(s$codes),s$codes,sep="=",collapse="; "),
    eligibility_rule=if(s$fast>0) paste0("HE_fst>=",s$fast) else s$eligibility,
    rationale=s$reason,source=s$source,overlap_group=s$group,caution=s$caution,
    stringsAsFactors=FALSE)))
  profile<-candidate_profile(values,scopes)
  cats<-cont<-list()
  for(id in names(values)) for(k in names(scopes)) {
    v<-values[[id]]; i<-scopes[[k]] & v$eligible; x<-v$x[i]
    if(v$spec$kind=="categorical") {
      tb<-table(factor(x,levels=unname(v$spec$codes)),useNA="always")
      cats[[length(cats)+1L]]<-data.frame(candidate=id,scope=k,category=ifelse(is.na(names(tb)),"결측",names(tb)),
        n=as.integer(tb),denominator=sum(i),pct=round(100*as.integer(tb)/sum(i),3))
    } else {
      q<-quantile(x,c(0,.25,.5,.75,1),na.rm=TRUE,names=FALSE)
      cont[[length(cont)+1L]]<-data.frame(candidate=id,scope=k,n_valid=sum(!is.na(x)),mean=mean(x,na.rm=TRUE),
        sd=sd(x,na.rm=TRUE),min=q[1],p25=q[2],median=q[3],p75=q[4],max=q[5])
    }
  }
  dir.create(out_dir,recursive=TRUE,showWarnings=FALSE)
  save<-function(x,f) write.csv(x,file.path(out_dir,f),row.names=FALSE,fileEncoding="UTF-8")
  cats<-do.call(rbind,cats);cont<-do.call(rbind,cont)
  public<-health_public_tables(profile,cats,cont)
  save(info,"candidate_list.csv");save(public$profile,"missingness.csv")
  save(public$categories,"category_counts.csv");save(public$continuous,"continuous_summary.csv")
  # 정확한 집계는 local/에만 저장한다. 개인별 자료는 포함하지 않는다.
  private_dir<-file.path(out_dir,"local");dir.create(private_dir,recursive=TRUE,showWarnings=FALSE)
  for(f in c("missingness.csv","category_counts.csv","continuous_summary.csv")) {
    x<-switch(f,missingness.csv=profile,category_counts.csv=cats,continuous_summary.csv=cont)
    write.csv(x,file.path(private_dir,f),row.names=FALSE,fileEncoding="UTF-8")
  }
  stopifnot(all(profile$n_scope==profile$n_eligible+profile$n_ineligible+profile$n_eligibility_unknown),
    all(profile$n_eligible==profile$n_valid+profile$n_missing))
  message("조은 후보 29개 점검 완료: ",out_dir)
  invisible(list(info=info,profile=profile,values=values,a=a,categories=cats,continuous=cont,public=public)) # 개인별 values/a는 저장·업로드하지 않는다.
}
