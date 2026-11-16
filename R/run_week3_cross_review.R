# 기존 분석을 바꾸지 않고 모형 3/통합 결과의 출처와 산술·연결 관계를 재검증한다.
run_week3_cross_review <- function(out_dir = "reports/week3_cross_review/local") {
  baseline_path <- "reports/week3_cross_review/source_baseline.csv"
  base <- read.csv(baseline_path, stringsAsFactors=FALSE)
  dir.create(out_dir, recursive=TRUE, showWarnings=FALSE)
  checks <- data.frame(check=character(), max_error=numeric(), tolerance=numeric(), status=character())
  check <- function(label, condition, error=0, tolerance=0) {
    if (!isTRUE(condition)) stop("추가 점검 실패: ",label)
    checks <<- rbind(checks,data.frame(check=label,max_error=error,tolerance=tolerance,status="PASS"))
  }
  git_hash <- function(p) {
    h <- system2("git",c("hash-object",shQuote(p)),stdout=TRUE)
    if(length(h)!=1L || !grepl("^[0-9a-f]{40}$",h)) stop("Git 해시 확인 실패: ",p)
    h
  }
  actual <- vapply(base$path,git_hash,character(1))
  check("병합된 분석/통합 원본 88개 Git blob 일치",nrow(base)==88L && identical(unname(actual),base$expected_git_blob_sha))
  before <- tools::md5sum(base$path)
  # 전체 원시자료 재실행 검사 로그를 저장한다. 출력을 집계 이외 개인별 자료로 확장하지 않는다.
  con <- file(file.path(out_dir,"validation_log.txt"),open="wt",encoding="UTF-8")
  sink(con); sink(con,type="message")
  tryCatch({
    source("tests/test_week3_model3_ppo.R",local=new.env(parent=globalenv()),encoding="UTF-8")
    source("tests/test_week3_final.R",local=new.env(parent=globalenv()),encoding="UTF-8")
  },finally={sink(type="message");sink();close(con)})
  check("원시자료 모형 3 및 최종 통합 검증 전체 실행",TRUE)
  read <- function(p) read.csv(p,check.names=FALSE,stringsAsFactors=FALSE)
  allor <- read("reports/week3_final/all_odds_ratios.csv")
  source1 <- read("reports/week3_model1/integration_svy_vglm_or.csv")
  source1$model <- "model1_po"
  source23 <- read("reports/week3_model3_ppo/odds_ratios.csv")
  source23 <- source23[source23$model %in% c("model2_ppo","model3_ppo"),]
  joined <- rbind(source1[,names(allor)],source23[,names(allor)])
  key <- function(d) paste(d$model,d$coefficient,sep="|")
  check("통합 OR 37개 행·모형별 5/13/19 계수·중복 없음",
    nrow(allor)==37L && !anyDuplicated(key(allor)) &&
    identical(as.integer(table(factor(allor$model,levels=c("model1_po","model2_ppo","model3_ppo")))),c(5L,13L,19L)))
  idx <- match(key(allor),key(joined))
  check("통합 OR와 모형별 원본 계수·SE·CI·p 일치",!anyNA(idx) &&
    isTRUE(all.equal(allor,joined[idx,],tolerance=1e-12,check.attributes=FALSE)))
  expected_df <- c(model1_po=156,model2_ppo=148,model3_ppo=142)
  check("각 계수의 유한 추론 자유도",all(allor$denominator_df==expected_df[allor$model]))
  crit <- qt(.975,allor$denominator_df)
  reconstructed <- cbind(OR=exp(allor$estimate),lower=exp(allor$estimate-crit*allor$SE),
    upper=exp(allor$estimate+crit*allor$SE),p=2*pt(-abs(allor$estimate/allor$SE),allor$denominator_df))
  err <- max(abs(as.matrix(allor[,colnames(reconstructed)])-reconstructed))
  check("37계수 OR·양측 t p값·95% CI 독립 산술 재계산",err<1e-12,err,1e-12)
  cmp <- read("reports/week3_final/model_comparison.csv")
  add <- read("reports/week3_final/added_block_wald.csv")
  for(d in list(cmp,add)) {
    e <- max(abs(d$p-pf(d$F,d$numerator_df,d$denominator_df,lower.tail=FALSE)))
    check(if(nrow(d)==3L) "모형별 전체 비만 유형 F검정 p값" else "추가 블록 8/6df F검정 p값",e<1e-12,e,1e-12)
  }
  check("공통 N=3968·설계 df=161·기울기 수 5/13/19",
    all(cmp$n==3968L) && identical(cmp$slopes,c(5L,13L,19L)) && all(cmp$slopes+cmp$denominator_df==161L))
  check("두 추가 블록의 분자 자유도 8·6",identical(add$numerator_df,c(8L,6L)))
  ob <- read("reports/week3_final/obesity_odds_ratios.csv")
  oi <- match(key(ob),key(allor))
  check("그래프용 비만 유형 9행과 전체 OR 일치",nrow(ob)==9L && !anyNA(oi) &&
    isTRUE(all.equal(ob[,names(allor)],allor[oi,],tolerance=1e-12,check.attributes=FALSE)))
  # 두 자리 표시는 원 계산값에 직접 적용한다. 경계 설명 세 자리와 혼동하지 않는다.
  b <- ob[ob$model=="model3_ppo" & ob$group=="둘 다 비만",]
  check("경계 OR 직접 반올림: 1.34 (0.99–1.80)",
    identical(sprintf("%.2f (%.2f–%.2f)",b$OR,b$lower,b$upper),"1.34 (0.99–1.80)"))
  prob <- read("reports/week3_final/model3_probabilities.csv")
  sourceprob <- read("reports/week3_model3_ppo/standardized_probabilities.csv")
  sourceprob <- sourceprob[sourceprob$model=="model3_ppo",]
  pi <- match(paste(prob$obesity_type,prob$stage),paste(sourceprob$obesity_type,sourceprob$stage))
  check("최종 모형 3 확률·SE·CI 12행 원본 일치",nrow(prob)==12L && !anyNA(pi) &&
    isTRUE(all.equal(prob[,names(sourceprob)],sourceprob[pi,],tolerance=1e-12,check.attributes=FALSE)))
  sums <- aggregate(probability~obesity_type,prob,sum)$probability
  check("유형별 세 단계 확률 합 1",max(abs(sums-1))<1e-10,max(abs(sums-1)),1e-10)
  check("확률·CI 유효 범위",all(prob$lower>0 & prob$lower<prob$probability & prob$upper>prob$probability & prob$upper<1))
  fam <- allor[grepl("^dm_fh",allor$coefficient),]
  check("가족력 있음·모름만 모형 2/3에서 경계별 표시",nrow(fam)==8L &&
    all(grepl(":(1|2)$",fam$coefficient)) && !any(grepl(":(1|2)$",allor$coefficient[!grepl("^dm_fh",allor$coefficient)])))
  diag <- read("reports/week3_model3_ppo/proportional_odds_diagnostic.csv")
  fh <- read("reports/week3_model3_ppo/family_boundary_wald.csv")
  check("경계별 진단 126df와 적합 PPO 보조검정 142df 구분",
    all(diag$denominator_df==126) && fh$denominator_df==142 && diag$numerator_df[2]==15L)
  check("검증 전후 원본 88개 불변",identical(before,tools::md5sum(base$path)))
  write.csv(checks,file.path(out_dir,"checks.csv"),row.names=FALSE,fileEncoding="UTF-8")
  write.csv(data.frame(package=c("R","survey","VGAM","svyVGAM"),version=c(as.character(getRversion()),
    vapply(c("survey","VGAM","svyVGAM"),function(p)as.character(utils::packageVersion(p)),character(1)))),
    file.path(out_dir,"package_versions.csv"),row.names=FALSE)
  message(nrow(checks),"개 추가 점검 PASS. 기존 분석·그림·집계 원본 불변: ",out_dir)
  invisible(checks)
}
