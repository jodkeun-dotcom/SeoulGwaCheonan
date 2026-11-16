# 공개 CSV의 가림 표시는 그대로 비교하고, 통계값 열의 숫자 셀에만 절대 허용오차를 적용한다.
# 인원·코드·범주·키·열 이름·결측 위치는 정확히 같아야 한다.
candidate_assert_csv_equal <- function(actual,expected,label="CSV",tolerance=1e-10) {
  stopifnot(is.data.frame(actual),is.data.frame(expected),length(tolerance)==1L,
    is.finite(tolerance),tolerance>=0)
  if(!identical(names(actual),names(expected)) || !identical(dim(actual),dim(expected)))
    stop(label,": 열 이름 또는 표 크기 불일치",call.=FALSE)
  numeric_statistics<-c("mean","sd","min","p5","p25","median","p75","p95","max",
    "pct","pct_missing","pct_unavailable")
  for(v in names(expected)) {
    a<-as.character(actual[[v]]);b<-as.character(expected[[v]])
    if(!identical(is.na(a),is.na(b))) stop(label," / ",v,": 결측 위치 불일치",call.=FALSE)
    present<-!is.na(a);equal<-rep(TRUE,length(a))
    if(v %in% numeric_statistics) {
      na<-suppressWarnings(as.numeric(a));nb<-suppressWarnings(as.numeric(b))
      numbers<-present & is.finite(na) & is.finite(nb)
      equal[numbers]<-abs(na[numbers]-nb[numbers])<=tolerance
      tokens<-present & !numbers
      equal[tokens]<-a[tokens]==b[tokens]
    } else equal[present]<-a[present]==b[present]
    if(any(!equal)) stop(label," / ",v,": 값 불일치(행 ",which(!equal)[1],")",call.=FALSE)
  }
  invisible(TRUE)
}
