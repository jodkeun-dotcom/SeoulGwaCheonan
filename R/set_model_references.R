# 3주차 모형 준비: 확정한 기준만 적용한다. 논문과 세부 정의가 다른 항목은 문서에 구분한다.
source("R/set_obesity_reference.R", encoding = "UTF-8")
set_model_references <- function(data) {
  if (!"sex" %in% names(data) || !is.factor(data$sex) || is.ordered(data$sex) ||
      !setequal(levels(data$sex), c("남자", "여자"))) {
    stop("공통 생성 함수로 만든 남자/여자 sex factor가 필요합니다.", call. = FALSE)
  }
  out <- set_obesity_reference(data)
  specs <- list(sex = c("남자", "여자"), pa_aerobic = c("실천", "미실천"),
    smk3 = c("비흡연", "과거흡연", "현재흡연"))
  for (v in names(specs)) {
    if (!v %in% names(data) || !is.factor(data[[v]]) || is.ordered(data[[v]]) ||
        !setequal(levels(data[[v]]), specs[[v]])) {
      stop("공통 생성 함수의 범주를 확인하세요: ", v, call. = FALSE)
    }
    out[[v]] <- stats::relevel(data[[v]], ref = specs[[v]][1])
    contrasts(out[[v]]) <- stats::contr.treatment(levels(out[[v]]), base = 1)
    stopifnot(identical(as.character(out[[v]]), as.character(data[[v]])),
      identical(is.na(out[[v]]), is.na(data[[v]])))
  }
  out
}
