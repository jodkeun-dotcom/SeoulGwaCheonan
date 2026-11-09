# 3주차 모형 준비: 현재 확정한 비만 유형·성별 기준만 적용한다.
source("R/set_obesity_reference.R", encoding = "UTF-8")
set_model_references <- function(data) {
  if (!"sex" %in% names(data) || !is.factor(data$sex) || is.ordered(data$sex) ||
      !setequal(levels(data$sex), c("남자", "여자"))) {
    stop("공통 생성 함수로 만든 남자/여자 sex factor가 필요합니다.", call. = FALSE)
  }
  out <- set_obesity_reference(data)
  out$sex <- stats::relevel(data$sex, ref = "남자")
  contrasts(out$sex) <- stats::contr.treatment(levels(out$sex), base = 1)
  stopifnot(identical(as.character(out$sex), as.character(data$sex)),
    identical(is.na(out$sex), is.na(data$sex)))
  out
}
