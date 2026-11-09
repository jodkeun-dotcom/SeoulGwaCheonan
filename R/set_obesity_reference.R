# 모형 준비용. 분류·표본 선정 후, 전체 설계를 만들기 전에 호출한다.
# 원래 유형 생성 코드(1=둘 다 아님, 2=복부비만만, 3=BMI만, 4=둘 다)는 그대로 두고
# 모형에 쓸 factor의 기준 수준만 김주희·오현숙(2023)의 복부비만 단독군으로 맞춘다.
set_obesity_reference <- function(data) {
  expected <- c("BMI 비만 아님·복부비만 아님", "BMI 비만 아님·복부비만",
    "BMI 비만·복부비만 아님", "BMI 비만·복부비만")
  if (!"obesity_type" %in% names(data) || !is.factor(data$obesity_type) ||
      is.ordered(data$obesity_type) || !setequal(levels(data$obesity_type), expected)) {
    stop("공통 생성 함수로 만든 4범주 obesity_type이 필요합니다.", call. = FALSE)
  }
  out <- data
  out$obesity_type <- stats::relevel(data$obesity_type, ref = expected[2L])
  # 전역 contrasts 옵션과 무관하게 복부비만 단독군에 대한 treatment 비교를 명시한다.
  contrasts(out$obesity_type) <- stats::contr.treatment(levels(out$obesity_type), base = 1)
  stopifnot(identical(as.character(data$obesity_type), as.character(out$obesity_type)),
    identical(is.na(data$obesity_type), is.na(out$obesity_type)))
  out
}
