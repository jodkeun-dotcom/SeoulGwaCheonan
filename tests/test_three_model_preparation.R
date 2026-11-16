# 원자료 없이 집계 CSV의 재생성·원값 보존·미제출 칸을 검사한다.
local({
  source("R/prepare_three_model_comparison.R", encoding = "UTF-8")
  dest <- tempfile("three_model_"); on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  r <- prepare_three_model_comparison(out_dir = dest)
  read <- function(p) read.csv(p, fileEncoding = "UTF-8", check.names = FALSE)
  key <- function(...) do.call(paste, c(list(...), sep = "|"))
  original_or <- read("reports/additional_validation/obesity_OR.csv")
  original_p <- read("reports/additional_validation/standardized_probabilities.csv")
  oi <- match(key(original_or$model, original_or$contrast), key(r$or$model, r$or$contrast))
  pi <- match(key(original_p$model, original_p$obesity_type, original_p$stage),
    key(r$probabilities$model, r$probabilities$obesity_type, r$probabilities$stage))
  stopifnot(!anyNA(oi), !anyNA(pi), nrow(r$comparison) == 3L,
    sum(r$or$model == "result_pending") == 3L, sum(r$probabilities$model == "result_pending") == 12L,
    all(is.na(r$comparison$n[r$comparison$model == "result_pending"])))
  for (k in c("log_OR", "SE", "OR", "lower", "upper", "denominator_df")) {
    stopifnot(identical(original_or[[k]], r$or[[k]][oi]),
      all(is.na(r$or[[k]][r$or$model == "result_pending"])))
  }
  for (k in c("probability", "SE", "lower", "upper", "denominator_df")) {
    stopifnot(identical(original_p[[k]], r$probabilities[[k]][pi]),
      all(is.na(r$probabilities[[k]][r$probabilities$model == "result_pending"])))
  }
  for (f in list.files(dest, pattern = "[.]csv$")) {
    stopifnot(identical(read(file.path(dest, f)), read(file.path("reports/three_model_preparation", f))))
  }
  for (f in list.files(dest, pattern = "[.](csv|md)$", full.names = TRUE))
    stopifnot(!any(readBin(f, "raw", file.info(f)$size) == as.raw(13)))
  stopifnot(all(file.info(file.path(dest, c("obesity_OR_ko.png", "adjusted_probabilities_ko.png")))$size > 0))
  message("세 모형 준비 재현 PASS: 원값 보존·민서 NA 행·CSV 대조·LF·그림 생성")
})
