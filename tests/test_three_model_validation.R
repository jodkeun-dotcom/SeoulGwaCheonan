# 실제 원자료를 이용한 독립 재현과 커밋된 집계 결과 대조.
local({
  source("R/run_three_model_validation.R", encoding = "UTF-8")
  before <- options()[c("survey.lonely.psu", "survey.adjust.domain.lonely")]
  dest <- tempfile(); on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  r <- run_three_model_validation(out_dir = dest)
  stopifnot(identical(options()[names(before)], before))
  rd <- function(p) read.csv(p, fileEncoding = "UTF-8", check.names = FALSE)
  for (nm in names(r$tables)) {
    f <- paste0(nm, ".csv")
    stopifnot(isTRUE(all.equal(rd(file.path(dest, f)), rd(file.path("reports/three_model_validation", f)),
      tolerance = 1e-6, check.attributes = FALSE)))
  }
  m <- r$tables$model_comparison; audit <- r$tables$stage_cross_review
  stopifnot(identical(m$model, c("start19", "reduced7", "original_model3")), all(m$n == 3914L),
    identical(as.integer(m$slopes), c(37L, 15L, 19L)), identical(as.integer(m$denominator_df), c(124L, 146L, 142L)),
    m$stop_type[m$model == "reduced7"] == "normal_end", all(m$numerical_checks_pass),
    nrow(audit) == 13L, all(audit$cross_review_pass), all(audit$n == 3914L),
    all(audit$denominator_df == 161 - audit$slopes), all(r$tables$restart_stability$pass),
    nrow(r$tables$obesity_OR) == 9L, nrow(r$tables$reduced_model_OR) == 15L)
  p <- r$tables$standardized_probabilities
  stopifnot(nrow(p) == 36L, all(is.finite(p$probability)), all(p$lower >= 0 & p$upper <= 1),
    all(p$lower <= p$probability & p$probability <= p$upper),
    all(abs(aggregate(probability ~ model + obesity_type, p, sum)$probability - 1) < 1e-10))
  d <- subset(r$tables$proportional_odds_diagnostic, model == "reduced7" & test == "remaining_joint")
  stopifnot(d$numerator_df == 11, d$denominator_df == 134,
    abs(d$p - 0.4414418) < 1e-7)
  for (f in list.files(dest, pattern = "[.](csv|md)$", full.names = TRUE))
    stopifnot(!any(readBin(f, "raw", file.info(f)$size) == as.raw(13)))
  for (f in c("three_model_OR.png", "three_model_probabilities.png"))
    stopifnot(file.info(file.path(dest, f))$size > 1000)
  # 고정 입력 스냅샷의 변경은 재적합 전에 거부한다.
  bad <- tempfile(); dir.create(bad); on.exit(unlink(bad, recursive = TRUE), add = TRUE)
  dir.create(file.path(bad, "source_pr49"))
  file.copy(list.files("reports/three_model_validation/source_pr49", full.names = TRUE), file.path(bad, "source_pr49"))
  file.copy("reports/three_model_validation/input_provenance.csv", bad)
  cat("\n", file = file.path(bad, "source_pr49/summary.csv"), append = TRUE)
  err <- tryCatch({ run_three_model_validation(out_dir = file.path(bad, "out"),
    input_dir = file.path(bad, "source_pr49")); FALSE }, error = function(e) TRUE)
  stopifnot(err)
  message("세 모형 검증 PASS: 13개 단계 재적합·7개 변수 결과 대조·세 모형 재시작/확률·CSV 재현·입력 변조 감지")
})
