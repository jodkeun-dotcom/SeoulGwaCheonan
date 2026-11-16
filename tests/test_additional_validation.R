# 실제 새 표본 재현과, 독립적인 가중 보조회귀에 의한 VIF 계산 검증.
local({
  source("R/run_additional_validation.R", encoding = "UTF-8")
  toy <- data.frame(x = sin(1:120), z = cos((1:120) / 3), g = factor(rep(1:3, 40)))
  w <- seq(1, 2, length.out = 120)
  v <- additional_gvif(~x + z + g, toy, w)
  aux <- lm(x ~ z + g, data = toy, weights = w)
  independent_vif <- 1 / (1 - summary(aux)$r.squared)
  stopifnot(abs(v$GVIF[v$variable == "x"] - independent_vif) < 1e-10)
  scaled <- toy; scaled$x <- toy$x * 60
  vv <- additional_gvif(~x + z + g, scaled, w)
  stopifnot(isTRUE(all.equal(v$GVIF, vv$GVIF, tolerance = 1e-10)))
  before <- options()[c("survey.lonely.psu", "survey.adjust.domain.lonely")]
  dest <- tempfile("additional_validation_"); dir.create(dest)
  on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  r <- run_additional_validation(dest)
  stopifnot(identical(options()[names(before)], before))
  for (f in paste0(names(r$tables), ".csv")) {
    a <- read.csv(file.path(dest, f), fileEncoding = "UTF-8", check.names = FALSE)
    b <- read.csv(file.path("reports/additional_validation", f), fileEncoding = "UTF-8", check.names = FALSE)
    stopifnot(isTRUE(all.equal(a, b, tolerance = 1e-6, check.attributes = FALSE)))
  }
  cmp <- r$tables$model_comparison
  stopifnot(all(cmp$n == 3914L), all(cmp$numerical_checks_pass),
    setequal(cmp$slopes, c(19L, 37L)), setequal(cmp$denominator_df, c(124L, 142L)),
    nrow(r$tables$obesity_OR) == 6L, all(r$tables$restart_stability$pass))
  diag <- r$tables$proportional_odds_diagnostic
  joint <- diag[diag$test == "remaining_joint", ]
  stopifnot(joint$numerator_df[joint$model == "start19"] == 33L,
    joint$denominator_df[joint$model == "start19"] == 90L,
    joint$numerator_df[joint$model == "original_model3"] == 15L,
    joint$denominator_df[joint$model == "original_model3"] == 126L)
  p <- r$tables$standardized_probabilities
  stopifnot(nrow(p) == 24L, all(p$probability >= 0 & p$probability <= 1),
    all(p$lower <= p$probability & p$probability <= p$upper),
    all(abs(aggregate(probability ~ model + obesity_type, p, sum)$probability - 1) < 1e-10))
  for (f in c("obesity_OR.png", "adjusted_probabilities.png"))
    stopifnot(file.exists(file.path(dest, f)), file.size(file.path(dest, f)) > 1000)
  cat("PASS: 실제 새 표본·진단 자유도·OR/확률 CSV 재현, 재시작·확률 유효성, 가중 VIF 독립 계산·척도 불변\n")
})
