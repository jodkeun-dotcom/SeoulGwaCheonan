# reports/lecture6_minseo/README.md의 인용 수치를 커밋된 집계 CSV와 대조한다. 원자료·회귀 없음.
local({
  rd <- function(p) utils::read.csv(p, fileEncoding = "UTF-8", check.names = FALSE)
  near <- function(x, target, digits) isTRUE(round(x, digits) == target)
  sig <- function(x, target, digits = 2) isTRUE(signif(x, digits) == target)

  po <- rd("reports/week3_model3_ppo/proportional_odds_diagnostic.csv")
  g <- function(t) po[po$test == t, ]
  stopifnot(
    near(g("family")$F, 17.94, 2), g("family")$numerator_df == 2, g("family")$denominator_df == 126,
    sig(g("family")$p, 1.4e-07),
    near(g("remaining_joint")$F, 1.27, 2), g("remaining_joint")$numerator_df == 15,
    near(g("remaining_joint")$p, 0.228, 3),
    near(g("all")$F, 3.50, 2), g("all")$numerator_df == 17, sig(g("all")$p, 2.4e-05),
    near(g("obesity_type")$F, 2.16, 2), g("obesity_type")$denominator_df == 126,
    near(g("obesity_type")$p, 0.096, 3))

  mc <- rd("reports/week3_model3_ppo/model_comparison.csv")
  m <- function(t) mc[mc$test == t, ]
  stopifnot(
    near(m("model3_obesity_overall")$F, 68.45, 2), m("model3_obesity_overall")$denominator_df == 142,
    sig(m("model3_obesity_overall")$p, 1.9e-27),
    near(m("model2_to_model3_add_income_education")$F, 3.91, 2),
    near(m("model2_to_model3_add_income_education")$p, 0.0012, 4),
    near(m("model3_income_adjusted_for_education")$p, 0.562, 3),
    near(m("model3_education_adjusted_for_income")$p, 0.00037, 5))

  or <- rd("reports/week3_model3_ppo/odds_ratios.csv")
  o <- function(model, coef) or[or$model == model & or$coefficient == coef, ]
  chk <- function(r, est, lo, hi) near(r$OR, est, 2) && near(r$lower, lo, 2) && near(r$upper, hi, 2)
  stopifnot(
    chk(o("model3_ppo", "dm_fh있음:1"), 1.97, 1.66, 2.34),
    chk(o("model3_ppo", "dm_fh있음:2"), 3.49, 2.86, 4.27),
    chk(o("model3_ppo", "dm_fh모름:1"), 1.09, 0.75, 1.57),
    chk(o("model3_ppo", "dm_fh모름:2"), 1.70, 1.06, 2.74),
    chk(o("model3_po_supplementary", "dm_fh있음"), 2.43, 2.07, 2.84),
    all(o("model3_ppo", "dm_fh있음:1")$denominator_df == 142))

  fb <- rd("reports/week3_model3_ppo/family_boundary_wald.csv")
  stopifnot(nrow(fb) == 1, near(fb$F, 16.18, 2), fb$denominator_df == 142, sig(fb$p, 4.7e-07))

  tm <- rd("reports/three_model_validation/proportional_odds_diagnostic.csv")
  t3 <- function(model, test) tm[tm$model == model & tm$test == test, ]
  expect <- data.frame(
    model = c("start19", "reduced7", "original_model3"),
    fam_F = c(17.63, 17.70, 18.17), fam_den = c(90, 134, 126), fam_p = c(3.5e-07, 1.5e-07, 1.2e-07),
    rem_F = c(1.22, 1.01, 1.26), rem_num = c(33, 11, 15), rem_p = c(0.229, 0.441, 0.238))
  for (i in seq_len(nrow(expect))) {
    e <- expect[i, ]
    f <- t3(e$model, "family_relaxation"); r <- t3(e$model, "remaining_joint")
    stopifnot(near(f$F, e$fam_F, 2), f$denominator_df == e$fam_den, sig(f$p, e$fam_p),
      near(r$F, e$rem_F, 2), r$numerator_df == e$rem_num, near(r$p, e$rem_p, 3))
  }
  mc3 <- rd("reports/three_model_validation/model_comparison.csv")
  stopifnot(identical(as.integer(mc3$slopes), c(37L, 15L, 19L)),
    identical(as.integer(mc3$denominator_df), c(124L, 146L, 142L)), all(mc3$n == 3914L))

  # 모형 3 공통 기울기 17개(가족력 포함) = 비만 3·나이 1·성별 1·가족력 2·신체활동 1·흡연 2·음주 1·소득 3·교육 3
  # = X 15 + F 2, PPO는 F가 경계별로 +2
  stopifnot(sum(c(3, 1, 1, 2, 1, 2, 1, 3, 3)) == 17, 17 - 2 == 15, 161 - (17 + 2) == 142, 161 - (2 * 17 + 2 - 1) == 126)

  f <- "reports/lecture6_minseo/README.md"
  txt <- readLines(f, encoding = "UTF-8", warn = FALSE)
  raw <- readBin(f, "raw", file.info(f)$size)
  prose <- gsub("`[^`]*`", "", txt)  # 인라인 코드의 R 공식(~)은 제외하고 본문 범위 표기만 검사
  stopifnot(!any(raw == as.raw(13)), !any(grepl("~", prose, fixed = TRUE)))
  message("6장 민서 정리 인용 수치 대조 PASS: 모형 3 진단·효과 검정·가족력 OR·3,914명 세 모형")
})
