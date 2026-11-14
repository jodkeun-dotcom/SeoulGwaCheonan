# 세은 3주차: 모형 1(비만 유형 + 나이 + 성별) 적합·OR 해석·비례오즈 별도 점검.
# 2026-11-09 팀 회의 합의: 순서형(svyolr)을 현재 주 분석으로 둔다.
# 비례오즈 점검은 2026-11-11 확정한 docs/week3_ppo_diagnostic_protocol.md §2(모형 1 행)를 따른다.
# 공통표본·설계·기준 범주는 R/run_week3_model3.R(#26)과 같다. 개인별 자료는 저장하지 않는다.
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
source("R/read_knhanes_2024.R", encoding = "UTF-8")
source("R/make_analysis_data.R", encoding = "UTF-8")
source("R/set_model_references.R", encoding = "UTF-8")
source("R/make_survey_design.R", encoding = "UTF-8")

run_week3_model1 <- function(zip_path = NULL, out_dir = "reports/week3_model1/local") {
  if (!requireNamespace("survey", quietly = TRUE) || !requireNamespace("haven", quietly = TRUE))
    stop("먼저 source('setup_week3.R', encoding='UTF-8')를 실행하세요.")
  old_options <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(old_options), add = TRUE)
  if (is.null(zip_path)) {
    zip_path <- "data/raw/HN24_ALL(SAS).zip"
    if (!file.exists(zip_path)) zip_path <- "data/HN24_ALL(SAS).zip"
  }
  raw <- read_knhanes_2024(zip_path)
  a <- set_model_references(make_analysis_data(raw))
  stopifnot(levels(a$obesity_type)[1] == "BMI 비만 아님·복부비만", levels(a$sex)[1] == "남자",
            nrow(a) == 6997L, sum(a$analysis_complete) == 3968L)
  for (v in c(model_vars, "analysis_complete")) raw[[v]] <- a[[v]]
  design <- subset(make_knhanes_design(raw), analysis_complete)
  stopifnot(nrow(design$variables) == 3968L)

  warnings <- character()
  capture <- function(expr) withCallingHandlers(expr, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
  })
  f1 <- dm_stage ~ obesity_type + age + sex
  fit <- capture(survey::svyolr(f1, design, method = "logistic"))
  # 부록: 같은 모형에서 비만 유형 기준만 '둘 다 비만 아님'으로 바꾼다.
  alt_design <- update(design, obesity_type = relevel(obesity_type, "BMI 비만 아님·복부비만 아님"))
  fit_alt <- capture(survey::svyolr(f1, alt_design, method = "logistic"))

  or_table <- function(m, name) {
    b <- m$coefficients; V <- vcov(m)[names(b), names(b), drop = FALSE]
    se <- sqrt(diag(V)); df <- m$df.residual; crit <- qt(.975, df)
    data.frame(model = name, coefficient = names(b), estimate = unname(b), SE = unname(se),
      OR = unname(exp(b)), lower = unname(exp(b - crit * se)), upper = unname(exp(b + crit * se)),
      p = unname(2 * pt(-abs(b / se), df)), denominator_df = df, row.names = NULL)
  }
  ors <- rbind(or_table(fit, "model1"), or_table(fit_alt, "model1_ref_neither"))
  wald <- function(m, term, label) {
    t <- survey::regTermTest(m, term, method = "Wald")
    data.frame(test = label, F = as.numeric(t$Ftest), numerator_df = t$df,
               denominator_df = t$ddf, p = as.numeric(t$p))
  }
  tests <- rbind(wald(fit, ~obesity_type, "model1: obesity type overall"),
                 wald(fit, ~age, "model1: age"), wald(fit, ~sex, "model1: sex"))

  # 같은 모형임을 확인: 기준만 바꾸면 이탈도·나이·성별 계수·비만 유형 전체 검정이 같아야 한다.
  stopifnot(abs(fit$deviance - fit_alt$deviance) < 1e-6 * fit$deviance,
            isTRUE(all.equal(fit$coefficients[c("age", "sex여자")],
                             fit_alt$coefficients[c("age", "sex여자")], tolerance = 1e-4)),
            abs(tests$F[1] - wald(fit_alt, ~obesity_type, "")$F) < 1e-3)

  # 적합 안정성(§4): 수렴 코드 0, 유한한 계수·SE, 양의 정부호 공분산, 절단점 순서.
  V <- vcov(fit); zeta <- fit$zeta
  stopifnot(fit$convergence == 0L, fit_alt$convergence == 0L)
  stability <- data.frame(n = nrow(design$variables), slope_parameters = length(fit$coefficients),
    design_df = survey::degf(design), inference_df = fit$df.residual,
    all_finite = all(is.finite(c(fit$coefficients, zeta, diag(V)))),
    min_cov_eigenvalue = min(eigen(V, symmetric = TRUE)$values),
    cut_normal_prediabetes = unname(zeta[1]), cut_prediabetes_diabetes = unname(zeta[2]),
    cuts_ordered = unname(zeta[1] < zeta[2]), deviance = fit$deviance)
  stopifnot(stability$all_finite, stability$min_cov_eigenvalue > 0, stability$cuts_ordered)

  # 비례오즈 별도 점검(진단 기준 §2, 모형 1 행): 두 누적 이분형 응답을 쌓고 원설계 PSU를 공유.
  # 같은 사람의 두 행은 같은 PSU에 있어 개인 내 상관이 설계 분산에 반영된다. 일반 Brant 검정이 아니다.
  stack <- rbind(
    transform(raw, threshold = factor("above_normal", c("above_normal", "diabetes")),
              y_high = as.integer(dm_stage) > 1),
    transform(raw, threshold = factor("diabetes", c("above_normal", "diabetes")),
              y_high = as.integer(dm_stage) > 2))
  stacked_design <- subset(survey::svydesign(ids = ~psu, strata = ~kstrata, weights = ~wt_itvex,
    data = stack, nest = TRUE), analysis_complete)
  sfit <- capture(survey::svyglm(y_high ~ threshold * (obesity_type + age + sex),
                                 stacked_design, family = quasibinomial()))
  ddf <- sfit$df.residual
  # §3: 분모 = 진단 설계 degf − (rank − 1). 예상 rank 12, 분모 150.
  stopifnot(sfit$rank == 12L, ddf == survey::degf(stacked_design) - (sfit$rank - 1L))
  slope_terms <- c("obesity_type", "age", "sex")
  po <- do.call(rbind, lapply(c("ALL", slope_terms), function(v) {
    form <- reformulate(paste0("threshold:", if (v == "ALL") slope_terms else v))
    t <- survey::regTermTest(sfit, form, method = "Wald", df = ddf)
    data.frame(term = v, role = if (v == "ALL") "protocol §2 joint test" else "§5 exploratory only",
               F = as.numeric(t$Ftest), numerator_df = t$df, denominator_df = t$ddf, p = as.numeric(t$p))
  }))
  stopifnot(po$numerator_df[1] == 5L, po$denominator_df[1] == 150)
  # 경계별 OR(탐색 자료): 기준 경계(정상 | 전단계 이상)와 당뇨병 경계의 기울기.
  b <- coef(sfit); Vs <- vcov(sfit)
  slopes <- grep("^(obesity_type|age$|sex)", names(b), value = TRUE)
  by_threshold <- do.call(rbind, lapply(slopes, function(s) {
    ia <- paste0("thresholddiabetes:", s)
    g <- c(1, 1); idx <- c(s, ia)
    est <- c(b[s], sum(b[idx])); se <- c(sqrt(Vs[s, s]), sqrt(drop(t(g) %*% Vs[idx, idx] %*% g)))
    crit <- qt(.975, ddf)
    data.frame(coefficient = s, threshold = c("정상 vs 전단계 이상", "당뇨병 vs 그 외"),
               OR = exp(est), lower = exp(est - crit * se), upper = exp(est + crit * se),
               ratio_diabetes_to_above_normal = exp(b[ia]), row.names = NULL)
  }))

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  write <- function(x, name) write.csv(x, file.path(out_dir, name), row.names = FALSE, fileEncoding = "UTF-8")
  write(ors, "odds_ratios.csv"); write(tests, "wald_tests.csv"); write(stability, "fit_stability.csv")
  write(po, "proportional_odds_diagnostic.csv"); write(by_threshold, "threshold_specific_or.csv")
  writeLines(if (length(warnings)) unique(warnings) else "No warnings captured.", file.path(out_dir, "warnings.txt"))
  message("3주차 세은 모형 1 완료: 공통표본 3,968명, 저장 위치: ", out_dir)
  invisible(list(fit = fit, fit_alt = fit_alt, odds_ratios = ors, tests = tests,
                 stability = stability, po = po, by_threshold = by_threshold))
}
