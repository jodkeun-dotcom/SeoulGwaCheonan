# 세은 3주차 통합 지원: 모형 1을 svy_vglm(일반 비례오즈)으로 다시 적합한다.
# 목적: 최종 모형 1·2·3 통합 비교표를 같은 적합 엔진의 설계 기반 공분산으로 통일(#28 조은 제안, 세은 동의).
# #27의 svyolr 결과(reports/week3_model1/odds_ratios.csv)는 원래 담당 결과로 보존하고 덮어쓰지 않는다.
# 진단 기준 §6: 같은 엔진에서 일반 비례오즈 모형 1을 재현해 방향·모수화를 확인한다.
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
source("R/read_knhanes_2024.R", encoding = "UTF-8")
source("R/make_analysis_data.R", encoding = "UTF-8")
source("R/set_model_references.R", encoding = "UTF-8")
source("R/make_survey_design.R", encoding = "UTF-8")

run_week3_model1_vglm <- function(zip_path = NULL, out_dir = "reports/week3_model1/local") {
  for (p in c("haven", "survey", "VGAM", "svyVGAM"))
    if (!requireNamespace(p, quietly = TRUE)) stop("먼저 source('setup_week3.R', encoding='UTF-8')를 실행하세요.")
  old_options <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(old_options), add = TRUE)
  if (is.null(zip_path)) {
    zip_path <- "data/raw/HN24_ALL(SAS).zip"
    if (!file.exists(zip_path)) zip_path <- "data/HN24_ALL(SAS).zip"
  }
  raw <- read_knhanes_2024(zip_path)
  a <- set_model_references(make_analysis_data(raw))
  stopifnot(levels(a$obesity_type)[1] == "BMI 비만 아님·복부비만", levels(a$sex)[1] == "남자",
            sum(a$analysis_complete) == 3968L)
  for (v in c(model_vars, "analysis_complete")) raw[[v]] <- a[[v]]
  design <- subset(make_knhanes_design(raw), analysis_complete)
  stopifnot(nrow(design$variables) == 3968L)

  warnings <- character()
  capture <- function(expr) withCallingHandlers(expr, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
  })
  f1 <- dm_stage ~ obesity_type + age + sex
  # #28과 같은 설정: cumulative(reverse = TRUE), 계수 > 0이면 더 높은 단계.
  vg <- capture(svyVGAM::svy_vglm(f1, design = design,
    family = VGAM::cumulative(parallel = TRUE, reverse = TRUE),
    control = VGAM::vglm.control(maxit = 100, epsilon = 1e-9)))
  ol <- capture(survey::svyolr(f1, design, method = "logistic"))

  b <- coef(vg); V <- vcov(vg)[names(b), names(b)]
  slope <- names(b)[!grepl("^\\(Intercept\\)", names(b))]
  df <- survey::degf(design) - length(slope)          # §6 규칙: 설계 자유도 − 기울기 수
  stopifnot(length(slope) == 5L, df == 156, all(is.finite(c(b, diag(V)))),
            min(eigen(V, symmetric = TRUE)$values) > 0, vg$fit@iter < 100)
  se <- sqrt(diag(V))[slope]; crit <- qt(.975, df)
  so <- sqrt(diag(vcov(ol)))[slope]
  or <- data.frame(model = "model1_svy_vglm", coefficient = slope, estimate = unname(b[slope]),
    SE = unname(se), OR = unname(exp(b[slope])), lower = unname(exp(b[slope] - crit * se)),
    upper = unname(exp(b[slope] + crit * se)), p = unname(2 * pt(-abs(b[slope] / se), df)),
    denominator_df = df, svyolr_OR = unname(exp(ol$coefficients[slope])),
    svyolr_SE = unname(so), SE_relative_diff = unname(se / so - 1), row.names = NULL)
  # 같은 모형인지: 계수·절단점(부호 반대)이 svyolr와 같아야 한다.
  stopifnot(max(abs(b[slope] - ol$coefficients[slope])) < 1e-4,
            max(abs(-b[c("(Intercept):1", "(Intercept):2")] - ol$zeta)) < 1e-4)

  # 비만 유형 전체: 설계 기반 공동 Wald F(같은 엔진)
  k <- grep("^obesity_type", slope, value = TRUE)
  Fst <- as.numeric(crossprod(b[k], solve(V[k, k], b[k]))) / length(k)
  test <- data.frame(test = "model1_svy_vglm: obesity type overall", F = Fst,
    numerator_df = length(k), denominator_df = df, p = pf(Fst, length(k), df, lower.tail = FALSE))

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  write <- function(x, name) write.csv(x, file.path(out_dir, name), row.names = FALSE, fileEncoding = "UTF-8")
  write(or, "integration_svy_vglm_or.csv"); write(test, "integration_svy_vglm_wald.csv")
  writeLines(if (length(warnings)) unique(warnings) else "No warnings captured.",
             file.path(out_dir, "integration_svy_vglm_warnings.txt"))
  message("모형 1 svy_vglm 통합용 결과 완료: ", out_dir)
  invisible(list(fit = vg, odds_ratios = or, test = test))
}
