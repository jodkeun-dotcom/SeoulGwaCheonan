# 조은 3주차: 같은 완전사례로 모형 2 재현·모형 3 분석.
# 2026-11-09 팀 회의 합의: 순서형을 주 분석으로 유지하고 다항은 보조 비교로 남긴다.
# 비례오즈 진단의 위반 신호는 그대로 보고하며 팀원의 모형 2 검토를 대신하지 않는다.
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
source("R/read_knhanes_2024.R", encoding = "UTF-8")
source("R/make_analysis_data.R", encoding = "UTF-8")
source("R/set_model_references.R", encoding = "UTF-8")
source("R/make_survey_design.R", encoding = "UTF-8")

run_week3_model3 <- function(zip_path = NULL, out_dir = "reports/week3_model3/local") {
  required <- c("haven", "survey", "VGAM", "svyVGAM")
  if (!all(vapply(required, requireNamespace, logical(1), quietly = TRUE)))
    stop("먼저 source('setup_week3.R', encoding='UTF-8')를 실행하세요.")
  old_options <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(old_options), add = TRUE)
  if (is.null(zip_path)) {
    zip_path <- "data/raw/HN24_ALL(SAS).zip"
    if (!file.exists(zip_path)) zip_path <- "data/HN24_ALL(SAS).zip"
  }
  raw <- read_knhanes_2024(zip_path)
  a <- set_model_references(make_analysis_data(raw))
  expected_refs <- c(obesity_type = "BMI 비만 아님·복부비만", sex = "남자",
    dm_fh = "없음", pa_aerobic = "실천", smk3 = "비흡연", dr_month = "월간음주 아님",
    ho_incm = "상", edu = "대졸 이상")
  for (v in names(expected_refs)) stopifnot(levels(a[[v]])[1] == expected_refs[[v]])
  stopifnot(nrow(a) == 6997L, sum(a$analysis_complete) == 3968L)
  for (v in c(model_vars, "analysis_complete")) raw[[v]] <- a[[v]]
  # 순서형 Y는 그대로 보존하고 다항 모형에만 명목형 복사본을 쓴다.
  raw$dm_nominal <- factor(raw$dm_stage, levels = levels(raw$dm_stage), ordered = FALSE)
  cuts <- c(34, 39, 49, 59, 69, 79, 80)
  labels <- c("35-39", "40-49", "50-59", "60-69", "70-79", "80+")
  raw$age_band <- cut(raw$age, cuts, labels = labels)
  before <- table(raw$age_band[raw$analysis_complete], raw$dm_stage[raw$analysis_complete])
  merge_young <- any(before["35-39", ] < 10)
  if (merge_young) raw$age_band <- cut(raw$age, c(34, 49, 59, 69, 79, 80),
    labels = c("35-49", "50-59", "60-69", "70-79", "80+"))
  # 전체 6,997명으로 설계를 만든 뒤 공통 분석영역을 선택한다.
  full_design <- make_knhanes_design(raw)
  design <- subset(full_design, analysis_complete)
  stopifnot(nrow(design$variables) == 3968L)
  f2 <- dm_stage ~ obesity_type + age + sex + dm_fh + pa_aerobic + smk3 + dr_month
  f3 <- update(f2, . ~ . + ho_incm + edu)
  nf2 <- update(f2, dm_nominal ~ .)
  nf3 <- update(f3, dm_nominal ~ .)
  warnings <- character()
  capture <- function(expr) withCallingHandlers(expr, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
  })
  ordinal2 <- capture(survey::svyolr(f2, design, method = "logistic"))
  ordinal3 <- capture(survey::svyolr(f3, design, method = "logistic"))
  fit_multi <- function(f) capture(svyVGAM::svy_vglm(f, design = design,
    family = VGAM::multinomial(refLevel = 1), control = VGAM::vglm.control(maxit = 100, epsilon = 1e-9)))
  multinomial2 <- fit_multi(nf2)
  multinomial3 <- fit_multi(nf3)
  ordinal_age <- capture(survey::svyolr(update(f3, . ~ . - age + age_band), design))
  multinomial_age <- fit_multi(update(nf3, . ~ . - age + age_band))
  fits <- list(ordinal2 = ordinal2, ordinal3 = ordinal3, multinomial2 = multinomial2,
    multinomial3 = multinomial3, ordinal_age = ordinal_age, multinomial_age = multinomial_age)
  # 분모 자유도: 설계 자유도에서 기울기 모수 수를 뺀다.
  fit_df <- function(m) if (inherits(m, "svyolr")) m$df.residual else
    survey::degf(design) - (length(coef(m)) - 2L)
  or_table <- function(m, name) {
    b <- if (inherits(m, "svyolr")) m$coefficients else coef(m)
    V <- vcov(m)[names(b), names(b), drop = FALSE]
    se <- sqrt(diag(V)); df <- fit_df(m); crit <- qt(.975, df)
    data.frame(model = name, coefficient = names(b), estimate = unname(b), SE = unname(se),
      OR = unname(exp(b)), lower = unname(exp(b - crit * se)), upper = unname(exp(b + crit * se)),
      p = unname(2 * pt(-abs(b / se), df)), denominator_df = df, row.names = NULL)
  }
  ors <- do.call(rbind, Map(or_table, fits, names(fits)))
  # 다항 모형의 절편은 임계값이 아니라 범주별 절편이며 OR 해석 표에서는 제외한다.
  ors <- ors[!grepl("(Intercept)", ors$coefficient, fixed = TRUE), ]
  joint_multi <- function(m, pattern, label) {
    b <- coef(m); take <- grep(pattern, names(b)); V <- vcov(m)[take, take, drop = FALSE]
    stopifnot(length(take) > 0, qr(V)$rank == length(take))
    q <- length(take); Fstat <- as.numeric(crossprod(b[take], solve(V, b[take]))) / q
    df <- fit_df(m)
    data.frame(test = label, F = Fstat, numerator_df = q, denominator_df = df,
      p = pf(Fstat, q, df, lower.tail = FALSE))
  }
  ordinal_test <- survey::regTermTest(ordinal3, ~ho_incm + edu, method = "Wald")
  comparison <- rbind(data.frame(test = "ordinal3: add income + education to model2",
    F = as.numeric(ordinal_test$Ftest), numerator_df = ordinal_test$df,
    denominator_df = ordinal_test$ddf, p = ordinal_test$p),
    joint_multi(multinomial3, "^(ho_incm|edu)", "multinomial3: add income + education to model2"),
    joint_multi(multinomial3, "^ho_incm", "multinomial3: income adjusted for education"),
    joint_multi(multinomial3, "^edu", "multinomial3: education adjusted for income"))
  ordinal_obesity <- survey::regTermTest(ordinal3, ~obesity_type, method = "Wald")
  ordinal_secondary <- joint_multi(ordinal3, "^obesity_typeBMI 비만 아님·복부비만 아님$",
    "secondary: ordinal neither vs waist only")
  hypotheses <- rbind(data.frame(test = "primary: ordinal obesity overall",
      F = as.numeric(ordinal_obesity$Ftest), numerator_df = ordinal_obesity$df,
      denominator_df = ordinal_obesity$ddf, p = ordinal_obesity$p),
    ordinal_secondary,
    joint_multi(multinomial3, "^obesity_type", "supplementary: multinomial obesity overall"),
    joint_multi(multinomial3, "^obesity_typeBMI 비만 아님·복부비만 아님:",
      "secondary: neither vs waist only, two outcomes jointly"))
  # 개별 전단계/당뇨병 비교는 같은 추가 질문의 두 검정이므로 Holm 보정도 제시한다.
  pairwise <- ors[ors$model == "multinomial3" &
    grepl("^obesity_typeBMI 비만 아님·복부비만 아님:", ors$coefficient), ]
  stopifnot(nrow(pairwise) == 2L)
  pairwise$p_holm_two_outcomes <- p.adjust(pairwise$p, method = "holm")
  ordinal_pairwise <- ors[ors$model == "ordinal3" &
    ors$coefficient == "obesity_typeBMI 비만 아님·복부비만 아님", ]
  stopifnot(nrow(ordinal_pairwise) == 1L)
  ordinal_pairwise$p_holm_two_outcomes <- NA_real_ # 순서형은 공통 계수 1개다.
  pairwise <- rbind(ordinal_pairwise, pairwise)

  # 동일인에게 두 누적 이분형 응답을 만들고 같은 원설계 PSU 안에 둔다.
  # 경계별 기울기 차이를 설계 기반 공동 Wald 검정. 일반 Brant 검정이 아니다.
  stack <- rbind(transform(raw, threshold = factor("above_normal", c("above_normal", "diabetes")),
      y_high = as.integer(dm_stage) > 1),
    transform(raw, threshold = factor("diabetes", c("above_normal", "diabetes")),
      y_high = as.integer(dm_stage) > 2))
  stacked_full <- survey::svydesign(ids = ~psu, strata = ~kstrata, weights = ~wt_itvex,
    data = stack, nest = TRUE)
  stacked_design <- subset(stacked_full, analysis_complete)
  stacked_fit <- capture(survey::svyglm(y_high ~ threshold * (obesity_type + age + sex + dm_fh +
    pa_aerobic + smk3 + dr_month + ho_incm + edu), stacked_design, family = quasibinomial()))
  slope_terms <- c("obesity_type", "age", "sex", "dm_fh", "pa_aerobic", "smk3", "dr_month", "ho_incm", "edu")
  po <- do.call(rbind, lapply(c("ALL", slope_terms), function(v) {
    form <- reformulate(paste0("threshold:", if (v == "ALL") slope_terms else v))
    t <- survey::regTermTest(stacked_fit, form, method = "Wald")
    data.frame(term = v, F = as.numeric(t$Ftest), numerator_df = t$df,
      denominator_df = t$ddf, p = t$p)
  }))
  # 가중 평균 표준화: 같은 분석대상 모두에게 한 비만 유형을 부여한 예측값을 평균.
  # CI는 관찰된 공변량·가중치 분포를 고정한 모형 계수의 설계 기반 delta CI다.
  standardized <- function(m, name) {
    nominal <- !inherits(m, "svyolr")
    beta <- if (nominal) coef(m) else c(m$coefficients, m$zeta)
    V <- vcov(m)[names(beta), names(beta), drop = FALSE]
    dat <- design$variables; w <- as.numeric(weights(design)); w <- w / sum(w)
    pred_fun <- function(theta, X) {
      if (!nominal) {
        nb <- length(m$coefficients); eta <- drop(X %*% theta[seq_len(nb)])
        cum1 <- plogis(theta[nb + 1L] - eta); cum2 <- plogis(theta[nb + 2L] - eta)
        return(cbind(cum1, cum2 - cum1, 1 - cum2))
      }
      B <- matrix(theta, nrow = ncol(X), ncol = 2L, byrow = TRUE)
      eta <- cbind(0, X %*% B)
      eta <- eta - apply(eta, 1, max)
      num <- exp(eta); num / rowSums(num)
    }
    do.call(rbind, lapply(levels(dat$obesity_type), function(group) {
      nd <- dat
      nd$obesity_type <- factor(rep(group, nrow(nd)), levels = levels(dat$obesity_type))
      contrasts(nd$obesity_type) <- contrasts(dat$obesity_type)
      # 예측 입력의 속성 경고를 방지한다. 수준 순서는 유지하며 모형에 저장된 대비를 쓴다.
      for (v in names(nd)) if (is.factor(nd[[v]])) attr(nd[[v]], "contrasts") <- NULL
      f <- if (nominal) formula(m$fit) else formula(m)
      X <- model.matrix(delete.response(terms(f)), nd,
        contrasts.arg = if (nominal) m$fit@contrasts else m$contrasts)
      if (!nominal) X <- X[, names(m$coefficients), drop = FALSE]
      if (nominal) {
        B <- coef(m$fit, matrix = TRUE)
        stopifnot(identical(colnames(X), rownames(B)),
          identical(names(beta), paste0(rep(colnames(X), each = 2), ":", 1:2)))
      }
      pp <- pred_fun(beta, X)
      builtin <- if (nominal) VGAM::predictvglm(m$fit, newdata = nd, type = "response") else
        predict(m, newdata = nd, type = "probs")
      stopifnot(max(abs(pp - builtin)) < 1e-10, max(abs(rowSums(pp) - 1)) < 1e-12,
        all(pp >= 0), all(pp <= 1))
      average <- function(theta) colSums(pred_fun(theta, X) * w)
      est <- average(beta)
      grad <- vapply(seq_along(beta), function(j) {
        h <- 1e-5 * max(1, abs(beta[j])); up <- down <- beta
        up[j] <- up[j] + h; down[j] <- down[j] - h
        (average(up) - average(down)) / (2 * h)
      }, numeric(3))
      se <- sqrt(pmax(diag(grad %*% V %*% t(grad)), 0))
      logit_se <- se / (est * (1 - est)); crit <- qt(.975, fit_df(m))
      data.frame(model = name, obesity_type = group, stage = levels(dat$dm_stage),
        probability = est, SE = se, lower = plogis(qlogis(est) - crit * logit_se),
        upper = plogis(qlogis(est) + crit * logit_se),
        CI_scope = "coefficient delta; observed covariate/weight distribution fixed", row.names = NULL)
    }))
  }
  probs <- capture(do.call(rbind, Map(standardized, fits[c("ordinal3", "multinomial3", "ordinal_age", "multinomial_age")],
    c("ordinal3", "multinomial3", "ordinal_age", "multinomial_age"))))
  # 0/희소 칸, 분산 양정치성, 수렴 및 점수방정식 잔차를 집계하여 기록한다.
  diagnostics <- do.call(rbind, lapply(names(fits), function(nm) {
    m <- fits[[nm]]; V <- vcov(m); nominal <- !inherits(m, "svyolr")
    used_design <- if (nominal) m$design else m$survey.design
    stopifnot(identical(used_design$variables$ID, design$variables$ID),
      identical(as.numeric(weights(used_design)), as.numeric(weights(design))))
    score <- NA_real_
    if (nominal) {
      X <- model.matrix(delete.response(terms(formula(m$fit))), design$variables,
        contrasts.arg = m$fit@contrasts)
      pp <- VGAM::predictvglm(m$fit, type = "response")
      yy <- diag(3)[as.integer(design$variables$dm_nominal), , drop = FALSE]
      w <- as.numeric(weights(design)); w <- w / sum(w)
      score <- max(abs(crossprod(X, (yy - pp)[, 2:3, drop = FALSE] * w)))
      stopifnot(score < 1e-5)
    } else stopifnot(m$convergence == 0L)
    stopifnot(all(is.finite(V)), min(eigen(V, symmetric = TRUE, only.values = TRUE)$values) > 0)
    data.frame(model = nm, n = nrow(design$variables), design_df = survey::degf(design),
      inference_df = fit_df(m), parameters = nrow(V), min_cov_eigenvalue = min(eigen(V, symmetric = TRUE)$values),
      max_coefficient_SE = max(sqrt(diag(V))), convergence_code = if (nominal) NA_integer_ else m$convergence,
      IRLS_iterations = if (nominal) m$fit@iter else NA_integer_, weighted_score_max = score)
  }))
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  write <- function(x, name) write.csv(x, file.path(out_dir, name), row.names = FALSE, fileEncoding = "UTF-8")
  write(ors, "odds_ratios.csv"); write(comparison, "model_comparison.csv")
  write(ors[ors$model %in% c("ordinal2", "ordinal3", "ordinal_age"), ], "primary_ordinal_odds_ratios.csv")
  write(hypotheses, "hypothesis_tests.csv"); write(pairwise, "secondary_pairwise.csv")
  write(po, "proportional_odds_diagnostic.csv"); write(probs, "standardized_probabilities.csv")
  write(diagnostics, "diagnostics.csv")
  write(as.data.frame(before), "age_band_counts_before.csv")
  write(as.data.frame(table(design$variables$age_band, design$variables$dm_stage)), "age_band_counts_after.csv")
  write(data.frame(merged_35_49 = merge_young, sample_n = nrow(design$variables),
    n_80plus = sum(design$variables$age == 80)), "age_sensitivity_rule.csv")
  write(as.data.frame(table(design$variables$obesity_type, design$variables$dm_stage)), "obesity_stage_counts.csv")
  write(data.frame(variable = names(expected_refs), reference = unname(expected_refs)), "references.csv")
  write(data.frame(package = required, version = vapply(required, function(x) as.character(packageVersion(x)), "")),
    "package_versions.csv")
  writeLines(trimws(capture.output(sessionInfo()), which = "right"), file.path(out_dir, "session_info.txt"))
  capture(plot_week3_probabilities(probs, file.path(out_dir, "predicted_probabilities.png")))
  writeLines(if (length(warnings)) unique(warnings) else "No warnings captured.", file.path(out_dir, "warnings.txt"))
  message("3주차 조은 분석 완료: 순서형 주 분석·공통표본 3,968명. 비례오즈 위반 신호는 한계에 보고. 저장 위치: ", out_dir)
  invisible(list(models = fits, comparison = comparison, po = po, probabilities = probs,
    diagnostics = diagnostics, design = design, age_merged = merge_young))
}

plot_week3_probabilities <- function(probs, path) {
  png(path, width = 1800, height = 780, res = 180,
    type = if (capabilities("aqua")) "quartz" else getOption("bitmapType"))
  on.exit(dev.off(), add = TRUE)
  par(mfrow = c(1, 3), mar = c(6.5, 4.3, 3.2, 1), oma = c(1.5, 0, 3, 0), las = 1)
  groups <- c("BMI 비만 아님·복부비만 아님", "BMI 비만·복부비만 아님",
    "BMI 비만 아님·복부비만", "BMI 비만·복부비만")
  p <- probs[probs$model == "ordinal3", ]
  for (i in 1:3) {
    d <- p[p$stage == unique(p$stage)[i], ]; d <- d[match(groups, d$obesity_type), ]
    plot(1:4, d$probability, ylim = c(0, .65), xlim = c(.6, 4.4), xaxt = "n", pch = 19,
      col = "#1759a5", xlab = "", ylab = "Adjusted probability", main = c("Normal", "Prediabetes", "Diabetes")[i])
    arrows(1:4, d$lower, 1:4, d$upper, angle = 90, code = 3, length = .04, col = "#1759a5")
    axis(1, at = 1:4, labels = c("Neither", "BMI only", "Waist only", "Both"), las = 2, cex.axis = .85)
    text(1:4, d$upper + .035, sprintf("%.1f%%", 100 * d$probability), cex = .8)
    grid(NA, NULL, col = "#e5e7eb")
  }
  mtext("Ordinal model 3: standardized probabilities (PO assumption flagged)", outer = TRUE, side = 3, line = 1, cex = 1.05)
  mtext("95% delta CI; observed covariate distribution fixed. Not a future incidence estimate.", outer = TRUE, side = 1, line = .2, cex = .7)
}
