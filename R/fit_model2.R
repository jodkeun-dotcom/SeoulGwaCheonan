# 저장소 루트에서 source("R/fit_model2.R", encoding = "UTF-8") 후 result <- run_model2() 실행(먼저 setup_week3.R)
# 기본 출력은 Git에서 제외된 reports/week3_model2/local/이며, 커밋된 검토용 결과를 덮어쓰지 않는다.
# 민서 담당(3주차, #3): 모형 2 = 비만 유형 + 나이 + 성별 + 가족력 + 신체활동 + 흡연 + 음주.
# 확정한 진단 기준(docs/week3_ppo_diagnostic_protocol.md, 2026-11-11)을 따른다.
#   §2 경계별 진단 → 가족력만 경계별 기울기를 둔 부분 비례오즈(svyVGAM) → §4 안정성 → §6 모형 1→2 비교.
# 일반 순서형(svyolr) 결과는 보조 비교로만 둔다. 모형 3은 조은 담당이라 다루지 않는다.
# 개인별 자료·모형 객체는 저장하지 않고 집계표만 저장한다.

if (!file.exists("R/make_analysis_data.R")) stop("저장소 루트에서 실행해 주세요.")
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))
for (p in c("haven", "survey", "VGAM", "svyVGAM")) {
  if (!requireNamespace(p, quietly = TRUE)) stop("먼저 source('setup_week3.R', encoding = 'UTF-8')를 실행해 주세요.")
}

run_model2 <- function(out_dir = file.path("reports", "week3_model2", "local")) {
  # 0. 공통 분석자료·설계(WORKFLOW.md 3주차 절차) ------------------------------------------------
  source("R/read_knhanes_2024.R", encoding = "UTF-8")
  source("R/make_analysis_data.R", encoding = "UTF-8")
  source("R/set_model_references.R", encoding = "UTF-8")
  source("R/make_survey_design.R", encoding = "UTF-8")
  raw <- read_knhanes_2024()
  a <- set_model_references(make_analysis_data(raw))
  for (v in c(model_vars, "analysis_complete")) raw[[v]] <- a[[v]]
  old_opt <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(old_opt), add = TRUE)
  design <- subset(make_knhanes_design(raw), analysis_complete)
  x <- design$variables
  expected_refs <- c(obesity_type = "BMI 비만 아님·복부비만", sex = "남자", dm_fh = "없음",
    pa_aerobic = "실천", smk3 = "비흡연", dr_month = "월간음주 아님")
  stopifnot(nrow(x) == 3968, all(complete.cases(x[, model_vars])), is.ordered(x$dm_stage),
    identical(levels(x$dm_stage), c("정상", "당뇨병 전단계", "당뇨병")),
    all(vapply(names(expected_refs), function(v) levels(x[[v]])[1] == expected_refs[[v]], logical(1))))
  design_df <- survey::degf(design)

  warn_log <- character()
  capture <- function(expr) withCallingHandlers(expr, warning = function(w) {
    warn_log <<- c(warn_log, conditionMessage(w)); invokeRestart("muffleWarning") })
  mask <- function(n) ifelse(n %in% 1:4, "<5", as.character(n))
  f2d <- function(v) sprintf("%.2f", v)
  ci_txt <- function(lo, hi) paste0(f2d(lo), "–", f2d(hi))
  x1 <- c("obesity_type", "age", "sex")
  x2 <- c(x1, "dm_fh", "pa_aerobic", "smk3", "dr_month")
  f1 <- stats::reformulate(x1, "dm_stage")
  f2 <- stats::reformulate(x2, "dm_stage")

  # 1. §2 경계별 진단: 두 누적 이분형 응답을 쌓고 원래 층·PSU·가중치를 공유한다 ----------------------
  stack <- rbind(
    transform(raw, threshold = factor("above_normal", c("above_normal", "diabetes")),
              y_high = as.integer(dm_stage) > 1),
    transform(raw, threshold = factor("diabetes", c("above_normal", "diabetes")),
              y_high = as.integer(dm_stage) > 2))
  stacked <- subset(survey::svydesign(ids = ~psu, strata = ~kstrata, weights = ~wt_itvex,
    data = stack, nest = TRUE), analysis_complete)
  diag_fit <- capture(survey::svyglm(stats::as.formula(paste("y_high ~ threshold * (", paste(x2, collapse = " + "), ")")),
    stacked, family = stats::quasibinomial()))
  stopifnot(diag_fit$converged, nrow(stacked$variables) == 2 * 3968)
  diag_rank <- diag_fit$rank
  diag_ddf <- survey::degf(stacked) - (diag_rank - 1)
  stopifnot(diag_ddf == diag_fit$df.residual, diag_ddf > 0)
  diag_test <- function(vars, label, role) {
    t <- survey::regTermTest(diag_fit, stats::reformulate(paste0("threshold:", vars)),
      method = "Wald", df = diag_fit$df.residual)
    data.frame(test = label, role = role, F = round(as.numeric(t$Ftest), 3), numerator_df = t$df,
      denominator_df = t$ddf, p = signif(as.numeric(t$p), 3))
  }
  others <- setdiff(x2, "dm_fh")
  ppo_diagnostic <- rbind(
    diag_test("dm_fh", "경계 × 가족력(있음·모름)", "§2 확정 검정: 가족력 완화 필요성"),
    diag_test(others, "가족력 제외 나머지 경계 × X 전체", "§2 확정 검정: 나머지 제약"),
    do.call(rbind, lapply(others, function(v) diag_test(v, paste0("경계 × ", v), "탐색(원인 확인용)"))))
  stopifnot(ppo_diagnostic$numerator_df[1:2] == c(2, 9))

  # 2. 부분 비례오즈 모형 2 적합(가족력 두 대비만 경계별 기울기) ---------------------------------------
  # VGAM cumulative(reverse = TRUE): 식 1 = P(Y ≥ 전단계), 식 2 = P(Y = 당뇨병). 계수 > 0이면 더 높은 단계.
  ctl <- VGAM::vglm.control(maxit = 100, epsilon = 1e-9)
  fit_vglm <- function(f, parallel, ...) capture(svyVGAM::svy_vglm(f, design = design,
    family = VGAM::cumulative(parallel = parallel, reverse = TRUE), control = ctl, ...))
  ppo2 <- fit_vglm(f2, FALSE ~ dm_fh)
  po2_vglm <- fit_vglm(f2, TRUE)
  po1_vglm <- fit_vglm(f1, TRUE)
  ord1 <- capture(survey::svyolr(f1, design))
  ord2 <- capture(survey::svyolr(f2, design))
  b <- coef(ppo2); V <- vcov(ppo2)[names(b), names(b)]
  slope <- names(b)[!grepl("^\\(Intercept\\)", names(b))]
  ppo_df <- design_df - length(slope)                     # §6 규칙: 설계 자유도 − 기울기 모수 수
  stopifnot(length(slope) == 13, ppo_df == 148)

  # 같은 엔진의 일반 비례오즈 모형이 svyolr(모형 1·2)와 같은지: 방향·모수화 확인(§6)
  same_engine <- function(vg, ol) {
    bv <- coef(vg); bo <- ol$coefficients
    sv <- sqrt(diag(vcov(vg)))[names(bo)]; so <- sqrt(diag(vcov(ol)))[names(bo)]
    c(slope_max_abs_diff = max(abs(bv[names(bo)] - bo)),
      cut_max_abs_diff = max(abs(-bv[c("(Intercept):1", "(Intercept):2")] - ol$zeta)),
      se_max_relative_diff = max(abs(sv / so - 1)))
  }
  engine_check <- rbind(model1 = same_engine(po1_vglm, ord1), model2 = same_engine(po2_vglm, ord2))
  stopifnot(all(engine_check[, 1:2] < 1e-4))

  # §4 안정성: 수렴·유한성·공분산·확률 범위와 합·누적 단조성·초기값 변경
  fitobj <- ppo2$fit
  lp <- VGAM::predict(fitobj)                              # 두 누적 로짓
  probs_obs <- VGAM::fitted(fitobj)
  scenario_probs <- do.call(rbind, lapply(levels(x$obesity_type), function(g) {
    nd <- x; nd$obesity_type <- factor(rep(g, nrow(nd)), levels = levels(x$obesity_type))
    for (v in names(nd)) if (is.factor(nd[[v]])) attr(nd[[v]], "contrasts") <- NULL
    VGAM::predictvglm(fitobj, newdata = nd, type = "response")
  }))
  lp_scen <- do.call(rbind, lapply(levels(x$obesity_type), function(g) {
    nd <- x; nd$obesity_type <- factor(rep(g, nrow(nd)), levels = levels(x$obesity_type))
    for (v in names(nd)) if (is.factor(nd[[v]])) attr(nd[[v]], "contrasts") <- NULL
    VGAM::predictvglm(fitobj, newdata = nd, type = "link")
  }))
  start_shift <- fit_vglm(f2, FALSE ~ dm_fh, coefstart = b * 0.5)
  eig <- eigen(V, symmetric = TRUE, only.values = TRUE)$values
  # 가족력 있음·모름만 경계별 계수(2열), 나머지 기울기는 공통(1열)인 제약인지 실제 제약 행렬로 확인
  cons <- VGAM::constraints(fitobj)
  slope_terms <- setdiff(names(cons), "(Intercept)")
  fh_terms <- grep("^dm_fh", slope_terms, value = TRUE)
  stopifnot(length(fh_terms) == 2,
    all(vapply(cons[fh_terms], function(m) identical(unname(m), diag(2)), logical(1))),
    all(vapply(cons[setdiff(slope_terms, fh_terms)], function(m) identical(unname(m), matrix(1, 2, 1)), logical(1))))
  tol <- 1e-10
  stability <- data.frame(
    check = c("반복 횟수(최대 100)", "모든 계수 유한", "모든 표준오차 유한·양수", "공분산 최소 고유값",
              "관측 확률 최솟값", "관측 확률 최댓값", "관측 확률 합 − 1 최대 절댓값",
              "누적 단조성 위반(관측, P(Y≥전단계) < P(Y=당뇨병))", "표준화 시나리오 확률 최솟값",
              "표준화 시나리오 확률 최댓값", "표준화 시나리오 확률 합 − 1 최대 절댓값",
              "누적 단조성 위반(표준화 시나리오)", "초기값 절반에서 다시 적합: 반복 횟수",
              "초기값 절반에서 다시 적합: 계수 유한", "초기값 절반에서 다시 적합한 계수 최대 차이",
              "제약 행렬: 가족력 2개 경계별·나머지 공통", "경고 수(원문은 warnings.txt)"),
    value = c(fitobj@iter, all(is.finite(b)), all(is.finite(sqrt(diag(V))) & diag(V) > 0),
              signif(min(eig), 3), signif(min(probs_obs), 4), signif(max(probs_obs), 4),
              signif(max(abs(rowSums(probs_obs) - 1)), 3), sum(lp[, 1] < lp[, 2]),
              signif(min(scenario_probs), 4), signif(max(scenario_probs), 4),
              signif(max(abs(rowSums(scenario_probs) - 1)), 3), sum(lp_scen[, 1] < lp_scen[, 2]),
              start_shift$fit@iter, all(is.finite(coef(start_shift))),
              signif(max(abs(coef(start_shift) - b)), 3), TRUE, length(warn_log)))
  # 표에 보고한 조건을 실제 중단 조건으로도 확인한다(허용오차 tol = 1e-10).
  stopifnot(fitobj@iter < 100, all(is.finite(b)), all(is.finite(sqrt(diag(V)))), min(eig) > 0,
    all(is.finite(probs_obs)), min(probs_obs) > 0, max(probs_obs) < 1, max(abs(rowSums(probs_obs) - 1)) < tol,
    sum(lp[, 1] < lp[, 2]) == 0,
    all(is.finite(scenario_probs)), min(scenario_probs) > 0, max(scenario_probs) < 1,
    max(abs(rowSums(scenario_probs) - 1)) < tol, sum(lp_scen[, 1] < lp_scen[, 2]) == 0,
    start_shift$fit@iter < 100, all(is.finite(coef(start_shift))), max(abs(coef(start_shift) - b)) < 1e-5)

  # 결과표: 경계 1 = 전단계 이상 vs 정상, 경계 2 = 당뇨병 vs 정상·전단계(공통 기울기는 두 경계에 같음)
  or_rows <- function(bb, VV, ddf, model) {
    s <- names(bb)[!grepl("^\\(Intercept\\)", names(bb))]
    se <- sqrt(diag(VV)[s]); q <- stats::qt(0.975, ddf)
    term <- sub(":[12]$", "", s)
    boundary <- ifelse(grepl(":1$", s), "전단계 이상 vs 정상", ifelse(grepl(":2$", s), "당뇨병 vs 정상·전단계", "두 경계 공통"))
    vars <- x2[vapply(term, function(t) which(startsWith(t, x2))[1], integer(1))]
    data.frame(model = model, variable = vars,
      category = ifelse(vars == "age", "1세 증가", substring(term, nchar(vars) + 1)), boundary = boundary,
      log_or = round(unname(bb[s]), 4), se = round(unname(se), 4), or = round(exp(unname(bb[s])), 3),
      ci95_lower = round(exp(unname(bb[s] - q * se)), 3), ci95_upper = round(exp(unname(bb[s] + q * se)), 3),
      p_value = signif(2 * stats::pt(-abs(unname(bb[s] / se)), ddf), 3), denominator_df = ddf,
      .or_raw = exp(unname(bb[s])), .lo_raw = exp(unname(bb[s] - q * se)), .hi_raw = exp(unname(bb[s] + q * se)),
      row.names = NULL)   # .으로 시작하는 열은 README 표시용(반올림 전 값)이며 CSV에는 저장하지 않는다
  }
  model2_ppo_or <- or_rows(b, V, ppo_df, "모형 2 부분 비례오즈")
  model2_ordinal_or <- or_rows(c(ord2$coefficients), vcov(ord2)[names(ord2$coefficients), names(ord2$coefficients)],
    design_df - length(ord2$coefficients), "모형 2 일반 순서형(보조)")

  # 3. 가설 검정: 비만 유형 전체(주 가설, 3 자유도)와 §6 모형 1→2(8 자유도) ---------------------------
  wald <- function(pattern, label) {
    take <- grep(pattern, names(b)); C <- b[take]; VV <- V[take, take, drop = FALSE]
    stopifnot(qr(VV)$rank == length(take))
    Fst <- as.numeric(crossprod(C, solve(VV, C))) / length(take)
    data.frame(test = label, coefficients = paste(names(b)[take], collapse = "; "), F = round(Fst, 3),
      numerator_df = length(take), denominator_df = ppo_df, p = signif(stats::pf(Fst, length(take), ppo_df, lower.tail = FALSE), 3))
  }
  tests <- rbind(
    wald("^obesity_type", "주 가설: 비만 유형 전체(계수 3개 모두 0)"),
    wald("^(dm_fh|pa_aerobic|smk3|dr_month)", "§6 모형 1→2: 가족력 4·신체활동 1·흡연 2·음주 1 계수 모두 0"),
    wald("^dm_fh", "보조: 가족력 4개 계수 모두 0"))
  stopifnot(tests$numerator_df == c(3, 8, 4))

  # 모형 1(일반 순서형 svyolr, 세은 #27과 같은 적합)과 모형 2의 비만 유형 OR
  ob1 <- or_rows(c(ord1$coefficients), vcov(ord1)[names(ord1$coefficients), names(ord1$coefficients)],
    design_df - length(ord1$coefficients), "모형 1")
  ob1 <- ob1[ob1$variable == "obesity_type", ]
  ob2 <- model2_ppo_or[model2_ppo_or$variable == "obesity_type", ]
  f3d <- function(v) sprintf("%.3f", v)
  model1_vs_model2 <- data.frame(category = ob1$category,
    model1_or = f3d(ob1$or), model1_ci = paste0(f3d(ob1$ci95_lower), "–", f3d(ob1$ci95_upper)), model1_p = ob1$p_value,
    model2_or = f3d(ob2$or), model2_ci = paste0(f3d(ob2$ci95_lower), "–", f3d(ob2$ci95_upper)), model2_p = ob2$p_value,
    abs_log_or_change_pct = round(100 * (abs(ob2$log_or) - abs(ob1$log_or)) / abs(ob1$log_or), 1))
  both <- ob2$category == "BMI 비만·복부비만"
  both_ord <- model2_ordinal_or[model2_ordinal_or$category == "BMI 비만·복부비만", ]

  # 4. 가족력 '모름' 안정성(범주 변경 없음) -------------------------------------------------------
  fh_n <- table(x$dm_fh, x$dm_stage)
  dm_fh_unknown_n <- data.frame(dm_stage = colnames(fh_n), n_unknown = mask(as.integer(fh_n["모름", ])),
    n_yes = mask(as.integer(fh_n["있음", ])))
  stopifnot(min(fh_n["모름", ]) >= 5)
  fh_est <- model2_ppo_or[model2_ppo_or$variable == "dm_fh", ]
  fh_est$ci_ratio_upper_lower <- round(fh_est$ci95_upper / fh_est$ci95_lower, 2)
  max_se_other <- max(model2_ppo_or$se[model2_ppo_or$variable != "dm_fh" & model2_ppo_or$variable != "age"])

  # 5. 다중공선성: 가중 설계행렬 GVIF(조은 #26의 weighted_predictor_gvif와 같은 방식)와 가중 Cramér's V --------
  X <- stats::model.matrix(stats::reformulate(x2), x)[, -1]
  assign <- attr(stats::model.matrix(stats::reformulate(x2), x), "assign")[-1]
  R <- stats::cov2cor(stats::cov.wt(X, wt = as.numeric(weights(design)))$cov)
  gvif <- do.call(rbind, lapply(seq_along(x2), function(k) {
    i <- which(assign == k)
    g <- det(R[i, i, drop = FALSE]) * det(R[-i, -i, drop = FALSE]) / det(R)
    data.frame(variable = x2[k], df = length(i), weighted_gvif = round(g, 3), adjusted_gvif = round(g^(1 / (2 * length(i))), 3))
  }))
  ref_gvif <- "reports/week3_model3/weighted_predictor_gvif.csv"
  if (file.exists(ref_gvif)) {
    r <- utils::read.csv(ref_gvif, fileEncoding = "UTF-8"); r <- r[r$model == "model2", ]
    stopifnot(max(abs(r$weighted_GVIF[match(gvif$variable, r$variable)] - gvif$weighted_gvif)) < 1e-3)
  }
  cat_vars <- c("obesity_type", "sex", "dm_fh", "pa_aerobic", "smk3", "dr_month")
  assoc <- do.call(rbind, lapply(utils::combn(cat_vars, 2, simplify = FALSE), function(pr) {
    fm <- stats::as.formula(paste0("~", pr[1], "+", pr[2]))
    tb <- survey::svytable(fm, design, Ntotal = nrow(x))
    e <- outer(rowSums(tb), colSums(tb)) / sum(tb)
    data.frame(variable_1 = pr[1], variable_2 = pr[2],
      weighted_cramers_v = round(sqrt(sum((tb - e)^2 / e) / (sum(tb) * (min(dim(tb)) - 1))), 3),
      rao_scott_p = signif(survey::svychisq(fm, design)$p.value, 3), row.names = NULL)
  }))

  # 6. 저장 --------------------------------------------------------------------------------------
  out <- out_dir
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  writeLines(if (length(warn_log)) unique(warn_log) else "경고 없음", file.path(out, "warnings.txt"), useBytes = TRUE)
  versions <- vapply(c("survey", "VGAM", "svyVGAM"), function(p) as.character(utils::packageVersion(p)), "")
  save_csv <- function(d, f) utils::write.csv(d[, !startsWith(names(d), "."), drop = FALSE], file.path(out, f),
    row.names = FALSE, fileEncoding = "UTF-8")
  save_csv(ppo_diagnostic, "ppo_diagnostic.csv")
  save_csv(model2_ppo_or, "model2_ppo_or.csv")
  save_csv(model2_ordinal_or, "model2_ordinal_or_supplementary.csv")
  save_csv(stability, "model2_ppo_stability.csv")
  save_csv(data.frame(model = rownames(engine_check), engine_check, row.names = NULL), "engine_check.csv")
  save_csv(tests, "model2_wald_tests.csv")
  save_csv(model1_vs_model2, "model1_vs_model2_obesity.csv")
  save_csv(dm_fh_unknown_n, "dm_fh_counts_by_stage.csv")
  save_csv(fh_est, "dm_fh_estimates.csv")
  save_csv(gvif, "model2_weighted_gvif.csv")
  save_csv(assoc, "predictor_association.csv")

  md_table <- function(d) {
    d[] <- lapply(d, function(col) gsub("|", "\\|", ifelse(is.na(col), "", as.character(col)), fixed = TRUE))
    c(paste0("| ", paste(names(d), collapse = " | "), " |"),
      paste0("| ", paste(rep("---", ncol(d)), collapse = " | "), " |"),
      apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
  }
  # README 표기: 반올림 전 값에서 바로 소수 둘째 자리(세 자리로 반올림한 값을 다시 반올림하지 않음)
  show_or <- function(t) data.frame(variable = t$variable, category = t$category, boundary = t$boundary,
    OR = f2d(t$.or_raw), `95% CI` = ci_txt(t$.lo_raw, t$.hi_raw), p = t$p_value, check.names = FALSE)
  m12_show <- data.frame(category = ob1$category,
    model1_or = f2d(ob1$.or_raw), model1_ci = ci_txt(ob1$.lo_raw, ob1$.hi_raw), model1_p = ob1$p_value,
    model2_or = f2d(ob2$.or_raw), model2_ci = ci_txt(ob2$.lo_raw, ob2$.hi_raw), model2_p = ob2$p_value,
    abs_log_or_change_pct = model1_vs_model2$abs_log_or_change_pct)
  fh_show <- data.frame(category = fh_est$category, boundary = fh_est$boundary, OR = f2d(fh_est$.or_raw),
    `95% CI` = ci_txt(fh_est$.lo_raw, fh_est$.hi_raw), se_log_or = fh_est$se,
    ci_ratio_upper_lower = fh_est$ci_ratio_upper_lower, p = fh_est$p_value, check.names = FALSE)
  pt <- function(p) if (p < 0.001) "p < 0.001" else paste0("p = ", signif(p, 2))
  report <- c(
    "# 민서 3주차: 모형 2 부분 비례오즈 적합과 점검", "",
    "## 범위", "",
    "모형 2 = 비만 유형 + 나이 + 성별 + 당뇨병 가족력 + 신체활동 + 흡연 + 음주. 확정한 [진단 기준](../../docs/week3_ppo_diagnostic_protocol.md)(2026-11-11)에 따라 경계별 진단 → 가족력만 경계별 기울기를 둔 부분 비례오즈 적합(`svyVGAM`) → 안정성 → 모형 1→2 비교 순서로 실행했다. 일반 순서형(`svyolr`)은 보조 비교로만 둔다.",
    "공통 함수 `make_analysis_data()`·`set_model_references()`로 자료를 만들고, 원자료 6,997명 전체로 wt_itvex·kstrata·psu 설계를 만든 뒤 공통표본 3,968명을 골랐다(survey.lonely.psu = 'fail'). BMI·허리둘레는 비만 유형과 중복되므로 넣지 않았다. 모형 3은 조은 담당이라 다루지 않았다.",
    "주 가설과 해석 규칙은 [가설 문서](../../docs/week3_hypotheses.md)를 따른다. α = 0.05는 참고 경계이며, 결과는 탐색적이다. 단면 관련성이며 인과로 해석하지 않는다. 최종 분석모형은 팀이 결정한다.",
    "**이 결과는 검토용 산출물이며, 최종 모형 채택은 모형 3까지 같은 기준으로 본 뒤 팀이 확정한다.**",
    "**표기 규칙:** 통합표는 `svy_vglm` 값 기준으로 OR·95% CI를 소수 둘째 자리로 통일한다. 이 README의 표도 반올림 전 값에서 바로 둘째 자리로 표시한다(세 자리로 반올림한 값을 다시 반올림하지 않음). CSV는 세 자리로 저장하며, 0.05 경계에 가까운 값만 본문에 세 자리를 함께 적는다.", "",
    "## 1. 경계별 진단(진단 기준 §2)", "",
    paste0("두 누적 응답(Y ≥ 전단계, Y = 당뇨병)을 쌓아 같은 층·PSU·가중치로 `svyglm(y_high ~ threshold * (X))`를 적합했다. rank ", diag_rank,
           ", 분모 자유도 = 설계 자유도 ", survey::degf(stacked), " − (rank − 1) = ", diag_ddf, "(문서 예상 138)."), "",
    md_table(ppo_diagnostic), "",
    paste0("- 가족력의 경계별 차이: F(", ppo_diagnostic$numerator_df[1], ", ", ppo_diagnostic$denominator_df[1], ") = ", ppo_diagnostic$F[1], ", ", pt(ppo_diagnostic$p[1]), "."),
    paste0("- 가족력 차이를 허용한 상태의 나머지 제약: F(", ppo_diagnostic$numerator_df[2], ", ", ppo_diagnostic$denominator_df[2], ") = ", ppo_diagnostic$F[2], ", ", pt(ppo_diagnostic$p[2]), "."),
    "- 변수별 행은 원인 확인용 탐색 자료다. p ≥ 0.05를 가정 충족의 증명으로 쓰지 않는다.", "",
    "## 2. 부분 비례오즈 모형 2", "",
    paste0("VGAM `cumulative(reverse = TRUE, parallel = FALSE ~ dm_fh)`. OR은 **더 높은 당뇨병 단계일 누적오즈비**다. 가족력은 두 경계(전단계 이상 vs 정상 / 당뇨병 vs 정상·전단계)에서 따로, 나머지는 두 경계 공통이다. 95% CI·p는 설계 기반 공분산의 Wald, 분모 자유도 = 설계 자유도 ",
           design_df, " − 기울기 모수 ", length(slope), " = ", ppo_df, "(§6 규칙)."), "",
    md_table(show_or(model2_ppo_or)), "",
    "기준 범주: 비만 유형 복부비만 단독군, 성별 남자, 가족력 없음, 신체활동 실천, 흡연 비흡연, 음주 월간음주 아님.", "",
    "### 안정성(§4)", "", md_table(stability), "",
    "같은 엔진(`svy_vglm`, 일반 비례오즈)으로 적합한 모형 1·2가 `svyolr`과 같은 계수·절단점을 내는지 확인했다(방향·모수화 점검):", "",
    md_table(data.frame(model = rownames(engine_check), signif(engine_check, 3), row.names = NULL)), "",
    paste0("- 계수·절단점은 사실상 같지만, 표준오차는 두 엔진에서 최대 ", round(100 * max(engine_check[, 3]), 1),
           "% 다르다. svyVGAM 공식 예제도 `svyolr`이 근사 Hessian을 쓰기 때문에 같은 비례오즈 모형에서 두 함수의 표준오차가 완전히 같지 않을 수 있다고 설명한다([svy_vglm 문서](https://search.r-project.org/CRAN/refmans/svyVGAM/html/svy_vglm.html)). 이번 차이의 원인을 모두 규명했다고 단정하지는 않는다."),
    paste0("- 실행 버전: survey ", versions[["survey"]], ", VGAM ", versions[["VGAM"]], ", svyVGAM ", versions[["svyVGAM"]],
           ". 부분 비례오즈 모형의 실제 제약 행렬에서 가족력 있음·모름은 경계별 2열, 나머지 기울기는 공통 1열임을 코드로 확인했다."),
    "- 이 PR에서는 모형 1 OR 표는 세은 #27과 같은 `svyolr`, 모형 2 부분 비례오즈 추론은 `svy_vglm`의 설계 기반 공분산을 쓴다. 최종 모형 1·2·3 통합 비교표를 같은 엔진(`svy_vglm`)으로 통일하자는 제안(조은 #28 리뷰)은 통합 단계에서 팀이 확인한다.", "",
    "## 3. 가설 검정과 모형 1→2 비교(§6)", "",
    "부분 비례오즈 모형 2의 계수 b와 설계 기반 공분산 V로 W = (Cb)'[CVC']⁻¹(Cb), F = W/q를 계산했다.", "",
    md_table(tests[, c("test", "F", "numerator_df", "denominator_df", "p")]), "",
    "- §6 모형 1→2 검정은 가족력의 경계별 차이만 보는 §2 진단과 다르며, 생활습관만의 기여가 아니라 가족력 도입·경계별 표현을 포함한 확장 블록의 기여다.", "",
    "비만 유형 OR(모형 1은 세은 #27과 같은 일반 순서형 `svyolr`, 분모 자유도 156). 표는 둘째 자리 표기이며 세 자리 값은 `model1_vs_model2_obesity.csv`에 있다:", "", md_table(m12_show), "",
    "abs_log_or_change_pct는 |log OR|(기준군과의 차이 크기)의 변화율이다. 음수면 모형 2에서 기준군과의 차이가 줄었다.", "",
    "- 가족력·생활습관을 추가하고 가족력의 경계별 차이를 허용한 모형 2에서도 비만 유형 OR의 변화는 작았다. 이 비교에는 변수 추가와 가족력 제약 완화가 함께 들어 있으며, OR이 비슷하다는 것이 모형 타당성의 증명은 아니다.",
    paste0("- 둘 다 비만군은 OR ", f3d(ob2$or[both]), ", 95% CI ", f3d(ob2$ci95_lower[both]), "–", f3d(ob2$ci95_upper[both]),
           ", p = ", signif(ob2$p_value[both], 3), "로 0.05 경계에 가깝다. 두 자리 반올림 CI만으로 유의성을 읽지 않는다. 일반 순서형 보조 결과(p = ",
           signif(both_ord$p_value, 3), ")와 유의/비유의가 갈린다는 것만으로 결론이 뒤집혔다고 해석하지 않는다."), "",
    "## 4. 가족력 '모름' 안정성", "",
    "공통표본의 가족력 인원(비가중):", "", md_table(dm_fh_unknown_n), "",
    md_table(fh_show), "",
    "- 가족력 '모름'의 경계별 OR(전단계 이상 1.10 vs 당뇨병 1.71)은 141명에서 나온 값이라 경계별 차이를 해석하지 않고 탐색 결과로만 둔다.",
    paste0("- 모름 계수의 표준오차는 가족력·나이를 뺀 다른 계수 표준오차 최댓값 ", round(max_se_other, 3), "과 비교해 본다. 모형은 수렴했고 모름 추정값·표준오차가 유한하다. 범주는 바꾸거나 빼지 않았다(#16 결정 유지)."), "",
    "## 5. 다중공선성", "",
    "가중 설계행렬의 GVIF(조은 #26 `weighted_predictor_gvif.csv` 모형 2와 같은 값인지 코드에서 확인). 범주형은 GVIF^(1/(2·Df))를 본다. 설명변수의 기하 구조 진단이며 가설검정이 아니다.", "",
    md_table(gvif), "",
    "범주형 설명변수끼리의 관련 정도(가중 Cramér's V, 0 = 무관, 1 = 완전 관련):", "", md_table(assoc), "",
    "## 6. 보조: 일반 순서형 모형 2", "",
    "모든 기울기를 두 경계 공통으로 제약한 결과다. 위 §2 진단과 함께 보조 비교로만 쓴다.", "",
    md_table(show_or(model2_ordinal_or)), "",
    "## 재실행", "", "```r", "source(\"setup_week3.R\", encoding = \"UTF-8\")   # VGAM·svyVGAM(처음 한 번)",
    "source(\"R/fit_model2.R\", encoding = \"UTF-8\")", "result <- run_model2()   # reports/week3_model2/local/에 저장", "```", "",
    "기본 출력은 Git에서 제외된 `reports/week3_model2/local/`이며 커밋된 검토용 결과를 덮어쓰지 않는다. 검토용 결과를 의도적으로 갱신할 때만 `run_model2(\"reports/week3_model2\")`로 실행한다. 공통 함수만 불러 쓰며 다른 사람의 스크립트·보고서를 다시 쓰지 않는다.")
  writeLines(report, file.path(out, "README.md"), useBytes = TRUE)
  cat("완료: ", out, "\n", sep = "")
  print(ppo_diagnostic); print(stability); print(engine_check); print(model2_ppo_or[, c(2:4, 7:10)]); print(tests[, -2])
  print(model1_vs_model2); print(dm_fh_unknown_n); print(fh_est[, c("category", "boundary", "or", "se", "ci95_lower", "ci95_upper", "ci_ratio_upper_lower")]); print(gvif)
  invisible(list(diagnostic = ppo_diagnostic, or = model2_ppo_or, stability = stability, tests = tests,
    model1_vs_model2 = model1_vs_model2, out_dir = out))
}
