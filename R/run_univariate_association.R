# 세은 #32 3단계: 확정 후보 19개의 후보별 단순 회귀(보정 없음) 관련성 확인표.
# 기준: docs/univariate_association_role.md(#42). 변수 선택에 쓰지 않는다(#38·#40·#41).
# 같은 새 공통표본 3,914명, 전체 설계 후 subset, svy_vglm + cumulative(reverse = TRUE),
# 가족력만 경계별. 다중검정 보정 없음. 개인별 값·모형 객체는 저장하지 않는다.
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))

run_univariate_association <- function(out_dir = "reports/univariate_association") {
  for (p in c("haven", "survey", "VGAM", "svyVGAM"))
    if (!requireNamespace(p, quietly = TRUE)) stop("먼저 setup_week3.R을 실행하세요.")
  source("R/finalize_candidates.R", encoding = "UTF-8")
  tmp <- tempfile("candidate_final_"); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  z <- finalize_candidates(out_dir = tmp)
  old <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(old), add = TRUE)
  raw <- read_knhanes_2024(); a <- make_analysis_data(raw)
  vars <- names(z$values)
  stopifnot(length(vars) == 19L, z$n == 3914L, identical(a$step_obesity, z$pool))
  for (k in vars) raw[[k]] <- z$values[[k]]
  raw$dm_stage <- a$dm_stage; raw$final_complete <- z$complete
  design <- subset(make_knhanes_design(raw), final_complete)
  ddf_design <- survey::degf(design)
  stopifnot(nrow(design$variables) == 3914L, !anyNA(design$variables$dm_stage))

  # 누적 이분형 응답을 쌓은 진단 설계(3주차 진단 기준 §2). 같은 사람의 두 행은 같은 PSU.
  stack <- rbind(transform(raw, threshold = factor("above_normal", c("above_normal", "diabetes")),
      y_high = as.integer(dm_stage) > 1),
    transform(raw, threshold = factor("diabetes", c("above_normal", "diabetes")), y_high = as.integer(dm_stage) > 2))
  stacked <- subset(survey::svydesign(ids = ~psu, strata = ~kstrata, weights = ~wt_itvex, data = stack, nest = TRUE),
                    final_complete)

  ors <- list(); tests <- list()
  for (v in vars) {
    warns <- character()
    capture <- function(expr) withCallingHandlers(expr, warning = function(w) {
      warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") })
    fam <- if (v == "dm_fh") VGAM::cumulative(parallel = FALSE ~ dm_fh, reverse = TRUE) else
      VGAM::cumulative(parallel = TRUE, reverse = TRUE)
    fit <- capture(svyVGAM::svy_vglm(reformulate(v, "dm_stage"), design = design, family = fam,
      control = VGAM::vglm.control(maxit = 100, epsilon = 1e-9)))
    b <- coef(fit); s <- names(b)[!grepl("^\\(Intercept\\)", names(b))]; V <- vcov(fit)
    q <- length(s); df2 <- ddf_design - q; se <- sqrt(diag(V))[s]; crit <- qt(.975, df2)
    # 적합 점검(#40 4절과 같은 허용오차). 실패해도 숨기지 않고 표에 기록한다.
    pr <- VGAM::fitted(fit$fit); eta <- VGAM::predict(fit$fit)
    ev <- eigen(V, symmetric = TRUE, only.values = TRUE)$values
    S <- V[s, s, drop = FALSE]
    ok <- c(converged = fit$fit@iter < 100, no_warning = length(warns) == 0,
      finite = all(is.finite(c(b, V))), cov_pd = min(ev) > 0,
      rank_ok = qr(S, tol = 1e-10)$rank == q,
      prob_ok = min(pr) >= -1e-8 && max(pr) <= 1 + 1e-8 && max(abs(rowSums(pr) - 1)) <= 1e-8,
      monotone = all(eta[, 1] - eta[, 2] >= -1e-8), df_ok = df2 > 0)
    W <- if (ok[["rank_ok"]]) drop(crossprod(b[s], solve(S, b[s]))) else NA_real_
    Fst <- W / q
    # 비례오즈 점검: 가족력은 이미 경계별이라 제외(#42 2절).
    po <- c(F = NA, df1 = NA, df2 = NA, p = NA)
    if (v != "dm_fh") {
      sfit <- capture(survey::svyglm(reformulate(paste0("threshold * ", v), "y_high"), stacked, family = quasibinomial()))
      stopifnot(sfit$converged, sfit$df.residual == survey::degf(stacked) - (sfit$rank - 1L))
      t <- survey::regTermTest(sfit, reformulate(paste0("threshold:", v)), method = "Wald", df = sfit$df.residual)
      po <- c(F = as.numeric(t$Ftest), df1 = t$df, df2 = t$ddf, p = as.numeric(t$p))
    }
    lv <- if (is.factor(design$variables[[v]])) levels(design$variables[[v]]) else NULL
    term <- sub(":[12]$", "", s); level <- if (is.null(lv)) rep("1단위 증가", q) else sub(paste0("^", v), "", term)
    n_level <- if (is.null(lv)) rep(NA_integer_, q) else
      as.integer(table(design$variables[[v]])[level])
    ors[[v]] <- data.frame(variable = v, coefficient = s, level = level,
      reference = if (is.null(lv)) "" else lv[1],
      threshold = ifelse(grepl(":1$", s), "전단계 이상 vs 정상", ifelse(grepl(":2$", s), "당뇨병 vs 정상·전단계", "두 경계 공통")),
      n_level_unweighted = n_level, estimate = unname(b[s]), SE = unname(se),
      OR_보정없음 = unname(exp(b[s])), lower_보정없음 = unname(exp(b[s] - crit * se)),
      upper_보정없음 = unname(exp(b[s] + crit * se)), p_coef = unname(2 * pt(-abs(b[s] / se), df2)),
      denominator_df = df2, row.names = NULL)
    tests[[v]] <- data.frame(variable = v, structure = if (v == "dm_fh") "가족력만 경계별" else "비례오즈",
      n = nrow(design$variables), slope_parameters = q, design_df = ddf_design,
      F = Fst, numerator_df = q, denominator_df = df2, p = pf(Fst, q, df2, lower.tail = FALSE),
      po_F = po[["F"]], po_numerator_df = po[["df1"]], po_denominator_df = po[["df2"]], po_p = po[["p"]],
      po_signal_ref_0.05 = if (v == "dm_fh") NA else po[["p"]] < 0.05,
      iterations = fit$fit@iter, warnings = length(warns), min_cov_eigen = min(ev),
      all_checks_pass = all(ok), failed_checks = paste(names(ok)[!ok], collapse = ";"),
      status = if (all(ok)) (if (isTRUE(v != "dm_fh" && po[["p"]] < 0.05)) "가정 위반 신호" else "정상") else "추정 실패",
      row.names = NULL)
  }
  ors <- do.call(rbind, ors); tests <- do.call(rbind, tests)
  stopifnot(nrow(tests) == 19L, all(tests$denominator_df == ddf_design - tests$slope_parameters))
  # 공개 기준: 범주별 비가중 인원에 1~4명이 있으면 멈춘다(#39 기준 최소 범주 127명).
  if (any(ors$n_level_unweighted %in% 1:4)) stop("범주별 인원에 1–4명 칸이 있습니다.")

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  save <- function(d, f) { con <- file(file.path(out_dir, f), open = "wb"); on.exit(close(con))
    utils::write.csv(d, con, row.names = FALSE, fileEncoding = "UTF-8") }
  save(ors, "univariate_or.csv"); save(tests, "univariate_tests.csv")
  save(data.frame(package = c("R", "survey", "VGAM", "svyVGAM"),
    version = c(as.character(getRversion()), vapply(c("survey", "VGAM", "svyVGAM"),
      function(p) as.character(utils::packageVersion(p)), ""))), "package_versions.csv")
  message("후보별 단순 회귀 19개 완료(3,914명, 설계 df ", ddf_design, "). 점검 통과 ",
          sum(tests$all_checks_pass), "/19. 저장: ", out_dir)
  invisible(list(or = ors, tests = tests))
}
