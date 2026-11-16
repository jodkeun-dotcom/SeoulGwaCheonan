# 세은 #32 3단계: 확정 후보 19개의 후보별 단순 회귀(보정 없음) 관련성 확인표.
# 기준: docs/univariate_association_role.md(#42). 변수 선택에 쓰지 않는다(#38·#40·#41).
# 같은 새 공통표본 3,914명, 전체 설계 후 subset, svy_vglm + cumulative(reverse = TRUE),
# 가족력만 경계별. 다중검정 보정 없음. 개인별 값·모형 객체는 저장하지 않는다.
# 한 후보에서 오류·점검 실패가 나도 멈추지 않고 그 후보 행에 실패 단계·사유를 남긴 뒤 다음 후보를 처리한다.
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))

# 후보 하나의 적합·점검·검정. 오류는 단계별로 잡아 표에 기록한다.
# inject: 테스트용. "fit" 또는 "po"를 주면 그 단계에서 일부러 오류를 낸다.
univariate_one <- function(v, design, stacked, ddf_design, inject = NULL) {
  warns <- character()
  capture <- function(expr) withCallingHandlers(expr, warning = function(w) {
    warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") })
  fail <- function(stage, msg) list(stage = stage, msg = conditionMessage(msg))
  lv <- if (is.factor(design$variables[[v]])) levels(design$variables[[v]]) else NULL
  err <- NULL

  # 1) 적합
  fit <- tryCatch({
    if (identical(inject, "fit")) stop("테스트용 주입 오류(fit)")
    fam <- if (v == "dm_fh") VGAM::cumulative(parallel = FALSE ~ dm_fh, reverse = TRUE) else
      VGAM::cumulative(parallel = TRUE, reverse = TRUE)
    capture(svyVGAM::svy_vglm(reformulate(v, "dm_stage"), design = design, family = fam,
      control = VGAM::vglm.control(maxit = 100, epsilon = 1e-9)))
  }, error = function(e) { err <<- fail("fit", e); NULL })

  ok <- c(converged = FALSE, no_warning = FALSE, finite = FALSE, cov_pd = FALSE, rank_ok = FALSE,
          prob_ok = FALSE, monotone = FALSE, df_ok = FALSE)
  s <- character(); b <- numeric(); se <- numeric(); q <- NA_integer_; df2 <- NA_real_
  min_ev <- NA_real_; iter <- NA_integer_
  # 2) 점검: 앞 조건을 통과해야 다음 계산을 한다(비유한 공분산에서 eigen·solve를 부르지 않음).
  if (is.null(err)) tryCatch({
    b <- coef(fit); s <- names(b)[!grepl("^\\(Intercept\\)", names(b))]; V <- vcov(fit)
    q <- length(s); df2 <- ddf_design - q; iter <- fit$fit@iter
    ok[["converged"]] <- iter < 100; ok[["no_warning"]] <- length(warns) == 0
    ok[["finite"]] <- all(is.finite(c(b, V)))
    ok[["df_ok"]] <- df2 > 0
    if (ok[["finite"]]) {
      min_ev <- min(eigen(V, symmetric = TRUE, only.values = TRUE)$values)
      ok[["cov_pd"]] <- min_ev > 0
      ok[["rank_ok"]] <- qr(V[s, s, drop = FALSE], tol = 1e-10)$rank == q
      se <- sqrt(diag(V))[s]
    }
    pr <- VGAM::fitted(fit$fit); eta <- VGAM::predict(fit$fit)
    ok[["prob_ok"]] <- all(is.finite(pr)) && min(pr) >= -1e-8 && max(pr) <= 1 + 1e-8 &&
      max(abs(rowSums(pr) - 1)) <= 1e-8
    ok[["monotone"]] <- all(is.finite(eta)) && all(eta[, 1] - eta[, 2] >= -1e-8)
  }, error = function(e) err <<- fail("checks", e))
  inference_ok <- is.null(err) && all(ok)

  # 3) 변수 전체 Wald F: 추론 전제(모든 점검)를 통과한 경우에만 계산
  Fst <- NA_real_
  if (inference_ok) tryCatch({
    S <- vcov(fit)[s, s, drop = FALSE]
    Fst <- drop(crossprod(b[s], solve(S, b[s]))) / q
  }, error = function(e) { err <<- fail("wald", e); inference_ok <<- FALSE })

  # 4) 비례오즈 점검(가족력 제외). 적합이 정상일 때만 하고, 오류는 따로 기록한다.
  po <- c(F = NA, df1 = NA, df2 = NA, p = NA); po_err <- NULL
  if (v != "dm_fh" && inference_ok) tryCatch({
    if (identical(inject, "po")) stop("테스트용 주입 오류(po)")
    sfit <- capture(survey::svyglm(reformulate(paste0("threshold * ", v), "y_high"), stacked, family = quasibinomial()))
    if (!sfit$converged || sfit$df.residual != survey::degf(stacked) - (sfit$rank - 1L))
      stop("진단 적합 미수렴 또는 자유도 불일치")
    t <- survey::regTermTest(sfit, reformulate(paste0("threshold:", v)), method = "Wald", df = sfit$df.residual)
    po <- c(F = as.numeric(t$Ftest), df1 = t$df, df2 = t$ddf, p = as.numeric(t$p))
    if (!all(is.finite(po))) stop("진단 검정값이 유한하지 않음")
  }, error = function(e) po_err <<- fail("po", e))

  status <- if (!inference_ok) "추정 실패" else if (!is.null(po_err)) "비례오즈 점검 실패" else
    if (isTRUE(v != "dm_fh" && po[["p"]] < 0.05)) "가정 위반 신호" else "정상"
  failed <- c(if (!is.null(err)) err$stage, if (is.null(err) && !all(ok)) "checks", if (!is.null(po_err)) "po")
  msgs <- c(if (!is.null(err)) err$msg, if (is.null(err) && !all(ok)) paste(names(ok)[!ok], collapse = ";"),
            if (!is.null(po_err)) po_err$msg)

  test <- data.frame(variable = v, structure = if (v == "dm_fh") "가족력만 경계별" else "비례오즈",
    n = nrow(design$variables), slope_parameters = q, design_df = ddf_design,
    F = Fst, numerator_df = q, denominator_df = df2,
    p = if (inference_ok) pf(Fst, q, df2, lower.tail = FALSE) else NA_real_,
    po_F = po[["F"]], po_numerator_df = po[["df1"]], po_denominator_df = po[["df2"]], po_p = po[["p"]],
    po_signal_ref_0.05 = if (v == "dm_fh" || is.na(po[["p"]])) NA else po[["p"]] < 0.05,
    iterations = iter, warnings = length(warns), min_cov_eigen = min_ev,
    all_checks_pass = inference_ok, failed_stage = paste(failed, collapse = ";"),
    failure_detail = paste(msgs, collapse = " | "), status = status, row.names = NULL)

  # 범주별 OR: 추론 전제를 통과하지 못하면 OR·CI·p를 NA로 두고 행만 남긴다.
  if (length(s) == 0) {
    or <- data.frame(variable = v, coefficient = NA_character_, level = NA_character_,
      reference = if (is.null(lv)) "" else lv[1], threshold = NA_character_, n_level_unweighted = NA_integer_,
      estimate = NA_real_, SE = NA_real_, OR_보정없음 = NA_real_, lower_보정없음 = NA_real_,
      upper_보정없음 = NA_real_, p_coef = NA_real_, denominator_df = df2, status = status, row.names = NULL)
  } else {
    term <- sub(":[12]$", "", s)
    level <- if (is.null(lv)) rep("1단위 증가", q) else sub(paste0("^", v), "", term)
    crit <- if (inference_ok) qt(.975, df2) else NA_real_
    est <- if (inference_ok) unname(b[s]) else rep(NA_real_, q)
    sev <- if (inference_ok) unname(se) else rep(NA_real_, q)
    or <- data.frame(variable = v, coefficient = s, level = level,
      reference = if (is.null(lv)) "" else lv[1],
      threshold = ifelse(grepl(":1$", s), "전단계 이상 vs 정상", ifelse(grepl(":2$", s), "당뇨병 vs 정상·전단계", "두 경계 공통")),
      n_level_unweighted = if (is.null(lv)) rep(NA_integer_, q) else as.integer(table(design$variables[[v]])[level]),
      estimate = est, SE = sev, OR_보정없음 = exp(est), lower_보정없음 = exp(est - crit * sev),
      upper_보정없음 = exp(est + crit * sev), p_coef = 2 * pt(-abs(est / sev), df2),
      denominator_df = df2, status = status, row.names = NULL)
  }
  list(test = test, or = or)
}

run_univariate_association <- function(out_dir = "reports/univariate_association", inject = list()) {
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

  res <- lapply(vars, function(v) univariate_one(v, design, stacked, ddf_design, inject[[v]]))
  tests <- do.call(rbind, lapply(res, `[[`, "test")); ors <- do.call(rbind, lapply(res, `[[`, "or"))
  stopifnot(nrow(tests) == 19L, identical(tests$variable, vars))
  ok <- tests$all_checks_pass
  stopifnot(all(tests$denominator_df[ok] == ddf_design - tests$slope_parameters[ok]))
  # 공개 기준: 범주별 비가중 인원에 1~4명이 있으면 멈춘다(#39 기준 최소 범주 127명).
  if (any(ors$n_level_unweighted %in% 1:4)) stop("범주별 인원에 1–4명 칸이 있습니다.")

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  save <- function(d, f) { con <- file(file.path(out_dir, f), open = "wb"); on.exit(close(con))
    utils::write.csv(d, con, row.names = FALSE, fileEncoding = "UTF-8") }
  save(ors, "univariate_or.csv"); save(tests, "univariate_tests.csv")
  save(data.frame(package = c("R", "survey", "VGAM", "svyVGAM"),
    version = c(as.character(getRversion()), vapply(c("survey", "VGAM", "svyVGAM"),
      function(p) as.character(utils::packageVersion(p)), ""))), "package_versions.csv")
  message("후보별 단순 회귀 19개 처리(3,914명, 설계 df ", ddf_design, "). 적합 점검 통과 ",
          sum(ok), "/19, 상태: ", paste(names(table(tests$status)), table(tests$status), collapse = ", "),
          ". 저장: ", out_dir)
  invisible(list(or = ors, tests = tests))
}
