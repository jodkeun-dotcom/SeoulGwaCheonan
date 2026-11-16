# 저장소 루트에서 source("R/check_start_model.R", encoding = "UTF-8") 후 check_start_model() 실행
# 민서 #32 2단계: 시작 모형(최종 후보 19개, 새 공통표본 3,914명)을 실제로 적합해
# rank·수렴·분리·추정 안정성·추론 자유도를 점검한다. 후진제거는 하지 않는다.
# #40·#41 확정·병합 시점까지 결과를 보지 않았고, 이 점검도 비만 유형 OR·변수별 p값·F값은 계산·저장하지 않는다.
# 수치적 추정 가능성 점검이며, 정식 비례오즈 진단(#40 3절 0단계 2번)은 포함하지 않는다.
# 공개 저장은 진단 집계만 한다. 모형 객체·계수·개인별 예측값은 저장하지 않는다.
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))

# 판정 기준(실행 전에 고정). #40 4절과 같은 허용오차를 쓴다.
start_model_rules <- list(maxit = 100L, epsilon = 1e-9, prob_tol = 1e-8, rank_tol = 1e-10,
  restart_tol = 1e-5, large_coef = 10, large_se = 10)

check_start_model <- function(out_dir = file.path("reports", "start_model_check")) {
  for (p in c("haven", "survey", "VGAM", "svyVGAM"))
    if (!requireNamespace(p, quietly = TRUE)) stop("먼저 setup_week3.R을 실행하세요.", call. = FALSE)
  R <- start_model_rules
  source("R/finalize_candidates.R", encoding = "UTF-8")
  tmp <- tempfile("candidate_final_"); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  z <- finalize_candidates(out_dir = tmp)
  source("R/make_survey_design.R", encoding = "UTF-8")
  old <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(old), add = TRUE)

  # 1. 설계와 표본: 전체 6,997명으로 설계를 만든 뒤 새 공통표본 subset ------------------------------
  raw <- read_knhanes_2024(); a <- make_analysis_data(raw)
  x <- names(z$values)
  stopifnot(nrow(raw) == 6997L, length(x) == 19L, x[1:3] == c("obesity_type", "age", "sex"),
    identical(x, z$spec$variable), z$n == 3914L, sum(z$complete) == 3914L)
  for (k in x) raw[[k]] <- z$values[[k]]
  raw$dm_stage <- a$dm_stage; raw$start_complete <- z$complete
  design <- subset(make_knhanes_design(raw), start_complete)
  dat <- design$variables
  stopifnot(nrow(dat) == 3914L, !anyNA(dat[, c("dm_stage", x)]), nlevels(dat$dm_stage) == 3L)
  design_df <- survey::degf(design)

  # 2. 시작 모형: 가족력만 경계별(부분 비례오즈), 나머지 공통 기울기 -------------------------------
  f <- reformulate(x, "dm_stage")
  fit <- function(parallel, coefstart = NULL) {
    w <- character()
    m <- withCallingHandlers(svyVGAM::svy_vglm(f, design = design,
      family = VGAM::cumulative(parallel = parallel, reverse = TRUE),
      control = VGAM::vglm.control(maxit = R$maxit, epsilon = R$epsilon), coefstart = coefstart),
      warning = function(e) { w <<- c(w, conditionMessage(e)); invokeRestart("muffleWarning") })
    list(model = m, warnings = unique(w))
  }
  main <- fit(FALSE ~ dm_fh)
  m <- main$model; b <- coef(m)
  is_slope <- !grepl("^\\(Intercept\\)", names(b)); slopes <- names(b)[is_slope]
  df2 <- design_df - length(slopes)

  # 제약 구조: 가족력 두 대비만 경계별 2계수, 나머지는 공통 1계수
  cons <- VGAM::constraints(m$fit); sn <- setdiff(names(cons), "(Intercept)")
  fh <- grep("^dm_fh", sn, value = TRUE)
  structure_ok <- length(fh) == 2L &&
    all(vapply(cons[fh], function(k) identical(unname(k), diag(2)), logical(1))) &&
    all(vapply(cons[setdiff(sn, fh)], function(k) identical(unname(k), matrix(1, 2, 1)), logical(1)))

  # 변수별 계수 묶음(범주 더미 전체, 가족력은 2대비 × 2경계)
  groups <- lapply(x, function(k) slopes[startsWith(slopes, k)])
  names(groups) <- x
  stopifnot(identical(sort(unlist(groups, use.names = FALSE)), sort(slopes)),
    !anyDuplicated(unlist(groups)), length(slopes) == sum(z$spec$n_coef),
    vapply(groups, length, 1L) == z$spec$n_coef)

  # 3. 한 적합의 점검(시작 모형·재시작 적합 공통) -------------------------------------------------
  check_fit <- function(r) {
    mm <- r$model; bb <- coef(mm); V <- vcov(mm)[names(bb), names(bb), drop = FALSE]
    se <- sqrt(pmax(diag(V), 0)); ev <- eigen(V, symmetric = TRUE, only.values = TRUE)$values
    cv <- eigen(stats::cov2cor(V), symmetric = TRUE, only.values = TRUE)$values
    sv <- eigen(stats::cov2cor(V[is_slope, is_slope]), symmetric = TRUE, only.values = TRUE)$values
    p <- VGAM::fitted(mm$fit); eta <- VGAM::predict(mm$fit)
    Xv <- VGAM::model.matrix(mm$fit, type = "vlm")
    list(iterations = mm$fit@iter, warnings = length(r$warnings),
      all_finite = all(is.finite(c(bb, V))), x_rank = qr(Xv)$rank, x_cols = ncol(Xv),
      min_cov_eigen = min(ev), cor_eigen_ratio = min(cv) / max(cv), slope_eigen_ratio = min(sv) / max(sv),
      max_abs_slope = max(abs(bb[is_slope])), max_slope_se = max(se[is_slope]),
      n_large_slope = sum(abs(bb[is_slope]) > R$large_coef), n_large_se = sum(se[is_slope] > R$large_se),
      min_prob = min(p), max_prob = max(p), max_rowsum_error = max(abs(rowSums(p) - 1)),
      monotonicity_violations = sum(eta[, 1] < eta[, 2] - R$prob_tol), coef = bb)
  }
  pass_fit <- function(k) k$iterations < R$maxit && k$warnings == 0L && k$all_finite &&
    k$x_rank == k$x_cols && k$min_cov_eigen > 0 && k$min_prob >= -R$prob_tol && k$max_prob <= 1 + R$prob_tol &&
    k$max_rowsum_error <= R$prob_tol && k$monotonicity_violations == 0L
  k0 <- check_fit(main)

  # 4. 변수 단위 검정 행렬 rank(검정값은 계산하지 않음) --------------------------------------------
  V0 <- vcov(m)[names(b), names(b), drop = FALSE]
  se0 <- sqrt(pmax(diag(V0), 0))
  var_rank <- do.call(rbind, lapply(x, function(k) {
    S <- V0[groups[[k]], groups[[k]], drop = FALSE]; q <- nrow(S)
    ev <- eigen(stats::cov2cor(S), symmetric = TRUE, only.values = TRUE)$values
    data.frame(variable = k, q = q, rank = qr(S, tol = R$rank_tol)$rank, cor_eigen_ratio = min(ev) / max(ev),
      max_se = max(se0[groups[[k]]]), n_large_se = sum(se0[groups[[k]]] > R$large_se))
  }))
  var_rank$pass <- var_rank$rank == var_rank$q & var_rank$n_large_se == 0L

  # 5. 재시작 안정성: 일반 비례오즈 적합값·그 절반에서 다시 적합(#40 4절) ---------------------------
  po <- fit(TRUE); bp <- coef(po$model)
  po_start <- vapply(names(b), function(nm) {
    base <- sub(":[12]$", "", nm)
    if (nm %in% names(bp)) bp[[nm]] else if (base %in% names(bp)) bp[[base]] else NA_real_
  }, numeric(1))
  stopifnot(!anyNA(po_start))
  starts <- list(po_fit = po_start, po_fit_half = po_start * .5, start_fit_half = b * .5)
  restart <- do.call(rbind, lapply(names(starts), function(s) {
    r <- fit(FALSE ~ dm_fh, coefstart = unname(starts[[s]])); k <- check_fit(r)
    stopifnot(identical(names(k$coef), names(b)))
    data.frame(start = s, iterations = k$iterations, warnings = k$warnings, passes_fit_checks = pass_fit(k),
      max_coef_difference = max(abs(k$coef - b)))
  }))
  restart$pass <- restart$passes_fit_checks & restart$max_coef_difference < R$restart_tol

  # 6. 요약표 --------------------------------------------------------------------------------
  num <- function(v) trimws(formatC(v, digits = 4, format = "g"))
  checks <- data.frame(stringsAsFactors = FALSE, area = c(
      "표본·설계", "표본·설계", "추론 자유도", "추론 자유도", "추론 자유도", "구조",
      "rank", "rank", "rank", "수렴", "수렴", "수렴",
      "분리", "분리", "분리", "분리",
      "추정 안정성", "추정 안정성", "추정 안정성", "추정 안정성", "추정 안정성", "추정 안정성"),
    check = c("새 공통표본 인원", "Y·후보 결측", "실제 설계 자유도 degf(design)", "기울기 계수 수",
      "분모 자유도(설계 df − 기울기 수)", "가족력만 경계별, 나머지 공통 기울기",
      "VLM 설계행렬 rank / 열 수", "공분산 최소 고유값", "변수 단위 검정 행렬 rank 부족 변수 수",
      "반복 수(최대 100)", "적합 경고 수", "계수·공분산 유한",
      "기울기 절댓값 최댓값", "기울기 절댓값 > 10인 계수 수", "기울기 SE 최댓값", "기울기 SE > 10인 계수 수",
      "적합 확률 범위 [최소, 최대]", "확률 행 합 최대 오차", "누적확률 단조성 위반 수",
      "공분산 상관행렬 고유값 비(최소/최대, 절편 포함)", "공분산 상관행렬 고유값 비(기울기만)",
      "재시작 3회 최대 계수 차이"),
    result = c(format(nrow(dat), big.mark = ","), "0", as.character(design_df), as.character(length(slopes)),
      as.character(df2), ifelse(structure_ok, "예", "아니오"),
      paste0(k0$x_rank, " / ", k0$x_cols), num(k0$min_cov_eigen), as.character(sum(!var_rank$rank == var_rank$q)),
      as.character(k0$iterations), as.character(k0$warnings), ifelse(k0$all_finite, "예", "아니오"),
      num(k0$max_abs_slope), as.character(k0$n_large_slope), num(k0$max_slope_se), as.character(k0$n_large_se),
      paste0("[", num(k0$min_prob), ", ", num(k0$max_prob), "]"), num(k0$max_rowsum_error),
      as.character(k0$monotonicity_violations), num(k0$cor_eigen_ratio), num(k0$slope_eigen_ratio),
      num(max(restart$max_coef_difference))),
    criterion = c("3,914", "0", "참고: #39 계산 161", "37(#39)", "> 0", "#40 1절",
      "같음", "> 0", "0(tol 1e-10)", "< 100", "0", "예",
      "참고(매우 크면 분리 신호)", "0", "참고", "0",
      "[−1e-8, 1 + 1e-8]", "≤ 1e-8", "0", "참고(0에 가까우면 불안정)", "참고", "< 1e-5, 각 재적합도 모든 점검 통과"),
    pass = c(nrow(dat) == 3914L, TRUE, design_df > 0, length(slopes) == 37L, df2 > 0, structure_ok,
      k0$x_rank == k0$x_cols, k0$min_cov_eigen > 0, all(var_rank$rank == var_rank$q),
      k0$iterations < R$maxit, k0$warnings == 0L, k0$all_finite,
      NA, k0$n_large_slope == 0L, NA, k0$n_large_se == 0L,
      k0$min_prob >= -R$prob_tol && k0$max_prob <= 1 + R$prob_tol, k0$max_rowsum_error <= R$prob_tol,
      k0$monotonicity_violations == 0L, NA, NA, all(restart$pass)))
  all_pass <- all(checks$pass, na.rm = TRUE) && all(var_rank$pass)
  versions <- data.frame(package = c("R", "survey", "VGAM", "svyVGAM"),
    version = c(as.character(getRversion()), vapply(c("survey", "VGAM", "svyVGAM"),
      function(p) as.character(utils::packageVersion(p)), character(1))))

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  save <- function(d, fn) { con <- file(file.path(out_dir, fn), open = "wb"); on.exit(close(con))
    utils::write.csv(d, con, row.names = FALSE) }
  var_out <- var_rank; var_out$cor_eigen_ratio <- num(var_out$cor_eigen_ratio); var_out$max_se <- num(var_out$max_se)
  rs_out <- restart; rs_out$max_coef_difference <- num(rs_out$max_coef_difference)
  save(checks, "start_model_checks.csv"); save(var_out, "variable_rank_check.csv")
  save(rs_out, "restart_stability.csv"); save(versions, "package_versions.csv")
  write_start_model_readme(out_dir, checks, var_rank, restart, all_pass, main$warnings)
  message("시작 모형 점검 ", if (all_pass) "통과" else "실패 항목 있음", ": 3,914명, 기울기 ", length(slopes),
    "개, 설계 df ", design_df, ", 분모 df ", df2, ". 저장: ", out_dir)
  invisible(list(checks = checks, variables = var_rank, restart = restart, all_pass = all_pass,
    warnings = main$warnings, design_df = design_df, df2 = df2))
}

write_start_model_readme <- function(out_dir, checks, var_rank, restart, all_pass, warnings) {
  row <- function(d) paste0("| ", apply(d, 1, paste, collapse = " | "), " |")
  ck <- checks; ck$pass <- ifelse(is.na(ck$pass), "참고", ifelse(ck$pass, "통과", "**실패**"))
  vr <- var_rank; vr$cor_eigen_ratio <- trimws(formatC(vr$cor_eigen_ratio, digits = 3, format = "g"))
  vr$max_se <- trimws(formatC(vr$max_se, digits = 3, format = "g")); vr$pass <- ifelse(vr$pass, "통과", "**실패**")
  rs <- restart; rs$max_coef_difference <- trimws(formatC(rs$max_coef_difference, digits = 3, format = "g"))
  rs$passes_fit_checks <- ifelse(rs$passes_fit_checks, "예", "아니오"); rs$pass <- ifelse(rs$pass, "통과", "**실패**")
  rep <- c("# 시작 모형 적합 점검 (#32 2단계, 민서)", "",
    paste0("#32 2단계 \"시작 모형 실제 적합으로 rank·수렴·분리·추정 안정성·추론 자유도 점검\" 결과다. ",
      "최종 후보 19개(#39)를 모두 넣은 시작 모형을 새 공통표본 3,914명에서 실제로 적합했다. ",
      "**후진제거는 하지 않았고, 비만 유형 OR·변수별 p값·F값은 계산하거나 저장하지 않았다.** ",
      "#40(검정·종료 규칙)·#41(교란 보호 규칙)이 확정·병합(2026-11-16)될 때까지 이 결과를 보고 규칙을 정하지 않았고, 이 점검에서도 그 값들은 보지 않았다."), "",
    paste0("**결론: ", if (all_pass) paste0("이 점검 범위(수치적 추정 가능성: rank·수렴·분리 신호·추정 안정성·추론 자유도)는 모두 통과했다. ",
        "시작 모형의 정식 비례오즈 진단(#40 3절 0단계 2번)과 필요한 공동 검토를 마치기 전에는 후진제거를 시작하지 않는다.")
      else "실패 항목이 있어 후진제거를 시작하지 않는다(#40 4절에 따라 공동 검토).", "**"), "",
    "## 모형", "",
    "- 표본·설계: 전체 6,997명으로 `wt_itvex`·`kstrata`·`psu` 설계를 만든 뒤 `subset()`으로 3,914명 선택. `survey.lonely.psu = \"fail\"`, `survey.adjust.domain.lonely = FALSE`(실행 후 원래대로).",
    "- 엔진: `svyVGAM::svy_vglm` + `VGAM::cumulative(parallel = FALSE ~ dm_fh, reverse = TRUE)`, `vglm.control(maxit = 100, epsilon = 1e-9)`. 가족력만 경계별, 나머지 18개 변수는 공통 기울기(#40 1절).",
    "- 코딩·기준 범주: #39 `finalize_candidates()` 그대로(비만 유형 기준 복부비만 단독군, 수면 7–8시간 등).", "",
    "## 점검 결과 (`start_model_checks.csv`)", "",
    "| 영역 | 점검 | 결과 | 기준 | 판정 |", "|---|---|---|---|---|", row(ck), "",
    "- 분리: 범주형 X × Y 최소 칸은 #39 [`final_sample_xy_cell_check.csv`](../candidate_final/final_sample_xy_cell_check.csv)에서 24명·빈 칸 0개로 확인했다. 여기서는 실제 적합에서 계수·SE가 비정상적으로 커지는지(준분리 신호)와 적합 확률이 0·1에 붙는지를 봤다. 두 가지 모두 신호 점검이며 분리가 없음을 수학적으로 증명하는 것은 아니다.",
    "- 기울기 절댓값·SE 최댓값은 어느 변수인지 밝히지 않은 요약값이다. 연속형(나이·좌식시간)은 원 단위 그대로라 계수 크기는 단위에 따라 다르다.",
    "- 상관행렬 고유값 비는 절편을 포함하면 작아진다. 실행 중 확인한 결과 상관이 가장 큰 쌍은 두 절편끼리(약 0.98)였고, 나이를 원 단위(중심화 안 함)로 넣어 나이 계수와 절편의 상관도 컸다(약 −0.79). 그래서 기울기만의 비와 변수별 비(아래 표)를 함께 본다. 둘 다 판정 기준이 아니라 참고값이며, 연속형은 #40대로 원 단위를 유지한다.",
    "- 추론 자유도: 분모 자유도 = 실제 `degf(design)` − 기울기 수(3주차 규칙, #40 2절). 후진제거 중 변수가 빠지면 다시 계산한다.", "",
    "## 변수 단위 검정 행렬 rank (`variable_rank_check.csv`)", "",
    "변수마다 계수 묶음(범주 더미 전체, 가족력은 2대비 × 2경계 = 4개)의 설계 기반 공분산 블록이 full rank인지 확인했다. 후진제거의 변수 단위 Wald 검정이 계산 가능한지 보는 것이며 F·p는 계산하지 않았다.", "",
    "| 변수 | 계수 수 q | rank | 상관 고유값 비 | SE 최댓값 | SE > 10 | 판정 |", "|---|---:|---:|---:|---:|---:|---|", row(vr), "",
    "## 재시작 안정성 (`restart_stability.csv`)", "",
    "#40 4절 방식대로 초기값을 바꿔 다시 적합했다. 각 재적합이 모든 적합 점검을 통과하고 원래 해와의 최대 계수 차이가 1e-5 미만이어야 통과다.", "",
    "| 초기값 | 반복 수 | 경고 수 | 적합 점검 통과 | 최대 계수 차이 | 판정 |", "|---|---:|---:|---|---:|---|", row(rs), "",
    "- `po_fit`: 일반 비례오즈 적합값(가족력은 두 경계에 같은 값), `po_fit_half`: 그 절반, `start_fit_half`: 시작 모형 해의 절반.", "",
    paste0("적합 경고: ", if (length(warnings)) paste(warnings, collapse = "; ") else "없음", "."), "",
    "## 이 점검에 포함하지 않은 것", "",
    "- 시작 모형의 정식 비례오즈 진단(3주차 진단 기준 §2, #40 3절 0단계 2번): 이 점검에는 포함하지 않았다. 민서 후진제거 0단계(PR #47)에서 실행했고, 조은 독립 진단(PR #46)과 수치가 일치했다. 팀 확인 전까지 후진제거 1단계는 실행하지 않는다.",
    "- 다중공선성(VIF 등)·축소 모형 진단: #32 3단계 조은 담당.",
    "- 비만 유형 OR·변수별 검정값: 후진제거 실행 기록에서 처음 계산한다.", "",
    "## 공개 기준", "",
    "인원은 3,914명 전체만 쓰고 1–4명 칸은 없다. 모형 객체·계수·개인별 예측값은 저장하지 않는다.", "",
    "## 재실행", "", "```r", "source(\"R/check_start_model.R\", encoding = \"UTF-8\")", "check_start_model()",
    "source(\"tests/test_start_model_check.R\", encoding = \"UTF-8\")", "```", "",
    "`R/finalize_candidates.R`(#39)는 반환값에 메모리 속 후보 값·완전사례 여부(`values`, `pool`, `complete`)를 추가했다. #43과 같은 한 줄 변경이며 #39 출력 파일은 바뀌지 않는다.")
  con <- file(file.path(out_dir, "README.md"), open = "wb"); on.exit(close(con))
  writeLines(enc2utf8(rep), con, useBytes = TRUE)
}
