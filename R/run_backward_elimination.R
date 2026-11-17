# 저장소 루트에서 source("R/run_backward_elimination.R", encoding = "UTF-8") 후 run_backward_elimination() 실행
# 민서 #32 3단계: 확정 규칙에 따른 후진제거 1단계 이후 실행.
#   기본 기준 #38(docs/backward_elimination_policy.md), 검정·동률·종료·실패 #40(docs/backward_elimination_test_rules.md),
#   교란 보호·누적 감시 #41(docs/confounding_retention_policy.md, R/effect_change_decision.R).
# 0단계(시작 모형 점검·정식 비례오즈 진단·시작 OR 고정)는 PR #47에서 통과했고 팀이 확인했다. 여기서는 같은
# 시작 모형을 다시 적합해 시작값을 쓰고, 1단계부터 제거를 진행한다. 결과를 보고 규칙을 바꾸지 않는다.
# 공개 저장은 집계 결과만 한다. 모형 객체·개인별 예측값은 저장하지 않는다.
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))

be_rules <- list(alpha = 0.05, maxit = 100L, epsilon = 1e-9, prob_tol = 1e-8, rank_tol = 1e-10,
  restart_tol = 1e-5, tie_tol = 1e-10, forced = c("obesity_type", "age", "sex"))

# 일반 비례오즈 계수(가족력 대비당 1개)를 부분 비례오즈 계수 배치(가족력 대비당 경계 2개)로 펼친다.
# 부분 비례오즈 적합 성공 여부와 관계없이 초기값을 만들 수 있게 이름 규칙만으로 만든다(#40 4절 재시도).
be_po_start <- function(bp, has_fh) {
  nm <- names(bp)
  out <- lapply(seq_along(bp), function(i)
    if (has_fh && startsWith(nm[i], "dm_fh")) stats::setNames(rep(bp[[i]], 2), paste0(nm[i], c(":1", ":2")))
    else stats::setNames(bp[[i]], nm[i]))
  unlist(out)
}

# rules·inject는 테스트 전용 인자다. 실제 실행은 기본값(be_rules, 주입 없음)만 쓴다.
# inject = list(vars = 변수 묶음, mode = "fit_error_base" | "fit_error_always" | "check_error_base")
run_backward_elimination <- function(out_dir = file.path("reports", "backward_elimination", "elimination"),
                                     rules = be_rules, inject = NULL) {
  for (p in c("haven", "survey", "VGAM", "svyVGAM"))
    if (!requireNamespace(p, quietly = TRUE)) stop("먼저 setup_week3.R을 실행하세요.", call. = FALSE)
  R <- rules
  source("R/effect_change_decision.R", encoding = "UTF-8")
  source("R/finalize_candidates.R", encoding = "UTF-8")
  tmp <- tempfile("candidate_final_"); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  z <- finalize_candidates(out_dir = tmp)
  source("R/make_survey_design.R", encoding = "UTF-8")
  old <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(old), add = TRUE)

  # 표본·설계: 시작 전에 고정한 3,914명. 변수를 제거해도 표본을 늘리지 않는다(#40 1절).
  raw <- read_knhanes_2024(); a <- make_analysis_data(raw)
  order_list <- z$spec$variable                       # #39 final_candidate_list.csv 순서(동률 2순위)
  stopifnot(length(order_list) == 19L, identical(order_list, names(z$values)), z$n == 3914L,
    identical(order_list[1:3], c("obesity_type", "age", "sex")), all(R$forced %in% order_list))
  max_removals <- length(setdiff(order_list, R$forced))   # #40 5절: 시작 시 제거 가능 변수 수(기본 16)
  for (k in order_list) raw[[k]] <- z$values[[k]]
  raw$dm_stage <- a$dm_stage; raw$start_complete <- z$complete
  design <- subset(make_knhanes_design(raw), start_complete)
  design_df <- survey::degf(design); n <- nrow(design$variables)
  stopifnot(n == 3914L, design_df == 161)

  # 적합: 가족력이 있으면 가족력만 경계별, 없으면 일반 비례오즈(#40 1절). 경고는 실패로 기록.
  injected <- function(vars, coefstart, modes) !is.null(inject) && setequal(vars, inject$vars) &&
    inject$mode %in% modes && (inject$mode == "fit_error_always" || is.null(coefstart))
  fit_model <- function(vars, coefstart = NULL) {
    w <- character()
    par <- if ("dm_fh" %in% vars) FALSE ~ dm_fh else TRUE
    m <- tryCatch({
      if (injected(vars, coefstart, c("fit_error_base", "fit_error_always"))) stop("테스트용 주입 오류(적합)")
      withCallingHandlers(svyVGAM::svy_vglm(reformulate(vars, "dm_stage"), design = design,
        family = VGAM::cumulative(parallel = par, reverse = TRUE),
        control = VGAM::vglm.control(maxit = R$maxit, epsilon = R$epsilon), coefstart = coefstart),
      warning = function(e) { w <<- c(w, conditionMessage(e)); invokeRestart("muffleWarning") })
    }, error = function(e) structure(list(message = conditionMessage(e)), class = "fit_error"))
    list(model = m, vars = vars, warnings = unique(w),
      inject_check = injected(vars, coefstart, "check_error_base"))
  }
  failed_check <- function(reason) list(pass = FALSE, reason = reason, iterations = NA, warnings = NA,
    min_cov_eigen = NA, eigen_ratio = NA, prob_ok = FALSE)
  groups_of <- function(slopes, vars) {
    g <- lapply(vars, function(k) slopes[startsWith(slopes, k)]); names(g) <- vars
    stopifnot(!anyDuplicated(unlist(g)), setequal(unlist(g, use.names = FALSE), slopes))
    g
  }
  # #40 4절 실패 정의. 허용오차는 판정에만 쓰고 값을 고치지 않는다.
  # 점검 중 오류도 같은 실패·재시도 경로로 보낸다.
  check_fit <- function(f) tryCatch(check_fit_raw(f), error = function(e) failed_check(paste("점검 오류:", conditionMessage(e))))
  check_fit_raw <- function(f) {
    if (inherits(f$model, "fit_error")) return(failed_check(paste("적합 오류:", f$model$message)))
    if (isTRUE(f$inject_check)) stop("테스트용 주입 오류(점검)")
    m <- f$model; b <- coef(m); V <- vcov(m)[names(b), names(b), drop = FALSE]
    slopes <- names(b)[!grepl("^\\(Intercept\\)", names(b))]
    g <- groups_of(slopes, f$vars); df2 <- design_df - length(slopes)
    fin <- all(is.finite(c(b, V)))
    ev <- if (fin) eigen(V, symmetric = TRUE, only.values = TRUE)$values else NA
    rank_ok <- fin && all(vapply(g, function(s) qr(V[s, s, drop = FALSE], tol = R$rank_tol)$rank == length(s), logical(1)))
    p <- VGAM::fitted(m$fit); eta <- VGAM::predict(m$fit)
    prob_ok <- all(is.finite(p)) && min(p) >= -R$prob_tol && max(p) <= 1 + R$prob_tol &&
      max(abs(rowSums(p) - 1)) <= R$prob_tol && all(eta[, 1] - eta[, 2] >= -R$prob_tol)
    cond <- c(iterations = m$fit@iter < R$maxit, warnings = length(f$warnings) == 0L, finite = fin,
      cov_pd = fin && min(ev) > 0, rank = rank_ok, probability = prob_ok, df2 = df2 > 0)
    list(pass = all(cond), reason = if (all(cond)) "" else paste(names(cond)[!cond], collapse = ";"),
      iterations = m$fit@iter, warnings = length(f$warnings), min_cov_eigen = if (fin) min(ev) else NA,
      eigen_ratio = if (fin) min(ev) / max(ev) else NA, prob_ok = prob_ok, b = b, V = V, slopes = slopes,
      groups = g, df2 = df2)
  }
  # 실패 시 대응 1(#40 4절): 일반 비례오즈 적합값과 그 절반에서 재적합. 둘 다 모든 점검을 통과하고
  # 서로 최대 계수 차이 < 1e-5일 때만 성공으로 보고 첫 재적합을 쓴다.
  # 기본 부분 비례오즈 적합이 실패해도(오류 포함) 초기값을 만들 수 있도록, 일반 비례오즈 적합값을
  # 이름 규칙으로 펼친다. 실패 시 이유를 돌려준다.
  retry_fit <- function(vars) {
    pom <- tryCatch(suppressWarnings(svyVGAM::svy_vglm(reformulate(vars, "dm_stage"), design = design,
      family = VGAM::cumulative(parallel = TRUE, reverse = TRUE),
      control = VGAM::vglm.control(maxit = R$maxit, epsilon = R$epsilon))), error = function(e) NULL)
    if (is.null(pom)) return(list(ok = FALSE, reason = "재시도 실패: 일반 비례오즈 초기값 적합 오류"))
    start <- be_po_start(coef(pom), "dm_fh" %in% vars)
    r1 <- fit_model(vars, unname(start)); r2 <- fit_model(vars, unname(start) * .5)
    k1 <- check_fit(r1); k2 <- check_fit(r2)
    if (!k1$pass || !k2$pass)
      return(list(ok = FALSE, reason = paste0("재시도 실패: 초기값 재적합 점검 미통과(", k1$reason, " / ", k2$reason, ")")))
    if (!identical(names(k1$b), names(start)))
      return(list(ok = FALSE, reason = "재시도 실패: 초기값 계수 배치 불일치"))
    d <- max(abs(k1$b - k2$b))
    if (d >= R$restart_tol) return(list(ok = FALSE, reason = paste0("재시도 실패: 두 재적합 차이 ", signif(d, 3))))
    list(ok = TRUE, fit = r1, check = k1, reason = "")
  }
  fit_checked <- function(vars) {
    f <- fit_model(vars); k <- check_fit(f); retried <- FALSE
    if (!k$pass) {
      first <- k$reason; r <- retry_fit(vars); retried <- TRUE
      if (r$ok) { f <- r$fit; k <- r$check; k$reason <- paste0("기본 적합 실패(", first, ") 후 재시도 성공") }
      else k$reason <- paste0("기본 적합 실패(", first, "); ", r$reason)
    }
    list(fit = f, check = k, retried = retried)
  }
  # 변수 단위 설계 기반 공동 Wald F(#40 2절). 분모 df = 실제 degf − 현재 모형 기울기 수.
  var_tests <- function(k, vars) do.call(rbind, lapply(vars, function(v) {
    s <- k$groups[[v]]; bb <- k$b[s]; S <- k$V[s, s, drop = FALSE]; q <- length(s)
    ok <- qr(S, tol = R$rank_tol)$rank == q
    Fst <- if (ok) drop(crossprod(bb, solve(S, bb))) / q else NA_real_
    data.frame(variable = v, q = q, F = Fst, numerator_df = q, denominator_df = k$df2,
      p = if (ok) pf(Fst, q, k$df2, lower.tail = FALSE) else NA_real_, rank_ok = ok)
  }))
  ob_names <- function(k) k$groups[["obesity_type"]]
  ob_or <- function(k, step, label) {
    s <- ob_names(k); se <- sqrt(diag(k$V))[s]; crit <- stats::qt(.975, k$df2)
    data.frame(step = step, model = label, contrast = s, log_OR = unname(k$b[s]), SE = unname(se),
      OR = unname(exp(k$b[s])), lower = unname(exp(k$b[s] - crit * se)), upper = unname(exp(k$b[s] + crit * se)),
      denominator_df = k$df2, row.names = NULL)
  }

  # 시작 모형(0단계와 같은 모형). 0단계에서 통과했으므로 여기서 실패하면 그대로 멈춘다.
  st <- fit_checked(order_list)
  if (!st$check$pass) stop("시작 모형 재적합이 4절 점검을 통과하지 못했습니다: ", st$check$reason, call. = FALSE)
  beta_start <- st$check$b[ob_names(st$check)]

  current <- st; current_vars <- order_list; protected <- character(); removed <- character()
  tests_log <- list(); attempts_log <- list(); changes_log <- list(); models_log <- list(); stop_type <- NA
  stop_detail <- ""; step <- 0L
  model_row <- function(step, cur) data.frame(step = step, n = n, design_df = design_df,
    slope_parameters = length(cur$check$slopes), df2 = cur$check$df2, variables = paste(cur$fit$vars, collapse = ", "),
    n_variables = length(cur$fit$vars), structure = if ("dm_fh" %in% cur$fit$vars) "가족력만 경계별" else "일반 비례오즈",
    iterations = cur$check$iterations, warnings = cur$check$warnings, min_cov_eigen = cur$check$min_cov_eigen,
    eigen_ratio = cur$check$eigen_ratio, prob_check = cur$check$prob_ok, retried = cur$retried)
  models_log[[1]] <- model_row(0L, current)
  or_log <- list(ob_or(current$check, 0L, "current"))

  repeat {
    step <- step + 1L
    # 최대 제거 횟수는 제거 채택 수에 적용한다. 모두 제거한 뒤의 마지막 종료 판정 반복은 허용한다.
    if (length(removed) > max_removals) stop("제거 채택 수가 시작 시 제거 가능 변수 수를 넘었습니다.", call. = FALSE)
    k <- current$check
    # 1. 현재 모형 누적 감시(#41): 현재 vs 시작 비만 유형 OR 변화 ≥ 10%면 새 제거 시도 전에 멈춘다.
    dc <- k$b[names(beta_start)] - beta_start
    if (any(dc >= log1p(.10) - 1e-12 | dc <= log1p(-.10) + 1e-12)) {
      stop_type <- "cumulative_monitor_stop"; stop_detail <- "현재 모형 누적 변화율 ≥ 10%"; break }
    # 2. 남은 모든 변수의 변수 단위 검정(필수 유지·보호 변수도 기록)
    tt <- var_tests(k, current_vars)
    tt$role <- ifelse(tt$variable %in% R$forced, "필수 유지", ifelse(tt$variable %in% protected, "교란 보호", "제거 가능"))
    tt$step <- step
    if (any(is.na(tt$p) & tt$role == "제거 가능")) {
      tests_log[[step]] <- tt; stop_type <- "estimation_failure_stop"; stop_detail <- "변수 단위 검정 행렬 rank 부족 또는 p 계산 불가"; break }
    cand <- tt[tt$role == "제거 가능" & tt$p > R$alpha, ]
    tt$tie_set <- ""; tt$attempt_order <- NA_integer_
    # 3. p > 0.05인 제거 가능 변수가 없으면 정상 종료
    if (!nrow(cand)) { tests_log[[step]] <- tt; stop_type <- "normal_end"
      stop_detail <- if (any(tt$role == "교란 보호" & tt$p > R$alpha)) "남은 p > 0.05 변수는 모두 교란 보호" else "p > 0.05인 제거 가능 변수 없음"
      break }
    # 4–6. 최대 p 후보부터(동률: q 큰 순, 그다음 목록 뒤쪽) 시험 축소 모형으로 교란 점검
    adopted <- FALSE; attempt <- 0L
    while (nrow(cand)) {
      maxp <- max(cand$p); tie <- cand[cand$p >= maxp - R$tie_tol, ]
      tie <- tie[order(-tie$q, -match(tie$variable, order_list)), ]
      v <- tie$variable[1]; attempt <- attempt + 1L
      tt$attempt_order[tt$variable == v] <- attempt
      if (nrow(tie) > 1L) tt$tie_set[tt$variable %in% tie$variable] <- paste(tie$variable, collapse = " > ")
      trial <- fit_checked(setdiff(current_vars, v))
      base <- data.frame(step = step, attempt = attempt, variable = v, p = tt$p[tt$variable == v],
        tie_set = if (nrow(tie) > 1L) paste(tie$variable, collapse = " > ") else "",
        trial_pass = trial$check$pass, trial_reason = trial$check$reason, trial_iterations = trial$check$iterations,
        trial_warnings = trial$check$warnings, trial_min_cov_eigen = trial$check$min_cov_eigen,
        trial_eigen_ratio = trial$check$eigen_ratio, trial_prob_check = trial$check$prob_ok, trial_retried = trial$retried)
      if (!trial$check$pass) {
        attempts_log[[length(attempts_log) + 1L]] <- cbind(base, effect_action = NA, effect_reason = NA,
          max_step_change_pct = NA, max_current_cumulative_pct = NA, max_trial_cumulative_pct = NA,
          action = "중단", reason = "시험 축소 모형 추정 실패(자동 제거 안 함)")
        stop_type <- "estimation_failure_stop"; stop_detail <- paste0(v, " 시험 축소 모형: ", trial$check$reason); break }
      ec <- effect_change_decision(beta_start, k$b[names(beta_start)], trial$check$b[names(beta_start)])
      changes_log[[length(changes_log) + 1L]] <- data.frame(step = step, attempt = attempt, variable = v,
        contrast = names(beta_start), log_OR_start = unname(beta_start), log_OR_current = unname(k$b[names(beta_start)]),
        log_OR_trial = unname(trial$check$b[names(beta_start)]), ec$changes[, -1], row.names = NULL)
      action <- switch(ec$action, protect = "교란 보호", stop_review = "중단", remove_eligible = "제거 채택")
      attempts_log[[length(attempts_log) + 1L]] <- cbind(base, effect_action = ec$action, effect_reason = ec$reason,
        max_step_change_pct = max(ec$changes$step_change_pct),
        max_current_cumulative_pct = max(ec$changes$current_cumulative_change_pct),
        max_trial_cumulative_pct = max(ec$changes$trial_cumulative_change_pct), action = action,
        reason = switch(ec$action, protect = "단계 변화율 ≥ 10%", stop_review = "누적 감시(#41 2절)",
          remove_eligible = "p > 0.05, 변화율 모두 10% 미만"))
      if (ec$action == "protect") { protected <- c(protected, v); cand <- cand[cand$variable != v, ]; next }
      if (ec$action == "stop_review") { stop_type <- "cumulative_monitor_stop"
        stop_detail <- paste0(v, " 시험 모형 누적 변화율 ≥ 10%(시험 모형 미채택)"); break }
      # 7. 제거 채택: 시험 축소 모형(처음부터 적합)을 새 현재 모형으로
      removed <- c(removed, v); current <- trial; current_vars <- trial$fit$vars; adopted <- TRUE; break
    }
    tt$role[tt$variable %in% protected & tt$role == "제거 가능"] <- "교란 보호"
    tests_log[[step]] <- tt
    if (!is.na(stop_type)) break
    if (!adopted) { stop_type <- "normal_end"; stop_detail <- "남은 p > 0.05 변수는 모두 교란 보호"; break }
    models_log[[length(models_log) + 1L]] <- model_row(step, current)
    or_log[[length(or_log) + 1L]] <- ob_or(current$check, step, "current")
  }

  # 결과 모형(정상 종료 모형 또는 중단 시점의 직전 유효 모형)의 정식 비례오즈 진단(#40 5절)과 전체 OR
  final <- current; fk <- final$check; fv <- final$fit$vars
  stack <- rbind(
    transform(raw, threshold = factor("above_normal", c("above_normal", "diabetes")), y_high = as.integer(dm_stage) > 1),
    transform(raw, threshold = factor("diabetes", c("above_normal", "diabetes")), y_high = as.integer(dm_stage) > 2))
  sd <- subset(survey::svydesign(ids = ~psu, strata = ~kstrata, weights = ~wt_itvex, data = stack, nest = TRUE),
    start_complete)
  dw <- character()
  dfit <- withCallingHandlers(survey::svyglm(reformulate(paste0("threshold * (", paste(fv, collapse = " + "), ")"),
    "y_high"), sd, family = quasibinomial()), warning = function(e) { dw <<- c(dw, conditionMessage(e)); invokeRestart("muffleWarning") })
  p_x <- length(fk$slopes) - if ("dm_fh" %in% fv) 2L else 0L
  stopifnot(dfit$converged, dfit$rank == 2L * p_x + 2L, dfit$df.residual == survey::degf(sd) - (dfit$rank - 1L))
  diagnose <- function(vars, label, role) {
    t <- survey::regTermTest(dfit, reformulate(paste0("threshold:", vars)), method = "Wald", df = dfit$df.residual)
    data.frame(test = label, role = role, F = as.numeric(t$Ftest), numerator_df = as.integer(t$df),
      denominator_df = as.numeric(t$ddf), p = as.numeric(t$p), row.names = NULL)
  }
  others <- setdiff(fv, "dm_fh")
  po_final <- rbind(
    if ("dm_fh" %in% fv) diagnose("dm_fh", "family", "protocol: family relaxation"),
    diagnose(others, "remaining_joint", "protocol: remaining constraints with free family"),
    diagnose(fv, "all", "original overall diagnostic"),
    do.call(rbind, lapply(others, function(v) diagnose(v, v, "exploratory only"))))
  final_signal <- po_final$p[po_final$test == "remaining_joint"] <= R$alpha || length(dw) > 0
  se <- sqrt(diag(fk$V))[fk$slopes]; crit <- stats::qt(.975, fk$df2)
  owner <- vapply(fk$slopes, function(s) names(fk$groups)[vapply(fk$groups, function(g) s %in% g, logical(1))], "")
  refs <- vapply(fv, function(v) if (is.factor(z$values[[v]])) levels(z$values[[v]])[1] else "연속형", "")
  final_or <- data.frame(variable = unname(owner), coefficient = fk$slopes, reference = unname(refs[owner]),
    log_OR = unname(fk$b[fk$slopes]), SE = unname(se), OR = unname(exp(fk$b[fk$slopes])),
    lower = unname(exp(fk$b[fk$slopes] - crit * se)), upper = unname(exp(fk$b[fk$slopes] + crit * se)),
    denominator_df = fk$df2, row.names = NULL)
  final_tests <- var_tests(fk, fv)
  final_tests$role <- ifelse(final_tests$variable %in% R$forced, "필수 유지",
    ifelse(final_tests$variable %in% protected, "교란 보호", "유지(p ≤ 0.05)"))

  tests <- do.call(rbind, tests_log)
  attempts <- if (length(attempts_log)) do.call(rbind, attempts_log) else data.frame(step = integer(), attempt = integer(),
    variable = character(), p = numeric(), tie_set = character(), max_step_change_pct = numeric(),
    max_current_cumulative_pct = numeric(), max_trial_cumulative_pct = numeric(), action = character())
  changes <- if (length(changes_log)) do.call(rbind, changes_log) else NULL
  models <- do.call(rbind, models_log); ors <- do.call(rbind, or_log)
  summary <- data.frame(item = c("표본", "실제 설계 자유도", "시작 변수 수 / 기울기 수", "결과 모형 변수 수 / 기울기 수",
      "결과 모형 분모 자유도", "제거 순서", "교란 보호 변수", "종료 종류(stop_type)", "종료 사유",
      "결과 모형 나머지 제약 공동 진단 p", "결과 모형 진단 신호(p ≤ 0.05 또는 경고)", "결과 모형 구조"),
    value = c(format(n, big.mark = ","), design_df, paste0("19 / ", length(st$check$slopes)),
      paste0(length(fv), " / ", length(fk$slopes)), fk$df2,
      if (length(removed)) paste(removed, collapse = " → ") else "없음",
      if (length(protected)) paste(protected, collapse = ", ") else "없음", stop_type, stop_detail,
      formatC(po_final$p[po_final$test == "remaining_joint"], digits = 4, format = "g"), ifelse(final_signal, "있음", "없음"),
      if ("dm_fh" %in% fv) "가족력만 경계별" else "일반 비례오즈"), stringsAsFactors = FALSE)

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  save <- function(d, fn) { con <- file(file.path(out_dir, fn), open = "wb"); on.exit(close(con))
    utils::write.csv(d, con, row.names = FALSE) }
  save(summary, "summary.csv"); save(tests, "step_variable_tests.csv"); save(attempts, "step_attempts.csv")
  if (!is.null(changes)) save(changes, "step_effect_changes.csv")
  save(models, "step_models.csv"); save(ors, "step_obesity_or.csv")
  save(final_tests, "final_variable_tests.csv"); save(final_or, "final_model_or.csv"); save(po_final, "final_po_diagnostic.csv")
  out <- list(summary = summary, tests = tests, attempts = attempts, changes = changes, models = models, ors = ors,
    final_tests = final_tests, final_or = final_or, po_final = po_final, stop_type = stop_type, removed = removed,
    protected = protected, final_vars = fv, final_signal = final_signal, diag_warnings = unique(dw))
  write_be_readme(out_dir, out)
  message("후진제거: ", stop_type, ". 제거 ", length(removed), "개(", paste(removed, collapse = " → "), "), 보호 ",
    length(protected), "개, 결과 모형 변수 ", length(fv), "개. 저장: ", out_dir)
  invisible(out)
}

write_be_readme <- function(out_dir, r) {
  f2 <- function(v) trimws(formatC(round(v, 2), format = "f", digits = 2))
  fp <- function(v) ifelse(is.na(v), "NA", ifelse(v < 0.001, "< 0.001", trimws(formatC(v, format = "f", digits = 3))))
  row <- function(d) paste0("| ", apply(d, 1, paste, collapse = " | "), " |")
  att <- r$attempts
  att_tab <- if (!nrow(att)) data.frame("–", "–", "제거 시도 없음", "", "", "", "", "", "") else data.frame(att$step, att$attempt, att$variable, fp(att$p), ifelse(att$tie_set == "", "", att$tie_set),
    f2(att$max_step_change_pct), f2(att$max_current_cumulative_pct), f2(att$max_trial_cumulative_pct), att$action)
  ft <- r$final_tests
  ft_tab <- data.frame(ft$variable, ft$role, ft$q, f2(ft$F), paste0(ft$numerator_df, ", ", ft$denominator_df), fp(ft$p))
  fo <- r$final_or
  lev <- substring(fo$coefficient, nchar(fo$variable) + 1L)
  fo_tab <- data.frame(fo$variable, ifelse(lev == "", "1단위 증가", lev), fo$reference,
    f2(fo$OR), paste0(f2(fo$lower), "–", f2(fo$upper)))
  po <- r$po_final[r$po_final$role != "exploratory only", ]
  po_tab <- data.frame(po$test, f2(po$F), paste0(po$numerator_df, ", ", po$denominator_df), fp(po$p))
  so <- r$ors; so_tab <- data.frame(so$step, sub("^obesity_type", "", so$contrast), f2(so$OR),
    paste0(f2(so$lower), "–", f2(so$upper)))
  st <- r$stop_type
  head <- switch(st,
    normal_end = "**정상 종료(`normal_end`)**: p > 0.05인 제거 가능 변수가 더 없다. 결과 모형은 최종 정식 진단과 함께 공동 검토 대상이며, 이 실행만으로 최종 채택 모형이 되지 않는다.",
    cumulative_monitor_stop = "**누적 감시 중단(`cumulative_monitor_stop`)**: #41 2절 처리 원칙에 따라 직전 유효 모형을 '누적 감시 중단 시점의 모형'으로 보존·보고한다. 정상 종료·최종 채택 모형으로 자동 처리하지 않고, 제거를 자동 재개하지 않는다.",
    estimation_failure_stop = "**추정 실패 중단(`estimation_failure_stop`)**: 원인을 해결하지 않은 모형을 결과·최종 모형으로 채택하지 않는다. 공동 검토한다.",
    paste0("**종료 종류: ", st, "**"))
  rep <- c("# 후진제거 실행 결과 (#32 3단계, 민서)", "",
    "확정 규칙 #38(기본 기준)·#40(검정·동률·종료·실패)·#41(교란 보호·누적 감시)을 그대로 적용한 실행 기록이다. 0단계(PR #47)를 팀이 확인한 뒤 1단계부터 실행했다. 실행 중 규칙을 바꾸지 않았다.", "",
    head, "",
    "## 요약 (`summary.csv`)", "", "| 항목 | 값 |", "|---|---|", row(r$summary), "",
    "## 제거 시도 기록 (`step_attempts.csv`, `step_effect_changes.csv`)", "",
    "단계마다 p > 0.05인 제거 가능 변수 중 p가 가장 큰 변수를 뺀 시험 축소 모형을 실제로 적합하고, 비만 유형 3개 대비의 OR 변화율로 `effect_change_decision()`(#41)을 적용했다. 변화율은 3개 대비 중 최댓값이다(대비별 값은 CSV).", "",
    "| 단계 | 시도 | 변수 | 변수 전체 p | 동률 집합 | 단계 변화율(%) | 현재 누적(%) | 시험 누적(%) | 조치 |",
    "|---:|---:|---|---:|---|---:|---:|---:|---|", row(att_tab), "",
    "- 단계 변화율 = 시험 vs 현재, 현재 누적 = 현재 vs 시작, 시험 누적 = 시험 vs 시작. 10% 기준은 OR 상대 변화다(#41 2절).",
    "- 단계별 모든 변수의 변수 단위 검정(필수 유지·보호 변수 포함)은 `step_variable_tests.csv`, 단계별 현재 모형 적합 점검은 `step_models.csv`에 있다.", "",
    "## 결과 모형", "",
    paste0("변수 ", length(r$final_vars), "개: ", paste(r$final_vars, collapse = ", "), "."), "",
    "### 변수 단위 검정 (`final_variable_tests.csv`)", "",
    "| 변수 | 역할 | q | F | df | p |", "|---|---|---:|---:|---|---:|", row(ft_tab), "",
    "### OR (95% CI) (`final_model_or.csv`)", "",
    "가족력은 `:1` = 전단계 이상 vs 정상, `:2` = 당뇨병 vs 정상·전단계. CI는 t(결과 모형 분모 df) 기준.", "",
    "| 변수 | 범주 | 기준 | OR | 95% CI |", "|---|---|---|---:|---|", row(fo_tab), "",
    "### 정식 비례오즈 진단 (`final_po_diagnostic.csv`)", "",
    "0단계와 같은 방법(3주차 진단 기준 §2–§3, 진단 모형 X = 결과 모형 X 전체). 변수별 탐색 진단은 CSV에 있다.", "",
    "| 검정 | F | df | p |", "|---|---:|---|---:|", row(po_tab), "",
    paste0("나머지 제약 공동 진단 신호: ", ifelse(r$final_signal, "**있음 → 구조를 자동으로 바꾸지 않고 공동 검토**", "없음(p > 0.05). 가정 충족의 증명은 아니다"), "."), "",
    "## 단계별 비만 유형 OR (`step_obesity_or.csv`)", "",
    "| 단계 | 대비 | OR | 95% CI |", "|---:|---|---:|---|", row(so_tab), "",
    "## 해석 주의", "",
    "- 후진제거로 고른 뒤의 p값·CI는 선택 과정을 보정한 확증적 결과가 아니다(#32 공동 완료 기준). 탐색적 분석으로 보고한다.",
    "- 기존 모형 3(원래 3,968명)과 그 결과는 그대로 보존한다. 결과 모형과 기존 모형 3의 주·보조 역할은 팀 공동 검토로 정한다.",
    "- 결과 모형의 독립 재적합·진단·세 모형 비교는 #32 3단계 조은 담당이다.", "",
    "## 재실행", "", "```r", "source(\"R/run_backward_elimination.R\", encoding = \"UTF-8\")", "run_backward_elimination()",
    "source(\"tests/test_backward_elimination.R\", encoding = \"UTF-8\")", "```", "",
    "원시자료·모형 객체·개인별 예측값은 저장하지 않는다. 인원은 3,914명 전체만 쓴다.")
  con <- file(file.path(out_dir, "README.md"), open = "wb"); on.exit(close(con))
  writeLines(enc2utf8(rep), con, useBytes = TRUE)
}
