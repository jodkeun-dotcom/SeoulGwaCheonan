# 저장소 루트에서 source("R/run_backward_step0.R", encoding = "UTF-8") 후 run_backward_step0() 실행
# 민서 #32 3단계: 후진제거 0단계(시작 모형)만 실행한다. #40 3절 "시작 모형(0단계)에서 먼저 할 일" 1–4번:
#   1. 시작 모형 적합과 4절 점검(R/check_start_model.R, PR #44)
#   2. 3주차 진단 기준 §2–§4의 정식 비례오즈 진단(진단 모형 X = 시작 모형 X 전체)
#   3. 가족력 외 위반 신호·불안정이 있으면 제거 p값을 쓰기 전에 멈추고 공동 검토(구조 자동 변경 없음)
#   4. 시작 모형의 비만 유형 OR 3개를 고정 기록(#41 누적 변화율의 기준값)
# 1단계(변수 단위 검정·제거)는 이 파일에서 실행하지 않는다. 0단계 결과를 조은 독립 진단과 대조하고
# 팀이 확인한 뒤 시작한다. 그래서 변수 단위 제거 검정(F·p)은 계산하지 않는다.
# 공개 저장은 집계 결과만 한다. 모형 객체·개인별 예측값은 저장하지 않는다.
if (dir.exists(".Rlib")) .libPaths(c(normalizePath(".Rlib"), .libPaths()))

run_backward_step0 <- function(out_dir = file.path("reports", "backward_elimination", "step0")) {
  for (p in c("haven", "survey", "VGAM", "svyVGAM"))
    if (!requireNamespace(p, quietly = TRUE)) stop("먼저 setup_week3.R을 실행하세요.", call. = FALSE)
  alpha_signal <- 0.05                      # 3주차 진단 기준 §4: 진단 신호의 참고 경계

  # 0-1. 시작 모형 적합·4절 점검(PR #44와 같은 코드). 실패하면 여기서 멈춘다.
  source("R/check_start_model.R", encoding = "UTF-8")
  tmp <- tempfile("start_check_"); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  chk <- check_start_model(out_dir = tmp)
  if (!chk$all_pass) stop("시작 모형 4절 점검 실패: estimation_failure_stop. 후진제거를 시작하지 않습니다.", call. = FALSE)

  source("R/finalize_candidates.R", encoding = "UTF-8")
  tmp2 <- tempfile("candidate_final_"); on.exit(unlink(tmp2, recursive = TRUE), add = TRUE)
  z <- finalize_candidates(out_dir = tmp2)
  source("R/make_survey_design.R", encoding = "UTF-8")
  old <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(old), add = TRUE)
  raw <- read_knhanes_2024(); a <- make_analysis_data(raw)
  x <- names(z$values)
  stopifnot(length(x) == 19L, z$n == 3914L)
  for (k in x) raw[[k]] <- z$values[[k]]
  raw$dm_stage <- a$dm_stage; raw$start_complete <- z$complete
  design <- subset(make_knhanes_design(raw), start_complete)
  design_df <- survey::degf(design)
  stopifnot(nrow(design$variables) == 3914L, design_df == chk$design_df)

  warnings <- character()
  capture <- function(expr) withCallingHandlers(expr, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
  m <- capture(svyVGAM::svy_vglm(reformulate(x, "dm_stage"), design = design,
    family = VGAM::cumulative(parallel = FALSE ~ dm_fh, reverse = TRUE),
    control = VGAM::vglm.control(maxit = 100, epsilon = 1e-9)))
  b <- coef(m); V <- vcov(m)[names(b), names(b), drop = FALSE]
  slopes <- names(b)[!grepl("^\\(Intercept\\)", names(b))]
  df2 <- design_df - length(slopes)
  stopifnot(length(slopes) == 37L, df2 == chk$df2, m$fit@iter < 100)

  wald <- function(C, label, role) {
    stopifnot(identical(colnames(C), names(b)))
    zz <- drop(C %*% b); S <- C %*% V %*% t(C); q <- nrow(C)
    stopifnot(qr(C)$rank == q, qr(S, tol = 1e-10)$rank == q)
    Fst <- drop(crossprod(zz, solve(S, zz))) / q
    data.frame(test = label, role = role, F = Fst, numerator_df = q, denominator_df = df2,
      p = pf(Fst, q, df2, lower.tail = FALSE), row.names = NULL)
  }

  # 0-2. 정식 비례오즈 진단: 누적 이분형 응답을 쌓은 설계 기반 진단(3주차 진단 기준 §2–§3)
  stack <- rbind(
    transform(raw, threshold = factor("above_normal", c("above_normal", "diabetes")), y_high = as.integer(dm_stage) > 1),
    transform(raw, threshold = factor("diabetes", c("above_normal", "diabetes")), y_high = as.integer(dm_stage) > 2))
  sd <- subset(survey::svydesign(ids = ~psu, strata = ~kstrata, weights = ~wt_itvex, data = stack, nest = TRUE),
    start_complete)
  stopifnot(nrow(sd$variables) == 2L * 3914L, survey::degf(sd) == design_df)
  dfit <- capture(survey::svyglm(reformulate(paste0("threshold * (", paste(x, collapse = " + "), ")"), "y_high"),
    sd, family = quasibinomial()))
  p_x <- length(slopes) - 2L                # 진단 모형의 X 기울기 수(가족력 2대비는 한 번만)
  stopifnot(dfit$converged, dfit$rank == 2L * p_x + 2L, length(coef(dfit)) == dfit$rank, all(is.finite(coef(dfit))),
    dfit$df.residual == survey::degf(sd) - (dfit$rank - 1L), dfit$df.residual > 0)
  diagnose <- function(vars, label, role) {
    t <- survey::regTermTest(dfit, reformulate(paste0("threshold:", vars)), method = "Wald", df = dfit$df.residual)
    data.frame(test = label, role = role, F = as.numeric(t$Ftest), numerator_df = as.integer(t$df),
      denominator_df = as.numeric(t$ddf), p = as.numeric(t$p), row.names = NULL)
  }
  others <- setdiff(x, "dm_fh")
  po <- rbind(
    diagnose("dm_fh", "family", "protocol: family relaxation"),
    diagnose(others, "remaining_joint", "protocol: remaining constraints with free family"),
    diagnose(x, "all", "original overall diagnostic"),
    do.call(rbind, lapply(others, function(v) diagnose(v, v, "exploratory only"))))
  stopifnot(po$numerator_df[1:3] == c(2L, p_x - 2L, p_x))
  # 적합된 부분 비례오즈 자체의 가족력 경계 차이(보조, 2df)
  Cfh <- matrix(0, 2, length(b), dimnames = list(NULL, names(b)))
  for (j in 1:2) { term <- c("dm_fh있음", "dm_fh모름")[j]; Cfh[j, paste0(term, ":1")] <- 1; Cfh[j, paste0(term, ":2")] <- -1 }
  po <- rbind(po, wald(Cfh, "family_boundary_difference_in_fitted_PPO", "supplementary"))

  remaining_p <- po$p[po$test == "remaining_joint"]
  signal <- remaining_p <= alpha_signal || length(warnings) > 0
  decision <- if (signal) "assumption_review_stop" else "step0_passed_await_team_check"

  # 0-4. 시작 모형 비만 유형 OR(3개 대비) 고정 기록. 추론 자유도 = 설계 df − 기울기 수
  ob <- grep("^obesity_type", slopes, value = TRUE); stopifnot(length(ob) == 3L)
  se <- sqrt(diag(V))[ob]; crit <- stats::qt(.975, df2)
  start_or <- data.frame(contrast = ob, reference = levels(z$values$obesity_type)[1], log_OR_start = unname(b[ob]),
    SE = unname(se), OR = unname(exp(b[ob])), lower = unname(exp(b[ob] - crit * se)),
    upper = unname(exp(b[ob] + crit * se)), denominator_df = df2, row.names = NULL)

  summary <- data.frame(item = c("표본", "실제 설계 자유도", "시작 모형 기울기 수", "주 모형 분모 자유도",
      "4절 점검(PR #44 코드)", "진단 모형 rank", "진단 모형 분모 자유도", "적합 경고 수",
      "나머지 제약 공동 진단 p", "가족력 외 위반 신호(p ≤ 0.05 또는 경고)", "0단계 결과", "1단계 이후"),
    value = c("3,914", design_df, length(slopes), df2, "통과", dfit$rank, dfit$df.residual, length(unique(warnings)),
      formatC(remaining_p, digits = 4, format = "g"), ifelse(signal, "있음", "없음"), decision,
      "실행 안 함(조은 진단 대조·팀 확인 후)"), stringsAsFactors = FALSE)

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  save <- function(d, fn) { con <- file(file.path(out_dir, fn), open = "wb"); on.exit(close(con))
    utils::write.csv(d, con, row.names = FALSE) }
  save(summary, "step0_summary.csv"); save(po, "po_diagnostic.csv")
  save(start_or, "start_obesity_or.csv")
  write_step0_readme(out_dir, summary, po, start_or, decision, unique(warnings), alpha_signal)
  message("후진제거 0단계: ", decision, " (나머지 제약 공동 진단 p = ", formatC(remaining_p, digits = 4, format = "g"),
    "). 1단계 이후는 실행하지 않음. 저장: ", out_dir)
  invisible(list(summary = summary, po = po, start_or = start_or,
    decision = decision, warnings = unique(warnings), diagnostic_rank = dfit$rank, diagnostic_df = dfit$df.residual))
}

write_step0_readme <- function(out_dir, summary, po, start_or, decision, warnings, alpha) {
  f4 <- function(v) trimws(formatC(v, digits = 4, format = "g"))
  f2 <- function(v) trimws(formatC(round(v, 2), format = "f", digits = 2))
  fp <- function(v) ifelse(v < 0.001, "< 0.001", trimws(formatC(v, format = "f", digits = 3)))
  row <- function(d) paste0("| ", apply(d, 1, paste, collapse = " | "), " |")
  prot <- po[po$role != "exploratory only", ]; expl <- po[po$role == "exploratory only", ]
  tab <- function(d) data.frame(d$test, d$role, f2(d$F), d$numerator_df, d$denominator_df, fp(d$p))
  orr <- data.frame(start_or$contrast, f2(start_or$OR), paste0(f2(start_or$lower), "–", f2(start_or$upper)), start_or$denominator_df)
  verdict <- if (decision == "assumption_review_stop")
    "**0단계 결과: 가족력 외 위반 신호가 있어 `assumption_review_stop`. #40 3절 0단계 3번에 따라 제거 p값을 쓰기 전에 멈추고 공동 검토한다. 비례오즈 구조는 자동으로 바꾸지 않는다.**"
  else "**0단계 결과: 시작 모형 4절 점검 통과, 가족력 외 나머지 제약 공동 진단에서 위반 신호 없음(p > 0.05). p > 0.05는 가정 충족의 증명이 아니다(3주차 진단 기준 §4). 1단계는 조은 독립 진단과 대조하고 팀이 확인한 뒤 시작한다.**"
  rep <- c("# 후진제거 0단계: 시작 모형 적합·안정성·정식 비례오즈 진단 (#32 3단계, 민서)", "",
    "확정 기준 #40 3절 \"시작 모형(0단계)에서 먼저 할 일\" 1–4번만 실행한 결과다. **후진제거 1단계(변수 단위 검정·제거)는 실행하지 않았고 변수 단위 제거 검정값도 계산하지 않았다.** 0단계 결과를 조은의 독립 진단과 대조하고 팀이 확인한 뒤 1단계를 시작한다.", "",
    verdict, "",
    "## 요약 (`step0_summary.csv`)", "", "| 항목 | 값 |", "|---|---|", row(summary), "",
    "- 4절 점검(rank·수렴·분리 신호·추정 안정성·추론 자유도)은 [시작 모형 점검](../../start_model_check/README.md)(PR #44)의 `check_start_model()`을 그대로 다시 실행해 통과를 확인했다.", "",
    "## 정식 비례오즈 진단 (`po_diagnostic.csv`)", "",
    "3주차 진단 기준 §2–§3과 같은 방법이다. 전체 6,997명에서 개인별로 `Y > 정상`, `Y = 당뇨병` 두 행을 만들고 원래 층·PSU·가중치를 공유한 설계에서 3,914명을 고른 뒤, `svyglm(y_high ~ threshold * (X 19개), quasibinomial)`을 적합해 경계×X 상호작용을 설계 기반 공동 Wald F로 검정했다. 분모 자유도는 진단 설계 `degf` − (`rank` − 1)이다.", "",
    "| 검정 | 역할 | F | 분자 df | 분모 df | p |", "|---|---|---:|---:|---:|---:|", row(tab(prot)), "",
    "- `family`: 가족력 두 대비의 경계 차이(완화 필요성). `remaining_joint`: 가족력 차이를 허용한 상태에서 나머지 기울기가 두 경계에서 같은지(0단계 판정에 쓰는 검정). `all`: 원래 전체 진단(참고).",
    "- `family_boundary_difference_in_fitted_PPO`: 적합된 부분 비례오즈 모형 안의 가족력 경계별 계수 차이(보조, 주 모형 분모 df 사용).",
    paste0("- 판정 경계는 α = ", alpha, "(참고 경계, 3주차 진단 기준 §4). 나머지 제약 공동 진단 p ≤ ", alpha, " 또는 적합 경고가 있으면 위반 신호로 보고 멈춘다."), "",
    "### 변수별 경계 차이 (탐색용)", "",
    "나머지 공동 진단의 원인을 살피는 탐색 자료다. 개별 비유의 결과를 모아 가정 충족을 주장하지 않고, 이 표로 구조를 바꾸지 않는다.", "",
    "| 변수 | 역할 | F | 분자 df | 분모 df | p |", "|---|---|---:|---:|---:|---:|", row(tab(expl)), "",
    "## 시작 모형 비만 유형 OR 고정 기록 (`start_obesity_or.csv`)", "",
    "#41 누적 변화율의 기준값(시작 모형)이다. CSV에는 반올림 전 log OR을 보존한다. 기준군은 BMI 비만 아님·복부비만(복부비만 단독군). 95% CI는 t(분모 df) 기준.", "",
    "| 대비 | OR | 95% CI | 분모 df |", "|---|---:|---|---:|", row(orr), "",
    "이 OR은 19개 후보를 모두 넣은 시작 모형 값이며 최종 결과가 아니다. 선택 과정을 보정한 확증적 결과로 해석하지 않는다.", "",
    paste0("적합 경고: ", if (length(warnings)) paste(warnings, collapse = "; ") else "없음", "."), "",
    "## 다음 단계", "",
    "1. 조은의 시작 모형 정식 비례오즈 진단과 이 표(`po_diagnostic.csv`)를 대조한다.",
    "2. 팀이 0단계 결과를 확인하면 #40 3절 1단계부터 후진제거를 실행한다(변수 단위 검정, 최대 p 후보, #41 `effect_change_decision()`).", "",
    "## 재실행", "", "```r", "source(\"R/run_backward_step0.R\", encoding = \"UTF-8\")", "run_backward_step0()",
    "source(\"tests/test_backward_step0.R\", encoding = \"UTF-8\")", "```", "",
    "원시자료·모형 객체·개인별 예측값은 저장하지 않는다. 인원은 3,914명 전체만 쓴다.")
  con <- file(file.path(out_dir, "README.md"), open = "wb"); on.exit(close(con))
  writeLines(enc2utf8(rep), con, useBytes = TRUE)
}
