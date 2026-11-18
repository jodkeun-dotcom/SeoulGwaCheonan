# 세은 #32 공동 완료 기준: "모든 적합 단계의 공통표본·복합표본 설계·변수 기준 일치 확인".
# 머지된 각 PR의 커밋된 집계 CSV만 읽어 서로 대조한다(원자료·재적합 없음, 누구나 실행 가능).
# 대상: #39 후보·표본, #43 제외표, #44 시작 모형 점검, #45 단순 회귀, #46 시작 모형·기존 모형 3, #47 0단계.
# 후진제거 단계 기록(#49)과 축소 모형 독립 검증(#51)도 대조한다(5절, STEP_LOG가 있을 때).
# 이 도구는 집계값의 일치를 확인한다. 개인별 포함 ID·PSU 배치의 동일성은 원자료로 검증한 각 PR에 근거한다.

check_fit_consistency <- function(out_dir = "reports/fit_consistency", root = ".") {
  rd <- function(f) utils::read.csv(f, fileEncoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
  num <- function(x) as.numeric(gsub(",", "", x))
  kv <- function(d, key, val, k) { x <- d[[val]][d[[key]] == k]; stopifnot(length(x) == 1L); x }
  f <- list(
    spec = "reports/candidate_final/final_candidate_list.csv",
    flow39 = "reports/candidate_final/sample_flow.csv",
    counts39 = "reports/candidate_final/final_sample_category_counts.csv",
    excl = "reports/exclusion_flow/exclusion_flow.csv",
    rel = "reports/exclusion_flow/sample_relation.csv",
    smc = "reports/start_model_check/start_model_checks.csv",
    rank44 = "reports/start_model_check/variable_rank_check.csv",
    rs44 = "reports/start_model_check/restart_stability.csv",
    uni_t = "reports/univariate_association/univariate_tests.csv",
    uni_or = "reports/univariate_association/univariate_or.csv",
    mc46 = "reports/additional_validation/model_comparison.csv",
    or46 = "reports/additional_validation/obesity_OR.csv",
    po46 = "reports/additional_validation/proportional_odds_diagnostic.csv",
    rs46 = "reports/additional_validation/restart_stability.csv",
    s0 = "reports/backward_elimination/step0/step0_summary.csv",
    po47 = "reports/backward_elimination/step0/po_diagnostic.csv",
    or47 = "reports/backward_elimination/step0/start_obesity_or.csv")
  f <- lapply(f, function(x) file.path(root, x))
  miss <- unlist(f)[!file.exists(unlist(f))]
  if (length(miss)) stop("최신 main에서 실행하세요. 없는 파일: ", paste(miss, collapse = ", "))
  d <- lapply(f, rd)

  checks <- list()
  add <- function(area, item, sources, values, ok, tol = "같음") {
    checks[[length(checks) + 1L]] <<- data.frame(area = area, item = item, sources = sources,
      values = paste(values, collapse = " / "), criterion = tol, pass = isTRUE(ok), row.names = NULL)
  }
  N <- 3914; DF <- 161

  # 1) 공통표본 ----------------------------------------------------------------------------
  n_vals <- c(`#39` = num(kv(d$flow39, "step", "n", "최종 후보 19개 모두 유효(새 공통표본)")),
    `#43` = tail(d$excl$n_remaining, 1), `#43 관계` = num(kv(d$rel, "item", "n", "새 공통표본(19X)")),
    `#44` = num(kv(d$smc, "check", "result", "새 공통표본 인원")),
    `#45` = unique(d$uni_t$n), `#46 시작` = d$mc46$n[d$mc46$model == "start19"],
    `#46 기존3` = d$mc46$n[d$mc46$model == "original_model3"], `#47` = num(kv(d$s0, "item", "value", "표본")))
  add("공통표본", "모든 적합의 분석 인원", paste(names(n_vals), collapse = ", "), n_vals, all(n_vals == N), "모두 3,914")
  add("공통표본", "단순 회귀 19개 모두 같은 표본", "#45", length(unique(d$uni_t$n)), length(unique(d$uni_t$n)) == 1L, "한 값")
  add("공통표본", "후보 모집단 → 새 표본 흐름", "#39, #43",
      c(d$excl$n_remaining[d$excl$step == 3], num(d$flow39$n[1])), d$excl$n_remaining[d$excl$step == 3] == num(d$flow39$n[1]), "4,488 일치")
  add("공통표본", "새 표본이 기존 3,968명의 부분집합", "#43",
      num(kv(d$rel, "item", "n", "새 표본 중 기존 표본 밖")), num(kv(d$rel, "item", "n", "새 표본 중 기존 표본 밖")) == 0, "0명")

  # 2) 복합표본 설계 ------------------------------------------------------------------------
  df_vals <- c(`#44` = num(kv(d$smc, "check", "result", "실제 설계 자유도 degf(design)")),
    `#45` = unique(d$uni_t$design_df), `#46 시작` = d$mc46$design_df[d$mc46$model == "start19"],
    `#46 기존3` = d$mc46$design_df[d$mc46$model == "original_model3"],
    `#46 진단` = unique(d$po46$design_df), `#47` = num(kv(d$s0, "item", "value", "실제 설계 자유도")))
  add("복합표본 설계", "실제 설계 자유도 degf(design)", paste(names(df_vals), collapse = ", "), df_vals, all(df_vals == DF), "모두 161")
  add("복합표본 설계", "단순 회귀 분모 df = 설계 df − 기울기 수", "#45", range(d$uni_t$denominator_df),
      all(d$uni_t$denominator_df == d$uni_t$design_df - d$uni_t$slope_parameters), "19개 모두")
  ddf <- c(`#44` = num(kv(d$smc, "check", "result", "분모 자유도(설계 df − 기울기 수)")),
    `#46` = d$mc46$denominator_df[d$mc46$model == "start19"], `#47` = num(kv(d$s0, "item", "value", "주 모형 분모 자유도")),
    `#47 OR` = unique(d$or47$denominator_df), `#46 OR` = unique(d$or46$denominator_df[d$or46$model == "start19"]))
  add("복합표본 설계", "시작 모형 분모 자유도", paste(names(ddf), collapse = ", "), ddf, all(ddf == DF - 37), "모두 124")
  add("복합표본 설계", "기존 모형 3 분모 자유도", "#46", d$mc46$denominator_df[d$mc46$model == "original_model3"],
      d$mc46$denominator_df[d$mc46$model == "original_model3"] == DF - 19, "142")
  drank <- c(`#46` = unique(d$po46$diagnostic_rank[d$po46$model == "start19"]),
             `#47` = num(kv(d$s0, "item", "value", "진단 모형 rank")))
  add("복합표본 설계", "시작 모형 진단 rank·분모 df(3주차 §3)", "#46, #47",
      c(drank, d$po47$denominator_df[d$po47$test == "remaining_joint"]),
      all(drank == 72) && d$po47$denominator_df[d$po47$test == "remaining_joint"] == DF - 71, "rank 72, df 90")

  # 3) 변수 기준(코딩·기준 범주·계수 수) -------------------------------------------------------
  spec <- d$spec; nc <- setNames(spec$n_coef, spec$variable)
  add("변수 기준", "최종 후보 수·기울기 합", "#39", c(nrow(spec), sum(nc)), nrow(spec) == 19 && sum(nc) == 37, "19개, 37")
  sl_uni <- setNames(d$uni_t$slope_parameters, d$uni_t$variable)
  add("변수 기준", "변수별 계수 수: 단순 회귀 = #39", "#39, #45", sum(sl_uni),
      identical(sl_uni[names(nc)], nc), "19개 변수 모두 같음")
  q44 <- setNames(d$rank44$q, d$rank44$variable)
  add("변수 기준", "변수별 검정 계수 수: 시작 모형 = #39", "#39, #44", sum(q44), identical(q44[names(nc)], nc), "19개 변수 모두 같음")
  slopes <- c(`#44` = num(kv(d$smc, "check", "result", "기울기 계수 수")), `#46` = d$mc46$slopes[d$mc46$model == "start19"],
              `#47` = num(kv(d$s0, "item", "value", "시작 모형 기울기 수")), `#45 합` = sum(sl_uni))
  add("변수 기준", "시작 모형 기울기 수", paste(names(slopes), collapse = ", "), slopes, all(slopes == 37), "모두 37")
  # 기준 범주와 범주별 인원: #45 단순 회귀가 #39 코딩과 같은 범주·인원을 쓰는지
  ref39 <- d$counts39[d$counts39$reference %in% c(TRUE, "TRUE"), c("variable", "category")]
  ref45 <- unique(d$uni_or[d$uni_or$reference != "", c("variable", "reference")])
  m <- merge(ref39, ref45, by = "variable")
  add("변수 기준", "범주형 기준 범주: #45 = #39", "#39, #45", nrow(m), nrow(m) == nrow(ref39) && all(m$category == m$reference),
      paste0(nrow(ref39), "개 범주형 모두"))
  c39 <- d$counts39[!(d$counts39$reference %in% c(TRUE, "TRUE")), ]
  o45 <- unique(d$uni_or[!is.na(d$uni_or$n_level_unweighted), c("variable", "level", "n_level_unweighted")])
  mm <- merge(c39, o45, by.x = c("variable", "category"), by.y = c("variable", "level"))
  add("변수 기준", "비기준 범주 인원: #45 = #39", "#39, #45", nrow(mm),
      nrow(mm) == nrow(c39) && all(num(mm$n) == mm$n_level_unweighted), paste0(nrow(c39), "개 범주 모두"))
  add("변수 기준", "음주 정의: 시작 모형 고위험음주, 기존 모형 3 월간음주", "#39, #46",
      d$mc46$drinking, "dr_high" %in% spec$variable && d$mc46$drinking[d$mc46$model == "original_model3"] == "original monthly drinking",
      "#41 비교 정의")
  add("변수 기준", "가족력만 경계별(4계수), 나머지 공통 기울기", "#39, #44, #45",
      c(nc[["dm_fh"]], sl_uni[["dm_fh"]]), nc[["dm_fh"]] == 4 && sl_uni[["dm_fh"]] == 4 &&
        kv(d$smc, "check", "pass", "가족력만 경계별, 나머지 공통 기울기") %in% c(TRUE, "TRUE"), "4")

  # 4) 같은 모형의 결과가 PR끼리 같은지(독립 구현 대조) ---------------------------------------------
  a <- d$or46[d$or46$model == "start19", ]; b <- d$or47[match(a$contrast, d$or47$contrast), ]
  add("결과 일치", "시작 모형 비만 유형 log OR·SE", "#46, #47", signif(max(abs(c(a$log_OR - b$log_OR_start, a$SE - b$SE))), 3),
      max(abs(c(a$log_OR - b$log_OR_start, a$SE - b$SE))) < 1e-8, "차이 < 1e-8")
  key46 <- sub("^exploratory:", "", d$po46$test[d$po46$model == "start19"]); key46[key46 == "family_relaxation"] <- "family"
  p46 <- d$po46[d$po46$model == "start19", ]; p46$key <- key46
  pp <- merge(p46, d$po47, by.x = "key", by.y = "test", suffixes = c("_46", "_47"))
  rel <- max(abs(pp$F_46 - pp$F_47) / pp$F_47)
  add("결과 일치", "시작 모형 비례오즈 진단 F·df(가족력·나머지·전체·변수별)", "#46, #47", c(nrow(pp), signif(rel, 3)),
      nrow(pp) == 21 && rel < 1e-8 && all(pp$numerator_df_46 == pp$numerator_df_47) &&
        all(pp$denominator_df_46 == pp$denominator_df_47), "21행, 상대 차이 < 1e-8")
  rs <- c(`#44` = max(num(d$rs44$max_coef_difference)), `#46` = max(d$rs46$max_coef_difference[d$rs46$model == "start19"]))
  add("결과 일치", "시작 모형 재시작 최대 계수 차이", "#44, #46", signif(rs, 3), all(rs < 1e-5), "모두 < 1e-5")
  # 필수 판정은 TRUE여야 통과다. FALSE와 NA는 실패로 센다. #44에서 기준이 "참고"로 시작하는 행만 NA를 허용한다.
  is_true <- function(x) !is.na(x) & toupper(as.character(x)) == "TRUE"
  ref44 <- grepl("^참고", d$smc$criterion)
  ok44 <- all(is_true(d$smc$pass[!ref44])) && all(is.na(d$smc$pass[ref44]) | is_true(d$smc$pass[ref44]))
  ok45 <- nrow(d$uni_t) == 19L && all(is_true(d$uni_t$all_checks_pass))
  ok46 <- all(is_true(d$mc46$numerical_checks_pass)) && all(is_true(d$mc46$structure_ok))
  add("결과 일치", "적합 점검: #44 필수 점검 · #45 단순 회귀 19개 · #46 두 모형", "#44, #45, #46",
      c(paste0("#44 필수 ", sum(is_true(d$smc$pass[!ref44])), "/", sum(!ref44)),
        paste0("#45 ", sum(is_true(d$uni_t$all_checks_pass)), "/", nrow(d$uni_t)),
        paste0("#46 ", sum(is_true(d$mc46$numerical_checks_pass) & is_true(d$mc46$structure_ok)), "/", nrow(d$mc46))),
      ok44 && ok45 && ok46, "필수 판정 모두 TRUE(FALSE·NA는 실패, #44 참고 행만 NA 허용)")

  # 5) 후진제거 단계(#49)·축소 모형 독립 검증(#51) ----------------------------------------------------
  STEP_LOG <- file.path(root, "reports/backward_elimination/elimination/step_models.csv")   # #49 단계별 적합 기록
  if (file.exists(STEP_LOG)) {
    be <- file.path(root, "reports/backward_elimination/elimination")
    tv <- file.path(root, "reports/three_model_validation")
    sm <- rd(STEP_LOG); fin <- rd(file.path(be, "final_variable_tests.csv")); fo <- rd(file.path(be, "final_model_or.csv"))
    so <- rd(file.path(be, "step_obesity_or.csv")); att <- rd(file.path(be, "step_attempts.csv"))
    xr <- rd(file.path(tv, "stage_cross_review.csv")); o51 <- rd(file.path(tv, "obesity_OR.csv"))
    vl <- strsplit(sm$variables, ",\\s*")
    add("후진제거 단계", "모든 단계 분석 인원", "#49 step_models", range(sm$n), all(sm$n == N), paste0(nrow(sm), "단계 모두 3,914"))
    add("후진제거 단계", "모든 단계 설계 df", "#49 step_models", unique(sm$design_df), all(sm$design_df == DF), "161")
    add("후진제거 단계", "단계별 분모 df = 161 − 그 단계 기울기 수", "#49 step_models", range(sm$df2),
        all(sm$df2 == DF - sm$slope_parameters), "124 → 146")
    slope_from39 <- vapply(vl, function(v) sum(nc[v]), numeric(1))
    add("후진제거 단계", "단계별 기울기 수 = 남은 변수의 #39 n_coef 합", "#39, #49", c(sm$slope_parameters[1], tail(sm$slope_parameters, 1)),
        all(!is.na(slope_from39)) && all(slope_from39 == sm$slope_parameters), "37 → 15")
    one_out <- all(vapply(seq_along(vl)[-1], function(i) length(setdiff(vl[[i - 1]], vl[[i]])) == 1L &&
                                                       length(setdiff(vl[[i]], vl[[i - 1]])) == 0L, logical(1)))
    removed <- att$variable[att$action == "제거 채택"]
    add("후진제거 단계", "단계마다 한 변수만 제거·재진입 없음·필수 유지 3개 유지", "#49 step_models, step_attempts",
        length(removed), one_out && all(vapply(vl, function(v) all(c("obesity_type", "age", "sex") %in% v), logical(1))) &&
          identical(unname(unlist(Map(setdiff, vl[-length(vl)], vl[-1]))), removed), "12개, 기록 순서와 일치")
    add("후진제거 단계", "결과 모형 변수·분모 df", "#49 step_models, final_variable_tests",
        c(length(vl[[length(vl)]]), unique(fin$denominator_df)),
        setequal(vl[[length(vl)]], fin$variable) && all(fin$denominator_df == DF - tail(sm$slope_parameters, 1)), "7개, 146")
    s0 <- so[so$step == 0, ]; b47 <- d$or47[match(s0$contrast, d$or47$contrast), ]
    add("결과 일치", "후진제거 0단계 비만 유형 log OR = #47 시작 모형", "#47, #49", signif(max(abs(s0$log_OR - b47$log_OR_start)), 3),
        max(abs(s0$log_OR - b47$log_OR_start)) < 1e-8, "차이 < 1e-8")
    r51 <- o51[o51$model == "reduced7", ]; f49 <- fo[fo$variable == "obesity_type", ]
    f49 <- f49[match(r51$contrast, f49$coefficient), ]
    add("결과 일치", "결과 모형 비만 유형 log OR·SE: #49 = #51 독립 재적합", "#49, #51",
        signif(max(abs(c(r51$log_OR - f49$log_OR, r51$SE - f49$SE))), 3),
        max(abs(c(r51$log_OR - f49$log_OR, r51$SE - f49$SE))) < 1e-8, "차이 < 1e-8")
    add("결과 일치", "#51 단계별 독립 재적합 대조", "#51 stage_cross_review", c(nrow(xr), sum(is_true(xr$cross_review_pass))),
        nrow(xr) == nrow(sm) && all(is_true(xr$cross_review_pass)) && all(is_true(xr$numerical_checks_pass)) && all(xr$n == N),
        "13단계 모두 통과, n 3,914")
  }
  pending <- data.frame(stage = c("후진제거 1단계 이후 각 단계", "축소/중단 모형", "축소 모형 진단·세 모형 비교"),
    status = if (file.exists(STEP_LOG)) "대조 완료(5절)" else "아직 없음(#49 머지 대기)",
    what_to_check = c("단계별 n = 3,914, df2 = 161 − 그 단계 기울기 수, 변수 코딩 = #39",
                      "n = 3,914, 남은 변수의 계수 수 = #39 n_coef", "#46·#48과 같은 표본·설계"))

  checks <- do.call(rbind, checks)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  save <- function(x, fn) { con <- file(file.path(out_dir, fn), open = "wb"); on.exit(close(con))
    utils::write.csv(x, con, row.names = FALSE, fileEncoding = "UTF-8") }
  save(checks, "consistency_checks.csv"); save(pending, "pending_stages.csv")
  message("적합 단계 일치 확인: ", sum(checks$pass), "/", nrow(checks), " 통과. 후진제거 단계 대조: ", pending$status[1], ". 저장: ", out_dir)
  invisible(list(checks = checks, pending = pending))
}
