# 저장소 루트에서 source("R/build_week3_integration.R", encoding = "UTF-8") 후 build_week3_integration() 실행
# 민서 3주차 통합(#3 "민서가 이번 주 결과 통합"): 이미 머지된 담당별 결과(#27·#28·#29·#30·#31)를
# 하나의 보고서로 묶는다. 원자료를 읽거나 모형을 다시 적합하지 않고, 커밋된 집계 CSV만 읽는다.
# 담당별 결과끼리 숫자가 같은지 대조하고(crosscheck.csv), 통합표는 svy_vglm 결과로 통일한다.
# 표기 규칙: OR·95% CI는 반올림 전 값에서 바로 소수 둘째 자리. 경계에 가까운 값만 본문에 세 자리 병기.

build_week3_integration <- function(out_dir = file.path("reports", "week3_integration")) {
  rd <- function(f) utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8")
  need <- c("reports/week3_final/all_odds_ratios.csv", "reports/week3_final/model_comparison.csv",
    "reports/week3_final/added_block_wald.csv", "reports/week3_final/model3_probabilities.csv",
    "reports/week3_final/source_checksums.csv", "reports/week3_model1/integration_svy_vglm_or.csv",
    "reports/week3_model1/integration_svy_vglm_wald.csv", "reports/week3_model1/proportional_odds_diagnostic.csv",
    "reports/week3_model1/fit_stability.csv", "reports/week3_model2/model2_ppo_or.csv",
    "reports/week3_model2/ppo_diagnostic.csv", "reports/week3_model2/model2_wald_tests.csv",
    "reports/week3_model2/model2_ppo_stability.csv", "reports/week3_model3_ppo/odds_ratios.csv",
    "reports/week3_model3_ppo/model_comparison.csv", "reports/week3_model3_ppo/proportional_odds_diagnostic.csv",
    "reports/week3_model3_ppo/fit_stability.csv", "reports/week3_model3_ppo/standardized_probabilities.csv",
    "reports/week3_model3_ppo/sample_check.csv", "reports/age35_sample/selection_flow.csv")
  miss <- need[!file.exists(need)]
  if (length(miss)) stop("저장소 루트에서 최신 main으로 실행해 주세요. 없는 파일: ", paste(miss, collapse = ", "))

  all_or <- rd("reports/week3_final/all_odds_ratios.csv")
  cmp <- rd("reports/week3_final/model_comparison.csv")
  added <- rd("reports/week3_final/added_block_wald.csv")
  prob <- rd("reports/week3_final/model3_probabilities.csv")
  sums <- rd("reports/week3_final/source_checksums.csv")
  m1_or <- rd("reports/week3_model1/integration_svy_vglm_or.csv")
  m1_wald <- rd("reports/week3_model1/integration_svy_vglm_wald.csv")
  m1_po <- rd("reports/week3_model1/proportional_odds_diagnostic.csv")
  m1_fit <- rd("reports/week3_model1/fit_stability.csv")
  m2_or <- rd("reports/week3_model2/model2_ppo_or.csv")
  m2_po <- rd("reports/week3_model2/ppo_diagnostic.csv")
  m2_wald <- rd("reports/week3_model2/model2_wald_tests.csv")
  m3_or <- rd("reports/week3_model3_ppo/odds_ratios.csv")
  m3_cmp <- rd("reports/week3_model3_ppo/model_comparison.csv")
  m3_po <- rd("reports/week3_model3_ppo/proportional_odds_diagnostic.csv")
  m3_fit <- rd("reports/week3_model3_ppo/fit_stability.csv")
  m3_prob <- rd("reports/week3_model3_ppo/standardized_probabilities.csv")
  sample <- rd("reports/week3_model3_ppo/sample_check.csv")
  flow <- rd("reports/age35_sample/selection_flow.csv")

  # 1. 담당별 결과 대조 ------------------------------------------------------------------------
  checks <- list()
  add <- function(name, ok, detail = "") checks[[length(checks) + 1L]] <<-
    data.frame(check = name, pass = isTRUE(ok), detail = detail)
  key <- function(d) paste(d$model, d$coefficient)
  pick <- function(d, m) d[d$model == m, ]
  # Windows는 체크아웃 시 줄바꿈을 CRLF로 바꿀 수 있어, 줄바꿈을 LF로 맞춘 내용의 md5로 비교한다.
  md5_lf <- function(p) {
    b <- readBin(p, "raw", file.size(p)); tf <- tempfile(); on.exit(unlink(tf))
    writeBin(b[b != as.raw(13)], tf); unname(tools::md5sum(tf))
  }
  add("#31 통합표의 입력 파일이 현재 커밋본과 같음(md5, 줄바꿈 LF 기준)",
    all(vapply(sums$path, md5_lf, "") == sums$md5), paste(nrow(sums), "개 파일"))
  f1 <- pick(all_or, "model1_po")
  add("모형 1 OR·CI = #29 svy_vglm 결과", isTRUE(all.equal(
    f1[c("OR", "lower", "upper")], m1_or[match(f1$coefficient, m1_or$coefficient), c("OR", "lower", "upper")],
    tolerance = 1e-10, check.attributes = FALSE)))
  f2 <- pick(all_or, "model2_ppo")
  r2 <- m2_or
  rterm <- ifelse(r2$variable == "age", "age", paste0(r2$variable, r2$category))
  rterm <- paste0(rterm, ifelse(r2$boundary == "전단계 이상 vs 정상", ":1",
    ifelse(r2$boundary == "당뇨병 vs 정상·전단계", ":2", "")))
  j <- match(f2$coefficient, rterm)
  add("모형 2 OR·CI = #28 부분 비례오즈 결과(세 자리)", !anyNA(j) &&
    max(abs(round(f2$OR, 3) - r2$or[j]), abs(round(f2$lower, 3) - r2$ci95_lower[j]),
        abs(round(f2$upper, 3) - r2$ci95_upper[j])) < 1e-9)
  f3 <- pick(all_or, "model3_ppo"); r3 <- pick(m3_or, "model3_ppo")
  add("모형 3 OR·CI = #30 부분 비례오즈 결과", isTRUE(all.equal(
    f3[c("OR", "lower", "upper", "p")], r3[match(f3$coefficient, r3$coefficient), c("OR", "lower", "upper", "p")],
    tolerance = 1e-10, check.attributes = FALSE)))
  add("모형 1 비만 유형 전체 F = #29", abs(cmp$F[1] - m1_wald$F[1]) < 1e-8, sprintf("F = %.2f", cmp$F[1]))
  add("모형 2 비만 유형 전체 F = #28", abs(round(cmp$F[2], 3) - m2_wald$F[1]) < 1e-9, sprintf("F = %.2f", cmp$F[2]))
  add("모형 3 비만 유형 전체 F = #30", abs(cmp$F[3] -
    m3_cmp$F[m3_cmp$test == "model3_obesity_overall"]) < 1e-8, sprintf("F = %.2f", cmp$F[3]))
  add("모형 1→2 추가 블록 F = #28", abs(round(added$F[1], 3) - m2_wald$F[2]) < 1e-9, sprintf("F = %.2f", added$F[1]))
  add("모형 2→3 추가 블록 F = #30", abs(added$F[2] -
    m3_cmp$F[m3_cmp$test == "model2_to_model3_add_income_education"]) < 1e-8, sprintf("F = %.2f", added$F[2]))
  p3 <- pick(m3_prob, "model3_ppo")
  add("모형 3 표준화 확률 = #30", isTRUE(all.equal(prob[c("probability", "lower", "upper")],
    p3[match(paste(prob$obesity_type, prob$stage), paste(p3$obesity_type, p3$stage)), c("probability", "lower", "upper")],
    tolerance = 1e-10, check.attributes = FALSE)))
  add("공통표본 3,968명 = #16 선정 흐름표 = 모든 모형", tail(flow$n_remaining, 1) == 3968 &&
    all(cmp$n == 3968) && sample$analysis_n == 3968 && m1_fit$n == 3968)
  crosscheck <- do.call(rbind, checks)
  if (!all(crosscheck$pass)) {
    print(crosscheck); stop("담당별 결과가 서로 다릅니다. 통합 전에 원인을 확인해 주세요.")
  }

  # 2. 통합표 -------------------------------------------------------------------------------
  f2d <- function(v) sprintf("%.2f", v)
  orci <- function(d) paste0(f2d(d$OR), " (", f2d(d$lower), "–", f2d(d$upper), ")")
  pfmt <- function(p) ifelse(p < 0.001, "<0.001", ifelse(p < 0.01, sprintf("%.4f", p), sprintf("%.3f", p)))
  labels <- c(obesity_type = "비만 유형", age = "나이(1세)", sex = "성별", dm_fh = "당뇨병 가족력",
    pa_aerobic = "유산소 신체활동", smk3 = "흡연", dr_month = "월간음주", ho_incm = "가구소득", edu = "교육수준")
  ref <- c(obesity_type = "복부비만만", sex = "남자", dm_fh = "없음", pa_aerobic = "실천", smk3 = "비흡연",
    dr_month = "월간음주 아님", ho_incm = "상", edu = "대졸 이상")
  ob_name <- c("BMI 비만 아님·복부비만 아님" = "둘 다 없음", "BMI 비만·복부비만 아님" = "BMI 비만만",
    "BMI 비만·복부비만" = "둘 다 비만")
  parse <- function(coef) {
    term <- sub(":[12]$", "", coef)
    v <- names(labels)[vapply(term, function(t) which(startsWith(t, names(labels)))[1], integer(1))]
    cat <- ifelse(v == "age", "", substring(term, nchar(v) + 1))
    cat <- ifelse(v == "obesity_type", ob_name[cat], cat)
    bd <- ifelse(grepl(":1$", coef), "전단계 이상 vs 정상", ifelse(grepl(":2$", coef), "당뇨병 vs 정상·전단계", "두 경계 공통"))
    data.frame(var = v, category = cat, boundary = bd, stringsAsFactors = FALSE)
  }
  rows <- unique(cbind(parse(f3$coefficient), coefficient = f3$coefficient))
  cell <- function(m, coef) { d <- all_or[all_or$model == m & all_or$coefficient == coef, ]
    if (nrow(d)) paste0(orci(d), if (d$p < 0.05) "" else "") else "" }
  or_table <- data.frame(
    변수 = unname(labels[rows$var]),
    `범주 (기준)` = ifelse(rows$var == "age", "1세 증가", paste0(rows$category, " (기준: ", ref[rows$var], ")")),
    경계 = rows$boundary,
    `모형 1` = vapply(rows$coefficient, function(k) cell("model1_po", k), ""),
    `모형 2` = vapply(rows$coefficient, function(k) cell("model2_ppo", k), ""),
    `모형 3 (최종)` = vapply(rows$coefficient, function(k) cell("model3_ppo", k), ""),
    `모형 3 p` = pfmt(f3$p[match(rows$coefficient, f3$coefficient)]),
    check.names = FALSE, row.names = NULL)

  tests <- data.frame(
    검정 = c("비만 유형 전체(주 가설)", "", "", "모형 1 → 2 추가 블록(가족력 4·신체활동 1·흡연 2·음주 1)",
           "모형 2 → 3 추가 블록(소득 3·교육 3)", "모형 3: 소득(교육 보정)", "모형 3: 교육(소득 보정)"),
    모형 = c("모형 1", "모형 2", "모형 3", "모형 2", "모형 3", "모형 3", "모형 3"),
    `F (분자, 분모)` = c(sprintf("F(3, %d) = %.2f", cmp$denominator_df, cmp$F),
      sprintf("F(%d, %d) = %.2f", added$numerator_df, added$denominator_df, added$F),
      with(m3_cmp[m3_cmp$test == "model3_income_adjusted_for_education", ], sprintf("F(%d, %d) = %.2f", numerator_df, denominator_df, F)),
      with(m3_cmp[m3_cmp$test == "model3_education_adjusted_for_income", ], sprintf("F(%d, %d) = %.2f", numerator_df, denominator_df, F))),
    p = pfmt(c(cmp$p, added$p, m3_cmp$p[m3_cmp$test == "model3_income_adjusted_for_education"],
      m3_cmp$p[m3_cmp$test == "model3_education_adjusted_for_income"])),
    check.names = FALSE)
  tests$검정[2:3] <- tests$검정[1]

  diag_row <- function(model, test, d, idx) data.frame(모형 = model, 진단 = test,
    `F (분자, 분모)` = sprintf("F(%d, %d) = %.2f", d$numerator_df[idx], d$denominator_df[idx], d$F[idx]),
    p = pfmt(d$p[idx]), check.names = FALSE)
  po_table <- rbind(
    diag_row("모형 1 (일반 비례오즈)", "모든 경계 × X", m1_po, which(m1_po$term == "ALL")),
    diag_row("모형 2 (부분 비례오즈)", "경계 × 가족력: 완화 필요성", m2_po, 1),
    diag_row("모형 2 (부분 비례오즈)", "가족력 뺀 나머지 제약", m2_po, 2),
    diag_row("모형 3 (부분 비례오즈)", "경계 × 가족력: 완화 필요성", m3_po, which(m3_po$test == "family")),
    diag_row("모형 3 (부분 비례오즈)", "가족력 뺀 나머지 제약", m3_po, which(m3_po$test == "remaining_joint")))
  stopifnot(identical(po_table$`F (분자, 분모)`[c(1, 3, 5)],
    c(sprintf("F(5, 150) = %.2f", m1_po$F[m1_po$term == "ALL"]), sprintf("F(9, 138) = %.2f", m2_po$F[2]),
      sprintf("F(15, 126) = %.2f", m3_po$F[m3_po$test == "remaining_joint"]))))

  stage_order <- c("정상", "당뇨병 전단계", "당뇨병")
  grp_order <- c("둘 다 없음", "BMI 비만만", "복부비만만", "둘 다 비만")
  pp <- prob; pp$group <- factor(pp$group, grp_order); pp$stage <- factor(pp$stage, stage_order)
  pp <- pp[order(pp$group, pp$stage), ]
  prob_table <- stats::reshape(data.frame(비만유형 = as.character(pp$group), stage = as.character(pp$stage),
    val = sprintf("%.1f%% (%.1f–%.1f)", 100 * pp$probability, 100 * pp$lower, 100 * pp$upper)),
    idvar = "비만유형", timevar = "stage", direction = "wide")
  names(prob_table) <- c("비만 유형", stage_order); rownames(prob_table) <- NULL

  # 3. 저장 --------------------------------------------------------------------------------
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  save <- function(d, f) utils::write.csv(d, file.path(out_dir, f), row.names = FALSE, fileEncoding = "UTF-8")
  save(crosscheck, "crosscheck.csv"); save(or_table, "table_or_models123.csv")
  save(tests, "table_hypothesis_tests.csv"); save(po_table, "table_po_diagnostics.csv")
  save(prob_table, "table_model3_probabilities.csv")

  md <- function(d) {
    d[] <- lapply(d, function(x) gsub("|", "\\|", as.character(x), fixed = TRUE))
    c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", strrep("---|", ncol(d))),
      apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
  }
  both3 <- f3[f3$coefficient == "obesity_typeBMI 비만·복부비만", ]
  both2 <- f2[f2$coefficient == "obesity_typeBMI 비만·복부비만", ]
  rep <- c(
    "# 3주차 결과 통합: 비만 유형과 당뇨병 단계", "",
    "민서 담당 3주차 통합(#3). 머지된 담당별 결과([#27](https://github.com/jodkeun-dotcom/SeoulGwaCheonan/pull/27) 모형 1, [#28](https://github.com/jodkeun-dotcom/SeoulGwaCheonan/pull/28) 모형 2, [#29](https://github.com/jodkeun-dotcom/SeoulGwaCheonan/pull/29) 모형 1 svy_vglm, [#30](https://github.com/jodkeun-dotcom/SeoulGwaCheonan/pull/30) 모형 3, [#31](https://github.com/jodkeun-dotcom/SeoulGwaCheonan/pull/31) 최종 표·그림)를 한곳에 모았다. 원자료를 다시 읽거나 모형을 다시 적합하지 않았고, 커밋된 집계 CSV만 사용했다.", "",
    "## 1. 분석 개요", "",
    "- **자료·대상:** 2024 국민건강영양조사 건강설문·검진, 만 35세 이상 중 모형 3 변수에 결측이 없는 공통표본 3,968명(6,997명에서 단계별 제외, [선정 흐름](../age35_sample/README.md)). 복합표본 설계(wt_itvex·kstrata·psu)를 전체 자료로 만든 뒤 분석영역을 선택했다.",
    "- **Y:** 당뇨병 단계(정상 < 당뇨병 전단계 < 당뇨병). **핵심 X:** 비만 유형 4집단(BMI ≥ 25 × 복부비만 남 ≥ 90·여 ≥ 85cm), 기준은 복부비만만 있는 집단.",
    "- **모형:** 모형 1 = 비만 유형 + 나이 + 성별 / 모형 2 = + 가족력·신체활동·흡연·음주 / 모형 3 = + 가구소득·교육. 세 모형 모두 같은 3,968명.",
    "- **설명변수 9개는 분석 전(11/3 README)에 정했고**, 이후 선행연구 4편과 대조해 근거와 정의를 확인했다(`docs/four_paper_decisions.md`). p값으로 변수를 빼지 않았다.", "",
    "## 2. 최종 모형과 선택 이유", "",
    "**최종 주 분석: 모형 3, 가족력만 두 경계에서 기울기를 따로 둔 부분 비례오즈 모형**(2026-11-16 팀 공동 결정, 이슈 #3 기록).", "",
    "1. Y가 순서형이라 순서형 로지스틱을 썼다. 일반 순서형 모형 3의 전체 비례오즈 진단에서 위반 신호가 있었고, 변수별 탐색 진단에서는 가족력의 경계 차이가 가장 두드러졌다.",
    "2. 일반 순서형 예비 결과와 전체 가정 진단을 확인한 뒤, **새 부분 비례오즈 결과를 보기 전**(2026-11-11)에 정한 [진단 기준](../../docs/week3_ppo_diagnostic_protocol.md)의 세 축(적합 안정성, 가족력 완화 필요성, 나머지 제약)을 모형 2·3이 모두 통과했다(표 3). 모형 1은 가족력이 없고 위반 신호가 없어 일반 비례오즈를 유지했다.",
    "3. 연구 질문이 '나이·성별·가족력·생활습관·사회경제 요인을 모두 고려해도 비만 유형에 따라 당뇨병 단계가 다른가'이므로 가장 많이 보정한 모형 3을 주 결과로 둔다. **p값·OR 크기·OR 유사성은 선택 기준에 쓰지 않았다.**", "",
    "통합표·그림은 모두 같은 엔진(`svy_vglm`)의 설계 기반 공분산으로 통일했다. 모형 1의 `svyolr` 결과(#27)는 원래 담당 결과로 보존한다.", "",
    "## 3. 표 1. 모형 1–3 누적오즈비(OR)와 95% 신뢰구간", "",
    "OR은 **더 높은 당뇨병 단계일 누적오즈비**다. 가족력은 모형 2·3에서 두 경계별로, 나머지는 두 경계 공통이다. 표기: 반올림 전 값에서 소수 둘째 자리.", "",
    md(or_table), "",
    paste0("- 경계에 가까운 값: 둘 다 비만은 모형 2에서 ", sprintf("%.3f (%.3f–%.3f), p = %.4f", both2$OR, both2$lower, both2$upper, both2$p),
      ", 모형 3에서 ", sprintf("%.3f (%.3f–%.3f), p = %.4f", both3$OR, both3$lower, both3$upper, both3$p),
      "이다. OR은 거의 같으며, p값이 0.05를 넘나드는 것만으로 효과가 달라졌다고 해석하지 않는다."), "",
    "![모형 1–3 비만 유형 OR](../week3_final/02_obesity_OR_models123.png)", "",
    "## 4. 표 2. 가설 검정(설계 기반 Wald)", "",
    md(tests), "",
    "- 주 가설(보정 후 네 비만 유형의 당뇨병 단계 분포가 같다)은 세 모형 모두에서 기각된다. 다만 결과는 예비 결과 확인 후 가설을 문서화했으므로 탐색적으로 보고한다([가설 문서](../../docs/week3_hypotheses.md)).",
    "- 추가 블록 검정은 보정변수 묶음의 기여를 본 것이며, 예측력 개선이나 인과효과의 증거로 쓰지 않는다. 소득은 교육 보정 시 유의하지 않았지만 보정변수로 유지했다.", "",
    "![모형 비교표](../week3_final/01_model_comparison.png)", "",
    "## 5. 표 3. 비례오즈 가정 진단 요약", "",
    md(po_table), "",
    paste0("- 적합 안정성: 모형 2·3 모두 수렴(반복 ", paste(m3_fit$iterations, collapse = "·"), "회), 경고 0, 계수·표준오차 유한, 관측·표준화 시나리오 확률 0~1·합 1·누적 단조, 초기값 변경에도 같은 추정."),
    "- p ≥ 0.05는 가정 충족의 증명이 아니다. 모형 3 전체 진단의 원래 위반 신호(F(17, 126) = 3.50, p < 0.001)는 지우지 않는다. 가족력의 경계별 차이를 허용했으며, 나머지 제약에서는 추가 위반 신호를 관찰하지 못했다. 이것이 가족력이 위반의 유일한 원인임을 입증하지는 않는다.", "",
    "## 6. 표 4. 최종 모형 3의 비만 유형별 당뇨병 단계 확률", "",
    "같은 3,968명에게 각 비만 유형을 부여하고 다른 공변량은 관찰값 그대로 둔 가중 평균 확률이다. 95% CI는 관찰된 공변량·가중치 분포를 고정한 계수 delta 구간으로, 표준화 분포 자체의 표본 변동까지 반영한 전체 설계 CI는 아니다.", "",
    md(prob_table), "",
    "![모형 3 확률](../week3_final/03_model3_probabilities.png)", "",
    "## 7. 결과 요약", "",
    "- 나이·성별·가족력·생활습관·소득·교육을 보정해도 비만 유형에 따라 당뇨병 단계 분포가 달랐다(모형 3 F(3, 142) = 68.45, p < 0.001).",
    "- 복부비만만 있는 집단에 비해 둘 다 없는 집단(OR 0.46)과 BMI 비만만 있는 집단(OR 0.67)은 더 높은 단계일 누적오즈가 낮았다. **BMI가 25 미만이어도 허리둘레가 기준 이상이면 더 높은 당뇨병 단계와 관련**됐다. 다만 이는 복부비만만 있는 집단을 기준으로 한 비교이며, BMI와 허리둘레 두 지표의 상대적 설명력을 직접 비교한 분석은 아니다.",
    "- 비만 유형의 OR은 모형 1 → 2 → 3에서 거의 같았다. 다만 OR 변화가 작다는 것만으로 교란이 없거나 모형 가정이 타당하다고 판단하지는 않는다.",
    "- 당뇨병일 보정 확률은 둘 다 없음 12.3%, BMI 비만만 16.4%, 복부비만만 22.0%, 둘 다 비만 26.6%였다.", "",
    "## 8. 한계", "",
    "- 가설을 예비 결과 확인 후 문서화해 결과는 탐색적이다.",
    "- 단면조사라 현재 당뇨병 단계와의 관련성이며 인과효과·미래 발병 위험이 아니다.",
    "- 완전사례 분석: 후보 4,488명 중 520명이 공변량 결측으로 제외됐다. 신체활동 결측률은 80세 이상에서 가장 높았다(가중 14.9%). 80세 이상 나이는 80으로 탑코딩돼 있다.",
    "- 가족력 '모름'(141명)의 경계별 OR은 탐색 결과로만 둔다.",
    "- 같은 비례오즈 모형에서 `svy_vglm`과 `svyolr`의 표준오차가 최대 약 3.8% 달라, 통합표는 `svy_vglm`으로 통일했다.",
    "- 나머지 제약 진단의 p ≥ 0.05는 가정 충족의 증명이 아니다.", "",
    "## 9. 대조 결과", "",
    "담당별 결과 파일끼리 숫자가 같은지 코드로 확인했다(`crosscheck.csv`).", "", md(crosscheck), "",
    "## 남은 일", "",
    "- 설명변수 후보 확대·후진제거 검토(교수님 피드백)는 별도로 진행하며, 이 통합 결과는 현재 9개 변수 기준이다.", "",
    "## 재실행", "", "```r", "source(\"R/build_week3_integration.R\", encoding = \"UTF-8\")", "build_week3_integration()", "```", "",
    "원자료 없이 커밋된 집계 CSV만으로 다시 만든다. 다른 사람의 스크립트·보고서를 다시 쓰지 않는다.")
  writeLines(rep, file.path(out_dir, "README.md"), useBytes = TRUE)
  message("3주차 통합 완료: ", out_dir, " (대조 ", sum(crosscheck$pass), "/", nrow(crosscheck), " 통과)")
  invisible(list(crosscheck = crosscheck, or_table = or_table, tests = tests, po = po_table, prob = prob_table))
}
