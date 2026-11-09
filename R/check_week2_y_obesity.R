# 저장소 루트에서 source("R/check_week2_y_obesity.R", encoding = "UTF-8") 실행
# 세은 담당(2주차, #2): 당뇨병 단계·비만 유형 생성·검증, 4×3 실제 표본 수,
# 복합표본 가중 비율과 희소 집단 점검, 공통표본 포함·제외 집단 비교.
# 분석대상은 PR #16 기준(만 35세 이상, 모형 3 전체 변수 완전사례, 3,968명).
# 회귀모형은 적합하지 않는다. 개인별 자료를 저장하지 않고 집계표만 저장한다.

if (!file.exists("R/check_age35_sample.R")) stop("저장소 루트에서 실행해 주세요.")
for (p in c("survey", "haven")) {
  if (!requireNamespace(p, quietly = TRUE)) stop("먼저 source('setup.R')을 실행해 주세요.")
}

# 전체 점검을 함수 안에서 실행해, 정상 종료·오류 모두 survey 옵션이 원래 값으로 복구되게 한다.
run_week2_check <- function() {
old_opt <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
on.exit(options(old_opt), add = TRUE)

# 1. 공통표본 표지: PR #16의 선정 코드를 그대로 재사용한다 --------------------------
sample_env <- new.env(parent = globalenv())
invisible(capture.output(
  source("R/check_age35_sample.R", local = sample_env, encoding = "UTF-8")))
d <- sample_env$d
stopifnot(is.data.frame(d), nrow(d) == length(sample_env$complete_age35))
analysis_complete <- sample_env$complete_age35
candidate <- sample_env$obesity_ok          # 35세 이상·Y 유효·비만 유형 유효
stopifnot(sum(analysis_complete) == tail(sample_env$n, 1), all(candidate[analysis_complete]))

# 2. 공통 함수로 Y·비만 유형 생성 후 기존 정의와 대조 -----------------------------------
source("R/make_analysis_vars.R", encoding = "UTF-8")
v <- make_y_obesity_vars(d)
stopifnot(
  identical(as.integer(v$dm_stage), as.integer(as.numeric(d$HE_DM_HbA1c))),
  identical(as.character(v$obesity_type), as.character(sample_env$local_vars$obesity_type)),
  all(!is.na(v$dm_stage[analysis_complete])), all(!is.na(v$obesity_type[analysis_complete])))

# 3. 4×3 실제 표본 수(비가중) ------------------------------------------------------------
idx <- analysis_complete
unweighted <- as.data.frame.matrix(table(v$obesity_type[idx], v$dm_stage[idx]))
unweighted <- data.frame(obesity_type = rownames(unweighted),
  normal = unweighted[[1]], prediabetes = unweighted[[2]], diabetes = unweighted[[3]],
  row.names = NULL)
unweighted$total <- rowSums(unweighted[, 2:4])
stopifnot(sum(unweighted$total) == sum(idx), all(unweighted[, 2:4] >= 5))

# 4. 복합표본 가중 비율 -------------------------------------------------------------------
# 전체 자료로 설계를 만든 뒤 subset()으로 공통표본을 고른다(PR #9, #16 원칙).
source("R/make_survey_design.R", encoding = "UTF-8")
design_data <- d
design_data$dm_stage_cat <- factor(as.character(v$dm_stage), levels = dm_stage_levels)
design_data$obesity_type <- v$obesity_type
design_data$analysis_complete <- analysis_complete
design_data$candidate <- candidate
design_all <- make_knhanes_design(design_data)
an <- subset(design_all, analysis_complete)
stopifnot(nrow(an$variables) == sum(idx))

ci_logit <- function(design, expr) {
  r <- survey::svyciprop(expr, design, method = "logit", level = 0.95)
  c(est = unname(coef(r)), se = unname(survey::SE(r)), lower = unname(attr(r, "ci")[1]),
    upper = unname(attr(r, "ci")[2]))
}
# 비만 유형별 당뇨병 단계 분포(행 비율). 희소 집단 점검의 기본 표.
row_pct <- do.call(rbind, lapply(obesity_type_levels, function(g) {
  dg <- subset(an, obesity_type == g)
  do.call(rbind, lapply(dm_stage_levels, function(k) {
    est <- switch(k,
      "정상" = ci_logit(dg, ~I(dm_stage_cat == "정상")),
      "당뇨병 전단계" = ci_logit(dg, ~I(dm_stage_cat == "당뇨병 전단계")),
      "당뇨병" = ci_logit(dg, ~I(dm_stage_cat == "당뇨병")))
    data.frame(obesity_type = g, dm_stage = k,
      n_unweighted = sum(v$obesity_type[idx] == g & v$dm_stage[idx] == k),
      weighted_pct = round(100 * est[["est"]], 1), se_pct = round(100 * est[["se"]], 2),
      ci95_lower = round(100 * est[["lower"]], 1), ci95_upper = round(100 * est[["upper"]], 1),
      rse_pct = round(100 * est[["se"]] / est[["est"]], 1))
  }))
}))
# 전체 공통표본의 비만 유형·당뇨병 단계 가중 분포
marginal <- function(formula, var_levels, var_name) {
  m <- survey::svymean(formula, an)
  data.frame(variable = var_name, category = var_levels,
    n_unweighted = as.integer(table(an$variables[[all.vars(formula)]])[var_levels]),
    weighted_pct = round(100 * unname(coef(m)), 1),
    se_pct = round(100 * unname(survey::SE(m)), 2))
}
overall <- rbind(marginal(~obesity_type, obesity_type_levels, "obesity_type"),
                 marginal(~dm_stage_cat, dm_stage_levels, "dm_stage"))
stopifnot(abs(sum(overall$weighted_pct[overall$variable == "obesity_type"]) - 100) < 0.5)

# 5. 희소 집단 점검 규칙(회귀 전 사전 운영 기준, 공식 기준 아님) ------------------------------
# 다음 중 하나라도 해당하면 '주의' 표시: 비가중 n < 30, 상대표준오차(RSE) >= 30%,
# 95% 신뢰구간 폭 >= 30%p. 표시된 칸이 있으면 범주 통합 여부를 팀이 결과(OR·p값)를 보기 전에 결정한다.
row_pct$flag <- with(row_pct, ifelse(n_unweighted < 30 | rse_pct >= 30 |
  (ci95_upper - ci95_lower) >= 30, "주의", ""))
n_flag <- sum(row_pct$flag == "주의")

# 6. 공통표본 포함·제외 집단 비교(후보 4,488명 = 35세 이상·Y·비만 유형 유효) ---------------
cand <- subset(design_all, candidate)
group <- ifelse(analysis_complete, "포함(완전사례)", "제외(공변량 NA)")
compare <- do.call(rbind, lapply(c("obesity_type", "dm_stage_cat"), function(var) {
  lv <- if (var == "obesity_type") obesity_type_levels else dm_stage_levels
  do.call(rbind, lapply(c("포함(완전사례)", "제외(공변량 NA)"), function(gr) {
    dsub <- subset(cand, (analysis_complete) == (gr == "포함(완전사례)"))
    m <- survey::svymean(stats::as.formula(paste0("~", var)), dsub)
    x <- design_data[[var]][candidate & group == gr]
    data.frame(variable = var, group = gr, category = lv,
      n_unweighted = as.integer(table(factor(x, levels = lv))),
      weighted_pct = round(100 * unname(coef(m)), 1))
  }))
}))
stopifnot(all(compare$n_unweighted >= 5))
# 제외 여부와 Y·비만 유형의 관련성: 복합표본 Rao-Scott 검정(기술적 점검용)
design_data$excluded <- factor(group, levels = c("포함(완전사례)", "제외(공변량 NA)"))
cand <- subset(make_knhanes_design(design_data), candidate)
test_y <- survey::svychisq(~excluded + dm_stage_cat, cand)
test_ob <- survey::svychisq(~excluded + obesity_type, cand)
assoc <- data.frame(comparison = c("제외 여부 × 당뇨병 단계", "제외 여부 × 비만 유형"),
  rao_scott_F = round(c(unname(test_y$statistic), unname(test_ob$statistic)), 2),
  p_value = signif(c(test_y$p.value, test_ob$p.value), 3))

# 7. 저장 --------------------------------------------------------------------------------
out <- file.path("reports", "week2_y_obesity")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
save_csv <- function(x, f) write.csv(x, file.path(out, f), row.names = FALSE, fileEncoding = "UTF-8")
save_csv(unweighted, "obesity_by_dm_stage_unweighted.csv")
save_csv(row_pct, "dm_stage_by_obesity_weighted.csv")
save_csv(overall, "weighted_overall.csv")
save_csv(compare, "included_vs_excluded.csv")
save_csv(assoc, "included_vs_excluded_test.csv")

md_table <- function(x) {
  x[] <- lapply(x, function(col) ifelse(is.na(col), "", as.character(col)))
  c(paste0("| ", paste(names(x), collapse = " | "), " |"),
    paste0("| ", paste(rep("---", ncol(x)), collapse = " | "), " |"),
    apply(x, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
}
reference_proposal <- data.frame(
  variable = c("dm_stage", "obesity_type", "sex", "dm_fh", "pa_aerobic", "smk3",
               "dr_month", "ho_incm", "edu"),
  proposed_reference = c("순서 정상 < 당뇨병 전단계 < 당뇨병 (순서형: 기준 범주 없음)",
    "BMI 비만 아님·복부비만 아님", "남자", "없음", "실천", "비흡연",
    "월1회미만(0)", "상", "대졸 이상"),
  reason = c(paste("순서형 로지스틱은 단일 기준 범주와 비교하지 않고, 각 절단점에서 더 높은 단계(전단계 이상, 당뇨병)에 속할 누적오즈를 해석한다(OR > 1이면 더 높은 단계 쪽).",
                   "다항 로지스틱으로 전환할 때만 정상을 기준 범주로 두고 전단계·당뇨병을 각각 정상과 비교한다."), "두 기준 모두 비만이 아닌 집단과 비교(#17 제안)",
    "공식 코드 1", "가족력 없는 집단 기준", "권장 행동 실천 집단 기준", "노출 없는 집단 기준",
    "음주 노출 낮은 집단 기준", "사회경제 수준이 가장 높은 집단 기준(인원 최다)",
    "교육 수준이 가장 높은 집단 기준(인원 최다)"))
report <- c(
  "# 세은 2주차: 당뇨병 단계·비만 유형 생성·검증과 가중 분포", "",
  "## 범위", "",
  paste0("PR #16 공통표본(만 35세 이상, 모형 3 전체 변수 완전사례) ", format(sum(idx), big.mark = ","),
    "명을 대상으로 Y·비만 유형을 공통 함수(`R/make_analysis_vars.R`)로 만들고, 실제 표본 수와 복합표본 가중 비율을 구분해 정리했다."),
  "가중 추정은 원자료 전체로 wt_itvex·kstrata·psu 설계를 만든 뒤 subset()으로 공통표본을 선택했다(survey.lonely.psu = 'fail'). 회귀모형은 적합하지 않았다.", "",
  "## 검증", "",
  "- 공통 함수의 dm_stage는 공식 HE_DM_HbA1c와, obesity_type은 PR #16 선정 코드의 비만 유형과 전원 일치한다.",
  paste0("- 공통표본 ", format(sum(idx), big.mark = ","), "명은 PR #16 선정 흐름표의 마지막 인원과 같고, 모두 Y·비만 유형이 있다."),
  "- 4×3 비가중 칸은 모두 5명 이상이다(공개 표 기준).", "",
  "## 1. 비만 유형 × 당뇨병 단계 실제 표본 수(비가중)", "", md_table(unweighted), "",
  "## 2. 비만 유형별 당뇨병 단계 가중 분포(행 %)", "",
  "weighted_pct는 각 비만 유형 안에서 당뇨병 단계가 차지하는 가중 비율이다. 95% 신뢰구간은 로짓 변환(svyciprop)으로 구했다. rse_pct는 상대표준오차(SE/추정값)다.", "",
  md_table(row_pct), "",
  "## 3. 공통표본 전체의 가중 분포", "", md_table(overall), "",
  "## 4. 희소 집단 점검", "",
  "회귀 전 운영 기준(팀 제안, 공식 기준 아님): 비가중 n < 30, RSE ≥ 30%, 95% 신뢰구간 폭 ≥ 30%p 중 하나라도 해당하면 '주의'로 표시한다.",
  paste0("- 결과: 12개 칸 중 '주의' ", n_flag, "개.",
    if (n_flag == 0) " 이 기술 점검 기준에서는 범주 통합 없이 4×3 구성을 유지할 수 있다." else " 표시된 칸의 통합 여부를 회귀 결과를 보기 전에 팀이 결정해야 한다."),
  "- 이 점검은 2차원 표의 희소성만 본다. '주의' 0개가 다변수 모형의 희소성·수렴·비례오즈 가정 충족을 뜻하지는 않으며, 이는 3주차 모형 단계에서 별도로 점검한다.",
  paste0("- 가장 작은 칸은 '", unweighted$obesity_type[which.min(apply(unweighted[, 2:4], 1, min))],
    "' 집단의 ", c("정상", "당뇨병 전단계", "당뇨병")[which.min(unlist(unweighted[which.min(apply(unweighted[, 2:4], 1, min)), 2:4]))],
    " ", min(unweighted[, 2:4]), "명이다."), "",
  "## 5. 공통표본 포함·제외 집단 비교", "",
  "후보(35세 이상·Y·비만 유형 유효) 중 공변량 NA로 제외된 사람과 포함된 사람의 분포를 비교했다. 완전사례 분석의 결측 편향 점검용이며 인과적 해석을 하지 않는다.", "",
  md_table(compare), "", md_table(assoc), "",
  "검정은 복합표본 Rao-Scott 보정 카이제곱이다. 기술적 점검이며, p값이 크다는 것이 결측 편향이 없다는 근거는 아니다(두 변수만 비교했고 검정력도 제한적이다). 제외 집단의 분포가 다르면 한계에 기록하고, 결측 처리 방식을 결과를 보고 바꾸지 않는다.", "",
  "## 6. 회귀 전 고정이 필요한 기준 범주(제안)", "",
  "최종 변수정의서(#17)에는 비만 유형 기준 집단만 제안돼 있다. 나머지도 모형 적합 전에 고정하도록 아래 안을 제안한다. 팀 합의 후 변수정의서에 반영한다.", "",
  md_table(reference_proposal), "",
  "## 재실행", "", "```r", "source(\"R/check_week2_y_obesity.R\", encoding = \"UTF-8\")", "```", "",
  "PR #16의 `R/check_age35_sample.R`를 내부에서 불러오므로 기존 생활습관 보고서와 선정 흐름표도 같은 내용으로 다시 쓰인다.")
writeLines(report, file.path(out, "README.md"), useBytes = TRUE)
cat("완료: ", out, " (주의 칸 ", n_flag, "개)\n", sep = "")
print(unweighted); print(row_pct); print(assoc)
invisible(list(unweighted = unweighted, row_pct = row_pct, overall = overall,
               compare = compare, assoc = assoc))
}
week2_y_obesity <- run_week2_check()
