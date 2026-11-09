# 저장소 루트에서 source("R/check_week2_lifestyle.R", encoding = "UTF-8") 실행
# 민서 담당(2주차, #2): 생활습관 공통 함수 검증, 결측·제외 인원, 신체활동 결측 패턴,
# 당뇨병 단계별 생활습관 분포(보정 안 한 기술통계).
# 분석대상은 PR #16 기준(만 35세 이상, 모형 3 전체 변수 완전사례, 3,968명).
# 회귀모형은 적합하지 않는다. 개인별 자료를 저장하지 않고 집계표만 저장한다.

if (!file.exists("R/check_age35_sample.R")) stop("저장소 루트에서 실행해 주세요.")
for (p in c("survey", "haven")) {
  if (!requireNamespace(p, quietly = TRUE)) stop("먼저 source('setup.R')을 실행해 주세요.")
}

# 0. 공통표본 표지: PR #16의 선정 코드를 그대로 재사용한다 --------------------------------
# 세은 PR #18의 make_analysis_vars.R가 머지되기 전이라 Y는 공식 HE_DM_HbA1c를 직접 쓴다.
sample_env <- new.env(parent = globalenv())
invisible(capture.output(
  source("R/check_age35_sample.R", local = sample_env, encoding = "UTF-8")))
d <- sample_env$d
lv <- sample_env$local_vars                   # PR #10 생활습관 점검 스크립트의 결과
analysis_complete <- sample_env$complete_age35
candidate <- sample_env$obesity_ok            # 35세 이상·Y 유효·비만 유형 유효(4,488명)
stopifnot(nrow(d) == length(analysis_complete), all(candidate[analysis_complete]))

# 1. 공통 함수로 생활습관 변수 생성 후 기존 결과와 대조 -------------------------------------
source("R/make_lifestyle_vars.R", encoding = "UTF-8")
L <- make_lifestyle_vars(d)
stopifnot(
  nrow(L) == nrow(d),
  identical(as.character(L$dm_fh), lv$dm_fh),
  identical(as.character(L$smk3), lv$smk3),
  identical(is.na(L$pa_aerobic), is.na(lv$raw$pa_aerobic)),
  identical(L$pa_aerobic == "실천", lv$raw$pa_aerobic == 1),
  identical(is.na(L$dr_month), is.na(lv$raw$dr_month)),
  identical(L$dr_month == "월간음주", lv$raw$dr_month == 1),
  identical(sapply(L, function(x) levels(x)[1]),
            c(dm_fh = "없음", pa_aerobic = "실천", smk3 = "비흡연", dr_month = "월간음주 아님")))

# 1주차(PR #10) 19세 이상 인원과 같은지 확인
age <- as.numeric(d$age)
adult <- !is.na(age) & age >= 19
stopifnot(
  identical(as.integer(table(L$smk3[adult], useNA = "always")), c(3778L, 1245L, 792L, 218L)),
  identical(as.integer(table(L$dm_fh[adult], useNA = "always")), c(3601L, 1767L, 224L, 441L)))

# PR #16 선정 흐름표와 같은지 확인
y <- as.numeric(d$HE_DM_HbA1c)
miss <- sapply(L, is.na)
lifestyle_ok <- candidate & rowSums(miss) == 0
complete_check <- lifestyle_ok & complete.cases(d[, c("sex", "ho_incm", "edu")])
flow <- read.csv("reports/age35_sample/selection_flow.csv", fileEncoding = "UTF-8")
stopifnot(
  identical(as.integer(flow$n_remaining), c(6997L, 5015L, 4670L, 4488L, 3982L, 3968L)),
  sum(candidate) == 4488, sum(lifestyle_ok) == 3982,
  identical(complete_check, analysis_complete))

# 공개 표의 5명 미만 칸은 <5로 표시한다(1~4명만, 0명은 그대로).
mask <- function(n) ifelse(n %in% 1:4, "<5", as.character(n))

# 2. 후보 4,488명의 생활습관 결측·제외 인원 ------------------------------------------------
mc <- miss[candidate, ]
n_cand <- sum(candidate)
missing_by_variable <- data.frame(variable = colnames(mc), n_missing = colSums(mc),
  pct_of_candidate = round(100 * colSums(mc) / n_cand, 2), row.names = NULL)
missing_count <- data.frame(n_missing_lifestyle = 0:4,
  n = as.integer(table(factor(rowSums(mc), levels = 0:4))))
# 두 변수 동시 결측표는 공개하지 않는다. 흡연·음주처럼 거의 겹치는 쌍은 변수별 결측과 빼기만 해도
# 한 변수만 결측인 1~4명이 계산되고, 그 칸을 가려도 결측 개수별 인원으로 다시 계산되기 때문이다.
# 공개하는 표(변수별 결측, 결측 개수별 인원)의 모든 칸은 0명이거나 5명 이상인지 확인한다.
stopifnot(!any(missing_by_variable$n_missing %in% 1:4), !any(missing_count$n %in% 1:4))
n_lifestyle_excluded <- sum(rowSums(mc) > 0)
stopifnot(n_lifestyle_excluded == flow$n_excluded[flow$step == 4],
          sum(missing_count$n) == n_cand, missing_count$n[1] == 3982)
missing_count$n <- mask(missing_count$n)

# 3. 신체활동 결측 점검(후보 4,488명) --------------------------------------------------------
source("R/make_survey_design.R", encoding = "UTF-8")
old_opt <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
on.exit(options(old_opt), add = TRUE)
age_group_levels <- c("35-39", "40-49", "50-59", "60-69", "70-79", "80+")
dm_stage_levels <- c("정상", "당뇨병 전단계", "당뇨병")
design_data <- d
design_data$age_group <- cut(age, c(34, 39, 49, 59, 69, 79, 80), labels = age_group_levels)
design_data$dm_stage <- factor(y, levels = 1:3, labels = dm_stage_levels)
design_data$pa_missing <- factor(ifelse(is.na(L$pa_aerobic), "결측", "응답"),
                                 levels = c("응답", "결측"))
for (v in names(L)) design_data[[v]] <- L[[v]]
design_data$candidate <- candidate
design_data$analysis_complete <- analysis_complete
design_all <- make_knhanes_design(design_data)
cand <- subset(design_all, candidate)
an <- subset(design_all, analysis_complete)
stopifnot(nrow(cand$variables) == 4488, nrow(an$variables) == 3968,
          all(!is.na(cand$variables$age_group)), all(!is.na(cand$variables$dm_stage)))

ci_logit <- function(design, expr) {
  r <- survey::svyciprop(expr, design, method = "logit", level = 0.95)
  c(est = unname(coef(r)), se = unname(survey::SE(r)), lower = unname(attr(r, "ci")[1]),
    upper = unname(attr(r, "ci")[2]))
}
pa_missing <- do.call(rbind, lapply(c("age_group", "dm_stage"), function(g) {
  lvls <- if (g == "age_group") age_group_levels else dm_stage_levels
  do.call(rbind, lapply(lvls, function(k) {
    dg <- subset(cand, get(g) == k)
    est <- ci_logit(dg, ~I(pa_missing == "결측"))
    n_k <- sum(candidate & design_data[[g]] %in% k)
    n_m <- sum(candidate & design_data[[g]] %in% k & is.na(L$pa_aerobic))
    data.frame(group_variable = g, category = k, n_unweighted = n_k, n_missing = n_m,
      weighted_missing_pct = round(100 * est[["est"]], 1), se_pct = round(100 * est[["se"]], 2),
      ci95_lower = round(100 * est[["lower"]], 1), ci95_upper = round(100 * est[["upper"]], 1))
  }))
}))
stopifnot(all(tapply(pa_missing$n_unweighted, pa_missing$group_variable, sum) == 4488),
          all(tapply(pa_missing$n_missing, pa_missing$group_variable, sum) ==
                missing_by_variable$n_missing[missing_by_variable$variable == "pa_aerobic"]))
small_pa <- any(pa_missing$n_missing %in% 1:4 | (pa_missing$n_unweighted - pa_missing$n_missing) %in% 1:4)
pa_missing$n_missing <- mask(pa_missing$n_missing)
test_age <- survey::svychisq(~pa_missing + age_group, cand)
test_stage <- survey::svychisq(~pa_missing + dm_stage, cand)
pa_missing_test <- data.frame(comparison = c("신체활동 결측 × 연령대", "신체활동 결측 × 당뇨병 단계"),
  rao_scott_F = round(c(unname(test_age$statistic), unname(test_stage$statistic)), 2),
  p_value = signif(c(test_age$p.value, test_stage$p.value), 3))

# 4. 당뇨병 단계별 생활습관 분포(공통표본 3,968명, 열 %) ---------------------------------------
lifestyle_levels <- list(dm_fh = dm_fh_levels, pa_aerobic = pa_aerobic_levels,
                         smk3 = smk3_levels, dr_month = dr_month_levels)
by_stage <- do.call(rbind, lapply(names(lifestyle_levels), function(v) {
  do.call(rbind, lapply(dm_stage_levels, function(s) {
    ds <- subset(an, dm_stage == s)
    do.call(rbind, lapply(lifestyle_levels[[v]], function(k) {
      est <- ci_logit(ds, stats::as.formula(paste0("~I(", v, " == '", k, "')")))
      data.frame(variable = v, category = k, dm_stage = s,
        n_unweighted = sum(analysis_complete & design_data$dm_stage %in% s & L[[v]] %in% k),
        weighted_pct = round(100 * est[["est"]], 1), se_pct = round(100 * est[["se"]], 2),
        ci95_lower = round(100 * est[["lower"]], 1), ci95_upper = round(100 * est[["upper"]], 1))
    }))
  }))
}))
stopifnot(all(tapply(by_stage$n_unweighted, by_stage$variable, sum) == 3968))
small_stage <- any(by_stage$n_unweighted %in% 1:4)
# 5명 미만 칸은 인원과 가중 추정값을 모두 가린다.
hide <- by_stage$n_unweighted %in% 1:4
by_stage[hide, c("weighted_pct", "se_pct", "ci95_lower", "ci95_upper")] <- NA
by_stage$n_unweighted <- mask(by_stage$n_unweighted)
stage_test <- do.call(rbind, lapply(names(lifestyle_levels), function(v) {
  t <- survey::svychisq(stats::as.formula(paste0("~", v, " + dm_stage")), an)
  data.frame(variable = v, rao_scott_F = round(unname(t$statistic), 2),
             p_value = signif(t$p.value, 3))
}))
# 단계별 비가중 인원(열 합계)
stage_n <- as.integer(table(design_data$dm_stage[analysis_complete]))

# 5. 저장 --------------------------------------------------------------------------------
out <- file.path("reports", "week2_lifestyle")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
save_csv <- function(x, f) write.csv(x, file.path(out, f), row.names = FALSE, fileEncoding = "UTF-8")
save_csv(missing_by_variable, "missing_by_variable.csv")
save_csv(missing_count, "missing_count.csv")
save_csv(pa_missing, "pa_missing_by_group.csv")
save_csv(pa_missing_test, "pa_missing_test.csv")
save_csv(by_stage, "lifestyle_by_dm_stage_weighted.csv")
save_csv(stage_test, "lifestyle_by_dm_stage_test.csv")

md_table <- function(x) {
  x[] <- lapply(x, function(col) ifelse(is.na(col), "", as.character(col)))
  c(paste0("| ", paste(names(x), collapse = " | "), " |"),
    paste0("| ", paste(rep("---", ncol(x)), collapse = " | "), " |"),
    apply(x, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
}
fmt <- function(n) format(n, big.mark = ",")
p_txt <- function(p) if (p < 0.001) "p < 0.001" else paste0("p = ", signif(p, 2))
pa_age <- pa_missing[pa_missing$group_variable == "age_group", ]
pa_stage <- pa_missing[pa_missing$group_variable == "dm_stage", ]
top_age <- pa_age$category[which.max(pa_age$weighted_missing_pct)]
report <- c(
  "# 민서 2주차: 생활습관 변수 결측 점검과 당뇨병 단계별 분포", "",
  "## 범위", "",
  paste0("PR #16 기준(만 35세 이상, 모형 3 전체 변수 완전사례)으로 생활습관 4변수(가족력·신체활동·흡연·음주)를 공통 함수(`R/make_lifestyle_vars.R`)로 만들고, ",
    "후보 ", fmt(n_cand), "명(35세 이상·Y·비만 유형 유효)의 결측과 공통표본 ", fmt(sum(analysis_complete)), "명의 당뇨병 단계별 분포를 정리했다."),
  "가중 추정은 원자료 전체로 wt_itvex·kstrata·psu 설계를 만든 뒤 subset()으로 대상을 골랐다(survey.lonely.psu = 'fail'). 회귀모형은 적합하지 않았다.",
  "세은 PR #18(`R/make_analysis_vars.R`)이 아직 머지되지 않아, Y는 공식 HE_DM_HbA1c를, 대상 선정은 PR #16의 `R/check_age35_sample.R`를 그대로 재사용했다.", "",
  "**아래 분포와 검정은 나이·성별 등을 보정하지 않은 기술통계다. 당뇨병 단계와의 차이를 생활습관의 효과로 해석하지 않는다.**", "",
  "## 검증", "",
  "- 공통 함수의 dm_fh·smk3·pa_aerobic·dr_month는 PR #10 점검 스크립트의 값과 원자료 전체 행에서 모두 같다. 행은 지우지 않는다.",
  "- 각 factor의 첫 범주는 가족력 없음 / 신체활동 실천 / 비흡연 / 월간음주 아님이다. 세은 PR #18의 기준 범주 제안을 따른 것이며, 회귀 기준 범주의 팀 전체 확정은 아직 아니다. 확정되면 변수정의서에 반영하고 이 순서를 다시 확인한다.",
  "- 19세 이상 인원이 1주차와 같다: smk3 비흡연 3,778 / 과거 1,245 / 현재 792 / 결측 218, dm_fh 없음 3,601 / 있음 1,767 / 모름 224 / 결측 441.",
  paste0("- PR #16 선정 흐름표의 후보 4,488명 → 생활습관 유효 3,982명 → 공통표본 3,968명과 같고, 공통표본 표지가 PR #16 코드와 전원 일치한다."), "",
  "## 1. 생활습관 결측과 제외 인원(후보 4,488명)", "",
  "변수별 결측(겹침 포함, 합계는 제외 인원이 아님):", "", md_table(missing_by_variable), "",
  "결측 개수별 인원:", "", md_table(missing_count), "",
  "두 변수 동시 결측표는 공개하지 않는다. 흡연·음주처럼 결측이 거의 겹치는 쌍은 변수별 결측 인원과 빼기만 해도 한 변수만 결측인 5명 미만 인원이 계산되고, 그 칸을 가려도 결측 개수별 인원으로 다시 계산되기 때문이다. 공개한 두 표의 칸은 모두 5명 이상이다.", "",
  paste0("- 생활습관 4변수 중 하나라도 결측인 사람은 ", fmt(n_lifestyle_excluded), "명으로, PR #16 흐름표의 '가족력·신체활동·흡연·음주 중 NA 제외' ",
    fmt(flow$n_excluded[flow$step == 4]), "명과 같다."),
  paste0("- 결측이 가장 많은 변수는 신체활동(", missing_by_variable$n_missing[2], "명, ", missing_by_variable$pct_of_candidate[2], "%)이다. 흡연과 음주 결측은 상당 부분 같은 사람에게서 나타난다."), "",
  "## 2. 신체활동 결측 점검(후보 4,488명)", "",
  "n_unweighted·n_missing은 비가중 인원, weighted_missing_pct는 각 집단 안에서 pa_aerobic이 결측인 가중 비율이다. 95% 신뢰구간은 로짓 변환(svyciprop)으로 구했다.", "",
  md_table(pa_missing), "", md_table(pa_missing_test), "",
  paste0("- 연령대: 관찰된 결측 비율은 ", top_age, "에서 가장 높았다(", pa_age$weighted_missing_pct[pa_age$category == top_age], "%). ",
    "나머지 연령대는 ", min(pa_age$weighted_missing_pct[pa_age$category != top_age]), "~",
    max(pa_age$weighted_missing_pct[pa_age$category != top_age]), "%다. 연령대 전체의 결측률 차이 검정은 ", p_txt(test_age$p.value), "이다. 이 검정은 여섯 연령대 전체를 한 번에 비교한 것으로, 80세 이상과 특정 연령대를 하나씩 비교한 결과가 아니며 결측 원인을 확정하지 않는다."),
  paste0("- 당뇨병 단계: 정상 ", pa_stage$weighted_missing_pct[1], "%, 전단계 ", pa_stage$weighted_missing_pct[2], "%, 당뇨병 ",
    pa_stage$weighted_missing_pct[3], "%. 당뇨병 단계와의 관련성 검정은 ", p_txt(test_stage$p.value), "이다. 차이가 뚜렷하지 않다는 뜻이며, 결측에 따른 편향이 없다는 뜻은 아니다."),
  "- 검정은 복합표본 Rao-Scott 보정 카이제곱이며 결측 패턴 점검용이다. 주 분석은 완전사례를 유지하고 이 결과를 보고 바꾸지 않는다. 한계 기록 외에 추가 확인 분석(민감도 분석)을 할지는 팀 합의로 정한다.", "",
  "## 3. 당뇨병 단계별 생활습관 분포(공통표본 3,968명)", "",
  paste0("당뇨병 단계별 비가중 인원: 정상 ", fmt(stage_n[1]), " / 전단계 ", fmt(stage_n[2]), " / 당뇨병 ", fmt(stage_n[3]), "명."),
  "weighted_pct는 각 당뇨병 단계 안에서 해당 범주가 차지하는 가중 비율(열 %)이다. 95% 신뢰구간은 로짓 변환(svyciprop)으로 구했다.", "",
  md_table(by_stage), "", md_table(stage_test), "",
  "검정은 복합표본 Rao-Scott 보정 카이제곱이다. 보정하지 않은 단순 비교이므로 나이 등 다른 변수의 영향이 섞여 있다.", "",
  "## 공개 기준", "",
  paste0("- 교차표의 5명 미만 칸(1~4명)은 <5로 표시하고, 그 칸의 가중 추정값도 비운다. 이번 표에서 해당 칸: ",
    if (small_pa || small_stage) "있음." else "없음."),
  "- 원자료와 개인별 자료는 저장하지 않고 집계표만 저장한다.", "",
  "## 재실행", "", "```r", "source(\"R/check_week2_lifestyle.R\", encoding = \"UTF-8\")", "```", "",
  "PR #16의 `R/check_age35_sample.R`를 내부에서 불러오므로 기존 생활습관 보고서와 선정 흐름표도 같은 내용으로 다시 쓰인다.")
writeLines(report, file.path(out, "README.md"), useBytes = TRUE)
cat("완료: ", out, "\n", sep = "")
print(missing_by_variable); print(missing_count)
print(pa_missing); print(pa_missing_test); print(by_stage); print(stage_test)
