# 저장소 루트에서 source("R/fit_model1.R", encoding = "UTF-8") 실행 후 result <- run_model1()
# 세은 3주차(#3): 모형 1 = 당뇨병 단계 ~ 비만 유형 + 나이 + 성별.
# 복합표본 순서형 로지스틱 회귀(survey::svyolr, 누적 logit). 공통표본 3,968명(#16·#21).
# 기준 범주는 #24 확정값(set_model_references): 비만 유형 복부비만 단독군, 성별 남자.
# 개인별 자료·설계·모형 객체는 메모리에서만 쓰고 집계 결과표만 저장한다.

for (p in c("survey", "haven")) {
  if (!requireNamespace(p, quietly = TRUE)) stop("먼저 source('setup.R')을 실행해 주세요.")
}
source("R/read_knhanes_2024.R", encoding = "UTF-8")
source("R/make_survey_design.R", encoding = "UTF-8")
source("R/make_analysis_data.R", encoding = "UTF-8")
source("R/set_model_references.R", encoding = "UTF-8")

# 모형 1 설계 준비(WORKFLOW.md 3주차 순서). 다른 담당자 모형도 같은 함수를 쓸 수 있다.
prepare_model_design <- function(hn24) {
  a <- set_model_references(make_analysis_data(hn24))
  dd <- hn24
  for (v in c(model_vars, "analysis_complete")) dd[[v]] <- a[[v]]
  an <- subset(make_knhanes_design(dd), analysis_complete)
  stopifnot(nrow(an$variables) == 3968L, is.ordered(an$variables$dm_stage),
            identical(levels(an$variables$dm_stage), dm_stage_levels),
            levels(an$variables$obesity_type)[1] == "BMI 비만 아님·복부비만",
            levels(an$variables$sex)[1] == "남자")
  an
}

# 계수 묶음의 설계 기반 Wald F 검정(분모 자유도 = 설계 자유도)
wald_f <- function(fit, terms_idx, ddf) {
  b <- stats::coef(fit)[terms_idx]
  V <- stats::vcov(fit)[terms_idx, terms_idx, drop = FALSE]
  k <- length(b)
  f <- as.numeric(t(b) %*% solve(V, b)) / k
  c(F = f, df1 = k, df2 = ddf, p = stats::pf(f, k, ddf, lower.tail = FALSE))
}

# OR 표: 절편(절단점) 제외. 95% CI는 설계 자유도의 t분포 사용.
or_table <- function(fit, ddf) {
  b <- stats::coef(fit); se <- sqrt(diag(stats::vcov(fit)))
  slope <- !grepl("|", names(b), fixed = TRUE)
  q <- stats::qt(0.975, ddf)
  data.frame(term = names(b)[slope], log_or = unname(b[slope]), se = unname(se[slope]),
    OR = exp(unname(b[slope])), ci95_lower = exp(unname(b[slope] - q * se[slope])),
    ci95_upper = exp(unname(b[slope] + q * se[slope])),
    p_value = 2 * stats::pt(abs(unname(b[slope] / se[slope])), ddf, lower.tail = FALSE),
    row.names = NULL)
}

run_model1 <- function(output_dir = "reports/week3_model1") {
  old_opt <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(old_opt), add = TRUE)
  paths <- c("data/raw/HN24_ALL(SAS).zip", "data/HN24_ALL(SAS).zip")
  found <- paths[file.exists(paths)]
  zip_path <- if (length(found)) found[1L] else if (interactive()) file.choose() else
    stop("공식 ZIP을 data/raw/ 또는 data/ 폴더에 넣어 주세요.")
  hn24 <- suppressMessages(read_knhanes_2024(zip_path))
  an <- prepare_model_design(hn24)
  ddf <- survey::degf(an)

  # 1. 주 모형(기준: 복부비만 단독군) -------------------------------------------------
  fit <- survey::svyolr(dm_stage ~ obesity_type + age + sex, design = an)
  stopifnot(all(is.finite(stats::coef(fit))), all(is.finite(diag(stats::vcov(fit)))),
            all(diag(stats::vcov(fit)) > 0))
  main <- or_table(fit, ddf)
  ob_idx <- grep("^obesity_type", names(stats::coef(fit)))
  ob_test <- wald_f(fit, ob_idx, ddf)
  cutpoints <- stats::coef(fit)[grepl("|", names(stats::coef(fit)), fixed = TRUE)]
  stopifnot(length(cutpoints) == 2L, diff(cutpoints) > 0)

  # 2. 부록: 같은 모형에서 비만 유형 기준만 '둘 다 아님'으로 바꾼 대비 ---------------------
  an_alt <- an
  an_alt$variables$obesity_type <- stats::relevel(an$variables$obesity_type,
                                                  ref = "BMI 비만 아님·복부비만 아님")
  fit_alt <- survey::svyolr(dm_stage ~ obesity_type + age + sex, design = an_alt)
  alt <- or_table(fit_alt, ddf)
  # 기준만 바꾼 같은 모형이므로 이탈도, 나이·성별 계수, 비만 유형 전체 검정이 같아야 한다.
  # (최적화 수렴 오차 수준의 차이만 허용: 상대 오차 1e-4)
  same <- c("age", "sex여자")
  stopifnot(isTRUE(all.equal(fit$deviance, fit_alt$deviance, tolerance = 1e-8)),
            isTRUE(all.equal(main$log_or[main$term %in% same], alt$log_or[alt$term %in% same],
                             tolerance = 1e-4)),
            isTRUE(all.equal(unname(ob_test["F"]),
                             unname(wald_f(fit_alt, grep("^obesity_type", names(stats::coef(fit_alt))), ddf)["F"]),
                             tolerance = 1e-4)))

  # 3. 비례오즈 가정 참고 진단(판단은 팀 공동 검토, #3) ----------------------------------
  # 두 절단점의 이분형 복합표본 로지스틱을 따로 적합해 계수를 나란히 비교한다(Brant 검정의 직관).
  an_po <- an
  an_po$variables$y_ge_pre <- as.numeric(an$variables$dm_stage >= "당뇨병 전단계")
  an_po$variables$y_ge_dm <- as.numeric(an$variables$dm_stage >= "당뇨병")
  b1 <- survey::svyglm(y_ge_pre ~ obesity_type + age + sex, an_po, family = quasibinomial())
  b2 <- survey::svyglm(y_ge_dm ~ obesity_type + age + sex, an_po, family = quasibinomial())
  terms <- main$term
  po <- data.frame(term = terms,
    OR_ordinal = main$OR,
    OR_cut1_prediabetes_or_more = exp(unname(stats::coef(b1)[terms])),
    OR_cut2_diabetes = exp(unname(stats::coef(b2)[terms])))
  po$ratio_cut2_to_cut1 <- po$OR_cut2_diabetes / po$OR_cut1_prediabetes_or_more

  # 4. 저장 ------------------------------------------------------------------------------
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  rnd <- function(x) { x[] <- lapply(x, function(c) if (is.numeric(c)) signif(c, 4) else c); x }
  label <- function(t) {
    t <- sub("^obesity_type", "비만 유형: ", t); t <- sub("^sex", "성별: ", t)
    ifelse(t == "age", "나이(1세 증가)", t)
  }
  main$label <- label(main$term); alt$label <- label(alt$term); po$label <- label(po$term)
  save_csv <- function(x, f) write.csv(rnd(x), file.path(output_dir, f), row.names = FALSE, fileEncoding = "UTF-8")
  save_csv(main, "model1_or.csv")
  save_csv(alt, "model1_or_ref_nonobese_appendix.csv")
  save_csv(po, "model1_po_check.csv")
  fit_info <- data.frame(item = c("n_unweighted", "design_df", "cut1_normal|prediabetes",
                                  "cut2_prediabetes|diabetes", "obesity_type_wald_F", "obesity_type_wald_df1",
                                  "obesity_type_wald_p"),
    value = signif(c(nrow(an$variables), ddf, unname(cutpoints), unname(ob_test[c("F", "df1", "p")])), 4))
  save_csv(fit_info, "model1_fit_info.csv")

  fmt_or <- function(d) sprintf("%.2f (%.2f–%.2f)", d$OR, d$ci95_lower, d$ci95_upper)
  fmt_p <- function(p) ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
  md_table <- function(x) {
    x[] <- lapply(x, as.character)
    c(paste0("| ", paste(names(x), collapse = " | "), " |"),
      paste0("| ", paste(rep("---", ncol(x)), collapse = " | "), " |"),
      apply(x, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
  }
  main_md <- rbind(data.frame(변수 = "비만 유형: BMI 비만 아님·복부비만 (기준)", `OR (95% CI)` = "1.00", p = "",
                              check.names = FALSE),
                   data.frame(변수 = main$label, `OR (95% CI)` = fmt_or(main), p = fmt_p(main$p_value),
                              check.names = FALSE))
  # 순서: 비만 유형 4행 → 나이 → 성별(기준 남자, 여자)
  age_row <- which(main_md$변수 == "나이(1세 증가)")
  main_md <- rbind(main_md[1:age_row, ], data.frame(변수 = "성별: 남자 (기준)", `OR (95% CI)` = "1.00", p = "",
                   check.names = FALSE), main_md[-(1:age_row), ])
  rownames(main_md) <- NULL
  alt_md <- data.frame(변수 = alt$label[grepl("비만", alt$label)],
                       `OR (95% CI)` = fmt_or(alt[grepl("비만", alt$label), ]),
                       p = fmt_p(alt$p_value[grepl("비만", alt$label)]), check.names = FALSE)
  po_md <- data.frame(변수 = po$label, 순서형 = sprintf("%.2f", po$OR_ordinal),
                      `정상 vs 전단계 이상` = sprintf("%.2f", po$OR_cut1_prediabetes_or_more),
                      `당뇨병 vs 그 외` = sprintf("%.2f", po$OR_cut2_diabetes),
                      `비(절단점2/절단점1)` = sprintf("%.2f", po$ratio_cut2_to_cut1), check.names = FALSE)
  report <- c(
    "# 세은 3주차: 모형 1 (비만 유형 + 나이 + 성별)", "",
    "## 모형", "",
    "- Y: 당뇨병 단계(정상 < 당뇨병 전단계 < 당뇨병), 복합표본 순서형 로지스틱 회귀(`survey::svyolr`, 누적 logit).",
    paste0("- 공통표본 ", format(nrow(an$variables), big.mark = ","), "명(#16·#21). 원자료 전체로 wt_itvex·kstrata·psu 설계를 만든 뒤 subset(). 설계 자유도 ", ddf, "."),
    "- 기준 범주(#24): 비만 유형 BMI 비만 아님·복부비만(복부비만 단독군), 성별 남자. 나이는 연속형(80 = 80세 이상, #13).",
    "- 95% CI·p값은 설계 자유도의 t분포를 사용했다. 비만 유형 전체 효과는 설계 기반 Wald F 검정이다.", "",
    "## 1. 모형 1 결과 (주 결과, 기준: 복부비만 단독군)", "", md_table(main_md), "",
    paste0("비만 유형 전체 검정: F(", ob_test["df1"], ", ", ob_test["df2"], ") = ", sprintf("%.2f", ob_test["F"]),
           ", p ", ifelse(ob_test["p"] < 0.001, "< 0.001", paste0("= ", sprintf("%.3f", ob_test["p"])))), "",
    "### 해석", "",
    "- OR은 누적오즈비다. 나이·성별을 보정했을 때, 해당 집단이 복부비만 단독군보다 '더 높은 당뇨병 단계(전단계 이상, 또는 당뇨병)'에 속할 오즈가 몇 배인지를 뜻한다. OR > 1은 더 높은 단계 쪽, OR < 1은 더 낮은 단계 쪽이다.",
    "- 단면자료이므로 관련성이며, 비만 유형이 당뇨병을 일으킨다거나 미래 발병 위험이라고 해석하지 않는다.",
    "- 나이 OR은 1세 증가당, 성별 OR은 여자 대 남자의 누적오즈비다.", "",
    "## 2. 부록: 같은 모형, 비만 유형 기준만 '둘 다 비만 아님'", "",
    "주 결과와 같은 모형에서 비교 기준만 바꾼 것이다(나이·성별 계수와 비만 유형 전체 검정은 주 결과와 같음을 코드에서 확인). 우리 연구는 P1과 달리 비만 아님 집단을 포함하므로, 비만이 아닌 사람과 비교한 크기를 함께 보여 준다.", "",
    md_table(alt_md), "",
    "## 3. 비례오즈 가정 참고 진단 (판단은 팀 공동 검토)", "",
    "순서형 모형은 두 절단점(정상 | 전단계 이상, 당뇨병 | 그 외)에서 OR이 같다고 가정한다. 두 절단점을 각각 이분형 복합표본 로지스틱으로 적합해 OR을 나란히 놓았다. 비(절단점2/절단점1)가 1에서 멀수록 가정이 덜 맞는 신호다. 공식 검정이 아니라 비교 자료이며, 가정 판단과 다항 로지스틱 전환 여부는 #3의 공동 검토로 정한다.", "",
    md_table(po_md), "",
    paste0("관찰: 나이·성별은 두 절단점의 OR이 거의 같다(비 ", sprintf("%.2f", po$ratio_cut2_to_cut1[po$term == "age"]), ", ",
           sprintf("%.2f", po$ratio_cut2_to_cut1[po$term == "sex여자"]), "). 비만 유형은 비가 ",
           sprintf("%.2f", min(po$ratio_cut2_to_cut1[grepl("^obesity", po$term)])), "~",
           sprintf("%.2f", max(po$ratio_cut2_to_cut1[grepl("^obesity", po$term)])),
           "로, 복부비만 단독군 대비 차이가 '정상 vs 전단계 이상'에서 더 크고 '당뇨병 vs 그 외'에서 더 작게 나타난다. 비례오즈 가정이 비만 유형에서 덜 맞을 수 있다는 신호이므로, 공동 검토에서 공식 검정과 다항 로지스틱 비교 여부를 정할 때 참고한다. 이 비교만으로 모형을 바꾸지 않는다."), "",
    "## 재실행", "", "```r", "source(\"R/fit_model1.R\", encoding = \"UTF-8\")", "result <- run_model1()", "```", "",
    "`prepare_model_design()`은 모형 2·3에서도 같은 3,968명 설계를 만들 때 쓸 수 있다. 실행 전후 survey 옵션은 복구된다.")
  writeLines(report, file.path(output_dir, "README.md"), useBytes = TRUE)
  cat("완료: ", output_dir, "\n", sep = ""); print(main_md); print(po_md)
  invisible(list(fit = fit, fit_alt = fit_alt, main = main, appendix = alt, po_check = po,
                 obesity_test = ob_test, design = an))
}

# Rscript R/fit_model1.R로 직접 실행할 때만 자동 실행한다(source()로 불러오면 함수만 정의).
if (sys.nframe() == 0L) model1 <- run_model1()
