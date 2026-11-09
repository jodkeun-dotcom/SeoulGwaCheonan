# 조은 2주차: 기본 특성·사회경제 기술통계. 저장소 루트에서 실행한다.
# 개인별 자료·설계는 메모리에만 유지하고 집계표만 저장한다.
run_week2_basic <- function(output_dir = "reports/week2_basic/local") {
  if (!requireNamespace("survey", quietly = TRUE)) stop("먼저 setup.R을 실행해 주세요.")
  previous_options <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(previous_options), add = TRUE)
  e <- new.env(parent = globalenv())
  # 1주차의 확정한 정의·선정 규칙을 재사용한다. 과거 점검표도 동일하게 재생성된다.
  invisible(capture.output(source("R/check_age35_sample.R", local = e, encoding = "UTF-8")))
  source("R/make_survey_design.R", local = TRUE, encoding = "UTF-8")
  data <- e$d
  mv <- e$model_variables
  stopifnot(nrow(data) == nrow(mv), length(e$complete_age35) == nrow(data),
    identical(e$complete_age35, !is.na(mv$age) & mv$age >= 35 & complete.cases(mv)),
    !anyNA(data$ID), !anyDuplicated(data$ID))
  codes <- list(sex = 1:2, ho_incm = 1:4, edu = 1:4, dm_stage = 1:3)
  for (v in names(codes)) {
    if (any(!is.na(mv[[v]]) & !mv[[v]] %in% codes[[v]])) stop("범위 밖 코드: ", v)
  }
  stopifnot(all(is.na(mv$age) | mv$age %in% 1:80))
  labels <- list(sex = c("남자", "여자"), ho_incm = c("하", "중하", "중상", "상"),
    edu = c("초졸 이하", "중졸", "고졸", "대졸 이상"))
  # 복사·대입만 사용한다. 기본DB에 검진·설문 변수가 이미 있어 별도 병합은 하지 않는다.
  for (v in names(mv)) data[[v]] <- mv[[v]]
  data$dm_stage <- factor(mv$dm_stage, 1:3, c("정상", "당뇨병 전단계", "당뇨병"), ordered = TRUE)
  for (v in names(labels)) data[[v]] <- factor(mv[[v]], codes[[v]], labels[[v]])
  data$analysis_complete <- e$complete_age35
  data$candidate <- e$obesity_ok
  data$selection_group <- factor(ifelse(data$analysis_complete, "포함", "제외"), c("포함", "제외"))
  stopifnot(identical(data$ID, e$d$ID), nrow(data) == nrow(e$d))
  design_all <- make_knhanes_design(data)
  analysis_design <- subset(design_all, analysis_complete)
  candidate_design <- subset(design_all, candidate)
  stopifnot(nrow(analysis_design$variables) == tail(e$n, 1),
    !anyNA(analysis_design$variables[, names(mv)]))

  # 각 Y 집단 내부의 비율(열 %)을 산출한다. 전체/집단별 분모를 명시한다.
  scope_designs <- c(list("전체" = analysis_design),
    setNames(lapply(levels(data$dm_stage), function(k) subset(analysis_design, dm_stage == k)),
      levels(data$dm_stage)))
  proportion_table <- function(designs) {
    do.call(rbind, lapply(names(designs), function(scope) {
      des <- designs[[scope]]
      do.call(rbind, lapply(names(labels), function(v) {
        x <- des$variables[[v]]
        do.call(rbind, lapply(labels[[v]], function(k) {
          # 결측 포함·제외 비교에서는 변수별 관측된 응답만 분모로 삼는다.
          obs <- !is.na(x)
          dg <- des[obs, ]
          dg$variables$indicator <- as.numeric(dg$variables[[v]] == k)
          m <- survey::svymean(~indicator, dg)
          ci <- survey::svyciprop(~indicator, dg, method = "logit", df = survey::degf(dg))
          est <- as.numeric(coef(m)); se <- as.numeric(survey::SE(m))
          direct <- weighted.mean(dg$variables$indicator, as.numeric(weights(dg)))
          stopifnot(isTRUE(all.equal(est, direct, tolerance = 1e-10)),
            is.finite(se), se > 0)
          bounds <- as.numeric(confint(ci))
          data.frame(scope = scope, variable = v, category = k,
            n_scope = nrow(des$variables), n_observed = sum(obs), n_missing = sum(!obs),
            n_unweighted = sum(x == k, na.rm = TRUE), pct_unweighted = 100 * mean(x[obs] == k),
            weighted_pct = 100 * est, se_pct = 100 * se,
            ci95_lower = 100 * bounds[1], ci95_upper = 100 * bounds[2],
            rse_pct = 100 * se / est)
        }))
      }))
    }))
  }
  age_table <- function(designs) {
    do.call(rbind, lapply(names(designs), function(scope) {
      des <- designs[[scope]]
      a <- des$variables$age
      stopifnot(!anyNA(a), all(a >= 35))
      m <- survey::svymean(~age, des)
      mean_w <- as.numeric(coef(m)); se <- as.numeric(survey::SE(m))
      ci <- mean_w + c(-1, 1) * qt(.975, df = survey::degf(des)) * se
      stopifnot(isTRUE(all.equal(mean_w, weighted.mean(a, as.numeric(weights(des))), tolerance = 1e-10)),
        is.finite(se), se > 0)
      data.frame(scope = scope, n_unweighted = length(a), mean_unweighted = mean(a),
        sd_unweighted = sd(a), mean_weighted = mean_w,
        sd_weighted = sqrt(as.numeric(coef(survey::svyvar(~age, des)))),
        se_mean = se, ci95_lower = ci[1], ci95_upper = ci[2])
    }))
  }
  categorical <- proportion_table(scope_designs)
  age <- age_table(scope_designs)
  groups <- setNames(lapply(c("포함", "제외"), function(k) subset(candidate_design, selection_group == k)),
    c("포함", "제외"))
  selection_cat <- proportion_table(groups)
  selection_age <- age_table(groups)
  # 분모·합계 검증. 결측은 분석표본에서 0, 후보 제외 집단에서는 항목별로 남을 수 있다.
  for (tab in list(categorical, selection_cat)) {
    for (key in unique(paste(tab$scope, tab$variable))) {
      z <- tab[paste(tab$scope, tab$variable) == key, ]
      stopifnot(sum(z$n_unweighted) == z$n_observed[1],
        abs(sum(z$weighted_pct) - 100) < 1e-7,
        all(z$ci95_lower <= z$weighted_pct & z$ci95_upper >= z$weighted_pct))
    }
  }
  stopifnot(all(categorical$n_missing == 0))
  # 공개 표에서는 관측 범주의 작은 칸이 있으면 멈춘다. 결측 수는 별도로 범위를 표시한다.
  if (any(c(categorical$n_unweighted, selection_cat$n_unweighted) %in% 1:4)) {
    stop("공개 빈도표의 작은 칸을 검토해 주세요.")
  }
  # 포함/제외 비교의 작은 결측 수와 그 보완 분모는 공개표에 함께 싣지 않는다.
  # 아래 실행 자료에서는 공개 전 n_missing 작은 칸 여부를 추가 확인한다.
  if (any(selection_cat$n_missing %in% 1:4)) stop("포함/제외 표의 작은 결측 칸을 검토해 주세요.")
  domain_audit <- do.call(rbind, lapply(names(scope_designs), function(k) {
    a <- audit_survey_domain(design_all, scope_designs[[k]])
    data.frame(scope = k, a)
  }))
  audit <- data.frame(item = c("원자료 인원", "ID 결측", "ID 중복", "개인별 행 순서 일치",
    "만35세 이상 Y·비만 유형 유효 후보", "최종 공통표본", "공변량 결측 추가 제외",
    "최종표본 기본4변수 결측", "원설계 층 수", "원설계 조사구 수", "원설계 자유도", "분석설계 자유도"),
    value = c(nrow(data), sum(is.na(data$ID)), sum(duplicated(data$ID)),
      as.integer(identical(data$ID, e$d$ID)), sum(data$candidate), sum(data$analysis_complete),
      sum(data$candidate & !data$analysis_complete),
      sum(!complete.cases(analysis_design$variables[, c("age", "sex", "ho_incm", "edu")])),
      length(unique(data$kstrata)), nrow(unique(data[, c("kstrata", "psu")])),
      survey::degf(design_all), survey::degf(analysis_design)))
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  save_csv <- function(x, name) write.csv(x, file.path(output_dir, name), row.names = FALSE,
    fileEncoding = "UTF-8")
  save_csv(categorical, "categorical_by_dm_stage.csv")
  save_csv(age, "age_by_dm_stage.csv")
  save_csv(selection_cat, "included_excluded_categorical.csv")
  save_csv(selection_age, "included_excluded_age.csv")
  save_csv(domain_audit, "domain_psu_audit.csv")
  save_csv(audit, "data_design_audit.csv")
  # 발표용 표: 범주형은 비가중 n / 가중 %, 나이는 가중 평균(SE). 소수 첫째 자리로 표시한다.
  rows <- rbind(data.frame(variable = "age", category = "나이: 가중 평균(SE)"),
    unique(categorical[, c("variable", "category")]))
  for (scope in names(scope_designs)) {
    a <- age[age$scope == scope, ]
    values <- c(sprintf("%.1f (%.2f)", a$mean_weighted, a$se_mean),
      vapply(seq_len(nrow(rows) - 1L), function(i) {
        z <- categorical[categorical$scope == scope & categorical$variable == rows$variable[i + 1L] &
          categorical$category == rows$category[i + 1L], ]
        sprintf("%s / %.1f%%", format(z$n_unweighted, big.mark = ",", trim = TRUE), z$weighted_pct)
      }, character(1)))
    rows[[paste0(scope, " (n=", nrow(scope_designs[[scope]]$variables), ")")]] <- values
  }
  save_csv(rows, "table1_basic.csv")
  md_table <- function(x) {
    x[] <- lapply(x, function(v) if (is.numeric(v)) format(round(v, 2), trim = TRUE) else as.character(v))
    c(paste0("| ", paste(names(x), collapse = " | "), " |"),
      paste0("| ", paste(rep("---", ncol(x)), collapse = " | "), " |"),
      apply(x, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
  }
  report <- c("# 조은 2주차: 기본 특성·사회경제 기초분석", "",
    "## 분석대상·코딩", "",
    paste0("2024 건강설문·검진 자료. 만 35세 이상 완전사례 ", nrow(analysis_design$variables),
      "명을 모형 1~3의 공통표본으로 사용한다. 영양조사는 추가하지 않는다."),
    "나이는 연속형 공개값을 유지하며 80은 80세 이상이다. 따라서 평균은 탑코딩된 공개 연령의 평균이며 실제 고령자의 정확한 평균 연령이 아니다.",
    "성별은 남자/여자, 가구소득 ho_incm은 공식 사분위, 교육 edu는 공식 4범주를 사용한다. 현재 표의 범주 순서는 표시용이며 회귀 기준 범주를 새로 확정하지 않는다.", "",
    "## 자료 결합·설계 검증", "", md_table(audit), "",
    "기본DB에 필요한 자료가 결합되어 있어 추가 병합은 하지 않았다. 원자료와 파생변수는 같은 행 순서로 대입하고 ID 결측·중복·행 순서를 검사했다. 다른 파일 간 병합의 일치도를 검사한 결과는 아니다.",
    "전체 6,997명에서 wt_itvex·kstrata·psu로 설계를 만든 뒤 subset()으로 공통표본과 각 Y 집단을 선택했다. Taylor 선형화, survey.lonely.psu='fail', survey.adjust.domain.lonely=FALSE를 사용하며 실행 종료 시 기존 옵션을 복구한다.", "",
    "## 당뇨병 단계별 기본 특성·사회경제 분포", "",
    "범주형 셀은 **실제 표본 수 n / 해당 열(당뇨병 단계) 내부의 가중 비율**이다. 가중 %는 n을 열 합계로 나눈 단순 비율과 다르다. 나이는 가중 평균(SE)이며 SE는 평균의 표준오차다.", "",
    md_table(rows), "",
    "전체·단계별 범주 비율 합계 100%, 실제 인원 합계, 직접 가중계산과 추정값의 일치를 검증했다. 반올림으로 표시된 합계는 100%와 조금 다를 수 있다.",
    "범주형 95% CI는 svyciprop 로짓 방법과 하위집단 설계 자유도를 사용한다. 나이 평균 CI는 설계 자유도를 사용한 t 구간이다. CSV에는 반올림 전 값·SE·95% CI를 저장했다. age CSV의 sd_weighted는 분포의 표준편차이며 se_mean과 구분한다.", "",
    "## 포함·제외 집단의 기본 특성", "",
    "후보 4,488명 중 포함 3,968명과 공변량 결측으로 제외된 520명을 비교한다. 나이는 아래 표, 성별·소득·교육은 included_excluded_categorical.csv에 제시한다. 이 표의 범주 비율 분모는 변수별 관측 응답자다. n_scope, n_observed, n_missing을 함께 확인하며 결측자를 없음으로 바꾸지 않는다.", "",
    md_table(selection_age), "",
    "포함·제외 집단 차이는 결측 편향 점검 자료다. 단순한 집단 차이를 인과효과로 해석하거나 이를 보고 확정한 결측 제외 기준을 바꾸지 않는다. 생활습관 결측의 상세 점검과 결측 편향에 대한 최종 논의는 민서 결과와 함께 통합한다.", "",
    "## 해석 범위와 다음 단계", "",
    "이 결과는 만 35세 이상에서 현재 변수에 관측값이 있는 공통표본의 기술통계다. 모든 35세 이상 성인의 당뇨병 유병률로 일반화하지 않는다. 집단별 차이는 나이·성별 등을 동시에 보정한 효과가 아니며 인과관계나 미래 발병 예측 결과가 아니다.",
    "원시자료·개인별 분석자료·ID·설계객체는 공개하지 않았다. domain_psu_audit.csv에서 각 집단의 관측 조사구 수를 확인할 수 있다. 관측 조사구 수만으로 분산 옵션을 자동 변경하지 않는다.",
    "세은의 비만 유형×당뇨병 단계 표, 민서의 가족력·생활습관 표와 통합하고 희소 칸·회귀 기준 범주를 합의한 뒤 모형을 적합한다. 회귀와 유의성 검정은 이번 담당 작업에 포함하지 않았다.", "",
    "## 실행", "", "```r", "# 저장소 루트에서 실행. 결과 객체의 설계는 메모리에만 유지한다.",
    "source(\"R/check_week2_basic.R\", encoding = \"UTF-8\")", "result <- run_week2_basic()", "```", "",
    "기본 출력은 Git에서 제외된 reports/week2_basic/local/이다. 커밋된 reports/week2_basic/ 표는 검토용 스냅숏이다. 재실행하면 1주차 생활습관 점검표·선정 흐름표도 같은 내용으로 다시 쓰인다.", "",
    "근거: 확정 변수정의서 docs/variable_dictionary.md, 분석대상 기준 docs/analysis_sample_policy.md, 기존 R/make_survey_design.R와 2024 국민건강영양조사 이용지침서.")
  writeLines(report, file.path(output_dir, "README.md"), useBytes = TRUE)
  writeLines(trimws(capture.output(sessionInfo()), which = "right"), file.path(output_dir, "session_info.txt"))
  message("조은 2주차 집계 결과: ", output_dir)
  list(design_all = design_all, analysis_design = analysis_design, table1 = rows,
    categorical = categorical, age = age, selection_cat = selection_cat, selection_age = selection_age,
    audit = audit)
}
