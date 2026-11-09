# 저장소 루트에서 source("R/check_week2_integration.R", encoding = "UTF-8") 실행
# 세은 2주차 통합(#2): 공통 전처리 코드로 분석자료를 만들고,
# 대상자 선정 흐름도와 실제 표본 수·가중 비율을 구분한 통합 기술통계표(Table 1)를 생성한다.
# 각 담당자의 커밋된 결과(#16·#18·#19·#20)와 숫자가 같은지 대조한다. 다른 담당자의 스크립트는
# 다시 실행하지 않으므로 기존 보고서를 덮어쓰지 않는다. 당뇨병 단계를 Y로 하는 주 연구 회귀모형은
# 적합하지 않으며, 나이의 당뇨병 단계별 차이 검정에만 보조모형 svyglm(age ~ dm_stage_cat)을 쓴다.

for (p in c("survey", "haven")) {
  if (!requireNamespace(p, quietly = TRUE)) stop("먼저 source('setup.R')을 실행해 주세요.")
}
source("R/read_knhanes_2024.R", encoding = "UTF-8")
source("R/make_survey_design.R", encoding = "UTF-8")
source("R/make_analysis_data.R", encoding = "UTF-8")

run_week2_integration <- function(output_dir = "reports/week2_integration") {
  old_opt <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(old_opt), add = TRUE)

  paths <- c("data/raw/HN24_ALL(SAS).zip", "data/HN24_ALL(SAS).zip")
  found <- paths[file.exists(paths)]
  zip_path <- if (length(found)) found[1L] else if (interactive()) file.choose() else
    stop("공식 ZIP을 data/raw/ 또는 data/ 폴더에 넣어 주세요.")
  hn24 <- suppressMessages(read_knhanes_2024(zip_path))

  # 1. 공통 전처리 ----------------------------------------------------------------------
  a <- make_analysis_data(hn24)
  stopifnot(nrow(a) == nrow(hn24), identical(a$ID, hn24$ID))
  flow <- selection_flow(a)

  # 2. 커밋된 담당별 결과와 대조 ---------------------------------------------------------
  checks <- list()
  add_check <- function(name, ok) checks[[length(checks) + 1L]] <<- data.frame(check = name, pass = isTRUE(ok))
  read_csv <- function(f) read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8")

  ref_flow <- read_csv("reports/age35_sample/selection_flow.csv")
  add_check("선정 흐름 인원 = #16 selection_flow.csv",
            identical(as.integer(flow$n_remaining), as.integer(ref_flow$n_remaining)))

  idx <- a$analysis_complete
  ref_ob <- read_csv("reports/week2_y_obesity/obesity_by_dm_stage_unweighted.csv")
  ob_tab <- table(a$obesity_type[idx], a$dm_stage[idx])
  add_check("비만 유형 × Y 비가중 인원 = #18",
            all(as.integer(ob_tab) == as.integer(as.matrix(ref_ob[, c("normal", "prediabetes", "diabetes")]))))

  # 3. 복합표본 설계(전체 자료 → subset) -------------------------------------------------
  dd <- hn24
  for (v in c(model_vars, "analysis_complete")) dd[[v]] <- a[[v]]
  dd$dm_stage_cat <- factor(as.character(a$dm_stage), levels = dm_stage_levels)
  an <- subset(make_knhanes_design(dd), analysis_complete)
  stopifnot(nrow(an$variables) == sum(idx))
  by_stage <- c(list("전체" = an), setNames(lapply(dm_stage_levels, function(k)
    subset(an, dm_stage_cat == k)), dm_stage_levels))

  # 4. 통합 Table 1: 범주형은 '비가중 n / Y 집단 내 가중 %', 나이는 '가중 평균(SE)' ---------------
  cat_vars <- list(obesity_type = "비만 유형", sex = "성별", dm_fh = "당뇨병 가족력",
                   pa_aerobic = "유산소 신체활동", smk3 = "흡연", dr_month = "월간음주",
                   ho_incm = "가구소득", edu = "교육수준")
  fmt_n <- function(x) format(x, big.mark = ",", trim = TRUE)
  cell <- function(des, v, k) {
    x <- des$variables[[v]]
    m <- survey::svymean(stats::as.formula(paste0("~I(", v, " == '", k, "')")), des)
    c(n = sum(x == k), pct = 100 * unname(coef(m))[2])
  }
  long <- list()
  rows <- list()
  for (v in names(cat_vars)) {
    p <- survey::svychisq(stats::as.formula(paste0("~", v, " + dm_stage_cat")), an)$p.value
    for (k in levels(a[[v]])) {
      vals <- lapply(by_stage, cell, v = v, k = k)
      long[[length(long) + 1L]] <- data.frame(variable = v, category = k, scope = names(vals),
        n_unweighted = sapply(vals, `[[`, "n"), weighted_pct = round(sapply(vals, `[[`, "pct"), 1),
        row.names = NULL)
      rows[[length(rows) + 1L]] <- data.frame(variable = v, label = cat_vars[[v]], category = k,
        t(sapply(vals, function(z) paste0(fmt_n(z[["n"]]), " / ", sprintf("%.1f", z[["pct"]]), "%"))),
        p_value = if (k == levels(a[[v]])[1]) format.pval(p, digits = 2, eps = 0.001) else "",
        check.names = FALSE)
    }
  }
  age_fit <- survey::svyglm(age ~ dm_stage_cat, an)
  age_p <- survey::regTermTest(age_fit, ~dm_stage_cat)$p
  age_row <- data.frame(variable = "age", label = "나이", category = "가중 평균(SE)",
    t(sapply(by_stage, function(des) {
      m <- survey::svymean(~age, des)
      sprintf("%.1f (%.2f)", unname(coef(m)), unname(survey::SE(m)))
    })), p_value = format.pval(as.numeric(age_p), digits = 2, eps = 0.001), check.names = FALSE)
  table1 <- rbind(age_row, do.call(rbind, rows))
  n_head <- sapply(by_stage, function(des) nrow(des$variables))
  names(table1)[4:7] <- paste0(names(by_stage), " (n=", fmt_n(n_head), ")")
  long <- do.call(rbind, long)
  stopifnot(all(long$n_unweighted >= 5))
  # 같은 Y 집단 안에서 각 변수의 가중 %가 100이 되는지
  sums <- aggregate(weighted_pct ~ variable + scope, long, sum)
  stopifnot(all(abs(sums$weighted_pct - 100) < 0.5))

  # 담당별 결과와 셀 단위 대조
  ref_basic <- read_csv("reports/week2_basic/table1_basic.csv")
  mine_basic <- table1[table1$variable %in% c("age", "sex", "ho_incm", "edu"), 4:7]
  add_check("나이·성별·소득·교육 셀 = #19 table1_basic.csv",
            identical(unname(as.matrix(mine_basic)), unname(as.matrix(ref_basic[, 3:6]))))
  ref_life <- read_csv("reports/week2_lifestyle/lifestyle_by_dm_stage_weighted.csv")
  mine_life <- merge(ref_life, long, by.x = c("variable", "category", "dm_stage"),
                     by.y = c("variable", "category", "scope"))
  add_check("생활습관 비가중 n·가중 % = #20 lifestyle_by_dm_stage_weighted.csv",
            nrow(mine_life) == nrow(ref_life) &&
            all(as.integer(mine_life$n_unweighted.x) == mine_life$n_unweighted.y) &&
            all(abs(mine_life$weighted_pct.x - mine_life$weighted_pct.y) < 0.051))
  checks <- do.call(rbind, checks)
  if (!all(checks$pass)) {
    print(checks)
    stop("담당별 결과와 통합 결과가 다릅니다. 위 표를 확인하세요.")
  }

  # 5. 대상자 선정 흐름도(PNG) -------------------------------------------------------------
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  font <- switch(Sys.info()[["sysname"]], Darwin = "AppleGothic", Windows = "Malgun Gothic", "")
  grDevices::png(file.path(output_dir, "selection_flow.png"), width = 1400, height = 1500, res = 150)
  op <- graphics::par(mar = c(0, 0, 0, 0), family = font)
  graphics::plot.new(); graphics::plot.window(xlim = c(0, 10), ylim = c(0, 13))
  box <- function(x, y, w, h, txt, cex = 0.95, col = "white") {
    graphics::rect(x - w / 2, y - h / 2, x + w / 2, y + h / 2, col = col, border = "grey25", lwd = 1.4)
    graphics::text(x, y, txt, cex = cex)
  }
  ys <- seq(12, 1, length.out = 6)
  keep_txt <- c("2024 국민건강영양조사 기본DB", paste0("만 ", attr(a, "min_age"), "세 이상"), "당뇨병 단계(Y) 있음",
                "비만 유형 있음 (분석 후보)", "가족력·생활습관 모두 있음", "최종 공통표본 (모형 1~3)")
  for (i in seq_along(ys)) {
    box(3.3, ys[i], 4.8, 1.25, paste0(keep_txt[i], "\nn = ", fmt_n(flow$n_remaining[i])),
        col = if (i == 6) "grey92" else "white")
    if (i < 6) {
      graphics::arrows(3.3, ys[i] - 0.63, 3.3, ys[i + 1] + 0.63, length = 0.1, lwd = 1.4)
      ym <- (ys[i] + ys[i + 1]) / 2
      graphics::segments(3.3, ym, 6.0, ym, lwd = 1.1)
      box(8.0, ym, 3.9, 1.05, paste0(sub(" 제외$", "", flow$reason[i + 1]), "\n제외 n = ",
          fmt_n(flow$n_excluded[i + 1])), cex = 0.8)
    }
  }
  graphics::par(op); grDevices::dev.off()

  # 6. 저장·보고서 -------------------------------------------------------------------------
  save_csv <- function(x, f) write.csv(x, file.path(output_dir, f), row.names = FALSE, fileEncoding = "UTF-8")
  save_csv(flow, "selection_flow.csv")
  save_csv(table1, "table1_all.csv")
  save_csv(long, "table1_long.csv")
  save_csv(checks, "crosscheck.csv")
  md_table <- function(x) {
    x[] <- lapply(x, function(col) ifelse(is.na(col), "", as.character(col)))
    c(paste0("| ", paste(names(x), collapse = " | "), " |"),
      paste0("| ", paste(rep("---", ncol(x)), collapse = " | "), " |"),
      apply(x, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
  }
  mermaid <- c("```mermaid", "flowchart TD",
    paste0("  S0[\"2024 기본DB<br/>n = ", fmt_n(flow$n_remaining[1]), "\"]"),
    unlist(lapply(2:6, function(i) c(
      paste0("  S", i - 1, "[\"", keep_txt[i], "<br/>n = ", fmt_n(flow$n_remaining[i]), "\"]"),
      paste0("  S", i - 2, " --> S", i - 1),
      paste0("  E", i - 1, "[\"", sub(" 제외$", "", flow$reason[i]), "<br/>n = ",
             fmt_n(flow$n_excluded[i]), "\"]"),
      paste0("  S", i - 2, " -.-> E", i - 1)))), "```")
  tbl_md <- table1[, -1]; names(tbl_md)[1:2] <- c("변수", "범주")
  tbl_md[duplicated(tbl_md[[1]]), 1] <- ""
  report <- c(
    "# 2주차 통합: 공통 전처리·대상자 선정 흐름도·통합 기술통계표", "",
    "세은(2주차 통합 담당)이 세 담당자의 2주차 결과(#18 Y·비만 유형, #19 기본 특성·사회경제, #20 가족력·생활습관)를 하나의 공통 전처리 코드와 표로 묶었다.",
    paste0("분석대상은 #16 기준(만 ", attr(a, "min_age"), "세 이상, 모형 3 전체 변수 완전사례)이다. 당뇨병 단계를 Y로 하는 주 연구 회귀모형은 아직 적합하지 않았으며, 나이의 집단 비교 p값을 위한 보조모형 svyglm(age ~ 당뇨병 단계)만 사용했다. 모든 인원은 비가중 표본 수, 비율은 복합표본 가중 비율이다."), "",
    "## 1. 공통 전처리 코드", "",
    "- `R/make_analysis_data.R`의 `make_analysis_data()`가 `make_y_obesity_vars()`(세은)·`make_lifestyle_vars()`(민서)와 기본 특성 코드(조은)를 불러 원자료와 같은 행 순서의 분석자료를 만든다. 행을 지우지 않고 선정 단계 표지(`step_*`, `analysis_complete`)를 붙인다.",
    "- 3주차 모형은 이 함수로 만든 변수를 원자료에 붙여 전체 설계를 만든 뒤 `subset(design, analysis_complete)`로 같은 표본을 쓴다.",
    "- 범주 순서는 표 정리용 자연 순서다. 회귀의 기준 범주는 팀 합의(#18 제안) 후 모형 코드에서 지정한다.", "",
    "## 2. 담당별 결과와의 대조", "",
    "다른 담당자의 스크립트를 다시 실행하지 않고, 커밋된 결과 파일과 숫자를 비교했다.", "", md_table(checks), "",
    "## 3. 대상자 선정 흐름도", "", "![대상자 선정 흐름도](selection_flow.png)", "", mermaid, "",
    md_table(flow), "",
    "## 4. 통합 기술통계표(Table 1)", "",
    "범주형: 비가중 n / 해당 열(전체 또는 당뇨병 단계) 안의 가중 %. 나이: 가중 평균(평균의 SE). p값은 범주형 Rao-Scott 카이제곱, 나이는 설계 기반 Wald 검정이다.",
    "나이·성별 등을 보정하지 않은 단변량 기술통계이므로 효과로 해석하지 않는다. 비만 유형 안에서의 당뇨병 단계 분포(행 %)는 `reports/week2_y_obesity/`를 본다.", "",
    md_table(tbl_md), "",
    "## 5. 재실행", "", "```r", "source(\"R/check_week2_integration.R\", encoding = \"UTF-8\")",
    "result <- run_week2_integration()", "```", "",
    "개인별 분석자료(`result$analysis_data`)와 설계객체는 메모리에서만 쓰고 저장·업로드하지 않는다. 실행 전후 survey 옵션은 복구된다.")
  writeLines(report, file.path(output_dir, "README.md"), useBytes = TRUE)
  cat("완료: ", output_dir, " (대조 ", sum(checks$pass), "/", nrow(checks), " 통과)\n", sep = "")
  invisible(list(analysis_data = a, flow = flow, table1 = table1, checks = checks))
}

if (sys.nframe() == 0L || !interactive()) week2_integration <- run_week2_integration()
