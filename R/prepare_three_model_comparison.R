# 저장소 루트에서 source 후 prepare_three_model_comparison() 실행.
# PR #46 집계 CSV만 읽는다. 새 적합·변수 선택·민서 결과 대입은 하지 않는다.
prepare_three_model_comparison <- function(input_dir = "reports/additional_validation",
    out_dir = "reports/three_model_preparation", font_family = NULL) {
  rd <- function(f) read.csv(file.path(input_dir, f), fileEncoding = "UTF-8", check.names = FALSE)
  models <- c("start19", "result_pending", "original_model3")
  labels <- c("시작 모형 (19개)", "축소/중단 모형 (미제출)", "기존 모형 3 (9개)")
  available <- models[c(1, 3)]
  ob <- c("BMI 비만 아님·복부비만", "BMI 비만 아님·복부비만 아님",
    "BMI 비만·복부비만 아님", "BMI 비만·복부비만")
  contrasts <- paste0("obesity_type", ob[-1])
  stages <- c("정상", "당뇨병 전단계", "당뇨병")
  m <- rd("model_comparison.csv"); ors <- rd("obesity_OR.csv")
  p <- rd("standardized_probabilities.csv"); diag <- rd("proportional_odds_diagnostic.csv")
  stopifnot(setequal(m$model, available), nrow(m) == 2, all(m$n == 3914),
    nrow(ors) == 6, nrow(p) == 24, all(is.finite(c(ors$OR, ors$lower, ors$upper, p$probability, p$lower, p$upper))),
    all(ors$lower > 0), all(p$lower >= 0), all(p$upper <= 1))
  key <- function(...) do.call(paste, c(list(...), sep = "|"))
  ok <- key(ors$model, ors$contrast); pk <- key(p$model, p$obesity_type, p$stage)
  stopifnot(!anyDuplicated(ok), !anyDuplicated(pk),
    setequal(ok, key(rep(available, each = 3), rep(contrasts, 2))))
  # 중앙 열은 실제 민서 모형을 받기 전까지 모두 NA. 정상 종료/누적 중단을 임의 판정하지 않는다.
  overview <- data.frame(model = models, label = labels,
    status = c("재적합·검증 완료", "민서 결과 미제출", "재적합·검증 완료"),
    n = NA_integer_, predictors = NA_integer_, slopes = NA_integer_, design_df = NA_integer_,
    denominator_df = NA_integer_, remaining_PO_F = NA_real_, remaining_PO_df1 = NA_integer_,
    remaining_PO_df2 = NA_integer_, remaining_PO_p = NA_real_,
    termination = c("해당 없음", "미확정: 정상 종료/누적 중단 구분 필요", "해당 없음"),
    drinking = c("고위험음주", "미확정", "월간음주"))
  for (id in available) {
    ii <- match(id, overview$model); mm <- m[m$model == id, ]; dd <- diag[diag$model == id & diag$test == "remaining_joint", ]
    stopifnot(nrow(dd) == 1)
    for (k in c("n", "predictors", "slopes", "design_df", "denominator_df")) overview[ii, k] <- mm[[k]]
    overview[ii, c("remaining_PO_F", "remaining_PO_df1", "remaining_PO_df2", "remaining_PO_p")] <-
      dd[, c("F", "numerator_df", "denominator_df", "p")]
  }
  or_template <- expand.grid(contrast = contrasts, model = models, stringsAsFactors = FALSE)
  oi <- match(key(or_template$model, or_template$contrast), ok)
  for (k in c("log_OR", "SE", "OR", "lower", "upper", "denominator_df")) or_template[[k]] <- ors[[k]][oi]
  or_template$status <- ifelse(is.na(oi), "민서 결과 미제출", "PR #46 집계값")
  prob_template <- expand.grid(stage = stages, obesity_type = ob, model = models, stringsAsFactors = FALSE)
  pi <- match(key(prob_template$model, prob_template$obesity_type, prob_template$stage), pk)
  stopifnot(sum(is.na(pi)) == 12, sum(is.na(oi)) == 3)
  for (k in c("probability", "SE", "lower", "upper", "denominator_df")) prob_template[[k]] <- p[[k]][pi]
  prob_template$status <- ifelse(is.na(pi), "민서 결과 미제출", "PR #46 집계값")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  save <- function(d, f) { con <- file(file.path(out_dir, f), "wb"); on.exit(close(con)); write.csv(d, con, row.names = FALSE) }
  save(overview, "three_model_comparison_template.csv"); save(or_template, "three_model_OR_template.csv")
  save(prob_template, "three_model_probabilities_template.csv")
  if (is.null(font_family)) font_family <- if (Sys.info()[["sysname"]] == "Darwin") "AppleGothic" else
    if (.Platform$OS.type == "windows") "Malgun Gothic" else "sans"
  # 한글 글꼴은 필요 시 인수로 지정한다. macOS는 Quartz, 다른 환경은 기본 PNG 장치를 쓴다.
  open <- function(name, width, height) {
    args <- list(filename = file.path(out_dir, paste0(name, ".png")), width = width, height = height, res = 160)
    if (Sys.info()[["sysname"]] == "Darwin") args$type <- "quartz"
    do.call(grDevices::png, args)
  }
  colours <- c("#D16B24", "#3269A8"); symbols <- c(17, 16)
  open("obesity_OR_ko", 2200, 1050)
  tryCatch({
    layout(matrix(1:2, nrow = 1), widths = c(.68, .32))
    par(family = font_family, mar = c(6, 11, 6, 3))
    plot(NA, xlim = c(.29, 2.2), ylim = c(.5, 4.1), log = "x", xaxt = "n", yaxt = "n", ylab = "",
      xlab = "오즈비와 95% 신뢰구간 (기준: 복부비만만 있음)", main = "같은 3,914명에서 비만 유형 비교")
    axis(1, at = c(.3, .5, 1, 1.5, 2), labels = sprintf("%.2f", c(.3, .5, 1, 1.5, 2)))
    axis(2, at = 3:1, labels = c("둘 다 없음", "BMI 비만만 있음", "둘 다 있음"), las = 1)
    abline(v = 1, lty = 2, col = "grey60")
    for (i in 1:2) {
      d <- ors[match(key(rep(available[i], 3), contrasts), ok), ]; yy <- 3:1 + c(.10, -.10)[i]
      segments(d$lower, yy, d$upper, yy, col = colours[i], lwd = 2)
      points(d$OR, yy, pch = symbols[i], col = colours[i], cex = 1.25)
    }
    legend("topright", labels[c(1, 3)], col = colours, pch = symbols, bty = "n")
    mtext("현재 두 모형의 예비 비교 · 민서 축소/중단 모형 미제출", side = 3, line = .8, cex = .9)
    par(mar = c(6, 1, 6, 1), family = font_family)
    plot.new(); plot.window(xlim = c(0, 1), ylim = c(.5, 4.1), yaxs = "r")
    text(.02, 3.7, "모형  /  OR (95% 신뢰구간)", adj = 0, font = 2)
    for (i in 1:2) {
      d <- ors[match(key(rep(available[i], 3), contrasts), ok), ]; yy <- 3:1 + c(.10, -.10)[i]
      text(.02, yy, paste0(c("시작", "기존 3")[i], "  ",
        sprintf("%.2f (%.2f–%.2f)", d$OR, d$lower, d$upper)), adj = 0, col = colours[i], cex = .95)
    }
    text(.02, .6, "축소/중단 모형: 미제출", adj = 0, cex = .85, col = "grey40")
  }, finally = dev.off())
  open("adjusted_probabilities_ko", 2400, 1100)
  tryCatch({
    ymax <- max(.66, ceiling(max(p$upper) * 100) / 100)
    par(family = font_family, mfrow = c(1, 3), mar = c(8, 4.8, 4, 1), oma = c(3, 0, 5, 0))
    for (j in 1:3) {
      plot(NA, xlim = c(.5, 4.5), ylim = c(0, ymax), xaxt = "n", yaxt = "n", xlab = "",
        ylab = "보정 예측확률", main = stages[j])
      ticks <- seq(0, floor(ymax * 10) / 10, .1)
      axis(2, at = ticks, labels = sprintf("%.2f", ticks), las = 1, cex.axis = .9)
      axis(1, at = 1:4, labels = FALSE, tick = FALSE)
      mtext(c("복부비만만\n있음", "둘 다\n없음", "BMI 비만만\n있음", "둘 다\n있음"), side = 1, at = 1:4, line = 2.6, cex = .9)
      for (i in 1:2) {
        ix <- match(key(rep(available[i], 4), ob, rep(stages[j], 4)), pk); d <- p[ix, ]
        stopifnot(!anyNA(ix)); xx <- 1:4 + c(-.08, .08)[i]
        segments(xx, d$lower, xx, d$upper, col = colours[i], lwd = 2)
        points(xx, d$probability, pch = symbols[i], col = colours[i], cex = 1.25)
        text(xx, d$upper + c(.016, .04)[i], sprintf("%.2f", d$probability), col = colours[i], cex = .75)
      }
      if (j == 1) legend("topright", labels[c(1, 3)], col = colours, pch = symbols, bty = "n", cex = .85)
    }
    mtext("같은 3,914명에서 비만 유형별 보정 예측확률", outer = TRUE, line = 2.5, cex = 1.2, font = 2)
    mtext("현재 두 모형의 예비 비교 · 민서 축소/중단 모형 미제출", outer = TRUE, line = 1, cex = .9)
    mtext("점: 예측확률 / 선: 95% 신뢰구간 · 관측 공변량·가중치 분포 고정, 계수 델타 방법", side = 1, outer = TRUE, line = 1, cex = .85)
  }, finally = dev.off())
  lines <- c("# 세 모형 최종 비교 준비", "",
    "**준비 완료, 최종 비교 미완료.** PR #46의 집계 결과로 비교표 틀과 한글 예비 그림을 만들었다. 민서의 1단계 이후 결과는 아직 없어 축소/중단 모형 수치는 NA로 남겼다. 이는 결측 자료가 아니라 결과 미제출 표시다.", "",
    "| 항목 | 시작 모형 | 민서 축소/중단 모형 | 기존 모형 3 재적합 |", "|---|---|---|---|",
    "| 분석 인원 | 3,914 | 미제출·같은 표본인지 검증 필요 | 3,914 |",
    "| 설명변수 수 | 19 | 미제출 | 9 |", "| 기울기 수 / 추론 분모 df | 37 / 124 | 미제출 | 19 / 142 |",
    "| 나머지 제약 공동 진단 p | 0.229 | 미제출 | 0.238 |",
    "| 음주 정의 | 고위험음주 | 결과 변수 목록 확인 필요 | 월간음주 |", "",
    "## 한글 예비 그림", "", "![비만 유형 OR](obesity_OR_ko.png)", "", "![보정 확률](adjusted_probabilities_ko.png)", "",
    "가로 두 줄 라벨·소수 둘째 자리로 정리했다. 확률 그림은 x축 눈금을 생략하고 라벨을 아래로 띄웠으며, OR·95% 신뢰구간 수치는 별도 오른쪽 패널에 표시했다. 확률 축은 0에서 시작하며 현재 모든 신뢰구간을 포함하는 0–0.66을 쓴다. 향후 신뢰구간 상한이 커지면 축도 함께 확장한다. 축소/중단 모형의 가짜 점이나 선은 그리지 않았다.", "",
    "## 민서 결과를 받은 뒤", "",
    "1. 실행 커밋·최종 변수 목록·단계별 제거/보호/중단 기록과 정상 종료/누적 중단 구분을 확인한다.",
    "2. 같은 새 3,914명과 설계·코딩·가족력 제약을 확인하고 독립 재적합한다. 누적 중단이면 직전 유효 모형을 검증하며 정상 종료로 바꾸지 않는다.",
    "3. GVIF·수렴·재시작·비례오즈 관련 진단·관측/시나리오 확률을 점검한다. 검증 전에는 중앙 칸을 채우지 않는다.",
    "4. 세 모형 OR/CI·보정 확률 비교와 전체 실행 출력을 완성한 뒤 세은 교차 리뷰·팀 해석을 진행한다.", "",
    "기존 두 모형은 음주 정의가 달라 중첩 모형으로 간주하지 않는다. 이 준비 작업은 anova/LRT·dAIC·추가 변수 선택을 수행하지 않는다. 비유의 진단은 가정 충족의 증명이 아니며, 단면자료 확률을 미래 위험·인과효과로 해석하지 않는다. 선택 후 CI는 모형 선택 불확실성까지 보정한 구간이 아니다.", "",
    "## 재실행", "", "```r", 'source("R/prepare_three_model_comparison.R", encoding = "UTF-8")',
    "prepare_three_model_comparison()", "```", "",
    "원자료 없이 PR #46의 집계 CSV로 실행한다. font_family 인수로 설치된 한글 글꼴을 지정할 수 있다. 기존 reports/additional_validation 산출물은 보존한다.")
  con <- file(file.path(out_dir, "README.md"), "wb"); writeLines(enc2utf8(lines), con, useBytes = TRUE); close(con)
  message("비교 준비 PASS: 모형 3행(민서 결과 1행 대기), OR 9행(3행 NA), 확률 36행(12행 NA), 한글 그림 2개")
  invisible(list(comparison = overview, or = or_template, probabilities = prob_template))
}
