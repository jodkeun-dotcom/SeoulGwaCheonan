# 실제 독립 재적합 결과만 그린다. 축소 모형은 최종 채택과 구분한다.
plot_three_models <- function(ors, probs, out_dir, font_family = NULL) {
  ids <- c("start19", "reduced7", "original_model3")
  labels <- c("시작 모형 (19개)", "후진제거 결과 (7개)", "기존 모형 3 (9개)")
  cols <- c("#D16B24", "#167C60", "#3269A8"); symbols <- c(17, 15, 16)
  ob <- c("BMI 비만 아님·복부비만", "BMI 비만 아님·복부비만 아님",
    "BMI 비만·복부비만 아님", "BMI 비만·복부비만")
  stages <- c("정상", "당뇨병 전단계", "당뇨병")
  stopifnot(nrow(ors) == 9L, nrow(probs) == 36L)
  if (is.null(font_family)) font_family <- if (Sys.info()[["sysname"]] == "Darwin") "AppleGothic" else
    if (.Platform$OS.type == "windows") "Malgun Gothic" else "sans"
  open <- function(name, width, height) {
    args <- list(filename = file.path(out_dir, name), width = width, height = height, res = 160)
    if (Sys.info()[["sysname"]] == "Darwin") args$type <- "quartz"
    do.call(grDevices::png, args)
  }
  open("three_model_OR.png", 2400, 1250)
  tryCatch({
    layout(matrix(1:2, nrow = 1), widths = c(.67, .33))
    par(family = font_family, mar = c(7, 11, 6, 2))
    plot(NA, xlim = c(.29, 2.15), ylim = c(.5, 4.1), log = "x", xaxt = "n", yaxt = "n", ylab = "",
      xlab = "오즈비와 95% 신뢰구간 (기준: 복부비만만 있음)", main = "같은 3,914명에서 세 모형의 비만 유형 비교")
    ticks <- c(.3, .5, 1, 1.5, 2); axis(1, at = ticks, labels = sprintf("%.2f", ticks))
    axis(2, at = 3:1, labels = c("둘 다 없음", "BMI 비만만 있음", "둘 다 있음"), las = 1)
    abline(v = 1, col = "grey60", lty = 2)
    for (i in 1:3) {
      d <- ors[ors$model == ids[i], ]; d <- d[match(paste0("obesity_type", ob[-1]), d$contrast), ]
      yy <- 3:1 + c(.16, 0, -.16)[i]
      segments(d$lower, yy, d$upper, yy, col = cols[i], lwd = 2)
      points(d$OR, yy, col = cols[i], pch = symbols[i], cex = 1.2)
    }
    legend("topright", labels, col = cols, pch = symbols, bty = "n", cex = .95)
    mtext("보조 분석: 후보 확장·후진제거 민감도 / 주 분석 모형 3은 원래 3,968명", side = 3, line = .8, cex = .85)
    mtext("후진제거 결과 모형의 CI는 선택 후 값: 변수 선택 과정을 보정한 확증적 결과가 아님", side = 1, line = 5, cex = .78)
    par(family = font_family, mar = c(7, 1, 6, 1))
    plot.new(); plot.window(xlim = c(0, 1), ylim = c(.5, 4.1), yaxs = "r")
    text(.02, 3.7, "모형  /  OR (95% 신뢰구간)", adj = 0, font = 2)
    for (i in 1:3) {
      d <- ors[ors$model == ids[i], ]; d <- d[match(paste0("obesity_type", ob[-1]), d$contrast), ]
      text(.02, 3:1 + c(.16, 0, -.16)[i], paste0(c("시작", "축소", "기존 3")[i], "  ",
        sprintf("%.2f (%.2f–%.2f)", d$OR, d$lower, d$upper)), adj = 0, col = cols[i], cex = .95)
    }
  }, finally = dev.off())
  open("three_model_probabilities.png", 2500, 1150)
  tryCatch({
    ymax <- max(.66, ceiling(max(probs$upper) * 100) / 100)
    par(family = font_family, mfrow = c(1, 3), mar = c(8, 5, 4, 1), oma = c(4, 0, 5, 0))
    for (j in 1:3) {
      plot(NA, xlim = c(.5, 4.5), ylim = c(0, ymax), xaxt = "n", yaxt = "n", xlab = "",
        ylab = "보정 예측확률", main = stages[j])
      ticks <- seq(0, floor(ymax * 10) / 10, .1)
      axis(2, at = ticks, labels = paste0(round(ticks * 100), "%"), las = 1)
      axis(1, at = 1:4, labels = FALSE, tick = FALSE)
      mtext(c("복부비만만\n있음", "둘 다\n없음", "BMI 비만만\n있음", "둘 다\n있음"), side = 1, at = 1:4, line = 2.6, cex = .95)
      for (i in 1:3) {
        d <- probs[probs$model == ids[i] & probs$stage == stages[j], ]
        d <- d[match(ob, d$obesity_type), ]; xx <- 1:4 + c(-.12, 0, .12)[i]
        segments(xx, d$lower, xx, d$upper, col = cols[i], lwd = 2)
        points(xx, d$probability, col = cols[i], pch = symbols[i], cex = 1.25)
      }
      if (j == 1) legend("topright", labels, col = cols, pch = symbols, bty = "n", cex = .85)
    }
    mtext("같은 3,914명의 공변량 분포에서 보정한 세 모형 예측확률", outer = TRUE, line = 2.5, cex = 1.2, font = 2)
    mtext("단면자료의 보정 확률 · 미래 발병 위험이나 인과효과가 아님", outer = TRUE, line = 1, cex = .9)
    mtext("점: 보정 확률 / 선: 95% CI · 관측 공변량·가중치 분포 고정, 계수 델타 방법", side = 1, outer = TRUE, line = 1, cex = .85)
    mtext("후진제거 결과 모형의 CI는 선택 후 값: 변수 선택 과정을 보정한 확증적 결과가 아님", side = 1, outer = TRUE, line = 2.3, cex = .85)
  }, finally = dev.off())
}
