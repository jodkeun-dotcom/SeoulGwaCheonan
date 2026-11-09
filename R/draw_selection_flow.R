# 저장소 루트에서 실행. 원자료 없이 확정된 집계 CSV로 흐름도를 만든다.
draw_selection_flow <- function(output_dir = "reports/age35_sample/local", font_family = NULL) {
  flow <- read.csv("reports/age35_sample/selection_flow.csv", fileEncoding = "UTF-8")
  stopifnot(identical(as.integer(flow$step), 0:5), nrow(flow) == 6L,
    all(is.finite(flow$n_remaining)), all(flow$n_remaining > 0),
    all(flow$n_excluded[-1] == -diff(flow$n_remaining)),
    sum(flow$n_excluded[-1]) + tail(flow$n_remaining, 1) == flow$n_remaining[1])
  included <- c("2024 국민건강영양조사 전체", "만 35세 이상",
    "당뇨병 단계 확인 가능", "비만 유형 분류 가능",
    "가족력·생활습관 결측 없음", "최종 공통 분석대상")
  excluded <- c("만 35세 미만 또는\n연령 결측", "당뇨병 단계(Y) 결측",
    "비만 유형 결측", "가족력·신체활동·흡연·음주\n중 하나 이상 결측",
    "성별·가구소득·교육\n중 하나 이상 결측")
  count <- function(n) paste0(format(n, big.mark = ",", trim = TRUE), "명")
  if (is.null(font_family)) {
    font_family <- switch(Sys.info()[["sysname"]], Darwin = "AppleGothic",
      Windows = "Malgun Gothic", "sans")
  }
  paint <- function() {
    par(mar = c(0, 0, 0, 0), family = font_family, xaxs = "i", yaxs = "i")
    plot.new(); plot.window(xlim = c(0, 1), ylim = c(0, 1))
    text(.05, .973, "대상자 선정 흐름도", adj = c(0, .5), cex = 2.1, font = 2, col = "#17324D")
    text(.05, .936, "2024 건강설문·검진조사 | 만 35세 이상 | 완전사례 분석", adj = c(0, .5),
      cex = 1.05, col = "#526579")
    ys <- seq(.855, .135, length.out = 6)
    for (i in 1:5) {
      mid <- mean(ys[c(i, i + 1L)])
      arrows(.30, ys[i] - .045, .30, ys[i + 1L] + .045,
        length = .08, col = "#7890A6", lwd = 1.8)
      arrows(.30, mid, .61, mid, length = .08, col = "#B3A29B", lwd = 1.4)
      rect(.61, mid - .044, .97, mid + .044, col = "#FFF7F2", border = "#E4CBBF", lwd = 1)
      text(.79, mid + .012, excluded[i], cex = .94, col = "#674E43")
      text(.79, mid - .025, paste0("제외 ", count(flow$n_excluded[i + 1L])),
        cex = 1.03, font = 2, col = "#945336")
    }
    for (i in seq_along(ys)) {
      final <- i == 6L
      rect(.06, ys[i] - .045, .54, ys[i] + .045,
        col = if (final) "#176B87" else "#F0F6FB", border = if (final) "#176B87" else "#BED0DF", lwd = 1.2)
      text(.30, ys[i] + .015, included[i], cex = 1.05,
        col = if (final) "white" else "#17324D", font = if (final) 2 else 1)
      text(.30, ys[i] - .019, count(flow$n_remaining[i]), cex = 1.4, font = 2,
        col = if (final) "white" else "#176B87")
    }
    text(.05, .060, "인원은 모두 비가중 표본 수이며, 제외 인원은 바로 앞 단계에서 새로 제외된 수입니다.",
      adj = c(0, .5), cex = .92, col = "#526579")
    text(.05, .034, paste0("모형 1~3은 동일한 ", count(tail(flow$n_remaining, 1)),
      " 사용 · 가족력 ‘모름’은 별도 범주 유지 · 영양조사 미사용"),
      adj = c(0, .5), cex = .92, col = "#526579")
  }
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  # 각 파일의 장치를 함수 범위에서 열고 닫아 오류 때도 장치가 남지 않게 한다.
  export <- function(path) {
    device_type <- if (Sys.info()[["sysname"]] == "Darwin") "quartz" else "cairo"
    png(path, width = 1800, height = 1800, res = 180, type = device_type, bg = "white")
    on.exit(dev.off(), add = TRUE)
    paint()
  }
  export(file.path(output_dir, "selection_flow.png"))
  message("선정 흐름도 생성: ", output_dir)
  invisible(flow)
}
