# 최종 채택 모형 3 및 같은 엔진의 단계별 비교. 원시자료/기존 산출물을 변경하지 않는다.
report_week3_final <- function(out_dir = "reports/week3_final", font_family = NULL) {
  source("R/run_week3_model3_ppo.R", encoding = "UTF-8")
  source("R/run_week3_model1_vglm.R", encoding = "UTF-8")
  temp <- tempfile("final_models_"); dir.create(temp)
  on.exit(unlink(temp, recursive = TRUE), add = TRUE)
  z <- run_week3_model3_ppo(out_dir = file.path(temp, "ppo"))
  m1 <- run_week3_model1_vglm(out_dir = file.path(temp, "model1"))
  stopifnot(length(z$warnings) == 0L)
  cols <- names(z$outputs$odds_ratios)
  first <- m1$odds_ratios[, cols]; first$model <- "model1_po"
  ors <- rbind(first, z$outputs$odds_ratios[z$outputs$odds_ratios$model %in% c("model2_ppo", "model3_ppo"), cols])
  # 10개 분석 CSV와 모형 1 원 계산값을 기존 스냅샷과 대조한다.
  for (nm in setdiff(names(z$outputs), "package_versions")) {
    expected <- read.csv(file.path("reports/week3_model3_ppo", paste0(nm, ".csv")), check.names = FALSE)
    stopifnot(isTRUE(all.equal(z$outputs[[nm]], expected, tolerance = 1e-6, check.attributes = FALSE)))
  }
  expected1 <- read.csv("reports/week3_model1/integration_svy_vglm_or.csv")
  stopifnot(isTRUE(all.equal(m1$odds_ratios, expected1, tolerance = 1e-6, check.attributes = FALSE)))
  wald <- function(m, pattern, ddf) {
    b <- coef(m); ii <- grep(pattern, names(b)); V <- vcov(m)[ii, ii, drop = FALSE]
    f <- drop(crossprod(b[ii], solve(V, b[ii]))) / length(ii)
    c(F = f, numerator_df = length(ii), denominator_df = ddf, p = pf(f, length(ii), ddf, lower.tail = FALSE))
  }
  mods <- list(m1$fit, z$models$model2_ppo, z$models$model3_ppo)
  dfs <- c(156, 148, 142)
  obesity <- t(vapply(1:3, function(i) wald(mods[[i]], "^obesity_type", dfs[i]), numeric(4)))
  cmp <- data.frame(model = c("모형 1", "모형 2", "모형 3 (최종)"),
    form = c("일반 비례오즈", "가족력 부분 비례오즈", "가족력 부분 비례오즈"),
    adjustment = c("나이·성별", "+ 가족력·신체활동·흡연·음주", "+ 가구소득·교육"),
    n = 3968L, slopes = c(5L, 13L, 19L), obesity, row.names = NULL)
  added <- rbind(wald(mods[[2]], "^(dm_fh|pa_aerobic|smk3|dr_month)", 148),
    wald(mods[[3]], "^(ho_incm|edu)", 142))
  added <- data.frame(comparison = c("모형 1 → 모형 2", "모형 2 → 모형 3"), added, row.names = NULL)
  stopifnot(added$numerator_df == c(8, 6), cmp$denominator_df == dfs,
    abs(added$F[2] - z$outputs$model_comparison$F[1]) < 1e-10)
  groups <- c("BMI 비만 아님·복부비만 아님", "BMI 비만·복부비만 아님", "BMI 비만 아님·복부비만", "BMI 비만·복부비만")
  labels <- c("둘 다 없음", "BMI 비만만", "복부비만만", "둘 다 비만")
  ob <- ors[grepl("^obesity_type", ors$coefficient), ]
  ob$group <- labels[match(sub("^obesity_type", "", ob$coefficient), groups)]
  prob <- z$outputs$standardized_probabilities
  prob <- prob[prob$model == "model3_ppo", ]; prob$group <- labels[match(prob$obesity_type, groups)]
  stopifnot(nrow(ob) == 9L, !anyNA(ob$group), nrow(prob) == 12L,
    max(abs(aggregate(probability ~ obesity_type, prob, sum)$probability - 1)) < 1e-10)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  save <- function(d, name) write.csv(d, file.path(out_dir, name), row.names = FALSE, fileEncoding = "UTF-8")
  save(cmp, "model_comparison.csv"); save(added, "added_block_wald.csv")
  save(ors, "all_odds_ratios.csv"); save(ob, "obesity_odds_ratios.csv")
  save(prob, "model3_probabilities.csv"); save(z$outputs$package_versions, "package_versions.csv")
  sources <- c("reports/week3_model1/integration_svy_vglm_or.csv", "reports/week3_model1/integration_svy_vglm_wald.csv",
    paste0("reports/week3_model3_ppo/", setdiff(names(z$outputs), "package_versions"), ".csv"))
  save(data.frame(path = sources, md5 = unname(tools::md5sum(sources))), "source_checksums.csv")
  if (is.null(font_family)) font_family <- if (capabilities("aqua")) "Apple SD Gothic Neo" else "sans"
  navy <- "#15324F"; blue <- "#176B96"; green <- "#158477"; grey <- "#8596A5"
  device <- function(file, width, height, draw) {
    png(file.path(out_dir, file), width = width, height = height, res = 180,
      type = if (capabilities("aqua")) "quartz" else getOption("bitmapType"))
    tryCatch({par(family = font_family, fg = navy, col.axis = navy, col.lab = navy); draw()}, finally = dev.off())
  }
  pfmt <- function(p) ifelse(p < .001, "<0.001", sprintf("%.4f", p))
  ci <- function(d) sprintf("%.2f (%.2f–%.2f)", d$OR, d$lower, d$upper)
  display <- data.frame(항목 = c("모형", "보정변수 추가", "분석 인원", "기울기 수 / 추론 자유도", "비만 유형 전체 F", "비만 유형 전체 p", "이전 모형 대비 추가 블록"), check.names = FALSE)
  for (i in 1:3) display[[cmp$model[i]]] <- c(cmp$form[i], cmp$adjustment[i], "3,968명",
    paste(cmp$slopes[i], "/", cmp$denominator_df[i]), sprintf("F(3,%d) = %.2f", dfs[i], cmp$F[i]), pfmt(cmp$p[i]),
    if (i == 1) "—" else sprintf("F(%d,%d)=%.2f; p %s", added$numerator_df[i-1], added$denominator_df[i-1], added$F[i-1],
      if (added$p[i-1] < .001) "<0.001" else paste0("=", pfmt(added$p[i-1]))))
  save(display, "model_comparison_display.csv")
  device("01_model_comparison.png", 2400, 1350, function() {
    par(mar = c(0, 0, 0, 0)); plot.new(); plot.window(xlim = c(0, 1), ylim = c(0, 1), xaxs = "i", yaxs = "i")
    text(.055, .94, "모형을 단계적으로 보정한 결과", adj = 0, cex = 1.9, font = 2)
    text(.055, .885, "같은 3,968명 · 복합표본 설계 반영 · svy_vglm 통일 · 최종 주 분석: 모형 3", adj = 0, cex = 1.05, col = blue)
    x <- c(.04, .25, .47, .73, .97); top <- .81; h <- .085
    rect(x[4], top - 8*h, x[5], top, col = "#EBF5F6", border = NA)
    for (i in 1:8) {
      y <- top - (i - 1)*h
      if (i == 1) rect(x[1], y-h, x[5], y, col = navy, border = NA)
      segments(x[1], y-h, x[5], y-h, col = "#DCE5EB")
      row <- if (i == 1) names(display) else as.character(display[i-1, ])
      for (j in 1:4) text((x[j]+x[j+1])/2, y-h/2, row[j], cex = if (j == 1) .95 else .88,
        col = if (i == 1) "white" else navy, font = if (i == 1 || j == 1) 2 else 1)
    }
    text(.055, .085, "추가 블록: 모형 2는 가족력·생활습관 8계수, 모형 3은 소득·교육 6계수 공동 Wald 검정.", adj = 0, cex = .85)
    text(.055, .043, "모형 3은 모형 2의 변수를 모두 포함. p값은 예측력 개선이나 인과효과의 증거가 아님. AIC·일반 LRT는 이 표에 적용하지 않음.", adj = 0, cex = .78)
  })
  device("02_obesity_OR_models123.png", 2400, 1350, function() {
    par(mar = c(4.4, 6.7, 6.3, 13), oma = c(2.2, 0, 0, 0), las = 1)
    plot(1, 1, type = "n", xlim = c(.30, 2.05), ylim = c(.45, 4.05), log = "x", axes = FALSE,
      xlab = "더 높은 당뇨병 단계의 누적 OR (로그 눈금)", ylab = "")
    abline(v = c(.4, .6, 1, 1.5, 2), col = "#E5ECF0"); abline(v = 1, lty = 2, col = grey)
    axis(1, at = c(.3, .4, .6, 1, 1.5, 2), labels = c("0.3", "0.4", "0.6", "1", "1.5", "2"))
    axis(2, at = 3:1, labels = labels[c(1,2,4)], tick = FALSE, cex.axis = 1.1)
    colors <- c(grey, green, blue)
    for (i in 1:3) {
      d <- ob[ob$model == c("model1_po", "model2_ppo", "model3_ppo")[i], ]
      d <- d[match(labels[c(1,2,4)], d$group), ]; y <- 3:1 + c(.20, 0, -.20)[i]
      segments(d$lower, y, d$upper, y, col = colors[i], lwd = 2.4)
      points(d$OR, y, col = colors[i], pch = c(1, 17, 19)[i], cex = 1.2)
      text(2.15, y, paste0("M", i, "  ", ci(d)), adj = 0, xpd = NA, col = colors[i], cex = .88)
    }
    title("비만 유형과 당뇨병 단계: 모형 1–3 비교", line = 3.7, adj = 0, cex.main = 1.55)
    mtext("기준: 복부비만만 있는 집단 (OR=1)  |  점: 추정 OR · 선: 95% 신뢰구간", side = 3, line = 2, adj = 0, cex = .95)
    legend("topright", c("모형 1 · 나이/성별", "모형 2 · +가족력/생활습관", "모형 3 · +소득/교육 (최종)"), col = colors,
      pch = c(1,17,19), bty = "n", cex = .88)
    mtext("모형 1은 일반 비례오즈, 모형 2·3은 가족력 부분 비례오즈. 비만 유형 OR은 두 경계 공통.", side = 1, outer = TRUE, line = .3, adj = .055, cex = .8)
    mtext("모형 3의 둘 다 비만: OR 1.336 (0.994–1.796), p=0.0549. 모형 간 유의/비유의 변화로 효과 차이를 판단하지 않음.", side = 1, outer = TRUE, line = 1.35, adj = .055, cex = .8)
  })
  device("03_model3_probabilities.png", 2400, 1350, function() {
    par(mfrow = c(1, 3), mar = c(6.3, 4.3, 2.8, 1), oma = c(3.5, 0, 5, 0), las = 1)
    stages <- c("정상", "당뇨병 전단계", "당뇨병"); colors <- c(blue, green, "#B66533")
    for (j in 1:3) {
      d <- prob[prob$stage == stages[j], ]; d <- d[match(groups, d$obesity_type), ]
      plot(1:4, 100*d$probability, ylim = c(0, 66), xlim = c(.6, 4.4), axes = FALSE,
        xlab = "", ylab = if(j == 1) "가중 표준화 확률 (%)" else "", type = "n")
      text(.7, 64, stages[j], adj = 0, cex = 1.25, font = 2, col = colors[j])
      abline(h = seq(0,60,10), col = "#E5ECF0"); axis(2, at = seq(0,60,10))
      axis(1, at = 1:4, labels = c("둘 다\n없음", "BMI\n비만만", "복부\n비만만", "둘 다\n비만"),
        las = 1, tick = FALSE, cex.axis = 1.05, padj = .7)
      arrows(1:4, 100*d$lower, 1:4, 100*d$upper, angle = 90, code = 3, length = .045, col = colors[j], lwd = 2)
      points(1:4, 100*d$probability, pch = 19, col = colors[j], cex = 1.4)
      text(1:4, 100*d$upper + 3.5, sprintf("%.1f%%", 100*d$probability), col = colors[j], font = 2, cex = 1)
    }
    mtext("비만 유형별 당뇨병 단계 확률", outer = TRUE, side = 3, line = 2.7, adj = .055, cex = 1.65, font = 2)
    mtext("최종 모형 3 · 가족력 부분 비례오즈 · 공통표본 3,968명 · 다른 공변량 분포를 같게 보정", outer = TRUE, side = 3, line = 1, adj = .055, cex = .92)
    mtext("오차막대: 95% 계수 delta 신뢰구간. 관찰된 공변량·가중치 분포를 고정했으며, 그 분포의 표본 변동까지 포함한 구간은 아님.", outer = TRUE, side = 1, line = 1, adj = .055, cex = .8)
    mtext("단면자료의 보정된 단계별 확률이며 미래 발병 확률·인과효과를 뜻하지 않음.", outer = TRUE, side = 1, line = 2.3, adj = .055, cex = .8)
  })
  md <- function(d) c(paste0("| ", paste(names(d), collapse=" | "), " |"), paste0("|",paste(rep("---",ncol(d)),collapse="|"),"|"),
    apply(d,1,function(r)paste0("| ",paste(r,collapse=" | ")," |")))
  writeLines(c("# 최종 모형 비교표와 그림", "", "2026-11-16 팀 결정: 모형 3 가족력 부분 비례오즈를 최종 주 분석으로 채택. PR #30 독립 Mac·Windows 검증 및 병합 완료. 이 산출물은 새로운 통합 표·그림으로, 교차 리뷰 전이다.", "",
    "## 모형 비교", "", md(display), "", "![모형 비교표](01_model_comparison.png)", "",
    "## 비만 유형 OR", "", "![모형 1–3 OR](02_obesity_OR_models123.png)", "",
    "모든 OR은 svy_vglm의 설계 기반 공분산과 팀 유한 자유도 규칙을 사용했다. 기준은 복부비만 단독군. 그래프에는 비만 유형만 표시하며 모든 보정변수 추정치는 all_odds_ratios.csv에 있다. 숫자는 원 추정치에서 직접 반올림했다. 참고선 1을 포함하는 구간은 차이의 불확실성을 나타내며, 두 모형의 p값이 0.05를 넘나든다고 효과가 달라졌다고 결론내리지 않는다.", "",
    "## 최종 모형 3의 단계별 확률", "", "![모형 3 보정 확률](03_model3_probabilities.png)", "",
    "각 비만 유형을 같은 3,968명에게 부여해 다른 공변량의 관찰값을 유지하고 조사 가중치로 평균했다. 개인별 예측값은 저장하지 않았다. CI는 고정된 관찰 분포에서의 계수 delta 구간이다. 모형 간 확률 차이의 검정·미래 예측력 검정은 수행하지 않았다.", "",
    "## 해석 범위", "", "추가 블록 공동 Wald는 연구 질문에 따른 보정변수 추가 검정이다. 일반 순서형의 AIC·LRT를 부분 비례오즈에 재사용하지 않는다. 일반 순서형·다항 결과는 기존 보조 분석으로 보존한다. 전체 비례오즈 진단 위반 신호를 지우지 않으며 나머지 제약 p=0.2284도 가정 충족의 증명이 아니다. 예비 결과 후 가설 작성의 탐색적 성격, 단면조사, 완전사례 선택 편향·80세 이상 결측/탑코딩, 가족력 모름 141명, 엔진 SE 차이 최대 약 3.8%를 한계로 유지한다. 소득·교육 등 변수는 그대로 유지하며 p<0.1 후보 선별은 교수님 확인 전 보류한다.", "",
    "## 재생성", "", "```r", "source(\"R/report_week3_final.R\", encoding=\"UTF-8\")", "report_week3_final()", "```", "",
    "Mac 기본 한글 글꼴은 Apple SD Gothic Neo다. Windows는 report_week3_final(font_family=\"Malgun Gothic\")처럼 설치 글꼴을 지정할 수 있다. 숫자 CSV는 환경과 무관하게 동일성을 대조하지만 이미지 글꼴은 환경에 따라 다를 수 있다.", "",
    "기존 모형 3 분석 CSV 10개 및 같은 엔진 모형 1 OR 재현을 확인한 후 통합한다. source_checksums.csv에 입력 CSV 해시, package_versions.csv에 실행 환경을 기록했다. code_and_results.txt에 R 코드와 실제 집계 출력이 있다."), file.path(out_dir,"README.md"), useBytes=TRUE)
  writeLines(c(readLines("R/report_week3_final.R",warn=FALSE), "", "# 실제 집계 출력", capture.output(print(cmp)),
    capture.output(print(added)), capture.output(print(ob)), capture.output(print(prob))), file.path(out_dir,"code_and_results.txt"), useBytes=TRUE)
  message("최종 표·그림 생성 및 기존 수치 대조 PASS: ",out_dir)
  invisible(list(comparison=cmp, added=added, odds_ratios=ors, probabilities=prob))
}
