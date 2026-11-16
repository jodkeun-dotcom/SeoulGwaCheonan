# 집계 CSV만 읽어 보고서·그림·교수님 방식의 코드/실제 출력 기록을 재생성한다.
report_week3_model3_ppo <- function(out_dir = "reports/week3_model3_ppo/local") {
  read <- function(name) read.csv(file.path(out_dir, paste0(name, ".csv")), check.names = FALSE)
  ors <- read("odds_ratios"); tests <- read("model_comparison"); diag <- read("proportional_odds_diagnostic")
  stable <- read("fit_stability"); prob <- read("standardized_probabilities"); cmp <- read("obesity_model2_vs_model3")
  sample <- read("sample_check"); versions <- read("package_versions"); changes <- read("probability_change")
  pformat <- function(p) formatC(p, digits = 4, format = "g")
  ci <- function(or, lo, hi) sprintf("%.3f (%.3f–%.3f)", or, lo, hi)
  table_md <- function(d) {
    d[] <- lapply(d, as.character)
    c(paste0("| ", paste(names(d), collapse = " | "), " |"),
      paste0("|", paste(rep("---", ncol(d)), collapse = "|"), "|"),
      apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
  }
  labels <- c("둘 다 없음", "BMI 비만만", "둘 다 비만")
  ot <- data.frame(집단 = labels, 모형2 = ci(cmp$model2_OR, cmp$model2_lower, cmp$model2_upper),
    모형3 = ci(cmp$model3_OR, cmp$model3_lower, cmp$model3_upper), 모형3_p = pformat(cmp$model3_p), check.names = FALSE)
  tt <- data.frame(검정 = c("소득·교육 추가", "교육 보정 후 소득 전체", "소득 보정 후 교육 전체", "비만 유형 전체"),
    F = sprintf("%.4f", tests$F), 자유도 = paste0(tests$numerator_df, ", ", tests$denominator_df), p = pformat(tests$p))
  dg <- diag[1:3, ]
  dt <- data.frame(진단 = c("가족력 경계별 차이", "가족력 제외 나머지 제약", "전체 경계별 차이(기존 진단)"),
    F = sprintf("%.4f", dg$F), 자유도 = paste0(dg$numerator_df, ", ", dg$denominator_df), p = pformat(dg$p))
  groups <- c("BMI 비만 아님·복부비만 아님", "BMI 비만·복부비만 아님", "BMI 비만 아님·복부비만", "BMI 비만·복부비만")
  p3 <- prob[prob$model == "model3_ppo", ]
  pr <- data.frame(집단 = c("둘 다 없음", "BMI 비만만", "복부비만만", "둘 다 비만"), check.names = FALSE)
  for (s in unique(p3$stage)) pr[[s]] <- sprintf("%.1f%%", 100 * p3$probability[match(paste(groups, s), paste(p3$obesity_type, p3$stage))])
  fh <- ors[ors$model == "model3_ppo" & grepl("^dm_fh", ors$coefficient), ]
  fht <- data.frame(가족력 = c("있음", "있음", "모름", "모름"),
    경계 = rep(c("전단계 이상 vs 정상", "당뇨병 vs 정상·전단계"), 2),
    `OR (95% CI)` = ci(fh$OR, fh$lower, fh$upper), p = pformat(fh$p), check.names = FALSE)
  lines <- c("# 조은: 모형 3 부분 비례오즈 적합·검증·모형 2 비교", "",
    "> 분석·독립 Mac/Windows 검증·PR #30 병합 완료(2026-11-16). 팀은 모형 3 가족력 부분 비례오즈를 최종 주 분석으로 채택했다. 기존 PR #26의 일반 순서형·다항 결과를 덮어쓰지 않는다.", "",
    "## 분석 범위", "",
    "2026-11-11 확정한 [진단·비교 기준](../../docs/week3_ppo_diagnostic_protocol.md)에 따라 실행했다. 전체 6,997명으로 wt_itvex·kstrata·psu 설계를 만든 후 만 35세 이상 공통 완전사례 3,968명을 선택했다. 가족력 모름은 별도 수준으로 유지했다. 모형 2·3은 동일한 ID·공변량 자료·가중치를 공유한다.", "",
    "- 모형 2: 비만 유형 + 나이 + 성별 + 가족력 + 신체활동 + 흡연 + 음주.",
    "- 모형 3: 모형 2 + 가구소득 사분위 + 교육.",
    "- 가족력 있음·모름의 두 대비만 두 누적 경계에서 각각 추정한다. 다른 X는 두 경계 공통 기울기다.",
    "- svyVGAM::svy_vglm + VGAM::cumulative(parallel=FALSE ~ dm_fh, reverse=TRUE). 경계는 전단계 이상 vs 정상, 당뇨병 vs 정상·전단계다.",
    "- 기준은 복부비만 단독군·남자·가족력 없음·신체활동 실천·비흡연·월간음주 아님·소득 상·대졸 이상. BMI·허리둘레 또는 Y 구성 혈당 변수를 중복 투입하지 않았다.",
    "- 설계 기반 vcov를 사용하고, 프로젝트의 유한 자유도 규칙(설계 자유도−기울기 수)으로 모형 2는 148, 모형 3은 142를 사용한다. 절단점 2개는 기울기 수에서 제외한다.", "",
    "## 1. 가족력 완화와 나머지 제약 진단", "", table_md(dt), "",
    "진단은 두 응답을 쌓아 같은 원래 PSU·층·가중치를 공유한 svyglm의 경계×X 공동 Wald 검정이다. 같은 사람의 두 응답 간 상관은 설계 분산에 반영한다. 일반 Brant 검정이나 적합된 부분 비례오즈 자체에 대한 적합도 검정으로 부르지 않는다. 진단 rank=36, 분모=126이다.", "",
    "가족력 차이를 허용한 상태에서 나머지 15개 제약의 공동 진단 p=0.2284로 추가 위반 신호는 관찰하지 못했다. **비유의는 가정 충족의 증명이 아니다.** 기존 전체 진단 p=0.00002419는 그대로 남긴다. 특히 가족력만이 유일한 원인이라고 단정하지 않는다. 변수별 행은 탐색 자료로 전부 CSV에 보존했다.", "",
    "## 2. 적합 안정성", "",
    paste0("모형 3은 ", stable$iterations[2], "회 반복, 경고 없음. 계수·SE는 유한하고 공분산 최소 고유값은 ",
      signif(stable$min_cov_eigenvalue[2], 4), "다. 관측·표준화 시나리오 모두 확률 0~1·합 1·누적 단조성을 확인했다(확률 합 허용오차 1e-10)."),
    paste0("초기 계수를 절반으로 바꿔 재적합한 최대 계수 차이는 ", signif(stable$shifted_max_coefficient_difference[2], 4),
      "이고 같은 해에 수렴했다. 실제 제약 행렬에서 가족력 두 대비만 경계별 2열임을 확인했다. 새 소득·교육 계수를 0으로 두고 공통 계수에 모형 2 값을 넣으면 모형 2 확률이 1e-10 이내에서 재현된다."), "",
    "## 3. 모형 2→3 비교와 주 가설", "", table_md(tt), "",
    "모형 3의 설계 기반 공분산으로 소득·교육 6계수=0을 공동 Wald 검정했다. 결과는 추가 블록의 관련성 근거이며, 소득·교육 각각이 모두 유의하거나 예측 성능이 개선됐다는 뜻은 아니다. 교육을 보정한 소득 전체는 p=0.5620, 소득을 보정한 교육 전체는 p=0.000366이다. 소득을 자동 삭제하지 않고 확정한 보정변수를 유지한다. 일반 순서형용 LRT·수동 dAIC를 부분 비례오즈에 재사용하지 않았다.", "",
    "## 4. 비만 유형 OR 비교", "",
    "기준: 복부비만 단독군. OR은 더 높은 단계의 누적오즈비이며 두 경계 공통이다. 아래 표는 원 계산값에서 세 자리로 직접 표시했다.", "", table_md(ot), "",
    "둘 다 없음·BMI 비만만의 OR은 기준군보다 낮게 추정됐다. 둘 다 비만은 모형 3 OR 1.336, CI 0.994–1.796, p=0.0549로 불확실성이 있다. 모형 2의 p=0.0488과 유의/비유의가 갈린다는 사실만으로 관련성이 사라졌거나 두 모형 효과가 유의하게 다르다고 말하지 않는다. 변수 추가 후 OR 변화가 작다는 점만으로 모형 가정이 타당하다고 판단하지 않는다. 허리둘레와 BMI의 예측력 우위를 직접 비교한 결과도 아니다.", "",
    "## 5. 가족력 결과", "", table_md(fht), "",
    "가족력 있음의 관련성은 두 경계에서 다르게 추정됐다. 적합된 PPO의 두 가족력 대비 차이에 대한 보조 2df Wald는 family_boundary_wald.csv에 별도 저장했다. 이는 위 §1의 경계별 진단과 다른 모형·분모 자유도를 사용하는 검정이다. 가족력 모름은 PR #28과 같은 141명이며 경계별 OR은 탐색 결과로만 둔다.", "",
    "## 6. 가중 표준화 확률", "", table_md(pr), "",
    "같은 3,968명 모두에게 비만 유형을 차례로 부여하고 다른 공변량은 실제 값으로 유지한 뒤 조사 가중치로 평균했다. 집단별 관측 분포의 단순 평균이 아니다. 95% CI는 **관찰된 공변량·가중치 분포를 고정한 계수 delta 구간**이며 표준화 분포 자체의 표본 변동까지 포함한 전체 설계 분산은 아니다. 원시 개인별 예측값은 저장하지 않았다.",
    paste0("모형 2→3의 단계별 표준화 확률 변화는 최대 절댓값 ", sprintf("%.3f", max(abs(changes$change_percentage_points))),
      "%p다. 이는 점추정 차이이며, 두 모형 간 공분산을 구하지 않았으므로 차이의 CI·유의성 검정으로 해석하지 않는다."), "",
    "![부분 비례오즈 모형 3 표준화 확률](standardized_probabilities.png)",
    "그림: Neither=둘 다 없음, BMI only=BMI 비만만, Waist only=복부비만만, Both=둘 다 비만. 오차막대는 위 범위의 95% CI.", "",
    "![모형 2·3 비만 유형 OR](obesity_odds_ratios.png)", "",
    "## 7. 검증·한계·최종 채택", "",
    "tests/test_week3_model3_ppo.R 자체 재실행 PASS: 분석 CSV 10개 재현 + 현재 환경 버전 기록 검사, PR #28 모형 2의 OR·CI, 기존 모형 3 전체 진단, Cholesky 방식의 독립 Wald, 중앙차분과 분석적 delta SE 대조, 중첩 확률 검증, 역순 자료/전역 contrast 옵션 불변성, 기존 커밋 결과 보존·옵션 복구. 코드 바로 아래 집계 실제 출력은 code_and_results.txt에 있다. 민서의 Windows(R 4.5.0) 및 세은의 독립 Mac(R 4.6.1) 전체 테스트 PASS와 추가 분석 수정 요청 없음을 확인했다.", "",
    "모형 3의 안정성·가족력 완화 필요성·나머지 제약 진단을 검토하고 독립 재리뷰 후 팀이 모형 3을 최종 주 분석으로 공동 채택했다. 통합 표·그림은 reports/week3_final/README.md를 따른다. 일반 순서형(이 보고서의 같은 엔진 보조 결과 및 PR #26)·다항(PR #26)은 보조 비교로 보존했다.",
    "단면 관련성, 완전사례 선택 편향, 80세 이상 탑코딩·연령 선형성, 잔여 교란 한계는 남는다. 가족력 모름의 작은 표본, 다수의 탐색 진단·보조 검정, 이미 예비 결과를 본 뒤 작성한 가설·방법이라는 시점도 명시한다. 인과효과·미래 발병 확률·외부 예측 성능을 추정했다고 쓰지 않는다.", "",
    "## 실행", "", "```r", "source(\"setup_week3.R\", encoding = \"UTF-8\") # 패키지 설치가 필요한 경우",
    "source(\"R/run_week3_model3_ppo.R\", encoding = \"UTF-8\")", "result <- run_week3_model3_ppo() # 기본 reports/week3_model3_ppo/local/",
    "source(\"R/report_week3_model3_ppo.R\", encoding = \"UTF-8\")", "report_week3_model3_ppo() # 같은 local/의 집계 CSV로 보고서·그림 생성",
    "source(\"tests/test_week3_model3_ppo.R\", encoding = \"UTF-8\")", "```", "",
    "검토용 스냅샷을 의도적으로 갱신할 때만 두 함수의 out_dir을 reports/week3_model3_ppo로 지정한다. 원시자료·개인별 자료·모형 객체는 Git에 올리지 않는다.", "",
    "근거: [VGAM cumulative 공식 문서](https://search.r-project.org/CRAN/refmans/VGAM/html/cumulative.html), [svyVGAM 설계 기반 분산](https://search.r-project.org/CRAN/refmans/svyVGAM/html/svy_vglm.html). 유한 자유도는 팀이 확정한 프로젝트 규칙이며 패키지 자동 기본값이라는 뜻은 아니다.")
  writeLines(lines, file.path(out_dir, "README.md"), useBytes = TRUE)
  # 파일 읽기로 집계 실제 출력을 기록한다. 모형/개인별 자료를 dump하지 않는다.
  transcript <- c("# 실행 코드: R/run_week3_model3_ppo.R", readLines("R/run_week3_model3_ppo.R", warn = FALSE),
    "", "> result <- run_week3_model3_ppo()", "# 아래는 검토 스냅샷 CSV에 저장된 실제 집계 출력이다.")
  for (name in c("sample_check", "model_comparison", "proportional_odds_diagnostic", "fit_stability",
      "obesity_model2_vs_model3", "family_boundary_wald", "standardized_probabilities", "package_versions"))
    transcript <- c(transcript, "", paste0("> result$outputs$", name), capture.output(print(read(name), row.names = FALSE)))
  writeLines(transcript, file.path(out_dir, "code_and_results.txt"), useBytes = TRUE)
  device <- function(file, draw) {
    png(file.path(out_dir, file), width = 1800, height = 800, res = 180,
      type = if (capabilities("aqua")) "quartz" else getOption("bitmapType"))
    tryCatch(draw(), finally = dev.off())
  }
  device("standardized_probabilities.png", function() {
    par(mfrow = c(1, 3), mar = c(6, 4, 3, 1), oma = c(2, 0, 3, 0), las = 1)
    for (j in 1:3) {
      d <- p3[p3$stage == unique(p3$stage)[j], ]; d <- d[match(groups, d$obesity_type), ]
      plot(1:4, d$probability, ylim = c(0, .65), xlim = c(.6, 4.4), xaxt = "n", pch = 19,
        col = "#1759a5", xlab = "", ylab = "Standardized probability", main = c("Normal", "Prediabetes", "Diabetes")[j])
      arrows(1:4, d$lower, 1:4, d$upper, angle = 90, code = 3, length = .04, col = "#1759a5")
      axis(1, at = 1:4, labels = c("Neither", "BMI only", "Waist only", "Both"), las = 2)
      text(1:4, d$upper + .035, sprintf("%.1f%%", 100 * d$probability), cex = .85)
    }
    mtext("Model 3: family-history partial proportional odds", outer = TRUE, side = 3, line = 1)
    mtext("95% coefficient-delta CI; observed covariate distribution fixed. Cross-sectional association.",
      outer = TRUE, side = 1, line = .5, cex = .75)
  })
  device("obesity_odds_ratios.png", function() {
    par(mar = c(5, 8, 4, 2), las = 1)
    plot(1, 1, type = "n", log = "x", xlim = c(.3, 2.15), ylim = c(.5, 3.7), yaxt = "n",
      xlab = "Common cumulative OR (95% CI); reference = waist only", ylab = "",
      main = "Obesity type: Model 2 vs Model 3 (both partial proportional odds)")
    abline(v = 1, lty = 2, col = "grey50")
    axis(2, at = 3:1, labels = c("Neither", "BMI only", "Both"))
    for (k in 2:3) {
      est <- cmp[[paste0("model", k, "_OR")]]; lo <- cmp[[paste0("model", k, "_lower")]]
      hi <- cmp[[paste0("model", k, "_upper")]]; yy <- 3:1 + if (k == 2) .08 else -.08
      col <- if (k == 2) "#888888" else "#1759a5"
      segments(lo, yy, hi, yy, col = col, lwd = 2); points(est, yy, col = col, pch = if(k == 2) 1 else 19)
    }
    legend("topright", legend = c("Model 2", "Model 3: + income, education"), col = c("#888888", "#1759a5"), pch = c(1, 19), bty = "n")
  })
  invisible(out_dir)
}
