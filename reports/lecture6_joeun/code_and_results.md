# 조은 6장 해석 보완: 실행 코드와 실제 집계 출력

기존 집계만 읽는다. 새 회귀·개인별 자료 저장 없음.

## 실행 코드

```r
# 새 적합 없이 기존 공개 집계로 OR 방향·경계별 OR·확률 설명용 출력을 만든다.
report_lecture6_joeun <- function(out_dir = "reports/lecture6_joeun") {
  rd <- function(p) utils::read.csv(p, fileEncoding = "UTF-8", check.names = FALSE)
  ob <- subset(rd("reports/week3_final/obesity_odds_ratios.csv"), model == "model3_ppo")
  fh <- subset(rd("reports/week3_final/all_odds_ratios.csv"),
    model == "model3_ppo" & startsWith(coefficient, "dm_fh"))
  prob <- rd("reports/week3_final/model3_probabilities.csv")
  mc <- rd("reports/three_model_validation/model_comparison.csv")
  sp <- rd("reports/three_model_validation/standardized_probabilities.csv")
  stopifnot(nrow(ob) == 3, nrow(fh) == 4, nrow(prob) == 12,
    all(ob$denominator_df == 142), all(prob$model == "model3_ppo"),
    all(mc$n == 3914), all(mc$numerical_checks_pass), nrow(sp) == 36,
    all(is.finite(prob$probability)), all(prob$lower <= prob$probability),
    all(prob$probability <= prob$upper), all(prob$lower >= 0 & prob$upper <= 1),
    all(abs(tapply(prob$probability, prob$obesity_type, sum) - 1) < 1e-10))
  fh$boundary <- ifelse(endsWith(fh$coefficient, ":1"),
    "전단계 이상 vs 정상", "당뇨병 vs 정상·전단계")
  prob$percent <- 100 * prob$probability
  max_spread <- max(vapply(split(sp$probability, interaction(sp$obesity_type, sp$stage)),
    function(x) diff(range(x)), numeric(1))) * 100
  printed <- capture.output({
    cat("주 분석: 기존 모형 3·3,968명 / 기준: 복부비만만 있음\n")
    cat("방향: P(Y>j)의 누적 오즈, 비만 유형 OR은 두 경계 공통\n")
    print(ob[, c("group", "OR", "lower", "upper", "p")], row.names = FALSE, digits = 7)
    cat("\n가족력 기준 없음; 있음·모름의 경계별 OR\n")
    print(fh[, c("coefficient", "boundary", "OR", "lower", "upper")], row.names = FALSE, digits = 7)
    cat("\n주 분석 보정 표준화 확률(%): 3,968명 / 계수 델타 CI, 관측 분포 고정\n")
    print(prob[, c("group", "stage", "percent", "lower", "upper")], row.names = FALSE, digits = 7)
    cat("주의: percent만 %, lower·upper는 0~1 확률 단위\n")
    cat("\n보조 분석: 같은 새 3,914명 / 주 분석 3,968명과 구분\n")
    print(mc[, c("model", "n", "predictors", "denominator_df", "diagnostic_numerator_df",
      "diagnostic_denominator_df", "diagnostic_p", "adoption")], row.names = FALSE, digits = 7)
    cat(sprintf("같은 칸의 보조 세 모형 확률 최대 범위: %.7f%%p\n", max_spread))
    cat("p>0.05는 가정 충족 증명이 아님. 후진제거 결과 CI는 선택 과정 미보정. 베이지안 제외.\n")
  })
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  lines <- c("# 조은 6장 해석 보완: 실행 코드와 실제 집계 출력", "",
    "기존 집계만 읽는다. 새 회귀·개인별 자료 저장 없음.", "", "## 실행 코드", "", "```r",
    readLines("R/report_lecture6_joeun.R", encoding = "UTF-8", warn = FALSE), "```", "",
    "## 실제 출력", "", "```text", printed, "```", "",
    "주 분석 표본과 보조 비교 표본은 입력 산출물의 출처에 따른다. 숫자를 유의하게 만들기 위해 모형을 고르지 않는다.")
  con <- file(file.path(out_dir, "code_and_results.md"), "wb"); on.exit(close(con))
  writeLines(enc2utf8(lines), con, useBytes = TRUE)
  cat(printed, sep = "\n")
  invisible(list(obesity = ob, family = fh, probability = prob, comparison = mc,
    max_probability_spread_pp = max_spread))
}
```

## 실제 출력

```text
주 분석: 기존 모형 3·3,968명 / 기준: 복부비만만 있음
방향: P(Y>j)의 누적 오즈, 비만 유형 OR은 두 경계 공통
      group        OR     lower     upper            p
 둘 다 없음 0.4563186 0.3534365 0.5891487 1.103354e-08
 BMI 비만만 0.6660702 0.4667009 0.9506079 2.545039e-02
 둘 다 비만 1.3359529 0.9938525 1.7958098 5.490346e-02

가족력 기준 없음; 있음·모름의 경계별 OR
 coefficient              boundary       OR    lower    upper
 dm_fh있음:1   전단계 이상 vs 정상 1.969618 1.658774 2.338713
 dm_fh있음:2 당뇨병 vs 정상·전단계 3.493843 2.861986 4.265199
 dm_fh모름:1   전단계 이상 vs 정상 1.086506 0.750248 1.573474
 dm_fh모름:2 당뇨병 vs 정상·전단계 1.702352 1.055960 2.744423

주 분석 보정 표준화 확률(%): 3,968명 / 계수 델타 CI, 관측 분포 고정
      group         stage  percent     lower     upper
 복부비만만          정상 37.51526 0.3245428 0.4286462
 복부비만만 당뇨병 전단계 40.51779 0.3826027 0.4281613
 복부비만만        당뇨병 21.96695 0.1834635 0.2607390
 둘 다 없음          정상 54.16785 0.5164266 0.5667180
 둘 다 없음 당뇨병 전단계 33.54796 0.3155760 0.3559855
 둘 다 없음        당뇨병 12.28420 0.1113873 0.1352953
 BMI 비만만          정상 46.03379 0.4052674 0.5163940
 BMI 비만만 당뇨병 전단계 37.52084 0.3477755 0.4034666
 BMI 비만만        당뇨병 16.44538 0.1335202 0.2008923
 둘 다 비만          정상 31.81287 0.2953502 0.3418117
 둘 다 비만 당뇨병 전단계 41.62895 0.3975888 0.4352343
 둘 다 비만        당뇨병 26.55818 0.2451645 0.2870530
주의: percent만 %, lower·upper는 0~1 확률 단위

보조 분석: 같은 새 3,914명 / 주 분석 3,968명과 구분
           model    n predictors denominator_df diagnostic_numerator_df
         start19 3914         19            124                      33
        reduced7 3914          7            146                      11
 original_model3 3914          9            142                      15
 diagnostic_denominator_df diagnostic_p                     adoption
                        90    0.2289571              보조: 후보 확장
                       134    0.4414418        보조: 후진제거 민감도
                       126    0.2384208 보조: 같은 새 표본 비교 기준
같은 칸의 보조 세 모형 확률 최대 범위: 0.3776897%p
p>0.05는 가정 충족 증명이 아님. 후진제거 결과 CI는 선택 과정 미보정. 베이지안 제외.
```

주 분석 표본과 보조 비교 표본은 입력 산출물의 출처에 따른다. 숫자를 유의하게 만들기 위해 모형을 고르지 않는다.
