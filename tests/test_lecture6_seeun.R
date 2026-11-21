# 세은 6장 순서형 Y 정리(#32) 검사: 인용 수치를 커밋된 CSV와 대조하고, 5절 교차 확인 표현이 각 문서에 실제로 있는지 본다.
local({
  rd <- function(p) read.csv(p, fileEncoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
  doc <- paste(readLines("reports/lecture6_seeun/README.md", encoding = "UTF-8"), collapse = "\n")
  ci <- function(r) sprintf("%.2f (%.2f–%.2f)", r$OR, r$lower, r$upper)
  has <- function(x) grepl(x, doc, fixed = TRUE)

  # 주 분석 누적 OR(기존 모형 3, 3,968명)
  fo <- rd("reports/week3_final/obesity_odds_ratios.csv"); fo <- fo[fo$model == "model3_ppo", ]
  stopifnot(nrow(fo) == 3L, all(fo$denominator_df == 142), all(vapply(seq_len(3), function(i) has(ci(fo[i, ])), TRUE)))
  # 다항 모형 3(보조, #26): 비만 유형 6개 OR, df 127, 전체 F(6, 127)
  mo <- rd("reports/week3_model3/odds_ratios.csv"); mo <- mo[mo$model == "multinomial3" & grepl("^obesity_type", mo$coefficient), ]
  ht <- rd("reports/week3_model3/hypothesis_tests.csv"); mt <- ht[ht$test == "supplementary: multinomial obesity overall", ]
  stopifnot(nrow(mo) == 6L, all(mo$denominator_df == 127), sum(rd("reports/week3_model3/odds_ratios.csv")$model == "multinomial3") == 34L,
            all(vapply(seq_len(6), function(i) has(ci(mo[i, ])), TRUE)),
            mt$numerator_df == 6, mt$denominator_df == 127, has(sprintf("F(6, 127) = %.2f", mt$F)))
  # 방향 일관성: 대비마다 누적 OR과 두 다항 OR이 1의 같은 쪽
  for (g in fo$coefficient) {
    m <- mo$OR[sub(":[12]$", "", mo$coefficient) == g]
    stopifnot(length(m) == 2L, all(sign(log(m)) == sign(log(fo$OR[fo$coefficient == g]))))
  }
  # 기울기 수·분모 df: 비례오즈 17(144), 부분 비례오즈 19(142), 다항 34(127)
  stopifnot(161 - 17 == 144, 161 - 19 == 142, 161 - 34 == 127, has("| 17(비례오즈) / **19(가족력만 경계별, 주 분석)** | 34 |"))
  # "두 배"는 일반 비례오즈 17개 기준일 때만 맞다(주 분석은 19개): 그런 줄에는 반드시 17을 함께 적는다.
  twice <- grep("두 배", strsplit(doc, "\n")[[1]], value = TRUE, fixed = TRUE)
  stopifnot(all(grepl("17", twice, fixed = TRUE)))

  # 5절 교차 확인: 통일된 표현이 각 문서에 있는지(복부비만만 있음 = 복부비만 단독군)
  rdoc <- function(p) paste(readLines(p, encoding = "UTF-8"), collapse = "\n")
  j <- rdoc("reports/lecture6_joeun/README.md"); m <- rdoc("reports/lecture6_minseo/README.md")
  sf <- rdoc("reports/selection_flow/README.md"); wf <- rdoc("reports/week3_final/README.md")
  tv <- rdoc("reports/three_model_validation/README.md")
  in_all <- function(p, ...) all(vapply(list(...), function(x) grepl(p, x, fixed = TRUE), TRUE))
  stopifnot(in_all("전단계 이상 대 정상", doc, m), in_all("당뇨병 대 정상·전단계", doc, m),
    in_all("위쪽 누적", j, m), grepl("복부비만만 있음", j, fixed = TRUE), grepl("복부비만 단독군", wf, fixed = TRUE),
    in_all("3,968", doc, j, m, sf, wf), in_all("3,914", j, m, sf, wf, tv),
    in_all("Type III", doc, j, m), in_all("선택 과정을 보정", j, m, sf, tv),
    in_all("가정 충족의 증명", j, m, wf), in_all("#52", doc, j, m, sf, wf, tv))
  # 공개 문서 규칙: LF, 본문에 물결표 없음(코드 블록 제외)
  raw <- readBin("reports/lecture6_seeun/README.md", "raw", file.size("reports/lecture6_seeun/README.md"))
  body <- gsub("`[^`]*`", "", doc)
  stopifnot(!any(raw == as.raw(13)), !grepl("~", body, fixed = TRUE))
  message("6장 세은 정리 검사 PASS: 주 분석·다항 OR 인용, 방향 일관성, 기울기·df 산술, 교차 확인 표현, LF·물결표")
})
