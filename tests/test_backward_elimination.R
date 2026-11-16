# 민서 #32 3단계 후진제거 재현·규칙 검사: 임시 폴더에 다시 실행해 커밋본과 대조하고,
# 기록이 #38·#40·#41 규칙을 지켰는지 표만으로 다시 확인한다(원자료 필요).
local({
  source("R/run_backward_elimination.R", encoding = "UTF-8")
  old <- options()[c("survey.lonely.psu", "survey.adjust.domain.lonely")]
  dest <- tempfile("backward_elimination_"); on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  r <- run_backward_elimination(out_dir = dest)
  stopifnot(identical(options()[names(old)], old))
  committed <- "reports/backward_elimination/elimination"
  stopifnot(setequal(list.files(committed), list.files(dest)))
  rd <- function(d, f) utils::read.csv(file.path(d, f), fileEncoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
  # 수치 열은 운영체제·BLAS 차이를 고려해 상대 1e-6, 나머지는 그대로 비교한다.
  for (f in list.files(committed, pattern = "[.]csv$")) {
    a <- rd(dest, f); b <- rd(committed, f)
    stopifnot(identical(names(a), names(b)), nrow(a) == nrow(b))
    for (k in names(a)) {
      if (is.numeric(a[[k]]) && is.numeric(b[[k]])) stopifnot(isTRUE(all.equal(a[[k]], b[[k]], tolerance = 1e-6)))
      else stopifnot(identical(as.character(a[[k]]), as.character(b[[k]])))
    }
  }
  t <- rd(committed, "step_variable_tests.csv"); at <- rd(committed, "step_attempts.csv")
  m <- rd(committed, "step_models.csv"); ft <- rd(committed, "final_variable_tests.csv")
  forced <- c("obesity_type", "age", "sex")
  # 표본·설계 고정, 분모 df = 161 − 기울기 수
  stopifnot(all(m$n == 3914), all(m$design_df == 161), all(m$df2 == 161 - m$slope_parameters), all(m$prob_check))
  # 필수 유지 3개는 제거 시도 대상이 아니고 결과 모형에 남는다
  stopifnot(!any(at$variable %in% forced), all(forced %in% ft$variable))
  # 각 단계 첫 시도 변수 = 그 단계 제거 가능 변수 중 최대 p(동률 허용오차 1e-10), p > 0.05
  for (s in unique(at$step)) {
    ts <- t[t$step == s & t$role == "제거 가능", ]; first <- at[at$step == s & at$attempt == 1, ]
    stopifnot(first$p > 0.05, abs(first$p - max(ts$p)) <= 1e-10)
  }
  # 제거 채택은 단계·누적 변화율이 모두 10% 미만일 때만(#41)
  ok <- at$action == "제거 채택"
  stopifnot(all(at$max_step_change_pct[ok] < 10), all(at$max_trial_cumulative_pct[ok] < 10),
    all(at$max_current_cumulative_pct[ok] < 10))
  # 정상 종료면 결과 모형에 p > 0.05인 제거 가능 변수가 없어야 한다
  if (r$stop_type == "normal_end") stopifnot(all(ft$p[ft$role == "유지(p ≤ 0.05)"] <= 0.05))
  # 한 번 제거한 변수는 다시 들어오지 않는다(순수 후진제거)
  rem <- at$variable[ok]
  for (i in seq_along(rem)) stopifnot(!any(t$variable[t$step > at$step[ok][i]] == rem[i]))
  for (f in list.files(dest)) {
    bytes <- readBin(file.path(dest, f), "raw", file.size(file.path(dest, f)))
    stopifnot(!any(bytes == as.raw(13)))
  }
  message("후진제거 재현 PASS: ", r$stop_type, ", 제거 ", length(r$removed), "개, 보호 ", length(r$protected),
    "개, 결과 모형 변수 ", length(r$final_vars), "개. 규칙 점검(최대 p·10%·필수 유지·재진입 없음) 통과, LF")
})
