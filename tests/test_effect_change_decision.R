# 판정 경계·누적 변화·대비 대응을 점검한다. 실제 회귀를 실행하지 않는다.
local({
  source("R/effect_change_decision.R", encoding = "UTF-8")
  b <- function(x) setNames(log(rep(x, length.out = 3L)), c("a", "b", "c"))
  action <- function(s, c, t) effect_change_decision(b(s), b(c), b(t))
  ratios <- c(1.1, 1.04, 1.0999, .9, .9001, 1, 1.2, .85)
  expected <- c("protect", "remove_eligible", "remove_eligible", "protect",
                "remove_eligible", "remove_eligible", "protect", "protect")
  got <- vapply(ratios, function(x) action(1, 1, x)$action, "")
  stopifnot(identical(got, expected))
  # 1.65/1.50의 부동소수점 경계도 보호한다.
  stopifnot(action(1.5, 1.5, 1.65)$protected,
    action(1.5, 1.5, 1.35)$protected)
  # 누적 11%지만 이번 단계는 2.78%: 보호가 아니라 중단, 시험 모형 미채택.
  x <- action(1, 1.08, 1.11)
  stopifnot(x$action == "stop_review", !x$protected, !x$adopt_trial,
            x$reason == "trial_cumulative_10pct")
  # 현재 누적 초과 상태에서 무효과 후보를 보호하면 안 된다.
  x <- action(1, 1.11, 1.11)
  stopifnot(x$action == "stop_review", !x$protected,
            x$reason == "current_cumulative_10pct")
  # 시험 누적이 크더라도 단계 변화로 제거를 거절하면 보호만 한다.
  stopifnot(action(1, 1.08, 1.20)$action == "protect")
  # 정확한 누적 경계와 감소 방향의 누적 초과도 중단한다.
  stopifnot(action(1, 1.08, 1.10)$action == "stop_review",
            action(1, .92, .89)$action == "stop_review")
  # 3개 대비 중 하나만 해당해도 보호한다. 계수 순서는 이름으로 정렬한다.
  s <- b(1); c <- b(1); t <- b(c(1, 1.2, 1))
  x <- effect_change_decision(s, c, t)
  y <- effect_change_decision(s, c[3:1], t[3:1])
  stopifnot(x$protected, identical(x, y))
  reject <- function(expr) inherits(tryCatch({force(expr); NULL}, error = identity), "error")
  stopifnot(reject(effect_change_decision(unname(s), c, t)),
    reject(effect_change_decision(s, c, setNames(t, c("d", "b", "c")))),
    reject(effect_change_decision(s, c, c(a = NA_real_, b = 0, c = 0))),
    reject(effect_change_decision(s, c, c(a = Inf, b = 0, c = 0))))
  cat("PASS: 단계 10% 경계·3개 대비, 누적 중단과 보호 구분, 이름 대응, 누락·비유한값 거절\n")
})
