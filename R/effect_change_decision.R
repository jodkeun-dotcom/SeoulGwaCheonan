# 이미 적합·검증된 같은 표본 모형의 비만 유형 3개 log OR을 입력한다.
# p > 0.05 제거 후보에만 호출한다. 설계·p값·적합 진단 검사는 호출자가 수행한다.
effect_change_decision <- function(beta_start, beta_current, beta_trial) {
  valid <- function(x) is.numeric(x) && length(x) == 3L &&
    all(is.finite(x)) && !is.null(names(x)) &&
    !anyNA(names(x)) && all(nzchar(names(x))) && !anyDuplicated(names(x))
  if (!all(vapply(list(beta_start, beta_current, beta_trial), valid, logical(1))))
    stop("이름이 있는 유한한 비만 유형 log OR 3개씩이 필요합니다.", call. = FALSE)
  if (!setequal(names(beta_start), names(beta_current)) ||
      !setequal(names(beta_start), names(beta_trial)))
    stop("대비명이 일치하지 않습니다.", call. = FALSE)
  beta_current <- beta_current[names(beta_start)]
  beta_trial <- beta_trial[names(beta_start)]
  ds <- beta_trial - beta_current
  dc <- beta_current - beta_start
  dt <- beta_trial - beta_start
  if (any(!is.finite(c(ds, dc, dt))))
    stop("계수 차이가 유한하지 않습니다.", call. = FALSE)
  hit <- function(d) d >= log1p(.10) - 1e-12 | d <= log1p(-.10) + 1e-12
  pct <- function(d) 100 * abs(expm1(d))
  if (any(hit(dc))) {
    action <- "stop_review"; reason <- "current_cumulative_10pct"
  } else if (any(hit(ds))) {
    action <- "protect"; reason <- "step_change_10pct"
  } else if (any(hit(dt))) {
    action <- "stop_review"; reason <- "trial_cumulative_10pct"
  } else {
    action <- "remove_eligible"; reason <- "below_thresholds"
  }
  list(action = action, reason = reason, protected = action == "protect",
    adopt_trial = action == "remove_eligible",
    changes = data.frame(contrast = names(beta_start),
      step_change_pct = unname(pct(ds)),
      current_cumulative_change_pct = unname(pct(dc)),
      trial_cumulative_change_pct = unname(pct(dt))))
}
