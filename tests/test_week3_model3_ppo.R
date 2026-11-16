# 실제 원시자료를 사용한 재현·독립 계산 검증. 개인별 모형/설계는 저장하지 않는다.
local({
  source("R/run_week3_model3_ppo.R", encoding = "UTF-8")
  snapshots <- list.files("reports", pattern = "[.]csv$", recursive = TRUE, full.names = TRUE)
  snapshots <- snapshots[!grepl("/local/", snapshots, fixed = TRUE)]
  before_files <- tools::md5sum(snapshots)
  before_options <- options()[c("survey.lonely.psu", "survey.adjust.domain.lonely", "contrasts")]
  dest <- tempfile("model3_ppo_test_"); on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  z <- run_week3_model3_ppo(out_dir = dest)
  stopifnot(identical(options()[names(before_options)], before_options),
    identical(tools::md5sum(snapshots), before_files), length(z$warnings) == 0L)
  # 환경 버전은 실행별 기록이다. 다른 R/패키지 버전에서도 분석 결과 10개를 비교한다.
  result_names <- setdiff(names(z$outputs), "package_versions")
  stopifnot(length(result_names) == 10L)
  for (name in result_names) {
    expected <- read.csv(file.path("reports/week3_model3_ppo", paste0(name, ".csv")), check.names = FALSE)
    actual <- read.csv(file.path(dest, paste0(name, ".csv")), check.names = FALSE)
    stopifnot(isTRUE(all.equal(actual, expected, tolerance = 1e-6, check.attributes = FALSE)))
  }
  # 버전 기록은 제외하지 않고 현재 실행 환경을 정확히 기록했는지 따로 검증한다.
  versions <- read.csv(file.path(dest, "package_versions.csv"), stringsAsFactors = FALSE)
  required_packages <- c("R", "survey", "VGAM", "svyVGAM")
  current_versions <- c(as.character(getRversion()), vapply(required_packages[-1],
    function(pkg) as.character(utils::packageVersion(pkg)), character(1)))
  stopifnot(identical(names(versions), c("package", "version")),
    !anyDuplicated(versions$package), setequal(versions$package, required_packages),
    identical(versions$version[match(required_packages, versions$package)], unname(current_versions)))
  # PR #28 공개 결과와 독립 대조: 모형 2의 모든 기울기 OR·CI·검정이 재현돼야 한다.
  expected2 <- read.csv("reports/week3_model2/model2_ppo_or.csv", check.names = FALSE)
  actual2 <- z$outputs$odds_ratios[z$outputs$odds_ratios$model == "model2_ppo", ]
  term <- sub(":[12]$", "", actual2$coefficient)
  boundary <- ifelse(grepl(":1$", actual2$coefficient), "전단계 이상 vs 정상",
    ifelse(grepl(":2$", actual2$coefficient), "당뇨병 vs 정상·전단계", "두 경계 공통"))
  reference_term <- paste0(expected2$variable, expected2$category)
  reference_term[expected2$variable == "age"] <- "age"
  ii <- match(paste(term, boundary), paste(reference_term, expected2$boundary))
  stopifnot(!anyNA(ii), max(abs(round(actual2$OR, 3) - expected2$or[ii])) < 1e-12,
    max(abs(round(actual2$lower, 3) - expected2$ci95_lower[ii])) < 1e-12,
    max(abs(round(actual2$upper, 3) - expected2$ci95_upper[ii])) < 1e-12)
  # 기존 전체 모형 3 경계 진단과 일치(새 방법으로 이전 위반 신호를 지우지 않음).
  previous_diag <- read.csv("reports/week3_model3/proportional_odds_diagnostic.csv")
  joint <- z$outputs$proportional_odds_diagnostic
  stopifnot(abs(joint$p[joint$test == "all"] - previous_diag$p[previous_diag$term == "ALL"]) < 1e-10,
    joint$numerator_df[2] == 15L, joint$denominator_df[2] == 126)
  # 같은 엔진의 일반 비례오즈 보조 모형이 기존 svyolr 모형 3의 점추정을 재현하는지 확인.
  old_or <- read.csv("reports/week3_model3/primary_ordinal_odds_ratios.csv")
  old_or <- old_or[old_or$model == "ordinal3", ]
  po <- z$outputs$odds_ratios[z$outputs$odds_ratios$model == "model3_po_supplementary", ]
  stopifnot(max(abs(po$estimate - old_or$estimate[match(po$coefficient, old_or$coefficient)])) < 1e-4)
  # 공동 Wald의 독립 Cholesky 검산(기울기 계수 순서가 아니라 이름으로 선택).
  m <- z$models$model3_ppo; b <- coef(m); V <- vcov(m)
  ii <- grep("^(ho_incm|edu)", names(b)); R <- chol(V[ii, ii])
  u <- forwardsolve(t(R), b[ii])
  wald_independent <- sum(u^2) / 6
  stopifnot(abs(wald_independent - z$outputs$model_comparison$F[1]) < 1e-10)
  # 표준화 확률 delta SE: 분석적 미분과 중앙차분을 독립 대조.
  dat <- z$design$variables; w <- as.numeric(weights(z$design)); w <- w / sum(w)
  group <- levels(dat$obesity_type)[1]
  dat$obesity_type <- factor(rep(group, nrow(dat)), levels = levels(dat$obesity_type))
  D <- ppo_prediction_design(m, dat)
  avg <- function(beta) colSums(ppo_probabilities(beta, D) * w)
  finite_gradient <- function(step) vapply(seq_along(b), function(j) {
    h <- step * max(1, abs(b[j])); plus <- minus <- b
    plus[j] <- plus[j] + h; minus[j] <- minus[j] - h
    (avg(plus) - avg(minus)) / (2 * h)
  }, numeric(3))
  G1 <- finite_gradient(1e-6); G2 <- finite_gradient(5e-7)
  numeric_SE <- sqrt(diag(G1 %*% V %*% t(G1)))
  prob <- z$outputs$standardized_probabilities
  p3 <- prob[prob$model == "model3_ppo" & prob$obesity_type == group, ]
  stopifnot(max(abs(G1 - G2)) < 1e-7, max(abs(numeric_SE - p3$SE)) < 1e-8,
    max(abs(aggregate(probability ~ model + obesity_type, prob, sum)$probability - 1)) < 1e-10,
    all(prob$lower < prob$probability), all(prob$upper > prob$probability),
    z$nested_probability_error < 1e-10)
  # 같은 적합을 역순 자료와 다른 전역 contrast 옵션에서 재현한다.
  original_contrasts <- getOption("contrasts")
  on.exit(options(contrasts = original_contrasts), add = TRUE)
  options(contrasts = c("contr.sum", "contr.poly"))
  reversed <- z$design[rev(seq_len(nrow(z$design$variables))), ]
  again <- svyVGAM::svy_vglm(formula(m$fit), design = reversed,
    family = VGAM::cumulative(parallel = FALSE ~ dm_fh, reverse = TRUE),
    control = VGAM::vglm.control(maxit = 100, epsilon = 1e-9))
  stopifnot(max(abs(coef(again)[names(b)] - b)) < 1e-6,
    max(abs(vcov(again)[names(b), names(b)] - V)) < 1e-6)
  # 보고서는 집계 결과만 읽으며 검토 스냅샷을 덮어쓰지 않는다.
  source("R/report_week3_model3_ppo.R", encoding = "UTF-8")
  report_week3_model3_ppo(dest)
  stopifnot(all(file.size(file.path(dest, c("standardized_probabilities.png", "obesity_odds_ratios.png"))) > 1000),
    file.exists(file.path(dest, "code_and_results.txt")), identical(tools::md5sum(snapshots), before_files))
  message("모형 3 PPO 검증 PASS: 분석 CSV 10개 재현·현재 환경 버전 기록 확인, PR28 모형2, 기존 전체진단, 독립 Wald, delta SE, 중첩·순서/contrast 불변, 기존 결과 보존")
})
