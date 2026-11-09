# 저장소 루트에서 실행. 공식 원시자료는 로컬에서만 사용하고 저장하지 않는다.
local({
  source("R/read_knhanes_2024.R", encoding = "UTF-8")
  source("R/make_analysis_data.R", encoding = "UTF-8")
  source("R/set_model_references.R", encoding = "UTF-8")
  source("R/make_survey_design.R", encoding = "UTF-8")
  zip_path <- "data/raw/HN24_ALL(SAS).zip"
  if (!file.exists(zip_path)) zip_path <- "data/HN24_ALL(SAS).zip"
  raw <- read_knhanes_2024(zip_path)
  original <- make_analysis_data(raw)
  prepared <- set_model_references(original)
  refs <- c(obesity_type = "BMI 비만 아님·복부비만", sex = "남자",
    dm_fh = "없음", pa_aerobic = "실천", smk3 = "비흡연",
    dr_month = "월간음주 아님", ho_incm = "상", edu = "대졸 이상")
  stopifnot(identical(original$ID, prepared$ID), nrow(prepared) == 6997L,
    identical(original$analysis_complete, prepared$analysis_complete),
    sum(prepared$analysis_complete) == 3968L,
    identical(original$dm_stage, prepared$dm_stage),
    identical(original$age, prepared$age))
  for (v in names(refs)) {
    stopifnot(identical(as.character(original[[v]]), as.character(prepared[[v]])),
      identical(is.na(original[[v]]), is.na(prepared[[v]])),
      levels(prepared[[v]])[1] == refs[[v]],
      all(contrasts(prepared[[v]])[refs[[v]], ] == 0))
  }
  # 재적용해도 변하지 않아야 하며, 예상과 다른 범주를 조용히 받아들이지 않는다.
  stopifnot(identical(prepared, set_model_references(prepared)))
  invalid <- original
  invalid$ho_incm <- ordered(invalid$ho_incm)
  stopifnot(inherits(try(set_model_references(invalid), silent = TRUE), "try-error"))
  for (v in c(model_vars, "analysis_complete")) raw[[v]] <- prepared[[v]]
  old_options <- options(survey.lonely.psu = "fail", survey.adjust.domain.lonely = FALSE)
  on.exit(options(old_options), add = TRUE)
  design <- subset(make_knhanes_design(raw), analysis_complete)
  stopifnot(nrow(design$variables) == 3968L)
  for (v in names(refs)) {
    x <- design$variables[[v]]
    stopifnot(levels(x)[1] == refs[[v]], all(contrasts(x)[refs[[v]], ] == 0))
    mm <- model.matrix(~ x)
    stopifnot(all(mm[as.character(x) == refs[[v]], -1, drop = FALSE] == 0))
  }
  message("검증 통과: 기준 8개·대비행렬·설계 유지, 전체 6,997명/공통표본 3,968명·개인별 분류 불변")
})
