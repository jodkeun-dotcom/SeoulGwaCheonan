# #32 2단계 최종 후보 재현 검사: 임시 폴더에 다시 만들어 커밋된 집계표와 비교한다(원자료 필요).
local({
  source("R/finalize_candidates.R", encoding = "UTF-8")
  old <- options()[c("survey.lonely.psu", "survey.adjust.domain.lonely")]
  dest <- tempfile("candidate_final_"); on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  r <- finalize_candidates(out_dir = dest)
  stopifnot(identical(options()[names(old)], old), r$n == 3914L, r$slopes == 37L,
    nrow(r$spec) == 19L, nrow(r$decisions) == 76L)
  committed <- "reports/candidate_final"
  files <- list.files(committed, pattern = "[.]csv$")
  stopifnot(setequal(files, list.files(dest, pattern = "[.]csv$")))
  for (f in files) {
    a <- utils::read.csv(file.path(dest, f), fileEncoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE)
    b <- utils::read.csv(file.path(committed, f), fileEncoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE)
    stopifnot(identical(names(a), names(b)), nrow(a) == nrow(b))
    for (k in names(a)) {
      if (is.numeric(a[[k]]) && is.numeric(b[[k]])) stopifnot(isTRUE(all.equal(a[[k]], b[[k]], tolerance = 1e-10)))
      else stopifnot(identical(as.character(a[[k]]), as.character(b[[k]])))
    }
  }
  # 새로 만든 파일은 운영체제와 관계없이 LF 줄바꿈이어야 한다.
  for (f in c(files, "README.md")) {
    bytes <- readBin(file.path(dest, f), "raw", file.size(file.path(dest, f)))
    stopifnot(!any(bytes == as.raw(13)))
  }
  # 공개 표에 가리지 않은 1–4명 칸이 없어야 한다.
  for (f in files) {
    x <- utils::read.csv(file.path(committed, f), fileEncoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE)
    for (k in intersect(names(x), c("n", "missing_in_4488", "min_cell"))) {
      v <- suppressWarnings(as.integer(gsub(",", "", x[[k]]))); stopifnot(!any(v %in% 1:4))
    }
  }
  message("최종 후보 재현 PASS: CSV ", length(files), "개 일치, LF 줄바꿈, 1–4명 칸 없음, 3,914명·기울기 37개")
})
