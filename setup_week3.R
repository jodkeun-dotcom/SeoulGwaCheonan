# 프로젝트 루트에서 한 번 실행. 공통 실행환경 준비(setup.R) 후 사용한다.
# 설치 파일은 각자의 컴퓨터에만 두고 GitHub에 올리지 않는다.
dir.create(".Rlib", showWarnings = FALSE)
.libPaths(c(normalizePath(".Rlib"), .libPaths()))
needed <- c("haven", "survey", "VGAM", "svyVGAM")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, lib = ".Rlib", repos = "https://cloud.r-project.org")
stopifnot(all(vapply(needed, requireNamespace, logical(1), quietly = TRUE)))
message("3주차 패키지 준비 완료")
