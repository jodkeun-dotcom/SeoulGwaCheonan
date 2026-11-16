# UTF-8 텍스트 스냅숏 검사. CRLF만 LF로 바꾸고 나머지 바이트는 그대로 보존한다.
# Git 실행파일·추가 패키지 없이 Mac/Windows에서 같은 내용 해시를 얻는다.
candidate_text_md5_lf <- function(paths) {
  stopifnot(is.character(paths),!anyNA(paths),all(file.exists(paths)))
  vapply(paths,function(path) {
    bytes<-readBin(path,"raw",n=file.info(path)$size)
    text<-rawToChar(bytes)
    normalized<-charToRaw(gsub("\r\n","\n",text,fixed=TRUE,useBytes=TRUE))
    tmp<-tempfile("snapshot_lf_")
    on.exit(unlink(tmp),add=TRUE)
    writeBin(normalized,tmp)
    unname(tools::md5sum(tmp))
  },character(1),USE.NAMES=FALSE)
}

candidate_verify_snapshots <- function(manifest) {
  stopifnot(all(c("snapshot","md5_lf") %in% names(manifest)))
  actual<-candidate_text_md5_lf(manifest$snapshot)
  bad<-is.na(manifest$md5_lf) | actual!=manifest$md5_lf
  if(any(bad)) stop("참조 스냅숏 내용 불일치: ",paste(manifest$snapshot[bad],collapse=", "),call.=FALSE)
  invisible(actual)
}
