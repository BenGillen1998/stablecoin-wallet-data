# Release-only path bootstrap; statistical expressions below are unchanged.
local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value=TRUE)[1])
  d <- dirname(normalizePath(f, winslash="/", mustWork=TRUE))
  while (!file.exists(file.path(d, "portable_paths.R"))) {
    parent <- dirname(d)
    if (identical(parent,d)) stop("Cannot locate weekly/portable_paths.R")
    d <- parent
  }
  sys.source(file.path(d,"portable_paths.R"), .GlobalEnv)
})
# Shared read-only input validation for the raw-imbalance checks.
M <- weekly_data("")
RAW_PANEL <- Sys.getenv("NOEPS_PANEL", file.path(M,"no_epsilon_rerun_20261123/inputs/hier_panel.rds"))
OLD_PANEL <- Sys.getenv("NOEPS_OLD_PANEL", weekly_reference("hierarchy_fourcell_PRIMARY_bal_rl_dd_gfix2/hier_panel.rds"))
LIB <- Sys.getenv("NOEPS_LIB", weekly_code("baseline/vendor"))
LIB_PINS <- c(rt_lib.R="a1fce200c1ba68e9237fb43dae7c5e86",hier_lib.R="57ba827158bd7e589a926c8e97de7dd1",hier_fit_lib.R="e69875af8cb87f8e3f62122dcf553ea8",hier_boot_lib.R="563a139a30b8c926b3fc29698aabf71b",event_windows.R="10e2eed86a7d1710899f621ed3eb3b3c",tp_lib.R="e99f930802a36838c1f81ac05f90f2f0",t05_lib.R="614bf662e51e86f086c22ad6eb0603ff")
file_md5 <- function(p) unname(tools::md5sum(p))
must <- function(x,msg) if(length(x)!=1L || !isTRUE(x)) stop(msg,call.=FALSE)
pin <- function(p,expected) must(file.exists(p)&&identical(file_md5(p),expected),paste("MD5 mismatch:",p))
load_libs <- function() for(nm in names(LIB_PINS)) { p<-file.path(LIB,nm); pin(p,LIB_PINS[[nm]]); sys.source(p,.GlobalEnv) }
load_raw <- function() {
  pin(RAW_PANEL,"45efb2c76525f20abf0effaa396102c9")
  pin(OLD_PANEL,"236ea13b4c61f2e79a12fbdc7f5b6a11")
  mp<-file.path(M,"reviewer_20261106/tc/three_part/point_LN.rds")
  pin(mp,"d743c0e140d538fa585a79716b5efb39")
  P<-readRDS(mp); H0<-readRDS(OLD_PANEL); H<-readRDS(RAW_PANEL)
  must(nrow(H)==122511L&&sum(H$H_S==1L)==49617L,"Unexpected raw panel size")
  must(length(unique(H$base))==1000L&&length(unique(H$wallet_episode))==1163L,"Roster/period change")
  invariant<-unique(c("base","wallet_episode","week","t_num","tenure","role","H_S","H_E","A_S","A_E","sc_in_usd","sc_out_usd","ETHPRICE_z","T6MFF_z","M_S_raw"))
  must(all(invariant%in%names(H0))&&all(invariant%in%names(H)),"Missing invariant field")
  for(k in invariant) must(identical(H[[k]],H0[[k]]),paste("Changed field",k))
  must(identical(as.numeric(H$M_S),as.numeric(H0$M_S_raw)),"Response is not exactly stored raw imbalance")
  H$source_row<-H0$source_row<-seq_len(nrow(H))
  fr<-tp_frames(H,P$keys,P$eps,P$centre,P$events,P$bases)
  must(identical(as.numeric(fr$all$value),as.numeric(H$M_S[H$H_S==1L])),"Frame response changed")
  must(nrow(fr$all)==49617L&&sum(fr$all$value==0)==4427L&&sum(fr$all$value==1)==4514L&&nrow(fr$di)==40676L&&sum(fr$all$value<.1)==34811L,"Raw endpoint counts differ")
  must(all(is.finite(fr$di$ly))&&all(is.finite(fr$di$odds)),"Nonfinite transformed raw interior")
  list(H=H,H0=H0,P=P,fr=fr,metadata_path=mp)
}
new_out <- function(p) { must(!dir.exists(p)||!length(list.files(p,all.files=TRUE,no..=TRUE)),"Output must be empty");dir.create(p,recursive=TRUE,showWarnings=FALSE) }
write_provenance <- function(out,extra=character()) {
  paths<-c(panel=RAW_PANEL,canonical=OLD_PANEL,setNames(file.path(LIB,names(LIB_PINS)),names(LIB_PINS)),extra)
  write.csv(data.frame(name=names(paths),path=unname(paths),md5=vapply(paths,file_md5,"")),file.path(out,"provenance.csv"),row.names=FALSE)
  writeLines(capture.output(sessionInfo()),file.path(out,"sessionInfo.txt"))
}
