# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
# New baseline orchestration; the numerical likelihood remains the pinned library.
TF_HOME <- local({
  z <- grep('^--file=', commandArgs(FALSE), value=TRUE)
  if (length(z)) dirname(normalizePath(sub('^--file=', '', z[1]), mustWork=TRUE)) else
    normalizePath(Sys.getenv('TF_HOME', '.'), mustWork=TRUE)
})
tf_hash <- function(x) unname(tools::md5sum(x))
tf_gate <- function(name, yes) {
  if (!isTRUE(yes)) stop('GATE FAILED: ', name)
  cat('GATE ok: ', name, '\n', sep='')
}
tf_known <- c('vendor/aft_lib.R'='38538a878629f0f190805b950da0d2c0',
  'reference/aft_all_coefficients.csv'='864495c599affeca6cfd7e728af1d769',
  'reference/aft_fit_diagnostics.csv'='905d9f20cd527456e172249f241e4e89',
  'reference/comparison_by_role.csv'='fa38a49e7fe1cb91d06547bcebd33707',
  'reference/comparison_pooled.csv'='bc4d8c239cb04c92fe4ad5fc655a8270')
tf_gate('certified numerical library and archived points',
  identical(tf_hash(vapply(names(tf_known),function(n)if(startsWith(n,'reference/'))sc_path('archive',paste0('transaction_fifo_20261123/baseline/',n)) else file.path(TF_HOME,n),'')), unname(tf_known)))
source(file.path(TF_HOME,'vendor/aft_lib.R'))
tf_code <- function() {
  f <- sort(list.files(TF_HOME, pattern='[.](R|json|csv)$', recursive=TRUE))
  f <- f[!grepl('^(tests?|output)/',f)]
  setNames(tf_hash(file.path(TF_HOME,f)),f)
}
tf_read_csv <- function(f) read.csv(f, colClasses='character', comment.char='#', check.names=FALSE)
tf_numeric_csv <- function(f) {
  keys<-intersect(c('wallet','role','group','term','rule'),
    names(read.csv(f,nrows=0,comment.char='#',check.names=FALSE)))
  read.csv(f, comment.char='#',check.names=FALSE,colClasses=setNames(rep('character',length(keys)),keys))
}
tf_save <- function(x,f) {
  if (file.exists(f)) stop('Refusing to overwrite ',f)
  dir.create(dirname(f),recursive=TRUE,showWarnings=FALSE)
  tmp <- paste0(f,'.tmp-',Sys.getpid()); saveRDS(x,tmp,compress=FALSE)
  if (!file.rename(tmp,f)) stop('Atomic rename failed: ',f)
}
tf_compare <- function(a,b,tol=1e-9) {
  identical(dim(a),dim(b)) && identical(is.na(a),is.na(b)) &&
    all(abs(a-b)<=tol,na.rm=TRUE)
}
tf_start <- function(f) { x<-c(f$coef, log(f$sigma)); x[is.na(x)]<-0; x }
tf_fit <- function(S,T,start=NULL) {
  attempt<-function(init)tryCatch(fit_rep(S,T,S$X4,start=init),
    error=function(e)list(ok=FALSE,why=conditionMessage(e)))
  attempts<-list(); f<-attempt(start); attempts[[1]]<-f
  if (!isTRUE(f$ok)) { f<-attempt(NULL); attempts[[2]]<-f }
  list(fit=f, attempts=lapply(attempts,function(a) a[c('ok','why','max_grad','iterations','dropped','sigma')]))
}
tf_predict <- function(S,f,m,ref) {
  D<-descriptives(S,m); T<-rep_tables(S,m); b<-f$coef; b[is.na(b)]<-0
  list(pi=D$pi,same_tx=D$same_tx,anomalous_share=D$anomalous_share,
    d_aft=D$d_aft,d_adopted=D$d_adopted,
    implied=implied_shares(S,f$coef,f$sigma,T$U,D$pi),
    ref_median=exp(drop(ref_rows(S,ref$ref_week)%*%b)),
    ref_median_alt=exp(drop(cell_design(data.frame(role=REF_ROLE,token='USDT',week=ref$ref_week),
      S$roles,S$tokens,S$sp4)%*%b)),
    cal=exp(drop(ref_rows(S,ref$cal_weeks)%*%b)))
}
tf_draws <- function(S,ref) {
  ids<-unname(vapply(ref$results,function(x)as.integer(x$r),1L))
  tf_gate('all historical draw IDs are exactly 1:500 with no replacements',
    identical(ids,1:500) && ref$B==500 && ref$n_ok==500 &&
      length(ref$failed)==0 && length(ref$replacements)==0 && ref$seed==20260908)
  # R 4.5.1 defaults match the original run. Fix them explicitly.
  RNGkind('Mersenne-Twister','Inversion','Rejection')
  d<-vapply(ids,function(r)draw_multiplicity(S,r,ref$seed),integer(length(S$wallets)))
  dimnames(d)<-list(S$wallets,as.character(ids)); d
}
tf_load <- function(out,check_inputs=TRUE) {
  f<-file.path(out,'prepared.rds'); man<-tf_read_csv(file.path(out,'prepare_manifest.csv'))
  tf_gate('prepared state hash',nrow(man)==1 && man$file=='prepared.rds' && tf_hash(f)==man$md5)
  x<-readRDS(f)
  tf_gate('source matches accepted point preparation',identical(tf_code(),x$code_md5))
  if (check_inputs) tf_gate('all input hashes still match point preparation',
    identical(tf_hash(x$inputs$path),x$inputs$md5))
  x
}
tf_new_rep <- function(P,r) {
  tf_gate('prescribed bootstrap ID',length(r)==1 && is.finite(r) && r %in% 1:500)
  m<-P$multiplicities[,as.character(r)]; T<-rep_tables(P$S,m)
  t0<-proc.time()[['elapsed']]; f<-tf_fit(P$S,T,tf_start(P$point)); a<-f$fit
  base<-list(ok=isTRUE(a$ok),r=as.integer(r),seed=as.integer(P$ref$seed+r),
    multiplicities=m,code_md5=P$code_md5,input_md5=setNames(P$inputs$md5,P$inputs$name),
    attempts=f$attempts,seconds=proc.time()[['elapsed']]-t0)
  if (!base$ok) return(c(base,list(why=a$why)))
  if(!all(is.finite(a$coef[paste0('role:',P$S$roles[-1])]))){
    base$ok<-FALSE;return(c(base,list(why='category contrast not estimable')))
  }
  c(base,list(coef=a$coef,sigma=a$sigma,loglik=a$loglik,dropped=a$dropped,
    screen=a$screen,max_grad=a$max_grad),tf_predict(P$S,a,m,P$ref))
}
