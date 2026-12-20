# Wrappers only: the original likelihoods, screening, samplers and recovery remain vendored.
SU_HOME <- local({z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
  if(length(z))dirname(normalizePath(sub('^--file=','',z[1]),mustWork=TRUE)) else
    normalizePath(Sys.getenv('SU_HOME','.'),mustWork=TRUE)})
su_hash<-function(p)unname(tools::md5sum(p))
su_gate<-function(msg,ok){if(!isTRUE(ok))stop('GATE FAILED: ',msg);cat('PASS ',msg,'\n',sep='')}
su_csv<-function(p)read.csv(p,comment.char='#',colClasses='character',check.names=FALSE)
su_out<-function(d){if(dir.exists(d)&&length(list.files(d,all.files=TRUE,no..=TRUE)))stop('Refusing nonempty output: ',d)
  dir.create(d,recursive=TRUE,showWarnings=FALSE);d}
su_save<-function(x,p){if(file.exists(p))stop('Refusing overwrite: ',p)
  dir.create(dirname(p),recursive=TRUE,showWarnings=FALSE);t<-paste0(p,'.tmp-',Sys.getpid());saveRDS(x,t,compress=FALSE)
  if(!file.rename(t,p))stop('Atomic rename failed')}
su_code<-function(){p<-sort(list.files(SU_HOME,pattern='[.](R|py|json)$',recursive=TRUE))
  p<-p[!grepl('^(tests|output|__pycache__)/',p)];setNames(su_hash(file.path(SU_HOME,p)),p)}
su_vendor<-function(){m<-jsonlite::fromJSON(file.path(SU_HOME,'vendor_manifest.json'))
  su_gate('unchanged numerical kernels',identical(su_hash(file.path(SU_HOME,m$file)),m$md5))}
su_vendor()
for(n in c('aft_lib.R','holding_lib.R','repair_lib.R','cu_holding_lib.R'))source(file.path(SU_HOME,'vendor',n))
su_primary<-function(d){f<-file.path(d,'prepared.rds');m<-su_csv(file.path(d,'prepare_manifest.csv'))
  su_gate('baseline prepared hash',nrow(m)==1&&m$file=='prepared.rds'&&su_hash(f)==m$md5)
  P<-readRDS(f)
  su_gate('transaction-first primary and full wallet population',grepl('OLDER_TX',P$protocol,fixed=TRUE)&&
    length(P$S$wallets)==642&&identical(rownames(P$multiplicities),P$S$wallets)&&
    identical(colnames(P$multiplicities),as.character(1:500))&&isTRUE(P$point$ok))
  su_gate('primary input hashes unchanged',identical(su_hash(P$inputs$path),P$inputs$md5))
  list(P=P,file=normalizePath(f),md5=su_hash(f))}
su_load<-function(d){m<-su_csv(file.path(d,'prepare_manifest.csv'));f<-file.path(d,'supplemental.rds')
  su_gate('supplemental prepared hash',nrow(m)==1&&m$file=='supplemental.rds'&&su_hash(f)==m$md5)
  Q<-readRDS(f);su_gate('same supplemental source',identical(su_code(),Q$code_md5))
  su_gate('primary state pinned',su_hash(Q$primary_file)==Q$primary_md5)
  Q$P<-readRDS(Q$primary_file);Q}
su_accept<-function(f){isTRUE(f$ok)&&is.finite(f$sigma)&&f$sigma>0&&
  length(f$max_grad)==1&&is.finite(f$max_grad)&&f$max_grad<1e-6&&
  all(is.finite(f$coef[paste0('role:',STABILITY_ROLES)]))}
su_m<-function(S,r,seed){RNGkind('Mersenne-Twister','Inversion','Rejection');draw_multiplicity(S,r,seed)}
su_pin<-function(x,Q,id,mode,m){c(x,list(id=as.integer(id),mode=mode,multiplicities=m,
  primary_md5=Q$primary_md5,prepared_md5=Q$prepared_md5,code_md5=Q$code_md5))}
