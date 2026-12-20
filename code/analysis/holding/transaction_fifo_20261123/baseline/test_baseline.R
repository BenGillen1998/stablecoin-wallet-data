#!/usr/bin/env Rscript
# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
source(file.path(dirname(normalizePath(sub('^--file=','',z[1]))),'common.R'))
for(f in list.files(TF_HOME,pattern='[.]R$',full.names=TRUE))parse(f)
tf_gate('all source parses',TRUE)
archived<-tf_numeric_csv(file.path(sc_path('archive','transaction_fifo_20261123/baseline/reference'),'aft_all_coefficients.csv'))
terms<-archived$term[archived$rule=='OLDER_TX' & archived$term!='sigma']
tf_gate('archived points separate 28 fixed coefficients from residual scale',length(terms)==28L&&
 !anyDuplicated(terms)&&'sigma'%in%archived$term[archived$rule=='OLDER_TX'])
set.seed(61)
wallets<-sprintf('0x%040x',1:24)
roles<-rep(c('Unidentified','Bridge','Centralized exchange','DeFi protocol','Market maker','Other (labeled)'),each=4)
map<-setNames(roles,wallets)
cells<-expand.grid(wallet=wallets,symbol=c('USDC','USDT'),week=0:11,stringsAsFactors=FALSE)
row<-match(cells$wallet,wallets);mus<-c(2,4,1.7,2.7,.5,1.1)[match(roles[row],unique(roles))]+.04*cells$week+.2*(cells$symbol=='USDT')
# Sufficient statistics from many positive-duration records with known moments.
E<-cells;E$W<-runif(nrow(E),50,100);E$S1<-E$W*mus;E$S2<-E$W*(mus^2+.8^2);E$n<-rep(50,nrow(E))
C<-cells;C$cbin<-rep(8000L,nrow(C));C$V<-runif(nrow(C),.02,.08);C$n<-rep(1,nrow(C))
tot<-rowsum(E$W+C$V,row,reorder=TRUE)[,1]
WY<-data.frame(wallet=wallets,yr=2020,eligible=tot*1.5,atomic=tot*.5,same_tx=tot*.45,
 block_unknown=0,matched=tot*1.5-.1,still_held=.1,anomalous=0,nonpos=0,n_eligible=2000,n_atomic=100,n_nonpos=0)
for(j in seq_along(H_SEC))WY[[paste0('num_',H_SEC[j])]]<-WY$eligible*(.3+.69*j/length(H_SEC))
sp4<-list(df=4,knots=c(3,6,9),boundary=c(0,11));sp3<-list(df=3,knots=c(4,8),boundary=c(0,11))
S<-build_ss(E,C,WY,map,.001,role_levels=c('Unidentified',sort(setdiff(unique(roles),'Unidentified'))),
 token_levels=c('USDC','USDT'),sp4=sp4,sp3=sp3)
T<-rep_tables(S,rep(1,length(wallets)));f<-tf_fit(S,T)$fit
tf_gate('planted sufficient-statistic point accepted',isTRUE(f$ok))
f2<-tf_fit(S,T,tf_start(f))$fit
tf_gate('independent fit restarts agree',tf_compare(f$coef,f2$coef,1e-6)&&abs(f$sigma-f2$sigma)<1e-6)
ref<-list(seed=20260908,B=500,n_ok=500,failed=integer(),replacements=integer(),
 results=setNames(lapply(1:500,function(r)list(r=r)),as.character(1:500)),ref_week=6,cal_weeks=0:11)
M<-tf_draws(S,ref)
tf_gate('all draws keep category wallet count',all(vapply(1:500,function(i){
  identical(as.numeric(rowsum(M[,i],S$WA$role)),as.numeric(table(S$WA$role)))},TRUE)))
for(r in c(1L,113L,333L,374L,500L)){
 set.seed(20260908+r);ix<-unlist(lapply(split(seq_along(S$wallets),S$WA$role),function(j)sample(j,length(j),replace=TRUE)),use.names=FALSE)
 tf_gate(paste('independent sample.int protocol',r),identical(unname(M[,r]),tabulate(ix,nbins=length(wallets))))
}
pred<-tf_predict(S,f,rep(1,length(wallets)),ref)
tf_gate('implied departure shares within probability range',all(pred$implied>=0&pred$implied<=1))
tf_gate('implied shares increase with time',all(apply(pred$implied,1,diff)>=-1e-12))
P<-list(S=S,point=f,ref=ref,multiplicities=M,code_md5=tf_code(),
 inputs=data.frame(name='fixture',path='fixture',md5='fixture'))
r<-tf_new_rep(P,113L)
tf_gate('bootstrap fixture retains prescribed multiplicities and IDs',r$ok&&identical(r$r,113L)&&
 identical(r$seed,20261021L)&&identical(r$multiplicities,M[,113]))
cb<-function(b,g)if(g=='Unidentified')0 else unname(b[paste0('role:',g)])
for(g in setdiff(S$roles,'Bridge')){
 xg<-ref_rows(S,6,g);xb<-ref_rows(S,6,'Bridge')
 tf_gate(paste('bridge coefficient contrast equals matched-predictor ratio',g),
   abs(exp(drop((xg-xb)%*%f$coef))-exp(cb(f$coef,g)-cb(f$coef,'Bridge')))<1e-12)
}
cat('ALL BASELINE LOCAL CHECKS PASSED\n')
