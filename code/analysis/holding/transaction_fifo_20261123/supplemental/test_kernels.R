#!/usr/bin/env Rscript
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
source(file.path(dirname(normalizePath(sub('^--file=','',z[1]))),'common.R'))
for(f in list.files(SU_HOME,pattern='[.]R$',full.names=TRUE))parse(f)
set.seed(61);wallets<-sprintf('0x%040x',1:60)
roles<-rep(c('Unidentified','Bridge','Centralized exchange','DeFi protocol','Market maker','Other (labeled)'),each=10)
map<-setNames(roles,wallets);C0<-expand.grid(wallet=wallets,symbol=c('USDC','USDT'),week=0:11,stringsAsFactors=FALSE)
r<-match(C0$wallet,wallets);mu<-c(2,4,1.7,2.7,.5,1.1)[match(roles[r],unique(roles))]+.04*C0$week+.2*(C0$symbol=='USDT')
BN<-do.call(rbind,lapply(seq_len(nrow(C0)),function(i){z<-(-3:3)*.8
  data.frame(C0[rep(i,7),],status=1L,ybin=round((mu[i]+z)/.02),dollars=100*dnorm(z/.8),n=50)}))
E<-aggregate(list(W=BN$dollars,S1=BN$dollars*BN$ybin*.02,S2=BN$dollars*(BN$ybin*.02)^2,n=BN$n),
  BN[c('wallet','symbol','week')],sum)
C<-C0;C$cbin<-8000L;C$V<-.01;C$n<-1
bc<-data.frame(C0,status=0L,ybin=400L,dollars=.01,n=1);BN<-rbind(BN,bc)
tot<-rowsum(E$W,match(E$wallet,wallets),reorder=TRUE)[,1]+rowsum(C$V,match(C$wallet,wallets),reorder=TRUE)[,1]
WY<-data.frame(wallet=wallets,yr=2020,eligible=tot*1.5,atomic=tot*.5,same_tx=tot*.45,
 block_unknown=0,matched=tot*1.5-.24,still_held=.24,anomalous=0,nonpos=0,n_eligible=2000,n_atomic=100,n_nonpos=0)
for(j in seq_along(H_SEC))WY[[paste0('num_',H_SEC[j])]]<-WY$eligible*(.3+.69*j/length(H_SEC))
sp4<-list(df=4,knots=c(3,6,9),boundary=c(0,11));sp3<-list(df=3,knots=c(4,8),boundary=c(0,11))
S<-build_ss(E,C,WY,map,.001,role_levels=c('Unidentified',sort(setdiff(unique(roles),'Unidentified'))),
 token_levels=c('USDC','USDT'),sp4=sp4,sp3=sp3)
B<-prepare_bins(BN,S);m<-rep(1,60);f<-fit_exact_retry(S,m)
su_gate('fixture exact point accepted',su_accept(f));bins<-weight_bins(B,m)
fl<-fit_family_bins(S,bins,f,'lognormal');su_gate('exact vs binned fixture',su_accept(fl)&&max(abs(fl$coef-f$coef))<1e-6)
point<-list(ok=TRUE,fits=list(baseline=f))
for(dist in CU_FAMILIES){point$fits[[dist]]<-fit_family_ladder(S,bins,f,point,dist)
  su_gate(paste('fixture family',dist),su_accept(point$fits[[dist]]))}
for(seed in c(20261104,20260908)){
  mm<-su_m(S,113,seed);set.seed(seed+113)
  ix<-unlist(lapply(split(seq_along(S$wallets),S$WA$role),function(j)j[sample.int(length(j),length(j),replace=TRUE)]))
  su_gate('original sampler independent expansion',identical(as.integer(mm),as.integer(tabulate(ix,60))))
  su_gate('whole-wallet category sample sizes',all(rowsum(mm,S$WA$role)[,1]==table(S$WA$role)))
}
mm<-su_m(S,113,20261104);d<-paired_draw_cu(S,B,mm,point)
su_gate('all paired family fits accepted',isTRUE(d$ok)&&all(vapply(d$fits,su_accept,TRUE)))
out<-draw_rows_cu(d,113,20261104+113)
su_gate('paired differences reconcile',all(abs(out$difference-(out$value-rep(out$value[1:5],3)))<1e-12))
target<-which(S$WA$role=='DeFi protocol')[1:3];mm<-su_m(S,113,20260908);before<-after<-mm
before[target]<-1L;after[target]<-0L
su_gate('deletion sampling only fixes chosen targets',all(before[-target]==mm[-target])&&all(after[-target]==mm[-target])&&all(before[target]==1)&&all(after[target]==0))
fb<-fit_exact_retry(S,before,f);fa<-fit_exact_retry(S,after,f)
su_gate('both fixture deletion arms accepted',su_accept(fb)&&su_accept(fa))
bad<-f;bad$max_grad<-1;su_gate('unacceptable numerical fit rejected',!su_accept(bad))
# Verify the actual piece writer's schema and same-block residual convention.
source(file.path(SU_HOME,'vendor/t03_engine_lib.R'));source(file.path(SU_HOME,'vendor/t03_io_lib.R'))
suppressMessages({library(DBI);library(duckdb);library(data.table)})
b<-list(t=c(10,20,30),r=c(100,80,30),s=c(0,80,100),mtx=c(0,10,0),rrem=c(100,70,30),srem=c(0,70,100))
rule<-data.frame(order='FIFO',priority='older_tx',stock='first',debt_first=FALSE)
e<-stack_engine(b,0,rule,0);D<-as.data.table(c(list(wallet=rep(wallets[1],length(e$amount)),symbol=rep('USDC',length(e$amount))),e))
con<-dbConnect(duckdb::duckdb());tmp<-tempfile(fileext='.parquet');write_pieces(con,D,tmp,100)
rr<-dbGetQuery(con,sprintf("SELECT sum(amount) total,sum(amount) FILTER(WHERE same_tx) tx,sum(amount) FILTER(WHERE same_block) block,
 sum(amount) FILTER(WHERE class='still_held') held FROM read_parquet('%s')",tmp))
su_gate('transaction-first accounting conserves receipts',abs(rr$total-210)<1e-12&&rr$tx==10&&rr$block==10&&rr$held==30)
dbDisconnect(con,shutdown=TRUE)
# Exercise the real CLI pilot/worker gates with a synthetic, explicitly separate state.
td<-tempfile('transaction-fifo-supplemental-');dir.create(td)
pr<-file.path(td,'primary.rds');M<-vapply(1:500,function(r)su_m(S,r,20260908),integer(60))
dimnames(M)<-list(S$wallets,as.character(1:500));PP<-list(S=S,point=f,multiplicities=M)
saveRDS(PP,pr,compress=FALSE);pd<-file.path(td,'prepared');dir.create(pd)
targets<-list(defi_top3=S$wallets[which(S$WA$role=='DeFi protocol')[1:3]],bridge_top2=S$wallets[which(S$WA$role=='Bridge')[1:2]])
QQ<-list(primary_file=pr,primary_md5=su_hash(pr),B=B,point=point,code_md5=su_code(),targets=targets,
 deletion_points=lapply(targets,function(w)fit_exact_retry(S,as.integer(!S$wallets%in%w),f)))
saveRDS(QQ,file.path(pd,'supplemental.rds'),compress=FALSE)
write.csv(data.frame(file='supplemental.rds',md5=su_hash(file.path(pd,'supplemental.rds'))),file.path(pd,'prepare_manifest.csv'),row.names=FALSE)
rs<-file.path(R.home('bin'),'Rscript.exe');if(!file.exists(rs))rs<-file.path(R.home('bin'),'Rscript')
cli<-function(script,args,log){system2(rs,c(shQuote(file.path(SU_HOME,script)),shQuote(args)),stdout=log,stderr=log)}
runroot<-file.path(td,'runs');log<-file.path(td,'cli.log')
su_gate('production rejected before pilot',cli('worker.R',c(pd,'family','1','1',runroot),log)!=0)
su_gate('actual paired pilot CLI',cli('worker.R',c(pd,'pilot','1','3',runroot),log)==0)
su_gate('descending draw IDs rejected',cli('worker.R',c(pd,'family','3','2',runroot),log)!=0)
su_gate('actual family worker CLI',cli('worker.R',c(pd,'family','113','113',runroot),log)==0)
su_gate('actual deletion worker CLI',cli('worker.R',c(pd,'deletion','113','113',runroot),log)==0)
su_gate('incomplete prescribed merge rejected',cli('merge.R',c(pd,'family',runroot,file.path(td,'incomplete')),log)!=0)
x<-readRDS(file.path(runroot,'family','rep_0113.rds'));su_gate('CLI stores exact family seed draw',identical(as.integer(x$multiplicities),as.integer(su_m(S,113,20261104))))
cat('Synthetic CLI artifacts: ',td,'\n',sep='')
cat('ALL SUPPLEMENTAL KERNEL TESTS PASSED\n')
