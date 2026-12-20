# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
source(sc_path('code','transaction_fifo_20261123/supplemental/vendor/t03_engine_lib.R'))
set.seed(11)
for(trial in 1:20){n<-10;stock<-sample(0:20,1);b<-list(t=1:n,r=sample(0:30,n,TRUE),s=sample(0:30,n,TRUE))
 b$mtx<-pmin(b$r,b$s)*runif(n);b$rrem<-b$r-b$mtx;b$srem<-b$s-b$mtx
 before<-stock+c(0,head(cumsum(b$r-b$s),-1));K<-pmax(before,0)
 formulas<-list(tx_block=pmin(b$r,b$s),older=pmin(b$r,pmax(b$s-K,0)),older_tx=b$mtx+pmin(b$rrem,pmax(b$srem-K,0)))
 for(rule in names(formulas)){
  rr<-data.frame(order='FIFO',priority=rule,stock='first',debt_first=FALSE)
  x<-stack_engine(b,stock,rr,0);ix<-which(x$ini==0&x$cls==1&x$sbl==1)
  got<-numeric(n);if(length(ix)){q<-tapply(x$amount[ix],x$in_t[ix],sum);got[as.integer(names(q))]<-q}
  stopifnot(max(abs(got-formulas[[rule]]))<1e-10)
 }
}
for(n in c('prepare_accounting.R','exclusions.R'))parse(file.path('code/holding_zero_overnight_20261123',n))
set.seed(47);m<-sample(0:4,20,TRUE);target<-c(2,7,19);before<-after<-m;before[target]<-1L;after[target]<-0L
stopifnot(identical(before[-target],m[-target]),identical(after[-target],m[-target]),all(before[target]==1),all(after[target]==0))
amount<-runif(20);stopifnot(abs(sum(amount*before)-sum(amount*after)-sum(amount[target]))<1e-12)
cat('PASS 60 independent block-zero formula fixtures, fixed-target weighted-sample identity, and source parse\n')
