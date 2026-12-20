# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
suppressMessages({library(DBI);library(duckdb)})
con<-dbConnect(duckdb());on.exit(dbDisconnect(con,shutdown=TRUE))
expr<-parse(sc_path('code','holding_zero_overnight_20261123/prepare_accounting_v3.R'))
whichsql<-which(vapply(expr,function(e)is.call(e)&&identical(e[[1]],as.name('<-'))&&identical(e[[2]],as.name('sql')),TRUE))
stopifnot(length(whichsql)==1);eval(expr[[whichsql]])
b<-data.frame(wallet='test',symbol='T',t=1577836800+c(0,12,24,36),r=c(5,4,20,10),s=c(12,8,0,12),mtx=c(1,2,0,3))
b$rrem<-b$r-b$mtx;b$srem<-b$s-b$mtx
dbWriteTable(con,'blocks',b);dbWriteTable(con,'stock',data.frame(wallet='test',symbol='T',stock=10))
x<-dbGetQuery(con,sql);K<-pmax(10+c(0,head(cumsum(b$r-b$s),-1)),0)
stopifnot(nrow(x)==1,x$week==0,abs(x$recorded_inflow_dollars-sum(b$r))<1e-12,
 abs(x$FIFO_BASE-sum(pmin(b$r,b$s)))<1e-12,
 abs(x$OLDER-sum(pmin(b$r,pmax(b$s-K,0))))<1e-12,
 abs(x$OLDER_TX-sum(b$mtx+pmin(b$rrem,pmax(b$srem-K,0))))<1e-12)
cat('PASS exact accounting SQL on inventory, debt, and same-transaction fixture\n')
