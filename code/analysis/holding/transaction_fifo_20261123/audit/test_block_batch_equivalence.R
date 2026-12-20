#!/usr/bin/env Rscript
# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
# Independent transaction-order oracle versus the pinned existing batched engine.
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
repo <- normalizePath(file.path(here, "../../.."))
engine <- sc_path("code", "reviewer_tasks_20261106/t03_allocation/corrected/t03_engine_lib.R")
stopifnot(unname(tools::md5sum(engine)) == "d57667e334b52300453f0552e8f73986")
source(engine)
rule <- data.frame(order = "FIFO", priority = "older_tx", stock = "first", debt_first = FALSE)
blocks <- function(tx) {
  tx$m <- pmin(tx$i, tx$o)
  do.call(rbind, lapply(split(tx, tx$t), function(z) data.frame(t = z$t[1], r = sum(z$i), s = sum(z$o),
    mtx = sum(z$m), rrem = sum(z$i-z$m), srem = sum(z$o-z$m))))
}
sequential <- function(tx, stock) {
  out <- list(); lots <- data.frame(t = 0, amount = stock, ini = 1L)
  add <- function(amount, a, b, cls, ini, stx, sbl) {
    if (amount > 0) out[[length(out)+1L]] <<- data.frame(amount=amount,in_t=a,out_t=b,cls=cls,ini=ini,stx=stx,sbl=sbl)
  }
  for (j in seq_len(nrow(tx))) {
    z <- tx[j,]; m <- min(z$i,z$o); add(m,z$t,z$t,1L,0L,1L,1L)
    rin <- z$i-m; sout <- z$o-m
    if (rin > 0) lots <- rbind(lots,data.frame(t=z$t,amount=rin,ini=0L))
    if (sout > sum(lots$amount)) stop("Infeasible transaction prefix")
    while (sout > 0) {
      ix <- which(lots$amount > 0)[1]; q <- min(sout,lots$amount[ix]); ini <- lots$ini[ix]
      add(q,lots$t[ix],z$t,1L,ini,if(ini)NA_integer_ else 0L,as.integer(!ini && lots$t[ix]==z$t))
      lots$amount[ix] <- lots$amount[ix]-q; sout <- sout-q
    }
  }
  for (j in seq_len(nrow(lots))) add(lots$amount[j],lots$t[j],NA_real_,3L,lots$ini[j],NA_integer_,NA_integer_)
  do.call(rbind,out)
}
signature <- function(x) {
  x <- as.data.frame(x); x <- x[x$amount>0,]
  key <- apply(x[c("in_t","out_t","cls","ini","stx","sbl")],1,paste,collapse="|")
  tapply(x$amount,key,sum)
}
compare <- function(tx,stock) {
  a <- signature(sequential(tx,stock)); b <- signature(stack_engine(blocks(tx),stock,rule,0))
  stopifnot(identical(names(a),names(b)), all(a==b)); invisible(TRUE)
}
toy <- data.frame(t=rep(10,4),i=c(5,0,4,0),o=c(0,8,0,3))
compare(toy,6); compare(data.frame(t=rep(10,4),i=c(0,5,0,4),o=c(3,0,8,0)),6)
compare(data.frame(t=c(10,10,10),i=c(3,7,0),o=c(0,0,5)),0)
# Random feasible histories, multiple blocks, nonzero same-transaction matches,
# opening stock, repeated timestamps, partial lots and terminal censoring.
set.seed(20261123)
for (case in 1:1000) {
  stock <- sample(0:30,1); bal <- stock; rows <- list()
  for (b in seq_len(sample(2:12,1))) for (j in seq_len(sample(1:8,1))) {
    i <- sample(0:20,1); o <- sample(0:(bal+i),1)
    rows[[length(rows)+1L]] <- data.frame(t=b*10,i=i,o=o); bal <- bal+i-o
  }
  tx <- do.call(rbind,rows); compare(tx,stock)
}
# Aggregates conceal an infeasible actual order.
bad <- data.frame(t=c(10,10),i=c(0,5),o=c(5,0))
stopifnot(inherits(try(sequential(bad,0),silent=TRUE),"try-error"))
p <- as.data.frame(stack_engine(blocks(bad),0,rule,0)); stopifnot(sum(p$amount[p$cls==1])==5)
compare(bad,5)
# A different priority really changes dated allocations.
different <- data.frame(t=c(5,10,10),i=c(100,80,0),o=c(0,0,80))
compare(different,0); q <- rule; q$priority <- "tx_block"
a <- signature(stack_engine(blocks(different),0,rule,0)); b <- signature(stack_engine(blocks(different),0,q,0))
stopifnot(!identical(a,b))
# An uncorrected earlier deficit is outside the equivalence theorem.
bad <- data.frame(t=c(10,20),i=c(0,5),o=c(5,0))
stopifnot(inherits(try(sequential(bad,0),silent=TRUE),"try-error"))
p <- as.data.frame(stack_engine(blocks(bad),0,rule,0)); stopifnot(sum(p$amount[p$cls==2])==5)
cat("PASS: 1,000 feasible random histories and toy cases; infeasible-prefix, opening-stock, different-priority and earlier-deficit controls\n")
