# t03_engine_lib.R -- the allocation engines for T3. One wallet-token pair at a time, on the pair's block table.
#
# A block row: t (epoch seconds), r and s (the block's inflow and outflow), mtx = sum over its transactions of min(in, out), rrem and srem =
# what same-transaction matching leaves on each side, summed over transactions exactly as sc_holding_collect.R's nt_blk does.
#
#   stack_engine   FIFO / LIFO over lots, with block priority tx_block, older or older_tx; returns pieces in the collector's classes
#   audit_fifo     the Stage 0 vintage audit on the FIFO state
#   block_audit    the Stage 0 paired-block audit: closed forms from the running balance alone
#   prop_engine    proportional allocation by its closed form, with no pairwise enumeration
#
# Piece classes: 1 matched, 2 anomalous_negative, 3 still_held, 4 unfunded_outflow.
suppressMessages(library(compiler))

# ---- FIFO / LIFO -------------------------------------------------------------------------------------------------------------------
# pri: 1 tx_block (same tx, then same block, then the net leg meets inventory)
#      2 older    (the block's outflow draws inventory first; only what inventory cannot fund takes the same block's inflow)
#      3 older_tx (same tx first, then as older on what is left)
# stock_first: the opening stock is drawn before any dated lot (the certified head of the queue); FALSE = after every dated lot.
# debt_first:  older debts are repaid before same-block pairing (the v26 collector's cumulative axes). FALSE = the v27 block-netted rule:
#              a block's inflow first funds that block's outflow, and only the net repays older debts.
stack_engine_ <- function(t, r, s, rrem, srem, mtx, stock, is_lifo, pri, stock_first, debt_first, wstart) {
  n <- length(t); cap <- 8L * n + 16L
  a <- numeric(cap); it <- numeric(cap); ot <- numeric(cap)
  cl <- integer(cap); st <- integer(cap); sb <- integer(cap); ii <- integer(cap)
  lt <- numeric(n + 1L); la <- numeric(n + 1L); lh <- 1L; lp <- 0L     # lots: FIFO reads lh..lp from lh; LIFO reads lh..lp from lp
  dt <- numeric(n + 1L); da <- numeric(n + 1L); dh <- 1L; dp <- 0L     # debts, oldest first
  stk <- stock; np <- 0L
  for (k in seq_len(n)) {
    tk <- t[k]
    if (pri == 2L) { ri <- r[k]; si <- s[k] } else {
      m <- mtx[k]
      if (m > 0) { np <- np + 1L; a[np] <- m; it[np] <- tk; ot[np] <- tk; cl[np] <- 1L; st[np] <- 1L; sb[np] <- 1L }
      ri <- rrem[k]; si <- srem[k]
      if (pri == 1L) {
        m <- if (ri < si) ri else si
        if (m > 0) { np <- np + 1L; a[np] <- m; it[np] <- tk; ot[np] <- tk; cl[np] <- 1L; st[np] <- 0L; sb[np] <- 1L; ri <- ri - m; si <- si - m }
      }
    }
    if (debt_first && ri > 0) {
      while (ri > 0 && dh <= dp) {
        x <- if (ri < da[dh]) ri else da[dh]
        np <- np + 1L; a[np] <- x; it[np] <- tk; ot[np] <- dt[dh]; cl[np] <- 2L; st[np] <- NA_integer_; sb[np] <- 0L
        ri <- ri - x; da[dh] <- da[dh] - x
        if (da[dh] <= 0) dh <- dh + 1L
      }
    }
    if (si > 0) {
      if (stock_first && stk > 0) {
        x <- if (si < stk) si else stk
        np <- np + 1L; a[np] <- x; it[np] <- wstart; ot[np] <- tk; cl[np] <- 1L; st[np] <- NA_integer_; sb[np] <- 0L; ii[np] <- 1L
        stk <- stk - x; si <- si - x
      }
      if (is_lifo) {
        while (si > 0 && lp >= lh) {
          x <- if (si < la[lp]) si else la[lp]
          np <- np + 1L; a[np] <- x; it[np] <- lt[lp]; ot[np] <- tk; cl[np] <- 1L; sb[np] <- 0L
          si <- si - x; la[lp] <- la[lp] - x
          if (la[lp] <= 0) lp <- lp - 1L
        }
      } else {
        while (si > 0 && lh <= lp) {
          x <- if (si < la[lh]) si else la[lh]
          np <- np + 1L; a[np] <- x; it[np] <- lt[lh]; ot[np] <- tk; cl[np] <- 1L; sb[np] <- 0L
          si <- si - x; la[lh] <- la[lh] - x
          if (la[lh] <= 0) lh <- lh + 1L
        }
      }
      if (!stock_first && si > 0 && stk > 0) {
        x <- if (si < stk) si else stk
        np <- np + 1L; a[np] <- x; it[np] <- wstart; ot[np] <- tk; cl[np] <- 1L; st[np] <- NA_integer_; sb[np] <- 0L; ii[np] <- 1L
        stk <- stk - x; si <- si - x
      }
    }
    if (pri != 1L && ri > 0 && si > 0) {            # older inventory is exhausted: the same block's inflow funds the rest, duration 0
      m <- if (ri < si) ri else si
      np <- np + 1L; a[np] <- m; it[np] <- tk; ot[np] <- tk; cl[np] <- 1L; st[np] <- if (pri == 2L) NA_integer_ else 0L; sb[np] <- 1L
      ri <- ri - m; si <- si - m
    }
    if (si > 0) { dp <- dp + 1L; dt[dp] <- tk; da[dp] <- si }
    if (ri > 0) {
      while (ri > 0 && dh <= dp) {
        x <- if (ri < da[dh]) ri else da[dh]
        np <- np + 1L; a[np] <- x; it[np] <- tk; ot[np] <- dt[dh]; cl[np] <- 2L; st[np] <- NA_integer_; sb[np] <- 0L
        ri <- ri - x; da[dh] <- da[dh] - x
        if (da[dh] <= 0) dh <- dh + 1L
      }
      if (ri > 0) { lp <- lp + 1L; lt[lp] <- tk; la[lp] <- ri }
    }
  }
  if (lp >= lh) for (j in lh:lp) if (la[j] > 0) {
    np <- np + 1L; a[np] <- la[j]; it[np] <- lt[j]; ot[np] <- NA_real_; cl[np] <- 3L; st[np] <- NA_integer_; sb[np] <- NA_integer_ }
  if (stk > 0) { np <- np + 1L; a[np] <- stk; it[np] <- wstart; ot[np] <- NA_real_; cl[np] <- 3L; st[np] <- NA_integer_; sb[np] <- NA_integer_; ii[np] <- 1L }
  if (dp >= dh) for (j in dh:dp) if (da[j] > 0) {
    np <- np + 1L; a[np] <- da[j]; it[np] <- NA_real_; ot[np] <- dt[j]; cl[np] <- 4L; st[np] <- NA_integer_; sb[np] <- NA_integer_ }
  ix <- seq_len(np)
  list(amount = a[ix], in_t = it[ix], out_t = ot[ix], cls = cl[ix], stx = st[ix], sbl = sb[ix], ini = ii[ix])
}
stack_engine_ <- cmpfun(stack_engine_)
rule_args <- function(row) {
  list(is_lifo = row$order == "LIFO", pri = c(tx_block = 1L, older = 2L, older_tx = 3L)[[row$priority]],
       stock_first = row$stock == "first", debt_first = isTRUE(row$debt_first))
}
stack_engine <- function(b, stock, row, wstart) {
  g <- rule_args(row)
  stack_engine_(b$t, b$r, b$s, b$rrem, b$srem, b$mtx, stock, g$is_lifo, g$pri, g$stock_first, g$debt_first, wstart)
}

# ---- Stage 0: the vintage audit on the FIFO state ------------------------------------------------------------------------------------
# Independent of stack_engine_ (its own loop, no pieces). For each block's net outflow q, against inventory inv before the draw:
#   Rinv   the part of q that inventory funds
#   El     >= 2 ledger-feasible vintages: net-inflow blocks since the balance last reached the floor, plus the stock until then. Rule-free.
#   Es     >= 2 lots present in the FIFO state (dated lots above the floor, plus the stock if above it)
#   Ep     ...and q leaves more than the floor behind, so the allocation among present lots is not forced
#   Esk    ...and the opening stock is one of them: where the stock's position can matter
audit_fifo_ <- function(rrem, srem, stock, f1, f2) {
  n <- length(rrem)
  la <- numeric(n + 1L); lh <- 1L; lp <- 0L
  stk <- stock; inv <- stock; debt <- 0
  nb1 <- 0L; nb2 <- 0L
  v1 <- if (stock > f1) 1L else 0L; v2 <- if (stock > f2) 1L else 0L
  Rtot <- 0; Rinv <- 0; El1 <- 0; Es1 <- 0; Ep1 <- 0; Esk1 <- 0; El2 <- 0; Es2 <- 0; Ep2 <- 0; Esk2 <- 0
  nR <- 0; nEl1 <- 0; nEs1 <- 0; nEp1 <- 0; nEl2 <- 0; nEs2 <- 0; nEp2 <- 0
  for (k in seq_len(n)) {
    ri <- rrem[k]; si <- srem[k]
    m <- if (ri < si) ri else si
    ni <- ri - m; q <- si - m
    if (q > 0) {
      funded <- if (q < inv) q else inv
      Rtot <- Rtot + q; nR <- nR + 1
      if (funded > 0) {
        Rinv <- Rinv + funded
        n1 <- nb1 + (stk > f1); n2 <- nb2 + (stk > f2)
        if (v1 >= 2L) { El1 <- El1 + funded; nEl1 <- nEl1 + 1 }
        if (v2 >= 2L) { El2 <- El2 + funded; nEl2 <- nEl2 + 1 }
        if (n1 >= 2L) {
          Es1 <- Es1 + funded; nEs1 <- nEs1 + 1
          if (q < inv - f1) { Ep1 <- Ep1 + funded; nEp1 <- nEp1 + 1 }
          if (stk > f1) Esk1 <- Esk1 + funded
        }
        if (n2 >= 2L) {
          Es2 <- Es2 + funded; nEs2 <- nEs2 + 1
          if (q < inv - f2) { Ep2 <- Ep2 + funded; nEp2 <- nEp2 + 1 }
          if (stk > f2) Esk2 <- Esk2 + funded
        }
      }
      x <- funded
      if (stk > 0 && x > 0) { y <- if (x < stk) x else stk; stk <- stk - y; x <- x - y }
      while (x > 0 && lh <= lp) {
        h <- la[lh]; y <- if (x < h) x else h
        la[lh] <- h - y; x <- x - y
        if (h > f1 && h - y <= f1) nb1 <- nb1 - 1L
        if (h > f2 && h - y <= f2) nb2 <- nb2 - 1L
        if (la[lh] <= 0) lh <- lh + 1L
      }
      inv <- inv - funded; if (inv < 0) inv <- 0
      debt <- debt + (q - funded)
      if (inv <= f1) v1 <- 0L
      if (inv <= f2) v2 <- 0L
    }
    if (ni > 0) {
      p <- if (ni < debt) ni else debt
      debt <- debt - p; ni <- ni - p
      if (ni > 0) {
        lp <- lp + 1L; la[lp] <- ni; inv <- inv + ni
        if (ni > f1) { nb1 <- nb1 + 1L; v1 <- v1 + 1L }
        if (ni > f2) { nb2 <- nb2 + 1L; v2 <- v2 + 1L }
      }
    }
  }
  c(R_total = Rtot, R_inventory = Rinv, n_net_out = nR,
    E_ledger_f1 = El1, E_state_f1 = Es1, E_partial_f1 = Ep1, E_stock_f1 = Esk1, n_E_ledger_f1 = nEl1, n_E_state_f1 = nEs1, n_E_partial_f1 = nEp1,
    E_ledger_f2 = El2, E_state_f2 = Es2, E_partial_f2 = Ep2, E_stock_f2 = Esk2, n_E_ledger_f2 = nEl2, n_E_state_f2 = nEs2, n_E_partial_f2 = nEp2)
}
audit_fifo_ <- cmpfun(audit_fifo_)

# ---- Stage 0: paired blocks, closed forms from the running balance -------------------------------------------------------------------
# K = balance before the block, positive part. O = min(r, (s - K)+): what survives older-first as duration 0. Otx: the same after same-tx.
block_closed_forms <- function(b, stock) {
  n <- length(b$t)
  B <- stock + cumsum(b$r - b$s)
  K <- pmax(c(stock, B[-n]), 0)
  list(B = B, K = K, m = pmin(b$r, b$s), cross = pmin(b$rrem, b$srem), O = pmin(b$r, pmax(b$s - K, 0)),
       Otx = b$mtx + pmin(b$rrem, pmax(b$srem - K, 0)))
}
block_audit <- function(b, stock, floors) {
  f <- block_closed_forms(b, stock); p <- f$m > 0
  one <- function(fl, tag) {
    hk <- p & f$K > fl; cv <- hk & b$s <= f$K
    x <- c(n_paired_older = sum(hk), usd_paired_older = sum(f$m[hk]), usd_tx_paired_older = sum(b$mtx[hk]), usd_cross_paired_older = sum(f$cross[hk]),
           n_older_covers = sum(cv), usd_older_covers = sum(f$m[cv]), usd_tx_older_covers = sum(b$mtx[cv]), usd_cross_older_covers = sum(f$cross[cv]))
    stats::setNames(x, paste0(names(x), "_", tag))
  }
  c(n_blocks = length(b$t), n_paired = sum(p), usd_paired = sum(f$m), usd_tx = sum(b$mtx), usd_cross = sum(f$cross),
    gap_m_tx_cross = sum(abs(f$m - b$mtx - f$cross)), usd_O = sum(f$O), usd_Otx = sum(f$Otx),
    usd_inflow = sum(b$r), usd_outflow = sum(b$s), final_balance = f$B[length(b$t)],
    one(floors[[1]], "f1"), one(floors[[2]], "f2"))
}

# ---- proportional: the grid ----------------------------------------------------------------------------------------------------------
make_grid <- function(PL) {
  w <- PL$ybin_w; wc <- PL$ybin_w_coarse
  if (!isTRUE(all.equal(wc, 2 * w))) stop("the coarse bin must be twice the fine bin")
  M <- as.integer(ceiling((PL$y_hi - PL$y_lo) / w))
  edges <- PL$y_lo + (0:M) * w
  list(M = M, w = w, wc = wc, y_lo = PL$y_lo, E = 3600 * exp(edges), ym = PL$y_lo + (seq_len(M) - 0.5) * w,
       ymc = PL$y_lo + (ceiling(seq_len(M) / 2) - 0.5) * wc)
}
ybin_of <- function(t_h, G) as.integer(ceiling((log(t_h) - G$y_lo) / G$w))
year_starts <- c(1577836800, 1609459200, 1640995200, 1672531200, 1704067200, 1735689600)   # 2020..2025, UTC
year_of <- function(t) 2019L + findInterval(t, year_starts)

# by-group sums of x over consecutive runs: g non-decreasing along x. Faster than rowsum, and needs no hash.
run_sums <- function(x, g) {
  if (!length(x)) return(list(g = g[0], v = numeric(0)))
  e <- which(c(g[-1L] != g[-length(g)], TRUE))
  list(g = g[e], v = diff(c(0, cumsum(x)[e])))
}

# ---- proportional: one pair ----------------------------------------------------------------------------------------------------------
# mode S1: block priority kept; stock drawn first; dated lots pro rata
# mode S2: block priority kept; dated lots and stock pro rata
# mode NOPRI: no block priority; the block's inflow joins the pool before the block's outflow draws it; stock mixes
prop_engine <- function(b, stock, mode, PL, G) {
  n <- length(b$t); t <- b$t; wstart <- PL$wstart_s; wend <- PL$wend_s; week0 <- PL$week0_s; H <- PL$h_sec
  r <- b$r; s <- b$s
  if (mode == "NOPRI") {
    B <- stock + cumsum(r - s); Bp <- c(stock, B[-n]); Kp <- pmax(Bp, 0); Dp <- pmax(-Bp, 0)
    pool_all <- Kp + r; xt <- pmin(s, pool_all)
    frac <- ifelse(pool_all > 0, xt / pool_all, 0); frac[pool_all > 0 & xt >= pool_all * (1 - 1e-14)] <- 1
    z <- r * frac; a0 <- r - z; paid <- pmin(a0, Dp); a <- a0 - paid
    newdebt <- pmax(s - pool_all, 0)
    atomic <- z; same_tx <- rep(0, n); n_zero <- as.numeric(z > 0)
    ev <- which(Kp > 0 & frac > 0); pool_ev <- Kp[ev]; x_ev <- Kp[ev] * frac[ev]; frac_ev <- frac[ev]
    mixed <- TRUE; x_stock <- NULL
    lost <- 0
  } else {
    cross <- pmin(b$rrem, b$srem); ni <- b$rrem - cross; no <- b$srem - cross
    B <- stock + cumsum(ni - no); Bp <- c(stock, B[-n]); Kp <- pmax(Bp, 0); Dp <- pmax(-Bp, 0)
    funded <- pmin(no, Kp); paid <- pmin(ni, Dp); a <- ni - paid; newdebt <- no - funded
    atomic <- b$mtx + cross; same_tx <- b$mtx; n_zero <- (b$mtx > 0) + (cross > 0)
    if (mode == "S1") {
      after <- pmax(stock - cumsum(funded), 0); before <- c(stock, after[-n])
      x_stock <- before - after; x_dated <- pmax(funded - x_stock, 0); pool <- pmax(Kp - before, 0)
      mixed <- FALSE
    } else if (mode == "S2") {
      x_stock <- NULL; x_dated <- funded; pool <- Kp; mixed <- TRUE
    } else stop("unknown proportional mode ", mode)
    ev <- which(pool > 0 & x_dated > 0)
    lost <- sum(x_dated[pool <= 0])                  # dust a pool of exactly zero cannot carry
    pool_ev <- pool[ev]; x_ev <- pmin(x_dated[ev], pool_ev); frac_ev <- x_ev / pool_ev
    frac_ev[x_ev >= pool_ev * (1 - 1e-14)] <- 1
  }
  to <- t[ev]; n_ev <- length(ev); dr <- frac_ev >= 1
  lf <- log1p(-frac_ev); lf[dr] <- 0
  Cn <- c(0, cumsum(lf)); Ep <- c(0L, cumsum(dr))
  J <- which(a > 0); tj <- t[J]; aj <- a[J]; nl <- length(J)
  ij <- findInterval(tj, to); Cj <- Cn[ij + 1L]; Ej <- Ep[ij + 1L]
  S_at <- function(tq) { ix <- findInterval(tq, to) + 1L; S <- exp(Cn[ix] - Cj); S[Ep[ix] != Ej] <- 0; S }
  ST <- if (nl) { x <- exp(Cn[n_ev + 1L] - Cj); x[Ep[n_ev + 1L] != Ej] <- 0; x } else numeric(0)
  VT <- aj * ST
  st_S <- if (n_ev) { x <- exp(Cn[-1L]); x[Ep[-1L] > 0L] <- 0; x } else numeric(0)    # the stock lot's survival after each event
  if (mixed) {
    stock_left <- if (n_ev) stock * st_S[n_ev] else stock
    stock_expo <- if (n_ev) stock * sum((c(1, st_S[-n_ev]) - st_S) * (to - wstart)) else 0
  } else {
    stock_left <- after[n]
    stock_expo <- sum(x_stock * (t - wstart))
  }
  wk <- as.integer(floor((tj - week0) / 604800)); yl <- year_of(tj); yb <- year_of(t)
  wk_u <- unique(wk); wi <- match(wk, wk_u); nw <- length(wk_u)
  W <- numeric(nw); S1 <- numeric(nw); S2 <- numeric(nw); S1c <- numeric(nw); S2c <- numeric(nw); nx <- numeric(nw)
  hist <- numeric(G$M); neg <- 0L
  act <- which(ST < 1 & aj > 0)
  if (length(act)) { nm <- tabulate(wi[act], nbins = nw); nx <- as.numeric(nm) }     # lots with any exit: reported as n, used by no coefficient
  if (length(act)) {
    ta <- tj[act]; aa <- aj[act]; ca <- Cj[act]; ea <- Ej[act]; sta <- ST[act]; wa <- wi[act]; Sp <- rep(1, length(act))
    lw <- which(c(wa[-1L] != wa[-length(wa)], TRUE))
    for (m in seq_len(G$M)) {
      ix <- findInterval(ta + G$E[m + 1L], to) + 1L
      Sn <- exp(Cn[ix] - ca); dead <- Ep[ix] != ea
      if (any(dead)) Sn[dead] <- 0
      mass <- aa * (Sp - Sn)
      if (any(mass < 0)) neg <- neg + sum(mass < 0)
      tot <- sum(mass)
      if (tot > 0) {
        wv <- diff(c(0, cumsum(mass)[lw])); id <- wa[lw]
        y <- G$ym[m]; yc <- G$ymc[m]
        W[id] <- W[id] + wv; S1[id] <- S1[id] + wv * y; S2[id] <- S2[id] + wv * y * y
        S1c[id] <- S1c[id] + wv * yc; S2c[id] <- S2c[id] + wv * yc * yc
        hist[m] <- hist[m] + tot
      }
      keep <- Sn > sta
      if (!all(keep)) {
        ta <- ta[keep]; aa <- aa[keep]; ca <- ca[keep]; ea <- ea[keep]; sta <- sta[keep]; wa <- wa[keep]; Sn <- Sn[keep]
        if (!length(ta)) break
        lw <- which(c(wa[-1L] != wa[-length(wa)], TRUE))
      }
      Sp <- Sn
    }
  }
  exit_mass <- sum(aj - VT)
  # per year
  ys <- 2020:2024
  by_y <- function(x, g) vapply(ys, function(y) sum(x[g == y]), 0)
  atom_y <- by_y(atomic, yb); stx_y <- by_y(same_tx, yb); paid_y <- by_y(paid, yb); nz_y <- by_y(n_zero, yb)
  lot_y <- by_y(aj, yl); v_y <- by_y(VT, yl); nl_y <- by_y(rep(1, nl), yl); nv_y <- by_y(as.numeric(VT > 0), yl)
  nexit_y <- by_y(as.numeric(ST < 1), yl)
  num <- matrix(0, length(ys), length(H), dimnames = list(NULL, paste0("num_", as.character(H))))
  for (h in seq_along(H)) {
    x <- if (nl) aj * (1 - S_at(tj + H[h])) else numeric(0)
    num[, h] <- atom_y + by_y(x, yl)
  }
  WY <- data.frame(yr = ys, eligible = atom_y + lot_y, atomic = atom_y, same_tx = stx_y, block_unknown = 0,
                   matched = atom_y + lot_y - v_y, still_held = v_y, nonpos = 0, n_eligible = nz_y + nexit_y + nv_y, n_atomic = nz_y, n_nonpos = 0,
                   num, anomalous = paid_y, check.names = FALSE)
  WY <- WY[WY$eligible + WY$anomalous > 0, , drop = FALSE]
  # censored bins
  CE <- NULL
  kv <- which(VT > 0)
  if (length(kv)) {
    cb <- as.integer(round(log((wend - tj[kv]) / 3600) / PL$cbin))
    key <- wk[kv] * 1e7 + cb
    u <- rowsum(cbind(V = VT[kv], n = 1), key, reorder = FALSE)
    fk <- match(as.numeric(rownames(u)), key)
    CE <- data.frame(week = wk[kv][fk], cbin = cb[fk], V = u[, "V"], n = u[, "n"])
  }
  EX <- if (nw) { k <- W > 0; data.frame(week = wk_u[k], W = W[k], S1 = S1[k], S2 = S2[k], S1c = S1c[k], S2c = S2c[k], n = nx[k]) } else NULL
  # accounting and conservation
  inflow <- sum(r); outflow <- sum(s); anomalous <- sum(paid); unfunded <- max(-B[n], 0); held <- sum(VT); atom <- sum(atomic)
  gross <- inflow + outflow + stock
  dated_expo_bins <- sum(hist * exp(G$ym) * 3600)
  cens_expo <- sum(VT * (wend - tj))
  stock_expo_total <- stock_expo + stock_left * (wend - wstart)
  debt_expo <- sum((paid - newdebt) * (wend - t))
  rhs <- stock * (wend - wstart) + sum((r - s) * (wend - t))
  # the pool reconstructed from the lots, against the balance, at checkpoints: every event for pairs with few, else evenly spaced
  chk <- if (n_ev == 0L) integer(0) else if (n_ev <= PL$every_block_limit) seq_len(n_ev) else unique(as.integer(round(seq(1, n_ev, length.out = PL$checkpoints))))
  gap_pool <- 0; gap_x <- 0
  for (e in chk) {
    lv <- ij < e
    Sb <- exp(Cn[e] - Cj[lv]); Sb[Ep[e] != Ej[lv]] <- 0
    pl <- sum(aj[lv] * Sb) + if (mixed) stock * (if (e > 1L) st_S[e - 1L] else 1) else 0
    gap_pool <- max(gap_pool, abs(pl - pool_ev[e]))
    gap_x <- max(gap_x, abs(pl * frac_ev[e] - x_ev[e]))
  }
  # exact pairwise moments on the pairs small enough to enumerate
  exact <- NULL
  if (nl > 0L && n_ev > 0L && as.numeric(nl) * n_ev <= PL$exact_limit) {
    Wx <- numeric(nw); S1x <- numeric(nw); S2x <- numeric(nw); xk <- numeric(n_ev)
    for (q in seq_len(nl)) {
      e0 <- ij[q]; if (e0 >= n_ev) next
      id <- (e0 + 1L):n_ev
      Sq <- exp(Cn[id + 1L] - Cj[q]); Sq[Ep[id + 1L] != Ej[q]] <- 0
      dm <- aj[q] * (c(1, Sq[-length(Sq)]) - Sq)
      y <- log((to[id] - tj[q]) / 3600)
      i <- wi[q]; Wx[i] <- Wx[i] + sum(dm); S1x[i] <- S1x[i] + sum(dm * y); S2x[i] <- S2x[i] + sum(dm * y * y)
      xk[id] <- xk[id] + dm
    }
    xs <- if (mixed) stock * (c(1, st_S[-n_ev]) - st_S) else 0
    exact <- c(exact_w_gap = sum(abs(Wx - W)), exact_s1_gap = sum(abs(S1x - S1)), exact_s2_gap = sum(abs(S2x - S2)),
               exact_s1c_gap = sum(abs(S1x - S1c)), exact_mass = sum(Wx), exact_x_gap = max(abs(xk + xs - x_ev)))
  }
  acct <- c(inflow = inflow, outflow = outflow, atomic = atom, same_tx = sum(same_tx), exits = exit_mass, still_held = held,
            anomalous = anomalous, unfunded = unfunded, stock = stock, stock_matched = stock - stock_left, stock_held = stock_left,
            n_lots = nl, n_events = n_ev, n_drains = sum(dr), neg_bins = neg, gross = gross, lost = lost,
            gap_in = abs(inflow - atom - exit_mass - held - anomalous),
            gap_out = abs(outflow - atom - exit_mass - (stock - stock_left) - anomalous - unfunded),
            gap_end = abs(held + stock_left - max(B[n], 0)),
            gap_bins = abs(sum(hist) - exit_mass), gap_pool = gap_pool, gap_x = gap_x, n_checks = length(chk),
            expo_lhs = dated_expo_bins + cens_expo + stock_expo_total + debt_expo, expo_rhs = rhs, expo_dated = dated_expo_bins,
            exact_done = !is.null(exact),
            if (is.null(exact)) c(exact_w_gap = NA, exact_s1_gap = NA, exact_s2_gap = NA, exact_s1c_gap = NA, exact_mass = NA, exact_x_gap = NA) else exact)
  list(exit = EX, cens = CE, wy = WY, hist = hist, acct = acct)
}
