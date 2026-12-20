#!/usr/bin/env Rscript
# ============================================================
# test_hier_build.R -- fixture for hier_lib.R (task A, data construction).
#
#   Rscript test_hier_build.R      (local, no cluster, no glmmTMB)
#
# The hierarchy re-expresses each wallet-week as a chain of decisions. If the
# re-expression loses information, or defines a node on the wrong rows, every
# fit downstream is fitting something other than the panel -- and would still
# converge and still produce a plausible table. So the algebra is pinned here
# against cases whose answer is known by hand.
#
# Pinned: the round-trip is lossless; each node is NA exactly where its
# decision is not faced; the participation identities agree with the direct
# conditional shares; the long frames carry one row per decision actually
# faced; the $1 floor moves H (which is why the stream-count assertion must run
# on the raw set); and the ETH-unit variant is price-free where it should be.
# ============================================================
source("hier_lib.R")
P <- 0; F <- 0
chk <- function(l, ok) { if (isTRUE(ok)) { cat(sprintf("  ok    %s\n", l)); P <<- P+1 }
                         else { cat(sprintf("  FAIL  %s\n", l)); F <<- F+1 } }

# ---- a hand-built panel covering every branch of the chain -----------------
#            1: both assets      2: ETH only      3: SC only
#            4: nothing          5: SC balanced   6: ETH one-sided
ei  <- c(10,  4,  0, 0, 0,  7)
eo  <- c( 6,  1,  0, 0, 0,  0)
si  <- c( 3,  0,  9, 0, 5,  0)
so  <- c( 1,  0,  2, 0, 5,  0)
px  <- rep(2000, 6)
H <- make_hierarchy(ei, eo, si, so, px)

cat("=== A. the chain is defined on the right rows ===\n")
chk("H_E marks the ETH-active cells",  identical(H$H_E, c(1L,1L,0L,0L,0L,1L)))
chk("H_S marks the SC-active cells",   identical(H$H_S, c(1L,0L,1L,0L,1L,0L)))
chk("Z marks any activity",            identical(H$Z,   c(1L,1L,1L,0L,1L,1L)))
chk("B is NA on the inactive cell, never 0", is.na(H$B[4]))
chk("B is 1 only where both assets are active", identical(H$B[c(1,2,3,5,6)], c(1L,0L,0L,0L,0L)))
chk("C is defined ONLY on active single-asset cells",
    all(is.na(H$C[c(1,4)])) && identical(H$C[c(2,3,5,6)], c(0L,1L,1L,0L)))
chk("I_E is NA where ETH is inactive", all(is.na(H$I_E[c(3,4,5)])))
chk("I_S is NA where SC is inactive",  all(is.na(H$I_S[c(2,4,6)])))

cat("\n=== B. the reparameterization is LOSSLESS ===\n")
dE <- roundtrip_maxdev(H$A_E, H$I_E, H$eth_in_usd, H$eth_out_usd)
dS <- roundtrip_maxdev(H$A_S, H$I_S, H$sc_in_usd,  H$sc_out_usd)
cat(sprintf("     Ether      abs %.3g | rel %.3g\n", dE$abs, dE$rel))
cat(sprintf("     Stablecoin abs %.3g | rel %.3g\n", dS$abs, dS$rel))
chk("Ether round-trips to 1e-9 RELATIVE",      is.finite(dE$rel) && dE$rel < 1e-9)
chk("Stablecoin round-trips to 1e-9 RELATIVE", is.finite(dS$rel) && dS$rel < 1e-9)
set.seed(9); N <- 5000
ri <- rlnorm(N, 5, 2); ro <- rlnorm(N, 5, 2); rp <- runif(N, 800, 4500)
R <- make_hierarchy(ri, ro, ri*0 + rlnorm(N, 4, 1.5), rlnorm(N, 4, 1.5), rp)
rr <- roundtrip_maxdev(R$A_E, R$I_E, R$eth_in_usd, R$eth_out_usd)
cat(sprintf("     5,000 random cells: abs %.3g | rel %.3g  (A_E up to %.3g)\n",
            rr$abs, rr$rel, max(R$A_E)))
chk("round-trip holds RELATIVELY on 5,000 random cells", rr$rel < 1e-9)
chk("an ABSOLUTE 1e-9 gate would fail here on float error alone -- documented",
    rr$abs > 1e-9)

cat("\n=== C. magnitude and direction ===\n")
chk("M is |I|", isTRUE(all.equal(H$M_E[c(1,2,6)], abs(H$I_E[c(1,2,6)]))))
chk("a perfectly balanced cell has M == 0", isTRUE(H$M_S[5] == 0))
chk("and therefore NO direction (M is not > eps)", is.na(H$D_S[5]))
chk("a one-sided inflow has M == 1", isTRUE(H$M_E[6] == 1))
chk("D = 1 for a net inflow",  identical(H$D_E[1], 1L))
chk("D = 0 for a net outflow", identical(make_hierarchy(1,9,0,0,1)$D_E, 0L))
chk("eps is respected: a 1e-9 imbalance gives no direction",
    is.na(make_hierarchy(1 + 1e-9, 1, 0, 0, 1)$D_E))

cat("\n=== D. participation identities agree with direct shares ===\n")
id <- hier_identities(H)
cat(sprintf("     p %.4f | rho %.4f | omega %.4f | q_S %.4f | q_E %.4f\n",
            id$p, id$rho, id$omega, id$q_S, id$q_E))
chk("q_S = rho + (1-rho) omega equals Pr(H_S=1|Z=1)", abs(id$q_S - id$q_S_direct) < 1e-12)
chk("q_E = rho + (1-rho)(1-omega) equals Pr(H_E=1|Z=1)", abs(id$q_E - id$q_E_direct) < 1e-12)
chk("p is the share of active wallet-weeks", abs(id$p - 5/6) < 1e-12)
idR <- hier_identities(R)
cat(sprintf("     random panel: rho %.4f (every active cell trades both assets)\n", idR$rho))
chk("the identities hold when rho == 1 and omega is UNDEFINED",
    is.finite(idR$q_S) && is.finite(idR$q_E) &&
    abs(idR$q_S - idR$q_S_direct) < 1e-12 && abs(idR$q_E - idR$q_E_direct) < 1e-12)
chk("omega is NA there, and that does NOT poison q_S",
    is.na(idR$omega) && isTRUE(idR$q_S == 1))

cat("\n=== E. the long frames carry one row per decision FACED ===\n")
keys <- data.frame(id = sprintf("w%d", seq_len(6)), stringsAsFactors = FALSE)
PL <- participation_long(H, keys)
chk("overall_activity has every row", sum(PL$stage == "overall_activity") == 6)
chk("both_assets has only the active rows", sum(PL$stage == "both_assets") == 5)
chk("single_is_stablecoin has only active single-asset rows",
    sum(PL$stage == "single_is_stablecoin") == 4)
chk("no NA outcome reached the frame", !any(is.na(PL$y)))
chk("stage is a factor on the three declared levels", identical(levels(PL$stage), STAGES))
TH <- asset_long(H, keys, "throughput")
chk("throughput frame = the positive cells per asset",
    sum(TH$asset == "Ether") == 3 && sum(TH$asset == "Stablecoin") == 3)
DI <- asset_long(H, keys, "direction")
chk("direction frame excludes the balanced cell", sum(DI$asset == "Stablecoin") == 2)
chk("log_amount_c is centered WITHIN asset",
    all(abs(tapply(TH$log_amount_c, TH$asset, mean)) < 1e-12))

cat("\n=== F. the $1 floor moves H -- which is why assertions run on RAW ===\n")
Hf <- make_hierarchy(c(0.0001, 10), c(0, 6), c(0, 3), c(0, 1), c(1, 2000), floor_usd = 1)
chk("a sub-dollar leg is floored away", Hf$H_E[1] == 0L)
chk("so that cell becomes inactive", Hf$Z[1] == 0L)
Hr <- make_hierarchy(c(0.0001, 10), c(0, 6), c(0, 3), c(0, 1), c(1, 2000), floor_usd = 0)
chk("without the floor the same cell IS active", Hr$Z[1] == 1L)
chk("the two differ -- so the stream-count gate must use floor_usd = 0",
    sum(Hr$H_E) != sum(Hf$H_E))

cat("\n=== G. units: the ETH variant and where price cancels ===\n")
H2 <- make_hierarchy(ei, eo, si, so, rep(4000, 6))
chk("A_E doubles when the price doubles", isTRUE(all.equal(H2$A_E, 2 * H$A_E)))
chk("A_E_eth is unchanged by price", isTRUE(all.equal(H2$A_E_eth, H$A_E_eth)))
chk("A_E_eth equals the raw ETH total", isTRUE(all.equal(H$A_E_eth[1], ei[1] + eo[1])))
chk("I_E is price-free (it is a ratio of two ETH legs)",
    isTRUE(all.equal(H2$I_E, H$I_E)))
chk("M_E and D_E are therefore price-free too",
    isTRUE(all.equal(H2$M_E, H$M_E)) && identical(H2$D_E, H$D_E))
chk("A_S is untouched by the ETH price", isTRUE(all.equal(H2$A_S, H$A_S)))

cat(sprintf("\n%d passed | %d failed\n", P, F))
if (F > 0) quit(save = "no", status = 1)
