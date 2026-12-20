#!/usr/bin/env Rscript
# t03_merge.R -- plan gates 1, 11 and 12, then the comparison tables and the point refits. The baseline is reproduced before any alternative is read.
# Env: OUT_DIR SCRATCH_DIR CERT_AGG CERT_BOOT [V26_AGG V26_BOOT] ROLES_CSV WALLET_SUMMARY TOP5_CSV INIT PAIR_SIZES EVENTS [PRINTED_GATES=1] DUCK_*
# CORRECTED ARM COPY: the certified arm's t03_merge.R (6759c4ca) with one change. V26_AGG unset: no v26-style collect exists on these events, so gate 12 is reported
# as not applicable and the V26 rule is read from the engine. CERT_* here name the reference collect of this arm. See this folder's t03_plan.R.
suppressMessages({ library(DBI); library(duckdb); library(data.table); library(survival); library(splines) })
source("rt_lib.R"); source("t03_plan.R"); source("t03_engine_lib.R"); source("t03_io_lib.R"); source("aft_lib.R")
# fread types a column by its text. Exposures reach 1e19, which fwrite prints as 20 digits, and fread then types the column as text in some chunk files (job 13782746 died on it).
# So every column but the keys is forced to double here, whatever fread guessed.
fr_num <- function(f) { x <- fread(f, colClasses = c(wallet = "character", symbol = "character"), integer64 = "double")
  for (k in setdiff(names(x), c("wallet", "symbol", "rule"))) if (!is.double(x[[k]])) set(x, j = k, value = as.numeric(x[[k]]))
  x }
OUT <- env_req("OUT_DIR"); SCR <- env_req("SCRATCH_DIR"); RES <- file.path(OUT, "results")
HAS_V26 <- nzchar(Sys.getenv("V26_AGG"))
if (dir.exists(RES) && length(list.files(RES))) stop("results directory already holds files: ", RES)
dir.create(RES, recursive = TRUE, showWarnings = FALSE)
R <- new_report(file.path(RES, "merge_report.txt"), "t03_merge.R: baseline reproduction, comparison, point refits")
PRINTED <- !identical(Sys.getenv("PRINTED_GATES"), "0")
con <- open_duck(); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
q <- function(s) gsub("'", "''", s)
rp <- function(path) dbGetQuery(con, sprintf("SELECT * FROM read_parquet('%s')", q(path)))
scripts <- c("t03_merge.R", "t03_engine_lib.R", "t03_io_lib.R", "t03_plan.R", "t03_gates_lib.R", "t03_gates.R", "t03_engine.R", "aft_lib.R", "aft_aggregate.R", "rt_lib.R")
inputs <- c(events = env_req("EVENTS"), opening_stock = env_req("INIT"), roles = env_req("ROLES_CSV"), wallet_summary = env_req("WALLET_SUMMARY"), top5 = env_req("TOP5_CSV"),
            pair_sizes = env_req("PAIR_SIZES"), reference_aft = env_req("CERT_BOOT"),
            setNames(file.path(env_req("CERT_AGG"), c("agg_exit.parquet", "agg_cens.parquet", "agg_wallet_year.parquet")), c("cert_exit", "cert_cens", "cert_wallet_year")),
            if (HAS_V26) c(v26_aft = env_req("V26_BOOT"), setNames(file.path(env_req("V26_AGG"), c("agg_exit.parquet", "agg_cens.parquet", "agg_wallet_year.parquet")), c("v26_exit", "v26_cens", "v26_wallet_year"))))
IM <- rbind(data.frame(kind = "input", name = names(inputs), path = unname(inputs), md5 = unname(tools::md5sum(inputs)), stringsAsFactors = FALSE),
            data.frame(kind = "script", name = scripts, path = scripts, md5 = unname(tools::md5sum(scripts)), stringsAsFactors = FALSE))
write_csv_doc(IM, file.path(RES, "input_manifest.csv"), c("T3 inputs and scripts as run, md5 on the cluster", "units: none"))
for (i in seq_len(nrow(IM))) say(R, "%-7s %-18s %s", IM$kind[i], IM$name[i], IM$md5[i])

rl <- utils::read.csv(env_req("ROLES_CSV"), colClasses = "character", encoding = "UTF-8"); rl$wallet <- tolower(rl$wallet)
roles <- setNames(rl$memo_group, rl$wallet); tags <- setNames(rl$name_tag, rl$wallet)
ref <- readRDS(env_req("CERT_BOOT"))
CBIN <- PLAN$cbin; H <- as.character(PLAN$h_sec); numc <- paste0("num_", H)
zna <- function(d) { for (k in names(d)) if (is.numeric(d[[k]])) d[[k]][is.na(d[[k]])] <- 0; d }

load_stack <- function(code) { d <- file.path(OUT, "agg", code); list(E = rp(file.path(d, "agg_exit.parquet")), C = rp(file.path(d, "agg_cens.parquet")), WY = zna(rp(file.path(d, "agg_wallet_year.parquet")))) }
load_cert <- function(d) list(E = rp(file.path(d, "agg_exit.parquet")), C = rp(file.path(d, "agg_cens.parquet")), WY = zna(rp(file.path(d, "agg_wallet_year.parquet"))))
load_prop <- function(code, coarse = FALSE) { d <- file.path(OUT, "prop", code)
  list(E = rp(file.path(d, sprintf("*_%s.parquet", if (coarse) "exitc" else "exit"))), C = rp(file.path(d, "*_cens.parquet")), WY = zna(rp(file.path(d, "*_wy.parquet")))) }
fit_one <- function(A, tokens = ref$tokens, sp4 = ref$sp4, sp3 = ref$sp3, role_levels = ref$roles, start = NULL) {
  tk <- c(tokens, setdiff(unique(c(A$E$symbol, A$C$symbol)), tokens))
  S <- build_ss(A$E, A$C, A$WY, roles, CBIN, role_levels = role_levels, token_levels = tk, sp4 = sp4, sp3 = sp3)
  T0 <- rep_tables(S, rep(1, length(S$wallets)))
  th <- NULL
  if (!is.null(start)) { th <- setNames(rep(0, ncol(S$X4) + 1L), c(colnames(S$X4), ".tau")); cm <- intersect(names(start$coef), colnames(S$X4))
    v <- start$coef[cm]; v[is.na(v)] <- 0; th[cm] <- v; th[".tau"] <- log(start$sigma); th <- unname(th) }
  list(S = S, T = T0, f = fit_rep(S, T0, S$X4, start = th))
}

# ===== GATE 1: the baseline, before any alternative is read =====================================================================
say(R, ""); say(R, "=== GATE 1: FIFO_BASE, from the events through the engine and the unmodified aggregator, against the certified collect ===")
AB <- load_stack("FIFO_BASE"); AC <- load_cert(env_req("CERT_AGG"))
wscale <- function(WY) { x <- as.data.table(WY)[, .(s = sum(eligible + anomalous)), by = wallet]; setNames(pmax(x$s, 1), x$wallet) }
cmp_wy <- function(a, b, cols, label, tol = 1e-9) {
  x <- merge(as.data.table(a)[, c("wallet", "yr", cols), with = FALSE], as.data.table(b)[, c("wallet", "yr", cols), with = FALSE], by = c("wallet", "yr"), all = TRUE, suffixes = c(".a", ".b"))
  sc <- wscale(rbind(as.data.table(a)[, .(wallet, eligible, anomalous)], as.data.table(b)[, .(wallet, eligible, anomalous)])[, .(wallet, yr = 0L, eligible, anomalous)])[x$wallet]
  worst <- 0; wc <- ""; nv <- 0L
  for (k in cols) { g <- abs(ifelse(is.na(x[[paste0(k, ".a")]]), 0, x[[paste0(k, ".a")]]) - ifelse(is.na(x[[paste0(k, ".b")]]), 0, x[[paste0(k, ".b")]])) / sc
    if (max(g) > worst) { worst <- max(g); wc <- k }; nv <- nv + sum(g > tol) }
  gate(R, label, nv == 0L, sprintf("%d wallet-years, %d columns | %d cells over %.0e of the wallet's inflow | worst %.3g in %s", nrow(x), length(cols), nv, tol, worst, wc))
}
wy_cols <- c("eligible", "atomic", "same_tx", "matched", "still_held", "anomalous", numc)
cmp_wy(AB$WY, AC$WY, wy_cols, "agg_wallet_year = the certified cells")
cmp_cells <- function(a, b, keys, vals, label, sc, tol = 1e-9) {
  x <- merge(as.data.table(a)[, c(keys, vals), with = FALSE], as.data.table(b)[, c(keys, vals), with = FALSE], by = keys, all = TRUE, suffixes = c(".a", ".b"))
  s <- sc[x$wallet]; worst <- 0; nv <- 0L; wc <- ""
  for (k in vals) { g <- abs(ifelse(is.na(x[[paste0(k, ".a")]]), 0, x[[paste0(k, ".a")]]) - ifelse(is.na(x[[paste0(k, ".b")]]), 0, x[[paste0(k, ".b")]])) / s
    if (max(g) > worst) { worst <- max(g); wc <- k }; nv <- nv + sum(g > tol) }
  gate(R, label, nv == 0L, sprintf("%s cells | %d values over %.0e of the wallet's inflow | worst %.3g in %s", format(nrow(x), big.mark = ","), nv, tol, worst, wc))
}
sc0 <- wscale(AC$WY)
cmp_cells(AB$E, AC$E, c("wallet", "symbol", "week"), c("W", "S1", "S2"), "agg_exit = the certified cells", sc0)
cmp_cells(AB$C, AC$C, c("wallet", "symbol", "week", "cbin"), "V", "agg_cens = the certified cells", sc0)
FB <- fit_one(AB)
gate(R, "FIFO_BASE fit converges", FB$f$ok, FB$f$why)
cc <- ref$full$main$coef; gap <- max(abs(FB$f$coef[names(cc)] - cc), na.rm = TRUE)
gate(R, "coefficients reproduce to 1e-7", identical(is.na(FB$f$coef[names(cc)]), is.na(cc)) && gap < 1e-7, sprintf("worst %.3g over %d coefficients", gap, length(cc)))
gate(R, "sigma reproduces to 1e-7", abs(FB$f$sigma - ref$full$main$sigma) < 1e-7, sprintf("%.10f vs %.10f", FB$f$sigma, ref$full$main$sigma))
shares <- function(WY, keep = NULL) {
  d <- as.data.table(WY); d[, role := { r <- unname(roles[wallet]); r[is.na(r)] <- "Unidentified"; r }]
  if (!is.null(keep)) d <- d[keep(wallet)]
  cols <- c("eligible", "atomic", "same_tx", "matched", "still_held", "anomalous", numc)
  by_role <- d[, c(list(wallets = uniqueN(wallet[eligible + anomalous > 0])), lapply(.SD, sum)), by = .(group = role), .SDcols = cols]
  all <- d[, c(list(group = "ALL", wallets = uniqueN(wallet[eligible + anomalous > 0])), lapply(.SD, sum)), .SDcols = cols]
  x <- rbind(all, by_role); x[, recorded := eligible + anomalous]
  x[, `:=`(same_block_share = atomic / recorded, same_tx_share = same_tx / recorded, h1_share = get("num_3600") / recorded, h24_share = get("num_86400") / recorded,
           d7_share = get("num_604800") / recorded, held_share = still_held / recorded, anomalous_share = anomalous / recorded, positive_departure_share = (matched - atomic) / recorded,
           same_block_of_eligible = atomic / eligible)]
  as.data.frame(x)
}
S0 <- shares(AB$WY); ga <- function(tb, g, k) tb[[k]][tb$group == g]
Wsum <- utils::read.csv(env_req("WALLET_SUMMARY"), stringsAsFactors = FALSE, colClasses = c(wallet = "character")); Wsum$wallet <- tolower(Wsum$wallet)
Wsum <- Wsum[is.finite(Wsum$sc_in_total) & Wsum$sc_in_total > 0, ]; top5 <- utils::head(Wsum$wallet[order(-Wsum$sc_in_total)], 5L)
notop <- function(w) !(w %in% top5)
T0 <- shares(AB$WY, notop)
say(R, "top five: %s", paste(top5, collapse = " "))
TC <- utils::read.csv(env_req("TOP5_CSV"), stringsAsFactors = FALSE)
gate(R, "top-five-excluded 7 d share reproduces the certified file", abs(ga(T0, "ALL", "d7_share") - TC$share_out_7d[2]) < 1e-9, sprintf("%.10f vs %.10f", ga(T0, "ALL", "d7_share"), TC$share_out_7d[2]))
if (PRINTED) {
  pv <- function(label, got, want, half) gate(R, sprintf("printed %s %s", label, format(want)), abs(got - want) <= half, sprintf("got %.5f", got))
  pv("same block %", 100 * ga(S0, "ALL", "same_block_share"), 31.3, 0.05)
  pv("non-instantaneous %", 100 * ga(S0, "ALL", "positive_departure_share"), 67.6, 0.05)
  pv("within 24 h %", 100 * ga(S0, "ALL", "h24_share"), 68.4, 0.05)
  pv("within 7 d %", 100 * ga(S0, "ALL", "d7_share"), 90.3, 0.05)
  pv("all inflow $bn", ga(S0, "ALL", "recorded") / 1e9, 5768.4, 0.05)
  pv("held %", 100 * ga(S0, "ALL", "held_share"), 1.0, 0.05)
  pv("excluded %", 100 * ga(S0, "ALL", "anomalous_share"), 0.2, 0.05)
  pv("market maker 7 d %", 100 * ga(S0, "Market maker", "d7_share"), 99.9, 0.05)
  pv("exchange 7 d %", 100 * ga(S0, "Centralized exchange", "d7_share"), 85, 0.5)
  pv("top-five-excluded 7 d %", 100 * ga(T0, "ALL", "d7_share"), 96, 0.5)
  pv("DeFi same block % (on eligible inflow)", 100 * ga(S0, "DeFi protocol", "same_block_of_eligible"), 93, 0.5)
  pv("bridge same block %", 100 * ga(S0, "Bridge", "same_block_share"), 33, 0.5)
  pv("DeFi median ratio", exp(FB$f$coef[["role:DeFi protocol"]]), 16.8, 0.05)
  pv("bridge median ratio", exp(FB$f$coef[["role:Bridge"]]), 36.5, 0.05)
}
say(R, "GATE 1 complete: the baseline is reproduced. Alternatives are read only from here on.")
flush_report(R)

# ===== GATE 12: V26 =========================================================================================================================
say(R, ""); say(R, "=== GATE 12: the engine's V26 against the certified v26 collect ===")
if (HAS_V26) {
AV <- load_cert(env_req("V26_AGG")); AVe <- load_stack("V26"); rv <- readRDS(env_req("V26_BOOT"))
cmp_wy(AVe$WY, AV$WY, setdiff(wy_cols, "same_tx"), "V26 engine = certified v26 wallet-years (dollars; not the same_tx flag)")
Fv <- fit_one(AV, tokens = rv$tokens, sp4 = rv$sp4, sp3 = rv$sp3, role_levels = rv$roles)
cv <- rv$full$main$coef; gv <- max(abs(Fv$f$coef[names(cv)] - cv), na.rm = TRUE)
gate(R, "certified v26 aggregates on v26's own basis reproduce v26's coefficients", Fv$f$ok && gv < 1e-7, sprintf("worst %.3g", gv))
} else say(R, "not applicable on this arm: no v26-style collect exists on these events. The V26 rule is read from the engine; its code path is gated on the certified arm only.")

# ===== the rules ==========================================================================================================================
load_rule <- function(code) if (RULES$kind[RULES$code == code] == "prop") load_prop(code) else if (code == "V26" && HAS_V26) AV else load_stack(code)
A_all <- list(); for (code in RULES$code) A_all[[code]] <- if (code == "FIFO_BASE") AB else load_rule(code)
# per-pair class totals, from the piece gates
Pst <- fr_num(file.path(OUT, "gates", "pair_table_stack_rules.csv"))
Ppr <- fr_num(file.path(OUT, "gates", "pair_table_prop_rules.csv"))
acct_of <- function(code) if (code %in% Ppr$rule) Ppr[rule == code, .(unfunded = sum(unfunded), stock_drawn = sum(stock_matched), stock_held = sum(stock_held), outflow = sum(outflow))] else
  Pst[rule == code, .(unfunded = sum(unfunded), stock_drawn = sum(stock_matched), stock_held = sum(stock_held), outflow = sum(outflow))]

# gate 5, on the tables this report prints: denominators identical across rules, wallet-year by wallet-year
for (code in setdiff(RULES$code, "FIFO_BASE")) {
  x <- merge(as.data.table(AB$WY)[, .(wallet, yr, a = eligible + anomalous)], as.data.table(A_all[[code]]$WY)[, .(wallet, yr, b = eligible + anomalous)], by = c("wallet", "yr"), all = TRUE)
  x[is.na(a), a := 0]; x[is.na(b), b := 0]; g <- abs(x$a - x$b) / pmax(wscale(AB$WY)[x$wallet], 1)
  gate(R, sprintf("%s: recorded inflow per wallet-year = baseline's", code), max(g) <= 1e-9, sprintf("worst %.3g of the wallet's inflow", max(g)))
}

SH <- list(); TF <- list()
for (code in RULES$code) { a <- A_all[[code]]; s <- shares(a$WY); s$rule <- code; SH[[code]] <- s; t <- shares(a$WY, notop); t <- t[t$group == "ALL", ]; t$rule <- code; TF[[code]] <- t }
SHA <- rbindlist(SH); TFA <- rbindlist(TF)
meta <- as.data.table(RULES)[, .(rule = code, stage, group_of_rule = group, order, priority, stock, choices_changed)]
mk_tab <- function(d) {
  x <- merge(d, meta, by = "rule", sort = FALSE)
  b <- d[d$rule == "FIFO_BASE", ]
  for (k in c("same_block_share", "h1_share", "h24_share", "d7_share")) x[[paste0("diff_", sub("_share", "", k), "_pp")]] <- 100 * (x[[k]] - b[[k]][match(x$group, b$group)])
  x
}
TAB <- mk_tab(SHA); TAB[, `:=`(unfunded_usd_rule = NA_real_)]
for (code in RULES$code) { ac <- acct_of(code); TAB[rule == code & group == "ALL", `:=`(unfunded_usd_rule = ac$unfunded, stock_drawn_usd = ac$stock_drawn, stock_held_usd = ac$stock_held, outflow_usd = ac$outflow)] }
keepc <- c("rule", "stage", "group_of_rule", "order", "priority", "stock", "choices_changed", "group", "wallets", "recorded", "atomic", "same_tx", "matched", "still_held", "anomalous",
           "same_block_share", "same_tx_share", "h1_share", "h24_share", "d7_share", "positive_departure_share", "held_share", "anomalous_share", "same_block_of_eligible",
           "diff_same_block_pp", "diff_h1_pp", "diff_h24_pp", "diff_d7_pp")
hdr <- c("denominator: recorded = all recorded in-window inflow in the group, USD; every share divides by it unless named otherwise. Anomalous and unmatched inflow stay in it.",
         "same_block_of_eligible divides by eligible inflow (recorded less anomalous), the base of the printed 93% and of tab:holding_summary's 'instantaneous' only where stated.",
         "units: USD for dollar columns; shares are fractions; diff_*_pp is the rule minus FIFO_BASE in percentage points, a point difference with no interval.",
         if (HAS_V26) "no FIFO interval applies to any alternative. V26 is the certified older collect, read and not rerun; it differs from OLDER in its deficit rule." else
           "no FIFO interval applies to any alternative. This is the corrected arm: comparison only, nothing adopted. V26 here is the engine's run of that rule; it differs from OLDER in its deficit rule.")
write_csv_doc(as.data.frame(TAB[group == "ALL", ..keepc]), file.path(RES, "comparison_pooled.csv"), hdr)
write_csv_doc(as.data.frame(TAB[, ..keepc]), file.path(RES, "comparison_by_role.csv"), hdr)
TFT <- mk_tab(TFA)
write_csv_doc(as.data.frame(TFT[, .(rule, stage, wallets, recorded, same_block_share, h1_share, h24_share, d7_share, held_share, diff_same_block_pp, diff_h24_pp, diff_d7_pp)]), file.path(RES, "comparison_top5_excluded.csv"),
              c(sprintf("the five largest recipients removed, the same five under every rule: %s", paste(top5, collapse = " ")), "denominator: all recorded in-window inflow of the remaining wallets, USD", "units: shares are fractions; diff_*_pp in percentage points, rule minus FIFO_BASE"))
ac_all <- rbindlist(lapply(RULES$code, function(cd) cbind(rule = cd, acct_of(cd))))
write_csv_doc(as.data.frame(merge(TAB[group == "ALL", .(rule, recorded, atomic, same_tx, matched, still_held, anomalous)], ac_all, by = "rule", sort = FALSE)), file.path(RES, "dollars_by_class.csv"),
              c("pooled dollars by class, USD. matched and still_held exclude the opening stock. recorded = matched + still_held + anomalous.", "outflow = matched + anomalous + unfunded + stock_drawn.", "V26's anomalous is its own deficit rule's."))

# ===== duration summaries ===================================================================================================================
G <- make_grid(PLAN); y_edges <- PLAN$y_lo + (0:G$M) * G$w
dbWriteTable(con, "role_tbl", data.frame(wallet = names(roles), role = unname(roles), stringsAsFactors = FALSE), overwrite = TRUE, temporary = TRUE)
piece_hist <- function(code) {
  x <- dbGetQuery(con, sprintf("
    SELECT COALESCE(r.role, 'Unidentified') AS role, CAST(CEIL((ln(p.dwell_sec / 3600.0) - %.17g) / %.17g) AS INTEGER) AS bin, SUM(p.amount) AS usd, SUM(p.amount * p.dwell_sec) AS expo
    FROM read_parquet('%s/pieces/%s/chunk_*.parquet') p LEFT JOIN role_tbl r USING (wallet)
    WHERE p.class = 'matched' AND NOT p.is_initial AND p.dwell_sec > 0 GROUP BY 1, 2", G$y_lo, G$w, q(SCR), code))
  x
}
quant_h <- function(h, p) {         # the p quantile, in hours, of mass h on the log-hour bins; linear in log time inside a bin
  tot <- sum(h); if (tot <= 0) return(rep(NA_real_, length(p))); cs <- cumsum(h)
  vapply(p, function(q) { i <- which(cs >= q * tot)[1]; prev <- if (i > 1L) cs[i - 1L] else 0; exp(y_edges[i] + G$w * (q * tot - prev) / h[i]) }, 0)
}
DS <- list()
for (code in RULES$code) {
  S <- SH[[code]]
  if (RULES$kind[RULES$code == code] == "prop") {
    fs <- list.files(file.path(OUT, "prop", code), "_hist[.]csv$", full.names = TRUE)
    hh <- Reduce(`+`, lapply(fs, function(f) { z <- fread(f); m <- as.matrix(z[, -1]); rownames(m) <- z$role; m[PLAN$roles, , drop = FALSE] }))
    mean_pos <- function(g) { h <- if (g == "ALL") colSums(hh) else hh[g, ]; sum(h * exp(G$ym)) / sum(h) }
    get_h <- function(g) if (g == "ALL") colSums(hh) else hh[g, ]
    method <- "binned at w = 0.02: mean from bin midpoints"
  } else {
    x <- piece_hist(code)
    get_h <- function(g) { d <- if (g == "ALL") x else x[x$role == g, ]; h <- numeric(G$M); a <- rowsum(d$usd, d$bin); h[as.integer(rownames(a))] <- a[, 1]; h }
    mean_pos <- function(g) { d <- if (g == "ALL") x else x[x$role == g, ]; sum(d$expo) / sum(d$usd) / 3600 }
    method <- "pieces: quantiles on the 2% log-hour grid, mean exact"
  }
  for (g in S$group) {
    h <- get_h(g); s <- S[S$group == g, ]; qq <- quant_h(h, c(.25, .5, .75, .9))
    target <- function(frac_of) { tgt <- 0.5 * frac_of; if (tgt <= s$atomic) return(0); i <- tgt - s$atomic; if (i > sum(h)) return(NA_real_); quant_h(h, i / sum(h)) }
    DS[[paste(code, g)]] <- data.frame(rule = code, group = g, p25_positive_hours = qq[1], p50_positive_hours = qq[2], p75_positive_hours = qq[3], p90_positive_hours = qq[4],
      median_over_matched_hours = target(s$matched), median_over_all_inflow_hours = target(s$recorded), mean_positive_hours = mean_pos(g), positive_exit_usd = sum(h),
      method = method, stringsAsFactors = FALSE)
  }
}
DST <- rbindlist(DS)
write_csv_doc(as.data.frame(DST), file.path(RES, "duration_summaries.csv"),
  c("dollar-weighted durations in hours. positive = matched non-stock pieces with duration above zero. Censored pieces are not in these quantiles.", "median_over_matched counts same-block pieces as zero, over matched dollars; median_over_all_inflow is the h at which the 'share by h' of all recorded inflow reaches 0.5, NA if it never does.",
    "resolution: quantiles to about 2% (log-hour bins of 0.02). Fractional proportional pieces are bookkeeping amounts."))
cert_med <- ga(S0, "ALL", "matched"); m0 <- DST$median_over_matched_hours[DST$rule == "FIFO_BASE" & DST$group == "ALL"]
if (PRINTED) gate(R, "FIFO_BASE median over matched is the certified aw-median 7.6368 h, within the 2% grid", abs(log(m0 / 7.6368)) <= 0.02, sprintf("got %.4f h", m0))

# ===== the point refits =====================================================================================================================
say(R, ""); say(R, "=== the lognormal AFT, one point refit per rule: same categories, token levels, frozen spline basis, dollar weights, censoring. No interval. ===")
FITS <- list(FIFO_BASE = FB); DG <- list(); rr <- paste0("role:", setdiff(ref$roles, REF_ROLE))
xref_med <- function(F) exp(drop(ref_rows(F$S, ref$ref_week) %*% ifelse(is.na(F$f$coef), 0, F$f$coef)))
for (code in RULES$code) {
  t0 <- Sys.time()
  F1 <- if (code == "FIFO_BASE") FB else fit_one(A_all[[code]])
  F2 <- fit_one(A_all[[code]], start = FB$f)
  ok <- isTRUE(F1$f$ok) && isTRUE(F2$f$ok)
  gr <- max(abs(F1$f$coef[rr] - F2$f$coef[rr]), na.rm = TRUE); ga2 <- max(abs(F1$f$coef - F2$f$coef), na.rm = TRUE)
  gate(R, sprintf("%s: converges from both starts, role coefficients within 1e-6", code), ok && gr < 1e-6 && abs(F1$f$sigma - F2$f$sigma) < 1e-6,
       sprintf("%s | role gap %.3g | any coefficient %.3g | sigma %.6f | max grad %.2g", if (ok) "both ok" else paste(F1$f$why, "//", F2$f$why), gr, ga2, F1$f$sigma, F1$f$max_grad), hard = FALSE)
  FITS[[code]] <- F1
  ex <- sum(F1$T$Ea[, "W"]); ce <- sum(F1$T$Ca[, "V"]); asd <- sum(F1$T$Ca[F1$S$cc$cell[F1$T$ccell] %in% F1$f$screen$drop_cells, "V"])
  DG[[code]] <- data.frame(rule = code, converged = F1$f$ok, converged_second_start = F2$f$ok, max_gradient = F1$f$max_grad, sigma = F1$f$sigma, reference_median_hours = xref_med(F1),
    positive_exit_usd = ex, censored_usd = ce, censored_set_aside_usd = asd, dropped = paste(F1$f$dropped, collapse = ";"), censored_only = paste(F1$f$screen$cens_only, collapse = ";"),
    aliased = paste(F1$f$screen$aliased, collapse = ";"), max_role_gap_between_starts = gr, max_any_gap_between_starts = ga2, seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")), stringsAsFactors = FALSE)
}
DGT <- rbindlist(DG)
write_csv_doc(as.data.frame(DGT), file.path(RES, "aft_fit_diagnostics.csv"), c("one point fit per rule; weights normalised to sum 1 inside the optimiser", "units: USD, hours, seconds. Log-likelihoods are not compared across rules: the pieces differ."))
RRT <- rbindlist(lapply(RULES$code, function(cd) { f <- FITS[[cd]]$f; b <- FB$f
  data.frame(rule = cd, stage = RULES$stage[RULES$code == cd], role = sub("^role:", "", rr), beta = unname(f$coef[rr]), median_ratio = exp(unname(f$coef[rr])), beta_minus_baseline = unname(f$coef[rr] - b$coef[rr]),
             ratio_of_ratios_to_baseline = exp(unname(f$coef[rr] - b$coef[rr])), stringsAsFactors = FALSE) }))
write_csv_doc(as.data.frame(RRT), file.path(RES, "aft_role_ratios.csv"),
  c("fitted median ratio of positive holding time against Unidentified, exp(beta), lognormal AFT, dollar weights, right-censored at 2025-01-01", "frozen basis: token levels and sp4 knots of the certified fit. POINT ESTIMATES ONLY: the certified FIFO intervals do not apply to any alternative or to a difference.", "units: ratios, log scale for beta"))
AC2 <- rbindlist(lapply(RULES$code, function(cd) { f <- FITS[[cd]]$f; data.frame(rule = cd, term = c(names(f$coef), "sigma"), value = c(unname(f$coef), f$sigma), stringsAsFactors = FALSE) }))
write_csv_doc(as.data.frame(AC2), file.path(RES, "aft_all_coefficients.csv"), c("every coefficient of every point fit, log hours; NA = a column the rule's data could not identify", "no intervals"))
# the proportional fits at twice the bin width
BW <- rbindlist(lapply(RULES$code[RULES$kind == "prop"], function(cd) { Fc <- fit_one(load_prop(cd, coarse = TRUE)); f <- FITS[[cd]]$f
  gate(R, sprintf("%s at w = 0.04 converges", cd), Fc$f$ok, Fc$f$why, hard = FALSE)
  data.frame(rule = cd, term = c(rr, "sigma"), fine = c(unname(f$coef[rr]), f$sigma), coarse = c(unname(Fc$f$coef[rr]), Fc$f$sigma), stringsAsFactors = FALSE) }))
BW$gap <- abs(BW$fine - BW$coarse)
say(R, "bin width: largest change in a role coefficient or sigma, w = 0.04 against w = 0.02: %.3g", max(BW$gap))
write_csv_doc(as.data.frame(BW), file.path(RES, "aft_bin_width_check.csv"), c("proportional rules: role coefficients and sigma at exit-moment bin widths 0.02 (fine) and 0.04 (coarse), log hours", "gap = |fine - coarse|: the empirical size of the binning error"))

# ===== Stage 0 ==============================================================================================================================
fsv <- sort(list.files(file.path(OUT, "audit"), "_vintage[.]csv$", full.names = TRUE)); fsb <- sort(list.files(file.path(OUT, "audit"), "_blocks[.]csv$", full.names = TRUE))
AV0 <- rbindlist(lapply(fsv, fr_num)); AB0 <- rbindlist(lapply(fsb, fr_num))
rlab <- function(w) { r <- unname(roles[w]); r[is.na(r)] <- "Unidentified"; r }
AV0[, role := rlab(wallet)]; AB0[, role := rlab(wallet)]
vn <- setdiff(names(AV0), c("wallet", "symbol", "role")); bn <- setdiff(names(AB0), c("wallet", "symbol", "role"))
Vr <- rbind(AV0[, c(list(group = "ALL"), lapply(.SD, sum)), .SDcols = vn], AV0[, lapply(.SD, sum), by = .(group = role), .SDcols = vn])
Br <- rbind(AB0[, c(list(group = "ALL"), lapply(.SD, sum)), .SDcols = bn], AB0[, lapply(.SD, sum), by = .(group = role), .SDcols = bn])
Vr[, `:=`(funded_by_later_or_never = R_total - R_inventory, share_of_R_inventory = R_inventory / R_total, E_ledger_share_of_R = E_ledger_f1 / R_total, E_state_share_of_R = E_state_f1 / R_total, E_partial_share_of_R = E_partial_f1 / R_total,
          E_ledger_share_f2 = E_ledger_f2 / R_total, E_state_share_f2 = E_state_f2 / R_total, E_partial_share_f2 = E_partial_f2 / R_total)]
write_csv_doc(as.data.frame(Vr), file.path(RES, "s0_vintage_audit.csv"),
  c("residual outflow: the blocks' net outflow after same-tx and same-block pairing, full cohort, USD. denominator of every *_share_of_R and *_share_f2: R_total, the group's residual outflow.",
    "R_inventory: the part inventory funds. E_ledger: >= 2 ledger-feasible vintages (rule-free). E_state: >= 2 lots in the FIFO state. E_partial: >= 2 lots and outflow below inventory, so the allocation is not forced. E_stock: E_state where the opening stock is one of the lots.",
    "f1: vintages counted above $1. f2: above $1e-6. n_*: counts of block net outflows, which move with the floor."))
Br[, `:=`(O_share_of_paired = usd_O / usd_paired, Otx_share_of_paired = usd_Otx / usd_paired, older_share_of_paired = usd_paired_older_f1 / usd_paired, covers_share_of_paired = usd_older_covers_f1 / usd_paired,
          paired_share_of_inflow = usd_paired / usd_inflow, older_paired_share_of_inflow = usd_paired_older_f1 / usd_inflow, O_share_of_inflow = usd_O / usd_inflow, Otx_share_of_inflow = usd_Otx / usd_inflow)]
write_csv_doc(as.data.frame(Br), file.path(RES, "s0_paired_blocks.csv"),
  c("wallet-token blocks with inflow and outflow, full cohort, USD. usd_paired = sum min(r, s), the certified same-block dollars; usd_tx and usd_cross are its same-tx and cross-tx parts.",
    "paired_older: the block opens with older inventory K above the floor (f1 $1, f2 $1e-6). older_covers: and K >= the block's outflow, so older-first assigns the block no zero-duration dollar.",
    "usd_O = sum min(r, (s-K)+): zero-duration dollars surviving older-first. usd_Otx: the same with same-tx pairing kept. denominators as named: usd_paired or usd_inflow."))
ww <- merge(AV0[, .(R_total = sum(R_total), E_state_f1 = sum(E_state_f1), E_partial_f1 = sum(E_partial_f1), E_ledger_f1 = sum(E_ledger_f1)), by = wallet],
            AB0[, .(inflow = sum(usd_inflow), usd_paired = sum(usd_paired), usd_tx = sum(usd_tx), usd_cross = sum(usd_cross), usd_paired_older_f1 = sum(usd_paired_older_f1), usd_older_covers_f1 = sum(usd_older_covers_f1), usd_O = sum(usd_O)), by = wallet], by = "wallet")
ww[, `:=`(role = rlab(wallet), name_tag = { z <- unname(tags[wallet]); z[is.na(z)] <- ""; z })]
tw <- function(k) { o <- ww[order(-get(k))][seq_len(min(20L, nrow(ww)))]; o[, `:=`(ranked_on = k, share_of_total = get(k) / sum(ww[[k]]))]; o }
write_csv_doc(as.data.frame(rbind(tw("E_partial_f1"), tw("usd_paired_older_f1"))), file.path(RES, "s0_top_wallets.csv"),
  c("the top 20 wallets by non-forced residual outflow (E_partial_f1) and by paired dollars in blocks with older inventory (usd_paired_older_f1), full cohort, USD", "share_of_total: of the full cohort's total of the ranking column. Name tags come from wallet_roles.csv; they describe an address, not an observed token lineage."))

# realised reassignment, FIFO against LIFO, chunk by chunk
chunks <- sub("[.]parquet$", "", basename(sort(list.files(file.path(SCR, "pieces", "FIFO_BASE"), "[.]parquet$"))))
MV <- rbindlist(lapply(chunks, function(tg) dbGetQuery(con, sprintf("
  WITH a AS (SELECT wallet, symbol, in_ts, out_ts, SUM(amount) AS x FROM read_parquet('%1$s/pieces/FIFO_BASE/%2$s.parquet') WHERE class = 'matched' AND NOT is_initial AND NOT COALESCE(same_block, FALSE) GROUP BY 1, 2, 3, 4),
       b AS (SELECT wallet, symbol, in_ts, out_ts, SUM(amount) AS x FROM read_parquet('%1$s/pieces/LIFO_S1/%2$s.parquet') WHERE class = 'matched' AND NOT is_initial AND NOT COALESCE(same_block, FALSE) GROUP BY 1, 2, 3, 4)
  SELECT COALESCE(a.wallet, b.wallet) AS wallet, SUM(ABS(COALESCE(a.x, 0) - COALESCE(b.x, 0))) / 2 AS moved, SUM(COALESCE(a.x, 0)) AS fifo_positive, SUM(COALESCE(b.x, 0)) AS lifo_positive
  FROM a FULL OUTER JOIN b ON a.wallet = b.wallet AND a.symbol = b.symbol AND a.in_ts = b.in_ts AND a.out_ts = b.out_ts GROUP BY 1", q(SCR), tg))))
MV[, role := rlab(wallet)]
Mr <- rbind(MV[, .(group = "ALL", moved = sum(moved), fifo_positive = sum(fifo_positive), lifo_positive = sum(lifo_positive))], MV[, .(moved = sum(moved), fifo_positive = sum(fifo_positive), lifo_positive = sum(lifo_positive)), by = .(group = role)])
Mr[, share_moved := moved / fifo_positive]
write_csv_doc(as.data.frame(Mr), file.path(RES, "s1_fifo_lifo_reassignment.csv"), c("positive-duration matched dollars assigned to a different (inflow block, outflow block) under LIFO_S1 than under FIFO_BASE: half the summed absolute difference, full cohort, USD", "denominator of share_moved: FIFO_BASE's positive-duration matched dollars"))

# ===== the claims, under the rule fixed in the plan =========================================================================================
val <- function(code, g, k) TAB[[k]][TAB$rule == code & TAB$group == g]
ratio <- function(code, role) exp(FITS[[code]]$f$coef[[paste0("role:", role)]])
vt5 <- function(code, k) TFT[[k]][TFT$rule == code]
QS <- list(
  list(claim = "C2", q = "pooled share within 7 days (principal)", f = function(cd) val(cd, "ALL", "d7_share"), type = "share", printed = "90.3%"),
  list(claim = "C2", q = "pooled share within 24 h", f = function(cd) val(cd, "ALL", "h24_share"), type = "share", printed = "68.4%"),
  list(claim = "C2", q = "pooled same-block share", f = function(cd) val(cd, "ALL", "same_block_share"), type = "share", printed = "31.3%"),
  list(claim = "C2", q = "market maker within 7 days", f = function(cd) val(cd, "Market maker", "d7_share"), type = "share", printed = "99.9%"),
  list(claim = "C2", q = "exchange within 7 days", f = function(cd) val(cd, "Centralized exchange", "d7_share"), type = "share", printed = "85%"),
  list(claim = "C3", q = "top-five-excluded within 7 days", f = function(cd) vt5(cd, "d7_share"), type = "share", printed = "96%"),
  list(claim = "C6", q = "DeFi same-block share of eligible inflow", f = function(cd) val(cd, "DeFi protocol", "same_block_of_eligible"), type = "share", printed = "93%"),
  list(claim = "C6", q = "bridge same-block share", f = function(cd) val(cd, "Bridge", "same_block_share"), type = "share", printed = "33%"),
  list(claim = "C6", q = "DeFi median ratio against Unidentified", f = function(cd) ratio(cd, "DeFi protocol"), type = "ratio", printed = "16.8"),
  list(claim = "C6", q = "bridge median ratio against Unidentified", f = function(cd) ratio(cd, "Bridge"), type = "ratio", printed = "36.5"))
grp <- function(g) RULES$code[RULES$group == g]
CL <- rbindlist(lapply(QS, function(Q) {
  v <- vapply(RULES$code, Q$f, 0); b <- v[["FIFO_BASE"]]
  d <- if (Q$type == "share") 100 * (v - b) else abs(log(v / b))
  mg <- if (Q$type == "share") PLAN$margin_pp else log(PLAN$margin_ratio)
  rg <- max(abs(d[grp("residual")])); bg <- max(abs(d[grp("block")]))
  fixed_res <- Q$q %in% c("pooled same-block share", "DeFi same-block share of eligible inflow", "bridge same-block share")
  lab <- c(if (fixed_res) "fixed by construction under residual order" else if (rg > mg) "conditional on residual order" else "small across the checked residual orders",
           if (bg > mg) "conditional on block priority" else "small across the checked block rules")
  data.frame(claim = Q$claim, quantity = Q$q, printed = Q$printed, t(setNames(round(v, 6), RULES$code)), max_abs_change_residual_rules = rg, max_abs_change_block_rules = bg,
             change_unit = if (Q$type == "share") "percentage points" else "absolute log ratio", margin = mg, label_residual = lab[1], label_block = lab[2], stringsAsFactors = FALSE, check.names = FALSE)
}))
write_csv_doc(as.data.frame(CL), file.path(RES, "claims_table.csv"),
  c("each claim's quantity under every rule, and its label under the rule fixed in the plan (t03_plan.R section 8)", "shares are fractions of the base named in the quantity; ratios are fitted point estimates. Working margins: 2 percentage points; factor 1.2 (0.1823 on the log scale).",
    "the labels name the size of a point difference. They are not equivalence tests. V26 is a comparator and enters no label."))
QL <- rbindlist(lapply(RULES$code, function(cd) data.frame(rule = cd, majority_within_7d = val(cd, "ALL", "d7_share") > .5, majority_within_24h = val(cd, "ALL", "h24_share") > .5,
  top5_excluded_7d_above_half = vt5(cd, "d7_share") > .5, defi_ratio_above_1 = ratio(cd, "DeFi protocol") > 1, bridge_ratio_above_1 = ratio(cd, "Bridge") > 1,
  defi_same_block_above_half = val(cd, "DeFi protocol", "same_block_share") > .5, stringsAsFactors = FALSE)))
write_csv_doc(as.data.frame(QL), file.path(RES, "qualitative_checks.csv"), c("the qualitative statements fixed in the plan, point values under each rule", "shares on all recorded inflow; ratios fitted, no interval"))

say(R, ""); say(R, "%d gate(s), %d failed", R$n, R$bad)
flush_report(R)
paths <- list.files(RES, full.names = TRUE)
write.csv(data.frame(file = basename(paths), md5 = unname(tools::md5sum(paths))), file.path(RES, "output_manifest.csv"), row.names = FALSE)
if (R$bad > 0L) { cat("MERGE FINISHED WITH FAILED GATES: read", R$path, "\n"); quit(save = "no", status = 2) }
cat("MERGE PASSED\n")
