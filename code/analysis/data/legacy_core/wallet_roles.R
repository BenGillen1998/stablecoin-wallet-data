#!/usr/bin/env Rscript
# ============================================================
# wallet_roles.R -- classify the top-1000 most-active wallets by economic
# role (advisor memo, work item 1): centralized exchange / bridge /
# market maker / DeFi protocol / token contract / unidentified,
# using PUBLIC labeling sources.
#
#   Rscript wallet_roles.R
#
# Needs internet (raw.githubusercontent.com). Run locally or on the HPC
# (login node, or sbatch job_wallet_roles.sh -- GitHub downloads have
# worked from compute nodes before, cf. new_walking's label downloads).
#
# Sources (each one warn-and-continue on failure, per-source counts printed):
#   1. brianleect/etherscan-labels combined ACCOUNT labels (Etherscan tag dump;
#      the mirror already used by new_walking in June 2026)
#   2. brianleect/etherscan-labels combined TOKEN labels (ERC-20 contracts)
#   3. dawsbot/eth-labels accounts CSV (newer Etherscan scrape; path may move)
# Downloads are cached in OUT_DIR/label_cache/ (FORCE_REFRESH=1 re-pulls),
# so the role-mapping rules below can be tinkered with offline.
#
# Role assignment (decision tree, see assign_role()):
#   token contract + DeFi-protocol slug  -> defi        (e.g. Uniswap LP pools)
#   token contract                       -> token_contract (WETH, USDC, ...)
#   'bridge' slug / bridge name          -> bridge
#   exchange slugs / CEX entity names    -> cex
#   trading-firm / MEV-bot labels        -> market_maker
#   L2 / bridge-entity slugs             -> bridge
#   DeFi slugs / protocol names          -> defi
#   any other Etherscan tag              -> other_labeled
#   nothing                              -> unidentified
# memo_group collapses these to the memo's buckets (token_contract counts as
# "DeFi protocol"). Every row keeps the raw labels + which rule fired, so the
# mapping can be audited and refined by hand.
#
# Env (all optional):
#   WALLET_INFO_RDS  path to 1000_most_active_wallets_basic_info.rds
#                    (default: tries ~/Downloads, <USER_ROOT>/Downloads,
#                     then $MAW_DIR on the HPC)
#   PANEL_RDS        joint_model_data.rds, for in_model_panel / n_episodes
#                    (default: ../joint_freq_simple_results/joint_model_data.rds,
#                     then ./joint_model_data.rds; skipped with a warning if absent)
#   OUT_DIR          where to write outputs (default: .)
#   FORCE_REFRESH    1 = re-download label sources even if cached
#
# Outputs (in OUT_DIR):
#   wallet_roles.csv                per-wallet: role, memo_group, name_tag,
#                                   labels, matched_rule, sources, rank,
#                                   tx_total, eth_total, in_model_panel, n_episodes
#   wallet_roles_summary.csv        counts + activity shares by memo_group & role
#   wallet_roles_unidentified_top.csv  top unidentified wallets by tx_total
#                                   (the memo's "large unidentified wallets",
#                                    candidates for hand-labeling)
#   label_cache/                    raw downloaded source files
# ============================================================

if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop("wallet_roles.R needs the 'jsonlite' package: install.packages('jsonlite')")
}

`%||%` <- function(a, b) if (is.null(a) || !nzchar(a)) b else a
stamp <- function(msg) cat(sprintf("[%s] %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), msg))
stamp("wallet_roles.R starting")

out_dir   <- Sys.getenv("OUT_DIR") %||% "."
cache_dir <- file.path(out_dir, "label_cache")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

# ---------------- wallet list (the panel's top-1000) ----------------
# NOTE: do NOT use Downloads/1000_wallet_list.csv -- its address column was
# saved as numerics in scientific notation and is unusable. basic_info has
# the real addresses plus tx_total/wei_total/rank.
maw_dir <- Sys.getenv("MAW_DIR") %||%
  file.path(Sys.getenv("DATA_ROOT"), "graph/most_active_wallets")
info_candidates <- c(
  Sys.getenv("WALLET_INFO_RDS"),
  path.expand("~/Downloads/1000_most_active_wallets_basic_info.rds"),
  file.path(Sys.getenv("INPUT_ROOT"), "1000_most_active_wallets_basic_info.rds"),
  file.path(maw_dir, "1000_most_active_wallets_basic_info.rds"))
info_path <- info_candidates[nzchar(info_candidates) & file.exists(info_candidates)][1]
if (is.na(info_path)) {
  stop("1000_most_active_wallets_basic_info.rds not found; set WALLET_INFO_RDS. Tried:\n  ",
       paste(info_candidates[nzchar(info_candidates)], collapse = "\n  "))
}
bi <- readRDS(info_path)
bi$wallet <- tolower(as.character(bi$wallet))
n_bad <- sum(is.na(bi$wallet) | !grepl("^0x[0-9a-f]{40}$", bi$wallet))
if (n_bad > 0) {
  # basic_info carries one NA id (an artifact of the original generator's
  # full outer join) -- the same row the modeling panel dropped (999 vs 1000)
  cat(sprintf("dropping %d non-address wallet id(s) (NA artifact rows)\n", n_bad))
  bi <- bi[!is.na(bi$wallet) & grepl("^0x[0-9a-f]{40}$", bi$wallet), , drop = FALSE]
}
cat(sprintf("wallet list: %s (%d wallets)\n", info_path, nrow(bi)))

# panel membership (joint_model_data.rds wallet levels are "<addr>_ep<N>")
panel_candidates <- c(
  Sys.getenv("PANEL_RDS"),
  file.path("..", "joint_freq_simple_results", "joint_model_data.rds"),
  "joint_model_data.rds")
panel_path <- panel_candidates[nzchar(panel_candidates) & file.exists(panel_candidates)][1]
panel_eps <- NULL
if (!is.na(panel_path)) {
  jm <- readRDS(panel_path)
  eps <- unique(as.character(jm$wallet))
  panel_eps <- as.data.frame(table(addr = tolower(sub("_ep[0-9]+$", "", eps))),
                             stringsAsFactors = FALSE)
  names(panel_eps) <- c("addr", "n_episodes")
  cat(sprintf("panel membership from %s: %d distinct base wallets, %d episodes\n",
              panel_path, nrow(panel_eps), length(eps)))
} else {
  warning("joint_model_data.rds not found (set PANEL_RDS); in_model_panel will be NA")
}

# ---------------- label sources ----------------
fetch <- function(url, dest) {
  expected <- c(combinedAccountLabels.json = "1365a775d69ba4dfbc623f762c4be1f2",
                combinedTokenLabels.json = "6dfe1b706558338efe792acc097fcefa",
                dawsbot_accounts.csv = "d363f68ee6f5b7a05a2213a15041f77f")
  check_snapshot <- function() {
    pin <- unname(expected[basename(dest)])
    if (length(pin) != 1L || is.na(pin) || !identical(unname(tools::md5sum(dest)), pin))
      stop("Label snapshot checksum mismatch: ", basename(dest))
  }
  if (file.exists(dest) && Sys.getenv("FORCE_REFRESH") != "1") {
    check_snapshot(); cat(sprintf("[cache] %s\n", basename(dest))); return(TRUE)
  }
  cat(sprintf("[get  ] %s\n", url))
  ok <- tryCatch({
    utils::download.file(url, dest, quiet = TRUE, mode = "wb",
                         headers = c(`User-Agent` = "Mozilla/5.0"))
    TRUE
  }, error = function(e) { message(sprintf("[warn ] fetch failed: %s", conditionMessage(e))); FALSE },
     warning = function(w) { message(sprintf("[warn ] fetch failed: %s", conditionMessage(w))); FALSE })
  if (!ok && file.exists(dest)) unlink(dest)   # no partial files in the cache
  if (!ok) stop("Required frozen label source unavailable: ", basename(dest))
  check_snapshot()
  ok
}

# try a few branches per repo (dawsbot's default branch is 'v1')
gh_raw <- function(repo, path, branches = NULL) {
  commits <- c(combinedAccountLabels.json = "35bf798c2d9e39e82931994cb559a102c32903e4",
               combinedTokenLabels.json = "2dec0bc51da17dc3f4fa56881cb14b7401c0dd36",
               accounts.csv = "3446e22d803b399aae93945ddbdd474c8d60297b")
  commit <- unname(commits[basename(path)])
  if (length(commit) != 1L || is.na(commit)) stop("Unregistered label source: ", path)
  sprintf("https://raw.githubusercontent.com/%s/%s/%s", repo, commit, path)
}
fetch_first <- function(urls, dest) {
  for (u in urls) if (fetch(u, dest)) return(TRUE)
  FALSE
}

wallets <- bi$wallet
hits <- list()   # per source: data.frame(addr, name, labels ('|'-joined), is_token)

# defensive extractors for the JSON entries (fields can be missing / list-typed)
pick_name <- function(e) {
  for (k in c("name", "nameTag")) {
    v <- e[[k]]
    if (!is.null(v)) {
      v <- as.character(unlist(v))
      v <- v[!is.na(v) & nzchar(v)]
      if (length(v)) return(v[1])
    }
  }
  ""
}
pick_labels <- function(e) {
  v <- as.character(unlist(e$labels))
  paste(v[!is.na(v) & nzchar(v)], collapse = "|")
}

# -- source 1: brianleect combined account labels (addr -> {name, labels:[...]})
acc_file <- file.path(cache_dir, "combinedAccountLabels.json")
if (fetch_first(gh_raw("brianleect/etherscan-labels",
                       "data/etherscan/combined/combinedAccountLabels.json"), acc_file)) {
  j <- jsonlite::fromJSON(acc_file, simplifyVector = FALSE)
  names(j) <- tolower(names(j))
  idx <- match(wallets, names(j))
  found <- which(!is.na(idx))
  hits[["etherscan_accounts"]] <- data.frame(
    addr   = wallets[found],
    name   = vapply(j[idx[found]], pick_name, ""),
    labels = vapply(j[idx[found]], pick_labels, ""),
    is_token = FALSE, stringsAsFactors = FALSE)
  cat(sprintf("[src  ] etherscan_accounts: %d of %d wallets labeled\n",
              length(found), length(wallets)))
}

# -- source 2: brianleect combined token labels (ERC-20 contract addresses)
tok_file <- file.path(cache_dir, "combinedTokenLabels.json")
if (fetch_first(gh_raw("brianleect/etherscan-labels",
                       "data/etherscan/combined/combinedTokenLabels.json"), tok_file)) {
  j <- jsonlite::fromJSON(tok_file, simplifyVector = FALSE)
  names(j) <- tolower(names(j))
  idx <- match(wallets, names(j))
  found <- which(!is.na(idx))
  hits[["etherscan_tokens"]] <- data.frame(
    addr   = wallets[found],
    name   = vapply(j[idx[found]], pick_name, ""),
    labels = vapply(j[idx[found]], pick_labels, ""),
    is_token = TRUE, stringsAsFactors = FALSE)
  cat(sprintf("[src  ] etherscan_tokens: %d of %d wallets are token contracts\n",
              length(found), length(wallets)))
}

# -- source 3: dawsbot/eth-labels accounts CSV (newer scrape; all chains in one
#    file with a chainId column; schema/path drifts, so parse defensively and
#    treat failure as non-fatal)
daw_file <- file.path(cache_dir, "dawsbot_accounts.csv")
if (fetch_first(gh_raw("dawsbot/eth-labels", "data/csv/accounts.csv",
                       branches = c("v1", "main", "master")), daw_file)) {
  ok <- tryCatch({
    # colClasses='character' is REQUIRED: read.csv otherwise type-converts
    # '0x...' hex addresses into numeric doubles (same corruption as the old
    # Downloads/1000_wallet_list.csv)
    dd <- utils::read.csv(daw_file, stringsAsFactors = FALSE, colClasses = "character")
    nml <- tolower(names(dd))
    a_col <- which(grepl("addr", nml))[1]
    l_col <- which(nml == "label")[1]
    n_col <- which(grepl("name", nml))[1]
    if (is.na(a_col)) stop("no address column")
    dd$addr <- tolower(dd[[a_col]])
    ch_col <- which(grepl("chain", nml))[1]
    if (!is.na(ch_col)) dd <- dd[tolower(as.character(dd[[ch_col]])) %in%
                                   c("1", "eth", "ethereum", "mainnet"), , drop = FALSE]
    dd <- dd[dd$addr %in% wallets, , drop = FALSE]
    if (nrow(dd)) {
      agg <- lapply(split(dd, dd$addr), function(g) {
        nm <- ""
        if (!is.na(n_col)) {
          cand <- as.character(g[[n_col]])
          cand <- cand[!is.na(cand) & nzchar(cand)]
          if (length(cand)) nm <- cand[1]
        }
        lb <- ""
        if (!is.na(l_col)) {
          cand <- as.character(g[[l_col]])
          lb <- paste(unique(cand[!is.na(cand) & nzchar(cand)]), collapse = "|")
        }
        data.frame(addr = g$addr[1], name = nm, labels = lb,
                   is_token = FALSE, stringsAsFactors = FALSE)
      })
      hits[["dawsbot_accounts"]] <- do.call(rbind, agg)
    }
    cat(sprintf("[src  ] dawsbot_accounts: %d of %d wallets labeled\n",
                length(unique(dd$addr)), length(wallets)))
    TRUE
  }, error = function(e) { message(sprintf("[warn ] dawsbot parse failed: %s",
                                           conditionMessage(e))); FALSE })
  if (!ok && file.exists(daw_file)) unlink(daw_file)
}

if (!length(hits)) {
  stop("No label source could be downloaded/parsed -- check network access ",
       "(raw.githubusercontent.com) or refresh the source URLs in this script.")
}

# ---------------- merge sources per wallet ----------------
norm_slug <- function(x) gsub("(^-+|-+$)", "", gsub("[^a-z0-9]+", "-", tolower(x)))
merged <- data.frame(addr = wallets, name = "", labels = "", sources = "",
                     is_token = FALSE, stringsAsFactors = FALSE)
for (src in names(hits)) {
  h <- hits[[src]]
  m <- match(merged$addr, h$addr)
  f <- which(!is.na(m))
  for (i in f) {
    hh <- h[m[i], ]
    if (!nzchar(merged$name[i]) && nzchar(hh$name)) merged$name[i] <- hh$name
    lab_old <- strsplit(merged$labels[i], "|", fixed = TRUE)[[1]]
    lab_new <- norm_slug(strsplit(hh$labels, "|", fixed = TRUE)[[1]])
    merged$labels[i]  <- paste(setdiff(unique(c(lab_old, lab_new)), ""), collapse = "|")
    merged$sources[i] <- paste(setdiff(unique(c(strsplit(merged$sources[i], "|",
                               fixed = TRUE)[[1]], src)), ""), collapse = "|")
    merged$is_token[i] <- merged$is_token[i] || hh$is_token
  }
}

# ---------------- role rules ----------------
# Slug sets (Etherscan-style, normalized to lowercase-hyphen). Extend freely --
# matched_rule in the output shows exactly which slug/regex fired.
cex_slugs <- c("exchange", "centralized-exchange", "cex",
  "binance", "coinbase", "kraken", "huobi", "okex", "okx", "kucoin", "gate-io",
  "bitfinex", "gemini", "crypto-com", "bybit", "upbit", "bithumb", "bitstamp",
  "poloniex", "bittrex", "ftx", "mexc", "bitmart", "hotbit", "deribit", "bitget",
  "wazirx", "coindcx", "bitkub", "korbit", "coinone", "luno", "paribu", "btcturk",
  "coincheck", "bitflyer", "liquid", "lbank", "probit", "ascendex", "latoken",
  "coinex", "phemex", "whitebit", "bingx", "cex-io", "exmo", "okcoin", "bitso",
  "bitbank", "zaif", "bitvavo", "bitpanda",
  # custodial lend/borrow platforms: centralized intermediaries, grouped w/ CEX
  "celsius-network", "nexo", "blockfi", "voyager")
cex_name_re <- paste0("(?i)\\b(binance|coinbase|kraken|huobi|ok(ex|x)|kucoin|",
  "gate\\.io|bitfinex|gemini|crypto\\.com|bybit|upbit|bithumb|bitstamp|poloniex|",
  "bittrex|ftx|mexc|bitmart|hotbit|deribit|bitget|celsius|nexo|blockfi|voyager)\\b")

bridge_strong_slugs <- c("bridge")
bridge_name_re <- "(?i)(bridge|gateway|cross[- ]chain)"
bridge_weak_slugs <- c("wormhole", "multichain", "anyswap", "hop-protocol",
  "across-protocol", "celer-network", "cbridge", "synapse-protocol",
  "stargate-finance", "orbiter-finance", "ronin", "rainbow-bridge",
  "avalanche-bridge", "polygon-bridge", "arbitrum", "arbitrum-one", "optimism",
  "zksync", "starknet", "loopring", "boba-network", "scroll", "linea", "base",
  "mantle", "metis", "immutable-x", "polygon-hermez", "zkevm")

mm_slugs <- c("market-maker", "mev-bot", "mev",
  "wintermute", "jump-trading", "cumberland", "alameda-research", "amber-group",
  "gsr", "b2c2", "dwf-labs", "flow-traders", "auros", "tokka-labs",
  "efficient-frontier", "kairon-labs", "gotbit", "portofino-technologies")
mm_name_re <- paste0("(?i)(wintermute|jump ?(crypto|trading)|cumberland|alameda|",
  "amber group|\\bgsr\\b|b2c2|dwf labs|flow traders|market ?mak|mev[- ]?bot|arbitrage)")

pool_slugs <- c("mining", "mining-pool", "ethermine", "f2pool", "nanopool",
  "2miners", "spark-pool", "sparkpool", "hiveon", "flexpool", "ezil", "poolin",
  "antpool", "miningpoolhub", "nicehash",
  # post-merge block builders: same infrastructure niche as the pools
  "mev-builder", "block-builder", "beaverbuild", "titan-builder",
  "rsync-builder", "builder0x69", "flashbots")
pool_name_re <- paste0("(?i)(ethermine|f2pool|nanopool|2miners|spark ?pool|",
  "hiveon|flexpool|nicehash|mining pool|builder)")

defi_slugs <- c("defi", "dex", "amm", "lending", "yield", "yield-farming",
  "derivatives", "staking", "liquid-staking", "dao", "eth2-depositor",
  "uniswap", "sushiswap", "curve-fi", "aave", "compound", "maker", "makerdao",
  "lido", "1inch", "0x-protocol", "paraswap", "balancer", "yearn-finance",
  "synthetix", "dydx", "gmx", "kyber", "kyber-network", "bancor", "instadapp",
  "convex-finance", "frax-finance", "rocket-pool", "eigenlayer", "pendle",
  "morpho", "spark-protocol", "tornado-cash", "ens", "opensea", "blur",
  "nft-marketplace", "looksrare", "x2y2", "rarible", "metamask", "cow-protocol",
  "dodo", "shibaswap", "pancakeswap", "renvm", "thorchain", "gnosis-safe",
  "seaport")
defi_name_re <- paste0("(?i)(uniswap|sushiswap|curve|aave|compound|maker|lido|",
  "1inch|paraswap|balancer|yearn|synthetix|dydx|kyber|bancor|convex|frax|",
  "rocket ?pool|tornado|opensea|blur|router|swap|staking|vault|beacon deposit)")
token_slugs <- c("token-contract", "stablecoin", "wrapped")

assign_role <- function(labels_str, name, is_token) {
  labs <- strsplit(labels_str, "|", fixed = TRUE)[[1]]
  hit  <- function(slugs) { s <- intersect(labs, slugs); if (length(s)) s[1] else NA_character_ }
  nhit <- function(re) nzchar(name) && grepl(re, name, perl = TRUE)
  token_hit <- is_token || !is.na(hit(token_slugs))
  defi_slug <- hit(defi_slugs)
  if (token_hit && !is.na(defi_slug))            return(c("defi",           paste0("token+slug:", defi_slug)))
  if (token_hit)                                 return(c("token_contract", if (is_token) "token-file" else paste0("slug:", hit(token_slugs))))
  s <- hit(bridge_strong_slugs); if (!is.na(s))  return(c("bridge",         paste0("slug:", s)))
  if (nhit(bridge_name_re))                      return(c("bridge",         "name:bridge"))
  s <- hit(cex_slugs);           if (!is.na(s))  return(c("cex",            paste0("slug:", s)))
  if (nhit(cex_name_re))                         return(c("cex",            "name:cex"))
  s <- hit(pool_slugs);          if (!is.na(s))  return(c("mining_pool",    paste0("slug:", s)))
  if (nhit(pool_name_re))                        return(c("mining_pool",    "name:pool"))
  s <- hit(mm_slugs);            if (!is.na(s))  return(c("market_maker",   paste0("slug:", s)))
  if (nhit(mm_name_re))                          return(c("market_maker",   "name:mm"))
  s <- hit(bridge_weak_slugs);   if (!is.na(s))  return(c("bridge",         paste0("slug:", s)))
  if (!is.na(defi_slug))                         return(c("defi",           paste0("slug:", defi_slug)))
  if (nhit(defi_name_re))                        return(c("defi",           "name:defi"))
  if (length(labs) || nzchar(name))              return(c("other_labeled",  "labeled-unmapped"))
  c("unidentified", "none")
}

stamp("sources merged -- assigning roles")
ra <- t(vapply(seq_len(nrow(merged)), function(i)
  assign_role(merged$labels[i], merged$name[i], merged$is_token[i]),
  character(2)))
memo_map <- c(cex = "Centralized exchange", bridge = "Bridge",
              market_maker = "Market maker", defi = "DeFi protocol",
              token_contract = "DeFi protocol", mining_pool = "Other (labeled)",
              other_labeled = "Other (labeled)",
              unidentified = "Unidentified")

# manual overrides (the hand-labeling loop for the big unidentified wallets):
# wallet_roles_manual.csv with columns wallet, role [, name_tag] wins over the
# automatic assignment (matched_rule = 'manual')
manual_csv <- Sys.getenv("MANUAL_CSV") %||% file.path(out_dir, "wallet_roles_manual.csv")
if (file.exists(manual_csv)) {
  mn <- utils::read.csv(manual_csv, stringsAsFactors = FALSE, colClasses = "character")
  stopifnot(all(c("wallet", "role") %in% names(mn)))
  bad_roles <- setdiff(unique(mn$role), names(memo_map))
  if (length(bad_roles))
    stop("wallet_roles_manual.csv has unknown role(s): ", paste(bad_roles, collapse = ", "),
         " (valid: ", paste(names(memo_map), collapse = ", "), ")")
  mn$wallet <- tolower(mn$wallet)
  m <- match(merged$addr, mn$wallet)
  hitn <- which(!is.na(m))
  ra[hitn, 1] <- mn$role[m[hitn]]
  ra[hitn, 2] <- "manual"
  if ("name_tag" %in% names(mn)) {
    nm_new <- mn$name_tag[m[hitn]]
    merged$name[hitn] <- ifelse(!is.na(nm_new) & nzchar(nm_new), nm_new, merged$name[hitn])
  }
  cat(sprintf("[src  ] manual overrides: %d applied from %s\n", length(hitn), manual_csv))
}

out <- data.frame(
  wallet       = merged$addr,
  role         = ra[, 1],
  memo_group   = unname(memo_map[ra[, 1]]),
  name_tag     = merged$name,
  labels       = merged$labels,
  matched_rule = ra[, 2],
  sources      = merged$sources,
  stringsAsFactors = FALSE)
out <- merge(out, bi[, c("wallet", "rank", "tx_total", "wei_total")], by = "wallet")
out$eth_total <- out$wei_total / 1e18
out$wei_total <- NULL
if (!is.null(panel_eps)) {
  m <- match(out$wallet, panel_eps$addr)
  out$in_model_panel <- !is.na(m)
  out$n_episodes <- ifelse(is.na(m), 0L, panel_eps$n_episodes[m])
} else {
  out$in_model_panel <- NA
  out$n_episodes <- NA_integer_
}
out <- out[order(out$rank), ]
write.csv(out, file.path(out_dir, "wallet_roles.csv"), row.names = FALSE)

# ---------------- summaries ----------------
summ_by <- function(key) {
  parts <- split(out, out[[key]])
  df <- do.call(rbind, lapply(names(parts), function(k) {
    g <- parts[[k]]
    data.frame(group = k, n = nrow(g),
               pct = 100 * nrow(g) / nrow(out),
               tx_share_pct  = 100 * sum(g$tx_total)  / sum(out$tx_total),
               eth_share_pct = 100 * sum(g$eth_total) / sum(out$eth_total),
               n_in_panel = if (all(is.na(g$in_model_panel))) NA_integer_
                            else sum(g$in_model_panel, na.rm = TRUE),
               stringsAsFactors = FALSE)
  }))
  df[order(-df$n), ]
}
s1 <- summ_by("memo_group"); s1$level <- "memo_group"
s2 <- summ_by("role");       s2$level <- "role"
summ <- rbind(s1, s2)
write.csv(summ, file.path(out_dir, "wallet_roles_summary.csv"), row.names = FALSE)

unid <- out[out$role == "unidentified", ]
unid <- unid[order(-unid$tx_total), ][seq_len(min(100, sum(out$role == "unidentified"))), ]
write.csv(unid, file.path(out_dir, "wallet_roles_unidentified_top.csv"), row.names = FALSE)

labeled <- out$role != "unidentified"
cat("\n================ classification summary ================\n")
cat(sprintf("labeled: %d/%d wallets (%.1f%%) | activity-weighted: %.1f%% of tx legs, %.1f%% of ETH volume\n",
            sum(labeled), nrow(out), 100 * mean(labeled),
            100 * sum(out$tx_total[labeled]) / sum(out$tx_total),
            100 * sum(out$eth_total[labeled]) / sum(out$eth_total)))
cat("\nby memo_group:\n")
print(s1[, c("group", "n", "pct", "tx_share_pct", "eth_share_pct", "n_in_panel")],
      row.names = FALSE, digits = 3)
cat("\nby role:\n")
print(s2[, c("group", "n", "pct", "tx_share_pct", "eth_share_pct")],
      row.names = FALSE, digits = 3)
cat(sprintf("\nwrote wallet_roles.csv, wallet_roles_summary.csv, wallet_roles_unidentified_top.csv to %s\n",
            normalizePath(out_dir)))
cat("Copy wallet_roles.csv into the stablecoin_holding job dir so sc_holding_collect.R\n")
cat("can produce the by-role dwell/balance rollups.\n")
