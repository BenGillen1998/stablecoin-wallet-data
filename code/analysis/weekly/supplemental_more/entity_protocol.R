# Exact entity labels, stratification and non-event placements from T06.
# The complete original worker is retained (not executed) in vendor/ for audit.
sm_entity_map <- function(path) {
  sm_assert(identical(sm_md5(path), "978de708aef20d829b4084ed20d84f5f"), "Wallet-role map changed")
  r <- read.csv(path, colClasses = "character", encoding = "UTF-8")
  root <- function(t) { x <- trimws(sub(":.*$", "", t)); trimws(sub("[[:space:]_-]*[0-9]+$", "", x)) }
  rt <- ifelse(nzchar(trimws(r$name_tag)), root(r$name_tag), "")
  alias <- c("1inch v" = "1inch", "Uniswap V" = "Uniswap", "Metamask" = "MetaMask", "Blur.io" = "Blur", "KyberSwap" = "Kyber")
  hit <- rt %in% names(alias); rt[hit] <- alias[rt[hit]]
  ent <- ifelse(!nzchar(rt) | rt %in% c("MEV Bot", "Fee Recipient", "Miner"), tolower(r$wallet), rt)
  data.frame(wallet = tolower(r$wallet), entity = ent, root = rt, stringsAsFactors = FALSE)
}
sm_add_entities <- function(H, map) {
  H$entity <- map$entity[match(tolower(H$base), map$wallet)]
  stopifnot(!anyNA(H$entity), length(unique(H$entity)) == 779L)
  H
}
sm_resample_entities <- function(H) {
  act <- tapply(H$H_S == 1L, H$base, sum)
  wl <- unique(H[, c("base", "entity", "role")]); wl$act <- as.numeric(act[wl$base])
  wl <- wl[order(wl$entity, -wl$act, wl$base), ]; lead <- wl[!duplicated(wl$entity), ]
  ent_cat <- setNames(as.character(lead$role), lead$entity)
  ents <- sort(unique(H$entity))
  draw <- unlist(lapply(split(ents, ent_cat[ents]), function(g) g[sample.int(length(g), length(g), replace = TRUE)]), use.names = FALSE)
  rows <- split(seq_len(nrow(H)), H$entity); ep <- as.character(H$wallet_episode)
  idx <- rows[draw]; take <- unlist(idx, use.names = FALSE); out <- H[take, , drop = FALSE]
  out$wallet_episode <- factor(paste0(ep[take], "~e", rep(seq_along(draw), lengths(idx))))
  rownames(out) <- NULL; out
}
sm_placements <- function(EF) {
  lo <- seq(1L, 258L, by = 3L)
  keep <- vapply(lo, function(s) all(vapply(seq_len(nrow(EF)), function(i)
    (s + 2L) < EF$t_lo[i] - 1L || s > EF$t_hi[i] + 1L, TRUE)), TRUE)
  PL <- data.frame(t_lo = rep(lo[keep], 2), t_hi = c(lo[keep] + 2L, lo[keep] + 1L),
                   len = rep(c(3L, 1L), each = sum(keep)))
  PL$t_lo[PL$len == 1L] <- PL$t_lo[PL$len == 1L] + 1L
  PL$id <- seq_len(nrow(PL)); stopifnot(nrow(PL) == 144L, all(table(PL$len) == 72L)); PL
}
sm_old_dependence_pins <- function() {
  original <- sm_md5(file.path(SM_DIR, "vendor/t06_original_worker.R"))
  stopifnot(identical(original, "72d381fd3975ca95947c8e83c4c719f3"))
  unname(c(original, SM_LIBS[c("tp_lib.R", "hier_lib.R", "hier_fit_lib.R", "hier_boot_lib.R", "event_windows.R")]))
}
sm_flow_frame <- function(H, P, EF, centre) {
  d <- asset_long(H, H[, P$keys, drop = FALSE], "throughput", 0, centre = centre)
  d$EV <- boot_ev_matrix(d$t_num, EF); d <- attach_bases(d, P$bases)
  d$amount_millions <- d$value / 1e6; d
}
