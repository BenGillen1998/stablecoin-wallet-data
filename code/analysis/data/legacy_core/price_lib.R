# ============================================================
# price_lib.R -- ONE weekly-ETH-price loader for every script that applies a
# dollar floor. Copy it beside any script that sources it (repo convention:
# job dirs are flat; cutoff_panel_lib.R and eth_price_weekly.csv already live
# in several places). The copies must be byte-identical -- md5 them.
#
# WHY THIS EXISTS. The floor predicates are EXISTS-joins against the price
# table, so a week with no price row drops EVERY Ether leg in that week --
# silently, looking exactly like a quiet week. Each consumer grew its own copy
# of the reader, the copies drifted, and on 2026-09-09 the collector's copy
# asserted coverage over a week set that did not match the window it actually
# scanned: one week too many at the tail (hard abort) and one week missing at
# the head (silent drop). Both are impossible against this loader, because the
# week set is DERIVED from the scan window rather than retyped.
#
# THE FILE ITSELF HAS TWO TRAPS, both already paid for:
#   (1) five leading '#' provenance lines -- without comment.char, read.csv
#       sees ragged rows and dies with "duplicate row.names are not allowed".
#   (2) columns are week, n_days, vwap_usd, ... -- "the first non-week column"
#       is n_days = 7, which values ETH at $7/coin and floors Ether legs 267x
#       too high. That reads as "the floor removes a great deal", not as a
#       broken price. NAME the column; band the median.
#
# EDGE WEEKS. The price series is whole weeks (Mon-anchored VWAP), so a scan
# window that starts or ends mid-week touches a week the series cannot cover.
# For the panel this never mattered -- cutoff_panel_lib.R's full-week filter
# discards those days anyway -- but the RANKING has no such filter, so its
# window really does reach them. Decision 2026-09-10 (Ben): carry the nearest
# priced week, keep the window identical, report the affected legs. Carrying
# is capped and audited: interior gaps are NEVER carried over (that is a
# broken series, not an edge), and no more than max_carry_weeks may be added
# at either end.
# ============================================================

# ISO Monday of a date. %w is 0=Sun..6=Sat, so (w + 6) %% 7 is days since Monday.
iso_monday <- function(d) d - (as.integer(format(d, "%w")) + 6L) %% 7L

# Every Mon-anchored week that the half-open day window [day_lo, day_hi)
# touches at all -- including a partial week at either end.
weeks_touched <- function(day_lo, day_hi) {
  lo <- iso_monday(as.Date(day_lo))
  hi <- iso_monday(as.Date(day_hi) - 1L)
  seq(lo, hi, by = "week")
}

# Returns a data.frame(week, px, carried, wei_min) covering exactly
# weeks_touched(day_lo, day_hi), or stops with a message naming the cause.
#   floor_usd > 0 adds wei_min = floor_usd / px * 1e18; 0 leaves it NA.
#   carry = FALSE reverts to strict behaviour (any missing week is fatal).
load_weekly_price <- function(pcsv, day_lo, day_hi, floor_usd = 0,
                              carry = TRUE, max_carry_weeks = 1L,
                              stamp = function(...) cat(sprintf(...), "\n")) {
  if (!file.exists(pcsv)) {
    stop("weekly ETH price file not found: ", pcsv,
         "\n  Copy eth_price_weekly.csv (md5 3ad13dce...) beside this script",
         "\n  -- NOT the rank_strata/ twin (b6277941) -- or set PRICE_CSV.")
  }
  raw <- utils::read.csv(pcsv, stringsAsFactors = FALSE, comment.char = "#")

  cw <- intersect(c("week", "date"), names(raw))
  if (!length(cw)) {
    stop(pcsv, " has no week/date column; found: ",
         paste(names(raw), collapse = ", "))
  }
  cand <- intersect(c("vwap_usd", "price_usd", "eth_price", "px"), names(raw))
  if (!length(cand)) {
    stop(pcsv, " has no recognised price column (vwap_usd / price_usd / ",
         "eth_price / px). Found: ", paste(names(raw), collapse = ", "),
         ". Refusing to guess -- the wrong column silently rescales the floor.")
  }

  pw <- data.frame(week = as.Date(raw[[cw[1]]]),
                   px   = suppressWarnings(as.numeric(raw[[cand[1]]])))
  pw <- pw[!is.na(pw$week) & !is.na(pw$px) & pw$px > 0, , drop = FALSE]
  if (!nrow(pw)) stop(pcsv, " has no usable price rows")
  pw <- pw[order(pw$week), , drop = FALSE]

  # Sanity band on the LEVEL, because picking the wrong column is silent by
  # nature. ETH traded roughly $80-$5000 across 2020-2024.
  med <- stats::median(pw$px)
  if (med < 50 || med > 20000) {
    stop(sprintf(paste0("median price %.4g from column '%s' is outside ",
                        "$50-$20,000 -- that is not an ETH price series"),
                 med, cand[1]))
  }
  # The series must be whole weeks, Mon-anchored, with no interior hole.
  if (any(pw$week != iso_monday(pw$week))) {
    stop(pcsv, " has week values that are not Mondays -- the join key is ",
         "DATE_TRUNC(week, ...), which is Mon-anchored")
  }
  if (anyDuplicated(pw$week)) {
    stop(pcsv, " has duplicate week rows -- the EXISTS join would double-count")
  }
  span <- seq(min(pw$week), max(pw$week), by = "week")
  hole <- setdiff(format(span), format(pw$week))
  if (length(hole)) {
    stop(sprintf(paste0("%s has %d interior gap(s), e.g. %s. That is a broken ",
                        "series, not an edge -- refusing to carry over it."),
                 pcsv, length(hole), paste(utils::head(hole, 3), collapse = ", ")))
  }

  need <- weeks_touched(day_lo, day_hi)
  miss <- need[!(format(need) %in% format(pw$week))]
  pw$carried <- FALSE

  if (length(miss)) {
    if (!carry) {
      stop(sprintf(paste0("%s covers %d of the %d weeks touched by [%s, %s); ",
                          "missing e.g. %s. Every Ether leg in an unpriced ",
                          "week would be dropped."),
                   pcsv, length(need) - length(miss), length(need),
                   day_lo, day_hi,
                   paste(format(utils::head(miss, 3)), collapse = ", ")))
    }
    head_miss <- miss[miss < min(pw$week)]
    tail_miss <- miss[miss > max(pw$week)]
    inner <- miss[!(format(miss) %in% c(format(head_miss), format(tail_miss)))]
    if (length(inner)) {
      stop(sprintf(paste0("%s is missing %d week(s) INSIDE its own span, e.g. ",
                          "%s -- carrying is for edges only"),
                   pcsv, length(inner),
                   paste(format(utils::head(inner, 3)), collapse = ", ")))
    }
    if (length(head_miss) > max_carry_weeks ||
        length(tail_miss) > max_carry_weeks) {
      stop(sprintf(paste0("carrying would extend %s by %d week(s) at the head ",
                          "and %d at the tail, over the cap of %d. The price ",
                          "series is short for [%s, %s), not merely ",
                          "edge-clipped."),
                   pcsv, length(head_miss), length(tail_miss),
                   max_carry_weeks, day_lo, day_hi))
    }
    add <- NULL
    if (length(head_miss)) {
      src_w <- min(pw$week); src_p <- pw$px[which.min(pw$week)]
      add <- rbind(add, data.frame(week = head_miss, px = src_p, carried = TRUE))
      for (w in format(head_miss)) {
        stamp("price: week %s CARRIED from %s ($%.2f) -- head edge",
              w, format(src_w), src_p)
      }
    }
    if (length(tail_miss)) {
      src_w <- max(pw$week); src_p <- pw$px[which.max(pw$week)]
      add <- rbind(add, data.frame(week = tail_miss, px = src_p, carried = TRUE))
      for (w in format(tail_miss)) {
        stamp("price: week %s CARRIED from %s ($%.2f) -- tail edge",
              w, format(src_w), src_p)
      }
    }
    pw <- rbind(pw, add)
    pw <- pw[order(pw$week), , drop = FALSE]
  }

  # Precompute the wei threshold per week in R, where it can be asserted,
  # rather than dividing inside a predicate evaluated 2e9 times.
  pw$wei_min <- if (floor_usd > 0) floor_usd / pw$px * 1e18 else NA_real_

  # Final gate: the table MUST cover the window, whatever happened above.
  still <- need[!(format(need) %in% format(pw$week))]
  if (length(still)) {
    stop("price table still does not cover ", length(still),
         " week(s) after carrying -- this is a bug in price_lib.R")
  }
  rownames(pw) <- NULL
  stamp(paste0("price: %s | %d weeks [%s .. %s] | $%.0f-$%.0f | %d carried | ",
               "window [%s, %s) touches %d weeks"),
        basename(pcsv), nrow(pw), format(min(pw$week)), format(max(pw$week)),
        min(pw$px), max(pw$px), sum(pw$carried), day_lo, day_hi, length(need))
  pw
}
