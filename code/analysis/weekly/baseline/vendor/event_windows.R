# ============================================================
# event_windows.R -- the FROZEN pre-registered event list, as code.
# SOURCED, not run; writes nothing.
#
# Single source of truth for every level of the event programme, transcribed
# from glmm_chat/event_preregistration.md (FROZEN 2026-08-03). That file is
# the authority; this one must agree with it exactly.
#
# BINDING (from the freeze): events may NOT be added, dropped, re-dated or
# re-windowed after results are seen. Editing the tables below after any
# event statistic has been computed breaks the pre-registration. The two
# promotable overlays (Dencun, Binance DOJ) may only be promoted by the
# pre-stated rule, and promotion ADDS a new window -- it never retro-fits.
#
# The frozen t indices are transcribed AND recomputed here from the dates.
# If the arithmetic disagrees with the frozen number the load STOPS: that
# means either the transcription or the week convention has drifted, and
# silently trusting either would corrupt every downstream contrast.
# ============================================================

WEEK_ORIGIN <- as.Date("2019-12-30")   # t = 1 is the week of 2020-01-06
week_to_t <- function(d) as.integer(as.numeric(as.Date(d) - WEEK_ORIGIN) / 7)

# ---- formal events (inference) ---------------------------------------------
# window_start / window_end are Mondays, inclusive. All windows are <= 4 weeks
# and pairwise non-overlapping (asserted below).
EVENTS_FORMAL <- data.frame(
  id    = c("E1", "E2", "E3", "E4", "E5", "E6"),
  label = c("COVID crash", "Cycle peak", "Terra/UST collapse",
            "The Merge (placebo)", "FTX failure", "USDC depeg"),
  window_start = as.Date(c("2020-03-09", "2021-11-08", "2022-05-09",
                           "2022-09-12", "2022-11-07", "2023-03-06")),
  window_end   = as.Date(c("2020-03-23", "2021-11-08", "2022-05-23",
                           "2022-09-26", "2022-11-21", "2023-03-20")),
  t_lo = c(10L,  97L, 123L, 141L, 149L, 166L),
  t_hi = c(12L,  97L, 125L, 143L, 151L, 168L),
  placebo = c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE),
  # E2 is an ANCHOR for before/after contrasts, not a shock window. Level 2
  # treats it separately: a 1-week window has no meaningful within-window
  # median, and its pre-registered reading is "which margin turns first".
  anchor  = c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE),
  stringsAsFactors = FALSE)

# ---- overlay-only events (context; dated markers, NO inference) -------------
EVENTS_OVERLAY <- data.frame(
  label = c("May-2021 crash", "EIP-1559", "China crypto ban", "Celsius freeze",
            "Tornado Cash sanctions", "BUSD mint halt", "SEC v. Binance/Coinbase",
            "Binance DOJ settlement", "Spot BTC ETFs", "Dencun / L2 fees",
            "Spot ETH ETFs"),
  week = as.Date(c("2021-05-17", "2021-08-02", "2021-09-20", "2022-06-06",
                   "2022-08-08", "2023-02-13", "2023-06-05", "2023-11-20",
                   "2024-01-08", "2024-03-11", "2024-07-22")),
  t = c(72L, 83L, 90L, 127L, 136L, 163L, 179L, 203L, 210L, 219L, 238L),
  promotable = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE,
                 TRUE, FALSE, TRUE, FALSE),
  stringsAsFactors = FALSE)

# ---- self-checks: the frozen numbers must survive contact with arithmetic ---
local({
  # every date is a Monday
  mon <- weekdays(as.Date("2020-01-06"))
  bad <- c(EVENTS_FORMAL$window_start, EVENTS_FORMAL$window_end, EVENTS_OVERLAY$week)
  if (!all(weekdays(bad) == mon))
    stop("event_windows.R: some frozen dates are not Mondays -- ",
         paste(format(bad[weekdays(bad) != mon]), collapse = ", "))

  # recomputed t must reproduce the frozen t
  chk <- function(dates, frozen, what) {
    got <- week_to_t(dates)
    if (!identical(got, as.integer(frozen)))
      stop(sprintf("event_windows.R: recomputed t disagrees with the FROZEN t for %s.\n  frozen: %s\n  computed: %s\n  Either the transcription or the week convention drifted -- do not proceed.",
                   what, paste(frozen, collapse = ","), paste(got, collapse = ",")))
  }
  chk(EVENTS_FORMAL$window_start, EVENTS_FORMAL$t_lo, "formal window starts")
  chk(EVENTS_FORMAL$window_end,   EVENTS_FORMAL$t_hi, "formal window ends")
  chk(EVENTS_OVERLAY$week,        EVENTS_OVERLAY$t,   "overlay events")

  # windows <= 4 weeks and pairwise non-overlapping (both pre-registered)
  wk <- EVENTS_FORMAL$t_hi - EVENTS_FORMAL$t_lo + 1L
  if (any(wk > 4L)) stop("event_windows.R: a formal window exceeds 4 weeks")
  o <- order(EVENTS_FORMAL$t_lo)
  lo <- EVENTS_FORMAL$t_lo[o]; hi <- EVENTS_FORMAL$t_hi[o]
  if (length(lo) > 1L && any(lo[-1] <= hi[-length(hi)]))
    stop("event_windows.R: formal windows overlap")
})

# all weeks covered by ANY formal window -- Level 2 excludes these from the
# surrounding-week comparison sets so no event contaminates another's baseline
FORMAL_WEEKS_T <- sort(unique(unlist(
  Map(seq, EVENTS_FORMAL$t_lo, EVENTS_FORMAL$t_hi))))

# tidy long form for plotting overlays (Level 1)
EVENTS_ALL <- rbind(
  data.frame(label = EVENTS_FORMAL$label, week = EVENTS_FORMAL$window_start,
             t = EVENTS_FORMAL$t_lo, kind = "formal", stringsAsFactors = FALSE),
  data.frame(label = EVENTS_OVERLAY$label, week = EVENTS_OVERLAY$week,
             t = EVENTS_OVERLAY$t, kind = "overlay", stringsAsFactors = FALSE))
EVENTS_ALL <- EVENTS_ALL[order(EVENTS_ALL$t), ]

# Binding language for every write-up (memo §6.5). Emitted into outputs so it
# travels with the numbers rather than living only in the prereg.
EVENT_LANGUAGE_NOTE <- paste(
  "LANGUAGE (binding): say 'activity around the event', never 'the effect of",
  "the event'. Events are not exogenous to crypto markets; fixed windows can",
  "miss slow-burn episodes (Celsius) and anticipation.")
