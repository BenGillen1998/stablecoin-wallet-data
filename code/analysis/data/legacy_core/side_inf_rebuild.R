#!/usr/bin/env Rscript
# ============================================================
# side_inf_rebuild.R -- the provenance of the covariates file the retained panel build pins:
#   side_info/2026_02_04_side_inf.rds  md5 af4a8fa425f4f1ca7969f96798252fdc  (2,870 rows: observation_date, T6MFF, ETHPRICE)
# No build script was saved when the file was made (2026-02-04 13:15 PST). This script builds it from PUBLIC sources
# and, when the original is present, reports how close the build is. It writes the rebuilt file only when asked.
#
#   Rscript side_inf_rebuild.R <input dir> <report.txt> [<out.rds>]
#
# Inputs (in <input dir>):
#   T6MFF.csv              FRED series T6MFF (6-month Treasury constant maturity minus the federal funds rate), daily,
#                          observation_date 2015-01-02 .. 2026-01-01 (the copy used: downloaded 2026-02-04,
#                          md5 9cdbed131bac59e496232354194ba7b6, 2,870 rows, 120 blank holidays)
#   Gemini_ETHUSD_1h.csv   Gemini ETH/USD hourly bars (columns unix,date,symbol,open,...; the copy used: md5
#                          3b7db7c65369cbbb89fa4cd46fa37500, 81,728 bars, 2016-05-09 13:00 .. 2025-09-04 23:00 UTC);
#                          or ethprice_hourly.rds (md5 43f19631bd0bd1bb4ecdc48736e03ee0), its date and open columns
#   optional: 2026_02_04_side_inf.rds   the original, for the comparison
#   optional: side_inf_all.RDS          the 2025-08-25 side-info file (md5 6e97857e5ba1573a4c171ac806e32a5f), for a
#                                       cross-check of the holiday rule only
#
# THE RULE (FRED and Gemini only):
#   observation_date  the FRED business days of T6MFF.csv, in order
#   T6MFF             the FRED value; at a blank (holiday): the previous FRED value carried forward if the date lies in
#                     2020-05-19 .. 2025-05-19, else linear interpolation over calendar dates; the last row stays NA.
#                     (The original took the in-range holiday values from side_inf_all.RDS, whose T6MFF was the FRED
#                     series carried forward over calendar days: the same values -- checked below when that file is present.)
#   ETHPRICE          the OPEN of the first hourly Gemini bar of each UTC day (the 00:00 bar; on 2016-05-09 the 13:00 bar,
#                     open 0.00), joined on the date; NA where there is no bar
# Result on the copies used: identical on every date the panel reads; three holiday interpolations before 2020 differ by
# at most 3.5e-18 (floating-point order). The panel build (cutoff_panel_lib.R ef90b8ea, load_side_inf_weekly) takes the
# LAST non-NA daily value of each Monday week, lags it one week, and scales it with constants frozen from the adopted
# primary panel (derive_scale_constants).
# ============================================================
suppressMessages(library(zoo))
args <- commandArgs(trailingOnly = TRUE)
d <- args[1]; rep_file <- args[2]; out_rds <- if (length(args) >= 3) args[3] else ""
out <- character(0); add <- function(...) out <<- c(out, sprintf(...))
has <- function(f) file.exists(file.path(d, f))
md5 <- function(f) unname(tools::md5sum(file.path(d, f)))
add("side_inf_rebuild.R | %s | R %s, zoo %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), getRversion(), packageVersion("zoo"))
for (f in c("T6MFF.csv", "Gemini_ETHUSD_1h.csv", "ethprice_hourly.rds", "2026_02_04_side_inf.rds", "side_inf_all.RDS"))
  add("input  %-26s %s", f, if (has(f)) paste("md5", md5(f)) else "(absent)")
fred <- read.csv(file.path(d, "T6MFF.csv"), stringsAsFactors = FALSE)
fred$observation_date <- as.Date(fred$observation_date)
raw <- suppressWarnings(as.numeric(fred$T6MFF))
if (has("Gemini_ETHUSD_1h.csv")) {
  g <- read.csv(file.path(d, "Gemini_ETHUSD_1h.csv"), stringsAsFactors = FALSE)
  hourly <- data.frame(date = g$date, open = g$open, stringsAsFactors = FALSE)
  if (has("ethprice_hourly.rds")) add("ethprice_hourly.rds == the Gemini file's date and open columns: %s",
                                      identical(hourly, readRDS(file.path(d, "ethprice_hourly.rds"))))
} else hourly <- readRDS(file.path(d, "ethprice_hourly.rds"))
# T6MFF: carry forward inside the window, interpolate over dates elsewhere
win_lo <- as.Date("2020-05-19"); win_hi <- as.Date("2025-05-19")
in_win <- fred$observation_date >= win_lo & fred$observation_date <= win_hi
t6 <- ifelse(!is.na(raw), raw, ifelse(in_win, na.locf(raw, na.rm = FALSE), NA_real_))
t6 <- na.approx(t6, x = fred$observation_date, na.rm = FALSE)
# ETHPRICE: the open of the first hourly bar of each UTC day
tt <- as.POSIXct(hourly$date, tz = "UTC"); ord <- order(tt)
first_open <- tapply(hourly$open[ord], as.Date(tt[ord], tz = "UTC"), function(z) z[1])
rebuilt <- data.frame(observation_date = fred$observation_date, T6MFF = t6,
                      ETHPRICE = unname(first_open[as.character(fred$observation_date)]))
add("")
add("T6MFF: FRED values %d of %d; blanks carried forward inside %s .. %s: %d; interpolated over dates: %d; left NA: %d",
    sum(!is.na(raw)), length(raw), win_lo, win_hi, sum(is.na(raw) & in_win), sum(is.na(raw) & !in_win & !is.na(t6)), sum(is.na(t6)))
if (has("side_inf_all.RDS")) {
  old <- readRDS(file.path(d, "side_inf_all.RDS"))
  m <- match(fred$observation_date, old$observation_date)
  b <- which(is.na(raw) & in_win)
  ok <- !is.na(m) & !is.na(raw)
  add("cross-check side_inf_all.RDS: its T6MFF equals FRED on %d of %d shared business days; equals the carried-forward value on %d of %d in-window blanks",
      sum(abs(old$T6MFF[m[ok]] - raw[ok]) < 1e-12), sum(ok), sum(abs(old$T6MFF[m[b]] - t6[b]) < 1e-12, na.rm = TRUE), length(b))
}
if (has("2026_02_04_side_inf.rds")) {
  target <- readRDS(file.path(d, "2026_02_04_side_inf.rds"))
  add("")
  add("rows %d (original %d) | columns %s", nrow(rebuilt), nrow(target), paste(names(rebuilt), collapse = ","))
  add("observation_date identical: %s", identical(rebuilt$observation_date, target$observation_date))
  add("ETHPRICE identical:         %s", identical(rebuilt$ETHPRICE, target$ETHPRICE))
  k <- which(!(is.na(rebuilt$T6MFF) & is.na(target$T6MFF)) &
             (is.na(rebuilt$T6MFF) != is.na(target$T6MFF) | abs(rebuilt$T6MFF - target$T6MFF) > 0))
  add("T6MFF identical:            %s (rows differing %d, largest |difference| %.3g)", identical(rebuilt$T6MFF, target$T6MFF), length(k),
      if (length(k)) max(abs(rebuilt$T6MFF[k] - target$T6MFF[k])) else 0)
  for (i in k) add("   %s  rebuilt %.20g  original %.20g", format(rebuilt$observation_date[i]), rebuilt$T6MFF[i], target$T6MFF[i])
  win <- rebuilt$observation_date >= as.Date("2019-12-30") & rebuilt$observation_date <= as.Date("2024-12-31")
  add("inside the dates the panel reads (2019-12-30 .. 2024-12-31, the one-week lag included): identical on every row: %s",
      identical(rebuilt[win, ], target[win, ]))
  add("all.equal(rebuilt, original): %s", isTRUE(all.equal(rebuilt, target)))
  add("VERDICT: %s", if (identical(rebuilt, target)) "IDENTICAL" else if (isTRUE(all.equal(rebuilt, target)) && identical(rebuilt[win, ], target[win, ]))
    "REBUILT from FRED + Gemini -- identical on every date the panel reads; the differences above are floating-point rounding of holiday interpolations before 2020" else
    "NOT REBUILT")
}
if (nzchar(out_rds)) { saveRDS(rebuilt, out_rds); add("wrote %s (md5 %s)", out_rds, unname(tools::md5sum(out_rds))) }
writeLines(out, rep_file)
cat(out, sep = "\n")
