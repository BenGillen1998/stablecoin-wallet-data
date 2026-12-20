#!/usr/bin/env Rscript
# t04_gfix_build.R -- reviewer task 4: a versioned corrected event table. The certified events plus the extra copies of keys above the export-join prediction, with the same schema, so the certified collector
# can read it through SC_EVENTS_SRC. The certified file is read, never written. Self-transfers stay out, as in the collector's scan.
#   env: EVENTS EXTRAS OUT_DIR SCD DUCK_TMP
suppressMessages({ library(DBI); library(duckdb) }); source("rt_lib.R")
EV <- env_req("EVENTS"); XT1 <- env_req("EXTRAS"); XT2 <- env_req("LEGACY_LEGS"); XT <- paste(c(XT1, XT2), collapse = "', '"); OUT <- env_req("OUT_DIR"); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
R <- new_report(file.path(OUT, "t04_gfix_build_report.txt"), "t04_gfix_build.R -- the corrected event table")
con <- dbConnect(duckdb::duckdb()); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE); dbExecute(con, sprintf("PRAGMA temp_directory='%s';", env_req("DUCK_TMP")))
manifest(R, list(events = EV, extra_copies = XT1, second_address_legs = XT2, script = "t04_gfix_build.R"))
sch <- dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", EV))
gate(R, "the certified schema is wallet, symbol, ts, amount, dir, tx_hash, block_num", identical(sch$column_name, c("wallet", "symbol", "ts", "amount", "dir", "tx_hash", "block_num")), paste(sch$column_name, collapse = ", "))
base <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS n, SUM(amount) FILTER (WHERE dir = 1) AS i, SUM(amount) FILTER (WHERE dir = -1) AS o FROM read_parquet('%s')", EV))
x <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS n, SUM(amount) FILTER (WHERE dir = 1) AS i, SUM(amount) FILTER (WHERE dir = -1) AS o, MIN(amount) AS amin, COUNT(*) FILTER (WHERE tx <> lower(tx)) AS uppercase_tx FROM read_parquet(['%s'], union_by_name = true)", XT))
gate(R, "every extra leg has a positive amount and a lowercase hash", x$amin > 0 && as.numeric(x$uppercase_tx) == 0, sprintf("min %.3g", x$amin))
say(R, "certified events: %s rows, in $%.6e, out $%.6e | extra legs: %s rows, in $%.6e, out $%.6e", base$n, base$i, base$o, x$n, x$i, x$o)
F <- file.path(OUT, "sc_events.parquet"); tmp <- paste0(F, ".tmp")
dbExecute(con, sprintf("COPY (SELECT wallet, symbol, ts, amount, dir, tx_hash, block_num FROM read_parquet('%s') UNION ALL
  SELECT wallet, symbol, ts, amount, CAST(dir AS %s) AS dir, tx AS tx_hash, CAST(block_num AS BIGINT) AS block_num FROM read_parquet(['%s'], union_by_name = true)) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", EV, sch$column_type[sch$column_name == "dir"], XT, tmp)); stopifnot(file.rename(tmp, F))
new <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS n, SUM(amount) FILTER (WHERE dir = 1) AS i, SUM(amount) FILTER (WHERE dir = -1) AS o FROM read_parquet('%s')", F))
gate(R, "corrected rows and dollars = certified + extra", as.numeric(new$n) == as.numeric(base$n) + as.numeric(x$n) && abs(new$i - base$i - x$i) < 1 && abs(new$o - base$o - x$o) < 1, sprintf("%s rows, in $%.6e, out $%.6e", new$n, new$i, new$o))
for (m in c("sc_events_source.txt", "sc_events_coinset.txt")) file.copy(file.path(env_req("SCD"), m), file.path(OUT, m), overwrite = TRUE)
say(R, "corrected events md5 %s", md5(F)); flush_report(R); cat("GFIX_BUILD_COMPLETE\n")
