# t03_plan.R -- T3's frozen plan and settings. Every T3 job sources this file and pins its md5, so what ran is what was planned.
#
# ADDITION AFTER RESULTS, dated 2026-11-06, about 13:00 PST, on the coordinator's instruction: a second arm on corrected events, reported side by side with
# the certified arm. This copy is that arm's plan. The certified arm's plan stays byte-identical at ../t03_plan.R (md5 19a012cd), which its jobs pin; everything
# below this block is that frozen text and those settings, unchanged.
#   WHY. Task 4 established that the deduplication key collapsed genuine identical Transfer logs. On certified events about $47bn of inventory at Coinbase 10 USDC
#        never leaves. FIFO has to work through it and LIFO never touches it, so a FIFO-to-LIFO gap measured there is partly a measurement artefact and can overstate
#        allocation sensitivity. Phantom inventory confounds comparisons between rules, not only their levels.
#   WHAT HAD BEEN READ WHEN THIS WAS WRITTEN. The Stage 3 order sample's results on certified legs and K, the on-chain balance check added after it, and task 4's
#        REPORT.md. The relay was closed, so no certified rule comparison, gate report or merge output had been read.
#   INPUTS, neither adopted. Events $M/reviewer_20261106/t04/gfix_ab/events/sc_events.parquet (c54d8080): certified events, restored copies, second-address legs.
#        Opening stock gfix_ab/net/sc_init_balance.csv, column init_used: that file comes from a plain collect, so it has no init_used_adopted. Gate: 246 pairs, 10
#        negative, about $100 clipped. Output under $M/reviewer_20261106/t03/corrected.
#   KEPT. The same rules, principal outcome, decision labels and margins. The engine, gate and aggregation scripts are byte-identical to the certified arm's.
#   CHANGED, for this arm only. Gate 1 reads against task 4's collect gfix_ab/net (pieces, aft_agg, aft_boot.rds with its own token levels and spline knots, top-five
#        file), with the same checks; the printed numbers are the certified arm's and are not gated here. Gate 12 does not apply: no v26-style collect exists on these
#        events, so the V26 rule runs from the engine alone and its code path is gated on the certified arm only. The chunk map comes from these events' own sizes.
#        Order sample: the same draws, re-read on corrected legs and K. They were drawn in proportion to certified dollars, so the corrected estimate reweights each
#        draw by corrected over certified dollars, with the frame's coverage of corrected dollars stated.
#
# PROVENANCE. Fixed 2026-11-06, before any alternative rule was computed. First written 10:31 PST as a plain-text file; moved here the
# same morning on the coordinator's instruction, still before any alternative was computed, with the same substance. Anything added
# after results is labelled "added after results" where it is reported, and is not added to this file.
#
# KNOWN WHEN THIS WAS WRITTEN. The reconnaissance probe (job 13778870) read schemas and event-table sizes only. The memory file
# oct10-v27-netting-rule.md already records the older v26 collect: same block 0.1858, 1 day 0.6609, 7 days 0.8824, anomalous $118.85bn.
# Those four numbers were therefore known before this plan. No other alternative's result had been read.
#
# ADDED BEFORE RESULTS, from the coordinator: task 4 reports that the deduplication key collapses genuine identical transfers inside one
# transaction, and that restoring them reconciles the Balancer Vault's on-chain balance. T3's rules all stay on the certified events
# (56952e48), so they stay comparable with the certified FIFO baseline; the coordinator quantifies the correction separately. T3 did not
# verify that finding. The anomalous class is described accordingly.
#
# 1. QUESTION AND CLAIMS. Which printed claims depend on how fungible outflows are assigned to earlier receipts? Claims under test (t00):
#    C2 (31.3% same block, 68.4% within 24 h, 90.3% within 7 days; 99.9% market maker, 85% exchange), C3 (96% within 7 days without the
#    top five), C6 (DeFi 93% arrival-block plus median ratio 16.8; bridges 33% plus 36.5). Estimands E2 and E3.
#
# 2. HELD FIXED ACROSS EVERY RULE.
#    - Events $SCD/sc_events.parquet (56952e48), window 2020-01-01 to 2025-01-01, 19 tokens, each wallet-token pair separately,
#      self-transfers already excluded by the collector.
#    - Block key = timestamp (the collect's gate shows one block per timestamp). Durations at block-timestamp resolution, seconds.
#    - Opening stock = init_used_adopted of $CFN/sc_init_balance.csv (538654b9). A separate undated lot, dated to no receipt, never in a
#      numerator, a denominator or the AFT.
#    - Denominator = all recorded in-window inflow, $5,768.4bn. Anomalous and unmatched inflow stay in it.
#    - Roles wallet_roles.csv (978de708). Top five = the certified sc_wallet_summary.csv ranking on inflow, which no rule can change.
#    - Censoring at 2025-01-01.
#    - AFT: lognormal, dollar weights, role reference Unidentified, the certified token levels, frozen sp4 knots, all read from
#      $SCN/aft/aft_boot.rds (8db9f84b). aft_lib.R unchanged (38538a87).
#    DEFICIT RULE. The running balance is taken at block resolution. Within a block, an outflow that inventory cannot fund takes the same
#    block's inflow first, then becomes a debt repaid by later inflow. Debts are the anomalous_negative class: excluded from numerators
#    and the AFT, kept in the denominator. By algebra, anomalous dollars per pair are identical under every rule except the v26
#    comparator. This is a gate.
#
# 3. THE RULES: the table RULES below. PROP_NOPRI changes two choices at once and is labelled so; it is the third number of the work
#    order's worked example and the closest analogue of Mattsson's well-mixed rule. Under LIFO the same-block inflow is the newest lot, so
#    "no priority" and "block priority" coincide; no separate LIFO row is needed. V26 reuses $SCD outputs and is not rerun as a result:
#    the engine reproduces it as a gate of the older-first code path. If it reproduces, its definition differs from OLDER only in the
#    deficit rule, and that is reported.
#    PROPORTIONAL, EXACT METHOD. An outflow x from pool P scales every lot in the pool by f = 1 - x/P, so lot j's remainder at time t is
#    a_j times the product of f since t_j, a closed form. Shares at horizons need no pairwise enumeration. Exit moments for the AFT are
#    binned in log hours at width w = 0.02 using each lot's survival at the bin edges: W is exact; S1 and S2 use bin midpoints, so y is
#    wrong by at most w/2. The bound is verified against exact pairwise sums on every pair with lots x outflows <= 2e7, and by refitting
#    at w = 0.04. Fractional pieces are bookkeeping, not ancestry, and are not independent observations.
#
# 4. STAGE 0 AUDIT (full cohort, block resolution). Residual outflow R = the blocks' net outflow after same-tx and same-block pairing.
#    Split: funded by a later inflow or never funded (anomalous + terminal shortfall), where no vintage choice arises; and
#    inventory-funded, then nested: (a) E_ledger, at least two ledger-feasible vintages, counting net-inflow blocks since the balance last
#    reached zero, plus stock while the balance has not touched zero (rule-free); (b) E_state, at least two lots present in the FIFO
#    state; (c) E_partial, at least two lots and the outflow smaller than inventory, so the allocation among present lots is not forced.
#    Vintages count above a floor: primary $1, the paper's leg floor; secondary $1e-6. Dollars beside counts; counts are not gated.
#    Paired blocks, separately: r > 0 and s > 0. Dollars min(r, s), split by whether older inventory K (balance before the block, positive
#    part) is present, whether K covers s, and the same-tx versus cross-tx part. O = sum min(r, (s - K)+) is the zero-duration mass that
#    survives older-first, a closed form the OLDER run must reproduce.
#    Mechanisms: the top 20 wallets by exposed dollars with role and name tag, by role and pooled. Also the realised reassignment: half
#    the summed absolute difference, per (wallet, token, inflow block, outflow block), between FIFO and LIFO matched dollars.
#
# 5. TRANSACTION AND LOG ORDER. Schema inspection, done: $ETH/erc20, $ETH/erc20_dedup and $ETH/tx carry no transaction index and no log
#    index. A full-cohort transaction-order or log-order reconstruction is NOT AVAILABLE from the certified data, and none is run. tx.nonce
#    orders one sender only and fee fields are not an execution order. Stage 3 diagnostic, sampled from public RPC, read-only and cached,
#    reported as a sample and never as a rule run: settings ORDER below.
#    - Cross-transaction layer: probability-proportional-to-dollars sample with replacement of wallet-token-block units, weighted by
#      cross-tx same-block dollars. eth_getBlockByNumber gives transaction order; walk the transactions so that earlier unmatched inflow
#      funds later outflow. Estimand: dollar share of cross-tx same-block pairing that is chronologically feasible.
#    - Same-transaction layer: the same design over wallet-token-transaction units weighted by same-tx dollars.
#      eth_getTransactionReceipt gives log order. Estimand: dollar share of same-tx pairing in which the inflow log precedes the outflow log.
#    - Mean of the unit ratios, with a normal 95% interval from the sample standard deviation, because PPS with replacement makes that
#      unbiased for the dollar share. Failed fetches are reported and not replaced. A unit whose RPC logs disagree with the event table is
#      counted and reported. If no public node serves these blocks, this is said and the diagnostic is dropped.
#
# 6. OUTPUTS FOR EVERY RULE. Pooled and by role, on all recorded inflow: same-block, 1 h, 24 h and 7 d shares; matched, censored, anomalous
#    and unfunded dollars; stock drawn and held; duration summaries (dollar-weighted p25, p50, p75, p90 of positive matched durations,
#    median over matched, median over all inflow, mean positive duration); excluding the top five, 7 d and 24 h shares. A point refit of
#    the lognormal AFT. NO FIFO INTERVAL IS ATTACHED TO ANY ALTERNATIVE. No bootstrap is run.
#
# 7. GATES (hard unless stated; a failure stops and is diagnosed).
#    Local, before any cluster run: unit-level oracle in plain R against the engine on random histories (FIFO, LIFO, older-first, deficits,
#    stock, resets); brute-force pairwise oracle against the proportional closed form; the real sc_holding_collect.R on a production-schema
#    fixture against the engine (NETTING=tx_block = FIFO_BASE, unset = V26); identical-rule identity cases; zero-inventory resets; the
#    counterexample (receive 100 at 0, 100 at 5; send 100 at 6, 100 at 10: FIFO 6, 5; LIFO 1, 10; means equal; horizon 2 FIFO lower,
#    horizon 7 FIFO higher); the worked example; negative controls showing each gate trips on planted corruption, for its own reason.
#    Cluster:
#     1. BASELINE FIRST. FIFO_BASE through the unmodified aft_aggregate.R reproduces certified agg_wallet_year, agg_exit, agg_cens cell by
#        cell and the coefficients and sigma to 1e-7. The printed 31.3, 68.4, 90.3 and 5,768.4 within half a printed unit, also 67.6, 1.0,
#        0.2, 99.9, 85, 96, 93 (on eligible inflow) and 33. No alternative is read until this passes.
#     2. Block conservation for every piece-based rule and every wallet-token block: pieces out of a block sum to its outflow, pieces into
#        a block sum to its inflow, against an independent SQL read of the events. Tolerance scales with the pair's gross flow (trap 52).
#     3. Never over-allocate an inflow: gate 2's inflow side, plus no negative piece.
#     4. No future funding: matched dollars with out < in = 0; same-block dollars per block <= min(r, s).
#     5. Denominators: recorded inflow per wallet-year identical across rules, relative 1e-9.
#     6. Stock: total stock lot dollars per pair = the certified stock; no stock dollar in a numerator.
#     7. Anomalous and unfunded dollars per pair equal baseline's under every rule (not V26).
#     8. Exposure identity, rule-free: sum of amount x duration over all pieces = integral of the running balance, per pair.
#     9. Same-block dollars under LIFO_S1, LIFO_S2, PROP_S1, PROP_S2 = baseline's; under OLDER = closed form O.
#    10. Proportional: per-pair lot sum at window end = final balance; per-block conservation at 64 evenly spaced outflow blocks per pair
#        and at every block for pairs with at most 2,000; lot exit bins + remainder = lot, no negative bin. Report the largest error
#        relative to the pair's gross flow.
#    11. AFT: each fit converges from two starts (default and from baseline) with role coefficients within 1e-6.
#    12. V26: engine reproduces $SCD/aft_agg/agg_wallet_year (dollars, not the same_tx flag) and $SCD/aft/aft_boot.rds main coefficients on
#        its own basis.
#
# 8. DECISION RULE, STATED IN ADVANCE. Principal outcome: pooled 7-day share of all recorded inflow. Secondary: pooled 24 h and same-block
#    shares; top-five-excluded 7 d share; the DeFi and bridge median ratios and their same-block shares. Coverage: all 3,413 pairs.
#    Comparison: each rule minus FIFO_BASE, descriptive.
#    Labels, using the exploratory working margins of code/stability_20261104/ (2 percentage points; factor 1.2 on median ratios). They name
#    the size of a point difference and are not equivalence tests.
#    - Fixed by construction: cannot move under that rule, so it is no evidence about the convention.
#    - Small across the checked rules: every alternative in the group is within the margin.
#    - Conditional on residual order: LIFO_* or PROP_S* moves it beyond the margin.
#    - Conditional on block priority: OLDER, OLDER_TX or PROP_NOPRI moves it beyond the margin.
#    Qualitative statements are checked separately across all rules: majority within 7 days (share > 0.5); majority within 24 h;
#    top-five-excluded 7 d share above 0.5; DeFi and bridge ratios above 1; DeFi same-block share above 0.5.
#    FIFO may stay the stated convention whatever comes out. The output is which printed claims must be read as conditional, and on which
#    choice. A paired wallet bootstrap is recommended only if the authors want an inferential claim about rule differences. FIFO and LIFO
#    are not bounds, and similar point estimates are not equivalence.

RULES <- data.frame(stringsAsFactors = FALSE,
  code        = c("FIFO_BASE", "LIFO_S1", "LIFO_S2", "PROP_S1", "PROP_S2", "OLDER", "OLDER_TX", "PROP_NOPRI", "V26"),
  stage       = c("baseline", "1 primary", "1 secondary", "2 primary", "2 secondary", "3 primary", "3 secondary", "3 tertiary", "comparator"),
  kind        = c("stack", "stack", "stack", "prop", "prop", "stack", "stack", "prop", "stack"),
  order       = c("FIFO", "LIFO", "LIFO", "PROP", "PROP", "FIFO", "FIFO", "PROP", "FIFO"),
  priority    = c("tx_block", "tx_block", "tx_block", "tx_block", "tx_block", "older", "older_tx", "none_mixed", "older"),
  stock       = c("first", "first", "last", "first", "mixed", "first", "first", "mixed", "first"),
  debt_first  = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE),
  group       = c("baseline", "residual", "residual", "residual", "residual", "block", "block", "block", "comparator"),
  choices_changed = c(0L, 1L, 2L, 1L, 2L, 1L, 1L, 2L, 2L))

PLAN <- list(
  wstart_s = 1577836800, wend_s = 1735689600, week0_s = 1577664000,      # 2020-01-01, 2025-01-01, 2019-12-30, UTC
  h_sec = c(60, 300, 900, 1800, 3600, 7200, 10800, 21600, 43200, 86400, 172800, 259200,
            604800, 1209600, 2592000, 5184000, 7776000, 15552000, 31536000),  # aft_lib.R's H_SEC
  floors = c(primary = 1, secondary = 1e-6),   # vintage-count floors, dollars
  ybin_w = 0.02, ybin_w_coarse = 0.04, y_lo = -8.30, y_hi = 10.72, cbin = 0.001,
  exact_limit = 2e7, checkpoints = 64L, every_block_limit = 2000L,
  margin_pp = 2, margin_ratio = 1.2,
  n_chunks = 24L,
  reports = c(same_block = NA, h1 = 3600, h24 = 86400, d7 = 604800),
  roles = c("Bridge", "Centralized exchange", "DeFi protocol", "Market maker", "Other (labeled)", "Unidentified"),
  ORDER = list(n_cross = 1500L, seed_cross = 20261106L, n_tx = 1500L, seed_tx = 20261107L))
