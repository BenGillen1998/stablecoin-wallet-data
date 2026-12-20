# Transaction-first FIFO and the existing OLDER_TX reconstruction

Internal algorithm audit, 2026-11-23. No manuscript, reconstruction output or cluster job is changed by this note.

## Conclusion

For a feasible wallet–token ledger, **reserve same-transaction matches, then consume opening inventory and dated receipts in FIFO order** produces the same allocated amounts by arrival/departure **block timestamp** whether residual transactions are processed in their actual order or batched by block with older inventory consumed first. This is exactly the existing corrected `OLDER_TX` rule. Receipt identifiers within one timestamp are not preserved, but the paper's duration, dollar-weight, category, token, arrival-week and censoring summaries do not use those identifiers.

There is no need to invent a transaction-index requirement merely to calculate this block-resolution accounting convention. The equivalence is conditional on ledger feasibility, however: block-level conservation alone does not prove that the observed transfers and recorded opening stock are feasible at every actual transaction boundary. A block-batched rule remains well defined on its aggregate data even when those finer details are unavailable.

## Definitions and conditions

Work separately for one wallet and token. In block b, transactions j have nonnegative recorded receipts r_j and outflows s_j, all assigned timestamp t_b. Reserve

    m_j = min(r_j, s_j),   r'_j = r_j - m_j,   s'_j = s_j - m_j.

Thus each residual transaction has inflow or outflow, never both. Let

    T_b = sum_j m_j,   R_b = sum_j r'_j,   S_b = sum_j s'_j,

and let K_b be the nonnegative inventory entering the block. Its queue contains any still-available undated opening stock first, followed by dated receipts in chronological order. The theorem assumes:

1. Both algorithms use identical token/amount records, transaction groups, opening stock, study window, exclusions and block timestamps.
2. Blocks have their chronological order and a common timestamp within each block. FIFO, not LIFO or proportional allocation, applies to residual dated inventory.
3. The transaction-order residual path is feasible: for every prefix k of the actual transaction sequence,

       K_b + sum_{j<=k}(r'_j - s'_j) >= 0.

   Because r'_j - s'_j = r_j - s_j, this is exactly the transaction-boundary balance condition before matching. It does not claim feasibility at every individual transfer log after redefining those logs through the same-transaction matching convention.
4. No unpaid deficit is carried into the block. Missing opening inventory or omitted transfers can violate this condition.
5. Outputs are compared after aggregating allocations by wallet, token, arrival timestamp, departure timestamp/censoring, opening-stock flag and same-transaction versus other-match classification. No transaction-specific covariate or receipt identity is part of the target summary.

## Proposition and proof

In any feasible transaction order, all K_b units of pre-block inventory precede all new residual receipts under FIFO. Consequently the S_b residual outflow consumes exactly

    L_b = min(K_b, S_b)

from the pre-block queue. Splitting this draw over several transactions consumes precisely the same FIFO prefix of that queue as one batched draw. Each old lot therefore contributes the same amount with its original arrival timestamp and departure timestamp t_b in both implementations. Opening-stock amounts and their undated status agree as well.

If S_b exceeds K_b, the remaining outflow consumes current-block receipts in amount

    C_b = max(S_b - K_b, 0).

Prefix feasibility guarantees that the receipts required by each withdrawal have already arrived. End-of-block feasibility gives R_b >= C_b. Their individual identities can depend on transaction order, but every one has arrival and departure timestamp t_b. They therefore contribute the same zero-duration mass in the block-batched representation.

At block end, both implementations retain the same tail of the pre-block FIFO queue, of amount max(K_b-S_b,0), and append current-block receipts of total amount R_b-C_b at timestamp t_b. The within-block receipt identities may differ; their aggregate dated queue is identical. Same-transaction matches contribute the common reserved amount T_b and never enter either queue. Induction over blocks proves equality of all dated allocations, ending inventory and right-censored amounts at the observation boundary.

In particular, the total non-opening-stock zero-duration amount in block b is

    Z_b = T_b + max(S_b-K_b,0).

The existing engine writes the more general expression

    Z_b = T_b + min(R_b, max(S_b-K_b,0)),

which agrees with the preceding formula on feasible blocks. The minimum also describes how much can be paired when the aggregate ledger is deficient; it does not make an infeasible history feasible.

The conclusion applies to every feasible ordering consistent with the same transaction aggregates. Therefore one need not know which feasible ordering occurred to obtain these timestamp-level summaries. It does not imply that every possible ordering is feasible.

## Connection to the current implementation

The inspected code is `code/reviewer_tasks_20261106/t03_allocation/corrected/t03_engine_lib.R`, MD5 `d57667e334b52300453f0552e8f73986`.

- `t03_io_lib.R::copy_blocks` groups first by wallet, token symbol, transaction and timestamp, then exports block totals `mtx=sum(min(i,o))`, `rrem=sum(i-min(i,o))`, and `srem=sum(o-min(i,o))`.
- `t03_plan.R` sets `OLDER_TX` to FIFO, `priority=older_tx`, `stock=first`, `debt_first=FALSE`.
- `stack_engine_`, priority 3, emits `mtx` as same-transaction zero-duration matches; drains opening stock and older FIFO lots; pairs any remaining outflow with residual current-block inflow; then carries residual receipts forward.
- `t03_gates_lib.R::piece_checks` independently checks the stated `Z_b` expression, receipt/outflow conservation, opening-stock conservation and exposure identities.

This is an accounting equivalence, not a validation of every input record. The retained order audit samples transactions/blocks; it does not certify all actual transaction-boundary balances for the full cohort. Reusing existing OLDER_TX therefore means reusing its existing audited block-resolution rule and exclusions, not claiming a newly validated log-order reconstruction.

## Toy examples and limits

**Feasible batching example.** Enter a block with 6 old units. Its residual transactions receive 5, send 8, receive 4, send 3. Transaction-order FIFO uses 6 old units and 5 current-block units; 4 current-block units remain. Block batching has R=9, S=11, K=6 and gives exactly those amounts. Reordering to send 3, receive 5, send 8, receive 4 is also feasible and changes no timestamp-level output.

**Receipt identity is a finer question.** With no opening inventory, receipt A supplies 3 units and receipt B supplies 7 in one block before an outflow of 5. Transaction-order FIFO selects A's 3 and B's 2. The batched output records 5 units arriving and departing at that block timestamp and 5 left from the block; it need not retain which receipt supplied them. Token, wallet category, arrival week, duration and censoring are unchanged. A new analysis using receipt counterparty or transaction-level covariates would need finer information.

**Block feasibility does not imply prefix feasibility.** Start at zero; transaction 1 sends 5 and transaction 2 receives 5 in the same block. The block closes at zero, and batching records 5 zero-duration units. A chronological ledger cannot fund transaction 1. This could signal missing opening stock, omitted transfers or an incorrectly specified order. It cannot justify negative actual token balances. The reverse ordering is feasible and has the same aggregate block records, so aggregates alone cannot distinguish the cases.

**Opening stock must agree.** In the preceding example, correct opening stock of 5 makes the send-then-receive order feasible. FIFO then consumes opening stock and leaves the new 5 units; it does not assign the new receipt to that outflow. Incorrectly setting opening stock to zero changes both allocation and interpretation.

**Same-transaction matching remains a convention.** Begin with 5 old units; within one transaction send 5 and receive 5. Transaction-first matching reserves 5 zero-duration units and carries the old 5 onward. Literal transfer-log FIFO instead spends the old 5 and retains the new receipt. Both end at the same balance. Atomicity motivates treating the completed transaction as one operation, but does not identify which tokens funded its earlier transfer.

**Same-block-first is a different rule.** Enter a block with 100 dated units, then receive 80 and send 80 in separate transactions. OLDER_TX consumes 80 old units and retains 80 new plus 20 old. The former block-priority baseline matches the new 80 immediately and leaves the old 100. This is the intended sensitivity comparison, not a disagreement between two implementations of transaction-first FIFO.

**Deficits need their existing explicit treatment.** If an earlier block sends 5 without stock or receipts and a later block receives 5, no ordinary feasible FIFO path exists. The engine's debt queue can classify an amount as `anomalous_negative` or `unfunded_outflow`; those classes and exclusions are outside the feasible-history theorem. Nor do end-of-window balance checks prove all earlier prefixes feasible. Existing missing-ledger/deficit rules should be retained and reported rather than silently repaired through chronology or ignored.

## Verification

`test_block_batch_equivalence.R` compares the actual pinned OLDER_TX engine against an independently written transaction-sequential FIFO oracle. It aggregates by timestamp and flags, tests feasible toy and randomly generated histories, and exercises infeasible-prefix and alternative-priority counterexamples. It performs no empirical reconstruction or model fitting and does not establish full-cohort transaction-order feasibility.

Run from the repository root:

```powershell
& 'C:/Program Files/R/R-4.5.1/bin/Rscript.exe' code/transaction_fifo_20261123/audit/test_block_batch_equivalence.R
```

Result on 2026-11-23: passed 1,000 feasible random histories and the toy, infeasible-prefix, opening-stock, different-priority and earlier-deficit controls. The oracle and existing engine agreed exactly on integer amounts aggregated by timestamp and flags.
