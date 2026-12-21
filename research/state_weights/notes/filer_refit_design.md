---
title: "Per-year national filer refit (S40) — design and open forks"
role: notes
workstream: state_weights
status: open
updated: 2026-09-28
sot: research/state_weights/plan.md
supersedes: []
superseded_by: null
---

# Per-year national filer refit (S40) — design and open forks

Phase 3b step 3 (`research/state_weights/plan.md` §5a). The targets exist:
`resources/filer_refit_targets.csv` (3,453 targets over TY2017–2023, about
490 a year), built and gated by
`research/state_weights/filer_refit/01_refit_targets.R`. This note is the
design for fitting TY2018–2023 filer weights to them, with the forks that
need JI's call before code.

## What changes

`compute_weights_for_year()` (`src/project_puf.R`) gives each 2017 filer, for
2018–2023, its 2017 weight times one factor per filing status × age group
(Pub 1304 Table 1.6 counts relative to 2017). The refit keeps that as the
**prior** and adjusts each year's filer weights to hit, per year:

| Source | Targets / year | What it adds |
|---|---|---|
| `t16` | 423–443 | status × age × AGI class (combined cells as blocks) — the core |
| `t16_u18` | 12–18 | under-18 returns by AGI — the only age split the status blocks lack |
| `t14_wages` | 19 | returns with wages by AGI |
| `t17_all`, `t17_wages` | 12 + 12 | dependent returns, all and with wages, by AGI — where the TY2023 excess sits |

Non-filers are untouched (their weights are the pool's own, S22), so the S21
partition — filing adults + pool adults + netting = SSA-area adults — still
holds as long as the status × age totals are hit (they are targets).
Filers after 2023 grow from the 2023 weights, so the refit reaches every
projected year.

## The three things that make it harder than the 2017 LP

1. **No AGI on an aged record.** The 2017 LP classes records by the PUF's
   `E00100`. An aged record has only components. 2017 AGI is recoverable
   exactly — `process_puf.R` defines `other_inc` as AGI less its published
   components — but two components need tax calculation in later years:
   taxable Social Security (`E02500`; the file carries gross) and the
   capital-loss limit. Both live in Tax-Simulator.
2. **Incomes depend on weights.** From 2020 each variable's intensive factor
   divides by an extensive factor computed from the weight ledger
   (`build_factor_rows_2020plus()`), so reweighting changes incomes, which
   changes AGI classes.
3. **Scale.** 207,692 filer records × ~490 targets × 6 years. The 2017 LP
   (`lpSolve`, minimize Σ|δ| within tolerance bands) solves ~1 year once;
   run time at this size is unmeasured.

## Forks for JI

**F-A. Fit method.** (i) The 2017 LP (`reweight_lp()`): consistent with the
base year, but its solutions sit at corners — many records at their bounds.
(ii) Calibration: minimize the divergence from the prior (entropy/raking)
subject to the targets — smoother weights, closer to what Phase 1 chose for
the state split. *Recommendation:* build both and bake them off on the same
targets (the pattern of Phase 1 and Phase 3). Separating metrics: held-out
fit (Table 1.4 counts by AGI for items not targeted — interest, dividends,
pensions, Social Security, self-employment — and HT2's national sums), weight
quality (Kish effective sample size, max weight ratio to prior), and
year-over-year weight change of a persistent record.

**F-B. AGI on aged records.** (i) A proxy: the 2017 AGI identity with
taxable Social Security at the record's own 2017 taxable share of gross and
capital gains uncapped. (ii) Tax-Simulator's computed AGI on the aged file —
exact, but a cross-repo loop (Tax-Simulator runs on Tax-Data's output).
*Recommendation:* (i), validated two ways: in TY2017 against `E00100`
(class agreement of proxy vs true AGI, record by record), and in TY2023 by
comparing proxy-class counts against a Tax-Simulator AGI run on the current
vintage, once.

**F-C. The weight–income loop.** Fixed-point iteration: fit on the current
factors, rebuild factors from the new weights, reclassify, refit; stop when
class counts move < 0.1%. *Recommendation:* iterate, expecting 2–3 rounds
(the extensive factors move by count, not by amount).

**F-D. Tolerances.** The 2017 LP uses ±0.5% on AGI classes and ±1% on
status totals. Table 1.6 blocks in thin cells are small numbers.
*Recommendation:* ±0.5% for the status × age totals (so the S21 assertion
holds), a floor in returns for small cells, and report per-source misses.

## Findings, 2026-09-27

### The AGI proxy works (F-B settled)

`src/agi_proxy.R`, scored by `filer_refit/02_agi_proxy_check.R` against
Tax-Simulator's own AGI on the same records (baseline run `phase0_s33`, on
Tax-Data vintage `2026092220_s33_scratch`; `E00100` is no benchmark, since
`create_2017_puf.R` rescales the components but never ages it):

| TY | same Table 1.6 AGI class | within $100 or 1% | same class, AGI < $25k |
|---|---|---|---|
| 2017 | 99.0% | 97.0% | 99.0% |
| 2019 | 99.0% | 97.0% | 98.9% |
| 2023 | 98.9% | 96.4% | 98.9% |

(weighted filers; the note's total-income proxy scores 80–81% on the same
class and 72% below $25k). Taxable Social Security matches on 99.0% of
records, net capital gain on 100%, above-the-line deductions on 98–99.5%.
The main residual is by design: Tax-Simulator keeps only a *net gain* of
partnership + S corporation income, the proxy the allowed net either way
(Schedule E $767B against $889B in TY2017).

### The 2017 base weights are bang-bang (changes F-A, and the scope)

Scored by that same AGI, the TY2017 file's returns by class miss Table 1.4
in an alternating pattern inside each targeted $10k band — $1–5k 13.5M
against 9.75M, $5–10k 7.2M against 10.8M, $10–15k 15.4M against 11.6M,
$15–20k 6.6M against 10.7M — while the coarse bands the 2017 LP targets
($1–10k, $10–20k, $20–30k, `config/target_info/baseline.csv`) come out
right (20.7M against 20.5M). The cause is the LP itself:
`resources/cache/lp/weight_deltas.rds` puts **every one of the 207,692
records at a bound — 62% at ×0.34, 38% at ×1.66, none at 1**, because the
objective `set.objfn(lprw, rep(1, nrow(lhs)))` (`src/reweight.R`) minimizes
the *sum* of the multipliers, not their distance from 1. Inside a
constraint cell the choice of which records get ×1.66 is arbitrary with
respect to anything untargeted, and neighbouring records' weights differ
~5×. Records per $1k of AGI are smooth; weight per record steps at the
fine class bounds.

Consequences:
- **F-A.** The LP arm as written is out: it would reproduce this pattern
  every year. An LP arm needs a real objective — minimize Σ|δ − 1| (split
  positive and negative deviations) — or the calibration arm alone.
- **Scope.** Every later year's prior inherits the 2017 weights, so a
  2018–2023 refit starts from them. The targets file already covers TY2017;
  refitting TY2017 by the same method (from the pre-LP weights) would fix
  the base, and change every year of the file. JI's call.

### The bake-off (TY2017 and TY2023; 2026-09-27)

Scripts `filer_refit/03_refit_fit.R` (arms), `04_refit_score.R` (scores;
`results/refit_bakeoff_metrics.csv`, `refit_bakeoff_heldout.csv`); Slurm fits
27657706/08/09 and scoring 27657712 on vintage `2026092220_s33_scratch`. TY2017
starts from the weights before the 2017 LP (recovered exactly: the cached
multipliers divide out to the PUF weight times one of 76 cell factors); TY2023
from each arm's own TY2017 fit times the status × age factors. Arms: `lp`
(minimum prior-weighted |ratio − 1|, elastic bands), `cal1` / `cal100`
(entropy calibration, soft penalty λ = 1 / 100); ratios bounded to 0.2–5×.

| | TY2017 current | TY2017 lp | TY2017 cal1 | TY2023 current | TY2023 lp | TY2023 cal1 |
|---|---|---|---|---|---|---|
| targets within band | 19.3% | 96.7% | 96.7% | 14.2% | 97.5% | 97.5% |
| held-out MARD (Table 1.4, 7 untargeted items × class) | 16.3% | 6.8% | **6.7%** | 23.5% | 14.8% | **14.6%** |
| Kish ESS | 75,600 | 97,600 | **110,000** | 73,800 | 69,500 | **105,000** |
| lumpiness (weight/record step, $1k bins) | 0.069 | 0.025 | **0.019** | 0.065 | 0.045 | **0.019** |
| records at a ratio bound | — | 6.5% | 0.02% | — | 10.9% | 0.01% |
| wage filers, AGI $1–10k (IRS 15.22M / 9.56M) | 15.2M | 15.3M | 15.2M | 13.3M | 9.61M | **9.56M** |
| dependent wage filers, AGI $1–10k (IRS 6.75M / 3.75M) | 7.06M | 6.75M | 6.75M | 6.69M | 3.73M | 3.75M |

(`current` is the vintage's weights; the "within band" for current and the
prior is low because neither was fit to these targets.)

- **Every arm hits the targets the records can reach.** The misses are the
  under-18 targets — **no filer record is under 18**; the file's youngest
  primary is 18 (3.01M returns at 18 in TY2017), though SOI counts 1.8–2.2M
  under-18 returns a year — and 11 cells of 3–92 returns.
- **Calibration wins on everything untargeted**: held-out fit (marginally),
  and weight quality clearly — higher effective sample size, a third of the
  LP's lumpiness in TY2023, and almost no records at a bound, where the LP
  again parks 6.5–10.9% of them (a corner solution, now sparse).
- **cal1 ≈ cal100** on every metric; cal1 moves weights slightly less
  (TY2023 median ratio 0.972 against 0.948). **Recommendation: cal1.**
- **The low-income gap closes**: TY2023 wage filers at AGI $1–10k 13.3M →
  9.56M (IRS 9.56M), dependents 6.69M → 3.75M (IRS 3.75M).
- Caveats: L-BFGS stopped at its iteration limit (5,000) with targets met;
  TY2023 incomes are the vintage's, so the weight–income loop (F-C) is not
  yet applied; held-out MARD in TY2023 (14.6%) is still well above TY2017's,
  which the loop and the income aging may explain.

### The pipeline vintage (2026-09-27)

(Added 2026-12-21: this vintage's files were deleted to free space. The later
`2026092720_filer_refit_v2` is kept.)

`2026092712_filer_refit` (Slurm 27674983 at `ca50397`, 3h33m, exit 0 with its
done marker): the `s33` vintage's code and model caches (loaded,
`TAXDATA_ESTIMATE_MODELS=0`) plus the refit. The pipeline's
`refit_filer_year()` reproduces the bake-off's TY2017 cal1 weights exactly
(max relative difference 0; Slurm 27668866). The weight–income loop settled in
2 rounds (class totals moved 0.093% of returns; the largest single class,
a thin one, 2.4%) after a first build with a 4-round cap on the
single-class move could not meet it (27668865, cancelled). Diagnostics:
`filer_refit/05_vintage_diagnostics.R` (Slurm 27681017),
`results/vintage_diag_*.csv`, against `2026092220_s33_scratch`:

- **AGI classes match Table 1.4.** Mean error over classes, all returns:
  13.2% → 0.07% (TY2017), 12.1% → 0.02% (2019), 12.8% → 0.41% (2023);
  returns with wages 15–17% → ~0. The ±30–55% alternation inside each $10k
  band is gone.
- **Total filers now equal the IRS count**: 152.90M / 157.79M / 160.60M
  against SOI's 152.9M / 157.8M / 160.6M; before, 0.5% short. So the S21
  partition's soft gap rises from 0.3% to 0.7–0.9% because filers rose to the
  IRS count, not past it. Non-filers are unchanged through 2023.
- **The low-income headline closes**: TY2023 wage filers at AGI $1–10k
  13.29M → 9.56M, dependents 6.69M → 3.75M, filers 18–25 8.66M → 5.70M.
- **Tripwire clean**: in TY2017 and 2019 only the weight, the consumption
  columns (benchmarked to PCE on the weights) and `q_death1/2` (ranked by
  weighted income percentile) change; TY2023's 141 changed columns are the
  2020+ extensive income factors and wealth, both weight-dependent by design.
- **TY2017 income amounts drifted (resolved in v2, below).**
  `create_2017_puf.R` rescaled amounts to SOI by AGI group on the LP's
  weights, so with the refit weights the totals drifted from Table 1.4:
  wages +0.2%, Social Security −0.9%, pensions +0.9%, dividends −0.4%,
  interest +7.1%, **business net income +22.9%**. Error over AGI classes
  improved for wages (7.7% → 2.3%), Social Security (19.3% → 7.4%) and
  pensions (16.6% → 11.7%) and worsened for interest (7.8% → 13.1%),
  dividends (6.5% → 10.2%) and business income (16.6% → 30.3%).

### The v2 vintage: TY2017 calibrated before the rescaling (2026-09-28)

`2026092720_filer_refit_v2` (Slurm 27709129 at `699515e`, exit 0 with its
done marker) carries the fix at `e7646f6`: `create_2017_puf.R` calibrates the
pre-LP weights to the Pub 1304 targets, classing records by `E00100` (the
rescaling's AGI basis), and rescales amounts on those weights; the LP is gone.
`refit_filers_2017.R` then refits by the AGI proxy starting from the stage-1
weights, so the weights move as little as possible from those the amounts
were rescaled on. Diagnostics (Slurm 27709130),
`results/2026092720_filer_refit_v2/vintage_diag_*.csv`, against the same
`s33` vintage:

- **TY2017 totals sit on Table 1.4**: business net income +0.3% (first
  vintage +22.9%), interest +0.4% (+7.1%), wages +0.5%, dividends −0.6%,
  Social Security +0.1%, pensions +2.8% (the largest gap left). Error over
  AGI classes now improves on `s33` for every series: wages 7.7% → 0.7%,
  Social Security 19.3% → 1.6%, pensions 16.6% → 3.3%, interest 7.8% →
  4.2%, dividends 6.5% → 5.3%, business income 16.6% → 10.6%.
- **The first vintage's count results hold**: AGI class error 0.06% /
  0.02% / 0.49% (TY2017 / 2019 / 2023), wage returns ~0 (0.31% in 2023);
  filers 152.90M / 157.79M / 160.60M; TY2023 wage filers at AGI $1–10k
  9.56M, dependents 3.75M, filers 18–25 5.68M.
- **Tripwire, as designed**: TY2017 and 2019 now change 99 columns (11 in
  the first vintage), because the rescaling runs on the new weights and 2019
  ages from 2017. It is not a small-share change: 17 columns move on over
  half of all records (`wages`, `wages1`, `txbl_int`, `inc_ex_ss`,
  `agi_proxy`, `salt_prop`, `other_item_exp`, and the weight-dependent
  consumption and `q_death1`), 46 more on 5–50%. TY2023 changes 147 columns
  (141 before).

Accepted for now (JI, 2026-09-28).

## Order of work

1. AGI proxy + its TY2017 validation against `E00100` (needs the Phase 1
   `puf` object, so a Slurm job at the pipeline's memory figure).
2. The two fit arms on one year (TY2023), prior → targets, scored.
3. All six years, with the F-C loop, for the chosen arm(s).
4. Before/after diagnostics per `notes/low_income_filer_aging.md` — the
   TY2019 and TY2023 low-income wage filer tables, dependents, and the
   Affordability-Index tabulation — for JI's review; then the Phase 3 re-run.
