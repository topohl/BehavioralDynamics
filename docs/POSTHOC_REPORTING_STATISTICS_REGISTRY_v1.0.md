# Post hoc registry v1.0: reporting statistics of the Stage 09 associations, on outcome version ov3

**Status.** FROZEN 2026-10-25T00:00:00+0100 (date of the freeze commit), before any computation: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_reporting_statistics_registry/v1.0/. The runner refuses to compute unless the frozen sha256 matches.

**Why.** The manuscript's statistics table must give the test statistic, its degrees of freedom and n for every reported test, and an interval for every effect size (user request of 2026-10-25: the missing values are to be newly exported). For Stage 09 the stored tables lack the t statistic and df of the Spearman associations and of the feature x sex terms, and the per-sex Spearman correlations (Figure 1d, Extended Data 4d) carry no interval. Tier: POST HOC descriptive reporting. Nothing here is a new test: every P value is one Stage 09 or Stage 29 already stored, and each t is the statistic behind that stored P.

## 1. Data (read only, every file hash-pinned by the runner)

- Stage 29 bundle `ebb_v103_20261022_26de745` (config v1.0.3, outcome version ov3; manifest c82a3957...): `C2_estimates.csv` (Stage 09 rows `stage09_association` and `stage09_feature_x_sex`), `E_multiplicity.csv` (the stored P of the feature x sex terms, family PR3) and `R_robustness.csv` (block `stage09_batch_adjusted`).
- Stage 09, 10-minute resolution (`pipeline/09_early_prediction/10min/tables/`): `model_ladder_input.csv` (sha256 2735a940..., the per-animal input of that run, pinned by the Stage 29 release and by the figure-support bundle) and `primary_movement_entropyacf1_correlations_by_sex.csv` (sha256 aa71c520...). Population: 111 animals, 58 female and 53 male.

## 2. What is computed (exhaustive)

1. **Spearman associations, all animals** (3 features): t = rho x sqrt((n - 2) / (1 - rho^2)), df = n - 2, the t approximation behind the stored P (cor.test, exact = FALSE).
2. **Spearman associations per sex** (3 features x 2 sexes): the same t and df, and a 95% percentile bootstrap interval of rho by Stage 09's own function `bootstrap_correlation_ci` (copied unchanged: 5000 resamples of animals with replacement, seed 123, set before each interval), applied to the animals of one sex in the row order of `model_ladder_input.csv`.
3. **Feature x sex terms** (3): t = estimate / SE, df = n - 4 (lm(outcome ~ feature * Sex); the term is male minus female).
4. **Batch-adjusted feature x sex differences** (3): t = estimate / SE with the stored df (103; the term is female minus male).

## 3. Gates (a failed gate stops the run before anything is written)

- Every P recomputed from (t, df) equals the stored P within 1e-12 (items 1-4).
- Per sex, rho and n recomputed from `model_ladder_input.csv` equal the stored per-sex rho and n of the Stage 09 table within 1e-12.
- The bootstrap function applied to all 111 animals reproduces the stored pooled intervals in `C2_estimates.csv` within 1e-12 for all three features, so the per-sex intervals use the method of the stored ones exactly.
- Code committed and clean; the registry unchanged since its freeze; no earlier REAL output.

## 4. Outputs

`pipeline/29d_posthoc_reporting_statistics/v1.0_<commit7>/tables/test_statistics.csv` (one row per item 1, 3 and 4 and per sex for item 2: source, estimand, feature, Sex, n, estimate, t, df, P as stored, recomputed P) and `tables/spearman_by_sex_ci.csv` (per sex and feature: n, rho, 95% interval, resamples, seed), with audit files and README; read-only.

## 5. Multiplicity and labelling

No new P and no new family; the stored adjusted P values stand. The per-sex intervals are labelled "95% percentile bootstrap interval (post hoc)".

## 6. Run rules

Exactly one REAL run (`--real`, environment variable MMM_POSTHOC29D_REAL_RUN = HEAD commit7). An earlier `v1.0_*` or `.tmp_v1.0_*` folder blocks the run. The synthetic tests are `Testing/tests/test_posthoc_reporting_statistics.R`.

## 7. Downstream

The figure-support export `fsb_v7` copies both tables verbatim.
