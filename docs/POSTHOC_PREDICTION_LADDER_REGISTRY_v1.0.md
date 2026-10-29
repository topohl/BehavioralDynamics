# Post hoc registry v1.0: the Stage 09 prediction ladder completed and extended, on outcome version ov4

**Status.** FROZEN 2026-10-29T18:30:49+0100, before any computation on project data: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_prediction_ladder_registry/v1.0/. The runner refuses to compute unless the frozen sha256 matches.

**Why.** User request of 2026-10-29 (Extended Data 4 rework). (1) The registered five-model ladder of Stage 09 carries a permutation P for the two behaviour-only models only; the two sex-adjusted models are to get one too ("not run" is to be run). (2) The behavioural domains of Figure 1c are to be added to the ladder: each first-night domain alone and added to mean movement, and all together. (3) The figure needs per-animal values of the two secondary features, the correlations among the early features, and the feature x sex interactions on a common scale. Tiers: item A is POST HOC sensitivity (the registered model set, permutation added; Stage 09's family PR2 is not changed); item B is POST HOC exploratory (models chosen after the domain characterisation of Figure 1c was seen); items C-E are POST HOC descriptive display or reporting (no new test).

## 1. Data (read only, every file hash-pinned by the runner)

- Stage 29 bundle `ebb_v104_20261026_4b651ac` (config v1.0.4, outcome version `ov4_fixed_objects`; manifest 9fe3c1a6...): `C2_estimates.csv` (Stage 09 rows: the ladder's `LOAO_R2` and `repeated_CV_mean_R2` with their stored intervals, `stage09_association`, `stage09_feature_x_sex`), `E_multiplicity.csv` (families PR1, PR2, PR3), `A2_prediction_animals.csv` (Group and CombZ per animal, a cross-check of the Stage 09 input) and `A3_permutation_draws.csv` (Stage 09's 1000 null draws of the two behaviour-only models).
- Stage 09, 10-minute resolution (`pipeline/09_early_prediction/10min/tables/model_ladder_input.csv`, sha256 e064eb70..., the per-animal input of the ov4 rerun, row order kept): AnimalNum, Group, Sex, outcome (CombZ), Movement_mean, Movement_rmssd, Entropy_acf1. Population: 111 animals, 58 female and 53 male.
- Stage 14, promoted run stage14_20261026 (`analyses/systems_dashboard/5min/tables/systems_sis_domain_heatmap_animal_scores.csv`, sha256 4176382f..., listed with that sha256 in the repository record `docs/behavior_output_producer_reruns/stage14_20261026.csv`): rows `heatmap_id = cc1_a1`, `variant = picked` = one score per animal for each Figure 1c domain in the first active phase after the first cage change (18:30-06:30), z within sex. This is the Stage 09 early window. Domains used: `shared_occupancy`, `occupancy_dispersion`, `temporal_flexibility`, `temporal_volatility`, `rest_like_posinact40` (rungs) and `psychomotor_rate` (item C only: it is the canonical position-change rate, the Stage 29 form of mean movement, so it is not a rung). There is no first-night HMM score (config v1.0.1), so the HMM row of Figure 1c has no rung.

## 2. Stage 09 machinery (copied unchanged)

The functions `impute_numeric_from_training`, `prediction_metrics`, `safe_cor`, `make_formula`, `sanitize_model_predictors`, `loo_lm_predict`, `make_grouped_folds` (with `assert_grouped_fold_invariants`), `kfold_lm_predict` (with `assert_repeated_cv_prediction_invariants`), `summarise_repeated_cv` and `broom_like_coef` are copied from `Analysis/09_early_prediction_model_ladder.R` with their bodies unchanged (names prefixed). Statistic = `cv_r2_vs_mean` (1 - SSE / SST about the full-sample mean of the outcome used). Leave-one-animal-out (LOAO) = full refit per held-out animal, missing predictor values imputed with the training median. Repeated grouped five-fold = the fold map `make_grouped_folds(k = 5, repeats = 100, seed = 521)` on the 111 animals in input order; per repeat one R2 over all out-of-fold predictions; reported as the mean and the 2.5 / 97.5% quantiles across the 100 repeats.

Because LOAO predictions of a linear model are linear in the outcome once the design is fixed, the permutation loops use an exact matrix form: for each held-out animal the training-median imputation and the least-squares weights are computed once, and each permuted outcome needs one matrix-vector product. Gate: on the observed outcome this form equals `loo_lm_predict` for every model within 1e-10 (predictions), and on the stored null stream it reproduces Stage 09's 1000 draws (A3) of both behaviour-only models within 1e-10.

## 3. What is computed (exhaustive)

**A. The registered ladder, completed** (POST HOC sensitivity).
1. LOAO R2 and the repeated-CV mean and 2.5 / 97.5% quantiles of the five registered models (`mean_only`, `movement_mean`, `primary_behavior_family`, `movement_mean_sex`, `primary_behavior_family_sex`; Stage 09 predictors) - reproduced, gated equal to C2.
2. Permutation P for `movement_mean_sex` and `primary_behavior_family_sex`: 1000 draws, seed 20260811 set once before each model's draws, outcome shuffled WITHIN SEX (each draw: a copy of the outcome; for Sex in Female then Male, `y[idx] <- y[idx][sample.int(length(idx))]` with idx the rows of that sex in input order), full LOAO refit, statistic LOAO R2; P = (number of null draws >= observed + 1) / (finite draws + 1). The null keeps any sex difference in the outcome, because both models contain sex. Holm over these two (family `29e-SEX`, m = 2). PR2 and Figure 1e's Holm P are unchanged.
3. `mean_only` gets no permutation: it has no predictor to permute. Reported as such.
4. The 1000 null draws of `movement_mean` and `primary_behavior_family` are re-exported (gated equal to A3) next to the new ones.

**B. Beyond movement** (POST HOC exploratory). With d one of the five rung domains (section 1):
1. `alone_<d>`: outcome ~ d.
2. `movement_plus_<d>`: outcome ~ Movement_mean + d.
3. `movement_plus_all_domains`: outcome ~ Movement_mean + all five domains.
For each of the eleven models: LOAO R2; repeated-CV mean and 2.5 / 97.5% quantiles (same fold map). For the six `movement_plus_*` models also the increment over `movement_mean`: delta LOAO R2, and per repeat the paired difference of the repeated-CV R2 (mean and 2.5 / 97.5% quantiles).
Permutation P (1000 draws, seed 20260811 set once before each model's draws):
- `alone_<d>`: Stage 09's full outcome permutation unchanged (`sample(outcome)`), statistic LOAO R2.
- `movement_plus_*`: Freedman-Lane permutation of the increment. Reduced model lm(outcome ~ Movement_mean) on all 111 animals gives fitted values f and residuals e; each draw y* = f + e[sample.int(111)]; statistic = LOAO R2 of the full model on y* minus LOAO R2 of `movement_mean` on y*; observed = the same on the observed outcome. P = (draws >= observed + 1) / (finite draws + 1), one-sided (improvement).
Multiplicity: BH within `29e-ALONE` (the five `alone_*`, m = 5) and within `29e-ADD` (the six `movement_plus_*`, m = 6). Labelled exploratory; no claim rests on them.

**C. Feature correlations** (POST HOC descriptive display): Spearman correlation of every pair among Movement_mean, Movement_rmssd, Entropy_acf1 and the six Stage 14 domains (`psychomotor_rate` included), pairwise complete animals, with n. No P.

**D. Per-animal values and display lines** (POST HOC descriptive display): one row per animal (AnimalNum, Group, Sex, CombZ, the three Stage 09 features, the six domain scores; missing values left missing). For Movement_rmssd and Entropy_acf1 against CombZ over all 111 animals: the least-squares line lm(CombZ ~ x) on a grid of 101 points spanning the observed range, with the pointwise 95% band fit +- qt(0.975, n - 2) x se.fit (the Figure 1d method of 29c), and its coefficients.

**E. Feature x sex interactions per SD** (POST HOC descriptive reporting): for each of the three features, s = SD over the 111 animals; lm(outcome ~ z * Sex) with z = (x - mean) / s; the z:SexMale term (male minus female, per SD of the feature) with SE, t, df = 107, P and the t-based 95% interval. Gates: estimate and interval = the stored C2 values x s (relative 1e-9); P = the stored PR3 P within 1e-12. The stored BH q (PR3) stands; no new P.

## 4. Gates (a failed gate stops the run before anything is written)

- Code committed and clean; the registry unchanged since its freeze (repository blob, S: copy, S: sha file); no earlier REAL output.
- Inputs: the Stage 29 bundle manifest and its four files; model_ladder_input sha256; the Stage 14 file sha256 = pinned = the sha256 in the stage14_20261026 record.
- Population: 111 animals, one row each, 58 female and 53 male; Group and CombZ equal to A2 for every animal; the Stage 14 cc1_a1 / picked rows cover exactly these 111 animals, one score per animal and domain, the six domains present; missing scores only where Stage 14 has them (at most 2 per domain).
- Reproduction: section A1 within 1e-12 of C2 (LOAO R2, repeated-CV mean, both quantiles, five models); the matrix form of section 2 within 1e-10; the A3 draws within 1e-10 and the stored PR2 P within 1e-12; the first three draws of the two sex-adjusted models and of one alone model re-done with `loo_lm_predict` equal the matrix form within 1e-10.
- Section E as stated there.
- Outputs: every P in (0, 1]; every interval ordered; 1000 finite draws per permuted model; correlation matrix symmetric with unit diagonal.

## 5. Outputs

`pipeline/29e_posthoc_prediction_ladder/v1.0_<commit7>/tables/`: `ladder_registered.csv` (A: five rows), `ladder_beyond_movement.csv` (B: eleven rows), `permutation_draws.csv` (A2, A4 and B: observed row plus 1000 draws per permuted model), `feature_correlations.csv` (C), `animal_features.csv` and `secondary_fit_lines.csv` with `secondary_fit_coefficients.csv` (D), `interaction_per_sd.csv` (E); audit files (gates, input hashes, run manifest, output manifest) and README; read-only.

## 6. Run rules

Exactly one REAL run (`--real`, environment variable MMM_POSTHOC29E_REAL_RUN = HEAD commit7). An earlier `v1.0_*` or `.tmp_v1.0_*` folder blocks the run. The synthetic tests are `Testing/tests/test_posthoc_prediction_ladder.R`.

## 7. Downstream

The figure-support export (`fsb_v9`) copies the tables verbatim for Extended Data 4.
