# Post hoc registry v1.4: reporting statistics of the Stage 09 associations, the registered prediction ladder and the cage-change series, on outcome version ov6

**Status.** FROZEN 2026-11-04T21:41:08+0100, It is frozen before the v1.4 run: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_reporting_statistics_registry/v1.4/. The runner refuses to compute unless the frozen sha256 matches.

**What this version is.** v1.3 (FROZEN 2026-11-03T17:44:15+0100, sha256 a623e6cd..., commit cba45d0; run `v1.3_2a55a3d` on `ebb_v106_20261103_d4f3b7c`, outcome version ov6) extended by two reporting items, by user request of 2026-11-04: the manuscript's statistics table must hold every quantity the text and legends quote, computed in the producing repository ("add the calculations to the original scripts"). Items 1-4 are those of v1.3, on the same data; they are recomputed so that the v1.4 run is complete on its own, and must equal the v1.3 run's tables. v1.3, its frozen copy and its run stay unchanged as provenance.

**Binding.** Sections 2-6 of v1.0 (`docs/POSTHOC_REPORTING_STATISTICS_REGISTRY_v1.0.md`), with the data of v1.3, are binding for items 1-4 without change. Only the items below are added.

## Additions to v1.3 (exhaustive)

1. **Data (read only, every file hash-pinned by the runner).**
   - Stage 29e run `v1.2_2a55a3d` (registry v1.2): `tables/ladder_registered.csv` (sha256 308d4732...) and `tables/ladder_beyond_movement.csv` (sha256 c854fc1d...); and the 29e inputs as 29e v1.2 pins them: Stage 09 `model_ladder_input.csv` (sha256 50c3bc73..., also the data of items 1-4) and Stage 14 `systems_sis_domain_heatmap_animal_scores.csv` (sha256 be33cfb9...) with its record `docs/behavior_output_producer_reruns/stage14_20261102.csv`.
   - Stage 29f run `v1.2_2a55a3d` (registry v1.2): `tables/animal_series.csv` (sha256 147b571e...) and `audit/gate_results.csv` (sha256 08a78368...).
   - Stage 29d run `v1.3_2a55a3d`: `tables/test_statistics.csv` (sha256 6f1119d0...) and `tables/spearman_by_sex_ci.csv` (sha256 e8a94cd2...), for the reproduction gate of items 1-4.
2. **What is computed (added).**
   5. **Increments of the registered prediction ladder over mean movement.** For `primary_behavior_family`, `movement_mean_sex` and `primary_behavior_family_sex`, the held-out R2 minus that of `movement_mean`: leave-one-animal-out (the difference of the two LOAO R2) and repeated grouped five-fold (per repeat, the difference of the two models' R2 on the same folds; the mean and the 2.5th and 97.5th percentiles over the 100 repeats). Models, data assembly, folds (k = 5, 100 repeats, seed 521) and functions are 29e's (`Functions/posthoc_prediction_ladder.R`, unchanged); the increment is the one 29e reports for its exploratory rungs. Descriptive: no P.
   6. **Agreement of the plotted first-night movement with the bin-free rate.** Per cage change (CC1-CC4), Spearman rho between `movement` (mean position changes per 10 min, 18:30-06:30, the plotted measure of Extended Data Fig. 4d) and `crossing_rate_b1` (the Stage 29 B1 bin-free position-change rate, the measure of the registered tests) over the animals of 29f's `animal_series.csv`. Descriptive: no P.
3. **Gates (added; a failed gate stops the run before anything is written).**
   - Item 5: the LOAO R2, the repeated-CV mean R2 and its 2.5th and 97.5th percentiles of all five registered models equal 29e's `ladder_registered.csv` within 1e-12; the increment computed the same way for the exploratory rung `movement_plus_rest_like_posinact40` equals 29e's stored `delta_loao_r2`, `delta_cv_mean`, `delta_cv_q025` and `delta_cv_q975` within 1e-12.
   - Item 6: 111 animals at each cage change, one row each; each rho, rounded to five decimals, equals the value 29f recorded in its gate "Spearman rho of the measure with B1 crossing_rate >= 0.98 at every cage change".
   - Items 1-4: the recomputed tables equal the v1.3 run's `test_statistics.csv` and `spearman_by_sex_ci.csv` in every value column within 1e-12 (the version columns aside).
4. **Outputs (added).** `tables/ladder_increments.csv` (model_id, compared_with, n, delta_loao_r2, delta_cv_mean, delta_cv_q025, delta_cv_q975, k, repeats, seed) and `tables/binfree_agreement.csv` (CageChange, n, spearman_rho), beside the two tables of v1.3.
5. **Multiplicity and labelling.** No new P and no new family. Items 5 and 6 are labelled "post hoc, descriptive".
6. **Output folder** `pipeline/29d_posthoc_reporting_statistics/v1.4_<commit7>/`. Run once: an earlier `v1.4_*` or `.tmp_v1.4_*` entry blocks the run; the v1.0 to v1.3 folders do not.
7. **Downstream.** The figure-support export `fsb_v13` copies the four tables verbatim.
