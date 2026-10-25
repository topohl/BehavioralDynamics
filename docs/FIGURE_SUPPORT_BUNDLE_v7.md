# Figure support bundle v7: reporting statistics of the Stage 09 associations

Bundle `fsb_v7_20261025_daafa7a` was exported at `daafa7a78badb` (full hash in `BUNDLE_REGISTRY.csv`). Its manifest SHA-256 is `e7e6b8c592a66fc97784b9602ce727df59cc0e99cb614bd8064f71dba2a55a4f`. The real export passed 174/174 gates. It contains the 19 tables of v6 unchanged plus E4 / E4b, verbatim copies of the post hoc run 29d `v1.0_6c87c58` (registry `POSTHOC_REPORTING_STATISTICS_REGISTRY_v1.0.md`, sha256 817c3561...):

- E4 `E4_stage09_test_statistics`: the t and df behind each stored Stage 09 P that lacked them. That is the Spearman associations (all animals, and per sex), the feature x sex terms (df 107) and the batch-adjusted differences (df 103). It also gives the stored P and the P recomputed from (t, df).
- E4b `E4b_spearman_by_sex_ci`: per sex and feature, Spearman rho with its 95% percentile bootstrap interval (Stage 09's own function, 5000 resamples, seed 123; post hoc).

The bundle binds `ebb_v103_20261022_26de745` like v6 and adds no test. It was requested so that the manuscript's statistics table carries t, df and intervals (2026-10-25).

The round-level protected-output closing check (`Testing/audits/verify_protected_outputs.R`) has not been run since `vpo_t1_20261022_1428_ee2a75c`. The new protected outputs since then are the 29d run, its registry copy and this bundle.
