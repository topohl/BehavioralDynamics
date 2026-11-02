# Post hoc registry v1.2: reporting statistics of the Stage 09 associations, on outcome version ov5

**Status.** FROZEN 2026-11-02T19:41:22+0100, It is frozen before the v1.2 run: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_reporting_statistics_registry/v1.2/. The runner refuses to compute unless the frozen sha256 matches.

**What this version is.** A re-registration of v1.0 (FROZEN 2026-10-25T12:19:30+0100, sha256 817c3561..., commit 6e0bd10; run `v1.0_6c87c58` on `ebb_v103_20261022_26de745`, outcome version ov3) on outcome version `ov5_b1_cort_pairing` (erratum E16 of `docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md`), by user decision of 2026-11-02 to rerun every registered analysis on the outcome with the batch 1 corticosterone of OQ754 and OQ764 paired as the ELISA records pair them (the analysis had them crossed; OQ764 moves from SUS to RES). Versions 1.0 and 1.1 (FROZEN 2026-10-26T20:54:28+0100, sha256 3fd1a4cf..., commit 4a6ad20; run `v1.1_68a2879` on `ebb_v104_20261026_4b651ac`, outcome version ov4), their frozen copies and their runs stay unchanged as provenance.

**Binding.** Sections 2-6 of v1.0 (`docs/POSTHOC_REPORTING_STATISTICS_REGISTRY_v1.0.md`) are binding for v1.2 without change: what is computed, the gates, the outputs, the multiplicity and labelling and the run rules. Only the items below differ.

## Differences from v1.0 (exhaustive)

1. **Data.** Stage 29 bundle `ebb_v105_20261102_5f0403e` (config v1.0.5, outcome version `ov5_b1_cort_pairing`; manifest 4f777f6d...): the same three tables. Stage 09 at the 10-minute resolution, rerun on the ov5 outcome on 2026-11-02: `model_ladder_input.csv` (sha256 e85671a8...) and `primary_movement_entropyacf1_correlations_by_sex.csv` (sha256 9fa32add...). The population is unchanged: 111 animals, 58 female and 53 male.
2. **Output folder** `pipeline/29d_posthoc_reporting_statistics/v1.2_<commit7>/`. Run once: an earlier `v1.2_*` or `.tmp_v1.2_*` entry blocks the run; the v1.0 and v1.1 folders do not.
3. **Downstream.** The figure-support export `fsb_v11` copies both tables verbatim.
