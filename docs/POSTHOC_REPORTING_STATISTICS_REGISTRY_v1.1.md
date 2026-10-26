# Post hoc registry v1.1: reporting statistics of the Stage 09 associations, on outcome version ov4

**Status.** FROZEN 2026-10-26T20:54:28+0100, It is frozen before the v1.1 run: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_reporting_statistics_registry/v1.1/. The runner refuses to compute unless the frozen sha256 matches.

**What this version is.** A re-registration of v1.0 (FROZEN 2026-10-25T12:19:30+0100, sha256 817c3561..., commit 6e0bd10; run `v1.0_6c87c58` on `ebb_v103_20261022_26de745`, outcome version ov3) on outcome version `ov4_fixed_objects` (erratum E15 of `docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md`), by user decision of 2026-10-26 to rerun every registered analysis on the outcome with the novel object scored with fixed objects. Version 1.0, its frozen copy and its run stay unchanged as provenance.

**Binding.** Sections 2-6 of v1.0 (`docs/POSTHOC_REPORTING_STATISTICS_REGISTRY_v1.0.md`) are binding for v1.1 without change: what is computed, the gates, the outputs, the multiplicity and labelling and the run rules. Only the items below differ.

## Differences from v1.0 (exhaustive)

1. **Data.** Stage 29 bundle `ebb_v104_20261026_4b651ac` (config v1.0.4, outcome version `ov4_fixed_objects`; manifest 9fe3c1a6...): the same three tables. Stage 09 at the 10-minute resolution, rerun on the ov4 outcome on 2026-10-26: `model_ladder_input.csv` (sha256 e064eb70...) and `primary_movement_entropyacf1_correlations_by_sex.csv` (sha256 8ff5063d...). The population is unchanged: 111 animals, 58 female and 53 male.
2. **Output folder** `pipeline/29d_posthoc_reporting_statistics/v1.1_<commit7>/`. Run once: an earlier `v1.1_*` or `.tmp_v1.1_*` entry blocks the run; the v1.0 folder does not.
3. **Downstream.** The figure-support export `fsb_v8` copies both tables verbatim.
