# Post hoc registry v1.1: early movement after each cage change, and the home-cage series, on outcome version ov5

**Status.** FROZEN 2026-11-02T19:41:25+0100, It is frozen before the v1.1 run: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_cage_change_series_registry/v1.1/. The runner refuses to compute unless the frozen sha256 matches.

**What this version is.** A re-registration of v1.0 (FROZEN 2026-10-30T00:15:38+0100, sha256 afd9d019..., commit a0aaf56; run `v1.0_ff01791` on `ebb_v104_20261026_4b651ac`, outcome version ov4) on outcome version `ov5_b1_cort_pairing` (erratum E16 of `docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md`), by user decision of 2026-11-02 to rerun every registered analysis on the outcome with the batch 1 corticosterone of OQ754 and OQ764 paired as the ELISA records pair them (the analysis had them crossed; OQ764 moves from SUS to RES). Version 1.0, its frozen copy and its run stay unchanged as provenance; its disclosure of the unregistered look of 2026-10-29 applies unchanged.

**Binding.** Sections 2-7 of v1.0 (`docs/POSTHOC_CAGE_CHANGE_SERIES_REGISTRY_v1.0.md`) are binding for v1.1 without change: the measure, what is computed, the gates, the outputs, the run rules and the downstream use. Only the items below differ.

## Differences from v1.0 (exhaustive)

1. **Data.** Stage 29 bundle `ebb_v105_20261102_5f0403e` (config v1.0.5, outcome version `ov5_b1_cort_pairing`; manifest 4f777f6d...): the same six tables. Stage 01, rerun on the ov5 labels on 2026-11-02: `10min_based/all_behavior_metrics.csv` (sha256 1fa6f113...) and `1min_based/all_behavior_metrics.csv` (sha256 7673a30a...); only their Group column differs from the v1.0 inputs (OQ764). The population is unchanged: 117 animals, 111 tracked.
2. **Output folder** `pipeline/29f_posthoc_cage_change_series/v1.1_<commit7>/`. Run once: an earlier `v1.1_*` or `.tmp_v1.1_*` entry blocks the run; the v1.0 folder does not.
3. **Downstream.** The figure-support export `fsb_v11` copies the tables verbatim for the home-cage Extended Data page.
