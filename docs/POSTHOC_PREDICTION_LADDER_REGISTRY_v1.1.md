# Post hoc registry v1.1: the Stage 09 prediction ladder completed and extended, on outcome version ov5

**Status.** FROZEN 2026-11-02T20:48:12+0100, It is frozen before the v1.1 run: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_prediction_ladder_registry/v1.1/. The runner refuses to compute unless the frozen sha256 matches.

**What this version is.** A re-registration of v1.0 (FROZEN 2026-10-29T18:30:49+0100, sha256 d1621461..., commit 8cfced3; run `v1.0_b7e1de8` on `ebb_v104_20261026_4b651ac`, outcome version ov4) on outcome version `ov5_b1_cort_pairing` (erratum E16 of `docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md`), by user decision of 2026-11-02 to rerun every registered analysis on the outcome with the batch 1 corticosterone of OQ754 and OQ764 paired as the ELISA records pair them (the analysis had them crossed; OQ764 moves from SUS to RES). Version 1.0, its frozen copy and its run stay unchanged as provenance.

**Binding.** Sections 2-7 of v1.0 (`docs/POSTHOC_PREDICTION_LADDER_REGISTRY_v1.0.md`) are binding for v1.1 without change: the Stage 09 machinery, what is computed, the gates, the outputs, the run rules and the downstream use. Only the items below differ.

## Differences from v1.0 (exhaustive)

1. **Data.** Stage 29 bundle `ebb_v105_20261102_5f0403e` (config v1.0.5, outcome version `ov5_b1_cort_pairing`): the same four tables. Stage 09 at the 10-minute resolution, rerun on the ov5 outcome on 2026-11-02: `model_ladder_input.csv` (sha256 e85671a8...). Stage 14, the run promoted on the ov5 outcome (record `docs/behavior_output_producer_reruns/stage14_20261102.csv`): `systems_sis_domain_heatmap_animal_scores.csv` (sha256 be33cfb9...). The gates pin the bundle manifest (4f777f6d...), the Stage 09 input, the Stage 14 file and its record. The population is unchanged: 111 animals, 58 female and 53 male.
2. **Output folder** `pipeline/29e_posthoc_prediction_ladder/v1.1_<commit7>/`. Run once: an earlier `v1.1_*` or `.tmp_v1.1_*` entry blocks the run; the v1.0 folder does not.
3. **Downstream.** The figure-support export `fsb_v11` copies the tables verbatim for Extended Data 4.
