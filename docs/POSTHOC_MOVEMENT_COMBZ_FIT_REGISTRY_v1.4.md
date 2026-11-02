# Post hoc registry v1.4: per-sex least-squares display line of CombZ on early movement, on outcome version ov5

**Status.** FROZEN 2026-11-02T19:41:19+0100, It is frozen before the v1.4 run: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_movement_combz_fit_registry/v1.4/. The runner refuses to fit unless the frozen sha256 matches.

**What this version is.** A re-registration of v1.0 (FROZEN 2026-10-12T11:30:00+0200, sha256 a617bb5b..., commit 2be501d; run `v1.0_fd61cd9`) on outcome version `ov5_b1_cort_pairing` (erratum E16 of `docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md`), by user decision of 2026-11-02 to rerun every registered analysis on the outcome with the batch 1 corticosterone of OQ754 and OQ764 paired as the ELISA records pair them (the analysis had them crossed; OQ764 moves from SUS to RES). Versions 1.0, 1.1 (FROZEN 2026-10-19T18:04:19+0200, sha256 66471dd8..., commit 953d52d; outcome version ov2), 1.2 (FROZEN 2026-10-22T12:30:56+0200, sha256 168a01a7..., commit 82dfabf; run `v1.2_bd6d205` on `ebb_v103_20261022_26de745`, outcome version ov3) and 1.3 (FROZEN 2026-10-26T20:54:12+0100, sha256 eb452dff..., commit bc3fd8d; run `v1.3_68a2879` on `ebb_v104_20261026_4b651ac`, outcome version ov4), their frozen copies and their runs stay unchanged as provenance.

**Binding.** Sections 1-7 of v1.0 (`docs/POSTHOC_MOVEMENT_COMBZ_FIT_REGISTRY_v1.0.md`) are binding for v1.4 without change: the data roles, the model, the outputs, the absence of multiplicity, the failure rules, the labelling rules and the run rules. Only the items below differ.

## Differences from v1.0 (exhaustive)

1. **Data source.** Stage 29 bundle `ebb_v105_20261102_5f0403e` (config v1.0.5, outcome version `ov5_b1_cort_pairing`; manifest 4f777f6d...), table `A2_prediction_animals` (sha256 8e931c2c...); the gates pin its manifest and the A2 sha256. The population is unchanged: 111 animals, 58 female and 53 male.
2. **Output folder** `pipeline/29c_posthoc_movement_combz_fit/v1.4_<commit7>/`. Run once: an earlier `v1.4_*` or `.tmp_v1.4_*` entry blocks the run; the v1.0 to v1.3 folders do not.
3. **Downstream.** The figure-support export `fsb_v11` copies these rows.
