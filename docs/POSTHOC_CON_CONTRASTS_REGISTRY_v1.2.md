# Post hoc registry v1.2: three-group (CON / RES / SUS) contrasts in the first active phase after CC1, on outcome version ov3

**Status.** FROZEN 2026-10-22T12:30:43+0200, It is frozen before the v1.2 run: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_con_contrasts_registry/v1.2/. The runner refuses to fit unless the frozen sha256 matches.

**What this version is.** A re-registration of v1.0 (FROZEN 2026-09-30T15:40:15+0200, sha256 a6435d8d..., commit 322be31; run `v1.0_7f1da1f`) on outcome version `ov3_organ_exclusions` (erratum E14 of `docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md`), by user decision of 2026-10-21/22 to rerun every registered analysis on the outcome with narrowed organ exclusions. Version 1.0 and version 1.1 (FROZEN 2026-10-19T18:04:17+0200, sha256 7885317c..., commit 541c8f9; run on `ebb_v102_20261019_677ed97`, outcome version ov2), their frozen copies and their runs stay unchanged as provenance.

**Binding.** Sections 1-7 of v1.0 (`docs/POSTHOC_CON_CONTRASTS_REGISTRY_v1.0.md`) are binding for v1.2 without change: the measures, the model, the estimands, the multiplicity, the diagnostics and failure rules, the labelling rules and the run rules. Only the items below differ.

## Differences from v1.0 (exhaustive)

1. **Data source.** Stage 29 bundle `ebb_v103_20261022_26de745` (config v1.0.3, data version dv2, outcome version `ov3_organ_exclusions`; manifest c82a3957...), table `A1_animal_cc1` (sha256 1cd8eb25...); the gates pin its manifest and the A1 sha256.
2. **Group counts** of the 111 RFID animals (population gate): Female CON 12, RES 27, SUS 19; Male CON 12, RES 25, SUS 16 (v1.0: Female 12 / 28 / 18; v1.1: 12 / 26 / 20).
3. **Output folder** `pipeline/29b_posthoc_con_contrasts/v1.2_<commit7>/`. Run once: an earlier `v1.2_*` or `.tmp_v1.2_*` entry blocks the run; the v1.0 and v1.1 folders do not.
4. **Downstream.** The figure-support export `fsb_v6` copies these rows.
