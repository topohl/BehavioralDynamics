# Post hoc registry v1.3: three-group (CON / RES / SUS) contrasts in the first active phase after CC1, on outcome version ov4

**Status.** FROZEN 2026-10-26T20:54:00+0100, It is frozen before the v1.3 run: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_con_contrasts_registry/v1.3/. The runner refuses to fit unless the frozen sha256 matches.

**What this version is.** A re-registration of v1.0 (FROZEN 2026-09-30T15:40:15+0200, sha256 a6435d8d..., commit 322be31; run `v1.0_7f1da1f`) on outcome version `ov4_fixed_objects` (erratum E15 of `docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md`), by user decision of 2026-10-26 to rerun every registered analysis on the outcome with the novel object scored with fixed objects (the tracked object keypoints could jump onto the other object during contact). No RES/SUS label changes, so the estimates are expected to equal those of v1.2; the rerun binds them to the ov4 bundle. Versions 1.0, 1.1 (FROZEN 2026-10-19T18:04:17+0200, sha256 7885317c..., commit 541c8f9; outcome version ov2) and 1.2 (FROZEN 2026-10-22T12:30:43+0200, sha256 443845e2..., commit d1a33f4; run `v1.2_bd6d205` on `ebb_v103_20261022_26de745`, outcome version ov3), their frozen copies and their runs stay unchanged as provenance.

**Binding.** Sections 1-7 of v1.0 (`docs/POSTHOC_CON_CONTRASTS_REGISTRY_v1.0.md`) are binding for v1.3 without change: the measures, the model, the estimands, the multiplicity, the diagnostics and failure rules, the labelling rules and the run rules. Only the items below differ.

## Differences from v1.0 (exhaustive)

1. **Data source.** Stage 29 bundle `ebb_v104_20261026_4b651ac` (config v1.0.4, data version dv2, outcome version `ov4_fixed_objects`; manifest 9fe3c1a6...), table `A1_animal_cc1` (sha256 767bcd7d...); the gates pin its manifest and the A1 sha256.
2. **Group counts** of the 111 RFID animals (population gate): Female CON 12, RES 27, SUS 19; Male CON 12, RES 25, SUS 16 (as v1.2; v1.0: Female 12 / 28 / 18; v1.1: 12 / 26 / 20).
3. **Output folder** `pipeline/29b_posthoc_con_contrasts/v1.3_<commit7>/`. Run once: an earlier `v1.3_*` or `.tmp_v1.3_*` entry blocks the run; the v1.0, v1.1 and v1.2 folders do not.
4. **Downstream.** The figure-support export `fsb_v8` copies these rows.
