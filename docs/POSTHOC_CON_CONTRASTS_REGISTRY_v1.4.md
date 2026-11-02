# Post hoc registry v1.4: three-group (CON / RES / SUS) contrasts in the first active phase after CC1, on outcome version ov5

**Status.** FROZEN 2026-11-02T19:41:16+0100, It is frozen before the v1.4 run: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_con_contrasts_registry/v1.4/. The runner refuses to fit unless the frozen sha256 matches.

**What this version is.** A re-registration of v1.0 (FROZEN 2026-09-30T15:40:15+0200, sha256 a6435d8d..., commit 322be31; run `v1.0_7f1da1f`) on outcome version `ov5_b1_cort_pairing` (erratum E16 of `docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md`), by user decision of 2026-11-02 to rerun every registered analysis on the outcome with the batch 1 corticosterone of OQ754 and OQ764 paired as the ELISA records pair them (the analysis had them crossed; OQ764 moves from SUS to RES). One male changes group (OQ764, batch 1, SUS to RES), so the male estimates change; the female rows are expected to equal those of v1.3. Versions 1.0, 1.1 (FROZEN 2026-10-19T18:04:17+0200, sha256 7885317c..., commit 541c8f9; outcome version ov2), 1.2 (FROZEN 2026-10-22T12:30:43+0200, sha256 443845e2..., commit d1a33f4; run `v1.2_bd6d205` on `ebb_v103_20261022_26de745`, outcome version ov3) and 1.3 (FROZEN 2026-10-26T20:54:00+0100, sha256 c594d4e8..., commit 2b9de5c; run `v1.3_68a2879` on `ebb_v104_20261026_4b651ac`, outcome version ov4), their frozen copies and their runs stay unchanged as provenance.

**Binding.** Sections 1-7 of v1.0 (`docs/POSTHOC_CON_CONTRASTS_REGISTRY_v1.0.md`) are binding for v1.4 without change: the measures, the model, the estimands, the multiplicity, the diagnostics and failure rules, the labelling rules and the run rules. Only the items below differ.

## Differences from v1.0 (exhaustive)

1. **Data source.** Stage 29 bundle `ebb_v105_20261102_5f0403e` (config v1.0.5, data version dv2, outcome version `ov5_b1_cort_pairing`; manifest 4f777f6d...), table `A1_animal_cc1` (sha256 72b0eafb...); the gates pin its manifest and the A1 sha256.
2. **Group counts** of the 111 RFID animals (population gate): Female CON 12, RES 27, SUS 19; Male CON 12, RES 26, SUS 15 (v1.0: Female 12 / 28 / 18; v1.1: 12 / 26 / 20; v1.2 and v1.3: Male 12 / 25 / 16).
3. **Output folder** `pipeline/29b_posthoc_con_contrasts/v1.4_<commit7>/`. Run once: an earlier `v1.4_*` or `.tmp_v1.4_*` entry blocks the run; the v1.0 to v1.3 folders do not.
4. **Downstream.** The figure-support export `fsb_v11` copies these rows.
