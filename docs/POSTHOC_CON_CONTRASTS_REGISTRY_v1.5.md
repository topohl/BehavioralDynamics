# Post hoc registry v1.5: three-group (CON / RES / SUS) contrasts in the first active phase after CC1, on outcome version ov6

**Status.** FROZEN 2026-11-03T17:43:57+0100, It is frozen before the v1.5 run: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_con_contrasts_registry/v1.5/. The runner refuses to fit unless the frozen sha256 matches.

**What this version is.** A re-registration of v1.0 (FROZEN 2026-09-30T15:40:15+0200, sha256 a6435d8d..., commit 322be31; run `v1.0_7f1da1f`) on outcome version `ov6_iss_audit_fixes` (erratum E17 of `docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md`), by user decisions of 2026-11-03 after the ISS input audit to rerun every registered analysis on the outcome with the batch 3 baseline corticosterone recalculated with its plate's own standard curve, the missing weighings added and OQ751's novel object scored with its own geometry (every female CombZ and the female threshold move; no group changes). Every earlier version, its frozen copy and its run stay unchanged as provenance; the last, v1.4 (FROZEN 2026-11-02T19:41:16+0100, sha256 f0f5c0ad..., commit a093e22; run `v1.4_9b7298b` on `ebb_v105_20261102_5f0403e`, outcome version ov5), is superseded by this version.

**Binding.** Sections 1-7 of v1.0 (`docs/POSTHOC_CON_CONTRASTS_REGISTRY_v1.0.md`) are binding for v1.5 without change: the measures, the model, the estimands, the multiplicity, the diagnostics and failure rules, the labelling rules and the run rules. Only the items below differ.

## Differences from v1.0 (exhaustive)

1. **Data source.** Stage 29 bundle `ebb_v106_20261103_d4f3b7c` (config v1.0.6, data version dv2, outcome version `ov6_iss_audit_fixes`; manifest 046d4622...), table `A1_animal_cc1` (sha256 0506f372...); the gates pin its manifest and the A1 sha256.
2. **Group counts** of the 111 RFID animals (population gate): Female CON 12, RES 27, SUS 19; Male CON 12, RES 26, SUS 15 (v1.0: Female 12 / 28 / 18; v1.1: 12 / 26 / 20; v1.2 and v1.3: Male 12 / 25 / 16; v1.4 as v1.5).
3. **Output folder** `pipeline/29b_posthoc_con_contrasts/v1.5_<commit7>/`. Run once: an earlier `v1.5_*` or `.tmp_v1.5_*` entry blocks the run; the v1.0 to v1.4 folders do not.
4. **Downstream.** The figure-support export `fsb_v12` copies these rows.
