# Post hoc registry v1.5: per-sex least-squares display line of CombZ on early movement, on outcome version ov6

**Status.** FROZEN 2026-11-03T17:44:12+0100, It is frozen before the v1.5 run: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_movement_combz_fit_registry/v1.5/. The runner refuses to fit unless the frozen sha256 matches.

**What this version is.** A re-registration of v1.0 (FROZEN 2026-10-12T11:30:00+0200, sha256 a617bb5b..., commit 2be501d; run `v1.0_fd61cd9`) on outcome version `ov6_iss_audit_fixes` (erratum E17 of `docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md`), by user decisions of 2026-11-03 after the ISS input audit to rerun every registered analysis on the outcome with the batch 3 baseline corticosterone recalculated with its plate's own standard curve, the missing weighings added and OQ751's novel object scored with its own geometry (every female CombZ and the female threshold move; no group changes). Every earlier version, its frozen copy and its run stay unchanged as provenance; the last, v1.4 (FROZEN 2026-11-02T19:41:19+0100, sha256 ed927735..., commit 153b00d; run `v1.4_9b7298b` on `ebb_v105_20261102_5f0403e`, outcome version ov5), is superseded by this version.

**Binding.** Sections 1-7 of v1.0 (`docs/POSTHOC_MOVEMENT_COMBZ_FIT_REGISTRY_v1.0.md`) are binding for v1.5 without change: the data roles, the model, the outputs, the absence of multiplicity, the failure rules, the labelling rules and the run rules. Only the items below differ.

## Differences from v1.0 (exhaustive)

1. **Data source.** Stage 29 bundle `ebb_v106_20261103_d4f3b7c` (config v1.0.6, outcome version `ov6_iss_audit_fixes`; manifest 046d4622...), table `A2_prediction_animals` (sha256 d2d1dbd6...); the gates pin its manifest and the A2 sha256. The population is unchanged: 111 animals, 58 female and 53 male.
2. **Output folder** `pipeline/29c_posthoc_movement_combz_fit/v1.5_<commit7>/`. Run once: an earlier `v1.5_*` or `.tmp_v1.5_*` entry blocks the run; the v1.0 to v1.4 folders do not.
3. **Downstream.** The figure-support export `fsb_v12` copies these rows.
