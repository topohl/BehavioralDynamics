# Post hoc registry v1.2: per-sex least-squares display line of CombZ on early movement, on outcome version ov3

**Status.** FROZEN 2026-10-22T12:30:56+0200, It is frozen before the v1.2 run: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_movement_combz_fit_registry/v1.2/. The runner refuses to fit unless the frozen sha256 matches.

**What this version is.** A re-registration of v1.0 (FROZEN 2026-10-12T11:30:00+0200, sha256 a617bb5b..., commit 2be501d; run `v1.0_fd61cd9`) on outcome version `ov3_organ_exclusions` (erratum E14 of `docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md`), by user decision of 2026-10-21/22 to rerun every registered analysis on the outcome with narrowed organ exclusions. Version 1.0 and version 1.1 (FROZEN 2026-10-19T18:04:19+0200, sha256 66471dd8..., commit 953d52d; run on `ebb_v102_20261019_677ed97`, outcome version ov2), their frozen copies and their runs stay unchanged as provenance.

**Binding.** Sections 1-7 of v1.0 (`docs/POSTHOC_MOVEMENT_COMBZ_FIT_REGISTRY_v1.0.md`) are binding for v1.2 without change: the data roles, the model, the outputs, the absence of multiplicity, the failure rules, the labelling rules and the run rules. Only the items below differ.

## Differences from v1.0 (exhaustive)

1. **Data source.** Stage 29 bundle `ebb_v103_20261022_26de745` (config v1.0.3, outcome version `ov3_organ_exclusions`; manifest c82a3957...), table `A2_prediction_animals` (sha256 5cd574a9...); the gates pin its manifest and the A2 sha256. The population is unchanged: 111 animals, 58 female and 53 male.
2. **Output folder** `pipeline/29c_posthoc_movement_combz_fit/v1.2_<commit7>/`. Run once: an earlier `v1.2_*` or `.tmp_v1.2_*` entry blocks the run; the v1.0 and v1.1 folders do not.
3. **Downstream.** The figure-support export `fsb_v6` copies these rows.
