# Post hoc registry v1.3: reporting statistics of the Stage 09 associations, on outcome version ov6

**Status.** FROZEN 2026-11-03T17:44:15+0100, It is frozen before the v1.3 run: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_reporting_statistics_registry/v1.3/. The runner refuses to compute unless the frozen sha256 matches.

**What this version is.** A re-registration of v1.0 (FROZEN 2026-10-25T12:19:30+0100, sha256 817c3561..., commit 6e0bd10; run `v1.0_6c87c58` on `ebb_v103_20261022_26de745`, outcome version ov3) on outcome version `ov6_iss_audit_fixes` (erratum E17 of `docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md`), by user decisions of 2026-11-03 after the ISS input audit to rerun every registered analysis on the outcome with the batch 3 baseline corticosterone recalculated with its plate's own standard curve, the missing weighings added and OQ751's novel object scored with its own geometry (every female CombZ and the female threshold move; no group changes). Every earlier version, its frozen copy and its run stay unchanged as provenance; the last, v1.2 (FROZEN 2026-11-02T19:41:22+0100, sha256 2b91320a..., commit 8fa595e; run `v1.2_9b7298b` on `ebb_v105_20261102_5f0403e`, outcome version ov5), is superseded by this version.

**Binding.** Sections 2-6 of v1.0 (`docs/POSTHOC_REPORTING_STATISTICS_REGISTRY_v1.0.md`) are binding for v1.3 without change: what is computed, the gates, the outputs, the multiplicity and labelling and the run rules. Only the items below differ.

## Differences from v1.0 (exhaustive)

1. **Data.** Stage 29 bundle `ebb_v106_20261103_d4f3b7c` (config v1.0.6, outcome version `ov6_iss_audit_fixes`; manifest 046d4622...): the same three tables. Stage 09 at the 10-minute resolution, rerun on the ov6 outcome on 2026-11-03: `model_ladder_input.csv` (sha256 50c3bc73...) and `primary_movement_entropyacf1_correlations_by_sex.csv` (sha256 e0dafa1d...). The population is unchanged: 111 animals, 58 female and 53 male.
2. **Output folder** `pipeline/29d_posthoc_reporting_statistics/v1.3_<commit7>/`. Run once: an earlier `v1.3_*` or `.tmp_v1.3_*` entry blocks the run; the v1.0 to v1.2 folders do not.
3. **Downstream.** The figure-support export `fsb_v12` copies both tables verbatim.
