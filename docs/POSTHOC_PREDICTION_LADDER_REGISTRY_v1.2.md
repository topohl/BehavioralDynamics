# Post hoc registry v1.2: the Stage 09 prediction ladder completed and extended, on outcome version ov6

**Status.** DRAFT. It is frozen before the v1.2 run: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_prediction_ladder_registry/v1.2/. The runner refuses to compute unless the frozen sha256 matches.

**What this version is.** A re-registration of v1.0 (FROZEN 2026-10-29T18:30:49+0100, sha256 d1621461..., commit 8cfced3; run `v1.0_b7e1de8` on `ebb_v104_20261026_4b651ac`, outcome version ov4) on outcome version `ov6_iss_audit_fixes` (erratum E17 of `docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md`), by user decisions of 2026-11-03 after the ISS input audit to rerun every registered analysis on the outcome with the batch 3 baseline corticosterone recalculated with its plate's own standard curve, the missing weighings added and OQ751's novel object scored with its own geometry (every female CombZ and the female threshold move; no group changes). Every earlier version, its frozen copy and its run stay unchanged as provenance; the last, v1.1 (FROZEN 2026-11-02T20:48:12+0100, sha256 806b76f0..., commit dc65c8b; run `v1.1_d4498e0` on `ebb_v105_20261102_5f0403e`, outcome version ov5), is superseded by this version.

**Binding.** Sections 2-7 of v1.0 (`docs/POSTHOC_PREDICTION_LADDER_REGISTRY_v1.0.md`) are binding for v1.2 without change: the Stage 09 machinery, what is computed, the gates, the outputs, the run rules and the downstream use. Only the items below differ.

## Differences from v1.0 (exhaustive)

1. **Data.** Stage 29 bundle `ebb_v106_<date>_<commit7>` (config v1.0.6, outcome version `ov6_iss_audit_fixes`): the same four tables. Stage 09 at the 10-minute resolution, rerun on the ov6 outcome: `model_ladder_input.csv`. Stage 14 as for v1.1 (not rerun: the file read here holds the RFID domain scores and the group label only, and no label changes; Stage 14's CombZ-association tables, which do change, are not read; record `docs/behavior_output_producer_reruns/stage14_20261102.csv`): `systems_sis_domain_heatmap_animal_scores.csv`. The gates pin the bundle manifest and the Stage 09 input (filled in at the freeze), the Stage 14 file and its record. The population is unchanged: 111 animals, 58 female and 53 male.
2. **Output folder** `pipeline/29e_posthoc_prediction_ladder/v1.2_<commit7>/`. Run once: an earlier `v1.2_*` or `.tmp_v1.2_*` entry blocks the run; the v1.0 and v1.1 folders do not.
3. **Downstream.** The figure-support export `fsb_v12` copies the tables verbatim for Extended Data 4.
