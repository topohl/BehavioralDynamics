# Post hoc registry v1.2: early movement after each cage change, and the home-cage series, on outcome version ov6

**Status.** FROZEN 2026-11-03T17:44:21+0100, It is frozen before the v1.2 run: committed alone in MMMSociability, hashed, and copied read-only to S: at analysis_ready/canonical/posthoc_cage_change_series_registry/v1.2/. The runner refuses to compute unless the frozen sha256 matches.

**What this version is.** A re-registration of v1.0 (FROZEN 2026-10-30T00:15:38+0100, sha256 afd9d019..., commit a0aaf56; run `v1.0_ff01791` on `ebb_v104_20261026_4b651ac`, outcome version ov4) on outcome version `ov6_iss_audit_fixes` (erratum E17 of `docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md`), by user decisions of 2026-11-03 after the ISS input audit to rerun every registered analysis on the outcome with the batch 3 baseline corticosterone recalculated with its plate's own standard curve, the missing weighings added and OQ751's novel object scored with its own geometry (every female CombZ and the female threshold move; no group changes). Every earlier version, its frozen copy and its run stay unchanged as provenance, and the disclosure in v1.0 of the unregistered look of 2026-10-29 applies unchanged; the last, v1.1 (FROZEN 2026-11-02T19:41:25+0100, sha256 5a6c2fc3..., commit dbcb239; run `v1.1_9b7298b` on `ebb_v105_20261102_5f0403e`, outcome version ov5), is superseded by this version.

**Binding.** Sections 2-7 of v1.0 (`docs/POSTHOC_CAGE_CHANGE_SERIES_REGISTRY_v1.0.md`) are binding for v1.2 without change: the measure, what is computed, the gates, the outputs, the run rules and the downstream use. Only the items below differ.

## Differences from v1.0 (exhaustive)

1. **Data.** Stage 29 bundle `ebb_v106_20261103_d4f3b7c` (config v1.0.6, outcome version `ov6_iss_audit_fixes`; manifest 046d4622...): the same six tables. Stage 01 as for v1.1 (not rerun: no label changes): `10min_based/all_behavior_metrics.csv` and `1min_based/all_behavior_metrics.csv`. The gates pin the bundle manifest and both Stage 01 sha256. The population is unchanged: 117 animals, 111 tracked.
2. **Output folder** `pipeline/29f_posthoc_cage_change_series/v1.2_<commit7>/`. Run once: an earlier `v1.2_*` or `.tmp_v1.2_*` entry blocks the run; the v1.0 and v1.1 folders do not.
3. **Downstream.** The figure-support export `fsb_v12` copies the tables verbatim for the home-cage Extended Data page.
