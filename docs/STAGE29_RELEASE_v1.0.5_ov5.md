# Stage 29 release on outcome version ov5: config v1.0.5 (batch 1 corticosterone of OQ754 and OQ764 paired as recorded)

Status: RELEASE completed on 2026-11-02, run `v105_dv2_968b595`, bundle `ebb_v105_20261102_5f0403e`. Nothing analytic changes.

## What this release is

The frozen Stage 29 characterisation rerun on the outcome of 2026-11-02 (erratum E16): the batch 1 corticosterone values of OQ754 and OQ764 are paired as the ELISA records pair them (the analysis had them crossed), so OQ764 moves from SUS to RES.

- **Configuration.** v1.0.5 is a further outcome-version revision of the frozen v1.0.0 (analytic parent, JSON SHA-256 `33d22430...`, commit `a9b7a2c`); the identity gate must pass with 0 disallowed differences.
- **Outcome versions.**

  | Version | Tag | CombZ table | Lists | RFID SIS counts F RES/SUS, M RES/SUS |
  |---|---|---|---|---|
  | `ov1_original` | ov1 | `1f6a2a69...` (archived) | sus `dea3804b...` (35) | 28/18, 25/16 |
  | `ov2_corrected_workbook` | ov2 | `5acb9a25...` (archived) | sus `65821453...` (39) | 26/20, 25/16 |
  | `ov3_organ_exclusions` | ov3 | `ac6d6693...` (archived) | sus `83e097e9...` (38) | 27/19, 25/16 |
  | `ov4_fixed_objects` | ov4 | `25672ebd...` (archived to `analysis_ready/history/retired/later_outcome_combz_v4_25672ebd/` in Phase B) | sus `83e097e9...` (38) | 27/19, 25/16 |
  | `ov5_b1_cort_pairing` | ov5 | `150181b62af13584f7fb47addaf60b72867176d67e3a3c31a48f0eb8abcb4a61` (producer v2, unchanged; workbook `e1ea1f49...`) | sus `fa7b6e91cf08c339f50ea57c39d467ec22a338cc2fe4c78cf08156bd7c466ac0` (37), con `eddd2ee9...` | 27/19, 26/15 |

  The ov5 table hash comes from two sandbox producer runs (byte-identical) on the installed workbook; the parity gate against the workbook passed. Thresholds unchanged (male -0.430645863, female -0.324382285). OQ764 (male, batch 1, RFID-tracked) SUS -> RES; every other label unchanged.
- **Data version.** Unchanged: `v2_cage_label_correction_2026-09-28` (dv2).
- **Stage 29 run.** `analysis_ready/pipeline/29_canonical_behavior_releases/v105_dv2_968b595/`.
- **Bundle.** `ebb_v105_20261102_5f0403e`; supersedes `ebb_v104_20261026_4b651ac`.
- **Preserved unchanged as provenance:** configs v1.0.0 to v1.0.4, bundles ebb_v100 to ebb_v104, every earlier Stage 29 run, and the v1 to v4 CombZ tables (archived with receipts).

## Order (Phase B)

1. Producer live (after archiving the ov4 tables with a receipt); config v1.0.5 frozen_on; freeze.
2. CONTROL rehearsal: v1.0.5 code, data version dv2, outcome version ov4 (archived table), before Stages 01, 08 and 09 are rerun. PASS: all tables byte-identical to `v104_dv2_6d81c73`.
3. Stages 01 and 08 (they carry the group label, which changes for OQ764), then Stage 09 (10 and 5 min) on the ov5 outcome.
4. RELEASE run (ov5), then 16b.

## Verification record

- Config v1.0.5 frozen 2026-11-02 at `6d2a90e` (config commit `53b9cc1`): JSON SHA-256 `7ee5ed065704b8a8bf6a3b101b75bc697beb65a0fac537063175f7caff49749f`, R file `424c4092...`; analytic identity against v1.0.0 passed, 0 disallowed; ov1 to ov4 archived tables, ov5 table, lists and workbook verified.
- ov4 CombZ tables archived to `analysis_ready/history/retired/later_outcome_combz_v4_25672ebd/` with `ARCHIVE_RECEIPT.csv` (7 files, read-only, hashes verified); producer run live: animal level `150181b6...`, byte-identical to the two sandbox runs.
- CONTROL rehearsal (Order, step 2): 23 of 23 tables byte-identical to `v104_dv2_6d81c73` (233 models).
- Stage 01 (4 workers): in all five resolutions only `Group` differs, for OQ764 only (SUS -> RES); guard backup of the two pinned tables. Stage 08: sandbox and live identical to the ov4 HMM apart from OQ764's Group (and the row order it sets) and provenance; pin list `stage08_hmm_states_20261102`. Stage 09 (10 and 5 min): ladder outcome = CombZ `150181b6` for 111 animals, Group changes for OQ764 only, outcome for OQ754 and OQ764 only; the ov4 Stage 09 output is kept under `_migration_control/stage09_before_b1_cort_pairing_20261102/` (receipt).
- RELEASE at `968b595` (2026-11-02): 23 tables, 233 models, none FAILED (the registered `S3|TR|shared_zone_use`, FAILED in v104, converges). The group-blind tables (`canonical_dyads`, the three `validation_*`) are byte-identical to v104; the others change with the label of OQ764.
- Bundle `ebb_v105_20261102_5f0403e` (Stage 16b at `5f0403e`; manifest `4f777f6d...`). The runs downstream of it are listed in `docs/BEHAVIOR_OUTPUT_ACTIVATION_RECORD.md` (2026-11-02).
