# Stage 29 release on outcome version ov6: config v1.0.6 (ISS input audit: batch 3 baseline corticosterone, weighings, OQ751 novel object)

Status: RELEASE completed on 2026-11-03, run `v106_dv2_8a776b9`, bundle `ebb_v106_20261103_d4f3b7c`. Nothing analytic changes.

## What this release is

The frozen Stage 29 characterisation rerun on the outcome of 2026-11-03 (erratum E17). Three input errors were corrected upstream: the batch 3 baseline corticosterone (plate converted with another plate's curve), two missing weighings (no `weight_dev` change), and OQ751's novel-object geometry. Every female CombZ and the female threshold move; no group changes.

- **Configuration.** v1.0.6 is a further outcome-version revision of the frozen v1.0.0 (analytic parent, JSON SHA-256 `33d22430...`, commit `a9b7a2c`); the identity gate must pass with 0 disallowed differences.
- **Outcome versions.**

  | Version | Tag | CombZ table | Lists | RFID SIS counts F RES/SUS, M RES/SUS |
  |---|---|---|---|---|
  | `ov4_fixed_objects` | ov4 | `25672ebd...` (archived) | sus `83e097e9...` (38) | 27/19, 25/16 |
  | `ov5_b1_cort_pairing` | ov5 | `150181b6...` (archived to `analysis_ready/history/retired/later_outcome_combz_v5_150181b6/`) | sus `fa7b6e91...` (37) | 27/19, 26/15 |
  | `ov6_iss_audit_fixes` | ov6 | `e93d63837c82d6275f8d662d050c9b552dc8d828b2c8ec7ce0a21f69a55d4bad` (producer v2; workbook `a233c003...`) | sus `fa7b6e91cf08c339f50ea57c39d467ec22a338cc2fe4c78cf08156bd7c466ac0` (37), con `eddd2ee9...` | 27/19, 26/15 |

  The ov6 table hash comes from two sandbox producer runs (byte-identical) on the installed workbook; the parity gate passed. Thresholds: male -0.430645863 (unchanged), female -0.324382285 -> -0.344456405. No label changes.
- **Data version.** Unchanged: `v2_cage_label_correction_2026-09-28` (dv2).
- **Stage 29 run.** `analysis_ready/pipeline/29_canonical_behavior_releases/v106_dv2_8a776b9/`.
- **Bundle.** `ebb_v106_20261103_d4f3b7c`; supersedes `ebb_v105_20261102_5f0403e`.
- **Preserved unchanged as provenance:** configs v1.0.0 to v1.0.5, bundles ebb_v100 to ebb_v105, every earlier Stage 29 run, and the v1 to v5 CombZ tables (archived with receipts).

## Order (Phase B)

1. Producer live (after archiving the ov5 tables with a receipt); config v1.0.6 frozen_on; freeze.
2. CONTROL rehearsal: v1.0.6 code, data version dv2, outcome version ov5 (archived table), before Stage 09 is rerun. PASS: all tables byte-identical to `v105_dv2_968b595`.
3. Stage 09 (10 and 5 min) on the ov6 outcome. Stages 01 and 08 are not rerun (they carry only the group label, which does not change).
4. RELEASE run (ov6), then 16b.

## Verification record

- Config v1.0.6 frozen 2026-11-03 at `a9adcb6` (config commit `acc1e7b`): JSON SHA-256 `4793b168b08550974e7c6f2200b051b06a2f4f9f518c4d19aad59512d5e96702`, R file `7d9a0112...`; analytic identity against v1.0.0 passed, 0 disallowed; ov1 to ov5 archived tables, ov6 table, lists and workbook verified.
- ov5 CombZ tables archived to `analysis_ready/history/retired/later_outcome_combz_v5_150181b6/` with `ARCHIVE_RECEIPT.csv` (7 files, read-only, hashes verified); producer run live: animal level `e93d6383...`, byte-identical to the two sandbox runs; thresholds `62edce01...`, component definition `a0025d54...`.
- CONTROL rehearsal (Order, step 2): 23 of 23 tables byte-identical to `v105_dv2_968b595` (233 models). A first attempt was stopped by a network drop of the data share before it finished; its partial output was set aside and the rehearsal was run again in full.
- Stage 09 (10 and 5 min): ladder outcome = CombZ `e93d6383` for 111 animals; the outcome moves for exactly the 58 tracked females (the animals whose CombZ moved), the groups and every other column are unchanged; the group-blind early-window coverage summary is unchanged. The ov5 Stage 09 output is kept in `_migration_control/stage09_before_iss_fixes_20261103/`.
- RELEASE at `8a776b9` (2026-11-03): 23 tables, 233 models. The 19 tables that use only the labels (estimates, exposure, multiplicity and the rest) are byte-identical to v105; the four that use CombZ values change (`canonical_window_metrics`, `continuous_estimates`, `stage09_cv_sensitivities`, `stage09_batch_adjusted_sex_interaction`).
- Bundle `ebb_v106_20261103_d4f3b7c` (Stage 16b at `d4f3b7c`; manifest `046d4622...`; the sample-size table G is byte-identical to ebb_v105). The runs downstream of it are listed in `docs/BEHAVIOR_OUTPUT_ACTIVATION_RECORD.md` (2026-11-03).
