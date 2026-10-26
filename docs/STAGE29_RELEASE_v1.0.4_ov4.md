# Stage 29 release on outcome version ov4: config v1.0.4 (novel object scored with fixed objects)

Status: DRAFT (Phase A, 2026-10-26). Nothing analytic changes.

## What this release is

The frozen Stage 29 characterisation rerun on the outcome of 2026-10-26 (erratum E15): every novel-object video is scored with both objects held at fixed positions, because the tracked object keypoints could jump onto the other object during contact.

- **Configuration.** v1.0.4 is a further outcome-version revision of the frozen v1.0.0 (analytic parent, JSON SHA-256 `33d22430...`, commit `a9b7a2c`); the identity gate must pass with 0 disallowed differences.
- **Outcome versions.**

  | Version | Tag | CombZ table | Lists | RFID SIS counts F RES/SUS, M RES/SUS |
  |---|---|---|---|---|
  | `ov1_original` | ov1 | `1f6a2a69...` (archived) | sus `dea3804b...` (35) | 28/18, 25/16 |
  | `ov2_corrected_workbook` | ov2 | `5acb9a25...` (archived) | sus `65821453...` (39) | 26/20, 25/16 |
  | `ov3_organ_exclusions` | ov3 | `ac6d6693...` (archived to `analysis_ready/history/retired/later_outcome_combz_v3_ac6d6693/` in Phase B) | sus `83e097e9...` (38) | 27/19, 25/16 |
  | `ov4_fixed_objects` | ov4 | `25672ebd419419bc3842d2a7ca04301a1bed2494fb8c7994ad34b729da42f848` (producer v2, unchanged; workbook `74136467...`) | sus `83e097e9146dcfb95b135862fc47d2420d1c271513b64f60b23a7e1198b30fb4` (38), con `eddd2ee9...` | 27/19, 25/16 |

  The ov4 table hash comes from two sandbox producer runs (byte-identical) on the installed workbook; the parity gate against the workbook passed. No RES/SUS label changes; CombZ values and the thresholds (male -0.430645863, female -0.324382285) do.
- **Data version.** Unchanged: `v2_cage_label_correction_2026-09-28` (dv2).
- **Stage 29 run.** `analysis_ready/pipeline/29_canonical_behavior_releases/v104_dv2_<commit>/` (Phase B).
- **Bundle.** `ebb_v104_<date>_<commit>`; supersedes `ebb_v103_20261022_26de745`.
- **Preserved unchanged as provenance:** configs v1.0.0 to v1.0.3, bundles ebb_v100 to ebb_v103, every earlier Stage 29 run, and the v1 to v3 CombZ tables (archived with receipts).

## Order (Phase B)

1. Producer live (after archiving the ov3 tables with a receipt); config v1.0.4 frozen_on; freeze.
2. CONTROL rehearsal: v1.0.4 code, data version dv2, outcome version ov3 (archived table), before Stage 09 is rerun. PASS: all tables byte-identical to `v103_dv2_78a6c60`.
3. Stage 09 (10 and 5 min) on the ov4 outcome. Stages 01 and 08 carry only the group labels, which do not change: not rerun (to be confirmed by their inputs).
4. RELEASE run (ov4), then 16b.

## Verification record

(Phase B)
