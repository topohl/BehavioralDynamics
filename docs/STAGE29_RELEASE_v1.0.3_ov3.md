# Stage 29 release on outcome version ov3: config v1.0.3 (narrowed organ exclusions)

Status: PREPARED (2026-10-22); the run follows the Phase B' order below. Nothing analytic changes.

## What this release is

The frozen Stage 29 characterisation rerun on the outcome of 2026-10-21 (erratum E14): adrenals with only a piece missing or broken and OR414's spleen are scored again, because their recorded weights equal those of intact animals.

- **Configuration.** v1.0.3 is a further outcome-version revision of the frozen v1.0.0 (analytic parent, JSON SHA-256 `33d22430...`, commit `a9b7a2c`). The identity gate passes with 0 disallowed differences and every semantic check, including the outcome-version checks (complete binding, parent outcome version with the frozen counts, every version keeping the frozen SIS total of 87).
- **Outcome versions.**

  | Version | Tag | CombZ table | Lists | RFID SIS counts F RES/SUS, M RES/SUS |
  |---|---|---|---|---|
  | `ov1_original` | ov1 | `1f6a2a69...` (archived) | sus `dea3804b...` (35) | 28/18, 25/16 |
  | `ov2_corrected_workbook` | ov2 | `5acb9a25...` (archived to `analysis_ready/history/retired/later_outcome_combz_v2_5acb9a25/` in Phase B') | sus `65821453...` (39) | 26/20, 25/16 |
  | `ov3_organ_exclusions` | ov3 | `ac6d66932dc5d4a21874c441dad00d1625a343873859c47a33ac2e10a94f0a0a` (producer v2, unchanged; workbook `7471c57d...`) | sus `83e097e9146dcfb95b135862fc47d2420d1c271513b64f60b23a7e1198b30fb4` (38), con `eddd2ee9...` | 27/19, 25/16 |

  The ov3 table hash comes from two sandbox producer runs (byte-identical) on the installed workbook; the parity gate against the workbook passed (117 animals, max |CombZ difference| 5e-15, 0 group mismatches).
- **Data version.** Unchanged: `v2_cage_label_correction_2026-09-28` (dv2).
- **Stage 29 run.** `analysis_ready/pipeline/29_canonical_behavior_releases/v103_dv2_<commit7>/` (Phase B').
- **Bundle.** `ebb_v103_<date>_<commit7>`; supersedes `ebb_v102_20261019_677ed97`.
- **Preserved unchanged as provenance:** configs v1.0.0 to v1.0.2, bundles ebb_v100 to ebb_v102, every earlier Stage 29 run, and the v1 and v2 CombZ tables (archived with receipts).

## Gates

No new gate: the v1.0.2 gates bind whichever outcome version is the release (Stage 29 table hash and count gate, Stage 09 currency; 16b release binding, label equality and 5-min currency; the freeze script checks the release table, its lists and workbook, and every archived table).

## Order (Phase B')

1. Producer live (after archiving the ov2 tables with a receipt); config v1.0.3 frozen_on; freeze.
2. CONTROL rehearsal: v1.0.3 code, data version dv2, outcome version ov2 (archived table), before Stage 01 and Stage 09 are rerun. PASS: all 23 tables byte-identical to `v102_dv2_a46be6a`.
3. Stage 01 and Stage 09 (10 and 5 min) on the ov3 outcome (Stage 01 with 4 workers).
4. RELEASE run (ov3), then 16b.

## Verification record

To be filled after the run.
