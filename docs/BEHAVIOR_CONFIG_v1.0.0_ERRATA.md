# Errata and provenance notes for the frozen behaviour configuration v1.0.0

The frozen configuration is `Functions/behavior_analysis_config.R` v1.0.0: JSON SHA-256 `33d22430b0e6d3a45a28bea8546a185c523aedf72055ddf5ae208cff51f8950e`, frozen 2026-09-27 at commit `a9b7a2c`. The immutable record is `analysis_ready/canonical/behavior_config/v1.0.0/`.

**This file does not change v1.0.0.** It records where the frozen text is imprecise or incomplete relative to what the code and data actually do. None of the points below changes a model, estimate, test, multiplicity family or decision of the frozen analysis. The points were found in the 2026-09-27/28 independent verification audit, whose evidence is in `e9_behavior_rationalization_audit_2026-09-27/evidence/final_audit/`.

A documentation-only revision, v1.0.1, is **proposed** at the end. It is not applied. If it is adopted, it must be frozen as a new version under `meta$change_rule`; v1.0.0 stays preserved and remains the version the Stage 29 run and bundle `ebb_v100_20260927_95e5dc8` used.

## E1. Seed rule: "on-grid reads only" vs preprocessing that snaps off-grid reads

**Frozen text** (`event_stream$seed`): the seed is "the last on-grid raw read before the file's first timestamp t0". The Stage 01 rule is implemented literally in `Functions/rfid_event_stream.R`.

**Actual preprocessing** (`Functions/animalpos_preprocessing_helpers.R`, `animalpos_position_id`): off-grid reads are floor-snapped to a PositionID and kept in the window stream. The state at t0 is therefore not always the position the same read would receive one second later.

**Extent:** the "snapped" seed rule would pick a different read for 34 of 420 seeds, and a different position for 27 of them. Evidence: `V2_outcomes/v2_variant_diff_snapped_any.csv`, `D3_seed_rule/`.

- 69 animal-windows change in at least one metric.
- Only 8 windows change their event count, by at most 1 event, i.e. at most 0.083 crossings/h.
- **At CC1:**
  - no SIS animal's event count or crossing rate changes;
  - the only CC1 event-count change is in a CON female (OR415, +1 event);
  - two SIS females in B3|sys.1 (OR428 and OR432, both SUS) change only position-based metrics: shared zone use +0.0006, and occupancy dispersion -0.031 for OR428;
  - four B2|sys.5 males change shared zone use by at most 0.013.
- Across all CCs the maximum changes are:

  | Metric | Maximum change |
  |---|---|
  | shared_zone_use | 0.020 |
  | occupancy_dispersion | 0.133 bits (OR426, CC3) |
  | fragmentation | 0.009 |

- **Effect on the frozen CC1 estimates** (refitted with the variant values; `D3_seed_rule/d3b_all_constructs.csv`):

  | Construct | Effect |
  |---|---|
  | crossing rate (Q1, female and male RES-SUS) | identical to 7e-9 |
  | fragmentation | identical |
  | shared zone use | Q1 0.01281 -> 0.01038 (0.08 SE); p 0.657 -> 0.719 |
  | occupancy dispersion | Q1 -0.1341 -> -0.1321; p 0.244 -> 0.251 |

  No Holm decision changes.

**Correction to an earlier statement.** The 2026-09-27 audit summary said "no female CC1 window is affected". That is imprecise. The corrected statement is that no CC1 crossing rate of any SIS animal is affected. Position-based metrics of two SIS female CC1 windows change slightly, and one CON female CC1 window gains one event.

## E1b. The first reader of each file is never seeded

`mmm_evs_seeds` seeds only "late" animals, i.e. those whose first read is after t0. The single animal whose first read **defines** t0 in each SourceFile is never seeded. For that animal:
- its first read counts as the start of observation;
- the change from its last pre-t0 raw read is not counted.

This affects 24 of the 444 active windows, each by -1 event (-0.083/h). At CC1 the affected animals are 13857, 675, OQ762, OR140, OR420 and OR550.

Stage 01 uses the same rule, so the Stage 01 event gate cannot detect it. The historical half-hour pipeline counted this crossing, through its 18:30 carry-in.

Correcting E1 and E1b together (`B1_main/b1_09`) changes the frozen female CC1 RES-SUS from -0.7079 (p 0.7257) to -0.7123 (p 0.7242), and the male from +2.2887 to +2.3020. No decision changes.

## E2. `cadjust = TRUE` has no effect with HC3

**Frozen text** (`sensitivities$SHARED_ZONE$D1$longitudinal`): `sandwich::vcovCL(..., type = 'HC3', cadjust = TRUE, multi0 = FALSE)`.

`sandwich::vcovCL` applies the G/(G-1) cluster adjustment only for HC0/HC1. For HC2/HC3 the bias adjustment replaces it, and `cadjust` is ignored. The effective D1 longitudinal estimator is therefore two-way HC3 without a G/(G-1) factor.

This is exactly what was null-calibrated before the freeze: HC3 rejected 3.0% at nominal 5%. The results are correct; the argument is inert.

## E3. Standardizer definition

**Frozen text** (`metrics$<construct>$standardizer_definition`): "CC1 SIS pooled within-batch SD".

**Actual computation** (pre-freeze, `evidence/revision_2026-09-27/rev_01_design_rank_precision.R:40`): `sd(resid(lm(y ~ Batch)))` on the 87 (or 85) CC1 SIS animals. That uses an n-1 divisor, not the pooled within-batch n-6 divisor, so the frozen constants are the pooled SD multiplied by sqrt((n-6)/(n-1)):

| Construct | Frozen constant | Pooled within-batch SD |
|---|---|---|
| crossing rate | 5.1698 | 5.3270 |

This affects only the supplementary standardized values (by about 3%). Raw-unit results are unaffected, and the constants are used as frozen.

## E4. Random-slope evidence numbers are REML likelihood ratios

**Frozen text** (`models$TR_POOLED$random_slope$evidence`): "LR 21.7, dBIC -15.8 (F -7.1, M -3.2); covariance dBIC +5.7".

These are REML comparisons. That is valid, because the fixed parts are identical. Under ML the support for the uncorrelated cc1 slope is stronger (`V5_het_slope`):

- LR 23.63, boundary p 5.8e-7, dBIC -17.78 (F -8.57, M -3.43);
- covariance still not supported (dBIC +5.57).

## E5. Cohort description

**Frozen text** (`population$rfid_cohort`): "6 B1 males never tracked (0001, 0002, OQ750-OQ753)".

- 0001, 0002, OQ750 and OQ753 appear in no raw file.
- OQ751 (B1 CC1 sys.2, 223 reads) and OQ752 (B1 CC1 sys.5, 603 reads) **were** tracked at CC1 and were removed by `raw_data/excluded_animals.csv`. Their absence from CC2-CC4 is in the raw data.
- The `excluded_animals.csv` entry `HKH0-OR567` matches no raw label; OR567 itself is excluded.
- The analysis population is unaffected.

## E6. Items that the text implies but the code does not do (none fired in the v1.0.0 run)

- **`diagnostics$zone_variance`.** If triggered, comparator B becomes co-primary for shared zone use. The code only records `triggered`. It did not fire: CC1 LR 1.42 (dBIC +3.02); CC1-CC4 LR 3.21 (dBIC +2.63).
- **`models$CONTINUOUS`.** "CR2 SE as robustness" is filled only for the pooled slope rows, not for the by-sex rows.
- **D2 longitudinal implied magnitude.** The code uses beta_k x f_k with the CC-k factor. The exact animal-level change of DiD from CC1 to CCk would be (beta_sex + beta_k) f_k - beta_sex f_1. Both forms lie inside the primary CIs, and no assessment changes.
- **`hardware_flag` column.** It is defined as n_positions_occupied < 8 and flags 7 windows, including 692 CC1. S13 correctly uses the frozen hard-coded list of 6 and retains 692. The column is descriptive only.
- **Kenward-Roger on singular fits.** KR retains the zero variance component and is mildly conservative: SE up to 4.1% larger than the fit without it. Five focal fits are singular, and no Holm decision changes (`D2_singular/d2_singular_holm.csv`).
- **Pre-freeze longitudinal dyad-robust null calibration.** The 14-17% rates quoted in `d2_calibration/RESULTS.txt` cannot be regenerated, because the pre-freeze `mmm_ci_d2` version was never committed. The CC1 calibrations and all CR2/HC3 calibrations reproduce exactly.

## E7. Implemented in code after the run (commit f3a25da); output and policy only

- **`sensitivities$p_value_policy`.** The D2 dyadic joint row and the D3 row no longer export a p-value. F and df are kept. The duplicated `estimand` column of the D3 row is removed.
- **`fitting$failure_rule`.** An erroring fit becomes an explicit FAILED model, with the error kept in `model_registry.csv`, instead of aborting the run.
  - Every helper returns FAILED rows for it.
  - glmmTMB convergence problems get an nlminb-vs-optim(BFGS) agreement check.
  - Unexpected errors in the robustness, diagnostic, secondary and Stage 09 blocks are recorded in `audit/run_failures.csv`.
  - The v1.0.0 run had 0 failures, and the re-run at f3a25da (2026-09-28, still config v1.0.0) also has 0: 233 models, 0 FAILED, empty `run_failures.csv`.
- **Re-run check** (`evidence/final_audit/E1_stage29_rerun_f3a25da/`):
  - 20 of 23 Stage 29 tables are byte-identical to the 0555c90 run.
  - `diagnostics.csv` gains `n_failed`, and `model_registry.csv` gains `error`.
  - `shared_zone_robustness.csv` has p_raw withheld in exactly the D2 joint row (was 0.2645) and the D3 row (was 0.7442), and the duplicated column is removed.
  - Every shared column is identical to within 1e-9.
- **Dry-run bundle check:** a bundle built from the re-run passes every 16b check. 17 of 19 bundle files are byte-identical to `ebb_v100_20260927_95e5dc8`, including P, C2, D, E and F. The remaining two show only the same added columns and withheld p-values.
- **No new FROZEN bundle has been created.** `ebb_v100_20260927_95e5dc8` remains the canonical bundle.

## E8. The Stage 29 movement variable is an RFID position-change rate, not an antenna-crossing rate (terminology only)

**Frozen text.**
- `metrics$crossing_rate`: label "antenna-crossing rate", interpretation "overall locomotor activity", unit "crossings/hour".
- `event_stream$source`: "change-only RFID reads", and the input rows are called "reads" throughout.
- The same wording appears in:
  - the fragmentation and descriptive definitions and `figure1`;
  - `behavior_analysis_config.json`, which equals the bundle's `I_analysis_config.json`;
  - two strings hard-coded in `Analysis/16b_canonical_behavior_bundle.R` (:89, :130-132), which reached bundle `ebb_v100_20260927_95e5dc8`: `A0_design_timeline.csv` line 3 and the `unit` column of `C2_estimates.csv` (122 rows).

**What the variable counts.** Evidence: Stage 30 audit V1, all 24 Stage 29 source files compared with their raw PhenoSoft logs (`stage30_sleep_cookie/evidence/wfB/V1_vendor_filter/`).
- **How a record is written.** The input rows are vendor AnimalPos position records. The vendor writes a record only when the tag's estimated position is at least 200 grid units from the last record. The estimated position is the read-weighted mean antenna position over 0.5 s; this reproduces 99.91% of 646,817 records.
- **Step size.** The smallest step is exactly 200 units in all 24 files. Every step moves at least 165 units along the long axis, i.e. about two antenna spacings.
- **Correspondence with Stage 29 events.** A Stage 29 event is one of these records, 1:1: 592,609 rows, 0 synthetic, and n_events recounted in 444/444 windows.
- **What the antennas actually log.** They read continuously. The raw logs contain 7.5–12.0 times more antenna changes than there are records (pooled 8.75×), and 92% of those changes are neighbour moves that are never registered.
- **So the variable is not:** an antenna-crossing count, a distance, or a validated measure of overall locomotor activity. A gap between records is not stillness.

**Corrected wording.**
- **Names and unit.** Use "RFID position-change rate", unit "position changes/h", and "light-phase RFID position-change rate".
- **First use.** "vendor-defined RFID position-change rate (a position change is registered only when the tag's estimated position moves at least 200 grid units, about two antenna spacings)".
- **Unchanged.** `crossing_rate` and the related ids stay as legacy identifiers. No number, model, family or decision changes.

**Where the wording occurs.** Every occurrence is in `stage30_sleep_cookie/evidence/wfC/R7_terminology_audit/r7_06_occurrence_table_v2.csv` (111 rows): frozen config, code comments, 16b export strings, bundle, MMM docs, the Figure 1 branch (legend, contract, panel labels, annotation map, rendered SVG) and master Methods.
- The frozen config v1.0.0 and bundle `ebb_v100_20260927_95e5dc8` are not edited; this erratum corrects them.
- The two 16b strings change only together with a future bundle.
- **Manuscript text is not edited here.** The Figure 1 branch needs the relabel and a re-render. The master Methods needs the unit definition.

## E9. Cage labels of four animal-files were wrong; data version v2 and a data-integrity re-run (2026-09-28)

**Finding.** In 4 of 448 animal-files the cage label (the system suffix of the vendor label) disagrees with the antenna board that read the tag. The evidence establishes that the label is wrong and the board right in all four cases. It includes the planned round cages (GroupComposition), initScan placements, the vendor placeholder-label lineage, an experimenter's note and 100% board reads. Evidence folder: `stage30_sleep_cookie/evidence/wfC/R5_cage_metadata/`.

| File | Animal | Label | Correct | Correct CageEpisodeID | Basis |
|---|---|---|---|---|---|
| B1 CC2 | OQ764 | sys.5 | sys.2 | B1\|sys.2\|CC2 | 30-s mistaken first placement in cage 5; board 2 for 4 days (99.94%); the board partition equals the planned round-2 cage |
| B1 CC2 | OQ770 | sys.2 | sys.5 | B1\|sys.5\|CC2 | 77-s mistaken first placement in cage 2; board 5 (99.89%); the board partition equals the plan |
| B1 CC2 | OQ772 | sys.3 | sys.4 | B1\|sys.4\|CC2 | never read on board 3 (100% board 4); the Dec-2022 renamed vendor outputs already had sys.4; so OQ755 was not alone |
| B6 CC4 | OR646 | sys.2 | sys.5 | B6\|sys.5\|CC4 | initScan places her directly on board 5; 100% board 5 in CC4 and all later sessions; the experimenter's sheet says "OR646_sys2 in cage 5". The label was copied from the plan. **Protocol deviation:** re-housed with former mates 00690 (CC1) and 00694 (CC3), and cage 2 ran with 3 animals |

**Data version v2.**
- **Location:** `S:/.../Analysis/Behavior/RFID/MMMSociability/data_versions/v2_cage_label_correction_2026-09-28/`, with `cage_label_corrections.csv`, `MANIFEST_SHA256.csv` and `README.txt`.
- **Contents:** identical to the original `preprocessed_data/` except the System field of these animals' rows. That is 3,961 rows in B1 CC2 and 1,982 in B6 CC4; the other 22 files are byte-identical.
- **The original is unchanged** and remains the frozen v1.0.0 input.

**Re-run under the unchanged frozen models.** Evidence: `stage30_sleep_cookie/evidence/cage_fix_rerun/`.
- **The patched copy.** Stage 29 at commit 8497516 was run as a sandbox copy with 5 documented patches (`29_CAGEFIX.diff`):
  - the input directory;
  - the output directory;
  - the run record;
  - two data-integrity gates set to the corrected expectations: 346 instead of 345 shared-zone windows, and missing-window set {OQ770, OQ771} instead of {OQ755, OQ770, OQ771}.

  No model, contrast, family, estimator or threshold was changed.
- **Control.** The same sandbox on the original data reproduces all 23 frozen tables byte for byte.
- **Result.**
  - **CC1:** every CC1 analysis is identical, including P-CC1, S-CC1-ORG, FU-CC1, the continuous and cumulative estimates, the lag block and Stage 09.
  - **Longitudinal estimates:** they change by at most 0.47 SE (shared-zone use, TR_BY_SEX) and by at most 0.07 SE for the other constructs; SEs change by at most 7%.
  - **Q2b joint tests:**

    | Construct | p (frozen) | p (corrected) |
    |---|---|---|
    | shared-zone use | 0.826 | 0.755 |
    | position-change rate (crossing_rate) | 0.954 | 0.954 |
    | fragmentation | 0.388 | 0.372 |
    | occupancy dispersion | 0.478 | 0.470 |

  - **No multiplicity decision changes.** 24/24 family members are still non-rejecting.
  - **Other decisions:** no robustness label, heteroscedasticity materiality flag, diagnostic trigger or shared-zone D1/D2 decision changes.
  - **LOBO:** shared-zone Q2b component c2 becomes robust to single-batch removal (5/6 → 6/6).
- The frozen outputs and bundle are not replaced. Whether the corrected results become the reported ones is the user's decision.

## E10. Group guard of the canonical reader (commit 8497516)

`mmm_evs_read_preprocessed` checked for a Group column after `fread(select = ...)` had already dropped it, so the guard could never fire. It now checks the file header first.
- On the 24 inputs the reader returns an identical table (592,609 rows), and none of them has a Group column.
- The sandbox control run at 8497516 reproduces all 23 frozen tables byte for byte.
- A synthetic contract test (`Testing/tests/test_rfid_event_stream_group_guard.R`) fails on the pre-fix code.
- Because canonical code has changed since the Stage 29 run commit, a future bundle needs a Stage 29 re-run at the new commit.

## Proposed v1.0.1 (documentation only; not applied)

| Field | Proposed text change |
|---|---|
| `event_stream$seed` | State that the seed is the last **on-grid** raw read before t0 (Stage 01 rule), and that preprocessing floor-snaps off-grid reads **inside** the window. State that the animal whose first read defines t0 is not seeded (E1b). Quote the extents in E1 and E1b. |
| `sensitivities$SHARED_ZONE$D1$longitudinal` | Drop `cadjust = TRUE` or annotate "inert for HC3". |
| `metrics$*$standardizer_definition` | "SD of CC1 SIS residuals from lm(y ~ Batch), n - 1 divisor". Values unchanged. |
| `models$TR_POOLED$random_slope$evidence` | Label as REML LR; add the ML values from E4. |
| `population$rfid_cohort` | Replace "never tracked" with the E5 description. |
| `fitting$failure_rule`, `fitting$optimizer_check` | Describe the FAILED-row mechanism, the glmmTMB optimizer check and the block-level `run_failures.csv`. |
| `diagnostics$zone_variance` | State that the co-primary consequence is applied by the analyst (not programmatically) if triggered. |
| `event_stream$source`, `$seed`, `$carry_forward`, `$event` | "vendor AnimalPos position records, written only when the estimated tag position has moved >= 200 grid units"; "position record" instead of "read"; carry-forward is "an assignment rule, not an observed location" (E8). |
| `metrics$crossing_rate` label, interpretation, unit (+ display_name) | "RFID position-change rate"; "vendor-registered position changes (>= 200 grid units, about two antenna spacings) per observed hour; not an antenna-crossing count, a distance or a validated locomotor measure"; "position changes/hour"; `crossing_rate` kept as legacy identifier (E8). |
| `metrics$light_phase_crossing_rate`, `windows$light_phase$role` | "light-phase RFID position-change rate", "position changes/hour"; never "sleep" or "rest" (E8). |
| `metrics$fragmentation$definition`, `metrics$descriptive` | "position change(s)" instead of "crossing(s)"; 1341.67 s is "3-process long-gap boundary of vendor inter-record intervals; not a rest or sleep criterion" (E8; provenance audited in Stage 30 R4). |
| `figure1` panels, units | "RFID position-change rate", "position changes/h" (E8). |
| `population$expected_counts$shared_zone_use$windows` and the Stage 29 complete-case missing set | For data version v2 only: 346 and {OQ770, OQ771} (E9). The frozen v1.0.0 values stay with data version v1. |
| `meta$change_log` | "v1.0.1: documentation only; no analytic change; changed after outcome inspection (errata E1-E10)". |

The full terminology row list is `stage30_sleep_cookie/evidence/wfC/R7_terminology_audit/r7_08_v101_rows.csv`.

## E11. Bundle provenance: stage29_started_at was written as epoch seconds (16b; provenance only)

`Analysis/16b_canonical_behavior_bundle.R` read `run_manifest.csv` with `fread` using automatic types. The ISO timestamp `started_at` became a POSIXct value, and `c()` then coerced it to its number of seconds.

- Bundle `ebb_v100_20260927_95e5dc8` therefore records `stage29_started_at = 1790526632`, which is 2026-09-27T18:30:32+0200. This is the 0555c90 run's `started_at`; it was verified against the archived snapshot.
- From config v1.0.1 on, 16b reads the run manifest as character. The key keeps its name and order, and the value is the ISO string.
- The same change protects commit hashes that consist only of digits and 'e' from being read as numbers.
- Nothing else in ebb_v100 is affected. The bundle is not edited.

## E12. Count correction: tables that differ between data versions v1 and v2

The cage-label re-run changes 15 of the 23 Stage 29 tables, not 17. The other 8 are byte-identical:

- continuous_estimates
- cumulative_window_estimates
- lag_block_estimates
- stage09_batch_adjusted_sex_interaction
- stage09_cv_sensitivities
- validation_anchor_vs_stage28
- validation_events_vs_stage01
- validation_window_coverage

Evidence: `cage_fix_rerun/compare_cagefix/table_summary.csv`, re-checked by hash in the E3 release rehearsal.

## Proposed v1.0.1: status

The documentation-only v1.0.1 proposed above has been **applied**. It was frozen at commit `b2ce507` with JSON SHA-256 `236a1b0827ee5bee9f5a42691f976c8279479e93b67ac9208a590e884ce8eaf7` and bound to data version `v2_cage_label_correction_2026-09-28`. Details are in `docs/STAGE29_RELEASE_v1.0.1_dv2.md`.

Two aspects changed from the proposal:

- **The complete-case set and the shared-position window count** now live in `data_versions`. The frozen v1.0.0 values stay in `population$expected_counts` as the data-version v1 facts.
- **Terminology.** The shared-position display name is "shared RFID-position occupancy" (user decision 2026-09-29, item 31). The metric is strictly simultaneous, so "occupancy" replaces the earlier proposal "use".

## E13. The outcome was corrected upstream; outcome versions and config v1.0.2 (2026-10-17)

The endpoint workbook was corrected on 2026-10-16 by logged scripts (SISanalyzer `workbook_corrections` 09-14; `SIS_Analysis/WORKBOOK_LOG.csv`), and 00317's novel-object video is re-tracked:

- batch 1 novel-object D2 had come from a 2024 tracking run; it is now the analysed SLEAP value;
- blank adrenal weights (00314; OR126 in the male reference) had been scored as 0; damaged or missing organs now carry no organ score and leave the CON reference (OQ765, a larger adrenal with no recorded defect, stays);
- the female corticosterone sex-pooled reference had included four batch 1 male CON animals and missed the batch 4 female CON.

CombZ changes for every animal. The whole cohort has 39 SUS instead of 35 (OQ750, OQ752, OR419 and OR434 move from RES to SUS); among the 111 RFID animals only OR419 and OR434 change group. The CombZ producer reads the corrected workbook from version 2 on (`docs/COMBZ_CANONICAL_DEFINITION.md` section 4c).

Every frozen run used the earlier outcome (CombZ table `1f6a2a69...`, list `dea3804b...`). Config v1.0.2 therefore binds Stage 29 to a hashed outcome version (`outcome_versions`), as v1.0.1 bound it to a data version: `ov1_original` is that earlier outcome and carries the frozen v1.0.0 RES/SUS counts, `ov2_corrected_workbook` the corrected one. No numeric or logical leaf changes; `population$primary$expected_by_sex_group` keeps the v1.0.0 values. Release record: `docs/STAGE29_RELEASE_v1.0.2_ov2.md`.

## E14. Fewer organ exclusions; outcome version ov3 and config v1.0.3 (2026-10-22)

E13 left every organ with a dissection note unscored. The recorded weights show that only a missing whole gland lowers the weight: against intact animals of the same sex, batch and condition, adrenals with a piece missing or broken weigh -3% (95% CI -17 to +15%; individually 93-110% of comparable animals) and adrenals with one gland missing -54% (SISanalyzer `workbook_corrections/18_validate_organ_exclusions.R`). On 2026-10-21 the workbook was corrected again (`workbook_corrections` 18-20; `SIS_Analysis/WORKBOOK_LOG.csv`):

- the adrenals of OQ764, 1546, OR414, OR416, OR425, OR429 and OR434 and the spleen of OR414 are scored again, and OR414 and OR416 (CON) return to the female reference;
- OQ750's and OR419's adrenals (one gland missing) and OR419's spleen stay unscored.

CombZ changes for 57 females and OQ764; the female threshold moves from -0.333634857 to -0.321735613. The cohort has 38 SUS instead of 39; OR434 (an RFID animal) moves from SUS to RES and is the only group change. The producer is unchanged (version 2; `docs/COMBZ_CANONICAL_DEFINITION.md` section 4d).

An outcome version is immutable, so config v1.0.3 adds `ov3_organ_exclusions` (release; CombZ table `ac6d6693...`, list `83e097e9...`, workbook `7471c57d...`) and marks `ov2_corrected_workbook` superseded, with its table archived. No numeric or logical leaf changes. Release record: `docs/STAGE29_RELEASE_v1.0.3_ov3.md`.

## E15. Novel object scored with fixed objects; outcome version ov4 and config v1.0.4 (2026-10-26)

The tracked object keypoints of the novel-object videos could jump onto the other object while the mouse was at it (G0N2/OR420 in 78% of the frames, Y8G0/OR419 10%, W6Q1, M4P5, L9X0 less), so contact was missed exactly when it happened. Every novel-object video (test and habituation) is rescored with both objects held at their median position over the frames in which they are more than 10 cm apart (SLEAPanalyzer 46ed689, release `2026-10-26_exp9_all-batches_canonical-fixed-objects`); agreement with the manual scoring of batch 1 improves (D2 concordance 0.842 to 0.869). SISanalyzer `workbook_corrections` 23-25 carry the rescored D2 of every animal into the workbook (`74136467...`).

The NOR component and CombZ of almost every animal change (median 0.0066, max 0.263, OR419); the thresholds move to -0.430645863 (male) and -0.324382285 (female). No RES/SUS label changes (38 SUS; lists byte-identical); the components present are unchanged. The producer is unchanged (version 2; `docs/COMBZ_CANONICAL_DEFINITION.md` section 4f).

An outcome version is immutable, so config v1.0.4 adds `ov4_fixed_objects` (release; CombZ table `25672ebd...`, list `83e097e9...`, workbook `74136467...`) and marks `ov3_organ_exclusions` superseded, with its table archived. No numeric or logical leaf changes. Release record: `docs/STAGE29_RELEASE_v1.0.4_ov4.md`.

## E16. Batch 1 corticosterone of OQ754 and OQ764 paired as recorded; outcome version ov5 and config v1.0.5 (2026-11-02)

`Data_Cort.xlsx`, the source of the batch 1 corticosterone values, paired animal 754 with code R803 and 764 with R8K7. The Timeline code key (OQ754 = R8K7, OQ764 = R8O3, written R803 on the plate) and the ELISA plate plans (R8K7 / 754 in wells D4-D6 and R803 / 764 in wells H4-H6 of both plates) pair them the other way; the other 18 batch 1 animals agree with these records exactly (Planning issue ISS017). After the ELISA QC, SISanalyzer `workbook_corrections` 26-28 pair them as recorded in the workbook (`e1ea1f49...`): OQ754 4.087 / 487.69 ng/ml, OQ764 23.45 / 213.33.

Both are batch 1 SIS males, so no CON reference and no threshold changes; only the corticosterone component and CombZ of the two change. OQ764 moves from SUS to RES (CombZ -0.875 to -0.142; RFID-tracked, CC1); OQ754 stays SUS (-0.910 to -1.642); 37 SUS. The producer is unchanged (version 2; `docs/COMBZ_CANONICAL_DEFINITION.md` section 4g).

An outcome version is immutable, so config v1.0.5 adds `ov5_b1_cort_pairing` (release; CombZ table `150181b6...`, list `fa7b6e91...`, workbook `e1ea1f49...`) and marks `ov4_fixed_objects` superseded, with its table archived. No numeric or logical leaf changes. Release record: `docs/STAGE29_RELEASE_v1.0.5_ov5.md`.

## E17. ISS input audit: batch 3 baseline corticosterone, weighings, OQ751 novel object; outcome version ov6 and config v1.0.6 (2026-11-03)

An audit of the six CombZ components found three input errors, corrected upstream in the workbook (`a233c003...`; SISanalyzer `workbook_corrections` 29-37). (1) The batch 3 baseline corticosterone plate had been converted with the batch 1 baseline standard curve (the formula copied to every digit); its own standards read 88% too low under it. It is recalculated with a curve fitted to its own seven standards: batch 3 baselines rise from a median 0.08 to 12.1 ng/ml, every batch 3 corticosterone component and the female CON reference move, so every female CombZ changes (-0.18 to +0.65) and the female threshold moves from -0.324382 to -0.344456. (2) The two weighings missing from `bodyWeight_long` (batch 3 weighing 8, batch 6 weighing 6) were added and batch 6's weighings numbered as in the raw file; the `weight_dev` window is kept (batch 6 weighing 3 to 7, the same two weighings), so no value changes. (3) OQ751's novel-object video had been scored with OQ771's arena and object positions (a copied geometry file); scored with its own, its CombZ moves from -0.0849 to -0.0905. No group changes (37 SUS, list `fa7b6e91...`). The producer's logic is unchanged (version 2); only its `weight_dev` description now names batch 6 weighing 3 to 7 (git blob 3303304e -> 7531c2b6, cc0f539), so the component definition table moves (a3696795... -> a0025d54...); its workbook pin moved to a233c003... (`docs/COMBZ_CANONICAL_DEFINITION.md` section 4h).

An outcome version is immutable, so config v1.0.6 adds `ov6_iss_audit_fixes` (release; CombZ table `e93d6383...`, workbook `a233c003...`) and marks `ov5_b1_cort_pairing` superseded, with its table archived. No numeric or logical leaf changes. Release record: `docs/STAGE29_RELEASE_v1.0.6_ov6.md`.
