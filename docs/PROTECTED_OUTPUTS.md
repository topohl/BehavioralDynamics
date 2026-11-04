# Protected outputs: the guard of isolated runs and the round-level check

## What is protected
`mmm_protected_output_locations()` in `Functions/protected_outputs.R` returns `data.table(location, class, note)`. The classes are:

- **live_output**, under `<project root>/analysis_ready/`:
  - `analyses/` folders: `spatial_occupancy`, `cc4_grid_exposure`, `hmm_states`, `posthoc_cohort_followups`
  - `pipeline/` folders: `29_canonical_behavior_releases`, `29b_posthoc_con_contrasts`, `29c_posthoc_movement_combz_fit`, `29d_posthoc_reporting_statistics`, `29e_posthoc_prediction_ladder`, `29f_posthoc_cage_change_series`, `30_exploratory_screen`, `32_behavior_exposure_adaptation`, `09_early_prediction`, `28_rfid_behavioral_domains`
  - `canonical`, `quality_control/{raw_acquisition,tracking_integrity}`, `history/tracking_integrity/10sec`, `foundations`
- **publication_copy**: `publication_ready/{tables,figures/single_panels}/spatial_occupancy`
- **input_raw_logs**: the raw antenna logs (`mmm_raw_antenna_root()`)
- **input**: `MMMSociability/raw_data` and `MMMSociability/data_versions`
- **isolated_runs**: the whole `<Behavior>/RANM` tree. Earlier runs of every tool, including the same tool, are protected. Only the current run's `runs/.tmp_<id>` and `runs/<id>` are left out.
- **manuscript**: `Exp9_manuscript/source_data` and `Exp9_manuscript/provenance`
- **repo_pin**:
  - `docs/spatial_exclusions/`
  - `Functions/behavior_analysis_config.R`
  - `docs/frozen_output_pins/`
  - `docs/behavior_output_producer_reruns/stage19_*.csv`
  - `docs/rfid_calibration/`
- **write_refused**: the project root, the Exp9_manuscript checkout and the MMMSociability repository. No isolated run may write into these. They are not snapshotted beyond the folders listed above.

## Snapshots
Every protected file is recorded by size and time stamp. sha256 is taken for:

- every repository pin file;
- every file whose name matches `manifest|ledger|registry|output_files_sha256|input_hashes|run[.]csv|BUNDLE_REGISTRY|00_manifest`.

On the live root this is about 5,200 files, of which about 170 are hashed (3.7 MB).

Windows thumbnail files (`Thumbs.db`, `desktop.ini`, `.DS_Store`) are not listed.

## Wiring an isolated builder (main block only)
```r
source_mmm_helper("protected_outputs.R")          # also sources qc_run_protection.R and frozen_input_guard.R if needed
base  <- mmm_isolated_output_root_check(<output root>, project_root)
guard <- mmm_protection_guard_begin(base, run_id, "<tool>", project_root)   # before any write
tmp   <- file.path(base, "runs", paste0(".tmp_", run_id))
# ... build everything in tmp ...
mmm_protection_guard_end(guard, file.path(tmp, "manifest"))   # writes protection_snapshot_before.csv, protection_check.csv
# then write manifest/output_files_sha256.csv (it lists both protection files) and rename tmp to runs/<run_id>
```

`begin()` refuses an output base that lies in, equals or contains a protected location:

- In RANM, the run's folders may not lie in, equal or contain an earlier run's folder or any other RANM entry.
- So a base inside an earlier run, or an existing run id, is refused.
- A base inside a `runs` folder (`<tool>/runs`, `<tool>/runs/x`) is refused, and so is an existing `runs/.tmp_<run_id>` unless the caller passes `resume = TRUE`.
- On a sandbox project root (`MMM_BEHAVIOR_PROJECT_ROOT`), the live `<Behavior>/RANM` runs and the live `Exp9_manuscript` are still refused as output bases (registry classes `isolated_runs_live` and `write_refused`); they are not snapshotted then.
- A new `RANM/<tool>`, or a new run of an existing tool, is accepted.

`begin()` also calls `mmm_frozen_guard_before()`; on a sandbox root it does nothing.

`end()` stops when a protected file was added or removed, or when its size or time stamp changed and its bytes cannot be confirmed. Specifically:

- An unhashed file whose size or time stamp changed counts as changed.
- A hashed file rewritten with identical bytes passes.
- A changed frozen pin also stops the run.

After a stop, nothing may be published from the `.tmp_` folder.

## Limits
- **Concurrent writes:** a file that another session writes into a protected location during a run also stops it. Examples are a concurrent RANM run, a manuscript import or a calibration document. The guard cannot tell such a write from a change made by the run itself. Run isolated builders one at a time, and do not write run logs into protected folders.
- **Path spelling:** use the same spelling (drive letter or UNC) for the output base and the project root.

## Round-level check
```
Rscript Testing/audits/verify_protected_outputs.R --tier=1 [--run-id=<id>] [--output-root=<absolute>] (--first-run | --baseline=<earlier run folder>)
```
Run it once at the start of a round with `--first-run` and once at the end with `--baseline=<the start run folder>`, with no
builder running. Without either flag, `baseline_diff` is `not_run` and the check FAILS: a run without a baseline compares only
the files that have a self-manifest or record, and `tables/unchecked_files.csv` lists the rest (their count is in `run.csv`).

- **Default output root:** `<Behavior>/RANM/protected_output_checks/runs/<id>`.
- **Run ids:** the default id needs committed code; `dev*` ids may run on uncommitted code.
- **Tier 1:** existence and recorded sizes, plus the hashes of the small manifests that the chain checks compare. About 12 s.
- **Tier 2:** sha256 of every listed and every protected file except the raw logs. About 5 GB; ask before running it.
- **Exit status:** 1 when any check fails.

| check | compared with |
|---|---|
| frozen_pins | the registered runs' pin lists and `docs/frozen_output_pins/` (118 files) |
| stage29_v101_release | its `audit/output_manifest.csv` |
| registered_runs | `audit/output_manifest.csv` of Stage 29 v1.0.0, 29b, 29c, 30, 32 v1.1 and the Stage 33 post hoc runs |
| stage19_record | `stage19_20261012.csv` overlaid by `stage19_20261012b.csv` and `stage19_20261025.csv` (38 live files, the overlay's prior hashes, the 19 publication copies pinned by name in `VPO_STAGE19_COPY_FILES`: a missing copy fails) |
| stage31_runs | each of the seven Stage 31–31d folders' `manifest.csv` or `audit/output_manifest.csv`; no other folder |
| stage31_censored | `audit/output_manifest.csv` of the censored run(s) in `RANM/cc4_grid_exposure_censored` |
| ranm_runs | every RANM run's `manifest/output_files_sha256.csv`, with no unlisted file; every run of `VPO_RANM_RUNS` must exist (later runs: through `--baseline`) |
| stage00b_ledger_chain | `runs_ledger.csv` → each run's `output_files_sha256.csv` → its files; ledger rows = run folders; ledger prefix (with `--baseline`) |
| canonical_bundles | `BUNDLE_REGISTRY.csv` → `00_manifest.csv` → files |
| manuscript_imports | `Exp9_manuscript/provenance/source_manifests/*_manifest.csv` |
| recorded_inputs | the input hashes recorded by the pin lists and by `srs_v1.1_9b18624` |
| repo_pins | `SXM_RELEASED`, the S13 digest and the configuration byte pin (read from the tests), the calibration criteria and schedule pins |
| baseline_diff | the earlier run's `snapshot/baseline_snapshot.csv`; only new RANM run folders may appear (`--first-run`: recorded as the round's first snapshot; neither flag: `not_run`, a failure) |

Outputs:

- `tables/summary.csv`: PASS/FAIL per check and overall.
- `tables/check_<name>.csv`: one row per file.
- `snapshot/baseline_snapshot.csv`: the reference for a later `--baseline` run.

Files that have no self-manifest or record are covered only by the baseline snapshot; `tables/unchecked_files.csv` lists them
per run. They include `RANM/measurement_validation`, RANM tool-level files, the bundle `logs/` folders, Stage 29 `audit/` and
`ARCHIVE_*` files, Stage 00b `rec/` files, unpinned Stage 09/28 outputs, `canonical/behavior_config` and
`canonical/later_outcome_combz`, tracking-integrity and foundations files, Exp9_manuscript provenance and non-imported source
data, the raw logs (size and time stamp only) and repository pin files without a content pin.

Reference runs of the third round (commit 4aebc90): `vpo_t1_20261014_2327_4aebc90` (first run: 13 of 13 checks PASS) and
`vpo_t1_20261014_2333_4aebc90` (baseline comparison: 14 of 14 PASS; the only differences are the five new isolated runs:
s19c_v0.1_4aebc90, ckr_v1.0_4aebc90, cc4e_v1.0_4aebc90, cc4e_v1.0_4aebc90_isens and the first check run).

Reference runs of the fourth round (2026-10-15): `vpo_t1_20261015_0016_28c1d6f` (first run, PASS) and
`vpo_t1_20261015_0308_1a55644` (baseline comparison): every protected output unchanged; the differences are the new isolated
runs (Stage 31b-31d QC reruns, their comparison, the Stage 19 candidate v0.2) and three repository files added by the
approved calibration amendment (`acp_criteria_v1.1.csv`, `schedule_one_day_v2.csv`, `make_schedule_one_day_v2.R`), which the
check reports as added for review. Stage 31b-31d runs in RANM are checked against their root `manifest.csv`.

Reference run of the fifth round (2026-10-15; calibration amendment v3 before any data): `vpo_t1_20261015_0948_7dd32a1`,
compared with the fourth round's end snapshot `vpo_t1_20261015_0308_1a55644` (no RANM run was written in this round, so no
first run was taken): 12 of 12 content checks PASS, every protected output unchanged; baseline_diff lists only the four
repository files added by the approved amendment (`acp_criteria_v1.2.csv`, `schedule_one_day_v3.csv`,
`make_schedule_one_day_v3.R`, `acp_report_status_v1.1.csv`), reported as added for review.

Corrected-outcome round, second part (2026-10-19, Stage 32 v1.2 and the Stage 33 rerun): `vpo_t1_20261019_2305_971f6a7`,
compared with `vpo_t1_20261019_1842_8212df4` (baseline unchanged): 12 of 12 content checks PASS (121 frozen pins, 378
registered-run files, canonical bundles and manuscript imports intact). baseline_diff reports 109 paths, all in scope:
the new runs `32_behavior_exposure_adaptation/v1.2_7737eaa` (28) and `posthoc_cohort_followups/v1.0_ABCDE_3f99d4b` (77),
the read-only copy of Stage 32 addendum A2 (2), the Exp9_manuscript s30 candidate receipt re-rendered with house-style
keys (1) and the publication registry as 7c1016a left it three minutes after the 18:42 check (1). Record:
`docs/behavior_output_producer_reruns/corrected_outcome_20261019_round2_protection_reconciliation.csv` and `.json`.

Outcome version ov3 round (2026-10-22): reference run `vpo_t1_20261022_0919_c22ce6c` (PASS, 3,335 checks); end check
`vpo_t1_20261022_1418_c5758a0` against it (baseline unchanged): 11 of 12 content checks PASS (545 registered-run files,
canonical bundles and manuscript imports intact); frozen_pins reported 123 pins against the expected 121 (the new ov3 pin
lists; the expectation is now 123). baseline_diff reports 538 paths, all within the authorized rerun (Stage 01, 08 and 09
outputs, the CombZ tables and their ov2 archive, config v1.0.3, and the new runs and bundles). Record:
`docs/behavior_output_producer_reruns/organ_exclusions_20261022_protection_reconciliation.csv` and `.json`. Stage 14's 374
files have their own hash record (`stage14_20261022.csv`). Closing check `vpo_t1_20261022_1428_ee2a75c` against the 14:18
snapshot, after the records and the output index were refreshed: PASS (3,641 checks, 123 frozen pins); the next round's reference.

Reporting-statistics round (2026-10-22 to 2026-10-25): end check `vpo_t1_20261025_1859_522f497` against `vpo_t1_20261022_1428_ee2a75c`. 11 of 13 content checks PASS (545 registered-run files, 286 canonical-bundle files and 358 manuscript-import files intact). frozen_pins reported 129 pins against the expected 123: the six new pins are inputs of the Stage 29d run, and the expectation is now 129. baseline_diff reports 199 paths, all authorised:
- the Exp9_manuscript import of the ov3 bundles (aa5b2a2, after the 14:28 check);
- the SISanalyzer bundles ctp_v7, ctp_v8, ctp_v9 and ctp_v11;
- the new Stage 29d run v1.0_6c87c58 and its registry copy;
- fsb_v7 on S: and its manuscript copy;
- the proteomic statistics import;
- the manifests and registry rows these update.
Record: `docs/behavior_output_producer_reruns/reporting_statistics_20261025_protection_reconciliation.csv` and `.json`. Closing check `vpo_t1_20261025_1902_4c66cd8` against the 18:59 snapshot, after the records were committed: PASS (3,810 checks, 129 frozen pins); the next round's reference.

Stage 19 ov3 round (2026-10-25): end check `vpo_t1_20261025_2028_a36baa4` against `vpo_t1_20261025_1902_4c66cd8`. All 12 content checks PASS, the Stage 19 record chain included (106 rows). baseline_diff reports 58 paths, all from the Stage 19 rerun on the ov3 labels (`docs/BEHAVIOR_OUTPUT_ACTIVATION_RECORD.md`, 2026-10-25): its 38 live files, their 19 publication copies and the record `stage19_20261025.csv`. Record: `docs/behavior_output_producer_reruns/ov3_stage19_20261025_protection_reconciliation.csv` and `.json` (named outside the protected `stage19_*` glob). Closing check `vpo_t1_20261025_2029_2560f21` against the 20:28 snapshot: PASS (3,941 checks, 129 frozen pins); the next round's reference.

stats.xlsx CI round (2026-10-26): end check `vpo_t1_20261026_0859_27b6182` against `vpo_t1_20261025_2029_2560f21`. All 12 content checks PASS. baseline_diff reports 23 paths, all from the CI fix of stats.xlsx in Exp9_manuscript (2631c11, 322c10b): the import of `ctp_v12_20261026_6af1e09` (15), the proteomic statistics re-imported with limma's df.total and 95% CI (6) and the provenance they update (2). Record: `docs/behavior_output_producer_reruns/stats_ci_20261026_protection_reconciliation.csv` and `.json`. Closing check `vpo_t1_20261026_0859_75bb73a` against the 08:59 snapshot: PASS (3,963 checks, 129 frozen pins); the next round's reference.

Habituation round (2026-10-26): end check `vpo_t1_20261026_1747_d53a7d9` against `vpo_t1_20261026_0859_75bb73a`. All 12 content checks PASS. baseline_diff reports 30 paths, all in Exp9_manuscript: the import of `ctp_v13_20261026_b40d53f` with the 24 habituation-trial measures (15) and the conventional manifest and publication registry of the ED1-3 promotion (2; 008e96a, dfa3f43), and 13 proteomic input and statistics files that another session committed after the morning check (fb5e68f, dc90ef6). The CombZ producer's workbook pin moved to `2d59c8e3` (d53a7d9; `combz_canonical` identical). Record: `docs/behavior_output_producer_reruns/habituation_20261026_protection_reconciliation.csv` and `.json`. Closing check `vpo_t1_20261026_1749_94ae83c` against the 17:47 snapshot: PASS (4,009 checks, 129 frozen pins); the next round's reference.

Fixed-object round, outcome version ov4 (2026-10-26): end check `vpo_t1_20261026_2156_ae1bdaf` against `vpo_t1_20261026_2020_0e82816` (taken after the workbook install, before the CombZ producer ran live). All 12 content checks PASS (724 registered-run files, 355 canonical-bundle files and 427 manuscript-import files intact; 131 frozen pins, the new expectation, with the ov4 pin lists). baseline_diff reports 546 paths, all within the authorized rerun (`docs/BEHAVIOR_OUTPUT_ACTIVATION_RECORD.md`, 2026-10-26): the CombZ tables, config v1.0.4 and its frozen copy, the Stage 09 outputs, the new runs (Stage 29 v104, 29b / 29c v1.3, 29d v1.1, Stage 30 v1.3, Stage 32 v1.4, Stage 33 v1.0_ABCDE_f7bffd0) and bundles (ebb_v104, s30b_v13, fsb_v8) with their registry copies, and in Exp9_manuscript the import of `ctp_v14_20261026_f146fe4` and of the three ov4 bundles with the manifests and registry rows of the ED1-4 and Figure 1 promotions. Record: `docs/behavior_output_producer_reruns/fixed_objects_20261026_protection_reconciliation.csv` and `.json`. Stage 14's 374 files have their own hash record (`stage14_20261026.csv`). Closing check `vpo_t1_20261026_2158_3d2116e` against the 21:56 snapshot, after the records were committed: PASS (4,397 checks, 131 frozen pins); the next round's reference. Follow-up: the final verification found four stale provenance fields in the Figure 1 / ED4 contract; after the fix (8ac51fd) Figure 1 and ED4 were re-rendered (SVGs byte-identical) and the generation registry row updated (85a3b95). End check `vpo_t1_20261026_2218_551523e` against the 21:58 run: 12 content checks PASS; baseline_diff 1 path, that registry row (`fixed_objects_20261026b_protection_reconciliation.csv` and `.json`). Closing check `vpo_t1_20261026_2218_2bd10f5` against it: PASS (4,443 checks, 131 frozen pins); the next round's reference.

ED4 rework round (2026-10-29: post hoc run 29e `v1.0_b7e1de8`, `fsb_v9_20261029_abb28c6`, Exp9_manuscript import and the Figure 1 / ED4 promotion 7b54120): end check `vpo_t1_20261029_1948_441a880` against `vpo_t1_20261026_2218_2bd10f5`. All 12 content checks PASS (724 registered-run files, 388 canonical-bundle and 460 manuscript-import rows). frozen_pins reported 135 pins against the expected 131: the four inputs pinned only by the 29e pin list (expectation now 135). baseline_diff 104 paths: 87 of this round (the 29e run and its read-only registry copy, the fsb_v9 bundle with its gate log and registry row, its Exp9_manuscript import, the s30 candidate receipt and the two publication registries) and 17 changed by other sessions since the 2026-10-26 check (Exp9_manuscript cd55992 and 8f2276e, and an uncommitted WGCNA candidate). Record: `ed4_prediction_ladder_20261029_protection_reconciliation.csv` and `.json`. Closing check `vpo_t1_20261029_1951_42468df` against it: PASS (4,559 checks, 135 frozen pins); the next round's reference.

Figure round (2026-10-30: post hoc run 29f `v1.0_ff01791`, `fsb_v10_20261030_b74873b`, its Exp9_manuscript import and the joint promotion of Figures 1-3 and Extended Data 1-10, 1c45243): end check `vpo_t1_20261030_1029_984b0ec` against `vpo_t1_20261029_1951_42468df`. All 11 content checks PASS (724 registered-run files, 430 canonical-bundle and 502 manuscript-import rows). frozen_pins reported 142 pins against the expected 135: the seven inputs pinned only by the 29f pin list (expectation now 142). baseline_diff 109 paths, all of this round (the 29f run and its read-only registry copy, the fsb_v10 bundle with its gate log and registry row, its Exp9_manuscript import, and this round's Exp9_manuscript records and promotion); none from other sessions. Record: `figure_round_20261030_protection_reconciliation.csv` and `.json`. Closing check `vpo_t1_20261030_1031_1862a36` against it: PASS (4,696 checks, 142 frozen pins); the next round's reference.

B1 corticosterone round, outcome version ov5 (2026-11-02: the batch 1 corticosterone values of OQ754 and OQ764 paired as recorded, OQ764 SUS -> RES; config v1.0.5): end check `vpo_t1_20261102_2117_a1d32eb` against `vpo_t1_20261102_1832_a62d1d1` (the round's first run, taken before the CombZ producer ran live). All 12 content checks PASS (947 registered-run files, 516 canonical-bundle and 588 manuscript-import rows; 144 frozen pins, the expectation set in a1d32eb). baseline_diff reports 705 paths, all of this round (`docs/BEHAVIOR_OUTPUT_ACTIVATION_RECORD.md`, 2026-11-02): the CombZ tables, config v1.0.5 and its frozen copy, the Stage 01 metrics (only the Group of OQ764 changes), the Stage 08 HMM states with their pin list, the Stage 09 outputs, the new runs (Stage 29 v105, 29b / 29c v1.4, 29d v1.2, 29e v1.1, 29f v1.1, Stage 30 v1.4, Stage 32 v1.5, Stage 33 v1.0_ABCDE_41165a0) and bundles (ebb_v105, s30b_v14, fsb_v11) with their registry copies, and in Exp9_manuscript the imports of `ctp_v15_20261102_6d5ec18` and of the three ov5 bundles with the manifests and registry rows of the Figure 1, ED1-4 and ED10 promotion; none from other sessions. Record: `docs/behavior_output_producer_reruns/b1_cort_pairing_20261102_protection_reconciliation.csv` and `.json`. Stage 14 has its own hash record (`stage14_20261102.csv`). Closing check `vpo_t1_20261102_2121_3147f34` against it: PASS (5,162 checks, 144 frozen pins); the next round's reference.

ISS input audit round, outcome version ov6 (2026-11-03: batch 3 baseline corticosterone recalculated with its own plate's standard curve, missing weighings added with the weight-gain window kept, OQ751's novel object rescored with its own geometry; no label changes; config v1.0.6): end check `vpo_t1_20261103_1917_66bf8b2` against `vpo_t1_20261103_1648_87eb6c0` (the round's first run, taken before the CombZ producer ran live). All 12 content checks PASS (1,145 registered-run files, 602 canonical-bundle and 674 manuscript-import rows; 146 frozen pins, the expectation set in 66bf8b2). baseline_diff reports 611 paths, all of this round (`docs/BEHAVIOR_OUTPUT_ACTIVATION_RECORD.md`, 2026-11-03): the CombZ tables, config v1.0.6 and its frozen copy, the Stage 09 outputs, the new runs (Stage 29 v106, 29b / 29c v1.5, 29d v1.3, 29e v1.2, 29f v1.2, Stage 30 v1.5, Stage 32 v1.6, Stage 33 v1.0_ABCDE_7d2741a) and bundles (ebb_v106, s30b_v15, fsb_v12) with their registry copies, and in Exp9_manuscript the imports of `ctp_v16_20261103_5e764d6` and of the three ov6 bundles with the manifests and registry rows of the Figure 1, ED1-4 and ED10 promotion; none from other sessions. Stages 01, 08 and 14 were not rerun (no label changes). Record: `docs/behavior_output_producer_reruns/iss_audit_20261103_protection_reconciliation.csv` and `.json`. Closing check `vpo_t1_20261103_1920_bef81ed` against it: PASS (5,626 checks, 146 frozen pins); the next round's reference.

Statistics-completion round (2026-11-04: post hoc 29d registry v1.4 and run `v1.4_ae47cec`, `fsb_v13_20261104_cac8b03`, and the Exp9_manuscript imports of ctp_v17 and fsb_v13, the proteomic import of pRoteomics 1ebc175, the promotions d820339 and e91efb6 and the s30 receipt; no registered result changed): end check `vpo_t1_20261104_2238_338ee31` against `vpo_t1_20261103_1920_bef81ed`. All 12 content checks PASS (154 frozen pins, the new expectation with the 29d v1.4 list). baseline_diff reports 126 paths, all of this round (`docs/behavior_output_producer_reruns/stats_completion_20261104_protection_reconciliation.csv` and `.json`; 0 out of scope). The raw audit stays FAIL. Closing check `vpo_t1_20261104_2240_557f833` PASS (5,799 checks, 154 frozen pins); the next round's reference.
