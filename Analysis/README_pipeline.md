# MMMSociability Analysis Pipeline

This folder is organized as a staged, reviewer-safe pipeline. The scripts remain modular; no scientific models were merged. The staged order below is the intended run order for manuscript-facing analyses.

## Layers

[`STAGE_INVENTORY.csv`](STAGE_INVENTORY.csv) lists every script once with its layer, status, runner profile, output root and write policy; `Testing/tests/test_stage_inventory.R` keeps it complete and consistent with the runner. In short:

| Layer | Scripts | How they run |
|---|---|---|
| Frozen lineage | 29 (release v106_dv2_8a776b9), 29b, 29c, 30, 32, the bundle writers 16b, 16c and 30b, the CombZ producer, the configuration freezer | once each, into new run or bundle folders, behind identity gates; their code sets are checked by `Testing/tests/test_frozen_code_identity.R` |
| Inputs the frozen runs pinned | 01, 09, 28 | they rewrite pinned files in place, so the frozen-input guard refuses them on the live root |
| Systems dashboard and heatmaps | 14, with inputs 04-09, 11-13 and supporting 13/14 | guarded sandbox, then promotion with a producer-rerun record |
| CC4 candidates | 31, 31b, 31c, 31d | manually, into new run-id folders |
| Post hoc cohort follow-ups | 33 (modules A-E) | manually, into new run-id folders under `analysis_ready/analyses/posthoc_cohort_followups/`, after the frozen plan |
| Legacy systems analyses | 02-07, 10, 11, 13, 15, supporting 13/14 | runner profile `legacy_systems` or individually |
| Within-night GAMM profiles | 20, 22 | individually; descriptive Extended Data candidates with no group inference |

Retired on 2026-10-05: Stage 16 (its index and README writer now lives in `Functions/behavior_output_index.R`), the GAMM Stages 21 and 23-26, the Stage 27 main-figure assemblers, the Figure 1 bridge builders and their audit, the release builder and verifier, and `manuscript/Fig1_behavior_candidates/`. Their code is in git history, their outputs are under `analysis_ready/history/retired/` with receipts, and [`docs/LEGACY_AND_GAMM_RETIREMENT_2026-10-05.md`](../docs/LEGACY_AND_GAMM_RETIREMENT_2026-10-05.md) gives the reasons and the last commit of each file.

**Post hoc cohort follow-ups (Stage 33).** `33_posthoc_cohort_followups.R` implements the plan
[`docs/STAGE33_POSTHOC_COHORT_FOLLOWUPS_PLAN_v1.0.md`](../docs/STAGE33_POSTHOC_COHORT_FOLLOWUPS_PLAN_v1.0.md),
frozen at commit d914f10 before any Stage 33 code existed. Its five modules are descriptive estimation only:
- A: CombZ components by cohort;
- B: pre-SIS covariates and the B2/B6 arena ranks;
- C: the parts of the Stage 29 within-cohort slope;
- D: the hourly separation of cohort means in the first active phase after CC1;
- E: classes of cohort-mates.

The stage reports no test or p-value and re-tests no registered Stage 29/29b/30/32 hypothesis. The run is staged
locally and copied to a new run-id folder only after every gate has passed.

```bash
MMM_S33_REAL_RUN=<HEAD commit7> MMM_S33_A4_DIR=<batch decomposition folder> \
  Rscript Analysis/33_posthoc_cohort_followups.R --real --modules=ABCDE
```

## Run Order

**CC4 grid-associated period:** the manually invoked
`31_cc4_grid_exposure.R` retains the full CC4 recording, audits phase/animal
coverage, and compares complete I2-I5 inactive phases with I2 as reference,
using fixed complete cage rosters and sex-specific, equally weighted batch/cage
summaries with paired cage-bootstrap intervals. It also produces clock profiles
and unverified two-hour activity-window candidates. Actual grid times were not
recorded; it does not fit exposure effects or use candidate windows for inference.
It is outside the default runner and writes new runs to
`analysis_ready/analyses/cc4_grid_exposure/<run-id>/`.
See [`docs/CC4_GRID_EXPOSURE.md`](../docs/CC4_GRID_EXPOSURE.md) for the retention,
timing, identity, circularity and execution contracts.

`31b_cc4_phase_groups.R` extends a verified Stage 31 run with canonical
CON/RES/SUS labels, complete A1-A5 active phases and within-batch group contrasts.
It uses a common nine-phase cage roster, I2/A2 references and descriptive
intervals across three batches per sex. It exports a frozen table bundle for
candidate rendering in Exp9_manuscript; no publication figures are rendered here.

`31c_cc4_phase_statistics.R` adds the explicitly invoked whole-phase count-model
analysis of a verified Stage31b bundle. It uses cage-level CON/SIS comparisons,
parametric bootstrap uncertainty and strict diagnostic gates; secondary
CON/RES/SUS inference is withheld when the covariance structure is unsupported.
See [`docs/CC4_PHASE_STATISTICS.md`](../docs/CC4_PHASE_STATISTICS.md).

`31d_cc4_phenotype_statistics.R` implements the revised CON/RES/SUS module:
four group-by-period bootstrap tests, twelve planned pairwise change contrasts,
and explicit numerical assessment of boundary variance estimates. It preserves
the complete animal/cage structure and prior Stage31c condition outputs.
See [`docs/CC4_PHENOTYPE_STATISTICS.md`](../docs/CC4_PHENOTYPE_STATISTICS.md).

| Stage | Script | Role | Inputs | Main outputs |
|---:|---|---|---|---|
| 00 (manual diagnostic) | `00_qc_tracking_integrity.R` | Provisional RFID/tracking integrity QC; requires an explicit single resolution and new run ID | Stage 01 10-second metrics | QC tables, Excel report, QC figures; no exclusion decision |
| 00b (manual diagnostic) | `00b_qc_raw_acquisition.R` | Raw-log acquisition QC: integrity, reader health by co-read expectation, detection support, reconstruction sensitivity; group-blind; provisional rules `aqc_rules_v0.2` (`docs/RFID_ACQUISITION_QC.md`) | raw MultiMouseMonitor logs, v2 roster and calendar, placement scans | QC manifest (hard failures, warnings, diagnostics), flags, proposed exclusions (never applied), tables, figures |
| 01 | `01_build_multiscale_behavior_metrics.R` | Canonical multiscale behavior metrics | Preprocessed RFID position data | `all_behavior_metrics.csv` at multiple bin levels |
| 02 | `02_build_dyadic_rfid_contacts.R` | Dyadic RFID contact table | Preprocessed position data | Dyadic contact tables and network-ready edge table |
| 03 | `03_primary_raw_movement_phase_stats.R` | Secondary phenotype/group characterization using broad raw movement | Stage 01 metrics | Raw movement endpoints, planned pairwise statistics, publication panels |
| 04 | `04_temporal_instability.R` | Temporal instability and burstiness features | Stage 01 metrics | Per-animal instability tables and figures |
| 05 | `05_behavioral_state_space.R` | Behavioral state-space features | Stage 01 metrics | State diversity and switching tables |
| 06 | `06_dynamic_social_networks.R` | Dynamic social network features | Stage 02 dyadic contacts, with metric fallback | Animal-level social dynamics and network summaries |
| 07 | `07_gamm_trajectory_features.R` | GAMM trajectory-derived features | Stage 01 metrics | Trajectory feature tables |
| 08 | `08_hmm_behavioral_states_optional.R` | HMM state model (required by Stage 14; the file name is historical) with canonical identity and explicit 10-min primary / 5-min sensitivity | Stage 01 metrics plus the current canonical Stage 01 roster | HMM state assignments, transitions, occupancy, identity/sequence-quality/model-fit provenance |
| 09 | `09_early_prediction_model_ladder.R` | Primary early prediction model ladder: first active 12 h after the first cage change, using 10-min bins | Stage 01 metrics plus endpoint table | Fixed a priori early behavior prediction tables, permutation tests, and figures |
| 10 | `10_systems_feature_prediction_ladder.R` | Secondary systems-extension prediction ladder | Stage 09 plus optional downstream features | Domain-wise systems prediction comparison |
| 11 | `11_behavioral_adaptation_kinetics.R` | Adaptation/recovery kinetics | Stage 01 metrics | Recovery and stabilization feature tables |
| 12 | `12_sleep_like_quiescence_metrics.R` | Sleep-like quiescence metrics | Stage 01 metrics | Inactivity bout and quiescence summaries |
| 13 | `13_ethological_phase_organization.R` | Ethological phase organization | Stage 01 metrics | Phase contrast, timing, fragmentation, and recovery features |
| 14 | `14_systems_neuroscience_summary_dashboard.R` | Integrated systems neuroscience dashboard; HMM-domain heatmap uses animal-level g and repeated-measures contrasts | Stages 01, 04-13, optional proteomics | Feature matrix, audits, scorecards, dashboard panels, HMM-resolution sensitivity |
| 15 | `15_behavior_proteomics_integration.R` | Optional behavior-proteomics integration | Behavioral feature tables plus proteomics module data | Behavior-proteomics bridge tables and figures |

## Primary vs Secondary

`09_early_prediction_model_ladder.R` is the primary early prediction analysis. It asks whether behavior during the first active 12 h after the first cage change predicts later CombZ. The canonical prediction resolution is 10-min bins; 5-min binning is a predefined resolution sensitivity. Stage 14 may retain its own 5-min integration backbone.

The fixed a priori behavior-only models are the mean-only intercept baseline, `Movement_mean`, and `Movement_mean + Movement_rmssd + Entropy_acf1`. Corresponding Sex-adjusted models are sensitivity analyses. RES/SUS `Group` is endpoint-derived and is excluded from all canonical primary models; larger Group-adjusted ladders remain supplementary/contextual compatibility outputs.

`10_systems_feature_prediction_ladder.R` is secondary. It extends the primary model ladder with broader systems-level feature domains and should be framed as an extension/sensitivity analysis rather than a replacement.

`03_primary_raw_movement_phase_stats.R` is the active secondary phenotype/group-characterization script for broad raw movement. Its displayed CON/RES/SUS pairwise comparisons are Holm-adjusted within each prespecified three-contrast panel. With `export_global_family_corrections = FALSE`, no wider global family-wise correction is exported or claimed. The wider Stage 03 scan is secondary/descriptive and does not replace the Stage 09 prospective analysis. The older `18_raw_movement_publication_trajectory.R` and `18b_raw_movement_broad_phase_stats.R` are archived.

The manuscript renders from the frozen Stage 29 bundle of outcome version ov4 (`canonical/behavior_bundle/ebb_v104_20261026_4b651ac/`; `docs/STAGE29_RELEASE_v1.0.4_ov4.md`) and the other imported bundles, written once by 16b, 16c and 30b. The former Stage 16 assembly layer and its 2026-09-22 package (`Behavioral_Source_Data.xlsx` and CSV companions) were retired on 2026-10-05. Stage 10/14 predictive claims, HMM/state, manifold, nonlinear, systems-composite, and behavior-proteomics outputs remain exploratory and are not promoted to the primary registry.

## Stage 08 HMM and Stage 14 state-architecture contract

Stage 08 reads the current Stage 01 `all_behavior_metrics.csv`, canonicalizes
`AnimalNum` with the shared `canonical_animal_id()` helper before sequence
construction, and inherits Group/Sex only from the current canonical Stage 01
roster. Alias phenotype conflicts, roster mismatches, and unknown animals fail
closed. The configured primary HMM is `10min_based`; `5min_based` is always run
as the required sensitivity. Exact inputs, code hashes, fit starts, identity
aliases/conflicts, sequence-quality exclusions, and resolution roles are
written beside each HMM output.

Stage 14 imports only those exact configured artifacts. Its ordered semantic
mapping is audited and remains operational rather than ethologically validated.
The historical state-architecture composite is computed after z-scaling within
`Sex x PhaseClass x CageChangeIndex`. If no social state is identified, the
social fraction is reported as zero and the composite reduction is stated
explicitly; no social state is forced.

For `Fig_sis_active_inactive_domain_heatmap`, heatmap color is animal-level
Hedges g after averaging each animal across included cage changes. Significance
comes from `DomainScore ~ Group * Sex + factor(CageChangeIndex) + (1 | AnimalNum)`
and `emmeans` contrasts within Sex. BH families comprise all estimable displayed
Domain x three Group contrasts within Sex x Phase x resolution. The sensitivity
table/figure compares 5- and 10-min model estimates, uncertainty, animal-level
effect sizes, and FDR results.

## Output Layout

The bounded Stage 03/09/10 migration uses:

- `tables/`
- `figures/`
- `audit/`

Canonical migrated roots are `analysis_ready/pipeline/03_movement_phase_stats/10min/`, `analysis_ready/pipeline/09_early_prediction/10min/`, and `analysis_ready/pipeline/10_systems_prediction/10min/`. Resolution tokens use `10min`, not `10min_based`. Future writes go only to the canonical location. Stage 03's historical counterparts differ from the current files, and Stage 09's former fallback folder is absent. Historical legacy directories remain available to explicit comparison audits and are never rewritten.

`analysis_ready/README.md` and `analysis_ready/output_index.csv` are the human and machine-readable navigation entry points. `Maintenance/Refresh-BehaviorOutputIndex.R` writes both, from `Functions/behavior_output_index.R` and `docs/BEHAVIOR_ANALYSIS_READY_DIRECTORY_README.md`, after backing up the current files. Stages not listed above retain their current layout until a later migration.

Stage 09 and Stage 10 canonical writers flatten old category subfolders and suppress repeated writes of the same object to the same canonical filename. A conflicting attempt to write different objects to one canonical filename fails clearly.

## Running Everything

Use `run_all_analysis.R` from the repo root or the `Analysis/` folder. It runs nothing by default: choose a named profile or list the stages.

```r
options(
  mmm.pipeline_profile = "legacy_systems",   # 02-07, 10, 11, 13, 15
  # mmm.pipeline_profile = "heatmap_inputs", # 01, 08, 12, 14: the inputs of the Stage 14 heatmaps, then Stage 14
  # mmm.pipeline_profile = "early_prediction", # 09
  # mmm.pipeline_stages = c("04", "05"),     # explicit stages instead of a profile
  mmm.run_systems_extension = TRUE,
  mmm.run_behavior_proteomics = FALSE,
  mmm.continue_on_error = FALSE
)
source("Analysis/run_all_analysis.R")
```

Stages 01, 08, 09 and 28 rewrite files that are pinned by sha256: the frozen runs' inputs (the lists in `MMM_FROZEN_PIN_LISTS`: the current Stage 29 release `audit/run_inputs.csv`, the 29b, 29c, 29d, 30 and Stage 32 `audit/input_hashes.csv`) and, since 2026-10-13, all 72 live Stage 08 HMM outputs (`docs/frozen_output_pins/stage08_hmm_states_20261022.csv`, a pin list kept in the repository). `Functions/frozen_input_guard.R` refuses to start them on the live project root. Allow one stage only after deciding to replace its pinned bytes, preferably by its id: `options(mmm.allow_pinned_overwrite = "01")` or `c("01", "08")` (environment variable `MMM_ALLOW_PINNED_OVERWRITE=01,08`). `TRUE` (or `MMM_ALLOW_PINNED_OVERWRITE=1`) opens every pinned writer of the run, e.g. Stage 08 as well as Stage 01 in the `heatmap_inputs` profile. The guard then backs the stage's pinned files up to `analysis_ready/_migration_control/pinned_inputs_before_stage<id>_<time>/` first (it refuses if a backup path would exceed the Windows path limit, as under the UNC name of the root). After every stage it re-hashes each pinned file whose size or time stamp changed and stops if the bytes differ (a byte-identical rewrite passes), so another stage changing a pinned file is caught too. `Testing/audits/verify_frozen_output_pins.R` re-hashes the live files of the repository pin lists (read-only). A sandbox root (`MMM_BEHAVIOR_PROJECT_ROOT`) and the raw-antenna roots RANT/RANU/RANV/RANA are not guarded. Stages 01, 08 and 28 call the guard themselves, so a direct `Rscript` run is guarded too; Stage 09 is guarded by the runner only, because it is treated as registered and stays unedited. Two further direct entry points are not guarded (reported in `docs/SPATIAL_MEASUREMENT_SPECIFICATION_v1.5.md` section 6, not yet hardened): Stage 19 run directly uses only the output-layout and archive routing guards and writes to fixed live and publication paths; and `run_cc4_grid_exposure(..., censor_manifest = ...)` called as a function does not itself require an isolated root (the command-line block of Stage 31 does). Stage 14 is rebuilt in a guarded sandbox and promoted, not run on the live root.

Stage 08 is required by Stage 14. Its file name still says "optional" for historical reasons; the option `mmm.run_optional_hmm` no longer exists.

## Old-to-New Filename Map

| Old filename | New filename / location |
|---|---|
| `00_tracking_qc_rfid_loss.R` | `00_qc_tracking_integrity.R` |
| `03_build_multiscale_behavior_metrics.R` | `01_build_multiscale_behavior_metrics.R` |
| `05_build_dyadic_rfid_contacts.R` | `02_build_dyadic_rfid_contacts.R` |
| `18c_raw_movement_broad_phase_stats_corrected.R` | `03_primary_raw_movement_phase_stats.R` |
| `06_burstiness_temporal_instability.R` | `04_temporal_instability.R` |
| `07_behavioral_state_space.R` | `05_behavioral_state_space.R` |
| `09_dynamic_social_networks.R` | `06_dynamic_social_networks.R` |
| `11_gamm_trajectory_features.R` | `07_gamm_trajectory_features.R` |
| `10_hmm_behavioral_states.R` | `08_hmm_behavioral_states_optional.R` |
| `08b_early_prediction_model_ladder.R` | `09_early_prediction_model_ladder.R` |
| `08c_systems_feature_prediction_ladder.R` | `10_systems_feature_prediction_ladder.R` |
| `15_behavioral_adaptation_kinetics.R` | `11_behavioral_adaptation_kinetics.R` |
| `16_sleep_like_inactivity_metrics.R` | `12_sleep_like_quiescence_metrics.R` |
| `17_ethological_phase_organization.R` | `13_ethological_phase_organization.R` |
| `12_systems_neuroscience_summary.R` | `14_systems_neuroscience_summary_dashboard.R` |
| `12_behavior_proteomics_integration.R` | `15_behavior_proteomics_integration.R` |
| `04_gamm_movement_proximity_phase_and_early_window.R` | `_archive/04_gamm_movement_proximity_phase_and_early_window.R` |
| `08_early_prediction_models.R` | `_archive/08_early_prediction_models.R` |
| `13_nonlinear_systems_dynamics.R` | `_supporting/13_nonlinear_systems_dynamics.R` |
| `14_nextgen_behavioral_phenotyping.R` | `_supporting/14_nextgen_behavioral_phenotyping.R` |
| `18_raw_movement_publication_trajectory.R` | `_archive/18_raw_movement_publication_trajectory.R` |
| `18b_raw_movement_broad_phase_stats.R` | `_archive/18b_raw_movement_broad_phase_stats.R` |

---

# Stages 19-28, the endpoint producer, and what the runner does not cover

The Run Order table above stops at Stage 15. The frozen Stages 29-32 and the
CC4 Stages 31-31d are described in the Layers table and the Run Order notes;
this section covers the rest.

## Producers outside the runner

**Scientific producers** fit models. The only assemblers left are the frozen
bundle writers 16b, 16c and 30b, which copy already-validated outputs into new
bundle folders and fit nothing.

| Stage | Script | Layer | Role |
|---:|---|---|---|
| — | `build_later_outcome_combz.R` | canonical endpoint | CombZ and the CON/RES/SUS assignment. Hard-stops unless it reproduces the upstream workbook exactly. |
| 19 | `19_spatial_occupancy_maps.R` | producer | Live Stage 19: 4 x 2 cage-use maps from the raw antenna logs (event-start basis; AnimalPos reconstruction kept as a comparison). The revised four-column candidate `s19c_v0.2_defd263` is separate, unregistered and inactive (`docs/STAGE19_CANDIDATE.md`). Descriptive effect sizes; exploratory per-sex log-ratio mixed models with a cage random effect, Kenward-Roger df and BH-adjusted p. |
| 20 | `20_first_night_gamm.R` | descriptive producer | Within-night 10-min profile of the first active phase after CC1, by sex and group. Display trajectories only: the group contrasts are null and carry no cage term (CON is 3 intact cages per sex). |
| 22 | `22_repeated_cagechange_acute_gamm.R` | descriptive producer | Where in the night the CC1-to-CC4 change happens (mostly in the first hour after 18:30). Display only: the CC4−CC1 p-values ignore cohort variation and CON shares the change, so it is not adaptation (Stage 32 registry section 9). |

The GAMM claim ids `CLAIM_GAMM_01`-`_06` were retired with Stage 26; no stage
owns them.

## Stage 28 — four core raw-RFID behavioural domains

`28_rfid_behavioral_domains.R` is a **secondary, descriptive** characterisation
and is run deliberately and individually, like 19, 20 and 22. It is additive: it
neither modifies nor re-runs Stage 01 or Stage 09, and it does not touch the
legacy five-domain first-night producer
(`Functions/first_night_domain_driver.R`), whose artifacts remain the
conservative flat-family sensitivity.

It produces two analyses over four CORE domains — spatial entropy dynamics,
social-spatial organization, cross-channel behavioral volatility, and movement
output:

1. **First night (CC1)** — `lmer(~ Group + Batch + (1|CageEpochID))` within Sex,
   with legacy-LM, batch-LM and CR2 cluster-robust variants reported alongside.
   Multiplicity is hierarchical: BH over exactly four domain omnibus Group tests
   per Sex, then Holm over three pairwise contrasts inside a *supported* domain.
2. **Longitudinal (CC1-CC4)** — equivalent acute 12 h windows after each cage
   change, scored with scaling parameters **fixed** from the CC1 within-Sex
   distribution. The primary adaptation test is the joint `Group x CageChange`
   interaction.

The window rule has exactly one implementation in the repository:
`Functions/rfid_acute_window_helpers.R` calls
`mmm_select_first_night_window()` once per cage change rather than
reimplementing it, so the Stage 09 parity gate still applies unchanged.

Supporting audits: `Testing/audits/audit_rfid_domain_construct_blind.R`
(phenotype-blind construct audit, run before any group inference is
interpreted), `audit_rfid_legacy_vs_new_domains.R`, and
`audit_rfid_leading_bin_seed_sensitivity.R`. Contract:
`Testing/tests/test_rfid_domain_contract.R`. See
`docs/RFID_FOUR_DOMAIN_RECONCILIATION.md`.

## The runner covers stages 01-15 only

`run_all_analysis.R` registers stages 01-15 and runs only the profile or stages it is given. Stage 00 is an unvalidated
manual diagnostic; its row-count thresholds are not chip-loss or exclusion
criteria. It now requires a single resolution and a fresh run ID, for example:

```powershell
Rscript Analysis/00_qc_tracking_integrity.R --input-scale=10sec_based --run-id=review_YYYYMMDD
```

Stage 00b, the raw-log acquisition QC, is a manual diagnostic as well. Into the project root it needs committed code and
a fresh run ID; test runs and subsets go to an isolated `--output-root`. Runs are append-only: an ID is used once
(`runs_ledger.csv`), and a run is published only if its inputs, the Stage 00, 08 and 19 outputs, the Stage 29 releases,
earlier QC runs and the registered exclusion definitions are unchanged and the frozen-input guard passes
(`Functions/qc_run_protection.R`; `docs/RFID_ACQUISITION_QC.md`):

```powershell
Rscript Analysis/00b_qc_raw_acquisition.R --run-id=raqc_YYYYMMDD
Rscript Analysis/00b_qc_raw_acquisition.R --run-id=dev01 --output-root=<absolute folder> --recordings=B2_CC4
```

Stages 19, 20, 22 and 28 and the endpoint producer are run **deliberately and individually**; the frozen Stages 29-32 ran once each behind identity gates.

This is a declaration, not a backlog. `Testing/tests/test_stage_inventory.R`
checks that the runner's profiles name exactly the stages the inventory gives a
profile. A frozen writer or the endpoint producer must not be swept into a bulk
re-run of the scientific pipeline, because re-running it is a publication act,
not an analysis act.

`analysis_ready/output_index.csv` — written by
`Maintenance/Refresh-BehaviorOutputIndex.R` from `Functions/behavior_output_index.R`
— is the machine-readable version of this table, including a
`runner_registration` column. Prefer it over this README when the two disagree.

## Logical stage number ≠ output directory number

Several scripts were renumbered without moving their output directory, so the
number in the path is a historical accident. **The directory number does not
identify the stage.**

| Script | Writes into |
|---|---|
| `00_qc_tracking_integrity.R` | `analysis_ready/quality_control/tracking_integrity/runs/<new_run_id>/` for provisional single-resolution diagnostics; the May 2026 snapshot is read as an optional historical source from `history/tracking_integrity/10sec/` |
| `00b_qc_raw_acquisition.R` | `analysis_ready/quality_control/raw_acquisition/runs/<new_run_id>/`, or `<--output-root>/runs/<new_run_id>/` for isolated runs; built in `.tmp_<run_id>/`, published only after the protection check, one line appended to `runs_ledger.csv` |
| `01_build_multiscale_behavior_metrics.R` | `analysis_ready/foundations/behavior_metrics/` (numbered originals retained) |
| `02_build_dyadic_rfid_contacts.R` | `analysis_ready/analyses/dyadic_contacts/` (historical source retained) |
| `06_dynamic_social_networks.R` | `analysis_ready/analyses/dynamic_social_networks/5min/` (older-resolution copies under `history/social_networks/`; numbered originals retained) |
| `07_gamm_trajectory_features.R` | `analysis_ready/analyses/gamm_trajectory_features/10min/` (historical 30-minute input retained) |
| `05_behavioral_state_space.R` | `analysis_ready/analyses/behavioral_state_space/5min/` (older resolutions retained) |
| `08_hmm_behavioral_states_optional.R` | `analysis_ready/analyses/hmm_states/{10min,5min}/` (originals retained for historical audits) |
| `04_temporal_instability.R` | `analysis_ready/analyses/temporal_instability/10sec/` (older resolutions retained) |
| `15_behavior_proteomics_integration.R` | `analysis_ready/analyses/behavior_proteomics/proteomics_mnn_{primary,sensitivity}/` (old map and outputs retained) |
| `10_systems_feature_prediction_ladder.R` | `analysis_ready/pipeline/10_systems_prediction/<resolution>/`; feature discovery reads receipt-selected groups, with numbered originals retained for provenance |
| `11_behavioral_adaptation_kinetics.R` | `analysis_ready/analyses/adaptation_kinetics/10min/` (older five-minute tree retained) |
| `12_sleep_like_quiescence_metrics.R` | `analysis_ready/analyses/sleep_like_inactivity/10min/` (older five-minute tree retained) |
| `13_ethological_phase_organization.R` | `analysis_ready/analyses/phase_organization/10min/` (older five-minute tree retained) |
| `14_systems_neuroscience_summary_dashboard.R` | `analysis_ready/analyses/systems_dashboard/5min/` (numbered dashboard and separate audit originals retained) |
| `_supporting/13_nonlinear_systems_dynamics.R` | `analysis_ready/analyses/nonlinear_dynamics/5min/` (numbered original under `history/original_layout/`) |
| `_supporting/14_nextgen_behavioral_phenotyping.R` | `analysis_ready/analyses/systems_phenotyping/5min/` (numbered original under `history/original_layout/`) |
| `Testing/audits/audit_inactive_phase_qc_redesign.R` | `analysis_ready/analyses/inactive_phase_qc_audit/` (manual QC proposal; numbered original retained) |

Stages 03, 09, 20, 22, 28, 29, 29b, 30 and 32 write under `analysis_ready/pipeline/<stage>_<name>/`;
the outputs of the retired Stages 21 and 23-27 are under `analysis_ready/history/retired/`.
The remaining numbered output roots need separate dependency review; see
`docs/BEHAVIOR_OUTPUT_MIGRATION.md`.

## Resolutions are declared, not discovered

Stages 11, 12 and 13 declare `10min_based` and write nothing else. Older
`5min_based` trees for them still exist on disk but **no current producer can
regenerate them**, and they predate the 2026-09-03 exact-phase-classifier fix
(commit `12f3e76`), so they contain Inactive epochs mislabelled Active.

Stage 14 previously preferred some of those trees because it selected inputs by
first-path-that-exists. It now prefers each producer's declared resolution and
hard-stops on a pre-fix phase-dependent input.
`Testing/tests/test_stage14_input_resolution_contract.R` locks both halves.

**Never point a stage at a different resolution to make a run succeed.** Re-run
the owning producer at its declared resolution instead.

## Supporting and archived

`_supporting/` holds `13_nonlinear_systems_dynamics.R` and
`14_nextgen_behavioral_phenotyping.R`. Their filename numbers correspond to no
current logical stage. They are exploratory and unregistered in the runner.
Their active five-minute outputs are under `analysis_ready/analyses/` with
semantic names; their numbered originals are retained for provenance under
`history/original_layout/`.

`_archive/` holds superseded producers, including the `18*` movement lineage
that `03_primary_raw_movement_phase_stats.R` replaced. Their output trees are
retained under `analysis_ready/history/original_layout/` and read by nothing.
