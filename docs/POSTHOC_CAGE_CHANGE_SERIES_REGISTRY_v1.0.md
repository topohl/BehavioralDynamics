# Post hoc registry v1.0: early movement after each cage change, and the home-cage series, on outcome version ov4

**Status.** FROZEN 2026-10-30T00:15:38+0100, before any computation on project data: committed alone in MMMSociability, hashed, and copied read-only to S: at
analysis_ready/canonical/posthoc_cage_change_series_registry/v1.0/. The runner refuses to compute unless the frozen sha256 matches.

**Why.** User request of 2026-10-30, after the figure review of 2026-10-29 (`Paper/E9SIS/notes/figure_review_2026-10-29.md`, proposals A and D).
- Item A: does the association between first-night movement and the later outcome hold after every cage change, or only after the first?
  Is it seen in control animals as well (stress specificity), and how stable is an animal's movement rank across cage changes?
- Item B: the data of a home-cage Extended Data page.
  - Movement after each cage change, by group and sex.
  - The registered trajectory tests, quoted verbatim.
  - A group actogram over the four cage-change epochs.
  - One cage per sex minute by minute.
  - The cohort table.

Tiers:
- A is POST HOC descriptive with intervals: no claim rests on a P value from it.
- B is POST HOC descriptive display.

**Disclosure (not blind).** On 2026-10-29 an UNREGISTERED look computed, from the Stage 29 bundle table `B1_animal_longitudinal.csv` (bin-free crossing_rate, first active phase after each cage change):
- Spearman rho with CombZ per cage change for all animals: -0.46, -0.19, -0.28, -0.28.
- For SIS animals: -0.49, -0.15, -0.25, -0.27.
- For CON animals: -0.29, -0.33, -0.52, -0.35.
- Rank correlations of crossing_rate between cage changes: SIS 0.53 / 0.57 / 0.66 for adjacent pairs, 0.32 for CC1-CC4; CON 0.57 / 0.74 / 0.85, 0.34.

This registry was written after those numbers were seen. It fixes the measure, the intervals and the contrasts so that the reported values are not chosen among variants.

## 1. Data (read only, every file hash-pinned by the runner)

- **Stage 29 bundle `ebb_v104_20261026_4b651ac`** (config v1.0.4, outcome version `ov4_fixed_objects`; manifest 9fe3c1a6...):
  - `A4_combz_animals.csv`: 117 animals with AnimalNum, Sex, Batch, Group, CombZ and rfid_tracked.
  - `A2_prediction_animals.csv`: Stage 09's Movement_mean of the 111 tracked animals; it is the reproduction gate of section 4.
  - `B1_animal_longitudinal.csv`: per animal and cage change the cage episode and the bin-free crossing_rate; it is the cross-check of section 4.
  - `P_primary_results.csv`, `C3_joint_tests.csv` and `E0_family_registry.csv`: the registered Stage 29 tests, quoted only.
- **Stage 01, 10-minute bins** (`foundations/behavior_metrics/10min_based/all_behavior_metrics.csv`, sha256 pinned).
  - One row per animal and 10-minute bin of each cage-change epoch, with CageChange, System, Phase, TimeIndex (0 = 18:30 of the change day), Movement (position changes in the bin) and observation_seconds.
  - CC1-CC3 epochs have bins 0-503 (84 h); CC4 has bins 0-215 (36 h, to the end of the active phase after the change).
- **Stage 01, 1-minute bins** (`foundations/behavior_metrics/1min_based/all_behavior_metrics.csv`, sha256 pinned): the same, per minute. Used for item B4 only.

Group, Sex, Batch and CombZ are always taken from A4; the Stage 01 columns must agree (section 4).

## 2. The measure

**Movement after cage change k** (k = CC1..CC4) is an animal's mean Movement over the 72 ten-minute bins with TimeIndex 0-71 of epoch k: the first active phase, 18:30-06:30, after that change.
- For CC1 this is Stage 09's Movement_mean (gated equal).
- The unit is position changes per 10 min.

"Condition" is CON for CON animals and SIS for RES and SUS animals.

## 3. What is computed (exhaustive)

**A. Association with the later outcome after each cage change** (POST HOC descriptive with intervals).

1. For each condition c in {SIS, CON}, each cage change k and each level, compute rho(c, k, level): the Spearman correlation between movement after k and CombZ over the animals of c. The levels are:
   - `all`: the values as they are.
   - `within_batch`: both variables centred on their mean within Batch x Condition before ranking.
   Also for each sex within c (level `all` only; descriptive).
2. Intervals: a stratified bootstrap.
   - B = 5000 resamples. In each, the animals of every Batch x Condition stratum are drawn with replacement, keeping the stratum size.
   - The seed is 20261030, set once before all draws.
   - One resample index serves every quantity of that draw, so contrasts are paired.
   - Reported: the 2.5 and 97.5 percentiles. A draw in which a correlation is undefined (constant ranks) is dropped for that quantity, and the number of finite draws is reported.
3. Contrasts, per level, with the same bootstrap:
   - K1 `sis_cc1_minus_later`: rho(SIS, CC1) - mean(rho(SIS, CC2), rho(SIS, CC3), rho(SIS, CC4)).
   - K2 `cc1_sis_minus_con`: rho(SIS, CC1) - rho(CON, CC1).
   - K3 `con_cc1_minus_later`: rho(CON, CC1) - mean(rho(CON, CC2..CC4)).

   For each: the estimate, the percentile interval, and an approximate two-sided bootstrap sign P = 2 x min(share of draws <= 0, share of draws >= 0), floored at 1 / (finite draws).

   No multiplicity correction is applied; the contrasts are descriptive.

**B. Rank stability** (POST HOC descriptive with intervals). For each condition and each pair of cage changes (6 pairs): the Spearman correlation of movement between the two cage changes, with the bootstrap interval of A2.

**C. Home-cage display tables** (POST HOC descriptive display).

1. `animal_series`: one row per animal and cage change, giving AnimalNum, Sex, Batch, Group, Condition, CageChange, the movement of section 2, CombZ and B1's crossing_rate.
2. `group_series`: per Sex x Group x cage change: n, mean, SD and the t-based 95% interval of movement.
3. `actogram`: per Sex x Group x cage change x hour of the epoch, the group mean, n and t-based 95% interval of hourly movement.
   - Hourly movement of an animal = 3600 x (sum of Movement) / (sum of observation_seconds) over the six bins of that hour, when the hour has at least one bin.
   - Hours are 0-83 for CC1-CC3 and 0-35 for CC4, each labelled with its Phase (Active when all its bins are Active).
4. `cage_raster`: Movement per minute for every animal of two cages in the first active phase after CC1 (minutes 0-719), with the animals' Group and CombZ.
   - The cages are fixed by rule, one per sex: in batch order (females B3, B4, B6; males B1, B2, B5), then by CC1 cage episode ID, the first SIS cage whose CC1 episode holds four tracked animals including at least one RES and one SUS animal.
   - Chosen to show both outcomes in one cage; any such cage would do.
5. `registered_tests`: the rows of `P_primary_results.csv` (Q1 and Q2b of every construct) and the follow-up rows of `C3_joint_tests.csv` (TR_by_sex), copied verbatim with the family of `E0_family_registry.csv`. Nothing is recomputed.
6. `cohort_table`: animals per Batch x Sex x Group from A4, with the number RFID-tracked.

## 4. Gates (a failed gate stops the run before anything is written)

- **Identity:**
  - code committed and clean;
  - the registry unchanged since its freeze (repository blob, S: copy, S: sha file);
  - no earlier REAL output.
- **Inputs:**
  - the Stage 29 bundle manifest and its six files;
  - both Stage 01 files' sha256 equal to the pinned values.
- **Population:**
  - A4 has 117 animals, 111 tracked;
  - B1 has the 111 tracked animals x 4 cage changes, one row each;
  - Stage 01 holds exactly these 111 animals, with Group, Sex and Batch equal to A4 for every animal;
  - every animal has 72 of 72 first-active-phase bins in each epoch;
  - every animal has at least 95% of the bins of each epoch;
  - Condition sizes are SIS 87 and CON 24.
- **Reproduction:**
  - movement after CC1 equals A2's Movement_mean for every animal within 1e-9;
  - B1's CombZ equals A4's within 1e-12;
  - Spearman rho of section-2 movement with B1's crossing_rate is at least 0.98 at every cage change (recorded).
- **Raster:** each chosen cage has four animals with 720 minutes each.
- **Outputs:**
  - every rho lies in [-1, 1];
  - every interval is ordered;
  - at least 4900 finite draws per quantity;
  - every P lies in (0, 1].

## 5. Outputs

All in `pipeline/29f_posthoc_cage_change_series/v1.0_<commit7>/`; files are read-only.

- `tables/` (9 files):
  - `association_by_cage_change.csv` (A1);
  - `association_contrasts.csv` (A3);
  - `rank_stability.csv` (B);
  - `animal_series.csv`, `group_series.csv`, `actogram.csv`, `cage_raster.csv`, `registered_tests.csv`, `cohort_table.csv` (C).
- `audit/`: gates, input hashes, run manifest, output manifest.
- `README.txt`.

## 6. Run rules

- Exactly one REAL run: `--real`, with environment variable MMM_POSTHOC29F_REAL_RUN = HEAD commit7.
- An earlier `v1.0_*` or `.tmp_v1.0_*` folder blocks the run.
- The synthetic tests are `Testing/tests/test_posthoc_cage_change_series.R`.

## 7. Downstream

The figure-support export (`fsb_v10`) copies the tables verbatim for the home-cage Extended Data page.
