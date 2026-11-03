# CombZ — the canonical later composite stress-burden score

**Canonical producer:** `Analysis/build_later_outcome_combz.R`
**Canonical output:** `analysis_ready/canonical/later_outcome_combz/tables/`
**Semantic path key:** `behavior.later_outcome_combz`
**Definition id:** `combz_v1_six_component_unweighted_mean`

---

## Provenance statement — use this wording

> Canonical CombZ and later outcome assignments are reproduced exactly from the
> historically defined component z-scores. The historical upstream
> standardization is preserved as source provenance rather than redefined.

This distinguishes two different things, and the distinction matters:

| | what it covers | established here? |
|---|---|---|
| **A. downstream reproducibility** | canonical component z-scores → CombZ → outcome group | **YES, exactly.** The recorded CombZ is the mean of the recorded components (`max|dCombZ| = 2.22e-16`); after the three documented corrections (§4b), 0 of 93 labels differ from the corrected identifier lists |
| **B. upstream derivation** | raw measurement → component z-score | **NO.** Not reconstructed under a single internally coherent algorithm |

**Do not write** "CombZ is fully regenerated from raw behavioural and
physiological data", or any wording implying B. It is not true: see §4a for the
positional per-sex formula blocks that make a single uniform reconstruction
impossible without changing the endpoint.

Do not obscure this limitation in provenance documents; equally, do not
foreground it in the biological Results text, where the relevant fact is simply
that CombZ is the later composite stress-burden score and that lower CombZ means
greater later stress burden.

Everything below was established by direct audit of the upstream workbook's
**cell formulas** (the `.xlsx` unzipped and its sheet XML read), not from prose
or from a previous summary. Where a previous audit was wrong, that is stated.

---

## 1. What CombZ is, and what to call it

CombZ is the **later composite stress-burden score**: the unweighted mean of six
standardized outcome measures collected *after* the RFID recording period.

It is **not** a behavioural score. Three of its six components are
physiological/somatic/endocrine (corticosterone reactivity, adrenal weight,
spleen weight). Preferred manuscript wording:

> later composite stress-burden score (CombZ)

**Direction — state this everywhere:**

- **higher CombZ = more resilient-like = lower later stress burden**
- **lower CombZ = more susceptible-like = greater later stress burden**

The direction is **not** harmonised to "higher = worse". This matters: the
canonical Movement→CombZ association is **negative** (ρ ≈ −0.39), which means
*greater early locomotor activity → lower CombZ → greater later stress burden*.
Reporting CombZ as a "burden score" without inverting the sign inverts the
biological claim.

Group means over the 117 workbook animals, after the §4b corrections: CON
`+0.006`, RES `+0.296`, SUS `−0.755` (before: `+0.027`, `+0.379`, `−0.713`).

---

## 2. Source variables and direction conventions

Canonical source: sheet **`zScore`**, columns **E:J** (components) and **K**
(composite), 117 animals, of the workbook as it was before its 2026-09-23
restructure: `SIS_Analysis/E9_Behavior_Data_before_restructure.xlsx`, SHA-256
`bf257c2c...` (path role `source_workbook`; the producer stops if the hash
differs). The restructured `SIS_Analysis/E9_Behavior_Data.xlsx` no longer has a
`zScore` sheet; its `combz_canonical` sheet carries the same components, with
the former values as `*_as_recorded` and the §4b corrections applied, rounded to
15 significant digits.

| zScore col | component | domain | raw measure | raw derivation | sign inverted | higher means |
|---|---|---|---|---|---|---|
| E | `NOR` | cognition / recognition memory | NOR discrimination index | `(contactNov − contactFam)/(contactNov + contactFam)` | no | better recognition memory |
| F | `sucrose_pref` | hedonic / anhedonia | combined sucrose preference (%) | `100 × sucrose / total fluid`, pooled over three tests | no | less anhedonia |
| G | `weight_dev` | somatic growth | body-weight change | difference between two scheduled weighing days | no | better somatic growth |
| H | `delta_cort` | HPA-axis reactivity | corticosterone rise | response − baseline concentration | **yes (×−1)** | smaller stress-induced rise |
| I | `adrenal_weight` | endocrine organ load | adrenal weight ratio | `100 × adrenal / body weight` | **yes (×−1)** | less adrenal hypertrophy |
| J | `spleen_weight` | immune organ load | spleen weight ratio | `100 × spleen / body weight` | **yes (×−1)** | less splenic load |

**Weighing days of `weight_dev`.** In the workbook's `bodyWeight` sheet, column Q
(`weightChange`) is `J − F` in every B1–B5 row (final weighing minus the CC1-day
weighing, about 17 days) and `J − G` in every B6 row (final weighing minus the
CC2-day weighing, 16 days). This is intended (confirmed 2026-10-04), and the
canonical table reproduces it exactly. In the raw file
(`Raw Data/Physiology/bodyweight.xlsx`) these are weighing 2 to 6 in B1–B5 and
weighing 3 to 7 in B6 (2024-04-11 to 2024-04-27): B6's weighing on the first
sucrose-test day (weighing 6, 2024-04-24, 5 days after CC4 as in B1–B5) exists, but
the original lab sheet had no column for it. It was added to `bodyWeight_long` on
2026-11-03 (with batch 3's weighing 8); the window was kept (Tobias, 2026-11-03), so
no `weight_dev` value changes. In B6 the growth interval therefore starts
after the CC1 episode; keep this in mind when `weight_dev` is related to
first-night behaviour.

The three inversions are what make every component point the same way, so that
a higher composite always means a more resilient-like animal. In the upstream
workbook the inverted columns are literally named `OverallInvertA`,
`OverallInvertS`, `invertedD`.

---

## 3. Canonical formula

```
zScore!K<row> = AVERAGE(E<row>:J<row>)
```

Verified across all seven shared-formula blocks and every standalone cell in
column K. Therefore:

```
CombZ = mean(NOR, sucrose_pref, weight_dev, delta_cort,
             adrenal_weight, spleen_weight)
```

- **Equal weighting.** Each component carries weight `1/6`. There is no
  weighting scheme and no domain-level intermediate averaging.
- **Missing values.** Excel `AVERAGE` **ignores blank cells**, so an animal with
  five of six components is averaged over five — *not* missing-as-zero, and
  *not* dropped. In R this is `mean(x, na.rm = TRUE)`.
  Two of 117 animals are affected: **`OQ762`** and **`OR126`** (5 of 6).
- **Reproduction:** the producer recomputes this from the recorded components
  and agrees with the recorded CombZ to `2.22e-16`. The canonical CombZ is then
  recomputed from the corrected components (§4b).

---

## 4. The z-score reference population — and a correction

Each component is a z-score of its raw measure:

```
z = (x − mean(x | reference)) / populationSD(x | reference)
```

**SD convention: population SD** (`n` divisor). The workbook uses `STDEVPA` in
959 formulas and `STDEV.P` in 2; **sample SD appears nowhere**.

**Reference population: the within-sex control animals.** Concretely, the
upstream formulas standardize against **12 male CON animals** for male animals
and **12 female CON animals** for female animals:

| reference | animals | batches |
|---|---|---|
| male | `OQ760, OQ761, OQ763, OQ765, OR126, OR127, OR128, OR129, OR621, OR622, OR623, OR624` | 1, 2, 5 |
| female | `413, 414, 415, 416, OR537, OR538, OR539, OR540, OR639, OR643, OR644, OR645` | 3, 4, 6 |

> **Correction to the previous audit.** The earlier pass reported the reference
> as "12 male CON animals" globally. That was **wrong** — it read only the
> first formula block. The reference is **within-sex**. Example, `organWeight`
> column `O`: rows 2–41 and 81–99 use the male list
> (`I$12,I$13,I$15,I$17,I$30:I$33,I$82:I$85`), while rows 42–80 use the female
> list (`I$42:I$45,I$65:I$68,I$100:I$103`).

### 4a. Why the components are not recomputed in the repository

**The reference is encoded as hard-coded absolute row positions, not as a
semantic criterion.** There is no `IF(Sex="m", …)` anywhere; there are four
positional formula blocks per column whose boundaries are row ranges.

Consequences, all verified:

1. Row ranges and sex only *approximately* coincide. In `organWeight`, rows
   2–41 are all male and 42–80 all female, but rows **81–118 are mixed**
   (19 female, 19 male) and use the **male** reference.
2. Sheets have different row layouts, so the same "12 reference rows" are
   written differently per sheet (`bodyWeight`, which has 250 rows, uses
   `12,13,15,17,31:34,87:90`; the 117-row sheets use `12,13,15,17,30:33,82:85`).
   Both resolve to the same 12 animals.
3. `sucrosePreference` labels four of those reference animals (`OQ760/761/763/765`)
   as **`SIS`** while every other sheet labels them **`CON`** — an upstream
   label inconsistency in one sheet.
4. Recomputing from raw with a single uniform within-sex rule does **not**
   reproduce the shipped values (max deviation ≈ 2.0 even block-aware).

Because §5 of this pass forbids "improving" the primary endpoint, the six
components are therefore **carried through verbatim** and their irreducible
external provenance is recorded in `combz_component_definition.csv`
(`reproducible_in_repository = FALSE`). Re-deriving them would change the
primary endpoint and invalidate every downstream validated result.

**Batch:** no batch term enters canonical CombZ. The canonical component values
match the workbook's `*_noBatch` family; the batch-referenced variants are not
used.

### 4b. Documented corrections (2026-09-20)

Three errors in the workbook were established by direct audit and are corrected
in the producer, the single place they are applied. The workbook itself was not
edited; the original values are kept as `combz_as_recorded` and the
`*_as_recorded` components.

1. The sucrose component had been pasted into `zScore` by row position, but
   `zScore` and `sucrosePreference` order 17 female animals differently. The
   producer rebuilds the component from `sucrosePreference`, keyed by animal.
2. A bottle cannot gain fluid, so a negative consumption counts as zero; two
   cells (`WatCon3` for OR555 and OR630) had escaped that rule.
3. OR620's `invertedD` was `−3.8125`; its own corticosterone rise implies
   `−1.6355578560`, the linear map every other batch-5 male follows.

Together they change 18 sucrose components and one corticosterone component, so
CombZ changes for 19 animals (by up to `0.448`), and four females move from SUS
to RES (OR424, OR430, OR434, OR554). This is not a redefinition of the endpoint:
each correction reproduces the workbook's own formulas and reference rows.

### 4c. Version 2: the corrected workbook (corrections of 2026-10-16)

The workbook was corrected again on 2026-10-16 by logged scripts (SISanalyzer
`workbook_corrections` 09-14; `SIS_Analysis/WORKBOOK_LOG.csv`): batch 1
novel-object D2 is the analysed SLEAP value (the sheet held a 2024 run); blank
adrenal weights (00314; OR126 in the male reference) are no longer scored as 0;
damaged or missing organs carry no organ z-score and leave the CON reference
(OQ765, a larger adrenal with no recorded defect, stays); the female
corticosterone z-scores are rebuilt (the sex-pooled SD range had included four
batch 1 male CON animals and missed the batch 4 female CON). 00317's
novel-object video was re-tracked (SISanalyzer `workbook_corrections` 15-17;
workbook SHA-256 `30ab408c…`), so its component is scored; 00317 stays SUS.

The workbook carries every correction, including those of §4b, in sheet
`combz_canonical`. Producer version 2 (2026-10-17) reads that sheet through
`mmm_combz_workbook()` (SHA-256 pinned in `MMM_COMBZ_WORKBOOK_SHA256`) and
corrects nothing. CombZ changes for all 117 animals; OQ750, OQ752, OR419 and
OR434 move from RES to SUS (39 SUS). Up to two of six components can be
missing (2 animals with four, 10 with five, 105 with six). The version 2
animal-level table is SHA-256 `5acb9a25…` (2026-10-19); the version 1 tables
(`1f6a2a69…`) are archived with a receipt under
`analysis_ready/history/retired/later_outcome_combz_v1_1f6a2a69/`;
`combz_as_recorded` keeps the former `zScore` CombZ in both versions. §4a still
holds: the components are computed in the workbook, not here.

### 4d. Version 2 on the workbook of 2026-10-21 (narrowed organ exclusions)

The recorded weights showed that only a missing whole gland lowers the organ
weight (adrenals with a piece missing or broken: −3%, 95% CI −17 to +15%; one
gland missing: −54%). SISanalyzer `workbook_corrections` 18-20 therefore score
the seven adrenals with a piece missing or broken (OQ764, 1546, OR414, OR416,
OR425, OR429, OR434) and OR414's spleen again; OQ750's and OR419's adrenals and
OR419's spleen stay unscored. OR414 and OR416 (CON) return to the female
reference, so the female threshold moves to −0.321735613; OR434 moves from SUS
to RES (38 SUS). Components present: 1 animal with four, 4 with five, 112 with
six. The producer (version 2) is unchanged; its pin `MMM_COMBZ_WORKBOOK_SHA256`
moved to the workbook `7471c57d…` (outcome version ov3, configuration v1.0.3).

### 4e. Version 2 on the workbook of 2026-10-26 (habituation measures)

SISanalyzer `workbook_corrections` 21-22 add the 24 habituation-trial measures as new
columns of `master_wide_sleap` and rows of `sleap_measures_dictionary`; no other cell
changes (22 compares every sheet with the file before). Sheet `combz_canonical`, the
groups and the lists are identical, so outcome version ov3 and configuration v1.0.3
stand. The pin `MMM_COMBZ_WORKBOOK_SHA256` moved to `2d59c8e3…`; ov3's record keeps
`7471c57d…` (kept as `E9_Behavior_Data_before_habituation_measures_20261026.xlsx`),
and so does the Stage 33 addendum 2 input gate, which reads only unchanged sheets.

### 4f. Version 2 on the workbook of 2026-10-26 (novel object with fixed objects)

The tracked object keypoints of the novel-object videos could jump onto the other
object while the mouse was at it (G0N2/OR420 in 78% of the frames, Y8G0/OR419 10%),
so contact was missed exactly when it happened. SLEAPanalyzer 46ed689 holds both
objects at their median position (release 2026-10-26 fixed-objects), and SISanalyzer
`workbook_corrections` 23-25 carry the rescored D2 of every animal into sheet
`combz_canonical`: every NOR component and CombZ move slightly (median 0.0066, max
0.263 for OR419), the thresholds move to −0.430645863 (male) and −0.324382285
(female), and no group changes (38 SUS; lists byte-identical). Components present
are unchanged. The producer (version 2) is unchanged; its pin moved to `74136467…`
(outcome version ov4, configuration v1.0.4).
The animal-level table is SHA-256 `25672ebd…` (2026-10-26); the ov3 tables (`ac6d6693…`)
are archived with a receipt under `analysis_ready/history/retired/later_outcome_combz_v3_ac6d6693/`,
the version 2 tables (`5acb9a25…`) under `analysis_ready/history/retired/later_outcome_combz_v2_5acb9a25/`.

### 4g. Version 2 on the workbook of 2026-11-02 (batch 1 corticosterone of OQ754 and OQ764)

The batch 1 corticosterone values of OQ754 and OQ764 were crossed: `Data_Cort.xlsx`
paired animal 754 with code R803 and 764 with R8K7, while the Timeline code key and
the ELISA plate plans pair them the other way (Planning issue ISS017). SISanalyzer
`workbook_corrections` 26-28 pair them as recorded (OQ754 4.087 / 487.69 ng/ml,
OQ764 23.45 / 213.33). Both are batch 1 SIS males, so no CON reference and no
threshold changes; only the corticosterone component and CombZ of the two move.
OQ764 moves from SUS to RES (CombZ −0.875 → −0.142); OQ754 stays SUS (−0.910 →
−1.642); 37 SUS (list `fa7b6e91…`). The producer (version 2) is unchanged; its pin
moved to `e1ea1f49…` (outcome version ov5, configuration v1.0.5).

### 4h. Version 2 on the workbook of 2026-11-03 (ISS input audit)

Three corrections from the ISS input audit (SISanalyzer `workbook_corrections` 29-37):
(1) the batch 3 baseline corticosterone plate had been converted with the batch 1
baseline standard curve (copied formula); it is recalculated with a curve fitted to
its own standards, which moves every batch 3 baseline (and so delta_cort) value, the
female CON reference (and so every female delta_cort component) and every female
CombZ (−0.18 to +0.65); (2) the two missing weighings were
added and B6's weighings numbered as in the raw file, with the `weight_dev` window kept
(no value changes); (3) OQ751's novel-object video, scored with OQ771's arena and
object positions, is scored with its own (CombZ −0.0849 → −0.0905). Cut-offs: male
unchanged (−0.430646), female −0.324382 → −0.344456. No group changes (37 SUS, list
`fa7b6e91…`). The producer's logic (version 2) is unchanged; only its `weight_dev`
description now names batch 6 weighing 3 to 7 (git blob 7531c2b6, cc0f539), so the
component definition table moves (`a3696795…` → `a0025d54…`); its pin moved to
`a233c003…` (outcome version ov6, configuration v1.0.6).

---

## 5. Later outcome classification (CON / RES / SUS)

**Rule, reproduced exactly:**

```
CON  : experimental control animals (from con_animals.csv)
SUS  : SIS-exposed AND CombZ < mean(CombZ | CON, same Sex)
                              − populationSD(CombZ | CON, same Sex)
RES  : any other SIS-exposed animal
```

- Computed **within Sex**.
- **Population SD is required.** With sample SD, two animals misclassify
  (`OR625`, `13856`); before the §4b corrections it was four, including
  `OR434` and `OR554`.
- Thresholds, recomputed by the producer from CombZ (version 2, §4c):

| Sex | n control | control mean | control population SD | susceptibility threshold |
|---|---|---|---|---|
| Male | 12 | `0.010908450` | `0.444151188` | **`−0.433242738`** |
| Female | 12 | `0.003758844` | `0.337393701` | **`−0.333634857`** |

  Version 1 (§4b): Male `−0.436641698`, Female `−0.316628592`; group counts
  Female 12 / 28 / 18, Male 12 / 30 / 17 (35 SUS). Version 2: Female
  12 / 26 / 20, Male 12 / 28 / 19 (39 SUS); RFID analysis set 24 / 51 / 36.
  The rest of this section describes version 1 unless stated.

- **Parity: 0 label mismatches** across all 93 SIS-exposed animals.
- CON animals are retained and are never labelled RES or SUS.
- Before the §4b corrections the female threshold was `−0.222390844` (control
  mean `0.042130160`, SD `0.264521004`); the male row is unchanged.
- Group counts (117 workbook animals): Female CON 12 / RES 28 / SUS 18;
  Male CON 12 / RES 30 / SUS 17. The RFID analysis set is the 111 of these
  with a resolvable first-night window (CON 24 / RES 53 / SUS 34).

The repository reaches the same labels by reading `sus_animals.csv` (35 ids)
and `con_animals.csv` (24 ids) in `Analysis/01_build_multiscale_behavior_metrics.R`
(unlisted SIS animals → RES). The producer derives the labels *independently
from CombZ* and gates on exact agreement with those lists, so the rule and the
lists can never silently diverge.

---

## 6. Temporal ordering relative to RFID

All six components are measured **after** the RFID home-cage recording:
organ weights and terminal corticosterone are terminal measures, and the
behavioural components (NOR, sucrose preference) and body-weight change are
collected during and after the repeated social-instability paradigm.

The RFID first-active-phase window analysed by Stage 09 is the **first 12 h
Active block after the first cage change (18:30 inclusive → 06:30 exclusive)** —
i.e. at the very start of the paradigm.

**Therefore the CON/RES/SUS labels did not exist at the time of the RFID
measurement.** Every figure and caption must call them the *later outcome group*
or *subsequent phenotype classification*, never a baseline group.

---

## 7. Canonical vs noncanonical composites

| artifact | kind | status |
|---|---|---|
| `zScore` sheet, column `CombZ` | workbook sheet | **CANONICAL** |
| `CombZScore_noBatch` | workbook sheet | `NONCANONICAL_ALTERNATIVE` |
| `combZScore` | workbook sheet | `NONCANONICAL_ALTERNATIVE` |
| `sus_animals_batchCorrected.csv` | classification list | `NONCANONICAL_ALTERNATIVE` |

- `CombZScore_noBatch` column `J` is a **five-domain** composite that additionally
  includes social preference, EPM and OFT, and averages **per domain** rather
  than per measure. It gives materially different values (animal `0001`:
  `−0.157` vs the canonical `−0.343`).
- `combZScore` is a within-batch-referenced variant.
- `sus_animals_batchCorrected.csv` is a batch-corrected susceptible list that
  `Analysis/01_build_multiscale_behavior_metrics.R` does **not** read.

**No repository script reads any of these.** They are retained in the source
data (nothing is deleted) and are recorded in
`combz_alternative_composite_audit.csv`.
`Testing/tests/test_combz_canonical_definition.R` asserts that neither Stage 09
nor Stage 27 can resolve to them.

---

## 8. Output contract

`analysis_ready/canonical/later_outcome_combz/tables/`

| file | contents |
|---|---|
| `later_outcome_combz_animal_level.csv` | `AnimalNum`, `upstream_id`, `Sex`, `Batch`, `experimental_condition`, the six component z-scores, `n_components_present`, `CombZ`, `outcome_group`, `combz_definition_id`, `reference_population_id`, `classification_rule_id` |
| `combz_component_definition.csv` | one row per component: domain, raw measure, derivation, sign inversion, weight, standardization, reproducibility flag |
| `combz_classification_thresholds.csv` | per Sex: n control, control mean, control population SD, susceptibility threshold, SD convention, rule id |
| `combz_workbook_parity_audit.csv` | per quantity: n compared, max absolute difference, tolerance, pass flag, upstream source |
| `combz_alternative_composite_audit.csv` | the noncanonical alternatives and their status |

`experimental_condition` (CON/SIS, randomised assignment) is deliberately kept
separate from `outcome_group` (CON/RES/SUS, outcome-derived).

---

## 9. Downstream consumers

| consumer | uses |
|---|---|
| `Analysis/09_early_prediction_model_ladder.R` | CombZ as the prediction endpoint (`outcome_col <- "CombZ"`) and the group labels as descriptive metadata only — `Group` is excluded from every primary model |
| `Analysis/03_primary_raw_movement_phase_stats.R` | CombZ for descriptive movement–outcome associations |
| `Analysis/14_systems_neuroscience_summary_dashboard.R` | CombZ as the primary outcome for domain associations |
| `Analysis/16_manuscript_behavior_report.R` | packages CombZ into the manuscript source-data workbook |
| `Analysis/27_build_behavior_main_figure.R` | Panel A outcome definition and distribution |

---

## 10. Parity gate

`Analysis/build_later_outcome_combz.R` (version 2) **hard-stops** unless:

- the workbook is the pinned corrected file (`MMM_COMBZ_WORKBOOK_SHA256`);
- sheet `combz_canonical` satisfies its own contract: `comb_z` equals the mean
  of its component columns `≤ 1e-12` (observed `7.1e-15`) and
  `n_components_present` counts them;
- the recomputed CombZ equals `comb_z` `≤ 1e-12`; and
- outcome-group label mismatches against the identifier lists and against the
  sheet's `outcome_group` column are both `0`.

Version 1 gated the zScore sheet the same way before applying the §4b
corrections.

The parity audit's CombZ row records the first check. Until 2026-09-26 it
compared the corrected CombZ with itself and recorded `0`; the live audit file
still shows that value until the producer is next run.

The workbook endpoint is authoritative. If parity ever fails, the correct action
is to investigate the component columns — **never** to redefine the outcome so
the producer passes.
