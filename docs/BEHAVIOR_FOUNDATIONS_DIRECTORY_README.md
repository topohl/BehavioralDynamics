# Behavioral foundations

`behavior_metrics/` contains the receipt-selected Stage 01 metric and QC
products used by current analyses. Its six resolution directories contain
`all_behavior_metrics.csv` and a duration-QC table; `qc/` contains nine
shared Stage 01 QC tables. See `../output_index.csv` for the producer and
retained source path.

Stage 01 writes this folder in place. It was activated on 2026-09-24 with 20
hash-verified copies of the September 22 Stage 01 run, kept unchanged in
`../_migration_control/stage01_before_corrected_outcome_20261019/`. Stage 01
was rerun here on 2026-10-19, 2026-10-22 and 2026-11-02, when animal groups
changed; only label fields such as `Group` changed. The 31 files now here are
from the 2026-11-02 run: the 20 tables plus manifests, output inventories,
figure-folder READMEs and `qc/first_night_seed_provenance.csv`. The reruns are
recorded in the MMMSociability repository's
`docs/behavior_output_producer_reruns/`; the 10-minute and 1-minute tables are
pinned inputs (see `../README.md`).
The activation receipt is
`../_migration_control/behavior_metrics_foundation.json`. The numbered
original is retained unchanged at
`../history/original_layout/03_derived_metrics/`; its archive receipt is
`../_migration_control/numbered_root_archive/03_derived_metrics.json`. Its
older cross-scale identity reports, Stage 19 spatial outputs, original run
manifests, and the 2026-09-24 `qc/first_night_seed_provenance.csv`
were not copied into `behavior_metrics/` at activation.

The manual cross-scale identity validator writes any new report to
`../analyses/cross_scale_identity_validation/`; it has not been rerun as
part of this folder migration.

`proteomics_module_scores/` holds the three May 2026 proteomics module-score
files that Stage 15 reads (it lists `module_scores_*.csv`; `module_scores.csv`
is an earlier draft that no code reads). They are hash-verified copies of the
former `analysis_ready/proteomics/`, selected by
`../_migration_control/proteomics_module_scores.json`; the original is
retained at `../history/original_layout/proteomics/`. They were not
regenerated from the proteomics repository and predate the proteomics record
`Analysis/proteomics_rerun_332` (see `Analysis/README.md`).
