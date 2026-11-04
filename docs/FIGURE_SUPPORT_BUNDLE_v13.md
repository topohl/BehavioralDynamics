# Figure support bundle v13: v12 plus the 29d v1.4 tables and the D1 Hedges g interval

Bundle `fsb_v13_20261104_cac8b03` was exported at `cac8b03` (full hash in `BUNDLE_REGISTRY.csv`). Its manifest SHA-256 is `b2b0839357fbd8585584228ba0aa9d61bef529a19b01fa2dfe6956fd7778b097`. The real export passed 247/247 gates. Every pin is that of v12 (outcome version ov6), except the post hoc run 29d, which moves to `v1.4_ae47cec` (registry v1.4).

Changes from v12 (by user request of 2026-11-04, for the manuscript statistics table):
- **E4c_ladder_increments** and **E4d_binfree_agreement**: verbatim copies of the 29d v1.4 tables (the held-out R2 of the three other registered models minus that of mean movement, LOAO and paired repeated five-fold; the Spearman agreement of the plotted first-night movement with the bin-free B1 rate per cage change). E4 / E4b are the v1.4 copies of the same values as in v12 (only the registry version and source columns differ).
- **D1**: every stored cell unchanged; appended after the provenance cells, `hedges_g_ci_low` / `hedges_g_ci_high` = g -/+ 1.96 sqrt((n1 + n2) / (n1 n2) + g^2 / (2 (n1 + n2))), n1 / n2 = `n_comp_animals` / `n_ref_animals` (the large-sample interval of Hedges and Olkin 1985; NA where no g is shown), and `hedges_g_ci_rule`.
- Every other table is byte-identical to v12.
