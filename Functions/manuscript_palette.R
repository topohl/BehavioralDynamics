# ================================================================
# Manuscript palette: the single colour source of MMMSociability
# MMMSociability
# ================================================================
# Group and diverging colours of every MMMSociability figure, pinned to the
# manuscript's palette file (Exp9_manuscript config/manuscript_palette.yml, v3.3)
# so the analysis figures and the manuscript's own renderers draw the same
# colours without reading another repository at run time. mmm_group_colors,
# mmm_pair_colors, mmm_diverging_colors (behavioral_dynamics_helpers.R),
# MMM_GROUP_COLOURS, MMM_DIVERGING_COLOURS (mmm_publication_theme.R) and
# MMM_DHM_PALETTE (hmm_stage14_helpers.R) are aliases of these values;
# Testing/tests/test_manuscript_palette.R keeps them so.
#
# Group: slate blue CON, warm grey RES, red SUS (v3, 2026-10-06). RES is light
# and nearly grey, so group must never be shown by colour alone: shape, line
# type or position carry it too. CON and SUS stay apart under protan and deutan
# simulation (OKLab dE 9.9) and for normal vision (18.0).
# Diverging (signed effects such as Hedges g): blue below zero, white at zero,
# yellow above zero. The ends separate from each other and from white under
# deutan, protan and tritan simulation. The yellow end is the lighter one, so
# its arm is weaker (CIEDE2000 from white 28.4 vs 41.5), and a missing value
# must take a fill other than white (a light grey).
# Limits (v3.1): each measure has one fixed colour limit (MMM_DIVERGING_LIMITS),
# applied by mmm_scale_fill_diverging(); bars take a flat fill by sign
# (mmm_scale_fill_sign()), both in behavioral_dynamics_helpers.R. v3.2 keeps the
# colours and these limits and adds the manuscript's own measures (NES, z,
# set-mean z), which no MMMSociability figure draws. v3.3 (2026-10-27) adds the
# hippocampal region colours of the manuscript's Figure 2; group, diverging
# colours and limits are unchanged, so only the pin moves.
#
# Pure constants: no packages, no file access. Frozen Stage 30/32 code keeps its
# own colours.
# ================================================================

MMM_PALETTE_VERSION <- "manuscript_palette_v3.3"
MMM_PALETTE_SOURCE <- list(
  repository = "Exp9_manuscript",
  file = "config/manuscript_palette.yml",
  commit = "cd55992500a4df2f3948ce62097ae21ce2d9beef",          # master, 2026-10-28
  git_blob = "84255f4659bfe4810c6f4991a810d454289e2b37",        # line-ending independent identity
  sha256 = "31c824cd179d52f4bf53c7b328140bee03cc4636e138bc62ccbc01d935650b2a")   # bytes of the CRLF working copy

MMM_PALETTE_GROUP <- c(CON = "#6B7296", RES = "#BFBCB4", SUS = "#C74C56")
MMM_PALETTE_DIVERGING <- c(low = "#6679D9", mid = "#FFFFFF", high = "#F2CA4E")
# Fixed colour limits of the diverging scale, by measure (v3.1, 2026-10-06): every figure of a measure uses the same limit,
# so a colour means the same value everywhere. Full colour is reached just beyond Cohen's "large" (d 0.8, r 0.5);
# values beyond the limit are drawn at full colour and the legend ends read <= / >=. A measure that no other figure
# shares may take its own symmetric limit.
MMM_DIVERGING_LIMITS <- c(smd = 1, correlation = 0.6)   # smd = standardized mean difference (Hedges g, Cohen's d)
# Outline of every tile of a diverging heatmap, as in the manuscript's renderers: a tile at zero is white and would
# otherwise vanish into the page.
MMM_TILE_BORDER <- "grey85"
