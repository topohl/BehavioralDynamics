# ================================================================
# Post hoc cage-change series (registry v1.2): helpers
# MMMSociability -- Functions/posthoc_cage_change_series.R
# ================================================================
# Pure constants and functions for Analysis/29f_posthoc_cage_change_series.R. Sourcing this file reads and writes
# nothing. Implements docs/POSTHOC_CAGE_CHANGE_SERIES_REGISTRY_v1.2.md (registry v1.0 on outcome version ov6, config v1.0.6)
# and nothing else:
#   A  Spearman rho of first-night movement after each cage change with the later outcome (CombZ), SIS and CON, levels
#      `all` and `within_batch`, and by sex; stratified bootstrap intervals (Batch x Condition strata, 5000 draws, one
#      seed); three paired contrasts with a bootstrap sign P;
#   B  rank stability of movement between cage changes, per condition;
#   C  display tables of the home-cage page: per-animal series, group series, actogram, one cage per sex per minute,
#      the registered Stage 29 tests quoted verbatim, the cohort table.
# Requires data.table; Functions/stage30_figure_bundle.R (s30fb_*) and Functions/posthoc_con_contrasts.R (phc_*)
# sourced first.
# ================================================================

# v1.0 (run v1.0_ff01791 on ebb_v104_20261026_4b651ac, outcome version ov4): registry sha256
# afd9d01966c509879b40c446f70a41f57827c1054cad3a943d1d3ca36f0422b3, freeze commit a0aaf569a0b79b0e6994632a97c43853389fea37,
# frozen 2026-10-30T00:15:38+0100, ebb_v104 manifest 9fe3c1a6..., Stage 01 10 min 1c434ba2..., 1 min 594163d3...
# v1.1 (run v1.1_9b7298b on ebb_v105_20261102_5f0403e, outcome version ov5): registry sha256
# 5a6c2fc363b73dd33aefd3860cd9923926c1534ca0cea53642cf6ac95c8e1b4c, freeze commit 34c921e2924a2fd527a97ec947b2d2222d5c2e9d,
# frozen 2026-11-02T19:41:25+0100, ebb_v105 manifest 4f777f6d..., Stage 01 10 min 1fa6f113..., 1 min 7673a30a...
# v1.2: frozen 2026-11-03 (fa93c0c) on ebb_v106_20261103_d4f3b7c.
PCS_VERSION <- "1.2"
PCS_REGISTRY <- list(
  version = "1.2", file = "POSTHOC_CAGE_CHANGE_SERIES_REGISTRY_v1.2.md", repo_path = "docs/POSTHOC_CAGE_CHANGE_SERIES_REGISTRY_v1.2.md",
  sha256 = "5bfe5926d3c8075a6efc2e38867bca1b299331c85a6508833afab6a55b24daa2",
  canonical_rel = file.path("canonical", "posthoc_cage_change_series_registry", "v1.2"), sha_file = "REGISTRY_SHA256.txt",
  freeze_commit = "fa93c0c20c5267c9dadf757feb7e6bb4d788c22d", frozen_at = "2026-11-03T17:44:21+0100")
PCS_STAGE29 <- list(bundle_id = "ebb_v106_20261103_d4f3b7c",
                    manifest_sha256 = "046d4622d6212df143ab063f88e48c725251ce85fd5a20bcd8bd9eaf84549196",
                    files = c(A4 = "A4_combz_animals.csv", A2 = "A2_prediction_animals.csv", B1 = "B1_animal_longitudinal.csv",
                              P = "P_primary_results.csv", C3 = "C3_joint_tests.csv", E0 = "E0_family_registry.csv"))
PCS_STAGE01 <- list(root_rel = "foundations/behavior_metrics",
                    min10 = list(file = "10min_based/all_behavior_metrics.csv",
                                 sha256 = "1fa6f1136592f3902051990e95342bdd4379afda64d891cc59c8bf36624bd8ca"),
                    min1 = list(file = "1min_based/all_behavior_metrics.csv",
                                sha256 = "7673a30a050faaea54482ede0f5f50e049f09b33c0d702cd5b529f23de64805d"))
PCS_STAGE_DIR <- "29f_posthoc_cage_change_series"
PCS_REAL_OUT_PATTERN <- "^(\\.tmp_)?v1\\.2_"
PCS_OPTIN_ENV <- "MMM_POSTHOC29F_REAL_RUN"

PCS_CC <- c("CC1", "CC2", "CC3", "CC4")
PCS_EPOCH_BINS <- c(CC1 = 504L, CC2 = 504L, CC3 = 504L, CC4 = 216L)   # 10-minute bins per cage-change epoch
PCS_NIGHT_BINS <- 72L                                                 # TimeIndex 0-71: 18:30-06:30 after the change
PCS_RASTER_MIN <- 720L                                                # one-minute bins 0-719 of that night
PCS_MIN_EPOCH_SHARE <- 0.95
PCS_SEXES <- c("Female", "Male")
PCS_CONDITIONS <- c("SIS", "CON")
PCS_LEVELS <- c("all", "within_batch")
PCS_N <- list(a4 = 117L, tracked = 111L, SIS = 87L, CON = 24L)
PCS_BOOT <- list(B = 5000L, seed = 20261030L, min_finite = 4900L)
PCS_RASTER_ORDER <- list(Female = c("B3", "B4", "B6"), Male = c("B1", "B2", "B5"))
PCS_MIN_RHO_B1 <- 0.98
PCS_TOL_REPRO <- 1e-9
PCS_TOL_COMBZ <- 1e-12
PCS_CONTRASTS <- c(
  sis_cc1_minus_later = "rho(SIS, CC1) - mean(rho(SIS, CC2), rho(SIS, CC3), rho(SIS, CC4))",
  cc1_sis_minus_con = "rho(SIS, CC1) - rho(CON, CC1)",
  con_cc1_minus_later = "rho(CON, CC1) - mean(rho(CON, CC2), rho(CON, CC3), rho(CON, CC4))")
PCS_TIER <- c(A = "POST HOC descriptive with intervals (not blind: an unregistered look of 2026-10-29 is disclosed in the registry)",
              B = "POST HOC descriptive with intervals", C = "POST HOC descriptive display")
PCS_DECISION_BASIS <- "USER_REQUEST (2026-10-30): the early-movement association after each cage change, SIS and CON, and the data of a home-cage Extended Data page (figure review proposals A and D)"
PCS_MEASURE <- "mean Movement (position changes per 10-min bin) over TimeIndex 0-71 of the cage-change epoch (18:30-06:30, first active phase after the change); Stage 01 10-min bins; = Stage 09 Movement_mean at CC1"
PCS_TABLE_FILES <- c(association_by_cage_change = "tables/association_by_cage_change.csv",
                     association_contrasts = "tables/association_contrasts.csv", rank_stability = "tables/rank_stability.csv",
                     animal_series = "tables/animal_series.csv", group_series = "tables/group_series.csv",
                     actogram = "tables/actogram.csv", cage_raster = "tables/cage_raster.csv",
                     registered_tests = "tables/registered_tests.csv", cohort_table = "tables/cohort_table.csv")
PCS_AUDIT_FILES <- c(gates = "audit/gate_results.csv", inputs = "audit/input_hashes.csv", run = "audit/run_manifest.csv")
PCS_MANIFEST_FILE <- "audit/output_manifest.csv"
PCS_README <- "README.txt"

# ---------------------------------------------------------------- mode and identity
pcs_parse_mode <- function(args) {
  args <- as.character(args)
  if (!identical(args, "--real"))
    stop("Refusing to run: the only mode is --real (registry section 6: run once; no dry run on project data). ",
         "Synthetic checks: Rscript Testing/tests/test_posthoc_cage_change_series.R", call. = FALSE)
  "REAL"
}
pcs_run_name <- function(commit) {
  if (!grepl("^[0-9a-f]{40}$", commit)) stop("Not a full git commit hash: ", commit, call. = FALSE)
  paste0("v", PCS_VERSION, "_", substr(commit, 1, 7))
}

# ---------------------------------------------------------------- the measure (registry section 2)
#' Per animal and cage change: mean Movement over the first-active-phase bins (TimeIndex 0 .. night_bins - 1).
pcs_movement <- function(x10, night_bins = PCS_NIGHT_BINS) {
  x <- data.table::as.data.table(x10)[TimeIndex < night_bins]
  x[, .(movement = mean(Movement), n_night_bins = .N, all_active = all(Phase == "Active")), by = .(AnimalNum, CageChange)]
}

#' Spearman correlation over complete pairs; NA when fewer than 3 pairs or either variable is constant.
pcs_spearman <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < 3L) return(NA_real_)
  x <- x[ok]; y <- y[ok]
  if (stats::sd(x) == 0 || stats::sd(y) == 0) return(NA_real_)
  suppressWarnings(stats::cor(x, y, method = "spearman"))
}
pcs_center <- function(v, g) v - stats::ave(v, g, FUN = function(z) mean(z, na.rm = TRUE))

#' Wide table, one row per tracked animal (ordered by AnimalNum): Batch, Sex, Group, Condition, CombZ, mv_CC1..mv_CC4.
pcs_wide <- function(mv, a4, cc = PCS_CC) {
  m <- data.table::dcast(data.table::as.data.table(mv), AnimalNum ~ CageChange, value.var = "movement")
  data.table::setnames(m, cc, paste0("mv_", cc))
  w <- merge(data.table::as.data.table(a4)[, .(AnimalNum, Batch, Sex, Group, CombZ)], m, by = "AnimalNum")
  w[, Condition := ifelse(Group == "CON", "CON", "SIS")]
  data.table::setorder(w, AnimalNum)
  w[]
}

#' Every quantity of sections 3A-3B for one data set (the observed animals or one bootstrap resample): a named vector.
pcs_quantities <- function(w, cc = PCS_CC, conditions = PCS_CONDITIONS, sexes = PCS_SEXES) {
  out <- c()
  for (cd in conditions) {
    s <- w[w$Condition == cd, , drop = FALSE]
    zc <- pcs_center(s$CombZ, s$Batch)
    for (k in cc) {
      x <- s[[paste0("mv_", k)]]
      out[paste("rho", cd, k, "all", sep = "|")] <- pcs_spearman(x, s$CombZ)
      out[paste("rho", cd, k, "within_batch", sep = "|")] <- pcs_spearman(pcs_center(x, s$Batch), zc)
      for (sx in sexes) { i <- s$Sex == sx; out[paste("rho_sex", cd, k, sx, sep = "|")] <- pcs_spearman(x[i], s$CombZ[i]) }
    }
    pr <- utils::combn(cc, 2L)
    for (j in seq_len(ncol(pr)))
      out[paste("stab", cd, paste(pr[, j], collapse = "_"), sep = "|")] <- pcs_spearman(s[[paste0("mv_", pr[1, j])]], s[[paste0("mv_", pr[2, j])]])
  }
  for (lv in PCS_LEVELS) {
    r <- function(cd, k) out[[paste("rho", cd, k, lv, sep = "|")]]
    out[paste("K", "sis_cc1_minus_later", lv, sep = "|")] <- r("SIS", "CC1") - mean(c(r("SIS", "CC2"), r("SIS", "CC3"), r("SIS", "CC4")))
    out[paste("K", "cc1_sis_minus_con", lv, sep = "|")] <- r("SIS", "CC1") - r("CON", "CC1")
    out[paste("K", "con_cc1_minus_later", lv, sep = "|")] <- r("CON", "CC1") - mean(c(r("CON", "CC2"), r("CON", "CC3"), r("CON", "CC4")))
  }
  out
}

#' Stratified bootstrap (registry 3A.2): strata = Batch x Condition in sorted order; the seed set once before all draws;
#' one resample index per draw serves every quantity. Returns a draws x quantities matrix.
pcs_bootstrap <- function(w, B = PCS_BOOT$B, seed = PCS_BOOT$seed) {
  key <- paste(w$Batch, w$Condition, sep = "|")
  strata <- split(seq_len(nrow(w)), key)
  strata <- strata[sort(names(strata))]
  q0 <- pcs_quantities(w)
  set.seed(seed)
  M <- matrix(NA_real_, nrow = B, ncol = length(q0), dimnames = list(NULL, names(q0)))
  for (b in seq_len(B)) {
    idx <- unlist(lapply(strata, function(s) s[sample.int(length(s), length(s), replace = TRUE)]), use.names = FALSE)
    M[b, ] <- pcs_quantities(w[idx, , drop = FALSE])[names(q0)]
  }
  M
}
pcs_ci <- function(d) { d <- d[is.finite(d)]; if (!length(d)) return(c(NA_real_, NA_real_)); unname(stats::quantile(d, c(.025, .975), type = 7)) }
pcs_sign_p <- function(d) {
  d <- d[is.finite(d)]; n <- length(d)
  if (!n) return(NA_real_)
  max(1 / n, min(1, 2 * min(mean(d <= 0), mean(d >= 0))))
}

# ---------------------------------------------------------------- section 3 tables
pcs_association_tables <- function(w, q0, M) {
  key <- names(q0); parts <- strsplit(key, "|", fixed = TRUE)
  nfin <- colSums(is.finite(M)); ci <- t(apply(M, 2L, pcs_ci))
  n_of <- function(cd, sx = NULL) { s <- w[w$Condition == cd, , drop = FALSE]; if (!is.null(sx)) s <- s[s$Sex == sx, , drop = FALSE]; nrow(s) }
  rho <- which(vapply(parts, `[[`, "", 1L) %in% c("rho", "rho_sex"))
  A <- data.table::rbindlist(lapply(rho, function(i) { p <- parts[[i]]; sx <- if (p[1] == "rho_sex") p[4] else "both"
    data.table::data.table(quantity_id = key[i], kind = p[1], condition = p[2], cage_change = p[3],
                           level = if (p[1] == "rho") p[4] else "all", sex = sx,
                           n_animals = n_of(p[2], if (sx == "both") NULL else sx), estimate = unname(q0[i]),
                           ci_low = ci[i, 1], ci_high = ci[i, 2], n_finite_draws = unname(nfin[i]),
                           tier = PCS_TIER[["A"]], measure = PCS_MEASURE) }))
  k <- which(vapply(parts, `[[`, "", 1L) == "K")
  K <- data.table::rbindlist(lapply(k, function(i) { p <- parts[[i]]
    data.table::data.table(contrast = p[2], level = p[3], definition = PCS_CONTRASTS[[p[2]]], estimate = unname(q0[i]),
                           ci_low = ci[i, 1], ci_high = ci[i, 2], p_boot_sign = pcs_sign_p(M[, i]),
                           n_finite_draws = unname(nfin[i]), multiplicity = "none (descriptive)", tier = PCS_TIER[["A"]]) }))
  s <- which(vapply(parts, `[[`, "", 1L) == "stab")
  S <- data.table::rbindlist(lapply(s, function(i) { p <- parts[[i]]; ab <- strsplit(p[3], "_", fixed = TRUE)[[1]]
    data.table::data.table(condition = p[2], cage_change_a = ab[1], cage_change_b = ab[2], n_animals = n_of(p[2]),
                           estimate = unname(q0[i]), ci_low = ci[i, 1], ci_high = ci[i, 2], n_finite_draws = unname(nfin[i]),
                           tier = PCS_TIER[["B"]]) }))
  list(association_by_cage_change = A, association_contrasts = K, rank_stability = S)
}

pcs_animal_series <- function(w, b1, cc = PCS_CC) {
  long <- data.table::melt(w, id.vars = c("AnimalNum", "Batch", "Sex", "Group", "Condition", "CombZ"),
                           measure.vars = paste0("mv_", cc), variable.name = "CageChange", value.name = "movement")
  long[, CageChange := sub("^mv_", "", as.character(CageChange))]
  b <- data.table::as.data.table(b1)[, .(AnimalNum, CageChange = CC, CageEpisodeID, crossing_rate_b1 = crossing_rate)]
  out <- merge(long, b, by = c("AnimalNum", "CageChange"), all.x = TRUE)
  data.table::setcolorder(out, c("AnimalNum", "Sex", "Batch", "Group", "Condition", "CageChange", "CageEpisodeID", "movement",
                                 "crossing_rate_b1", "CombZ"))
  data.table::setorder(out, AnimalNum, CageChange)
  out[]
}

pcs_t_summary <- function(v) {
  v <- v[is.finite(v)]; n <- length(v); m <- if (n) mean(v) else NA_real_; s <- if (n > 1L) stats::sd(v) else NA_real_
  h <- if (n > 1L) stats::qt(.975, n - 1L) * s / sqrt(n) else NA_real_
  list(n = n, mean = m, sd = s, ci_low = m - h, ci_high = m + h)
}
pcs_group_series <- function(series) {
  s <- data.table::as.data.table(series)
  out <- s[, pcs_t_summary(movement), by = .(Sex, Group, CageChange)]
  data.table::setorder(out, Sex, Group, CageChange); out[]
}

#' Actogram (registry 3C.3): hourly movement per animal = 3600 x sum(Movement) / sum(observation_seconds) over the six
#' bins of each hour of the epoch, then the group mean per Sex x Group x cage change x hour.
pcs_actogram <- function(x10, a4) {
  x <- data.table::as.data.table(x10)[, hour := TimeIndex %/% 6L]
  h <- x[, .(hourly = 3600 * sum(Movement) / sum(observation_seconds),
             phase = if (all(Phase == "Active")) "Active" else if (all(Phase == "Inactive")) "Inactive" else "mixed"),
         by = .(AnimalNum, CageChange, hour)]
  h <- merge(h, data.table::as.data.table(a4)[, .(AnimalNum, Sex, Group)], by = "AnimalNum")
  out <- h[, c(list(phase = phase[1]), pcs_t_summary(hourly)), by = .(Sex, Group, CageChange, hour)]
  data.table::setorder(out, Sex, Group, CageChange, hour); out[]
}

#' The raster cages (registry 3C.4): per sex, in batch order then CC1 cage-episode ID, the first SIS cage whose CC1 episode
#' holds four tracked animals with at least one RES and one SUS animal.
pcs_pick_cages <- function(b1, order = PCS_RASTER_ORDER) {
  b <- data.table::as.data.table(b1)[CC == "CC1"]
  ep <- b[, .(n = .N, n_con = sum(Group == "CON"), n_res = sum(Group == "RES"), n_sus = sum(Group == "SUS"),
              Sex = Sex[1], Batch = Batch[1]), by = CageEpisodeID]
  data.table::rbindlist(lapply(names(order), function(sx) {
    e <- ep[Sex == sx & n == 4L & n_con == 0L & n_res >= 1L & n_sus >= 1L]
    e[, bo := match(Batch, order[[sx]])]
    data.table::setorder(e, bo, CageEpisodeID)
    if (!nrow(e)) stop("No raster cage for ", sx, call. = FALSE)
    e[1L, .(Sex, Batch, CageEpisodeID)]
  }))
}
pcs_cage_raster <- function(x1, b1, cages, a4, minutes = PCS_RASTER_MIN) {
  b <- data.table::as.data.table(b1)[CC == "CC1" & CageEpisodeID %in% cages$CageEpisodeID, .(AnimalNum, CageEpisodeID)]
  x <- data.table::as.data.table(x1)[CageChange == "CC1" & AnimalNum %in% b$AnimalNum & TimeIndex < minutes,
                                     .(AnimalNum, minute = TimeIndex, Movement)]
  out <- merge(merge(x, b, by = "AnimalNum"), data.table::as.data.table(a4)[, .(AnimalNum, Sex, Batch, Group, CombZ)], by = "AnimalNum")
  data.table::setcolorder(out, c("Sex", "Batch", "CageEpisodeID", "AnimalNum", "Group", "CombZ", "minute", "Movement"))
  data.table::setorder(out, Sex, CageEpisodeID, AnimalNum, minute); out[]
}

#' The registered Stage 29 tests (registry 3C.5), every value as stored (character), with the family of E0.
pcs_registered_tests <- function(P, C3, E0) {
  chr <- function(d) { d <- data.table::copy(data.table::as.data.table(d)); for (k in names(d)) data.table::set(d, j = k, value = as.character(d[[k]])); d }
  p <- chr(P); p[, source_table := "P_primary_results.csv"]
  c3 <- chr(C3)[estimand == "TR_by_sex"]; c3[, source_table := "C3_joint_tests.csv"]
  e0 <- chr(E0)
  fam <- data.table::rbindlist(lapply(seq_len(nrow(e0)), function(i)
    data.table::data.table(member = trimws(strsplit(e0$members[i], ";", fixed = TRUE)[[1]]), family_registry = e0$family_id[i],
                           family_method = e0$method[i], family_declared_m = e0$declared_m[i])))
  p[, member := paste(estimand, construct, sep = "|")]
  c3[, member := paste(estimand, construct, sex, sep = "|")]
  out <- data.table::rbindlist(list(p, c3), fill = TRUE)
  out <- merge(out, fam, by = "member", all.x = TRUE, sort = FALSE)
  data.table::setcolorder(out, c("source_table", "member", "family_registry", "family_method", "family_declared_m"))
  for (k in names(out)) data.table::set(out, i = which(is.na(out[[k]])), j = k, value = "")
  out[]
}

pcs_cohort_table <- function(a4) {
  a <- data.table::as.data.table(a4)
  out <- a[, .(n_animals = .N, n_rfid_tracked = sum(as.logical(rfid_tracked))), by = .(Batch, Sex, Group)]
  data.table::setorder(out, Batch, Sex, Group); out[]
}

# ---------------------------------------------------------------- gates
pcs_population_gates <- function(a4, a2, b1, x10, mv, n = PCS_N) {
  a4 <- data.table::as.data.table(a4); b1 <- data.table::as.data.table(b1); x10 <- data.table::as.data.table(x10)
  tr <- a4[as.logical(rfid_tracked) %in% TRUE]
  ids_b1 <- sort(unique(b1$AnimalNum)); ids_x <- sort(unique(x10$AnimalNum))
  lab <- unique(x10[, .(AnimalNum, Group, Sex, Batch)])
  lab <- merge(lab, a4[, .(AnimalNum, G = Group, S = Sex, Bt = Batch)], by = "AnimalNum", all.x = TRUE)
  ep <- x10[, .N, by = .(AnimalNum, CageChange)]; ep[, share := N / PCS_EPOCH_BINS[CageChange]]
  cond <- table(ifelse(tr$Group == "CON", "CON", "SIS"))
  bc <- merge(b1[, .(AnimalNum, CC, CombZ)], a4[, .(AnimalNum, CombZ_a4 = CombZ)], by = "AnimalNum")
  rbind(
    phc_gate("3-population", "A4: 117 animals, one row each, 111 RFID-tracked",
             nrow(a4) == n$a4 && !anyDuplicated(a4$AnimalNum) && nrow(tr) == n$tracked, paste(nrow(a4), nrow(tr))),
    phc_gate("3-population", "B1: the 111 tracked animals x 4 cage changes, one row each",
             identical(ids_b1, sort(tr$AnimalNum)) && nrow(b1) == 4L * n$tracked && !anyDuplicated(b1[, .(AnimalNum, CC)]), nrow(b1)),
    phc_gate("3-population", "Stage 01 (10 min) holds exactly the 111 tracked animals", identical(ids_x, sort(tr$AnimalNum)), length(ids_x)),
    phc_gate("3-population", "Stage 01 Group, Sex and Batch = A4 for every animal (one label set per animal)",
             !anyDuplicated(lab$AnimalNum) && all(lab$Group == lab$G & lab$Sex == lab$S & lab$Batch == lab$Bt, na.rm = FALSE),
             sum(!(lab$Group == lab$G & lab$Sex == lab$S & lab$Batch == lab$Bt), na.rm = TRUE)),
    phc_gate("3-population", "every animal has 72 of 72 first-active-phase bins (all Active) in each epoch",
             nrow(mv) == 4L * n$tracked && all(mv$n_night_bins == PCS_NIGHT_BINS) && all(mv$all_active),
             paste(range(mv$n_night_bins), collapse = "-")),
    phc_gate("3-population", "every animal has at least 95% of the 10-min bins of each epoch",
             nrow(ep) == 4L * n$tracked && all(ep$share >= PCS_MIN_EPOCH_SHARE), round(min(ep$share), 4)),
    phc_gate("3-population", "condition sizes: SIS 87, CON 24",
             identical(as.integer(cond[["SIS"]]), n$SIS) && identical(as.integer(cond[["CON"]]), n$CON), paste(names(cond), cond, collapse = " ")),
    phc_gate("4-reproduction", "B1 CombZ = A4 CombZ for every animal and cage change (1e-12)",
             nrow(bc) == nrow(b1) && isTRUE(all(abs(bc$CombZ - bc$CombZ_a4) <= PCS_TOL_COMBZ)), max(abs(bc$CombZ - bc$CombZ_a4))))
}
pcs_reproduction_gates <- function(mv, a2, b1, cc = PCS_CC, tol = PCS_TOL_REPRO, min_rho = PCS_MIN_RHO_B1) {
  m1 <- merge(data.table::as.data.table(mv)[CageChange == "CC1"], data.table::as.data.table(a2)[, .(AnimalNum, Movement_mean)], by = "AnimalNum")
  d <- max(abs(m1$movement - m1$Movement_mean))
  mb <- merge(data.table::as.data.table(mv), data.table::as.data.table(b1)[, .(AnimalNum, CageChange = CC, crossing_rate)],
              by = c("AnimalNum", "CageChange"))
  rr <- vapply(cc, function(k) pcs_spearman(mb[CageChange == k]$movement, mb[CageChange == k]$crossing_rate), 0)
  rbind(phc_gate("4-reproduction", "movement after CC1 = Stage 09 Movement_mean (A2) for every animal (1e-9)",
                 nrow(m1) == nrow(a2) && d <= tol, d),
        phc_gate("4-reproduction", "Spearman rho of the measure with B1 crossing_rate >= 0.98 at every cage change (recorded)",
                 all(is.finite(rr)) && all(rr >= min_rho), paste(names(rr), round(rr, 5), collapse = " ")))
}
pcs_raster_gates <- function(raster, cages, minutes = PCS_RASTER_MIN) {
  r <- data.table::as.data.table(raster)
  per <- r[, .(n = .N, mins = data.table::uniqueN(minute)), by = .(CageEpisodeID, AnimalNum)]
  pc <- per[, .N, by = CageEpisodeID]
  phc_gate("4-raster", "each chosen cage: four animals with 720 one-minute bins each",
           nrow(cages) == 2L && nrow(pc) == 2L && all(pc$N == 4L) && all(per$n == minutes & per$mins == minutes),
           paste(cages$CageEpisodeID, collapse = ","))
}
pcs_output_gates <- function(R, min_finite = PCS_BOOT$min_finite) {
  A <- R$association_by_cage_change; K <- R$association_contrasts; S <- R$rank_stability
  ord <- function(d) all(is.finite(d$ci_low) & is.finite(d$ci_high) & d$ci_low <= d$ci_high)
  rbind(phc_gate("6-outputs", "every rho in [-1, 1] (association and rank stability)",
                 all(is.finite(c(A$estimate, S$estimate))) && all(abs(c(A$estimate, S$estimate)) <= 1), ""),
        phc_gate("6-outputs", "every interval ordered", ord(A) && ord(K) && ord(S), ""),
        phc_gate("6-outputs", "at least 4900 finite draws per quantity", all(c(A$n_finite_draws, K$n_finite_draws, S$n_finite_draws) >= min_finite),
                 min(c(A$n_finite_draws, K$n_finite_draws, S$n_finite_draws))),
        phc_gate("6-outputs", "every P in (0, 1]", all(is.finite(K$p_boot_sign) & K$p_boot_sign > 0 & K$p_boot_sign <= 1), ""),
        phc_gate("6-outputs", "table sizes: 32 association rows, 6 contrasts, 12 rank-stability pairs",
                 nrow(A) == 32L && nrow(K) == 6L && nrow(S) == 12L, paste(nrow(A), nrow(K), nrow(S))))
}

# ---------------------------------------------------------------- compute
pcs_compute <- function(a4, a2, b1, P, C3, E0, x10, x1) {
  mv <- pcs_movement(x10)
  w <- pcs_wide(mv, a4)
  q0 <- pcs_quantities(w)
  M <- pcs_bootstrap(w)
  out <- pcs_association_tables(w, q0, M)
  series <- pcs_animal_series(w, b1)
  cages <- pcs_pick_cages(b1)
  c(out, list(animal_series = series, group_series = pcs_group_series(series), actogram = pcs_actogram(x10, a4),
              cage_raster = pcs_cage_raster(x1, b1, cages, a4), registered_tests = pcs_registered_tests(P, C3, E0),
              cohort_table = pcs_cohort_table(a4)),
    list(.mv = mv, .cages = cages))
}

# ---------------------------------------------------------------- write (run once)
pcs_blocking_entries <- function(out_root) {
  if (!dir.exists(out_root)) return(character())
  e <- list.files(out_root, all.files = TRUE, no.. = TRUE)
  e[grepl(PCS_REAL_OUT_PATTERN, e)]
}
pcs_write_run <- function(out_root, run_name, tables, audit, readme, .before_verify = NULL) {
  blk <- pcs_blocking_entries(out_root)
  if (length(blk)) stop("Refusing to write: an earlier REAL run or staging folder exists (registry: run once): ",
                        paste(file.path(out_root, blk), collapse = ", "), call. = FALSE)
  if (!setequal(names(tables), names(PCS_TABLE_FILES)) || !setequal(names(audit), names(PCS_AUDIT_FILES)))
    stop("Table / audit set differs from the declared set.", call. = FALSE)
  bd <- file.path(out_root, run_name); stg <- file.path(out_root, paste0(".tmp_", run_name))
  if (!dir.exists(out_root)) dir.create(out_root, recursive = TRUE)
  dir.create(file.path(stg, "tables"), recursive = TRUE); dir.create(file.path(stg, "audit"))
  for (k in names(PCS_TABLE_FILES)) s30fb_write_csv(phc_no_dquote(tables[[k]]), file.path(stg, PCS_TABLE_FILES[[k]]))
  for (k in names(PCS_AUDIT_FILES)) s30fb_write_csv(phc_no_dquote(audit[[k]]), file.path(stg, PCS_AUDIT_FILES[[k]]))
  con <- file(file.path(stg, PCS_README), open = "wb"); writeLines(enc2utf8(readme), con, useBytes = TRUE); close(con)
  rel <- sort(c(unname(PCS_TABLE_FILES), unname(PCS_AUDIT_FILES), PCS_README))
  man <- data.table::data.table(file = rel, bytes = as.numeric(file.size(file.path(stg, rel))),
                                sha256 = vapply(file.path(stg, rel), s30fb_sha, "", USE.NAMES = FALSE))
  s30fb_write_csv(man, file.path(stg, PCS_MANIFEST_FILE))
  if (dir.exists(bd)) stop("Run folder appeared during the write: ", bd, call. = FALSE)
  if (!file.rename(stg, bd)) stop("Could not rename ", stg, " to ", bd, call. = FALSE)
  Sys.chmod(list.files(bd, recursive = TRUE, full.names = TRUE), mode = "0444")
  if (is.function(.before_verify)) .before_verify(bd)
  post <- pcs_verify_written(bd, man)
  if (!all(post$passed)) stop("Post-write verification failed (folder left for inspection): ", paste(post$gate[!post$passed], collapse = "; "), call. = FALSE)
  list(dir = bd, manifest = man, manifest_sha256 = s30fb_sha(file.path(bd, PCS_MANIFEST_FILE)), post_gates = post)
}
pcs_verify_written <- function(bd, manifest) {
  m <- data.table::as.data.table(manifest); mf <- file.path(bd, PCS_MANIFEST_FILE)
  back <- if (file.exists(mf)) data.table::fread(mf, colClasses = "character") else data.table::data.table(file = character(), sha256 = character())
  chk <- s30fb_manifest_check(bd, m); extra <- setdiff(s30fb_files_on_disk(bd), c(m$file, PCS_MANIFEST_FILE))
  fl <- list.files(bd, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  rbind(phc_gate("5-write", "output_manifest read back = the manifest written", identical(back$file, m$file) && identical(back$sha256, m$sha256), mf),
        phc_gate("5-write", "every file = output_manifest (bytes, SHA-256); nothing else in the folder", nrow(chk) > 0L && all(chk$ok) && !length(extra),
                 paste(c(chk$file[!chk$ok], extra), collapse = ",")),
        phc_gate("5-write", "every written file is read-only", length(fl) > 0L && all(file.access(fl, 2L) != 0L), bd))
}
