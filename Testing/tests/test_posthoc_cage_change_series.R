# Contract test for the post hoc cage-change series helpers (Functions/posthoc_cage_change_series.R; registry v1.2).
#
# Synthetic data in memory / tempdir() only: nothing here reads project data, the S: registry, a bundle or any S: path,
# and no Analysis/ runner is sourced or executed (the runner is only read as text / parsed).
# Checks:
#   1. static: the runner parses its one mode (--real) before any read and requires the commit7 opt-in; the helper holds no
#      S: path;
#   2. run name v1.2_<commit7>;
#   3. the measure (mean of the 72 first-night bins), the two levels of rho, the contrasts and rank stability equal direct
#      computations; the bootstrap is reproducible from its seed, keeps every Batch x Condition stratum size, and its
#      intervals and sign P follow the stated rules; the raster cage rule; the registered-test quotation; population gates
#      pass on consistent data and fail on a label mismatch; output gates;
#   4. writer: manifest, read-only files, refusal of a second run.
# Plain Rscript, fail()/check()/ok(), no testthat. Run from the repo root:  Rscript Testing/tests/test_posthoc_cage_change_series.R

suppressPackageStartupMessages({ library(data.table); library(dplyr); library(purrr); library(tibble) })
source("Analysis/_pipeline_setup.R")
source_mmm_helper("stage30_figure_bundle.R"); source_mmm_helper("posthoc_con_contrasts.R"); source_mmm_helper("posthoc_cage_change_series.R")

fail  <- function(msg) stop("FAIL: ", msg, call. = FALSE)
check <- function(cond, msg) if (!isTRUE(cond)) fail(msg) else invisible(TRUE)
ok    <- function(msg) cat("  ok  ", msg, "\n")
TMP <- file.path(normalizePath(tempdir(), winslash = "/"), "pcs")
wipe <- function(p) { if (dir.exists(p)) Sys.chmod(list.files(p, recursive = TRUE, full.names = TRUE, all.files = TRUE), mode = "0666"); unlink(p, recursive = TRUE, force = TRUE) }
wipe(TMP); dir.create(TMP)

# ---------------------------------------------------------------- 1. static checks
HELPER <- file.path(MMM_REPO_ROOT, "Functions", "posthoc_cage_change_series.R")
RUNNER <- file.path(MMM_REPO_ROOT, "Analysis", "29f_posthoc_cage_change_series.R")
code_only <- function(f) { x <- readLines(f, warn = FALSE); x[!grepl("^\\s*#", x)] }
invisible(parse(file = RUNNER, keep.source = FALSE)); invisible(parse(file = HELPER, keep.source = FALSE))
rl <- code_only(RUNNER); hl <- code_only(HELPER)
first_read <- min(grep("\\b(fread|readRDS|readLines|s30fb_sha|s30fb_verify_[a-z0-9_]+|phc_registry_gates|mmm_project_root)\\(", rl))
check(min(grep("pcs_parse_mode\\(", rl)) < first_read, "the runner parses its mode before reading anything")
check(any(grepl("PCS_OPTIN_ENV", rl)) && any(grepl("identical\\(OPTIN, substr\\(commit, 1, 7\\)\\)", rl)), "the runner requires the commit7 opt-in")
check(!any(grepl("[A-Za-z]:/|Lab_Member", hl)), "the helper holds no S: or drive path")
check(inherits(try(pcs_parse_mode(character()), silent = TRUE), "try-error") && inherits(try(pcs_parse_mode("--dry-run"), silent = TRUE), "try-error") &&
        identical(pcs_parse_mode("--real"), "REAL"), "the only mode is --real")
ok("runner mode and opt-in; no path in the helper")

# ---------------------------------------------------------------- 2. run name
check(identical(pcs_run_name(strrep("a", 40)), "v1.2_aaaaaaa"), "run name v1.2_<commit7>")
check(inherits(try(pcs_run_name("abc"), silent = TRUE), "try-error"), "a short hash is refused")
ok("run name")

# ---------------------------------------------------------------- 3. synthetic data
set.seed(7)
batches <- data.table(Batch = c("B1", "B2", "B3", "B4"), Sex = c("Male", "Male", "Female", "Female"))
a4 <- rbindlist(lapply(seq_len(nrow(batches)), function(i) {
  g <- c(rep("CON", 4), rep(c("RES", "SUS"), 4))
  data.table(AnimalNum = sprintf("%s_%02d", batches$Batch[i], seq_along(g)), Sex = batches$Sex[i], Batch = batches$Batch[i], Group = g,
             CombZ = rnorm(length(g)), rfid_tracked = TRUE) }))
a4 <- rbind(a4, data.table(AnimalNum = "B1_99", Sex = "Male", Batch = "B1", Group = "RES", CombZ = 0.3, rfid_tracked = FALSE))   # untracked
tr <- a4[rfid_tracked == TRUE]
# cages at CC1: per batch, 2 CON-free cages of 4 SIS animals and one CON cage
b1 <- rbindlist(lapply(PCS_CC, function(k) {
  d <- copy(tr)[, CC := k]
  d[, cage := ifelse(Group == "CON", "sys.9", ifelse(cumsum(Group != "CON") <= 4L, "sys.1", "sys.2")), by = Batch]   # 2 RES + 2 SUS each
  d[, CageEpisodeID := paste(Batch, cage, k, sep = "|")]
  d[, crossing_rate := 0]; d[, n_tracked_mates := 3L]
  d[, .(AnimalNum, Sex, Batch, Group, CC, CageEpisodeID, crossing_rate, n_tracked_mates, CombZ)] }))
x10 <- rbindlist(lapply(PCS_CC, function(k) {
  nb <- PCS_EPOCH_BINS[[k]]
  rbindlist(lapply(seq_len(nrow(tr)), function(i)
    data.table(AnimalNum = tr$AnimalNum[i], Batch = tr$Batch[i], CageChange = k, Group = tr$Group[i], Sex = tr$Sex[i],
               Phase = ifelse((seq_len(nb) - 1L) %% 144L < 72L, "Active", "Inactive"), TimeIndex = seq_len(nb) - 1L,
               Movement = rpois(nb, 3 + i %% 5), observation_seconds = 600))) }))
mv <- pcs_movement(x10)
b1 <- merge(b1[, !"crossing_rate"], mv[, .(AnimalNum, CC = CageChange, crossing_rate = movement * 6)], by = c("AnimalNum", "CC"))
a2 <- mv[CageChange == "CC1", .(AnimalNum, Movement_mean = movement)]
x1 <- rbindlist(lapply(seq_len(nrow(tr)), function(i) data.table(AnimalNum = tr$AnimalNum[i], CageChange = "CC1", TimeIndex = 0:(PCS_RASTER_MIN - 1L),
                                                                  Movement = rpois(PCS_RASTER_MIN, 1))))

# the measure
m_dir <- x10[CageChange == "CC2" & TimeIndex < 72, mean(Movement), by = AnimalNum]
check(isTRUE(all.equal(mv[CageChange == "CC2"][order(AnimalNum)]$movement, m_dir[order(AnimalNum)]$V1)) && all(mv$n_night_bins == 72L) && all(mv$all_active),
      "movement = mean of the 72 first-night bins")
w <- pcs_wide(mv, tr)
q0 <- pcs_quantities(w)
s <- w[Condition == "SIS"]
check(isTRUE(all.equal(q0[["rho|SIS|CC3|all"]], cor(s$mv_CC3, s$CombZ, method = "spearman"))), "rho at level all = cor(spearman)")
cz <- function(v, g) v - ave(v, g)
check(isTRUE(all.equal(q0[["rho|SIS|CC1|within_batch"]], cor(cz(s$mv_CC1, s$Batch), cz(s$CombZ, s$Batch), method = "spearman"))),
      "rho within batch = spearman of batch-centred values")
sm <- s[Sex == "Female"]
check(isTRUE(all.equal(q0[["rho_sex|SIS|CC1|Female"]], cor(sm$mv_CC1, sm$CombZ, method = "spearman"))), "rho by sex")
r <- function(cd, k, lv = "all") q0[[paste("rho", cd, k, lv, sep = "|")]]
check(isTRUE(all.equal(q0[["K|sis_cc1_minus_later|all"]], r("SIS", "CC1") - mean(c(r("SIS", "CC2"), r("SIS", "CC3"), r("SIS", "CC4"))))) &&
        isTRUE(all.equal(q0[["K|cc1_sis_minus_con|within_batch"]], r("SIS", "CC1", "within_batch") - r("CON", "CC1", "within_batch"))),
      "contrasts = their definitions")
cc_ <- w[Condition == "CON"]
check(isTRUE(all.equal(q0[["stab|CON|CC2_CC4"]], cor(cc_$mv_CC2, cc_$mv_CC4, method = "spearman"))), "rank stability")
check(length(q0) == 50L, "50 quantities (16 rho, 16 rho by sex, 6 contrasts, 12 rank-stability pairs)")
ok("measure, rho at both levels, contrasts, rank stability")

# bootstrap: reproducible, strata kept
M1 <- pcs_bootstrap(w, B = 40L, seed = 11L); M2 <- pcs_bootstrap(w, B = 40L, seed = 11L); M3 <- pcs_bootstrap(w, B = 40L, seed = 12L)
check(identical(M1, M2) && !identical(M1, M3), "bootstrap reproducible from its seed")
key <- paste(w$Batch, w$Condition, sep = "|"); st <- split(seq_len(nrow(w)), key); st <- st[sort(names(st))]
set.seed(11L); idx <- unlist(lapply(st, function(z) z[sample.int(length(z), length(z), replace = TRUE)]), use.names = FALSE)
check(identical(c(table(key[idx])), c(table(key))), "every Batch x Condition stratum keeps its size")
check(isTRUE(all.equal(M1[1, ], pcs_quantities(w[idx])[colnames(M1)])), "draw 1 = the quantities of the first resample")
d <- c(-0.2, -0.1, 0.05, 0.3, NA)
check(isTRUE(all.equal(pcs_ci(d), unname(quantile(c(-0.2, -0.1, 0.05, 0.3), c(.025, .975))))) && isTRUE(all.equal(pcs_sign_p(d), 1)) &&
        isTRUE(all.equal(pcs_sign_p(c(1, 2, 3, 4)), 0.25)), "interval and sign P rules (floor 1 / finite draws)")
T <- pcs_association_tables(w, q0, M1)
check(nrow(T$association_by_cage_change) == 32L && nrow(T$association_contrasts) == 6L && nrow(T$rank_stability) == 12L, "table sizes")
check(identical(T$association_by_cage_change[quantity_id == "rho|CON|CC1|all"]$n_animals, 16L), "n per condition")
og <- pcs_output_gates(T, min_finite = 30L)
check(all(og$passed), "output gates pass")
T2 <- T; T2$association_contrasts <- copy(T$association_contrasts)[1L, ci_low := ci_high + 1]
check(!all(pcs_output_gates(T2, min_finite = 30L)$passed), "an unordered interval fails the output gates")
ok("bootstrap and its tables")

# display tables
series <- pcs_animal_series(w, b1)
check(nrow(series) == 4L * nrow(tr) && all(c("movement", "crossing_rate_b1", "CageEpisodeID") %in% names(series)), "animal series")
gs <- pcs_group_series(series)
g1 <- series[Sex == "Male" & Group == "RES" & CageChange == "CC2"]$movement
check(isTRUE(all.equal(gs[Sex == "Male" & Group == "RES" & CageChange == "CC2"]$mean, mean(g1))) &&
        isTRUE(all.equal(gs[Sex == "Male" & Group == "RES" & CageChange == "CC2"]$ci_high, mean(g1) + qt(.975, length(g1) - 1) * sd(g1) / sqrt(length(g1)))),
      "group series mean and t interval")
ac <- pcs_actogram(x10, tr)
check(all(ac[CageChange == "CC1"]$hour %in% 0:83) && max(ac[CageChange == "CC4"]$hour) == 35L && all(ac$phase %in% c("Active", "Inactive")),
      "actogram hours and phases")
cages <- pcs_pick_cages(b1)
check(identical(cages$CageEpisodeID, c("B3|sys.1|CC1", "B1|sys.1|CC1")), "raster cages: first qualifying SIS cage per sex in batch order")
ras <- pcs_cage_raster(x1, b1, cages, tr)
check(all(pcs_raster_gates(ras, cages)$passed), "raster gate")
P <- data.table(construct = c("crossing_rate", "crossing_rate"), estimand = c("Q1", "Q2b"), p_raw = c("0.2", "0.9"), p_holm = c("0.4", "1"))
C3 <- data.table(model_id = c("x", "y", "z"), estimand = c("Q2b", "TR_by_sex", "TR_by_sex"), construct = "crossing_rate", sex = c("", "Female", "Male"), p_raw = c("0.9", "0.46", "0.75"))
E0 <- data.table(family_id = c("P-CC1", "P-TR", "FU-TR|crossing_rate"), method = "holm", declared_m = "2",
                 members = c("Q1|crossing_rate; Q1|shared_zone_use", "Q2b|crossing_rate; Q2b|shared_zone_use", "TR_by_sex|crossing_rate|Female; TR_by_sex|crossing_rate|Male"))
rt <- pcs_registered_tests(P, C3, E0)
check(nrow(rt) == 4L && identical(sort(rt$family_registry), sort(c("P-CC1", "P-TR", "FU-TR|crossing_rate", "FU-TR|crossing_rate"))) &&
        identical(rt[member == "TR_by_sex|crossing_rate|Male"]$p_raw, "0.75"), "registered tests quoted with their family")
ct <- pcs_cohort_table(a4)
check(identical(ct[Batch == "B1" & Group == "RES"]$n_animals, 5L) && identical(ct[Batch == "B1" & Group == "RES"]$n_rfid_tracked, 4L), "cohort table counts")
ok("display tables")

# population gates
nn <- list(a4 = nrow(a4), tracked = nrow(tr), SIS = sum(tr$Group != "CON"), CON = sum(tr$Group == "CON"))
pg <- pcs_population_gates(a4, a2, b1, x10, mv, n = nn)
check(all(pg$passed), "population gates pass on consistent data")
x10b <- copy(x10); x10b[AnimalNum == tr$AnimalNum[1], Group := "SUS"]
check(!all(pcs_population_gates(a4, a2, b1, x10b, mv, n = nn)$passed), "a Stage 01 label that differs from A4 fails")
rg <- pcs_reproduction_gates(mv, a2, b1)
check(all(rg$passed), "reproduction gates pass")
a2b <- copy(a2); a2b[1L, Movement_mean := Movement_mean + 1e-6]
check(!all(pcs_reproduction_gates(mv, a2b, b1)$passed), "a Movement_mean off by 1e-6 fails")
ok("population and reproduction gates")

# ---------------------------------------------------------------- 4. writer
tabs <- c(T, list(animal_series = series, group_series = gs, actogram = ac, cage_raster = ras, registered_tests = rt, cohort_table = ct))
aud <- list(gates = rbind(pg, rg), inputs = data.table(input = "x", bytes = 1, sha256 = "0", role = "test"), run = data.table(mode = "TEST"))
OUT <- file.path(TMP, "stage")
dir.create(file.path(OUT, "v1.0_ff01791"), recursive = TRUE); dir.create(file.path(OUT, "v1.1_9b7298b"), recursive = TRUE)  # the v1.0 and v1.1 runs do not block v1.2
Wr <- pcs_write_run(OUT, "v1.2_aaaaaaa", tabs[names(PCS_TABLE_FILES)], aud, c("test"))
check(all(Wr$post_gates$passed) && file.exists(file.path(OUT, "v1.2_aaaaaaa", PCS_MANIFEST_FILE)), "written, verified, manifest present")
check(inherits(try(pcs_write_run(OUT, "v1.2_bbbbbbb", tabs[names(PCS_TABLE_FILES)], aud, c("test")), silent = TRUE), "try-error"), "a second run is refused")
ok("writer")
wipe(TMP)
cat("All post hoc cage-change series checks passed.\n")
