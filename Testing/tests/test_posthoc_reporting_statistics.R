# Contract test for the post hoc reporting-statistics helpers (Functions/posthoc_reporting_statistics.R; registry v1.4).
#
# Synthetic data in memory / tempdir() only: nothing here reads project data, the S: registry, a bundle or any S: path,
# and no Analysis/ runner is sourced or executed (the runner is only read as text / parsed).
# Checks:
#   1. static: the runner parses its one mode (--real) before any read and requires the commit7 opt-in; the helper holds no
#      S: path; the copied Stage 09 functions have the bodies of Analysis/09_early_prediction_model_ladder.R;
#   2. run name v1.4_<commit7>;
#   3. t / df reproduce cor.test and lm P exactly on synthetic data; the output gates pass, and fail when a stored P is changed;
#   3b. (v1.4) the ladder increments are the differences of the models' own LOAO and per-repeat R2; the bin-free agreement is the
#       Spearman rho per cage change; the v1.4 gates pass on consistent tables and fail when a stored value is changed;
#   4. writer: manifest, read-only files, refusal of a second run.
# Plain Rscript, fail()/check()/ok(), no testthat. Run from the repo root:  Rscript Testing/tests/test_posthoc_reporting_statistics.R

suppressPackageStartupMessages({ library(data.table); library(dplyr); library(purrr); library(tibble) })
source("Analysis/_pipeline_setup.R")
source_mmm_helper("stage30_figure_bundle.R"); source_mmm_helper("posthoc_con_contrasts.R"); source_mmm_helper("posthoc_prediction_ladder.R")
source_mmm_helper("posthoc_reporting_statistics.R")

fail  <- function(msg) stop("FAIL: ", msg, call. = FALSE)
check <- function(cond, msg) if (!isTRUE(cond)) fail(msg) else invisible(TRUE)
ok    <- function(msg) cat("  ok  ", msg, "\n")
TMP <- file.path(normalizePath(tempdir(), winslash = "/"), "prs")
wipe <- function(p) { if (dir.exists(p)) Sys.chmod(list.files(p, recursive = TRUE, full.names = TRUE, all.files = TRUE), mode = "0666"); unlink(p, recursive = TRUE, force = TRUE) }
wipe(TMP); dir.create(TMP)

# ---------------------------------------------------------------- 1. static checks
HELPER <- file.path(MMM_REPO_ROOT, "Functions", "posthoc_reporting_statistics.R")
RUNNER <- file.path(MMM_REPO_ROOT, "Analysis", "29d_posthoc_reporting_statistics.R")
S09 <- file.path(MMM_REPO_ROOT, "Analysis", "09_early_prediction_model_ladder.R")
code_only <- function(f) { x <- readLines(f, warn = FALSE); x[!grepl("^\\s*#", x)] }
invisible(parse(file = RUNNER, keep.source = FALSE)); invisible(parse(file = HELPER, keep.source = FALSE))
rl <- code_only(RUNNER); hl <- code_only(HELPER)
first_read <- min(grep("\\b(fread|readRDS|readLines|s30fb_sha|s30fb_verify_[a-z0-9_]+|phc_registry_gates|mmm_project_root)\\(", rl))
check(min(grep("prs_parse_mode\\(", rl)) < first_read, "the runner parses its mode before reading anything")
check(any(grepl("PRS_OPTIN_ENV", rl)) && any(grepl("identical\\(OPTIN, substr\\(commit, 1, 7\\)\\)", rl)), "the runner requires the commit7 opt-in")
check(!any(grepl("[A-Za-z]:/|Lab_Member", hl)), "the helper holds no S: or drive path")
ok("runner mode and opt-in; no path in the helper")
body_txt <- function(fun) gsub("\\s+", " ", paste(deparse(body(fun)), collapse = " "))
e <- new.env(); x <- parse(file = S09, keep.source = FALSE)
for (ex in x) if (is.call(ex) && identical(ex[[1]], as.name("<-")) && as.character(ex[[2]]) %in% c("safe_cor", "bootstrap_correlation_ci")) eval(ex, e)
check(identical(body_txt(e$safe_cor), body_txt(prs_safe_cor)), "prs_safe_cor has the body of Stage 09's safe_cor")
b09 <- gsub("tibble\\(", "tibble::tibble(", gsub("safe_cor\\(", "prs_safe_cor(", gsub("filter\\(", "dplyr::filter(", body_txt(e$bootstrap_correlation_ci))))
check(identical(b09, body_txt(prs_bootstrap_correlation_ci)), "prs_bootstrap_correlation_ci has the body of Stage 09's bootstrap_correlation_ci (names qualified only)")
ok("the Stage 09 functions are copied unchanged")

# ---------------------------------------------------------------- 2. run name
check(identical(prs_run_name(strrep("a", 40)), "v1.4_aaaaaaa"), "run name v1.4_<commit7>")
check(inherits(try(prs_parse_mode(character()), silent = TRUE), "try-error"), "no mode other than --real")
ok("run name and mode")

# ---------------------------------------------------------------- 3. statistics on synthetic data
set.seed(1); n_f <- 58L; n_m <- 53L
mli <- data.table(AnimalNum = sprintf("A%03d", seq_len(n_f + n_m)), Sex = rep(c("Female", "Male"), c(n_f, n_m)))
for (f in PRS_FEATURES) mli[[f]] <- rnorm(nrow(mli))
mli$outcome <- -0.4 * mli$Movement_mean + rnorm(nrow(mli))
sp <- function(d, f) suppressWarnings(cor.test(d[[f]], d$outcome, method = "spearman", exact = FALSE))
c2a <- rbindlist(lapply(PRS_FEATURES, function(f) { ct <- sp(mli, f); r <- prs_bootstrap_correlation_ci(as.data.frame(mli), f)
  data.table(source = "stage09", model_id = "stage09_association", construct = f, estimate = unname(ct$estimate), se = NA_real_, n = nrow(mli),
             p_raw = ct$p.value, ci_low = r$ci_low, ci_high = r$ci_high) }))
lmx <- lapply(PRS_FEATURES, function(f) { d <- data.frame(y = mli$outcome, x = mli[[f]], Sex = factor(mli$Sex)); summary(lm(y ~ x * Sex, d))$coefficients["x:SexMale", ] })
c2x <- data.table(source = "stage09", model_id = "stage09_feature_x_sex", construct = PRS_FEATURES, estimate = vapply(lmx, `[[`, 0, 1), se = vapply(lmx, `[[`, 0, 2),
                  n = nrow(mli), p_raw = NA_real_, ci_low = NA_real_, ci_high = NA_real_)
c2 <- rbind(c2a, c2x)
em <- data.table(family_id = "PR3", member = paste0("feature_x_Sex|", PRS_FEATURES), p_raw = vapply(lmx, `[[`, 0, 4))
rr <- data.table(block = "stage09_batch_adjusted", feature = PRS_FEATURES, estimate = c(-0.3, -0.2, -2), se = c(0.12, 0.1, 1), df = 103, n = nrow(mli))
rr$p_raw <- 2 * pt(-abs(rr$estimate / rr$se), rr$df)
bys <- rbindlist(lapply(c("Female", "Male"), function(s) rbindlist(lapply(PRS_FEATURES, function(f) { d <- mli[Sex == s]; ct <- sp(d, f)
  data.table(Sex = s, feature = f, n = nrow(d), spearman_rho = unname(ct$estimate), spearman_p = ct$p.value) }))))
R <- prs_compute(c2, em, rr, bys, mli)
check(nrow(R$test_statistics) == 15L && nrow(R$spearman_by_sex_ci) == 6L, "15 test-statistic rows and 6 intervals")
check(max(abs(R$test_statistics$p_recomputed - R$test_statistics$p_stored)) <= PRS_TOL, "P from (t, df) = cor.test / lm P")
G <- prs_output_gates(R, c2, mli, bys); check(all(G$passed), "output gates pass on consistent synthetic data")
check(all(prs_population_gates(mli)$passed), "population gates pass (111 animals, 58 / 53)")
em_bad <- copy(em); em_bad$p_raw[1] <- em_bad$p_raw[1] * 1.01
Rb <- prs_compute(c2, em_bad, rr, bys, mli); check(!all(prs_output_gates(Rb, c2, mli, bys)$passed), "a changed stored P fails the gate")
c2_bad <- copy(c2); c2_bad[model_id == "stage09_association", ci_low := ci_low + 1e-6]
check(!all(prs_output_gates(R, c2_bad, mli, bys)$passed), "an interval that does not reproduce fails the gate")
ok("statistics and gates")

# ---------------------------------------------------------------- 3b. v1.4 items on synthetic data
md <- as.data.frame(copy(mli)); md$Group <- rep(c("CON", "RES", "SUS"), length.out = nrow(md)); md$BinLevel <- "10min"; md$ProximityInput <- "synthetic"
md$rest_like_posinact40 <- -md$Movement_mean + rnorm(nrow(md), sd = 0.3); md$rest_like_posinact40[c(3, 40)] <- NA
L <- prs_ladder_increments(md, cv = list(k = 5L, repeats = 20L, seed = 521L))
lr <- setNames(L$registered$loao_r2, L$registered$model_id)
check(nrow(L$increments) == 3L && setequal(L$increments$model_id, PRS_INCREMENT_MODELS) && all(L$increments$compared_with == "movement_mean"), "three increments over movement_mean")
check(max(abs(L$increments$delta_loao_r2 - (lr[L$increments$model_id] - lr[["movement_mean"]]))) <= PRS_TOL, "LOAO increment = difference of the two LOAO R2")
check(all(L$increments$delta_cv_q025 <= L$increments$delta_cv_mean & L$increments$delta_cv_mean <= L$increments$delta_cv_q975), "the repeated-CV increment lies in its range")
p1 <- ppl_loo_lm_predict(md, PPL_REGISTERED[["movement_mean"]], "movement_mean", collect_coefficients = FALSE)$predictions
check(abs(ppl_prediction_metrics(p1$observed, p1$predicted)$cv_r2_vs_mean - lr[["movement_mean"]]) <= PRS_TOL, "the LOAO R2 is 29e's")
ser <- rbindlist(lapply(PRS_CAGE_CHANGES, function(cc) data.table(AnimalNum = mli$AnimalNum, CageChange = cc, movement = rnorm(111))))
ser$crossing_rate_b1 <- ser$movement * 6 + rnorm(nrow(ser), sd = 0.05)
B <- prs_binfree_agreement(ser)
check(nrow(B) == 4L && all(B$n == 111L), "one agreement row per cage change, 111 animals")
check(max(abs(B$spearman_rho - vapply(PRS_CAGE_CHANGES, function(cc) cor(ser[CageChange == cc]$movement, ser[CageChange == cc]$crossing_rate_b1, method = "spearman"), 0))) <= PRS_TOL,
      "agreement = Spearman rho per cage change")
reg <- copy(L$registered); bey <- copy(L$check); bey$model_id <- PRS_INCREMENT_CHECK
g29f <- data.table(stage = "4-reproduction", gate = PRS_29F$gate_name, passed = TRUE, hard = TRUE,
                   detail = paste(PRS_CAGE_CHANGES, sprintf("%.5f", round(B$spearman_rho, 5)), collapse = " "))
G4 <- prs_v14_gates(L, reg, bey, B, ser, g29f, R, R$test_statistics, R$spearman_by_sex_ci)
check(all(G4$passed), "v1.4 gates pass on consistent tables")
reg_bad <- copy(reg); reg_bad$cv_r2_q975[2] <- reg_bad$cv_r2_q975[2] + 1e-9
check(!all(prs_v14_gates(L, reg_bad, bey, B, ser, g29f, R, R$test_statistics, R$spearman_by_sex_ci)$passed), "a stored registered R2 that does not reproduce fails")
bey_bad <- copy(bey); bey_bad$delta_cv_mean <- bey_bad$delta_cv_mean + 1e-9
check(!all(prs_v14_gates(L, reg, bey_bad, B, ser, g29f, R, R$test_statistics, R$spearman_by_sex_ci)$passed), "a stored increment that does not reproduce fails")
g_bad <- copy(g29f); g_bad$detail <- sub("CC2 [0-9.]+", "CC2 0.12345", g_bad$detail)
check(!all(prs_v14_gates(L, reg, bey, B, ser, g_bad, R, R$test_statistics, R$spearman_by_sex_ci)$passed), "a recorded rho that differs fails")
ts_bad <- copy(R$test_statistics); ts_bad$t[1] <- ts_bad$t[1] + 1e-9
check(!all(prs_v14_gates(L, reg, bey, B, ser, g29f, R, ts_bad, R$spearman_by_sex_ci)$passed), "items 1-4 that differ from the v1.3 tables fail")
ok("v1.4 items and gates")

# ---------------------------------------------------------------- 4. writer
aud <- list(gates = G, inputs = data.table(input = "x", bytes = 1, sha256 = "y", role = "z"), run = data.table(mode = "TEST"))
dir.create(file.path(TMP, "v1.0_6c87c58"), recursive = TRUE); dir.create(file.path(TMP, "v1.1_68a2879"), recursive = TRUE); dir.create(file.path(TMP, "v1.2_9b7298b"), recursive = TRUE); dir.create(file.path(TMP, "v1.3_2a55a3d"), recursive = TRUE)  # the v1.0 to v1.2 runs do not block v1.3
TB <- list(test_statistics = R$test_statistics, spearman_by_sex_ci = R$spearman_by_sex_ci, ladder_increments = L$increments, binfree_agreement = B)
W <- prs_write_run(TMP, "v1.4_aaaaaaa", TB, aud, "readme")
check(all(W$post_gates$passed), "post-write verification passes")
check(all(file.access(list.files(W$dir, recursive = TRUE, full.names = TRUE), 2L) != 0L), "files are read-only")
check(inherits(try(prs_write_run(TMP, "v1.4_bbbbbbb", TB, aud, "readme"), silent = TRUE), "try-error"),
      "a second run is refused")
ok("writer")
wipe(TMP)
cat("test_posthoc_reporting_statistics: all checks passed\n")
