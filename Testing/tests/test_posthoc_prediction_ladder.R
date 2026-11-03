# Contract test for the post hoc prediction-ladder helpers (Functions/posthoc_prediction_ladder.R; registry v1.2).
#
# Synthetic data in memory / tempdir() only: nothing here reads project data, the S: registry, a bundle or any S: path,
# and no Analysis/ runner is sourced or executed (the runner is only read as text / parsed).
# Checks:
#   1. static: the runner parses its one mode (--real) before any read and requires the commit7 opt-in; the helper holds no
#      S: path; every copied Stage 09 function has the body of Analysis/09_early_prediction_model_ladder.R (ppl_ prefix);
#   2. run name v1.2_<commit7>;
#   3. the matrix form of LOAO equals the copied loop on synthetic data with missing predictor values, and reproduces a
#      null stream drawn with the loop (full and within-sex shuffles); the output gates pass, and fail when a stored value
#      is changed; Freedman-Lane and BH bookkeeping;
#   4. writer: manifest, read-only files, refusal of a second run.
# Plain Rscript, fail()/check()/ok(), no testthat. Run from the repo root:  Rscript Testing/tests/test_posthoc_prediction_ladder.R

suppressPackageStartupMessages({ library(data.table); library(dplyr); library(purrr); library(tibble) })
source("Analysis/_pipeline_setup.R")
source_mmm_helper("stage30_figure_bundle.R"); source_mmm_helper("posthoc_con_contrasts.R"); source_mmm_helper("posthoc_prediction_ladder.R")

fail  <- function(msg) stop("FAIL: ", msg, call. = FALSE)
check <- function(cond, msg) if (!isTRUE(cond)) fail(msg) else invisible(TRUE)
ok    <- function(msg) cat("  ok  ", msg, "\n")
TMP <- file.path(normalizePath(tempdir(), winslash = "/"), "ppl")
wipe <- function(p) { if (dir.exists(p)) Sys.chmod(list.files(p, recursive = TRUE, full.names = TRUE, all.files = TRUE), mode = "0666"); unlink(p, recursive = TRUE, force = TRUE) }
wipe(TMP); dir.create(TMP)

# ---------------------------------------------------------------- 1. static checks
HELPER <- file.path(MMM_REPO_ROOT, "Functions", "posthoc_prediction_ladder.R")
RUNNER <- file.path(MMM_REPO_ROOT, "Analysis", "29e_posthoc_prediction_ladder.R")
S09 <- file.path(MMM_REPO_ROOT, "Analysis", "09_early_prediction_model_ladder.R")
code_only <- function(f) { x <- readLines(f, warn = FALSE); x[!grepl("^\\s*#", x)] }
invisible(parse(file = RUNNER, keep.source = FALSE)); invisible(parse(file = HELPER, keep.source = FALSE))
rl <- code_only(RUNNER); hl <- code_only(HELPER)
first_read <- min(grep("\\b(fread|readRDS|readLines|s30fb_sha|s30fb_verify_[a-z0-9_]+|phc_registry_gates|mmm_project_root)\\(", rl))
check(min(grep("ppl_parse_mode\\(", rl)) < first_read, "the runner parses its mode before reading anything")
check(any(grepl("PPL_OPTIN_ENV", rl)) && any(grepl("identical\\(OPTIN, substr\\(commit, 1, 7\\)\\)", rl)), "the runner requires the commit7 opt-in")
check(!any(grepl("[A-Za-z]:/|Lab_Member", hl)), "the helper holds no S: or drive path")
ok("runner mode and opt-in; no path in the helper")

COPIED <- c("safe_cor", "impute_numeric_from_training", "prediction_metrics", "make_formula", "sanitize_model_predictors", "loo_lm_predict",
            "broom_like_coef", "make_grouped_folds", "assert_grouped_fold_invariants", "assert_repeated_cv_prediction_invariants",
            "kfold_lm_predict", "summarise_repeated_cv")
body_txt <- function(fun) gsub("\\s+", " ", paste(deparse(body(fun)), collapse = " "))
e <- new.env(); x <- parse(file = S09, keep.source = FALSE)
for (ex in x) if (is.call(ex) && identical(ex[[1]], as.name("<-")) && is.name(ex[[2]]) && as.character(ex[[2]]) %in% COPIED) eval(ex, e)
check(setequal(ls(e), COPIED), paste("Stage 09 defines every copied function:", paste(setdiff(COPIED, ls(e)), collapse = ",")))
prefix <- function(txt) { for (f in COPIED) txt <- gsub(paste0("(?<![\"A-Za-z0-9_.])", f, "\\("), paste0("ppl_", f, "("), txt, perl = TRUE); txt }
for (f in COPIED) check(identical(prefix(body_txt(e[[f]])), body_txt(get(paste0("ppl_", f)))), paste0("ppl_", f, " has the body of Stage 09's ", f))
check(identical(get("outcome_col", environment(ppl_sanitize_model_predictors)), "CombZ") &&
        identical(get("bin_level", environment(ppl_summarise_repeated_cv)), "10min_based"), "closure globals = Stage 09's outcome_col and bin_level")
ok(sprintf("the %d Stage 09 functions are copied unchanged", length(COPIED)))

# ---------------------------------------------------------------- 2. run name
check(identical(ppl_run_name(strrep("a", 40)), "v1.2_aaaaaaa"), "run name v1.2_<commit7>")
check(inherits(try(ppl_parse_mode(character()), silent = TRUE), "try-error"), "no mode other than --real")
ok("run name and mode")

# ---------------------------------------------------------------- 3. statistics on synthetic data
set.seed(7); n_f <- 58L; n_m <- 53L; n <- n_f + n_m
mli <- data.frame(AnimalNum = sprintf("%05d", seq_len(n)), Group = sample(c("CON", "RES", "SUS"), n, TRUE),
                  Sex = rep(c("Female", "Male"), c(n_f, n_m)), BinLevel = "10min_based", ProximityInput = "x", stringsAsFactors = FALSE)
mli$Movement_mean <- rnorm(n, 4, 1); mli$Movement_rmssd <- 0.6 * mli$Movement_mean + rnorm(n); mli$Entropy_acf1 <- rnorm(n, 0.5, 0.1)
mli$outcome <- -0.4 * mli$Movement_mean + rnorm(n, 0, 0.6)
mli <- mli[sample(n), ]                                          # input order is not sorted by sex, as in the project file
dom <- data.frame(AnimalNum = mli$AnimalNum, shared_occupancy = rnorm(n), occupancy_dispersion = rnorm(n), temporal_flexibility = rnorm(n),
                  temporal_volatility = rnorm(n), rest_like_posinact40 = -scale(mli$Movement_mean)[, 1] + rnorm(n, 0, 0.2),
                  psychomotor_rate = scale(mli$Movement_mean)[, 1] + rnorm(n, 0, 0.1))
dom$shared_occupancy[c(3, 50)] <- NA
scores <- rbindlist(lapply(setdiff(names(dom), "AnimalNum"), function(k) data.table(heatmap_id = "cc1_a1", variant = "picked", row_key = k,
                                                                                    AnimalNum = dom$AnimalNum, DomainScore = dom[[k]])))
scores <- rbind(scores, scores[, .(heatmap_id = "all_blocks", variant, row_key, AnimalNum, DomainScore = DomainScore + 9)])  # other heatmaps ignored
a2 <- data.table(AnimalNum = mli$AnimalNum, Group = mli$Group, observed_CombZ = mli$outcome)
check(all(ppl_population_gates(mli, scores, a2)$passed), "population gates pass on consistent synthetic data")
md <- ppl_model_data(mli, scores)
check(identical(md$AnimalNum, mli$AnimalNum) && isTRUE(all.equal(md$rest_like_posinact40, dom$rest_like_posinact40)), "domains joined in input order")

# matrix form = loop, with imputation
for (m in c("mean_only", "movement_mean_sex", "movement_plus_shared_occupancy", "movement_plus_all_domains")) {
  p <- c(PPL_REGISTERED, PPL_EXPLORATORY)[[m]]
  slow <- ppl_loo_lm_predict(md, p, m, collect_coefficients = FALSE)$predictions$predicted
  check(max(abs(as.numeric(ppl_loo_weights(md, p) %*% md$outcome) - slow)) <= PPL_TOL_MATRIX, paste("matrix form = loop for", m))
}
ok("matrix form of LOAO = Stage 09's loop (missing values imputed, sex factor)")

# synthetic stored tables: C2 from the copied loop; A3 drawn with the loop (the stream the matrix form must reproduce)
PERM <- list(n = 25L, seed = PPL_PERM$seed); CV <- list(k = 5L, repeats = 10L, seed = 521L)
loo_r2 <- vapply(names(PPL_REGISTERED), function(m) { pr <- ppl_loo_lm_predict(md, PPL_REGISTERED[[m]], m, FALSE)$predictions
  ppl_prediction_metrics(pr$observed, pr$predicted)$cv_r2_vs_mean }, 0)
fm <- ppl_make_grouped_folds(md, k = CV$k, repeats = CV$repeats, seed = CV$seed)
cvs <- as.data.frame(ppl_summarise_repeated_cv(bind_rows(lapply(names(PPL_REGISTERED), function(m) ppl_kfold_lm_predict(md, PPL_REGISTERED[[m]], m, fm))), "full"))
c2 <- rbindlist(lapply(names(PPL_REGISTERED), function(m) { k <- match(m, cvs$Model)
  data.table(source = "stage09", model_id = paste0("stage09_", m), construct = m, estimand = c("LOAO_R2", "repeated_CV_mean_R2"),
             estimate = c(loo_r2[[m]], cvs$mean_cv_r2[k]), ci_low = cvs$cv_r2_q025[k], ci_high = cvs$cv_r2_q975[k], n = n) }))
lmx <- lapply(PPL_FEATURES, function(f) { fit <- lm(outcome ~ x * Sex, data.frame(outcome = md$outcome, x = md[[f]], Sex = factor(md$Sex)))
  cf <- summary(fit)$coefficients["x:SexMale", ]; tc <- qt(0.975, fit$df.residual); c(cf[1], cf[2], cf[4], cf[1] - tc * cf[2], cf[1] + tc * cf[2]) })
c2 <- rbind(c2, data.table(source = "stage09", model_id = "stage09_feature_x_sex", construct = PPL_FEATURES, estimand = "feature_x_Sex_interaction",
                           estimate = vapply(lmx, `[[`, 0, 1), ci_low = vapply(lmx, `[[`, 0, 4), ci_high = vapply(lmx, `[[`, 0, 5), n = n))
slow_null <- function(m) { set.seed(PERM$seed); vapply(seq_len(PERM$n), function(b) { d2 <- md; d2$outcome <- sample(md$outcome, replace = FALSE)
  pr <- ppl_loo_lm_predict(d2, PPL_REGISTERED[[m]], m, FALSE)$predictions; ppl_prediction_metrics(pr$observed, pr$predicted)$cv_r2_vs_mean }, 0) }
a3 <- rbindlist(lapply(PPL_PR2_MODELS, function(m) data.table(permutation_id = 0:PERM$n, model_id = m, is_observed = c(TRUE, rep(FALSE, PERM$n)),
                                                               performance_value = c(loo_r2[[m]], slow_null(m)))))
p_pr2 <- vapply(PPL_PR2_MODELS, function(m) ppl_perm_p(a3[model_id == m & !is_observed, performance_value], loo_r2[[m]]), 0)
em <- rbind(data.table(family_id = "PR2", member = paste0("permutation|", PPL_PR2_MODELS), p_raw = p_pr2, p_adjusted = p.adjust(p_pr2, "holm")),
            data.table(family_id = "PR3", member = paste0("feature_x_Sex|", PPL_FEATURES), p_raw = vapply(lmx, `[[`, 0, 3),
                       p_adjusted = p.adjust(vapply(lmx, `[[`, 0, 3), "BH")))
R <- ppl_compute(md, c2, em, a3, checks = 2L, perm = PERM, cv = CV)
G <- ppl_output_gates(R, c2, em, perm = PERM)
if (!all(G$passed)) print(G[passed == FALSE])
check(all(G$passed), "output gates pass on consistent synthetic data")
check(max(R$repro$a3_dev) <= PPL_TOL_MATRIX && max(R$repro$slow_perm_dev) <= PPL_TOL_MATRIX, "matrix-form permutations reproduce the loop's null stream")
check(nrow(R$ladder_registered) == 5L && nrow(R$ladder_beyond_movement) == 11L, "5 registered and 11 exploratory rows")
check(is.na(R$ladder_registered[model_id == "mean_only", permutation_p]) && all(!is.na(R$ladder_registered[model_id != "mean_only", permutation_p])),
      "every registered model except the baseline has a permutation P")
bm <- R$ladder_beyond_movement
check(isTRUE(all.equal(bm[kind == "added", delta_loao_r2], bm[kind == "added", loao_r2] - R$ladder_registered[model_id == "movement_mean", loao_r2])),
      "delta LOAO R2 = model minus movement_mean")
check(all(abs(bm[, q_bh] - c(p.adjust(bm[kind == "alone", permutation_p], "BH"), p.adjust(bm[kind != "alone", permutation_p], "BH"))) < 1e-15),
      "BH within ALONE (5) and ADD (6)")
check(bm[model_id == "movement_plus_shared_occupancy", n_missing_imputed] == 2L, "missing domain scores counted")
# Freedman-Lane by hand for one model, first draw
red <- lm(outcome ~ Movement_mean, md); set.seed(PERM$seed); ys <- fitted(red) + residuals(red)[sample.int(n)]
loo_on <- function(p, yy) { d2 <- md; d2$outcome <- as.numeric(yy); pr <- ppl_loo_lm_predict(d2, p, "x", FALSE)$predictions; ppl_prediction_metrics(pr$observed, pr$predicted)$cv_r2_vs_mean }
fl1 <- loo_on(c("Movement_mean", "occupancy_dispersion"), ys) - loo_on("Movement_mean", ys)
check(abs(fl1 - R$permutation_draws[model_id == "movement_plus_occupancy_dispersion" & permutation_id == 1L, value]) <= PPL_TOL_MATRIX,
      "Freedman-Lane draw 1 = the loop on f + e[sample.int(n)]")
ok("statistics: ladder, beyond-movement block, Freedman-Lane, BH")
c2_bad <- copy(c2); c2_bad[model_id == "stage09_movement_mean_sex" & estimand == "LOAO_R2", estimate := estimate + 1e-9]
check(!all(ppl_output_gates(R, c2_bad, em, perm = PERM)$passed), "a stored ladder value that does not reproduce fails the gate")
a3_bad <- copy(a3); a3_bad[model_id == "movement_mean" & permutation_id == 5L, performance_value := performance_value + 1e-6]
Rb <- ppl_compute(md, c2, em, a3_bad, checks = 1L, perm = PERM, cv = CV)
check(!all(ppl_output_gates(Rb, c2, em, perm = PERM)$passed), "a null stream that does not reproduce fails the gate")
mli_bad <- mli; mli_bad$Group[1] <- if (mli$Group[1] == "SUS") "RES" else "SUS"
check(!all(ppl_population_gates(mli_bad, scores, a2)$passed), "a group label differing from A2 fails the population gate")
ok("gates fail on inconsistent inputs")

# ---------------------------------------------------------------- 4. writer
tabs <- R[names(PPL_TABLE_FILES)]
aud <- list(gates = G, inputs = data.table(input = "x", bytes = 1, sha256 = "y", role = "z"), run = data.table(mode = "TEST"))
dir.create(file.path(TMP, "v1.0_b7e1de8"), recursive = TRUE); dir.create(file.path(TMP, "v1.1_d4498e0"), recursive = TRUE)  # the v1.0 and v1.1 runs do not block v1.2
W <- ppl_write_run(TMP, "v1.2_aaaaaaa", tabs, aud, "readme")
check(all(W$post_gates$passed), "post-write verification passes")
check(all(file.access(list.files(W$dir, recursive = TRUE, full.names = TRUE), 2L) != 0L), "files are read-only")
check(inherits(try(ppl_write_run(TMP, "v1.2_bbbbbbb", tabs, aud, "readme"), silent = TRUE), "try-error"), "a second run is refused")
ok("writer")
wipe(TMP)
cat("test_posthoc_prediction_ladder: all checks passed\n")
