# Contract test for the post hoc reporting-statistics helpers (Functions/posthoc_reporting_statistics.R; registry v1.3).
#
# Synthetic data in memory / tempdir() only: nothing here reads project data, the S: registry, a bundle or any S: path,
# and no Analysis/ runner is sourced or executed (the runner is only read as text / parsed).
# Checks:
#   1. static: the runner parses its one mode (--real) before any read and requires the commit7 opt-in; the helper holds no
#      S: path; the copied Stage 09 functions have the bodies of Analysis/09_early_prediction_model_ladder.R;
#   2. run name v1.3_<commit7>;
#   3. t / df reproduce cor.test and lm P exactly on synthetic data; the output gates pass, and fail when a stored P is changed;
#   4. writer: manifest, read-only files, refusal of a second run.
# Plain Rscript, fail()/check()/ok(), no testthat. Run from the repo root:  Rscript Testing/tests/test_posthoc_reporting_statistics.R

suppressPackageStartupMessages({ library(data.table); library(dplyr); library(tibble) })
source("Analysis/_pipeline_setup.R")
source_mmm_helper("stage30_figure_bundle.R"); source_mmm_helper("posthoc_con_contrasts.R"); source_mmm_helper("posthoc_reporting_statistics.R")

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
check(identical(prs_run_name(strrep("a", 40)), "v1.3_aaaaaaa"), "run name v1.3_<commit7>")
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

# ---------------------------------------------------------------- 4. writer
aud <- list(gates = G, inputs = data.table(input = "x", bytes = 1, sha256 = "y", role = "z"), run = data.table(mode = "TEST"))
dir.create(file.path(TMP, "v1.0_6c87c58"), recursive = TRUE); dir.create(file.path(TMP, "v1.1_68a2879"), recursive = TRUE); dir.create(file.path(TMP, "v1.2_9b7298b"), recursive = TRUE)  # the v1.0 to v1.2 runs do not block v1.3
W <- prs_write_run(TMP, "v1.3_aaaaaaa", list(test_statistics = R$test_statistics, spearman_by_sex_ci = R$spearman_by_sex_ci), aud, "readme")
check(all(W$post_gates$passed), "post-write verification passes")
check(all(file.access(list.files(W$dir, recursive = TRUE, full.names = TRUE), 2L) != 0L), "files are read-only")
check(inherits(try(prs_write_run(TMP, "v1.3_bbbbbbb", list(test_statistics = R$test_statistics, spearman_by_sex_ci = R$spearman_by_sex_ci), aud, "readme"), silent = TRUE), "try-error"),
      "a second run is refused")
ok("writer")
wipe(TMP)
cat("test_posthoc_reporting_statistics: all checks passed\n")
