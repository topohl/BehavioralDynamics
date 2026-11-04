# ================================================================
# Stage 29d - post hoc reporting statistics of the Stage 09 associations, the registered ladder and the cage-change series (registry v1.4)
# MMMSociability -- Analysis/29d_posthoc_reporting_statistics.R
# ================================================================
# POST HOC descriptive reporting (decision basis USER_REQUEST, 2026-10-25: the missing test statistics of the manuscript are
# newly exported; extended 2026-11-04: the quantities the text quotes are computed here). Implements exactly
# docs/POSTHOC_REPORTING_STATISTICS_REGISTRY_v1.4.md (registry v1.3 on outcome version ov6 plus items 5-6; FROZEN before any computation;
# read-only copy on S: at analysis_ready/canonical/posthoc_reporting_statistics_registry/v1.4/; v1.0 ran once as v1.0_6c87c58 on ebb_v103
# (ov3), v1.1 once as v1.1_68a2879 on ebb_v104 (ov4), v1.2 once as v1.2_9b7298b on ebb_v105 (ov5), v1.3 once as v1.3_2a55a3d on
# ebb_v106 (ov6)). Item 5: the increments of the registered prediction ladder over mean movement, with 29e's data assembly, folds
# and functions; item 6: the Spearman agreement of the plotted first-night movement with the bin-free B1 rate. It adds no test and changes
# no registered result: every P is a stored one, each t is the statistic behind it, and the per-sex Spearman intervals use
# Stage 09's own bootstrap. All code is in Functions/posthoc_reporting_statistics.R.
#
# Gates before any computation: code committed and clean and this is the committed runner; registry freeze commit is an
# ancestor and the registry file is unchanged since it; registry sha256 (S: copy, S: REGISTRY_SHA256.txt, repository copy);
# the pinned Stage 29 bundle (00_manifest, every file, FROZEN registry row); the two Stage 09 tables (pinned sha256);
# population; no earlier REAL output or staging folder (run ONCE); (v1.4) the Stage 14 scores and record, the 29e, 29f and v1.3 run
# tables (pinned sha256). After computing: every P from (t, df) = the stored P; per-sex rho and n = Stage 09's; the bootstrap
# reproduces the stored pooled intervals; (v1.4) the registered R2 and a stored increment reproduce 29e's, each rho the value 29f
# recorded, and items 1-4 the v1.3 run's tables.
#
# Output: analysis_ready/pipeline/29d_posthoc_reporting_statistics/v<PRS_VERSION>_<commit7>/ with tables/{test_statistics,
#   spearman_by_sex_ci,ladder_increments,binfree_agreement}.csv, audit/{output_manifest,input_hashes,run_manifest,gate_results}.csv and
#   README.txt; files read-only.
# Mode: exactly `--real`, and the environment variable MMM_POSTHOC29D_REAL_RUN must equal the HEAD commit7.
# Run from the MMMSociability repo root:  MMM_POSTHOC29D_REAL_RUN=<commit7> Rscript Analysis/29d_posthoc_reporting_statistics.R --real
# ================================================================

MODE_ARGS <- commandArgs(trailingOnly = TRUE)
suppressPackageStartupMessages({ library(data.table); library(digest); library(dplyr); library(purrr); library(tibble) })
.pipeline_setup_candidates <- c(file.path(getwd(), "Analysis", "_pipeline_setup.R"), file.path(getwd(), "_pipeline_setup.R"))
.pipeline_setup <- .pipeline_setup_candidates[file.exists(.pipeline_setup_candidates)][1]
if (is.na(.pipeline_setup)) stop("Run from the MMMSociability repo root.", call. = FALSE)
suppressPackageStartupMessages(source(.pipeline_setup))
source_mmm_helper("stage30_figure_bundle.R"); source_mmm_helper("posthoc_con_contrasts.R"); source_mmm_helper("posthoc_prediction_ladder.R")
source_mmm_helper("posthoc_reporting_statistics.R")
MODE <- prs_parse_mode(MODE_ARGS)                          # refuses here unless exactly --real
source_mmm_helper("project_paths.R")
STARTED <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")

git <- function(...) suppressWarnings(system2("git", c("-C", shQuote(MMM_REPO_ROOT), ...), stdout = TRUE, stderr = TRUE))
git_ok <- function(...) identical(suppressWarnings(system2("git", c("-C", shQuote(MMM_REPO_ROOT), ...), stdout = FALSE, stderr = FALSE)), 0L)
commit <- git("rev-parse", "HEAD")[1]; branch <- git("branch", "--show-current")[1]
DRIVER <- { fa <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE))
  if (length(fa)) normalizePath(fa[1], winslash = "/", mustWork = FALSE) else NA_character_ }
GATES <- list(); INPUTS <- list()
gate <- function(stage, name, passed, detail = "") {
  GATES[[length(GATES) + 1L]] <<- s30fb_gate_row(stage, name, passed, detail, hard = TRUE)
  message(sprintf("  gate %-13s %-96s %s", stage, substr(name, 1, 96), if (isTRUE(passed)) "PASS" else "FAIL"))
  if (!isTRUE(passed)) stop("Stage 29d gate failed [", stage, "] ", name, ": ", paste(detail, collapse = "; "), call. = FALSE)
  invisible(passed)
}
gate_rows <- function(rows) for (i in seq_len(nrow(rows))) gate(rows$stage[i], rows$gate[i], rows$passed[i], rows$detail[i])
inp <- function(path, role, sha = s30fb_sha(path)) {
  INPUTS[[length(INPUTS) + 1L]] <<- data.table(input = normalizePath(path, winslash = "/", mustWork = FALSE), bytes = as.numeric(file.size(path)), sha256 = sha, role = role)
  invisible(sha) }
message("Stage 29d ", MODE, " (post hoc registry v", PRS_REGISTRY$version, ") at commit ", commit)

# ---------------------------------------------------------------- 0. identity: opt-in, code, registry
OPTIN <- Sys.getenv(PRS_OPTIN_ENV, "")
gate("0-identity", paste0("explicit REAL opt-in: ", PRS_OPTIN_ENV, " = HEAD commit7"), grepl("^[0-9a-f]{40}$", commit) && identical(OPTIN, substr(commit, 1, 7)), OPTIN)
CODE_FILES <- c("Analysis/29d_posthoc_reporting_statistics.R", "Functions/posthoc_reporting_statistics.R", "Functions/posthoc_con_contrasts.R",
                "Functions/posthoc_prediction_ladder.R",
                "Functions/stage30_figure_bundle.R", "Analysis/_pipeline_setup.R", "Functions/behavioral_dynamics_helpers.R",
                "Functions/project_paths.R", PRS_REGISTRY$repo_path)
cln <- s30fb_code_clean(git("status", "--porcelain", "--untracked-files=all", "--", CODE_FILES), git("ls-files", "--", CODE_FILES), CODE_FILES)
gate("0-identity", "MMM files used are committed and clean (git status --untracked-files=all / ls-files)", cln$ok, if (nzchar(cln$detail)) cln$detail else commit)
gate("0-identity", "this is the committed Analysis/29d_posthoc_reporting_statistics.R",
     identical(s30fb_norm_path(DRIVER), s30fb_norm_path(file.path(MMM_REPO_ROOT, "Analysis", "29d_posthoc_reporting_statistics.R"))), DRIVER)
CODE_SHA <- vapply(CODE_FILES, function(f) s30fb_sha(file.path(MMM_REPO_ROOT, f)), "")
gate("0-identity", "registry freeze commit is an ancestor of HEAD", git_ok("merge-base", "--is-ancestor", PRS_REGISTRY$freeze_commit, "HEAD"), PRS_REGISTRY$freeze_commit)
b_head <- git("rev-parse", paste0("HEAD:", PRS_REGISTRY$repo_path))[1]; b_frz <- git("rev-parse", paste0(PRS_REGISTRY$freeze_commit, ":", PRS_REGISTRY$repo_path))[1]
gate("0-identity", "registry file at HEAD = the file committed at the freeze (git blob)", grepl("^[0-9a-f]{40}$", b_head) && identical(b_head, b_frz), paste(b_head, b_frz))
ROOT <- mmm_project_root(); AR <- file.path(ROOT, "analysis_ready")
REG_DIR <- file.path(AR, PRS_REGISTRY$canonical_rel); REG_REPO <- file.path(MMM_REPO_ROOT, PRS_REGISTRY$repo_path)
gate_rows(phc_registry_gates(REG_DIR, REG_REPO, expect = PRS_REGISTRY))
inp(file.path(REG_DIR, PRS_REGISTRY$file), "registry (S:, read-only)"); inp(file.path(REG_DIR, PRS_REGISTRY$sha_file), "registry_sha256_list (S:)")
inp(REG_REPO, "registry repository copy (working tree bytes; LF-form sha256 gated)")

# ---------------------------------------------------------------- 1. output location (run ONCE)
OUT_ROOT <- file.path(AR, "pipeline", PRS_STAGE_DIR); RUN <- prs_run_name(commit); RUN_DIR <- file.path(OUT_ROOT, RUN)
blk <- prs_blocking_entries(OUT_ROOT)
gate("1-output", "no earlier REAL run or staging folder in the 29d stage folder (registry: run once)", !length(blk), paste(blk, collapse = ","))
longest <- max(nchar(file.path(OUT_ROOT, paste0(".tmp_", RUN), c(PRS_TABLE_FILES, PRS_AUDIT_FILES, PRS_MANIFEST_FILE, PRS_README))))
gate("1-output", "every output path shorter than 250 characters (Windows R path limit)", longest < 250, longest)

# ---------------------------------------------------------------- 2. inputs: the Stage 29 bundle and the Stage 09 tables
B29_ROOT <- file.path(AR, "canonical", "behavior_bundle"); B29 <- file.path(B29_ROOT, PRS_STAGE29$bundle_id)
V29 <- s30fb_verify_stage29_bundle(B29, file.path(B29_ROOT, "BUNDLE_REGISTRY.csv"), PRS_STAGE29[c("bundle_id", "manifest_sha256")]); gate_rows(V29$gates)
inp(file.path(B29, "00_manifest.csv"), "stage29_bundle_manifest", V29$manifest_sha256)
inp(file.path(B29_ROOT, "BUNDLE_REGISTRY.csv"), "stage29_bundle_registry (read for the FROZEN row)")
for (k in names(PRS_STAGE29$files)) { f <- PRS_STAGE29$files[[k]]; r <- V29$check[file == f]
  gate("2-inputs", paste0(f, ": on disk = Stage 29 bundle manifest entry"), nrow(r) == 1L && isTRUE(r$ok), paste(r$observed_sha256))
  inp(file.path(B29, f), paste0("stage29_bundle_file ", k), r$observed_sha256) }
S09 <- file.path(AR, PRS_STAGE09$root_rel)
for (p in list(c(PRS_STAGE09$input_file, PRS_STAGE09$input_sha256, "stage09 model_ladder_input"), c(PRS_STAGE09$by_sex_file, PRS_STAGE09$by_sex_sha256, "stage09 per-sex correlations"))) {
  sh <- if (file.exists(file.path(S09, p[1]))) s30fb_sha(file.path(S09, p[1])) else NA_character_
  gate("2-inputs", paste0(p[1], ": SHA-256 = pinned"), identical(sh, p[2]), sh); inp(file.path(S09, p[1]), p[3], sh) }
C2 <- fread(file.path(B29, PRS_STAGE29$files[["C2"]])); EM <- fread(file.path(B29, PRS_STAGE29$files[["E"]])); RR <- fread(file.path(B29, PRS_STAGE29$files[["R"]]))
MLI <- fread(file.path(S09, PRS_STAGE09$input_file), colClasses = list(character = "AnimalNum"))
BYS <- fread(file.path(S09, PRS_STAGE09$by_sex_file))
gate_rows(prs_population_gates(MLI))
# v1.4: the Stage 14 scores and record as 29e v1.2 pins them; the 29e, 29f and v1.3 run tables
S14 <- file.path(AR, PPL_STAGE14$root_rel)
sh14 <- if (file.exists(file.path(S14, PPL_STAGE14$scores_file))) s30fb_sha(file.path(S14, PPL_STAGE14$scores_file)) else NA_character_
gate("2-inputs", paste0(PPL_STAGE14$scores_file, ": SHA-256 = pinned (29e v1.2)"), identical(sh14, PPL_STAGE14$scores_sha256), sh14)
inp(file.path(S14, PPL_STAGE14$scores_file), "stage14 domain heatmap animal scores", sh14)
REC <- file.path(MMM_REPO_ROOT, PPL_STAGE14$record_repo_path); shr <- phc_sha_lf(REC)
gate("2-inputs", paste0("Stage 14 promotion record ", sub("[.]csv$", "", basename(PPL_STAGE14$record_repo_path)), ": SHA-256 (LF form) = pinned"), identical(shr, PPL_STAGE14$record_sha256), shr)
rec <- fread(REC, colClasses = "character"); rr <- rec[target_root_rel == PPL_STAGE14$root_rel & target_file == PPL_STAGE14$scores_file]
gate("2-inputs", "the promotion record lists the scores file with the pinned SHA-256", nrow(rr) == 1L && identical(rr$sha256, PPL_STAGE14$scores_sha256), paste(rr$sha256))
inp(REC, "stage14 promotion record (repository)", shr)
pinned <- function(root_rel, file, sha, role) { f <- file.path(AR, root_rel, file); s <- if (file.exists(f)) s30fb_sha(f) else NA_character_
  gate("2-inputs", paste0(root_rel, "/", file, ": SHA-256 = pinned"), identical(s, sha), s); inp(f, role, s); f }
F_REG <- pinned(PRS_29E$root_rel, PRS_29E$registered_file, PRS_29E$registered_sha256, "29e v1.2 ladder_registered")
F_BEY <- pinned(PRS_29E$root_rel, PRS_29E$beyond_file, PRS_29E$beyond_sha256, "29e v1.2 ladder_beyond_movement")
F_SER <- pinned(PRS_29F$root_rel, PRS_29F$series_file, PRS_29F$series_sha256, "29f v1.2 animal_series")
F_G29F <- pinned(PRS_29F$root_rel, PRS_29F$gates_file, PRS_29F$gates_sha256, "29f v1.2 gate_results")
F_TS13 <- pinned(PRS_V13$root_rel, PRS_V13$ts_file, PRS_V13$ts_sha256, "29d v1.3 test_statistics")
F_CI13 <- pinned(PRS_V13$root_rel, PRS_V13$ci_file, PRS_V13$ci_sha256, "29d v1.3 spearman_by_sex_ci")
SC <- fread(file.path(S14, PPL_STAGE14$scores_file), colClasses = list(character = "AnimalNum"))
MD <- ppl_model_data(as.data.frame(MLI), SC)
REG <- fread(F_REG); BEY <- fread(F_BEY); SER <- fread(F_SER, colClasses = list(character = "AnimalNum")); G29F <- fread(F_G29F)
TS13 <- fread(F_TS13); CI13 <- fread(F_CI13)

# ---------------------------------------------------------------- 3. compute (once; nothing is printed until written)
COMPUTED_AT <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
R <- prs_compute(C2, EM, RR, BYS, MLI)
gate_rows(prs_output_gates(R, C2, MLI, BYS))
L <- prs_ladder_increments(MD); B <- prs_binfree_agreement(SER)
gate_rows(prs_v14_gates(L, REG, BEY, B, SER, G29F, R, TS13, CI13))

# ---------------------------------------------------------------- 4. audit and write
GT <- rbindlist(GATES); IN <- unique(rbindlist(INPUTS), by = c("input", "role"))
pk <- c("data.table", "digest", "dplyr", "purrr", "tibble")
RUNM <- data.table(
  mode = MODE, mode_optin = PRS_OPTIN_ENV, real_run_optin_value = OPTIN, tier = PRS_TIER, decision_basis = PRS_DECISION_BASIS,
  registry_version = PRS_REGISTRY$version, registry_sha256 = PRS_REGISTRY$sha256, registry_freeze_commit = PRS_REGISTRY$freeze_commit,
  registry_frozen_at = PRS_REGISTRY$frozen_at, registry_dir = normalizePath(REG_DIR, winslash = "/", mustWork = FALSE),
  git_commit = commit, git_branch = branch, driver = DRIVER, code_sha256 = paste(names(CODE_SHA), CODE_SHA, sep = "=", collapse = "; "),
  stage29_bundle_id = PRS_STAGE29$bundle_id, stage29_bundle_manifest_sha256 = V29$manifest_sha256,
  stage09_input_sha256 = PRS_STAGE09$input_sha256, stage09_by_sex_sha256 = PRS_STAGE09$by_sex_sha256,
  out_dir = normalizePath(RUN_DIR, winslash = "/", mustWork = FALSE), n_test_statistics = nrow(R$test_statistics), n_intervals = nrow(R$spearman_by_sex_ci),
  n_increments = nrow(L$increments), n_binfree = nrow(B), stage14_scores_sha256 = PPL_STAGE14$scores_sha256,
  runs_read = paste(PRS_29E$root_rel, PRS_29F$root_rel, PRS_V13$root_rel, sep = "; "),
  cv = sprintf("29e repeated grouped %d-fold, %d repeats, seed %d", PPL_CV$k, PPL_CV$repeats, PPL_CV$seed),
  bootstrap = sprintf("Stage 09 bootstrap_correlation_ci: %d resamples of animals with replacement, seed %d set before each interval, percentile 2.5 / 97.5", PRS_BOOT$n, PRS_BOOT$seed),
  tests = "none new: every P is a stored one; t and df are those behind it", ci_label = PRS_CI_LABEL,
  n_gates = nrow(GT), output_protection = "files read-only (Sys.chmod 0444 after the rename); directories not ACL-protected (Stage 29 release practice)",
  started_at = STARTED, computed_at = COMPUTED_AT, finished_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), r_version = R.version.string,
  packages = paste(sprintf("%s %s", pk, vapply(pk, function(p) as.character(utils::packageVersion(p)), "")), collapse = "; "))
README <- c(
  paste0("Stage 29d - post hoc reporting statistics of the Stage 09 associations (registry v", PRS_REGISTRY$version, ")"),
  paste("tier", PRS_TIER, "; decision basis", PRS_DECISION_BASIS),
  paste("commit", commit),
  paste("registry sha256", PRS_REGISTRY$sha256),
  paste("registry", normalizePath(file.path(REG_DIR, PRS_REGISTRY$file), winslash = "/", mustWork = FALSE)),
  paste("Stage 29 bundle", PRS_STAGE29$bundle_id, "manifest sha256", V29$manifest_sha256),
  paste("Stage 09 model_ladder_input sha256", PRS_STAGE09$input_sha256, "; per-sex correlations sha256", PRS_STAGE09$by_sex_sha256),
  paste0("run mode REAL (run once; a later run is refused while any v", PRS_VERSION, "_* or .tmp_v", PRS_VERSION, "_* folder exists here)"),
  paste("generated_at", RUNM$finished_at),
  "tables/test_statistics.csv: t and df behind every stored Stage 09 P that lacked them (15 rows: 3 pooled and 6 per-sex Spearman, 3 feature x sex terms, 3 batch-adjusted differences), with the stored and the recomputed P",
  paste("tables/spearman_by_sex_ci.csv: per sex and feature, Spearman rho with its", PRS_CI_LABEL),
  "tables/ladder_increments.csv (v1.4): held-out R2 of primary_behavior_family, movement_mean_sex and primary_behavior_family_sex minus that of movement_mean: LOAO, and the mean and 2.5th / 97.5th percentiles over 100 repeats of the paired grouped five-fold difference (29e functions and folds); post hoc, descriptive",
  "tables/binfree_agreement.csv (v1.4): per cage change, Spearman rho of the plotted first-night movement with the Stage 29 B1 bin-free rate over the 111 animals; post hoc, descriptive",
  "audit/output_manifest.csv lists every other file (bytes, sha256); every file is read-only (0444)")
W <- prs_write_run(OUT_ROOT, RUN, list(test_statistics = R$test_statistics, spearman_by_sex_ci = R$spearman_by_sex_ci,
                                       ladder_increments = L$increments, binfree_agreement = B),
                   list(gates = GT, inputs = IN, run = RUNM), README)
for (i in seq_len(nrow(W$post_gates))) message(sprintf("  gate %-13s %-96s %s", W$post_gates$stage[i], W$post_gates$gate[i], if (W$post_gates$passed[i]) "PASS" else "FAIL"))
message("Stage 29d REAL complete: ", W$dir, " (output_manifest sha256 ", W$manifest_sha256, ")")
