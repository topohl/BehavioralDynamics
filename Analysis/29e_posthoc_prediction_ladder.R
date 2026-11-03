# ================================================================
# Stage 29e - post hoc prediction ladder: the Stage 09 ladder completed and extended (registry v1.2)
# MMMSociability -- Analysis/29e_posthoc_prediction_ladder.R
# ================================================================
# POST HOC (decision basis USER_REQUEST, 2026-10-29, Extended Data 4 rework). Implements exactly
# docs/POSTHOC_PREDICTION_LADDER_REGISTRY_v1.2.md (registry v1.0 on outcome version ov6; FROZEN before any computation; read-only
# copy on S: at analysis_ready/canonical/posthoc_prediction_ladder_registry/v1.2/; v1.0 ran once as v1.0_b7e1de8 on ebb_v104 (ov4),
# v1.1 once as v1.1_d4498e0 on ebb_v105 (ov5)): A the within-sex permutation P of the two sex-adjusted
# registered models (Stage 09's PR2 unchanged); B the first-night Figure 1c domains alone and added to mean movement
# (exploratory; Freedman-Lane for the increments); C-E descriptive feature correlations, per-animal values, display lines
# and the interactions per SD. All code is in Functions/posthoc_prediction_ladder.R.
#
# Gates before any computation: code committed and clean and this is the committed runner; registry freeze commit is an
# ancestor and the registry file is unchanged since it; registry sha256 (S: copy, S: REGISTRY_SHA256.txt, repository copy);
# the pinned Stage 29 bundle (00_manifest, every file, FROZEN registry row); Stage 09 input and Stage 14 scores (pinned
# sha256; the Stage 14 sha256 = the promotion record's); population; no earlier REAL output or staging folder (run ONCE).
# After computing: the registered ladder reproduces C2; the exact matrix form of LOAO = Stage 09's loop and reproduces
# Stage 09's null draws (A3); interactions per SD = stored x SD.
#
# Output: analysis_ready/pipeline/29e_posthoc_prediction_ladder/v<PPL_VERSION>_<commit7>/ with tables/ (8), audit/
#   {output_manifest,input_hashes,run_manifest,gate_results}.csv and README.txt; files read-only.
# Mode: exactly `--real`, and the environment variable MMM_POSTHOC29E_REAL_RUN must equal the HEAD commit7.
# Run from the MMMSociability repo root:  MMM_POSTHOC29E_REAL_RUN=<commit7> Rscript Analysis/29e_posthoc_prediction_ladder.R --real
# ================================================================

MODE_ARGS <- commandArgs(trailingOnly = TRUE)
suppressPackageStartupMessages({ library(data.table); library(digest); library(dplyr); library(purrr); library(tibble) })
.pipeline_setup_candidates <- c(file.path(getwd(), "Analysis", "_pipeline_setup.R"), file.path(getwd(), "_pipeline_setup.R"))
.pipeline_setup <- .pipeline_setup_candidates[file.exists(.pipeline_setup_candidates)][1]
if (is.na(.pipeline_setup)) stop("Run from the MMMSociability repo root.", call. = FALSE)
suppressPackageStartupMessages(source(.pipeline_setup))
source_mmm_helper("stage30_figure_bundle.R"); source_mmm_helper("posthoc_con_contrasts.R"); source_mmm_helper("posthoc_prediction_ladder.R")
MODE <- ppl_parse_mode(MODE_ARGS)                          # refuses here unless exactly --real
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
  if (!isTRUE(passed)) stop("Stage 29e gate failed [", stage, "] ", name, ": ", paste(detail, collapse = "; "), call. = FALSE)
  invisible(passed)
}
gate_rows <- function(rows) for (i in seq_len(nrow(rows))) gate(rows$stage[i], rows$gate[i], rows$passed[i], rows$detail[i])
inp <- function(path, role, sha = s30fb_sha(path)) {
  INPUTS[[length(INPUTS) + 1L]] <<- data.table(input = normalizePath(path, winslash = "/", mustWork = FALSE), bytes = as.numeric(file.size(path)), sha256 = sha, role = role)
  invisible(sha) }
message("Stage 29e ", MODE, " (post hoc registry v", PPL_REGISTRY$version, ") at commit ", commit)

# ---------------------------------------------------------------- 0. identity: opt-in, code, registry
OPTIN <- Sys.getenv(PPL_OPTIN_ENV, "")
gate("0-identity", paste0("explicit REAL opt-in: ", PPL_OPTIN_ENV, " = HEAD commit7"), grepl("^[0-9a-f]{40}$", commit) && identical(OPTIN, substr(commit, 1, 7)), OPTIN)
CODE_FILES <- c("Analysis/29e_posthoc_prediction_ladder.R", "Functions/posthoc_prediction_ladder.R", "Functions/posthoc_con_contrasts.R",
                "Functions/stage30_figure_bundle.R", "Analysis/_pipeline_setup.R", "Functions/behavioral_dynamics_helpers.R",
                "Functions/project_paths.R", PPL_REGISTRY$repo_path, PPL_STAGE14$record_repo_path)
cln <- s30fb_code_clean(git("status", "--porcelain", "--untracked-files=all", "--", CODE_FILES), git("ls-files", "--", CODE_FILES), CODE_FILES)
gate("0-identity", "MMM files used are committed and clean (git status --untracked-files=all / ls-files)", cln$ok, if (nzchar(cln$detail)) cln$detail else commit)
gate("0-identity", "this is the committed Analysis/29e_posthoc_prediction_ladder.R",
     identical(s30fb_norm_path(DRIVER), s30fb_norm_path(file.path(MMM_REPO_ROOT, "Analysis", "29e_posthoc_prediction_ladder.R"))), DRIVER)
CODE_SHA <- vapply(CODE_FILES, function(f) s30fb_sha(file.path(MMM_REPO_ROOT, f)), "")
gate("0-identity", "registry freeze commit is an ancestor of HEAD", git_ok("merge-base", "--is-ancestor", PPL_REGISTRY$freeze_commit, "HEAD"), PPL_REGISTRY$freeze_commit)
b_head <- git("rev-parse", paste0("HEAD:", PPL_REGISTRY$repo_path))[1]; b_frz <- git("rev-parse", paste0(PPL_REGISTRY$freeze_commit, ":", PPL_REGISTRY$repo_path))[1]
gate("0-identity", "registry file at HEAD = the file committed at the freeze (git blob)", grepl("^[0-9a-f]{40}$", b_head) && identical(b_head, b_frz), paste(b_head, b_frz))
ROOT <- mmm_project_root(); AR <- file.path(ROOT, "analysis_ready")
REG_DIR <- file.path(AR, PPL_REGISTRY$canonical_rel); REG_REPO <- file.path(MMM_REPO_ROOT, PPL_REGISTRY$repo_path)
gate_rows(phc_registry_gates(REG_DIR, REG_REPO, expect = PPL_REGISTRY))
inp(file.path(REG_DIR, PPL_REGISTRY$file), "registry (S:, read-only)"); inp(file.path(REG_DIR, PPL_REGISTRY$sha_file), "registry_sha256_list (S:)")
inp(REG_REPO, "registry repository copy (working tree bytes; LF-form sha256 gated)")

# ---------------------------------------------------------------- 1. output location (run ONCE)
OUT_ROOT <- file.path(AR, "pipeline", PPL_STAGE_DIR); RUN <- ppl_run_name(commit); RUN_DIR <- file.path(OUT_ROOT, RUN)
blk <- ppl_blocking_entries(OUT_ROOT)
gate("1-output", "no earlier REAL run or staging folder in the 29e stage folder (registry: run once)", !length(blk), paste(blk, collapse = ","))
longest <- max(nchar(file.path(OUT_ROOT, paste0(".tmp_", RUN), c(PPL_TABLE_FILES, PPL_AUDIT_FILES, PPL_MANIFEST_FILE, PPL_README))))
gate("1-output", "every output path shorter than 250 characters (Windows R path limit)", longest < 250, longest)

# ---------------------------------------------------------------- 2. inputs: the Stage 29 bundle, Stage 09 and Stage 14
B29_ROOT <- file.path(AR, "canonical", "behavior_bundle"); B29 <- file.path(B29_ROOT, PPL_STAGE29$bundle_id)
V29 <- s30fb_verify_stage29_bundle(B29, file.path(B29_ROOT, "BUNDLE_REGISTRY.csv"), PPL_STAGE29[c("bundle_id", "manifest_sha256")]); gate_rows(V29$gates)
inp(file.path(B29, "00_manifest.csv"), "stage29_bundle_manifest", V29$manifest_sha256)
inp(file.path(B29_ROOT, "BUNDLE_REGISTRY.csv"), "stage29_bundle_registry (read for the FROZEN row)")
for (k in names(PPL_STAGE29$files)) { f <- PPL_STAGE29$files[[k]]; r <- V29$check[file == f]
  gate("2-inputs", paste0(f, ": on disk = Stage 29 bundle manifest entry"), nrow(r) == 1L && isTRUE(r$ok), paste(r$observed_sha256))
  inp(file.path(B29, f), paste0("stage29_bundle_file ", k), r$observed_sha256) }
S09 <- file.path(AR, PPL_STAGE09$root_rel); S14 <- file.path(AR, PPL_STAGE14$root_rel)
sh09 <- if (file.exists(file.path(S09, PPL_STAGE09$input_file))) s30fb_sha(file.path(S09, PPL_STAGE09$input_file)) else NA_character_
gate("2-inputs", paste0(PPL_STAGE09$input_file, ": SHA-256 = pinned"), identical(sh09, PPL_STAGE09$input_sha256), sh09)
inp(file.path(S09, PPL_STAGE09$input_file), "stage09 model_ladder_input", sh09)
sh14 <- if (file.exists(file.path(S14, PPL_STAGE14$scores_file))) s30fb_sha(file.path(S14, PPL_STAGE14$scores_file)) else NA_character_
gate("2-inputs", paste0(PPL_STAGE14$scores_file, ": SHA-256 = pinned"), identical(sh14, PPL_STAGE14$scores_sha256), sh14)
inp(file.path(S14, PPL_STAGE14$scores_file), "stage14 domain heatmap animal scores", sh14)
REC <- file.path(MMM_REPO_ROOT, PPL_STAGE14$record_repo_path); shr <- phc_sha_lf(REC)
gate("2-inputs", paste0("Stage 14 promotion record ", sub("[.]csv$", "", basename(PPL_STAGE14$record_repo_path)), ": SHA-256 (LF form) = pinned"), identical(shr, PPL_STAGE14$record_sha256), shr)
rec <- fread(REC, colClasses = "character"); rr <- rec[target_root_rel == PPL_STAGE14$root_rel & target_file == PPL_STAGE14$scores_file]
gate("2-inputs", "the promotion record lists the scores file with the pinned SHA-256", nrow(rr) == 1L && identical(rr$sha256, PPL_STAGE14$scores_sha256), paste(rr$sha256))
inp(REC, "stage14 promotion record (repository)", shr)
C2 <- fread(file.path(B29, PPL_STAGE29$files[["C2"]])); EM <- fread(file.path(B29, PPL_STAGE29$files[["E"]]))
A2 <- fread(file.path(B29, PPL_STAGE29$files[["A2"]]), colClasses = list(character = "AnimalNum")); A3 <- fread(file.path(B29, PPL_STAGE29$files[["A3"]]))
MLI <- as.data.frame(fread(file.path(S09, PPL_STAGE09$input_file), colClasses = list(character = "AnimalNum")))
SC <- fread(file.path(S14, PPL_STAGE14$scores_file), colClasses = list(character = "AnimalNum"))
gate_rows(ppl_population_gates(MLI, SC, A2))
MD <- ppl_model_data(MLI, SC)

# ---------------------------------------------------------------- 3. compute (once; nothing is printed until written)
COMPUTED_AT <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
R <- ppl_compute(MD, C2, EM, A3)
gate_rows(ppl_output_gates(R, C2, EM))

# ---------------------------------------------------------------- 4. audit and write
GT <- rbindlist(GATES); IN <- unique(rbindlist(INPUTS), by = c("input", "role"))
pk <- c("data.table", "digest", "dplyr", "purrr", "tibble")
RUNM <- data.table(
  mode = MODE, mode_optin = PPL_OPTIN_ENV, real_run_optin_value = OPTIN, decision_basis = PPL_DECISION_BASIS,
  tiers = paste(names(PPL_TIER), PPL_TIER, sep = " = ", collapse = "; "),
  registry_version = PPL_REGISTRY$version, registry_sha256 = PPL_REGISTRY$sha256, registry_freeze_commit = PPL_REGISTRY$freeze_commit,
  registry_frozen_at = PPL_REGISTRY$frozen_at, registry_dir = normalizePath(REG_DIR, winslash = "/", mustWork = FALSE),
  git_commit = commit, git_branch = branch, driver = DRIVER, code_sha256 = paste(names(CODE_SHA), CODE_SHA, sep = "=", collapse = "; "),
  stage29_bundle_id = PPL_STAGE29$bundle_id, stage29_bundle_manifest_sha256 = V29$manifest_sha256,
  stage09_input_sha256 = PPL_STAGE09$input_sha256, stage14_scores_sha256 = PPL_STAGE14$scores_sha256,
  out_dir = normalizePath(RUN_DIR, winslash = "/", mustWork = FALSE),
  permutations = sprintf("%d draws per model, seed %d set once before each model's draws; LOAO refits by the exact matrix form (gated = Stage 09's loop)", PPL_PERM$n, PPL_PERM$seed),
  repeated_cv = sprintf("Stage 09 grouped %d-fold, %d repeats, seed %d", PPL_CV$k, PPL_CV$repeats, PPL_CV$seed),
  n_gates = nrow(GT), output_protection = "files read-only (Sys.chmod 0444 after the rename); directories not ACL-protected (Stage 29 release practice)",
  started_at = STARTED, computed_at = COMPUTED_AT, finished_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), r_version = R.version.string,
  packages = paste(sprintf("%s %s", pk, vapply(pk, function(p) as.character(utils::packageVersion(p)), "")), collapse = "; "))
README <- c(
  paste0("Stage 29e - post hoc prediction ladder: the Stage 09 ladder completed and extended (registry v", PPL_REGISTRY$version, ")"),
  paste("decision basis", PPL_DECISION_BASIS),
  paste("commit", commit),
  paste("registry sha256", PPL_REGISTRY$sha256),
  paste("registry", normalizePath(file.path(REG_DIR, PPL_REGISTRY$file), winslash = "/", mustWork = FALSE)),
  paste("Stage 29 bundle", PPL_STAGE29$bundle_id, "manifest sha256", V29$manifest_sha256),
  paste("Stage 09 model_ladder_input sha256", PPL_STAGE09$input_sha256, "; Stage 14 cc1_a1 animal scores sha256", PPL_STAGE14$scores_sha256),
  paste0("run mode REAL (run once; a later run is refused while any v", PPL_VERSION, "_* or .tmp_v", PPL_VERSION, "_* folder exists here)"),
  paste("generated_at", RUNM$finished_at),
  "tables/ladder_registered.csv: the five registered Stage 09 models (reproduced) with permutation P; new: within-sex permutation of the two sex-adjusted models (Holm, m = 2); PR2 unchanged",
  "tables/ladder_beyond_movement.csv: EXPLORATORY - each first-night Figure 1c domain alone and added to mean movement, and all together; LOAO and repeated-CV R2, increments, permutation P, BH within ALONE (5) and ADD (6)",
  "tables/permutation_draws.csv: observed value (permutation_id 0) and 1000 null draws per permuted model",
  "tables/feature_correlations.csv, animal_features.csv, secondary_fit_lines.csv, secondary_fit_coefficients.csv: descriptive display",
  "tables/interaction_per_sd.csv: Stage 09's feature x sex terms per SD of the feature (stored P and q stand)",
  "audit/output_manifest.csv lists every other file (bytes, sha256); every file is read-only (0444)")
W <- ppl_write_run(OUT_ROOT, RUN, R[names(PPL_TABLE_FILES)], list(gates = GT, inputs = IN, run = RUNM), README)
for (i in seq_len(nrow(W$post_gates))) message(sprintf("  gate %-13s %-96s %s", W$post_gates$stage[i], W$post_gates$gate[i], if (W$post_gates$passed[i]) "PASS" else "FAIL"))
message("Stage 29e REAL complete: ", W$dir, " (output_manifest sha256 ", W$manifest_sha256, ")")
