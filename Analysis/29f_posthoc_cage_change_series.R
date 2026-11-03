# ================================================================
# Stage 29f - post hoc cage-change series: early movement after each cage change, and the home-cage series (registry v1.2)
# MMMSociability -- Analysis/29f_posthoc_cage_change_series.R
# ================================================================
# POST HOC (decision basis USER_REQUEST, 2026-10-30, figure review proposals A and D). Implements exactly
# docs/POSTHOC_CAGE_CHANGE_SERIES_REGISTRY_v1.2.md (registry v1.0 on outcome version ov6; FROZEN before any computation; read-only
# copy on S: at analysis_ready/canonical/posthoc_cage_change_series_registry/v1.2/; v1.0 ran once as v1.0_ff01791 on ebb_v104 (ov4),
# v1.1 once as v1.1_9b7298b on ebb_v105 (ov5)): A the Spearman association of first-night movement
# after each cage change with the later outcome, SIS and CON, with stratified bootstrap intervals and three paired
# contrasts; B rank stability across cage changes; C the display tables of a home-cage Extended Data page. NOT BLIND: the
# registry discloses an unregistered look of 2026-10-29. All code is in Functions/posthoc_cage_change_series.R.
#
# Gates before any computation: code committed and clean and this is the committed runner; registry freeze commit is an
# ancestor and the registry file is unchanged since it; registry sha256 (S: copy, S: REGISTRY_SHA256.txt, repository copy);
# the pinned Stage 29 bundle (00_manifest, the six files, FROZEN registry row); both Stage 01 files (pinned sha256);
# population; no earlier REAL output or staging folder (run ONCE). After computing: movement after CC1 = Stage 09
# Movement_mean; the measure tracks B1's crossing_rate; the raster cages; output ranges.
#
# Output: analysis_ready/pipeline/29f_posthoc_cage_change_series/v<PCS_VERSION>_<commit7>/ with tables/ (9), audit/
#   {output_manifest,input_hashes,run_manifest,gate_results}.csv and README.txt; files read-only.
# Mode: exactly `--real`, and the environment variable MMM_POSTHOC29F_REAL_RUN must equal the HEAD commit7.
# Run from the MMMSociability repo root:  MMM_POSTHOC29F_REAL_RUN=<commit7> Rscript Analysis/29f_posthoc_cage_change_series.R --real
# ================================================================

MODE_ARGS <- commandArgs(trailingOnly = TRUE)
suppressPackageStartupMessages({ library(data.table); library(digest); library(dplyr); library(purrr); library(tibble) })
.pipeline_setup_candidates <- c(file.path(getwd(), "Analysis", "_pipeline_setup.R"), file.path(getwd(), "_pipeline_setup.R"))
.pipeline_setup <- .pipeline_setup_candidates[file.exists(.pipeline_setup_candidates)][1]
if (is.na(.pipeline_setup)) stop("Run from the MMMSociability repo root.", call. = FALSE)
suppressPackageStartupMessages(source(.pipeline_setup))
source_mmm_helper("stage30_figure_bundle.R"); source_mmm_helper("posthoc_con_contrasts.R"); source_mmm_helper("posthoc_cage_change_series.R")
MODE <- pcs_parse_mode(MODE_ARGS)                          # refuses here unless exactly --real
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
  message(sprintf("  gate %-14s %-96s %s", stage, substr(name, 1, 96), if (isTRUE(passed)) "PASS" else "FAIL"))
  if (!isTRUE(passed)) stop("Stage 29f gate failed [", stage, "] ", name, ": ", paste(detail, collapse = "; "), call. = FALSE)
  invisible(passed)
}
gate_rows <- function(rows) for (i in seq_len(nrow(rows))) gate(rows$stage[i], rows$gate[i], rows$passed[i], rows$detail[i])
inp <- function(path, role, sha = s30fb_sha(path)) {
  INPUTS[[length(INPUTS) + 1L]] <<- data.table(input = normalizePath(path, winslash = "/", mustWork = FALSE), bytes = as.numeric(file.size(path)), sha256 = sha, role = role)
  invisible(sha) }
message("Stage 29f ", MODE, " (post hoc registry v", PCS_REGISTRY$version, ") at commit ", commit)

# ---------------------------------------------------------------- 0. identity: opt-in, code, registry
OPTIN <- Sys.getenv(PCS_OPTIN_ENV, "")
gate("0-identity", paste0("explicit REAL opt-in: ", PCS_OPTIN_ENV, " = HEAD commit7"), grepl("^[0-9a-f]{40}$", commit) && identical(OPTIN, substr(commit, 1, 7)), OPTIN)
CODE_FILES <- c("Analysis/29f_posthoc_cage_change_series.R", "Functions/posthoc_cage_change_series.R", "Functions/posthoc_con_contrasts.R",
                "Functions/stage30_figure_bundle.R", "Analysis/_pipeline_setup.R", "Functions/behavioral_dynamics_helpers.R",
                "Functions/project_paths.R", PCS_REGISTRY$repo_path)
cln <- s30fb_code_clean(git("status", "--porcelain", "--untracked-files=all", "--", CODE_FILES), git("ls-files", "--", CODE_FILES), CODE_FILES)
gate("0-identity", "MMM files used are committed and clean (git status --untracked-files=all / ls-files)", cln$ok, if (nzchar(cln$detail)) cln$detail else commit)
gate("0-identity", "this is the committed Analysis/29f_posthoc_cage_change_series.R",
     identical(s30fb_norm_path(DRIVER), s30fb_norm_path(file.path(MMM_REPO_ROOT, "Analysis", "29f_posthoc_cage_change_series.R"))), DRIVER)
CODE_SHA <- vapply(CODE_FILES, function(f) s30fb_sha(file.path(MMM_REPO_ROOT, f)), "")
gate("0-identity", "registry freeze commit is an ancestor of HEAD", git_ok("merge-base", "--is-ancestor", PCS_REGISTRY$freeze_commit, "HEAD"), PCS_REGISTRY$freeze_commit)
b_head <- git("rev-parse", paste0("HEAD:", PCS_REGISTRY$repo_path))[1]; b_frz <- git("rev-parse", paste0(PCS_REGISTRY$freeze_commit, ":", PCS_REGISTRY$repo_path))[1]
gate("0-identity", "registry file at HEAD = the file committed at the freeze (git blob)", grepl("^[0-9a-f]{40}$", b_head) && identical(b_head, b_frz), paste(b_head, b_frz))
ROOT <- mmm_project_root(); AR <- file.path(ROOT, "analysis_ready")
REG_DIR <- file.path(AR, PCS_REGISTRY$canonical_rel); REG_REPO <- file.path(MMM_REPO_ROOT, PCS_REGISTRY$repo_path)
gate_rows(phc_registry_gates(REG_DIR, REG_REPO, expect = PCS_REGISTRY))
inp(file.path(REG_DIR, PCS_REGISTRY$file), "registry (S:, read-only)"); inp(file.path(REG_DIR, PCS_REGISTRY$sha_file), "registry_sha256_list (S:)")
inp(REG_REPO, "registry repository copy (working tree bytes; LF-form sha256 gated)")

# ---------------------------------------------------------------- 1. output location (run ONCE)
OUT_ROOT <- file.path(AR, "pipeline", PCS_STAGE_DIR); RUN <- pcs_run_name(commit); RUN_DIR <- file.path(OUT_ROOT, RUN)
blk <- pcs_blocking_entries(OUT_ROOT)
gate("1-output", "no earlier REAL run or staging folder in the 29f stage folder (registry: run once)", !length(blk), paste(blk, collapse = ","))
longest <- max(nchar(file.path(OUT_ROOT, paste0(".tmp_", RUN), c(PCS_TABLE_FILES, PCS_AUDIT_FILES, PCS_MANIFEST_FILE, PCS_README))))
gate("1-output", "every output path shorter than 250 characters (Windows R path limit)", longest < 250, longest)

# ---------------------------------------------------------------- 2. inputs: the Stage 29 bundle and Stage 01
B29_ROOT <- file.path(AR, "canonical", "behavior_bundle"); B29 <- file.path(B29_ROOT, PCS_STAGE29$bundle_id)
V29 <- s30fb_verify_stage29_bundle(B29, file.path(B29_ROOT, "BUNDLE_REGISTRY.csv"), PCS_STAGE29[c("bundle_id", "manifest_sha256")]); gate_rows(V29$gates)
inp(file.path(B29, "00_manifest.csv"), "stage29_bundle_manifest", V29$manifest_sha256)
inp(file.path(B29_ROOT, "BUNDLE_REGISTRY.csv"), "stage29_bundle_registry (read for the FROZEN row)")
for (k in names(PCS_STAGE29$files)) { f <- PCS_STAGE29$files[[k]]; r <- V29$check[file == f]
  gate("2-inputs", paste0(f, ": on disk = Stage 29 bundle manifest entry"), nrow(r) == 1L && isTRUE(r$ok), paste(r$observed_sha256))
  inp(file.path(B29, f), paste0("stage29_bundle_file ", k), r$observed_sha256) }
S01 <- file.path(AR, PCS_STAGE01$root_rel)
for (k in c("min10", "min1")) { f <- file.path(S01, PCS_STAGE01[[k]]$file)
  sh <- if (file.exists(f)) s30fb_sha(f) else NA_character_
  gate("2-inputs", paste0("Stage 01 ", PCS_STAGE01[[k]]$file, ": SHA-256 = pinned"), identical(sh, PCS_STAGE01[[k]]$sha256), sh)
  inp(f, paste0("stage01 ", k), sh) }
rd29 <- function(k) fread(file.path(B29, PCS_STAGE29$files[[k]]), colClasses = list(character = "AnimalNum"))
A4 <- rd29("A4"); A2 <- rd29("A2"); B1 <- rd29("B1")
P <- fread(file.path(B29, PCS_STAGE29$files[["P"]]), colClasses = "character"); C3 <- fread(file.path(B29, PCS_STAGE29$files[["C3"]]), colClasses = "character")
E0 <- fread(file.path(B29, PCS_STAGE29$files[["E0"]]), colClasses = "character")
X10 <- fread(file.path(S01, PCS_STAGE01$min10$file), colClasses = list(character = "AnimalNum"),
             select = c("AnimalNum", "Batch", "CageChange", "Group", "Sex", "Phase", "TimeIndex", "Movement", "observation_seconds"))
X1 <- fread(file.path(S01, PCS_STAGE01$min1$file), colClasses = list(character = "AnimalNum"),
            select = c("AnimalNum", "CageChange", "TimeIndex", "Movement"))
X1 <- X1[CageChange == "CC1" & TimeIndex < PCS_RASTER_MIN]

# ---------------------------------------------------------------- 3. population and reproduction (before the bootstrap)
MV <- pcs_movement(X10)
gate_rows(pcs_population_gates(A4, A2, B1, X10, MV))
gate_rows(pcs_reproduction_gates(MV, A2, B1))

# ---------------------------------------------------------------- 4. compute (once; nothing is printed until written)
COMPUTED_AT <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
R <- pcs_compute(A4, A2, B1, P, C3, E0, X10, X1)
gate_rows(pcs_raster_gates(R$cage_raster, R$.cages))
gate_rows(pcs_output_gates(R))

# ---------------------------------------------------------------- 5. audit and write
GT <- rbindlist(GATES); IN <- unique(rbindlist(INPUTS), by = c("input", "role"))
pk <- c("data.table", "digest", "dplyr", "purrr", "tibble")
RUNM <- data.table(
  mode = MODE, mode_optin = PCS_OPTIN_ENV, real_run_optin_value = OPTIN, decision_basis = PCS_DECISION_BASIS,
  tiers = paste(names(PCS_TIER), PCS_TIER, sep = " = ", collapse = "; "),
  registry_version = PCS_REGISTRY$version, registry_sha256 = PCS_REGISTRY$sha256, registry_freeze_commit = PCS_REGISTRY$freeze_commit,
  registry_frozen_at = PCS_REGISTRY$frozen_at, registry_dir = normalizePath(REG_DIR, winslash = "/", mustWork = FALSE),
  git_commit = commit, git_branch = branch, driver = DRIVER, code_sha256 = paste(names(CODE_SHA), CODE_SHA, sep = "=", collapse = "; "),
  stage29_bundle_id = PCS_STAGE29$bundle_id, stage29_bundle_manifest_sha256 = V29$manifest_sha256,
  stage01_10min_sha256 = PCS_STAGE01$min10$sha256, stage01_1min_sha256 = PCS_STAGE01$min1$sha256,
  measure = PCS_MEASURE, raster_cages = paste(R$.cages$CageEpisodeID, collapse = "; "),
  bootstrap = sprintf("%d stratified resamples (Batch x Condition), seed %d set once before all draws (RNGkind %s); percentile 2.5/97.5", PCS_BOOT$B, PCS_BOOT$seed, paste(RNGkind(), collapse = "/")),
  out_dir = normalizePath(RUN_DIR, winslash = "/", mustWork = FALSE),
  n_gates = nrow(GT), output_protection = "files read-only (Sys.chmod 0444 after the rename); directories not ACL-protected (Stage 29 release practice)",
  started_at = STARTED, computed_at = COMPUTED_AT, finished_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), r_version = R.version.string,
  packages = paste(sprintf("%s %s", pk, vapply(pk, function(p) as.character(utils::packageVersion(p)), "")), collapse = "; "))
README <- c(
  paste0("Stage 29f - post hoc cage-change series (registry v", PCS_REGISTRY$version, ")"),
  paste("decision basis", PCS_DECISION_BASIS),
  paste("commit", commit),
  paste("registry sha256", PCS_REGISTRY$sha256),
  paste("registry", normalizePath(file.path(REG_DIR, PCS_REGISTRY$file), winslash = "/", mustWork = FALSE)),
  paste("Stage 29 bundle", PCS_STAGE29$bundle_id, "manifest sha256", V29$manifest_sha256),
  paste("Stage 01 10-min sha256", PCS_STAGE01$min10$sha256, "; 1-min sha256", PCS_STAGE01$min1$sha256),
  paste0("run mode REAL (run once; a later run is refused while any v", PCS_VERSION, "_* or .tmp_v", PCS_VERSION, "_* folder exists here)"),
  paste("generated_at", RUNM$finished_at),
  "NOT BLIND: an unregistered look of 2026-10-29 at the per-cage-change association and rank stability is disclosed in the registry",
  paste("measure:", PCS_MEASURE),
  "tables/association_by_cage_change.csv: Spearman rho with CombZ after each cage change, SIS and CON, levels all and within_batch, and by sex; stratified bootstrap 95% intervals",
  "tables/association_contrasts.csv: three paired contrasts (front-loading in SIS and in CON; SIS minus CON at CC1) with bootstrap intervals and sign P; no multiplicity correction (descriptive)",
  "tables/rank_stability.csv: Spearman rho of movement between cage changes, per condition, with bootstrap intervals",
  "tables/animal_series.csv, group_series.csv, actogram.csv, cage_raster.csv, cohort_table.csv: descriptive display",
  "tables/registered_tests.csv: the registered Stage 29 tests (Q1, Q2b; TR_by_sex follow-ups) quoted verbatim",
  "audit/output_manifest.csv lists every other file (bytes, sha256); every file is read-only (0444)")
W <- pcs_write_run(OUT_ROOT, RUN, R[names(PCS_TABLE_FILES)], list(gates = GT, inputs = IN, run = RUNM), README)
for (i in seq_len(nrow(W$post_gates))) message(sprintf("  gate %-14s %-96s %s", W$post_gates$stage[i], W$post_gates$gate[i], if (W$post_gates$passed[i]) "PASS" else "FAIL"))
message("Stage 29f REAL complete: ", W$dir, " (output_manifest sha256 ", W$manifest_sha256, ")")
