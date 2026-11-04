# ================================================================
# Frozen-input guard
# MMMSociability
# ================================================================
# The registered runs recorded the sha256 of every input they read; the current runs are listed in MMM_FROZEN_PIN_LISTS
# below. Outcome version ov3 (2026-10-22): the Stage 29 v102, Stage 30 v1.1 and Stage 32 v1.2 lists left the guard after
# Stage 01 and 09 were rerun (they pin the ov2 CombZ table, the Stage 01 10-min table and the Stage 09 ladder input);
# 29b / 29c v1.1 left when ebb_v103 rewrote the bundle registry; each ov3 run is added after it runs. The lists of the
# earlier runs (v101, v102, 29b/29c/30 v1.0 and v1.1, Stage 32 v1.1 and v1.2) stay in their run folders but no longer
# guard the inputs. Outcome version ov4 (2026-10-26): the 29d v1.0 list left first, before the Stage 09 rerun it pins
# (its long-named Stage 09 table made the guard backup path exceed the Windows limit; the whole Stage 09 output was
# backed up instead to analysis_ready/_migration_control/stage09_before_fixed_objects_20261026/ with a receipt); the
# Stage 29 v103, Stage 30 v1.2 and Stage 32 v1.3 lists left after the CombZ producer and Stage 09 were rerun (they pin
# the ov3 CombZ table and Stage 09 ladder input); 29b / 29c v1.2 left when ebb_v104 rewrote the bundle registry; each
# ov4 run is added after it runs.
# Output pin lists in the repository (paths relative to the repository root) pin outputs that no run recorded:
#   Stage 08 HMM outputs     docs/frozen_output_pins/stage08_hmm_states_20261102.csv (the 72 live files of
#                            analysis_ready/analyses/hmm_states/{10min,5min}, rerun 2026-10-22; historical pins and backups retained)
# Some of those inputs are ordinary outputs that a producer stage rewrites in place:
#   Stage 01  analysis_ready/foundations/behavior_metrics/10min_based/all_behavior_metrics.csv
#   Stage 08  analysis_ready/analyses/hmm_states/{10min,5min}/... (every file)
#   Stage 09  analysis_ready/pipeline/09_early_prediction/10min/tables/model_ladder_input.csv
#   Stage 28  analysis_ready/pipeline/28_rfid_behavioral_domains/{5min,10min}/tables/acute_window_*.csv
# A routine rerun would replace the bytes these runs were verified against. On the live project root the guard
#   1. refuses to start a stage that writes a pinned file, unless options(mmm.allow_pinned_overwrite) allows it: TRUE
#      (every stage) or the stage ids, e.g. "08" (environment variable MMM_ALLOW_PINNED_OVERWRITE: 1, or e.g. "08" or
#      "08,28"); with that permission it first copies the pinned
#      files the stage writes to analysis_ready/_migration_control/pinned_inputs_before_stage<id>_<time>/;
#   2. after the stage, re-hashes every pinned file whose size or time stamp changed, and stops if its bytes no
#      longer match the pin without that permission (a byte-identical rewrite passes).
# A sandbox root holds copies, so the guard does nothing there: it applies only when the project root is the root the
# pin lists record, that root under its UNC name (\\server\share\...\same\path), or a name listed in
# options(mmm.live_root_aliases) together with the recorded root (list both spellings, e.g. c(<recorded root>, <alias>)).
#
# Kept outside the frozen code sets and outside behavioral_dynamics_helpers.R on purpose. Needs base R and digest.
# The CombZ producer (Analysis/build_later_outcome_combz.R) is pinned by its git blob and therefore cannot call it.
# ================================================================

# Current mutable inputs are bound to the release of the bound outcome version (ov6 since 2026-11-03; ov5 from 2026-11-02;
# ov4 from 2026-10-26). Outcome version ov6 (2026-11-03): the Stage 29 v105, 29d v1.2, 29e v1.1, 29f v1.1, Stage 30 v1.4 and
# Stage 32 v1.5 lists left the guard before Stage 09 was rerun (they pin the ov5 CombZ table or the Stage 09 outputs, which the
# ov6 reruns of the producer and Stage 09 replace); 29b / 29c v1.4 leave when ebb_v106 rewrites the bundle registry; each ov6
# run is added after it runs (29b / 29c v1.4 left at ebb_v106). Earlier rounds, for the record:
# ov3 from 2026-10-22). Outcome version ov5 (2026-11-02): the Stage 29 v104, 29d v1.1, 29e v1.0, 29f v1.0, Stage 30 v1.3 and
# Stage 32 v1.4 lists left the guard before Stage 09 was rerun (they pin the ov4 CombZ table, the Stage 01 tables or the Stage 09
# outputs, which the ov5 reruns of the producer and Stages 01, 08 and 09 replace); 29b / 29c v1.3 leave when ebb_v105 rewrites
# the bundle registry (they left at ebb_v105); each ov5 run is added after it runs.
# Earlier registered runs and their input lists are retained; replacement
# receipts preserve the former producer outputs under _migration_control.
MMM_FROZEN_PIN_LISTS <- c(
  stage29_v106 = "analysis_ready/pipeline/29_canonical_behavior_releases/v106_dv2_8a776b9/audit/run_inputs.csv",
  stage29b_v15 = "analysis_ready/pipeline/29b_posthoc_con_contrasts/v1.5_2a55a3d/audit/input_hashes.csv",
  stage29c_v15 = "analysis_ready/pipeline/29c_posthoc_movement_combz_fit/v1.5_2a55a3d/audit/input_hashes.csv",
  stage29d_v13 = "analysis_ready/pipeline/29d_posthoc_reporting_statistics/v1.3_2a55a3d/audit/input_hashes.csv",
  stage29d_v14 = "analysis_ready/pipeline/29d_posthoc_reporting_statistics/v1.4_ae47cec/audit/input_hashes.csv",   # 2026-11-04: same data as v1.3 plus the 29e / 29f / v1.3 run tables it reads
  stage29f_v12 = "analysis_ready/pipeline/29f_posthoc_cage_change_series/v1.2_2a55a3d/audit/input_hashes.csv",
  stage29e_v12 = "analysis_ready/pipeline/29e_posthoc_prediction_ladder/v1.2_2a55a3d/audit/input_hashes.csv",
  stage30_v15 = "analysis_ready/pipeline/30_exploratory_screen/v1.5_a37ecc3/audit/input_hashes.csv",
  stage32_v16 = "analysis_ready/pipeline/32_behavior_exposure_adaptation/v1.6_213f4f0/audit/input_hashes.csv")
# Same format (input = absolute path on the recorded root, sha256), read from the repository: always present, so the
# protection cannot be lost with a file on the data drive. Like every pin list, they apply only on the recorded root.
MMM_REPO_PIN_LISTS <- c(
  stage08_hmm_20261102 = "docs/frozen_output_pins/stage08_hmm_states_20261102.csv")   # the ov5 rerun; 20261022, 20261019 and 20260922 stay as history

# Output folders (relative to the project root) of the stages that write pinned files. A stage that knows its actual
# output folder passes it instead (Stage 01 honours options(mmm.derived_metrics_dir), e.g. for the cookie data).
MMM_PINNED_WRITER_ROOTS <- list(
  "01" = "analysis_ready/foundations/behavior_metrics",
  "08" = "analysis_ready/analyses/hmm_states",
  "09" = "analysis_ready/pipeline/09_early_prediction",
  "28" = "analysis_ready/pipeline/28_rfid_behavioral_domains")
# Stages whose scripts call the guard themselves (before their first write and at their end); the runner leaves them
# to it. Stage 09 is treated as registered and is not edited: the runner guards it.
MMM_SELF_GUARDED_STAGES <- c("01", "08", "28")

.mmm_fg_norm <- function(p) tolower(sub("/+$", "", gsub("\\\\", "/", p)))

# TRUE when two normalised roots name the same folder: identical, both listed as aliases, or a drive path and its UNC
# name (the UNC root ends with the drive path minus its drive letter).
.mmm_fg_same_place <- function(a, b, aliases = character(0)) {
  if (identical(a, b) || (a %in% aliases && b %in% aliases)) return(TRUE)
  unc_of <- function(u, d) startsWith(u, "//") && grepl("^[a-z]:/.", d) && endsWith(u, substring(d, 3L))
  unc_of(a, b) || unc_of(b, a)
}

#' TRUE when the caller allowed pinned files to be replaced: options(mmm.allow_pinned_overwrite = TRUE) or the
#' environment variable MMM_ALLOW_PINNED_OVERWRITE=1 for every stage; a stage id such as "08" (option: a character
#' vector; variable: comma-separated) for that stage only.
mmm_pinned_overwrite_allowed <- function(stage = NULL) {
  opt <- getOption("mmm.allow_pinned_overwrite", FALSE)
  env <- Sys.getenv("MMM_ALLOW_PINNED_OVERWRITE", unset = "")
  if (isTRUE(opt) || identical(env, "1")) return(TRUE)
  if (is.null(stage)) return(FALSE)
  ids <- c(if (is.character(opt)) opt, if (nzchar(env)) trimws(strsplit(env, ",", fixed = TRUE)[[1]]))
  stage %in% ids
}

# Absolute paths of the repository pin lists; a missing one stops the guard (fails closed).
.mmm_fg_repo_lists <- function(repo_pin_lists = MMM_REPO_PIN_LISTS) {
  if (!length(repo_pin_lists)) return(character(0))
  repo <- if (exists("MMM_REPO_ROOT", envir = globalenv(), inherits = FALSE)) get("MMM_REPO_ROOT", envir = globalenv()) else getwd()
  p <- file.path(repo, repo_pin_lists); names(p) <- names(repo_pin_lists)
  if (!all(file.exists(p))) stop("Repository pin list missing (run from the repository root): ", paste(p[!file.exists(p)], collapse = ", "), call. = FALSE)
  p
}

#' Pinned derived files (under analysis_ready/) of the frozen runs, mapped onto project_root.
#'
#' NULL when project_root is not the root that the pin lists record (a sandbox or test root holds copies) or when no
#' pin list exists under it. One row per file: rel, path, sha256 and the pin lists naming it.
mmm_frozen_guard_pins <- function(project_root, pin_lists = MMM_FROZEN_PIN_LISTS,
                                  aliases = getOption("mmm.live_root_aliases", character(0)), repo_pin_lists = MMM_REPO_PIN_LISTS) {
  lists <- c(file.path(project_root, pin_lists), .mmm_fg_repo_lists(repo_pin_lists))
  list_names <- c(names(pin_lists), names(repo_pin_lists))
  have <- file.exists(lists)
  if (!any(have)) return(NULL)
  rows <- lapply(which(have), function(i) {
    x <- utils::read.csv(lists[i], stringsAsFactors = FALSE, check.names = FALSE, colClasses = "character")
    if (!all(c("input", "sha256") %in% names(x))) stop("Pin list without input/sha256 columns: ", lists[i], call. = FALSE)
    data.frame(pin_list = list_names[i], input = x$input, sha256 = tolower(x$sha256), stringsAsFactors = FALSE)
  })
  pins <- do.call(rbind, rows)
  root <- .mmm_fg_norm(project_root)
  aliases <- .mmm_fg_norm(aliases)
  # each recorded path splits into its root and analysis_ready/...; keep the files whose root is this project root
  input <- gsub("\\\\", "/", pins$input)
  at <- regexpr("/analysis_ready/", tolower(input), fixed = TRUE)
  rec_root <- ifelse(at > 0L, .mmm_fg_norm(substr(input, 1L, at - 1L)), NA_character_)
  same <- !is.na(rec_root) & vapply(rec_root, function(r) !is.na(r) && .mmm_fg_same_place(r, root, aliases), logical(1),
                                    USE.NAMES = FALSE)
  if (!any(same)) return(NULL)
  pins <- pins[same, , drop = FALSE]
  pins$rel <- substring(input[same], at[same] + 1L)
  key <- tolower(pins$rel)
  conflict <- tapply(pins$sha256, key, function(s) length(unique(s)) > 1L)
  if (any(conflict)) stop("Pin lists disagree on the sha256 of: ", paste(names(conflict)[conflict], collapse = "; "), call. = FALSE)
  out <- data.frame(rel = pins$rel[!duplicated(key)], sha256 = pins$sha256[!duplicated(key)], stringsAsFactors = FALSE)
  out$pin_lists <- vapply(tolower(out$rel), function(k) paste(sort(unique(pins$pin_list[key == k])), collapse = ","), "",
                          USE.NAMES = FALSE)
  out$path <- file.path(project_root, out$rel)
  out
}

.mmm_fg_sha <- function(p) if (file.exists(p)) digest::digest(file = p, algo = "sha256") else NA_character_

# TRUE for each path that lies inside one of the folders in roots (none when roots is empty).
.mmm_fg_under <- function(paths, roots) {
  hit <- logical(length(paths))
  for (r in .mmm_fg_norm(roots)) hit <- hit | startsWith(.mmm_fg_norm(paths), paste0(r, "/"))
  hit
}

#' Check before a stage runs. Returns a snapshot for mmm_frozen_guard_after(), or NULL when the guard does not apply.
#'
#' Stops when the stage writes pinned files on the live root without permission. With permission it copies those
#' files to analysis_ready/_migration_control/ first. output_roots: the folders the stage writes into (absolute);
#' default MMM_PINNED_WRITER_ROOTS[[stage]] under project_root, none for other stages.
mmm_frozen_guard_before <- function(stage, project_root = mmm_project_root(), output_roots = NULL) {
  pins <- mmm_frozen_guard_pins(project_root)
  if (is.null(pins)) return(invisible(NULL))
  if (is.null(output_roots) && !is.null(MMM_PINNED_WRITER_ROOTS[[stage]]))
    output_roots <- file.path(project_root, MMM_PINNED_WRITER_ROOTS[[stage]])
  hit <- pins[.mmm_fg_under(pins$path, output_roots), , drop = FALSE]
  allowed <- mmm_pinned_overwrite_allowed(stage)
  if (nrow(hit) && !allowed) {
    # The remedy comes first: R truncates a printed error message after getOption("warning.length") (1000) bytes.
    stop("Stage ", stage, " rewrites ", nrow(hit), " file(s) that frozen runs pinned by sha256. Run it in a sandbox root ",
         "(MMM_BEHAVIOR_PROJECT_ROOT), or set options(mmm.allow_pinned_overwrite = \"", stage, "\") after deciding to replace ",
         "the pinned bytes (the guard then backs them up first). Files:\n  ",
         paste0(hit$rel, " [", hit$pin_lists, "]", collapse = "\n  "), call. = FALSE)
  }
  if (nrow(hit)) {
    backup <- file.path(project_root, "analysis_ready", "_migration_control",
                        sprintf("pinned_inputs_before_stage%s_%s", stage, format(Sys.time(), "%Y%m%d_%H%M%S")))
    present <- hit[file.exists(hit$path), , drop = FALSE]
    dest <- file.path(backup, present$rel)
    # R cannot write paths of 260+ characters on this host (folders: 248+); refuse before copying anything (e.g. a UNC root).
    if (.Platform$OS.type == "windows" && length(dest) && (max(nchar(dest)) >= 260L || max(nchar(dirname(dest))) >= 248L))
      stop("Backup paths exceed the Windows path limit (", max(nchar(dest)), " characters); nothing was copied. ",
           "Use the drive-letter form of the project root instead of its UNC name.", call. = FALSE)
    for (i in seq_len(nrow(present))) {
      dir.create(dirname(dest[i]), recursive = TRUE, showWarnings = FALSE)
      if (!file.copy(present$path[i], dest[i], copy.date = TRUE)) stop("Backup failed: ", present$path[i], call. = FALSE)
    }
    present$sha256_backup <- vapply(file.path(backup, present$rel), .mmm_fg_sha, "", USE.NAMES = FALSE)
    if (nrow(present)) utils::write.csv(present[, c("rel", "sha256", "sha256_backup", "pin_lists")],
                                        file.path(backup, "backup_manifest.csv"), row.names = FALSE)
    message("frozen-input guard: stage ", stage, " may replace ", nrow(hit), " pinned file(s) (mmm.allow_pinned_overwrite); ",
            nrow(present), " backed up to ", backup)
  }
  info <- file.info(pins$path, extra_cols = FALSE)
  pins$size <- info$size
  pins$mtime <- as.numeric(info$mtime)
  attr(pins, "stage") <- stage
  attr(pins, "allowed") <- allowed && nrow(hit) > 0L
  invisible(pins)
}

#' Check after a stage ran: every pinned file whose size or time stamp changed must still match its pin.
mmm_frozen_guard_after <- function(snapshot) {
  if (is.null(snapshot)) return(invisible(TRUE))
  info <- file.info(snapshot$path, extra_cols = FALSE)
  touched <- !mapply(identical, info$size, snapshot$size) | !mapply(identical, as.numeric(info$mtime), snapshot$mtime)
  if (!any(touched)) return(invisible(TRUE))
  t <- snapshot[touched, , drop = FALSE]
  t$sha_now <- vapply(t$path, .mmm_fg_sha, "", USE.NAMES = FALSE)
  same <- !is.na(t$sha_now) & t$sha_now == t$sha256
  stage <- attr(snapshot, "stage")
  if (any(same)) message("frozen-input guard: stage ", stage, " rewrote ", sum(same), " pinned file(s) with identical bytes")
  if (any(!same)) {
    head <- paste0("Stage ", stage, " changed ", sum(!same), " pinned file(s); the frozen runs no longer match them.")
    lst <- paste0(t$rel[!same], " [", t$pin_lists[!same], "] pinned ", substr(t$sha256[!same], 1, 8), ", now ",
                  ifelse(is.na(t$sha_now[!same]), "missing", substr(t$sha_now[!same], 1, 8)), collapse = "\n  ")
    if (isTRUE(attr(snapshot, "allowed"))) {
      warning(head, " Record the replacement in docs/BEHAVIOR_OUTPUT_ACTIVATION_RECORD.md. Files:\n  ", lst, call. = FALSE)
    } else {
      stop(head, " Restore the pinned bytes before any frozen run is verified again. Files:\n  ", lst, call. = FALSE)
    }
  }
  invisible(!any(!same))
}
