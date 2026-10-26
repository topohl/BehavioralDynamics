# ================================================================
# Stage 30 registry v1.3: build from the frozen v1.0 and freeze (re-registration on outcome version ov4)
# MMMSociability -- Analysis/_supporting/stage30_registry_v1_3.R
# ================================================================
# Registry v1.3 is the frozen v1.0 (docs/stage30/stage30_registry_v1.0.json, sha256 5c252bf6...; run v1.0_be71e2f) with
# exactly the changes v1.1 and v1.2 made (Analysis/_supporting/stage30_registry_v1_1.R and _v1_2.R; frozen v1.1 sha256
# 236f9868..., run v1.1_8f47527 on ov2; frozen v1.2 sha256 2e119a8e..., run v1.2_30c7000 on ov3), now for outcome version
# ov4 (user decision 2026-10-26: novel object scored with fixed objects, rerun every registered analysis; erratum E15):
#   * meta: version 1.3, the re-registration record, the outcome-contact disclosure, companion and freeze times;
#   * populations: the RES / SUS counts (SIS_CC1 by batch; COOKIE_SIS, _F, _M), recomputed from the bound CombZ table;
#   * stage29_release, data$cc1_cc4$gate and the never_in_a_family carry-over note: the config v1.0.4 release (ebb_v104).
# Hypotheses, families, inference, measures, sensitivities and classification rules are not touched (checked).
# It fits nothing and computes no outcome association; the counts are design facts, as in v1.0 to v1.2 (no RES/SUS label
# changes under ov4, so they equal the v1.2 strings).
#
# Modes (run from the repository root):
#   --selfcheck  counts from MMM_STAGE30_S29_RELEASE_DIR (the v1.0.3 release v103_dv2_78a6c60) and the CombZ table in
#                MMM_STAGE30_OUTCOME_TABLE (the ov3 table, default: the canonical table while it is still ov3) must equal
#                the frozen v1.2 strings exactly; writes nothing.
#   --build      MMM_STAGE30_S29_RELEASE_DIR = the config v1.0.4 release (v104_dv2_<commit7>); the canonical CombZ table
#                must be the release outcome version of the config; writes docs/stage30/stage30_registry_v1.3.json and
#                STAGE30_REGISTRY_v1.3.md (status FROZEN, frozen_at now) into the repository only. Commit both alone next.
#   --freeze     after that commit: copies both to analysis_ready/canonical/stage30_registry/v1.3/ with REGISTRY_SHA256.txt
#                and FREEZE_RECORD.csv (read-only); refuses if the folder exists or the files are not committed and clean.
#                MMM_STAGE30_DECISIONS_FILE = the user-decision record to bind (copied hash only).
# ================================================================

suppressPackageStartupMessages({ library(data.table); library(jsonlite); library(digest) })
MODE <- commandArgs(trailingOnly = TRUE)
if (length(MODE) != 1L || !MODE %in% c("--selfcheck", "--build", "--freeze")) stop("Usage: --selfcheck | --build | --freeze", call. = FALSE)
source(file.path(getwd(), "Analysis", "_pipeline_setup.R"))
for (h in c("project_paths.R", "behavior_analysis_config.R", "behavior_config_identity.R")) source_mmm_helper(h)
sha <- function(f) digest::digest(file = f, algo = "sha256")
git <- function(...) system2("git", c("-C", shQuote(MMM_REPO_ROOT), ...), stdout = TRUE, stderr = TRUE)
ROOT <- mmm_project_root(); AR <- file.path(ROOT, "analysis_ready"); EP <- mmm_endpoint_source_root(ROOT)
V10 <- file.path(MMM_REPO_ROOT, "docs", "stage30", "stage30_registry_v1.0.json")
V11 <- file.path(MMM_REPO_ROOT, "docs", "stage30", "stage30_registry_v1.1.json")
V12 <- file.path(MMM_REPO_ROOT, "docs", "stage30", "stage30_registry_v1.2.json")
V13 <- file.path(MMM_REPO_ROOT, "docs", "stage30", "stage30_registry_v1.3.json")
MD13 <- file.path(MMM_REPO_ROOT, "docs", "stage30", "STAGE30_REGISTRY_v1.3.md")
V10_SHA <- "5c252bf699bc0f517c5508854d710bbaa014d4b6fe98d128eb0071bde89dd05e"
V11_SHA <- "236f98682a2d8f671601d7eb00ac67cba8a9cc3925c26d75cc23f661f085af1a"
V12_SHA <- "2e119a8e07748085fae19525f8dd12fb01d4d812b89507725e7183b8339f57c1"
CANON <- file.path(AR, "canonical", "later_outcome_combz", "tables", "later_outcome_combz_animal_level.csv")
COOKIE <- file.path(ROOT, "MMMSociability", "data_versions", "cookie_postEPM_v1", "animals.csv")
REG_OUT <- file.path(AR, "canonical", "stage30_registry", "v1.3")
if (!identical(sha(V10), V10_SHA)) stop("docs/stage30/stage30_registry_v1.0.json is not the frozen v1.0.", call. = FALSE)
if (!identical(sha(V11), V11_SHA)) stop("docs/stage30/stage30_registry_v1.1.json is not the frozen v1.1.", call. = FALSE)
if (!identical(sha(V12), V12_SHA)) stop("docs/stage30/stage30_registry_v1.2.json is not the frozen v1.2.", call. = FALSE)
reg <- jsonlite::fromJSON(V10, simplifyVector = FALSE)
reg11 <- jsonlite::fromJSON(V11, simplifyVector = FALSE)
reg12 <- jsonlite::fromJSON(V12, simplifyVector = FALSE)

# ---------------------------------------------------------------- counts (design facts) from the bound inputs
counts <- function(release_dir, combz_file) {
  w <- fread(file.path(release_dir, "tables", "canonical_window_metrics.csv"), select = c("AnimalNum", "CC", "Batch"),
             colClasses = list(character = "AnimalNum"))
  cz <- fread(combz_file, select = c("AnimalNum", "experimental_condition", "outcome_group"), colClasses = list(character = "AnimalNum"))
  w[, AnimalNum := canonical_animal_id(AnimalNum)]; cz[, AnimalNum := canonical_animal_id(AnimalNum)]
  s <- merge(unique(w[CC == "CC1", .(AnimalNum, Batch)]), cz, by = "AnimalNum")[experimental_condition == "SIS"]
  if (nrow(s) != reg$populations$SIS_CC1$n_animals) stop("SIS CC1 animals: ", nrow(s), ", registry ", reg$populations$SIS_CC1$n_animals, call. = FALSE)
  rs <- function(d, b) sprintf("%d/%d", d[Batch == b & outcome_group == "RES", .N], d[Batch == b & outcome_group == "SUS", .N])
  by_batch <- c(stats::setNames(lapply(paste0("B", 1:6), function(b) rs(s, b)), paste0("B", 1:6)),
                list(total = sprintf("%d/%d", s[outcome_group == "RES", .N], s[outcome_group == "SUS", .N]), note = "RES/SUS counts only"))
  ck <- fread(COOKIE, select = c("AnimalNum", "pop_COOKIE_SIS", "pop_COOKIE_SIS_F", "pop_COOKIE_SIS_M"), colClasses = "character")
  ck[, AnimalNum := canonical_animal_id(AnimalNum)]
  ck <- merge(ck, merge(cz, unique(w[, .(AnimalNum, Batch)]), by = "AnimalNum", all.x = TRUE), by = "AnimalNum", all.x = TRUE)
  pop <- function(flag) { d <- ck[get(flag) == "TRUE"]; if (anyNA(d$outcome_group) || any(d$outcome_group == "CON")) stop(flag, ": CON or unlabelled animal", call. = FALSE); d }
  tot <- function(d) sprintf("RES %d, SUS %d", d[outcome_group == "RES", .N], d[outcome_group == "SUS", .N])
  bat <- function(d, bs) paste(vapply(bs, function(b) paste(b, rs(d, b)), ""), collapse = ", ")
  m <- pop("pop_COOKIE_SIS_M"); b2_sus <- m[Batch == "B2" & outcome_group == "SUS", .N]
  if (b2_sus > 3L) stop("B2 now has ", b2_sus, " SUS males; the v1.0 note on male within-batch information no longer applies: edit by hand.", call. = FALSE)
  list(SIS_CC1 = by_batch,
       COOKIE_SIS = tot(pop("pop_COOKIE_SIS")),
       COOKIE_SIS_F = paste0(tot(pop("pop_COOKIE_SIS_F")), " (", bat(pop("pop_COOKIE_SIS_F"), c("B3", "B4", "B6")), ")"),
       COOKIE_SIS_M = paste0(tot(m), " (", bat(m, c("B2", "B5")), "); within-batch RES-SUS information in males comes mainly from B5 because B2 has only ",
                             b2_sus, " SUS"))
}
current <- function(r) list(SIS_CC1 = r$populations$SIS_CC1$res_sus_counts_by_batch, COOKIE_SIS = r$populations$COOKIE_SIS$group_counts,
                            COOKIE_SIS_F = r$populations$COOKIE_SIS_F$group_counts, COOKIE_SIS_M = r$populations$COOKIE_SIS_M$group_counts)
rel <- Sys.getenv("MMM_STAGE30_S29_RELEASE_DIR")
if (MODE != "--freeze" && !dir.exists(rel)) stop("MMM_STAGE30_S29_RELEASE_DIR is not a Stage 29 release folder: ", rel, call. = FALSE)

if (MODE == "--selfcheck") {
  tab <- Sys.getenv("MMM_STAGE30_OUTCOME_TABLE", CANON)
  got <- counts(rel, tab); want <- current(reg12)
  ok <- identical(got$SIS_CC1, want$SIS_CC1) && identical(got[-1], want[-1])
  for (k in names(want)) message(k, ": v1.2 ", paste(unlist(want[[k]]), collapse = " | "), "\n   now ", paste(unlist(got[[k]]), collapse = " | "))
  if (!ok) stop("SELFCHECK FAILED: the counts from these inputs differ from the frozen v1.2 strings.", call. = FALSE)
  message("SELFCHECK PASS: the v1.2 population counts reproduce exactly from ", basename(rel), " and ", tab, " (", sha(tab), ")")
}

if (MODE == "--build") {
  OV <- mmm_ov_resolve(MMM_BEHAVIOR_CONFIG)
  invisible(mmm_ov_verify_table(OV, CANON))
  rm <- fread(file.path(rel, "audit", "run_manifest.csv"), colClasses = "character")
  if (!identical(rm$run_mode, "RELEASE") || !identical(rm$outcome_version, OV$id) || !identical(rm$config_version, MMM_BEHAVIOR_CONFIG$meta$config_version))
    stop("The Stage 29 folder is not the RELEASE run of config v", MMM_BEHAVIOR_CONFIG$meta$config_version, " on outcome version ", OV$id, call. = FALSE)
  if (!identical(OV$id, "ov4_fixed_objects") || !identical(MMM_BEHAVIOR_CONFIG$meta$config_version, "1.0.4"))
    stop("v1.3 is the re-registration on config v1.0.4 / outcome version ov4_fixed_objects.", call. = FALSE)
  if (file.exists(V13) || file.exists(MD13)) stop("docs/stage30 already holds a v1.3 registry; never rebuilt.", call. = FALSE)
  got <- counts(rel, CANON); v10 <- current(reg); v11 <- current(reg11); v12 <- current(reg12)
  if (!identical(got, v12)) stop("The RES/SUS counts differ from v1.2; ov4 changes no label: stop and check.", call. = FALSE)
  ref <- file.path(rel, "tables", "canonical_window_metrics.csv"); ref_sha <- sha(ref)
  bundle <- Sys.getenv("MMM_STAGE30_EBB_ID"); if (!grepl("^ebb_v104_[0-9]{8}_[0-9a-f]{7}$", bundle)) stop("MMM_STAGE30_EBB_ID = the ebb_v104 bundle id", call. = FALSE)
  now <- Sys.time(); n <- reg
  n$meta$version <- "1.3"; n$meta$status <- "FROZEN"; n$meta$prepared <- format(now, "%Y-%m-%d")
  n$meta$supersedes <- paste("stage30_registry_v1.2.json (FROZEN", reg12$meta$frozen_at, ", sha256", V12_SHA, "; REAL run v1.2_30c7000 on outcome version ov3)",
                             "and stage30_registry_v1.1.json (FROZEN", reg11$meta$frozen_at, ", sha256", V11_SHA, "; REAL run v1.1_8f47527 on outcome version ov2),",
                             "both re-registrations of stage30_registry_v1.0.json (FROZEN 2026-09-29T11:21:10+0200, sha256", V10_SHA,
                             "; REAL run v1.0_be71e2f on outcome version ov1)")
  n$meta$companion <- "STAGE30_REGISTRY_v1.3.md"
  n$meta$reregistration <- list(
    reason = paste("erratum E15 (docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md): the endpoint workbook was corrected upstream on 2026-10-26: every novel-object",
                   "video was scored with the two objects held at fixed positions (their tracked keypoints could jump onto the other object during",
                   "contact); the NOR component and CombZ of almost every animal change slightly and the CON thresholds move; no RES/SUS label changes"),
    decision = "user decision 2026-10-26: 'please do fixed object rescoring and adjust downstream analyses' (rerun every registered analysis on the new outcome)",
    unchanged = "hypotheses, families, inference, measures, sensitivities, classification rules, populations other than their RES/SUS counts, run rules",
    changed = "meta; populations RES/SUS counts; stage29_release; data$cc1_cc4$gate; multiplicity$never_in_a_family carry-over note",
    outcome_version = OV$id, combz_table_sha256 = OV$combz_table_sha256)
  n$meta$outcome_contact_before_freeze <- paste("the v1.0, v1.1 and v1.2 REAL screens (runs v1.0_be71e2f, v1.1_8f47527 and v1.2_30c7000; outcome versions",
                                                "ov1, ov2 and ov3) were computed and seen; the RES/SUS labels of ov4 equal those of ov3; no Stage 30 CombZ",
                                                "association on outcome version ov4 was computed or inspected")
  n$meta$disclosure <- c(n$meta$disclosure, list(
    "re-registered on the corrected outcome after the v1.0 results had been seen (user decision 2026-10-17; v1.1)",
    "re-registered on outcome version ov3 after the v1.0 and v1.1 results had been seen (user decisions 2026-10-21/22; v1.2)",
    "re-registered on outcome version ov4 after the v1.0, v1.1 and v1.2 results had been seen (user decision 2026-10-26; v1.3)"))
  n$meta$frozen_on <- format(now, "%Y-%m-%d"); n$meta$frozen_at <- format(now, "%Y-%m-%dT%H:%M:%S%z")
  n$populations$SIS_CC1$res_sus_counts_by_batch <- got$SIS_CC1
  n$populations$COOKIE_SIS$group_counts <- got$COOKIE_SIS
  n$populations$COOKIE_SIS_F$group_counts <- got$COOKIE_SIS_F
  n$populations$COOKIE_SIS_M$group_counts <- got$COOKIE_SIS_M
  rel_name <- basename(rel)
  n$stage29_release <- list(
    status = "executed before this freeze (release on outcome version ov4, user decision 2026-10-26)",
    config = paste("v1.0.4 outcome-version binding (release = ov4_fixed_objects, CombZ table sha256", OV$combz_table_sha256,
                   "); analytic parent v1.0.0 33d22430...; data version v2_cage_label_correction_2026-09-28 (manifest sha bb33a111...)"),
    stage29_run = paste0("analysis_ready/pipeline/29_canonical_behavior_releases/", rel_name, "/ (RELEASE mode; immutable, read-only)"),
    bundle = bundle,
    preserved = c(reg$stage29_release$preserved, list("config v1.0.1 and the v101_dv2_b2ce507 run behind ebb_v101_20260929_b2ce507 (outcome version ov1)",
                                                      "config v1.0.2 and the v102_dv2_a46be6a run behind ebb_v102_20261019_677ed97 (outcome version ov2)",
                                                      "config v1.0.3 and the v103_dv2_78a6c60 run behind ebb_v103_20261022_26de745 (outcome version ov3)")),
    release_record = "docs/STAGE29_RELEASE_v1.0.4_ov4.md",
    manuscript_facing = "the release on outcome version ov4")
  n$data$cc1_cc4$gate <- paste0("Stage 30 recomputation of the canonical window metrics on v2 must equal, on the measure columns (tolerance 1e-9), the Stage 29 ",
                                "config v1.0.4 release table with sha256 ", ref_sha, " (analysis_ready/pipeline/29_canonical_behavior_releases/", rel_name,
                                "/tables/canonical_window_metrics.csv; the measure columns are group-blind and equal those of the v1.0 reference table)")
  nf <- vapply(n$multiplicity$never_in_a_family, function(x) if (is.character(x)) x else "", "")
  k <- grep("manuscript-facing v1.0.1 / data version v2 release (ebb_v101)", nf, fixed = TRUE)
  if (length(k) != 1L) stop("multiplicity$never_in_a_family carry-over note not found once.", call. = FALSE)
  n$multiplicity$never_in_a_family[[k]] <- sub("manuscript-facing v1.0.1 / data version v2 release (ebb_v101)",
                                               paste0("manuscript-facing v1.0.4 / data version v2 / outcome version ov4 release (", bundle, ")"), nf[k], fixed = TRUE)
  # nothing outside the declared nodes changed
  touched <- c("meta", "populations", "stage29_release", "data", "multiplicity")
  for (s in setdiff(names(reg), touched)) if (!identical(reg[[s]], n[[s]])) stop("Section ", s, " changed.", call. = FALSE)
  pp <- setdiff(names(reg$populations), c("SIS_CC1", "COOKIE_SIS", "COOKIE_SIS_F", "COOKIE_SIS_M"))
  if (!identical(reg$populations[pp], n$populations[pp])) stop("A population other than the RES/SUS counts changed.", call. = FALSE)
  if (!identical(reg$data[setdiff(names(reg$data), "cc1_cc4")], n$data[setdiff(names(n$data), "cc1_cc4")]) ||
      !identical(reg$data$cc1_cc4[setdiff(names(reg$data$cc1_cc4), "gate")], n$data$cc1_cc4[setdiff(names(n$data$cc1_cc4), "gate")]))
    stop("A data entry other than cc1_cc4$gate changed.", call. = FALSE)
  if (!identical(reg$multiplicity[setdiff(names(reg$multiplicity), "never_in_a_family")], n$multiplicity[setdiff(names(n$multiplicity), "never_in_a_family")]))
    stop("A multiplicity entry other than the carry-over note changed.", call. = FALSE)
  # the analytic sections equal those of the frozen v1.1 and v1.2 as well
  for (s in setdiff(names(reg11), touched)) if (!identical(reg11[[s]], n[[s]])) stop("Section ", s, " differs from the frozen v1.1.", call. = FALSE)
  for (s in setdiff(names(reg12), touched)) if (!identical(reg12[[s]], n[[s]])) stop("Section ", s, " differs from the frozen v1.2.", call. = FALSE)
  writeLines(jsonlite::toJSON(n, auto_unbox = TRUE, pretty = TRUE, digits = NA, null = "null"), V13, useBytes = TRUE)
  back <- jsonlite::fromJSON(V13, simplifyVector = FALSE)
  if (!identical(back$hypotheses, reg$hypotheses) || !identical(back$inference, reg$inference)) stop("JSON round trip changed hypotheses or inference.", call. = FALSE)
  line <- function(k) sprintf("| %s | %s | %s | %s | %s |", k, paste(unlist(v10[[k]]), collapse = "; "), paste(unlist(v11[[k]]), collapse = "; "),
                              paste(unlist(v12[[k]]), collapse = "; "), paste(unlist(got[[k]]), collapse = "; "))
  writeLines(c(
    "# Stage 30 registry v1.3 (companion to stage30_registry_v1.3.json; the JSON is authoritative)", "",
    paste0("**Status.** FROZEN ", n$meta$frozen_at, ". Re-registration of v1.0 on outcome version ov4; supersedes ", n$meta$supersedes, "."), "",
    paste("**Reason.**", n$meta$reregistration$reason, "."), paste("**Decision.**", n$meta$reregistration$decision, "."), "",
    paste("**Unchanged.**", n$meta$reregistration$unchanged, "(the v1.0 companion STAGE30_REGISTRY_v1.0.md describes them)."), "",
    "**Changed.**", "",
    paste0("- Outcome: version ", OV$id, ", CombZ table sha256 ", OV$combz_table_sha256, "."),
    paste0("- Stage 29 release: ", rel_name, ", bundle ", bundle, "; reference table sha256 ", ref_sha, "."),
    "- RES/SUS counts:", "", "| population | v1.0 | v1.1 | v1.2 | v1.3 |", "|---|---|---|---|---|",
    line("SIS_CC1"), line("COOKIE_SIS"), line("COOKIE_SIS_F"), line("COOKIE_SIS_M"), "",
    paste("**Outcome contact before this freeze.**", n$meta$outcome_contact_before_freeze, ".")), MD13, useBytes = TRUE)
  message("Built ", V13, " (", sha(V13), ") and ", MD13, ". Commit both ALONE, then run --freeze.")
}

if (MODE == "--freeze") {
  for (f in c(V13, MD13)) if (!file.exists(f)) stop("Missing ", f, "; run --build first.", call. = FALSE)
  dirty <- git("status", "--porcelain", "--untracked-files=all", "--", "docs/stage30")
  if (length(dirty)) stop("docs/stage30 is not committed and clean:\n", paste(dirty, collapse = "\n"), call. = FALSE)
  if (dir.exists(REG_OUT)) stop("Frozen v1.3 registry folder exists (immutable): ", REG_OUT, call. = FALSE)
  rel <- Sys.getenv("MMM_STAGE30_S29_RELEASE_DIR"); dec <- Sys.getenv("MMM_STAGE30_DECISIONS_FILE")
  if (!dir.exists(rel) || !file.exists(dec)) stop("Set MMM_STAGE30_S29_RELEASE_DIR and MMM_STAGE30_DECISIONS_FILE.", call. = FALSE)
  v13 <- jsonlite::fromJSON(V13, simplifyVector = FALSE)
  if (!identical(v13$meta$status, "FROZEN") || !identical(v13$meta$version, "1.3")) stop("The v1.3 JSON is not status FROZEN, version 1.3.", call. = FALSE)
  commit <- git("rev-parse", "HEAD")[1]
  reg_commit <- git("log", "-1", "--format=%H", "--", "docs/stage30/stage30_registry_v1.3.json")[1]
  dir.create(REG_OUT, recursive = TRUE)
  file.copy(V13, file.path(REG_OUT, basename(V13))); file.copy(MD13, file.path(REG_OUT, basename(MD13)))
  if (!identical(sha(V13), sha(file.path(REG_OUT, basename(V13)))) || !identical(sha(MD13), sha(file.path(REG_OUT, basename(MD13)))))
    stop("Registry copy is not byte-identical.", call. = FALSE)
  ev <- "C:/Users/topohl/Documents/e9_behavior_rationalization_audit_2026-09-27/stage30_sleep_cookie"
  fn <- function(p) file.path(MMM_REPO_ROOT, p)
  items <- c(registry_json = file.path(REG_OUT, basename(V13)), registry_md = file.path(REG_OUT, basename(MD13)),
             sus_list = file.path(EP, "sus_animals.csv"), con_list = file.path(EP, "con_animals.csv"), combz_table = CANON,
             v2_manifest = file.path(ROOT, "MMMSociability", "data_versions", "v2_cage_label_correction_2026-09-28", "MANIFEST_SHA256.csv"),
             cookie_manifest_staged = file.path(ev, "evidence", "wfE", "E2_cookie_dataset", "staged", "cookie_postEPM_v1", "MANIFEST_SHA256.csv"),
             cc1_cc4_reference_table = file.path(rel, "tables", "canonical_window_metrics.csv"),
             movement_wrapper = fn("Functions/stage30_movement.R"), inference_engine = fn("Functions/rfid_canonical_inference.R"),
             event_stream = fn("Functions/rfid_event_stream.R"), binfree_metrics = fn("Functions/rfid_binfree_metrics.R"),
             config_at_freeze = fn("Functions/behavior_analysis_config.R"),
             calibration_manifest = file.path(ev, "evidence", "wfE", "E4_registry_audit", "e4_99_manifest_sha256.csv"),
             decisions_round5 = file.path(ev, "evidence", "wfE", "USER_DECISIONS_2026-09-29_round5.txt"),
             decisions_round6 = file.path(ev, "evidence", "wfE", "USER_DECISIONS_2026-09-29_round6_POOL_estimation_only.txt"),
             decisions_v1_3 = dec)
  miss <- items[!file.exists(items)]; if (length(miss)) stop("Missing freeze inputs: ", paste(miss, collapse = ", "), call. = FALSE)
  at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  rec <- data.table(item = names(items), path = unname(items), sha256 = vapply(items, sha, ""), bytes = file.size(items),
                    repo_head_at_freeze = commit, frozen_at = at, registry_commit = reg_commit)
  rec[item %in% c("registry_json", "registry_md"), path := basename(path)]
  fwrite(rec, file.path(REG_OUT, "FREEZE_RECORD.csv"))
  writeLines(c(paste("# Stage 30 registry v1.3 - FROZEN", v13$meta$frozen_at),
               paste0(rec[item == "registry_json", sha256], "  ", basename(V13)), paste0(rec[item == "registry_md", sha256], "  ", basename(MD13))),
             file.path(REG_OUT, "REGISTRY_SHA256.txt"))
  Sys.chmod(list.files(REG_OUT, full.names = TRUE), mode = "0444")
  message("Frozen ", REG_OUT, "\n  S30SC_REGISTRY_SHA256 <- \"", rec[item == "registry_json", sha256], "\"\n  S30SC_REGISTRY_MD_SHA256 <- \"",
          rec[item == "registry_md", sha256], "\"\n  S30SC_REF_TABLE_SHA256 <- \"", rec[item == "cc1_cc4_reference_table", sha256], "\"")
}
