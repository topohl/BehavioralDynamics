# Frozen code identity: the code and registry files that the registered runs pinned are still identical to their pins,
# and .gitattributes keeps the line endings those pins depend on.
#
#   1. byte pins: S32_FROZEN_CODE_SHA256 (Functions/stage32_run.R), S30SC_CODE_SHA256 and the Stage 30 registry copies
#      (Functions/stage30_screen.R), and the frozen configuration R file of the current release;
#   2. .gitattributes gives every byte-pinned file the line endings of its pinned bytes;
#   3. the code set of each registered run is unchanged (git blob) since the commit that ran it, unless the run is
#      superseded by a new registered version: then its code must still be recoverable at its run commit;
#   4. the registry copies are unchanged since their freeze commits and match their registered LF-form sha256;
#   5. the CombZ producer still has the git blob that the figure support bundle pins.
#
# A successor prepared before it runs may carry the pin "PHASE-B" until its run exists; such a pin is listed as pending,
# not failed (the test then reports what is still to run), and becomes a check as soon as its value is filled in.
# Change a pin together with the run that needs it, in the constant that holds it, never only here.
#
# Portable: repository files and git only, plus the digest package. No S: access. Nothing is sourced: the pinned
# constants are read from the Functions/ files by evaluating only their assignments. Sections 3-5 need the full git
# history (CI: fetch-depth 0) and are skipped, with a message, outside a git work tree or in a shallow clone.
# Run it before any sweep that touches Functions/ or Analysis/.

fail <- function(msg) stop("FAIL: ", msg, call. = FALSE)
check <- function(cond, msg) if (!isTRUE(cond)) fail(msg) else invisible(TRUE)
ok <- function(msg) cat("  ok  ", msg, "\n")

if (!requireNamespace("digest", quietly = TRUE)) fail("the digest package is required")
sha_bytes <- function(f) digest::digest(file = f, algo = "sha256")
sha_lf <- function(f) { b <- readBin(f, what = "raw", n = file.size(f)); digest::digest(b[b != as.raw(13L)], algo = "sha256", serialize = FALSE) }

# Evaluate only the named top-level assignments of a file; no other code in it runs.
pinned_constants <- function(file, names) {
  env <- new.env(parent = baseenv())
  for (e in as.list(parse(file, keep.source = FALSE))) {
    if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% names)
      assign(as.character(e[[2]]), eval(e[[3]], env), envir = env)
  }
  missing <- setdiff(names, ls(env, all.names = TRUE))
  if (length(missing)) fail(paste0(file, ": pinned constant(s) not found: ", paste(missing, collapse = ", ")))
  mget(names, envir = env)
}

s32 <- pinned_constants("Functions/stage32_run.R",
                        c("S32_FROZEN_CODE_SHA256", "S32_NUMERIC_CODE", "S32_REGISTRY", "S32_ADDENDUM", "S32_ADDENDUM2", "S32_ADDENDUM3", "S32_ADDENDUM4", "S32_ADDENDUM5", "S32_ADDENDUM6", "S32_ABORTED"))
s30 <- pinned_constants("Functions/stage30_screen.R", c("S30SC_CODE_SHA256", "S30SC_REGISTRY_SHA256", "S30SC_REGISTRY_MD_SHA256"))
phc <- pinned_constants("Functions/posthoc_con_contrasts.R", "PHC_REGISTRY")$PHC_REGISTRY
pmf <- pinned_constants("Functions/posthoc_movement_combz_fit.R", "PMF_REGISTRY")$PMF_REGISTRY
prs <- pinned_constants("Functions/posthoc_reporting_statistics.R", "PRS_REGISTRY")$PRS_REGISTRY
ppl <- pinned_constants("Functions/posthoc_prediction_ladder.R", "PPL_REGISTRY")$PPL_REGISTRY
pcs <- pinned_constants("Functions/posthoc_cage_change_series.R", "PCS_REGISTRY")$PCS_REGISTRY
fsb <- pinned_constants("Functions/figure_support_bundle.R", "FSB_COMBZ_CODE")$FSB_COMBZ_CODE

PENDING <- "PHASE-B"
pending <- character()
note_pending <- function(what) { pending <<- c(pending, what); cat("  pending:", what, "\n") }
# The frozen configuration R file (LF bytes; .gitattributes eol=lf). v1.0.1: f34c7624... (docs/STAGE29_RELEASE_v1.0.1_dv2.md),
# checked at its release commit in section 3. v1.0.2: 491d4146... (docs/STAGE29_RELEASE_v1.0.2_ov2.md), checked at its release
# commit in section 3. v1.0.3: ab322542... (frozen_on 2026-10-22, commit 494e877; docs/STAGE29_RELEASE_v1.0.3_ov3.md), checked at
# its release commit in section 3. v1.0.4: aef46fe5... (frozen_on 2026-10-26, commit 2d0c525; docs/STAGE29_RELEASE_v1.0.4_ov4.md), checked
# at its release commit in section 3. v1.0.5: 424c4092... (frozen_on 2026-11-02; docs/STAGE29_RELEASE_v1.0.5_ov5.md), checked at its
# release commit in section 3. v1.0.6: the frozen file (frozen_on 2026-11-03; docs/STAGE29_RELEASE_v1.0.6_ov6.md).
CONFIG_R <- list(version = "1.0.6", sha256 = "7d9a011288592dee48d09520650e86487731b15195301a6afb93c42bfd7740b9")
CONFIG_R_V105 <- list(commit = "6bdcd3b7f6b413a97e21080975101c50e940a7ac", sha256 = "424c4092314f549a5dcce3f61cb16de0865af2ad2fb3486f675059d82c5530a2")
CONFIG_R_V104 <- list(commit = "6d81c73dc6f3681b8cb582bd0afb7b647c756fa6", sha256 = "aef46fe5a3298984463c3064a0b2bfec540efa0c98dc4801f470ef9e73148b34")
CONFIG_R_V103 <- list(commit = "78a6c60b60654a14af2cee70acee714bf99bea06", sha256 = "ab322542446b7b66040f80f3f6499164b2c34048a04b0e4d36f8686d689c0dfd")
CONFIG_R_V102 <- list(commit = "a46be6a288032d97392a5f16f8eb81d7d1bd2890", sha256 = "491d41464a0098538a3ebb68899ec869e0b4c345e54473de90de29e250686bb7")
CONFIG_R_V101 <- list(commit = "b2ce5072ccbfd94e203fa7efa614dcc11e623337", sha256 = "f34c762488279f38322f649d2ac6398ebb1f820675436b610cd48417f98fcb2d")

# ------------------------------------------------------------------ 1. byte pins
cat("1. pinned bytes\n")
shared <- intersect(names(s32$S32_FROZEN_CODE_SHA256), names(s30$S30SC_CODE_SHA256))
check(length(shared) == 4L && identical(s32$S32_FROZEN_CODE_SHA256[shared], s30$S30SC_CODE_SHA256[shared]),
      "S32_FROZEN_CODE_SHA256 and S30SC_CODE_SHA256 must pin the four shared files to the same sha256")
# Stage 32 v1.6 (addendum A6) pins the exporter as the s30b_v15 / 29b / 29c v1.5 runs leave it (PHASE-B until then); the v1.1
# pin of the same file (db396fcd, the file at 5394f2f), the v1.2 pin (15509cb1, the file at 5482c43), the v1.3 pin (6bb4ce9e,
# the file at 660e2f6), the v1.4 pin (39ca0ed3, the file at dab983e) and the v1.5 pin (f43416ed, the file at e9df1a2) are checked
# at their run commits in section 3.
S32_V11_EXPORTER_SHA256 <- "db396fcd456e11e33908ecbb04233d9c4acaec960373d515cdcfba2a8fd0c05c"
S32_V12_EXPORTER_SHA256 <- "15509cb1477b32885747637cff5f756f2bafb786a00d776d880b9f5daf08ce47"
S32_V13_EXPORTER_SHA256 <- "6bb4ce9e38e247abebf40ba3f5342ce6ef3285e45b86e73d583dda2ee36a6fe5"
S32_V14_EXPORTER_SHA256 <- "39ca0ed3c90ed93c30906eec229ec817937ca899b8b5519d29ee13864528224b"
S32_V15_EXPORTER_SHA256 <- "f43416ed599a083ddffd1a1ca191f385ecb2beeec656db667ee76ca7b8993883"
byte_pins <- c(s32$S32_FROZEN_CODE_SHA256,
               s30$S30SC_CODE_SHA256[setdiff(names(s30$S30SC_CODE_SHA256), shared)],
               # Stage 30 registries v1.0 to v1.4 (frozen; superseded by v1.1 to v1.5, never edited)
               "docs/stage30/stage30_registry_v1.0.json" = "5c252bf699bc0f517c5508854d710bbaa014d4b6fe98d128eb0071bde89dd05e",
               "docs/stage30/STAGE30_REGISTRY_v1.0.md" = "e12b390b3c8bfadd32e5d2aae319f6053c0875893a41b3cf3bd60553d5bdf531",
               "docs/stage30/stage30_registry_v1.1.json" = "236f98682a2d8f671601d7eb00ac67cba8a9cc3925c26d75cc23f661f085af1a",
               "docs/stage30/STAGE30_REGISTRY_v1.1.md" = "c630a1bcf8d7652caaa0e156385a3d0bab237aca47fe0619cc51495b26915f27",
               "docs/stage30/stage30_registry_v1.2.json" = "2e119a8e07748085fae19525f8dd12fb01d4d812b89507725e7183b8339f57c1",
               "docs/stage30/STAGE30_REGISTRY_v1.2.md" = "9a686235909adb95e53dac0902613305cf8a738327104ae764585d83252877fb",
               "docs/stage30/stage30_registry_v1.3.json" = "365de4e94a6908afd457f209bb1aba265b6f7972ee2cccb84358e1bbb32484ac",
               "docs/stage30/STAGE30_REGISTRY_v1.3.md" = "78f0dec78ed7d1c59898e29a418dff5ced1e9f60c9739af1fd0f747983d853b0",
               "docs/stage30/stage30_registry_v1.4.json" = "5a2d29721c068f0de64b7863147420c7385442e1cab162fbdae2476303044eb7",
               "docs/stage30/STAGE30_REGISTRY_v1.4.md" = "1fe7c4eab6715582a8d373f19c4520535e5a85ddd602a86a8b546a206f427d13",
               "docs/stage30/stage30_registry_v1.5.json" = s30$S30SC_REGISTRY_SHA256,
               "docs/stage30/STAGE30_REGISTRY_v1.5.md" = s30$S30SC_REGISTRY_MD_SHA256,
               # a literal: Testing/audits/verify_protected_outputs.R reads this pin by regular expression
               "Functions/behavior_analysis_config.R" = "7d9a011288592dee48d09520650e86487731b15195301a6afb93c42bfd7740b9")
check(identical(unname(byte_pins[["Functions/behavior_analysis_config.R"]]), CONFIG_R$sha256), "the configuration byte pin must equal CONFIG_R")
for (f in names(byte_pins)[byte_pins == PENDING]) note_pending(paste("byte pin of", f))
byte_pins <- byte_pins[byte_pins != PENDING]
for (f in names(byte_pins)) {
  check(file.exists(f), paste0("pinned file missing: ", f))
  check(identical(sha_bytes(f), unname(byte_pins[[f]])),
        paste0(f, ": sha256 ", substr(sha_bytes(f), 1, 8), " differs from its pin ", substr(byte_pins[[f]], 1, 8),
               " (an edit, or a re-checkout with other line endings)"))
}
ok(sprintf("%d byte-pinned files match their sha256", length(byte_pins)))

# ------------------------------------------------------------------ git helpers
git_ok <- nzchar(Sys.which("git"))
git <- function(...) {
  out <- suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = TRUE))
  st <- attr(out, "status")
  if (!is.null(st) && st != 0L) stop(paste(c(paste("git", paste(c(...), collapse = " ")), out), collapse = "\n"), call. = FALSE)
  out
}
in_work_tree <- git_ok && identical(tryCatch(git("rev-parse", "--is-inside-work-tree")[1], error = function(e) ""), "true")

# ------------------------------------------------------------------ 2. line endings
cat("\n2. .gitattributes keeps the pinned line endings\n")
if (!in_work_tree) {
  message("SKIP section 2: not a git work tree")
} else {
  for (f in names(byte_pins)) {
    b <- readBin(f, what = "raw", n = file.size(f))
    want <- if (any(b == as.raw(13L))) "crlf" else "lf"
    got <- sub("^.*: eol: ", "", git("check-attr", "eol", "--", f)[1])
    check(identical(got, want), paste0(f, ": .gitattributes must set eol=", want, " (the pinned bytes); found ", got))
  }
  ok(sprintf("eol attribute matches the pinned bytes for all %d files", length(byte_pins)))
}

# ------------------------------------------------------------------ 3-5. git blobs
shallow <- in_work_tree && identical(tryCatch(git("rev-parse", "--is-shallow-repository")[1], error = function(e) "true"), "true")
if (!in_work_tree || shallow) {
  message("SKIP sections 3-5: ", if (!in_work_tree) "not a git work tree" else "shallow clone (fetch the full history)")
} else {
  blob_at <- function(commit, f) git("rev-parse", paste0(commit, ":", f))[1]
  blob_now <- function(f) git("hash-object", "--", f)[1]   # the working-tree file as git would store it
  unchanged_since <- function(commit, files, what) {
    for (f in files) {
      check(file.exists(f), paste0(what, ": file missing: ", f))
      check(identical(blob_now(f), blob_at(commit, f)),
            paste0(what, ": ", f, " differs from its state at ", substr(commit, 1, 7), " (git diff ", substr(commit, 1, 7), " -- ", f, ")"))
    }
    ok(sprintf("%s: %d files unchanged since %s", what, length(files), substr(commit, 1, 7)))
  }

  cat("\n3. code sets of the registered runs\n")
  rfid3 <- c("Functions/rfid_canonical_inference.R", "Functions/rfid_event_stream.R", "Functions/rfid_binfree_metrics.R")
  set29 <- c("Analysis/29_canonical_behavior_characterization.R", "Functions/behavior_analysis_config.R", "Functions/behavior_config_identity.R", rfid3)
  set30 <- c("Analysis/30_exploratory_screen.R", "Functions/stage30_screen.R", "Functions/stage30_movement.R", "Functions/behavior_analysis_config.R", rfid3)
  set30b <- c("Analysis/30b_stage30_figure_bundle.R", "Functions/stage30_figure_bundle.R")
  set29b <- c("Analysis/29b_posthoc_con_contrasts.R", "Functions/posthoc_con_contrasts.R", "Functions/rfid_canonical_inference.R", "Functions/stage30_figure_bundle.R")
  set29c <- c("Analysis/29c_posthoc_movement_combz_fit.R", "Functions/posthoc_movement_combz_fit.R", "Functions/posthoc_con_contrasts.R", "Functions/stage30_figure_bundle.R")
  set29d <- c("Analysis/29d_posthoc_reporting_statistics.R", "Functions/posthoc_reporting_statistics.R", "Functions/posthoc_con_contrasts.R", "Functions/stage30_figure_bundle.R")
  set29e <- c("Analysis/29e_posthoc_prediction_ladder.R", "Functions/posthoc_prediction_ladder.R", "Functions/posthoc_con_contrasts.R", "Functions/stage30_figure_bundle.R")
  set29f <- c("Analysis/29f_posthoc_cage_change_series.R", "Functions/posthoc_cage_change_series.R", "Functions/posthoc_con_contrasts.R", "Functions/stage30_figure_bundle.R")
  set32 <- c("Analysis/32_behavior_exposure_adaptation.R", sprintf("Functions/stage32_%s.R", c("windows", "inference", "prediction", "reporting", "run")),
             "Functions/stage30_movement.R", "Functions/stage30_figure_bundle.R", "Functions/behavior_analysis_config.R", rfid3)
  # superseded runs: their code must stay recoverable at their run commits
  superseded <- list(
    list(what = "Stage 29 v1.0.1 release (run v101_dv2_b2ce507)", by = "config v1.0.2 release v102", commit = "b2ce5072ccbfd94e203fa7efa614dcc11e623337", files = set29),
    list(what = "Stage 29 config v1.0.2 release (run v102_dv2_a46be6a)", by = "config v1.0.3 release v103", commit = "a46be6a288032d97392a5f16f8eb81d7d1bd2890", files = set29),
    list(what = "Stage 29 config v1.0.3 release (run v103_dv2_78a6c60)", by = "config v1.0.4 release v104", commit = "78a6c60b60654a14af2cee70acee714bf99bea06", files = set29),
    list(what = "Stage 29 config v1.0.4 release (run v104_dv2_6d81c73)", by = "config v1.0.5 release v105", commit = "6d81c73dc6f3681b8cb582bd0afb7b647c756fa6", files = set29),
    list(what = "Stage 29 config v1.0.5 release (run v105_dv2_968b595)", by = "config v1.0.6 release v106", commit = "6bdcd3b7f6b413a97e21080975101c50e940a7ac", files = set29),
    list(what = "Stage 30 (run v1.4_b6209bc)", by = "registry v1.5", commit = "339d65db64c9a149bc9e663087b54374c25cc152", files = c(set30, "docs/stage30/stage30_registry_v1.4.json")),
    list(what = "Stage 30 figure bundle (s30b_v14_20261102_49cfac4)", by = "s30b_v15", commit = "31d7c2621ba79121f3796e56934904b87d178001", files = set30b),
    list(what = "Stage 29b (run v1.4_9b7298b)", by = "registry v1.5", commit = "24f19d7a10fe44dfd0117f51fb069843cb8eb765", files = set29b),
    list(what = "Stage 29c (run v1.4_9b7298b)", by = "registry v1.5", commit = "24f19d7a10fe44dfd0117f51fb069843cb8eb765", files = set29c),
    list(what = "Stage 29d (run v1.2_9b7298b)", by = "registry v1.3", commit = "24f19d7a10fe44dfd0117f51fb069843cb8eb765", files = set29d),
    list(what = "Stage 29e (run v1.1_d4498e0)", by = "registry v1.2", commit = "f6cf4dfe7af413b80b797eca412952922247af64", files = set29e),
    list(what = "Stage 29f (run v1.1_9b7298b)", by = "registry v1.2", commit = "24f19d7a10fe44dfd0117f51fb069843cb8eb765", files = set29f),
    list(what = "Stage 32 (run v1.5_d156a8c)", by = "run v1.6 (addendum A6)", commit = "368e18b474607e9962fccf626a54a6503c52134a", files = set32),
    list(what = "Stage 30 (run v1.3_0baf369)", by = "registry v1.4", commit = "0baf369848b2cacdffe3532c5ab7820734aaaa33", files = c(set30, "docs/stage30/stage30_registry_v1.3.json")),
    list(what = "Stage 30 figure bundle (s30b_v13_20261026_dab983e)", by = "s30b_v14", commit = "dab983e76b1b8003f6eb601087a3f06be6fc5728", files = set30b),
    list(what = "Stage 29b (run v1.3_68a2879)", by = "registry v1.4", commit = "68a2879d5d1a077e7e99621759140c6e681b6cf5", files = set29b),
    list(what = "Stage 29c (run v1.3_68a2879)", by = "registry v1.4", commit = "68a2879d5d1a077e7e99621759140c6e681b6cf5", files = set29c),
    list(what = "Stage 29d (run v1.1_68a2879)", by = "registry v1.2", commit = "68a2879d5d1a077e7e99621759140c6e681b6cf5", files = set29d),
    list(what = "Stage 29e (run v1.0_b7e1de8)", by = "registry v1.1", commit = "b7e1de8eac5ec1e4bb3658aa96bfe1cbdb3b892e", files = set29e),
    list(what = "Stage 29f (run v1.0_ff01791)", by = "registry v1.1", commit = "ff0179184c422d3fb298827fea9ec5c0337899a8", files = set29f),
    list(what = "Stage 32 (run v1.4_e951980)", by = "run v1.5 (addendum A5)", commit = "e9519804776c7c14a448389a75ba7e9c88d8769e", files = set32),
    list(what = "Stage 30 (run v1.2_30c7000)", by = "registry v1.3", commit = "30c7000f3e03e293369ea8c02d5dbf2a5b8e8284", files = c(set30, "docs/stage30/stage30_registry_v1.2.json")),
    list(what = "Stage 30 figure bundle (s30b_v12_20261022_660e2f6)", by = "s30b_v13", commit = "660e2f60dd40861d1f53126818d246b0bf83e49b", files = set30b),
    list(what = "Stage 29b (run v1.2_bd6d205)", by = "registry v1.3", commit = "bd6d205349bcf9760694dd0d530e316b72b54302", files = set29b),
    list(what = "Stage 29c (run v1.2_bd6d205)", by = "registry v1.3", commit = "bd6d205349bcf9760694dd0d530e316b72b54302", files = set29c),
    list(what = "Stage 29d (run v1.0_6c87c58)", by = "registry v1.1", commit = "6c87c58ed2a5669f61bfb5e6e97a608803d5a876", files = set29d),
    list(what = "Stage 32 (run v1.3_aff7c47)", by = "run v1.4 (addendum A4)", commit = "aff7c47120184b29c7a387be55d1256ce1a094ab", files = set32),
    list(what = "Stage 30 (run v1.1_8f47527)", by = "registry v1.2", commit = "8f47527d3815d1305ff049a2f8189f8c4aaccd3c", files = c(set30, "docs/stage30/stage30_registry_v1.1.json")),
    list(what = "Stage 30 figure bundle (s30b_v11_20261019_5482c43)", by = "s30b_v12", commit = "5482c439f6408ac415276d16f1ac1d1b59e8fd0e", files = set30b),
    list(what = "Stage 29b (run v1.1_5482c43)", by = "registry v1.2", commit = "5482c439f6408ac415276d16f1ac1d1b59e8fd0e", files = set29b),
    list(what = "Stage 29c (run v1.1_5482c43)", by = "registry v1.2", commit = "5482c439f6408ac415276d16f1ac1d1b59e8fd0e", files = set29c),
    list(what = "Stage 32 (run v1.2_7737eaa)", by = "run v1.3 (addendum A3)", commit = "7737eaa91d352e12353bea703fbe5d9135eea053", files = set32),
    list(what = "Stage 30 (run v1.0_be71e2f)", by = "registry v1.1", commit = "be71e2f07bfefeeb13c1e1f82cbc62cff2e052dc", files = c(set30, "docs/stage30/stage30_registry_v1.0.json")),
    list(what = "Stage 30 figure bundle (s30b_v10_20260929_5394f2f)", by = "s30b_v11", commit = "5394f2f3fb6c58d0e1f337bb22c33fdac2203365", files = set30b),
    list(what = "Stage 29b (run v1.0_7f1da1f)", by = "registry v1.1", commit = "7f1da1f6cea098a97cd0b06e3a37140826dda2f1", files = set29b),
    list(what = "Stage 29c (run v1.0_fd61cd9)", by = "registry v1.1", commit = "fd61cd99787e9ce207a650b8c6a6f1ef3764ac30", files = set29c),
    list(what = "Stage 32 (run v1.1_f4c7a31)", by = "run v1.2 (addendum A2)", commit = "f4c7a31dfa76486b5af2fdc5024b0c023f0e1921", files = set32))
  for (cs in superseded) {
    check(identical(attr(suppressWarnings(system2("git", c("merge-base", "--is-ancestor", cs$commit, "HEAD"), stdout = FALSE, stderr = FALSE)), "status"), NULL),
          paste0(cs$what, ": run commit ", substr(cs$commit, 1, 7), " is not in the history of HEAD"))
    for (f in cs$files) blob_at(cs$commit, f)   # stops if the file did not exist at the run commit
    ok(sprintf("%s: historical (%s); its %d files are recoverable at %s", cs$what, cs$by, length(cs$files), substr(cs$commit, 1, 7)))
  }
  historical_exporter <- paste0(paste(git("show", "f4c7a31dfa76486b5af2fdc5024b0c023f0e1921:Functions/stage30_figure_bundle.R"), collapse = "\n"), "\n")
  check(identical(digest::digest(historical_exporter, algo = "sha256", serialize = FALSE),
                  S32_V11_EXPORTER_SHA256),
        "Stage 32 v1.1: the exporter at its run commit differs from its frozen pin db396fcd")
  v12_exporter <- paste0(paste(git("show", "7737eaa91d352e12353bea703fbe5d9135eea053:Functions/stage30_figure_bundle.R"), collapse = "\n"), "\n")
  check(identical(digest::digest(v12_exporter, algo = "sha256", serialize = FALSE), S32_V12_EXPORTER_SHA256),
        "Stage 32 v1.2: the exporter at its run commit differs from its frozen pin 15509cb1")
  v13_exporter <- paste0(paste(git("show", "aff7c47120184b29c7a387be55d1256ce1a094ab:Functions/stage30_figure_bundle.R"), collapse = "\n"), "\n")
  check(identical(digest::digest(v13_exporter, algo = "sha256", serialize = FALSE), S32_V13_EXPORTER_SHA256),
        "Stage 32 v1.3: the exporter at its run commit differs from its frozen pin 6bb4ce9e")
  v14_exporter <- paste0(paste(git("show", "e9519804776c7c14a448389a75ba7e9c88d8769e:Functions/stage30_figure_bundle.R"), collapse = "\n"), "\n")
  check(identical(digest::digest(v14_exporter, algo = "sha256", serialize = FALSE), S32_V14_EXPORTER_SHA256),
        "Stage 32 v1.4: the exporter at its run commit differs from its frozen pin 39ca0ed3")
  v15_exporter <- paste0(paste(git("show", "368e18b474607e9962fccf626a54a6503c52134a:Functions/stage30_figure_bundle.R"), collapse = "\n"), "\n")
  check(identical(digest::digest(v15_exporter, algo = "sha256", serialize = FALSE), S32_V15_EXPORTER_SHA256),
        "Stage 32 v1.5: the exporter at its run commit differs from its frozen pin f43416ed")
  check(identical(digest::digest(paste0(paste(git("show", paste0(CONFIG_R_V105$commit, ":Functions/behavior_analysis_config.R")), collapse = "\n"), "\n"),
                                 algo = "sha256", serialize = FALSE), CONFIG_R_V105$sha256),
        "config v1.0.5: Functions/behavior_analysis_config.R at the release commit differs from the frozen 424c4092")
  ok("config v1.0.5: the frozen R file (424c4092) is the file at the v105 release commit")
  check(identical(digest::digest(paste0(paste(git("show", paste0(CONFIG_R_V104$commit, ":Functions/behavior_analysis_config.R")), collapse = "\n"), "\n"),
                                 algo = "sha256", serialize = FALSE), CONFIG_R_V104$sha256),
        "config v1.0.4: Functions/behavior_analysis_config.R at the release commit differs from the frozen aef46fe5")
  ok("config v1.0.4: the frozen R file (aef46fe5) is the file at the v104 release commit")
  check(identical(digest::digest(paste0(paste(git("show", paste0(CONFIG_R_V103$commit, ":Functions/behavior_analysis_config.R")), collapse = "\n"), "\n"),
                                 algo = "sha256", serialize = FALSE), CONFIG_R_V103$sha256),
        "config v1.0.3: Functions/behavior_analysis_config.R at the release commit differs from the frozen ab322542")
  ok("config v1.0.3: the frozen R file (ab322542) is the file at the v103 release commit")
  check(identical(digest::digest(paste0(paste(git("show", paste0(CONFIG_R_V102$commit, ":Functions/behavior_analysis_config.R")), collapse = "\n"), "\n"),
                                 algo = "sha256", serialize = FALSE), CONFIG_R_V102$sha256),
        "config v1.0.2: Functions/behavior_analysis_config.R at the release commit differs from the frozen 491d4146")
  ok("config v1.0.2: the frozen R file (491d4146) is the file at the v102 release commit")
  check(identical(digest::digest(paste0(paste(git("show", paste0(CONFIG_R_V101$commit, ":Functions/behavior_analysis_config.R")), collapse = "\n"), "\n"),
                                 algo = "sha256", serialize = FALSE), CONFIG_R_V101$sha256),
        "config v1.0.1: Functions/behavior_analysis_config.R at the release commit differs from the frozen f34c7624")
  ok("config v1.0.1: the frozen R file (f34c7624) is the file at the v101 release commit")
  # registered and current: unchanged since the run commit (pending until the run exists)
  current <- list(
    list(what = "Stage 32 numeric code since the aborted execution", commit = s32$S32_ABORTED$commit, files = s32$S32_NUMERIC_CODE),
    list(what = "Stage 29 config v1.0.6 release (run v106_dv2_8a776b9)", commit = "dfa8ba234a046ab10d08c0015c25c56ae6dfb305", files = set29),
    list(what = "Stage 30 (run v1.5_a37ecc3)", commit = "a4daf3d8c72e64ae01f85b1daedd8271d72768b9", files = c(set30, "docs/stage30/stage30_registry_v1.5.json")),
    list(what = "Stage 30 figure bundle (s30b_v15_20261103_8618eeb)", commit = "feb413914b31151adcfec40d3b119b1557e0223f", files = set30b),
    # 29b / 29c run before the Stage 30 run fills the S30FB_* constants of the exporter they source: its functions are
    # compared, the rest of each set by git blob (as for v1.2_bd6d205)
    list(what = "Stage 29b (run v1.5_2a55a3d)", commit = "703ae46f1ea85c3092b0a4dcd4891aac6d6f2135", files = set29b, functions_only = "Functions/stage30_figure_bundle.R"),
    list(what = "Stage 29c (run v1.5_2a55a3d)", commit = "703ae46f1ea85c3092b0a4dcd4891aac6d6f2135", files = set29c, functions_only = "Functions/stage30_figure_bundle.R"),
    list(what = "Stage 29d (run v1.3_2a55a3d)", commit = "703ae46f1ea85c3092b0a4dcd4891aac6d6f2135", files = set29d, functions_only = "Functions/stage30_figure_bundle.R"),
    list(what = "Stage 29e (run v1.2_2a55a3d)", commit = "703ae46f1ea85c3092b0a4dcd4891aac6d6f2135", files = set29e, functions_only = "Functions/stage30_figure_bundle.R"),
    list(what = "Stage 29f (run v1.2_2a55a3d)", commit = "703ae46f1ea85c3092b0a4dcd4891aac6d6f2135", files = set29f, functions_only = "Functions/stage30_figure_bundle.R"),
    list(what = "Stage 32 (run v1.6_213f4f0)", commit = "8f6d48a558fc091e0e17595c047617cd237b89d3", files = set32))
  # top-level function definitions of a file (name -> deparsed body), to compare a file whose constants changed after a run
  fun_defs <- function(lines) {
    ex <- as.list(parse(text = lines, keep.source = FALSE))
    fx <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && is.call(e[[3]]) &&
                   identical(e[[3]][[1]], as.name("function")), ex)
    stats::setNames(vapply(fx, function(e) paste(deparse(e[[3]], width.cutoff = 500L), collapse = "\n"), ""),
                    vapply(fx, function(e) as.character(e[[2]]), ""))
  }
  for (cs in current) {
    if (identical(cs$commit, PENDING)) { note_pending(cs$what); next }
    unchanged_since(cs$commit, setdiff(cs$files, cs$functions_only), cs$what)
    for (f in cs$functions_only) {
      then <- fun_defs(git("show", paste0(cs$commit, ":", f))); now <- fun_defs(readLines(f, warn = FALSE))
      check(length(now) > 0L && identical(then, now), paste0(cs$what, ": the functions of ", f, " differ from ", substr(cs$commit, 1, 7)))
      ok(sprintf("%s: %d functions of %s unchanged since %s (constants filled later)", cs$what, length(now), f, substr(cs$commit, 1, 7)))
    }
  }

  cat("\n4. registry copies\n")
  regs <- list(
    list(file = s32$S32_REGISTRY$repo_path, commit = s32$S32_REGISTRY$freeze_commit, sha = s32$S32_REGISTRY$sha256),
    list(file = s32$S32_REGISTRY$repo_csv, commit = s32$S32_REGISTRY$freeze_commit, sha = s32$S32_REGISTRY$csv_sha256),
    list(file = s32$S32_ADDENDUM$repo_path, commit = s32$S32_ADDENDUM$freeze_commit, sha = s32$S32_ADDENDUM$sha256),
    list(file = s32$S32_ADDENDUM2$repo_path, commit = s32$S32_ADDENDUM2$freeze_commit, sha = s32$S32_ADDENDUM2$sha256),
    list(file = s32$S32_ADDENDUM3$repo_path, commit = s32$S32_ADDENDUM3$freeze_commit, sha = s32$S32_ADDENDUM3$sha256),
    list(file = s32$S32_ADDENDUM4$repo_path, commit = s32$S32_ADDENDUM4$freeze_commit, sha = s32$S32_ADDENDUM4$sha256),
    list(file = s32$S32_ADDENDUM5$repo_path, commit = s32$S32_ADDENDUM5$freeze_commit, sha = s32$S32_ADDENDUM5$sha256),
    list(file = s32$S32_ADDENDUM6$repo_path, commit = s32$S32_ADDENDUM6$freeze_commit, sha = s32$S32_ADDENDUM6$sha256),
    # the v1.0 registries of the superseded post hoc runs (frozen, never edited)
    list(file = "docs/POSTHOC_CON_CONTRASTS_REGISTRY_v1.0.md", commit = "322be31af04003b1a573f5ec3ee09b013046175c",
         sha = "a6435d8d84b164671b59486f7a3eb9af2bff29bd251c58866cd4b777f9fa0604"),
    list(file = "docs/POSTHOC_MOVEMENT_COMBZ_FIT_REGISTRY_v1.0.md", commit = "2be501d8b849346bdde47e246fb738a9df05ad98",
         sha = "a617bb5be709b558ed628a61fab0095b598345912c86e9c25070d07b02cb8098"),
    # the v1.1 registries of the superseded post hoc runs on outcome version ov2 (frozen, never edited)
    list(file = "docs/POSTHOC_CON_CONTRASTS_REGISTRY_v1.1.md", commit = "541c8f9bddee551aefac17780ac46466823b3a2c",
         sha = "7885317c95d608284dc118380ebd449f6606a1efd182df7cd17b6b453a1e34a0"),
    list(file = "docs/POSTHOC_MOVEMENT_COMBZ_FIT_REGISTRY_v1.1.md", commit = "953d52d2ef1be47ada8be9f1df3cbfcf7385dde4",
         sha = "66471dd86456a8ca352c181c0430911989e5fd09f536e3576d9f395fee12c03c"),
    # the registries of the superseded post hoc runs on outcome version ov3 (frozen, never edited)
    list(file = "docs/POSTHOC_CON_CONTRASTS_REGISTRY_v1.2.md", commit = "d1a33f43d0690fda9f7540be9ab893eb8a6526a7",
         sha = "443845e2e24bafe2027cb3da278ed89d48778fd3ca4a6dbadc1f384ca8fa52a4"),
    list(file = "docs/POSTHOC_MOVEMENT_COMBZ_FIT_REGISTRY_v1.2.md", commit = "82dfabf220ee0282e3374f160e4480b1d9b63195",
         sha = "168a01a7e148b981a969258803ddf79c567b00da4776c07e71dc158b578d0c72"),
    list(file = "docs/POSTHOC_REPORTING_STATISTICS_REGISTRY_v1.0.md", commit = "6e0bd10aeb07197af6395537d2b4bbd76a31e1c7",
         sha = "817c3561aef51e13d6e94aaf3d6ef926c7f85a3f54a173848f143f18f8f5c94d"),
    # the registries of the superseded post hoc runs on outcome version ov4 (frozen, never edited)
    list(file = "docs/POSTHOC_CON_CONTRASTS_REGISTRY_v1.3.md", commit = "2b9de5cefa055acd602c1eea8aa450febfd00f1d",
         sha = "c594d4e84b3fc81d3a3f3c5aaab932191949a1c1b162c7e62bf871f8f7e26c0d"),
    list(file = "docs/POSTHOC_MOVEMENT_COMBZ_FIT_REGISTRY_v1.3.md", commit = "bc3fd8dd5662fd1fb4da788e8ca0dfe7f63dae18",
         sha = "eb452dfff7dbe8688b2e821b05baa5bbe8af51c22e9c806ac3778ac5679bae46"),
    list(file = "docs/POSTHOC_REPORTING_STATISTICS_REGISTRY_v1.1.md", commit = "4a6ad207cf98f7408e543bf9857efa9d044b175f",
         sha = "3fd1a4cf3aff7ad6f525527ab41077f927b27f680cbcae44be093028bcbd725b"),
    list(file = "docs/POSTHOC_PREDICTION_LADDER_REGISTRY_v1.0.md", commit = "8cfced38dbac606379b75428a53d182c4da6013e",
         sha = "d1621461c74eeb2f50abdfd625107a7fb1949858b82babe10a644d4a1a79c20d"),
    list(file = "docs/POSTHOC_CAGE_CHANGE_SERIES_REGISTRY_v1.0.md", commit = "a0aaf569a0b79b0e6994632a97c43853389fea37",
         sha = "afd9d01966c509879b40c446f70a41f57827c1054cad3a943d1d3ca36f0422b3"),
    # the registries of the superseded post hoc runs on outcome version ov5 (frozen, never edited)
    list(file = "docs/POSTHOC_CON_CONTRASTS_REGISTRY_v1.4.md", commit = "3d7771699946f1f4f4ad6284e048f6747e6879a1",
         sha = "f0f5c0ad1a04b3f7be18a84c17c84289d1d10b467993060e186a3df11592674e"),
    list(file = "docs/POSTHOC_MOVEMENT_COMBZ_FIT_REGISTRY_v1.4.md", commit = "1438b0b9176576ae9b72d6084348d32ded847004",
         sha = "ed927735115d3fc7d1f85b86b542a2d67547554c4ce86f2f598005ad626455ef"),
    list(file = "docs/POSTHOC_REPORTING_STATISTICS_REGISTRY_v1.2.md", commit = "e58dd6246a21fbbb4d8ebca726a40fe972aa863f",
         sha = "2b91320a275fd29093a828182d5b1dcfc4a7c88d60a224f095ff30a6859fc8c8"),
    list(file = "docs/POSTHOC_PREDICTION_LADDER_REGISTRY_v1.1.md", commit = "836a28f39373bdf52f268cef6a1f0e954a285f01",
         sha = "806b76f010ed8ab9820c7141c51ced8b79827d21cb77b7ba16bb7665948decde"),
    list(file = "docs/POSTHOC_CAGE_CHANGE_SERIES_REGISTRY_v1.1.md", commit = "34c921e2924a2fd527a97ec947b2d2222d5c2e9d",
         sha = "5a6c2fc363b73dd33aefd3860cd9923926c1534ca0cea53642cf6ac95c8e1b4c"),
    list(file = phc$repo_path, commit = phc$freeze_commit, sha = phc$sha256),
    list(file = pmf$repo_path, commit = pmf$freeze_commit, sha = pmf$sha256),
    list(file = prs$repo_path, commit = prs$freeze_commit, sha = prs$sha256),
    list(file = ppl$repo_path, commit = ppl$freeze_commit, sha = ppl$sha256),
    list(file = pcs$repo_path, commit = pcs$freeze_commit, sha = pcs$sha256))
  for (r in regs[vapply(regs, function(r) identical(r$sha, PENDING), TRUE)]) note_pending(paste("registry", basename(r$file)))
  regs <- regs[!vapply(regs, function(r) identical(r$sha, PENDING), TRUE)]
  for (r in regs) {
    unchanged_since(r$commit, r$file, paste("registry", basename(r$file)))
    check(identical(sha_lf(r$file), r$sha), paste0(r$file, ": LF-form sha256 differs from the registered ", substr(r$sha, 1, 8)))
  }
  ok(sprintf("%d registry copies match their registered LF-form sha256", length(regs)))

  cat("\n5. CombZ producer\n")
  check(identical(blob_now(fsb$path), fsb$git_blob),
        paste0(fsb$path, ": git hash-object differs from the pinned blob ", substr(fsb$git_blob, 1, 8)))
  check(identical(git("rev-parse", paste0("HEAD:", fsb$path))[1], fsb$git_blob),
        paste0(fsb$path, ": HEAD blob differs from the pinned blob ", substr(fsb$git_blob, 1, 8)))
  ok(paste0(fsb$path, " = pinned blob ", substr(fsb$git_blob, 1, 8), " (working tree and HEAD)"))
}

cat("\n6. Stage 33 plan and expected values\n")
s33_env <- new.env(); sys.source("Functions/stage33_run.R", envir = s33_env)
plan <- s33_env$S33_PLAN
plan_lf <- gsub("\r\n", "\n", rawToChar(readBin(plan$path, "raw", file.size(plan$path))), fixed = TRUE)
check(identical(digest::digest(plan_lf, algo = "sha256", serialize = FALSE), plan$sha256_lf), "Stage 33 plan: LF sha256 differs from S33_PLAN")
check(identical(readBin(plan$path, "raw", file.size(plan$path)), charToRaw(plan_lf)), "Stage 33 plan: the checkout must have LF line endings")
exp_dir <- "docs/stage33/expected"
exp_pins <- c(bw_cc1_primary.csv = "909e16d1f9024c3915b6ec9d0ca38a166d5ac2e6a8aabcca79a9a05a3bf67c95",
              expected_cage_terms.csv = "cdc933f318eb6955082a4709b4958943539e54da42a450c8a446a43deee72f24",
              expected_information_primary.csv = "481e211075bc8cf4ba6f11a71a9c54cd8cbd1d19f44c3e60f8510a03bb139965",
              expected_board_offsets.csv = "da74215125034a9afc955410baa4aa79f9af24c8e38f7866c0f56f7cecd9c044",
              expected_design_sensitivity.csv = "7061dfac25d2736c49833cd5262db8dcdefbcfeceb63aa1f7e6fb00d536928b5",
              expected_s2_shared_zone_no692.csv = "0bd2458f4269b15203551612dbe34985e75ac658329a5f16eb5aa82fd25c7dc5",
              expected_reallocation.csv = "7a520498b5ad0ce2e80d086bef33e0565ce67828ba5f5137bee99ddc6bbe2c9f")
for (f in names(exp_pins)) check(identical(digest::digest(file = file.path(exp_dir, f), algo = "sha256"), exp_pins[[f]]),
                                 paste0(exp_dir, "/", f, ": sha256 differs from its pin (CRLF bytes)"))
ok(sprintf("plan LF sha256 %s and %d expected-value files match their pins", substr(plan$sha256_lf, 1, 8), length(exp_pins)))

cat(if (length(pending)) sprintf("\nPASS: frozen code identity (%d pins pending)\n", length(pending)) else "\nPASS: frozen code identity\n")
