# ================================================================
# Post hoc reporting statistics of the Stage 09 associations (registry v1.3): helpers
# MMMSociability -- Functions/posthoc_reporting_statistics.R
# ================================================================
# Pure constants and functions for Analysis/29d_posthoc_reporting_statistics.R. Sourcing this file reads and writes nothing.
# Implements docs/POSTHOC_REPORTING_STATISTICS_REGISTRY_v1.3.md (registry v1.0 on outcome version ov6, config v1.0.6) and nothing else:
#   * t and df behind every stored Stage 09 P that lacks them: the Spearman associations (all animals and per sex; the t
#     approximation of cor.test, exact = FALSE: t = rho sqrt((n - 2) / (1 - rho^2)), df = n - 2), the feature x sex terms
#     (estimate / SE, df = n - 4) and the batch-adjusted feature x sex differences (estimate / SE, stored df);
#   * a 95% percentile bootstrap interval of each per-sex Spearman rho with Stage 09's own function (below, copied from
#     Analysis/09_early_prediction_model_ladder.R lines 234-238 and 451-473; bodies unchanged, names prefixed prs_ because
#     Functions/behavioral_dynamics_helpers.R defines a different safe_cor).
# Tier: POST HOC descriptive reporting; no new P and no new family. Requires data.table, dplyr, tibble; Functions/
# stage30_figure_bundle.R (s30fb_*) and Functions/posthoc_con_contrasts.R (phc_gate, phc_no_dquote) sourced first.
# ================================================================

# v1.0 (run v1.0_6c87c58 on ebb_v103_20261022_26de745, outcome version ov3): registry sha256
# 817c3561aef51e13d6e94aaf3d6ef926c7f85a3f54a173848f143f18f8f5c94d, freeze commit 6e0bd10aeb07197af6395537d2b4bbd76a31e1c7,
# frozen 2026-10-25T12:19:30+0100, ebb_v103 manifest c82a3957..., Stage 09 input 2735a940..., by sex aa71c520...
# v1.1 (run v1.1_68a2879 on ebb_v104_20261026_4b651ac, outcome version ov4): registry sha256
# 3fd1a4cf3aff7ad6f525527ab41077f927b27f680cbcae44be093028bcbd725b, freeze commit 4a6ad207cf98f7408e543bf9857efa9d044b175f,
# frozen 2026-10-26T20:54:28+0100, ebb_v104 manifest 9fe3c1a6..., Stage 09 input e064eb70..., by sex 8ff5063d...
# v1.2 (run v1.2_9b7298b on ebb_v105_20261102_5f0403e, outcome version ov5): registry sha256
# 2b91320a275fd29093a828182d5b1dcfc4a7c88d60a224f095ff30a6859fc8c8, freeze commit e58dd6246a21fbbb4d8ebca726a40fe972aa863f,
# frozen 2026-11-02T19:41:22+0100, ebb_v105 manifest 4f777f6d..., Stage 09 input e85671a8..., by sex 9fa32add...
# v1.3: frozen 2026-11-03 (7155ed0) on ebb_v106_20261103_d4f3b7c.
PRS_VERSION <- "1.3"
PRS_REGISTRY <- list(
  version = "1.3", file = "POSTHOC_REPORTING_STATISTICS_REGISTRY_v1.3.md", repo_path = "docs/POSTHOC_REPORTING_STATISTICS_REGISTRY_v1.3.md",
  sha256 = "a623e6cd8682f301ba728f40625633c5a9719603fdeebce3b233012ed02b4264",
  canonical_rel = file.path("canonical", "posthoc_reporting_statistics_registry", "v1.3"), sha_file = "REGISTRY_SHA256.txt",
  freeze_commit = "7155ed02a7b6a7f8c55dbf0d649a17f9900cf085", frozen_at = "2026-11-03T17:44:15+0100")
PRS_STAGE29 <- list(bundle_id = "ebb_v106_20261103_d4f3b7c",
                    manifest_sha256 = "046d4622d6212df143ab063f88e48c725251ce85fd5a20bcd8bd9eaf84549196",
                    files = c(C2 = "C2_estimates.csv", E = "E_multiplicity.csv", R = "R_robustness.csv"))
PRS_STAGE09 <- list(root_rel = "pipeline/09_early_prediction/10min",
                    input_file = "tables/model_ladder_input.csv",
                    input_sha256 = "50c3bc73529cfd7ee6692e765570d2616c2202463996ae282300888a8138839c",
                    by_sex_file = "tables/primary_movement_entropyacf1_correlations_by_sex.csv",
                    by_sex_sha256 = "e0dafa1d38b5ea801538e01cecdb88b9fcf20880c7d6e563f74a8fb75c20260a")
PRS_STAGE_DIR <- "29d_posthoc_reporting_statistics"
PRS_REAL_OUT_PATTERN <- "^(\\.tmp_)?v1\\.3_"
PRS_OPTIN_ENV <- "MMM_POSTHOC29D_REAL_RUN"
PRS_FEATURES <- c("Movement_mean", "Movement_rmssd", "Entropy_acf1")
PRS_SEXES <- c("Female", "Male")
PRS_N <- list(animals = 111L, by_sex = c(Female = 58L, Male = 53L))
PRS_BOOT <- list(n = 5000L, seed = 123L)
PRS_TOL <- 1e-12
PRS_TIER <- "POST HOC descriptive reporting"
PRS_DECISION_BASIS <- "USER_REQUEST (2026-10-25): the missing test statistics of the manuscript are newly exported"
PRS_CI_LABEL <- "95% percentile bootstrap interval (post hoc; Stage 09 method: 5000 resamples of animals, seed 123)"
PRS_TABLE_FILES <- c(test_statistics = "tables/test_statistics.csv", spearman_by_sex_ci = "tables/spearman_by_sex_ci.csv")
PRS_AUDIT_FILES <- c(gates = "audit/gate_results.csv", inputs = "audit/input_hashes.csv", run = "audit/run_manifest.csv")
PRS_MANIFEST_FILE <- "audit/output_manifest.csv"
PRS_README <- "README.txt"

# ---------------------------------------------------------------- mode and identity
prs_parse_mode <- function(args) {
  args <- as.character(args)
  if (!identical(args, "--real"))
    stop("Refusing to run: the only mode is --real (registry section 6: run once; no dry run on project data). ",
         "Synthetic checks: Rscript Testing/tests/test_posthoc_reporting_statistics.R", call. = FALSE)
  "REAL"
}
prs_run_name <- function(commit) {
  if (!grepl("^[0-9a-f]{40}$", commit)) stop("Not a full git commit hash: ", commit, call. = FALSE)
  paste0("v", PRS_VERSION, "_", substr(commit, 1, 7))
}

# ---------------------------------------------------------------- Stage 09's functions (bodies unchanged)
prs_safe_cor <- function(x, y, method = "pearson") {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < 4 || sd(x[ok]) == 0 || sd(y[ok]) == 0) return(NA_real_)
  suppressWarnings(cor(x[ok], y[ok], method = method))
}
prs_bootstrap_correlation_ci <- function(dat, x_col, y_col = "outcome", n_boot = 5000, method = "spearman", seed = 123) {
  if (!x_col %in% names(dat)) {
    return(tibble::tibble(feature = x_col, n = nrow(dat), estimate = NA_real_, ci_low = NA_real_, ci_high = NA_real_))
  }
  ok_dat <- dat %>% dplyr::filter(is.finite(.data[[x_col]]), is.finite(.data[[y_col]]))
  if (nrow(ok_dat) < 4 || sd(ok_dat[[x_col]]) == 0 || sd(ok_dat[[y_col]]) == 0) {
    return(tibble::tibble(feature = x_col, n = nrow(ok_dat), estimate = NA_real_, ci_low = NA_real_, ci_high = NA_real_))
  }
  set.seed(seed)
  boots <- replicate(n_boot, {
    idx <- sample(seq_len(nrow(ok_dat)), replace = TRUE)
    prs_safe_cor(ok_dat[[x_col]][idx], ok_dat[[y_col]][idx], method = method)
  })
  tibble::tibble(
    feature = x_col,
    n = nrow(ok_dat),
    estimate = prs_safe_cor(ok_dat[[x_col]], ok_dat[[y_col]], method = method),
    ci_low = quantile(boots, 0.025, na.rm = TRUE, names = FALSE),
    ci_high = quantile(boots, 0.975, na.rm = TRUE, names = FALSE),
    n_bootstrap = n_boot,
    method = method
  )
}

# ---------------------------------------------------------------- statistics (registry section 2)
prs_spearman_t <- function(rho, n) rho * sqrt((n - 2) / (1 - rho^2))
prs_p_from_t <- function(t, df) 2 * stats::pt(-abs(t), df)

#' The two output tables from the stored tables and the Stage 09 input. `c2`, `em`, `rr` = C2_estimates, E_multiplicity,
#' R_robustness of the Stage 29 bundle; `bys` = Stage 09's per-sex table; `mli` = model_ladder_input (row order kept).
prs_compute <- function(c2, em, rr, bys, mli, features = PRS_FEATURES, sexes = PRS_SEXES, boot = PRS_BOOT) {
  c2 <- data.table::as.data.table(c2); em <- data.table::as.data.table(em); rr <- data.table::as.data.table(rr); bys <- data.table::as.data.table(bys)
  a <- c2[source == "stage09" & model_id == "stage09_association"]
  pooled <- data.table::data.table(item = "1 Spearman association, all animals", source_table = "ebb C2_estimates (stage09_association)",
    feature = a$construct, Sex = "all", n = as.integer(a$n), estimate = a$estimate, se = NA_real_,
    t = prs_spearman_t(a$estimate, a$n), df = as.numeric(a$n - 2), p_stored = a$p_raw, term = "Spearman rho")
  bs <- bys[feature %in% features]
  bysx <- data.table::data.table(item = "2 Spearman association, per sex", source_table = "Stage 09 primary_movement_entropyacf1_correlations_by_sex",
    feature = bs$feature, Sex = bs$Sex, n = as.integer(bs$n), estimate = as.numeric(bs$spearman_rho), se = NA_real_,
    t = prs_spearman_t(as.numeric(bs$spearman_rho), as.integer(bs$n)), df = as.numeric(as.integer(bs$n) - 2), p_stored = as.numeric(bs$spearman_p), term = "Spearman rho")
  x <- c2[source == "stage09" & model_id == "stage09_feature_x_sex"]
  px <- em[family_id == "PR3"]; px_p <- px$p_raw[match(paste0("feature_x_Sex|", x$construct), px$member)]
  inter <- data.table::data.table(item = "3 feature x sex term", source_table = "ebb C2_estimates (stage09_feature_x_sex); P from E_multiplicity PR3",
    feature = x$construct, Sex = "all", n = as.integer(x$n), estimate = x$estimate, se = x$se, t = x$estimate / x$se, df = as.numeric(x$n - 4),
    p_stored = px_p, term = "slope difference, male minus female (lm(outcome ~ feature * Sex))")
  b <- rr[block == "stage09_batch_adjusted"]
  badj <- data.table::data.table(item = "4 batch-adjusted feature x sex difference", source_table = "ebb R_robustness (stage09_batch_adjusted)",
    feature = b$feature, Sex = "all", n = as.integer(b$n), estimate = b$estimate, se = b$se, t = b$estimate / b$se, df = as.numeric(b$df),
    p_stored = b$p_raw, term = "slope difference, female minus male (outcome ~ Batch + x + x:sex_c)")
  ts <- data.table::rbindlist(list(pooled, bysx, inter, badj))
  ts[, p_recomputed := prs_p_from_t(t, df)]
  md <- as.data.frame(mli)
  ci <- data.table::rbindlist(lapply(sexes, function(s) data.table::rbindlist(lapply(features, function(f) {
    r <- prs_bootstrap_correlation_ci(md[md$Sex == s, , drop = FALSE], f, "outcome", boot$n, method = "spearman", seed = boot$seed)
    data.table::data.table(Sex = s, feature = f, n = r$n, rho = r$estimate, ci_low = r$ci_low, ci_high = r$ci_high,
                           n_bootstrap = boot$n, seed = boot$seed, interval = PRS_CI_LABEL) }))))
  pooled_rep <- data.table::rbindlist(lapply(features, function(f) {
    r <- prs_bootstrap_correlation_ci(md, f, "outcome", boot$n, method = "spearman", seed = boot$seed)
    data.table::data.table(feature = f, n = r$n, rho = r$estimate, ci_low = r$ci_low, ci_high = r$ci_high) }))
  tag <- function(z) { z <- data.table::copy(z); z[, `:=`(tier = PRS_TIER, registry_version = PRS_REGISTRY$version, registry_sha256 = PRS_REGISTRY$sha256)][] }
  list(test_statistics = tag(ts), spearman_by_sex_ci = tag(ci), pooled_reproduction = pooled_rep)
}

# ---------------------------------------------------------------- gates (registry section 3)
prs_population_gates <- function(mli, n = PRS_N, features = PRS_FEATURES) {
  d <- data.table::as.data.table(mli); g <- list(); add <- function(name, ok, detail = "") g[[length(g) + 1L]] <<- phc_gate("2-population", name, ok, detail)
  miss <- setdiff(c("AnimalNum", "Sex", "outcome", features), names(d))
  add("model_ladder_input has AnimalNum, Sex, outcome and the three features", !length(miss), paste(miss, collapse = ","))
  if (length(miss)) return(data.table::rbindlist(g))
  add(sprintf("%d animals, one row each", n$animals), nrow(d) == n$animals && !anyDuplicated(d$AnimalNum), paste(nrow(d), data.table::uniqueN(d$AnimalNum)))
  cnt <- d[, .N, by = Sex]
  add(sprintf("animals per sex = %s", paste(names(n$by_sex), n$by_sex, collapse = ", ")),
      all(vapply(names(n$by_sex), function(s) isTRUE(cnt[Sex == s, N] == n$by_sex[[s]]), TRUE)), paste(cnt[order(Sex), paste(Sex, N)], collapse = ", "))
  data.table::rbindlist(g)
}

prs_output_gates <- function(R, c2, mli, bys, tol = PRS_TOL, features = PRS_FEATURES, sexes = PRS_SEXES) {
  g <- list(); add <- function(name, ok, detail = "") g[[length(g) + 1L]] <<- phc_gate("3-compute", name, ok, detail)
  ts <- R$test_statistics; ci <- R$spearman_by_sex_ci
  add("test_statistics: 15 rows (3 pooled, 6 per sex, 3 feature x sex, 3 batch-adjusted), no missing t, df or stored P",
      nrow(ts) == 15L && !anyNA(ts$t) && !anyNA(ts$df) && !anyNA(ts$p_stored), nrow(ts))
  d <- abs(ts$p_recomputed - ts$p_stored)
  add(sprintf("every P recomputed from (t, df) = the stored P within %g", tol), all(d <= tol), s30fb_num_chr(max(d)))
  md <- as.data.frame(mli); b <- data.table::as.data.table(bys)
  dr <- unlist(lapply(sexes, function(s) lapply(features, function(f) { x <- md[md$Sex == s, ]
    abs(prs_safe_cor(x[[f]], x$outcome, "spearman") - as.numeric(b[Sex == s & feature == f, spearman_rho])) })))
  dn <- unlist(lapply(sexes, function(s) lapply(features, function(f) { x <- md[md$Sex == s, ]
    sum(is.finite(x[[f]]) & is.finite(x$outcome)) - as.integer(b[Sex == s & feature == f, n]) })))
  add(sprintf("per sex: rho and n from model_ladder_input = Stage 09's stored per-sex rho (within %g) and n", tol),
      length(dr) == length(sexes) * length(features) && all(dr <= tol) && all(dn == 0L), paste(s30fb_num_chr(max(dr)), paste(dn, collapse = ",")))
  a <- data.table::as.data.table(c2)[source == "stage09" & model_id == "stage09_association"]
  pr <- R$pooled_reproduction; m <- merge(pr, a[, .(feature = construct, lo = ci_low, hi = ci_high)], by = "feature")
  dd <- if (nrow(m)) max(abs(c(m$ci_low - m$lo, m$ci_high - m$hi))) else NA_real_
  add(sprintf("the bootstrap function on all animals reproduces the stored pooled intervals (C2) within %g", tol),
      nrow(m) == length(features) && isTRUE(dd <= tol), s30fb_num_chr(dd))
  add("spearman_by_sex_ci: 6 rows, every interval finite and containing its rho",
      nrow(ci) == 6L && all(is.finite(ci$ci_low) & is.finite(ci$ci_high)) && all(ci$ci_low <= ci$rho & ci$rho <= ci$ci_high), nrow(ci))
  data.table::rbindlist(g)
}

# ---------------------------------------------------------------- writer (once, read-only)
prs_blocking_entries <- function(out_root) {
  if (!dir.exists(out_root)) return(character())
  e <- list.files(out_root, all.files = TRUE, no.. = TRUE)
  e[grepl(PRS_REAL_OUT_PATTERN, e)]
}
prs_write_run <- function(out_root, run_name, tables, audit, readme, .before_verify = NULL) {
  blk <- prs_blocking_entries(out_root)
  if (length(blk)) stop("Refusing to write: an earlier REAL run or staging folder exists (registry: run once): ",
                        paste(file.path(out_root, blk), collapse = ", "), call. = FALSE)
  if (!setequal(names(tables), names(PRS_TABLE_FILES)) || !setequal(names(audit), names(PRS_AUDIT_FILES)))
    stop("Table / audit set differs from the declared set.", call. = FALSE)
  bd <- file.path(out_root, run_name); stg <- file.path(out_root, paste0(".tmp_", run_name))
  if (!dir.exists(out_root)) dir.create(out_root, recursive = TRUE)
  dir.create(file.path(stg, "tables"), recursive = TRUE); dir.create(file.path(stg, "audit"))
  for (k in names(PRS_TABLE_FILES)) s30fb_write_csv(phc_no_dquote(tables[[k]]), file.path(stg, PRS_TABLE_FILES[[k]]))
  for (k in names(PRS_AUDIT_FILES)) s30fb_write_csv(phc_no_dquote(audit[[k]]), file.path(stg, PRS_AUDIT_FILES[[k]]))
  con <- file(file.path(stg, PRS_README), open = "wb"); writeLines(enc2utf8(readme), con, useBytes = TRUE); close(con)
  rel <- sort(c(unname(PRS_TABLE_FILES), unname(PRS_AUDIT_FILES), PRS_README))
  man <- data.table::data.table(file = rel, bytes = as.numeric(file.size(file.path(stg, rel))),
                                sha256 = vapply(file.path(stg, rel), s30fb_sha, "", USE.NAMES = FALSE))
  s30fb_write_csv(man, file.path(stg, PRS_MANIFEST_FILE))
  if (dir.exists(bd)) stop("Run folder appeared during the write: ", bd, call. = FALSE)
  if (!file.rename(stg, bd)) stop("Could not rename ", stg, " to ", bd, call. = FALSE)
  Sys.chmod(list.files(bd, recursive = TRUE, full.names = TRUE), mode = "0444")
  if (is.function(.before_verify)) .before_verify(bd)
  post <- prs_verify_written(bd, man)
  if (!all(post$passed)) stop("Post-write verification failed (folder left for inspection): ", paste(post$gate[!post$passed], collapse = "; "), call. = FALSE)
  list(dir = bd, manifest = man, manifest_sha256 = s30fb_sha(file.path(bd, PRS_MANIFEST_FILE)), post_gates = post)
}
prs_verify_written <- function(bd, manifest) {
  m <- data.table::as.data.table(manifest); mf <- file.path(bd, PRS_MANIFEST_FILE)
  back <- if (file.exists(mf)) data.table::fread(mf, colClasses = "character") else data.table::data.table(file = character(), sha256 = character())
  chk <- s30fb_manifest_check(bd, m); extra <- setdiff(s30fb_files_on_disk(bd), c(m$file, PRS_MANIFEST_FILE))
  fl <- list.files(bd, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  rbind(phc_gate("5-write", "output_manifest read back = the manifest written", identical(back$file, m$file) && identical(back$sha256, m$sha256), mf),
        phc_gate("5-write", "every file = output_manifest (bytes, SHA-256); nothing else in the folder", nrow(chk) > 0L && all(chk$ok) && !length(extra),
                 paste(c(chk$file[!chk$ok], extra), collapse = ",")),
        phc_gate("5-write", "every written file is read-only", length(fl) > 0L && all(file.access(fl, 2L) != 0L), bd))
}
