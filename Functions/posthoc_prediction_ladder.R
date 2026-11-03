# ================================================================
# Post hoc prediction ladder (registry v1.2): helpers
# MMMSociability -- Functions/posthoc_prediction_ladder.R
# ================================================================
# Pure constants and functions for Analysis/29e_posthoc_prediction_ladder.R. Sourcing this file reads and writes nothing.
# Implements docs/POSTHOC_PREDICTION_LADDER_REGISTRY_v1.2.md (registry v1.0 on outcome version ov6, config v1.0.6) and nothing else:
#   A  the registered Stage 09 ladder completed: the five models reproduced, a within-sex outcome permutation for the two
#      sex-adjusted models (Holm over the two; Stage 09's PR2 unchanged), the behaviour-only null draws re-exported;
#   B  beyond movement (exploratory): each first-night Figure 1c domain alone and added to mean movement, and all
#      together; LOAO and repeated grouped five-fold R2; full outcome permutation (alone) or Freedman-Lane permutation of
#      the increment (added); BH within each block;
#   C  Spearman correlations among the early features; D  per-animal values and the display lines of the two secondary
#      features; E  the feature x sex interactions per SD of the feature.
# Stage 09's functions are copied below with their bodies unchanged (names prefixed ppl_; the globals they read,
# outcome_col and bin_level, are bound in their closure). Requires dplyr, purrr, tibble attached and data.table;
# Functions/stage30_figure_bundle.R (s30fb_*) and Functions/posthoc_con_contrasts.R (phc_gate, phc_no_dquote) sourced first.
# ================================================================

# v1.0 (run v1.0_b7e1de8 on ebb_v104_20261026_4b651ac, outcome version ov4): registry sha256
# d1621461c74eeb2f50abdfd625107a7fb1949858b82babe10a644d4a1a79c20d, freeze commit 8cfced38dbac606379b75428a53d182c4da6013e,
# frozen 2026-10-29T18:30:49+0100, ebb_v104 manifest 9fe3c1a6..., Stage 09 input e064eb70..., Stage 14 scores 4176382f... (stage14_20261026)
# v1.1 (run v1.1_d4498e0 on ebb_v105_20261102_5f0403e, outcome version ov5): registry sha256
# 806b76f010ed8ab9820c7141c51ced8b79827d21cb77b7ba16bb7665948decde, freeze commit 836a28f39373bdf52f268cef6a1f0e954a285f01,
# frozen 2026-11-02T20:48:12+0100, ebb_v105 manifest 4f777f6d..., Stage 09 input e85671a8..., Stage 14 scores be33cfb9... (stage14_20261102)
# v1.2: frozen 2026-11-03 (e84919a) on ebb_v106_20261103_d4f3b7c.
PPL_VERSION <- "1.2"
PPL_REGISTRY <- list(
  version = "1.2", file = "POSTHOC_PREDICTION_LADDER_REGISTRY_v1.2.md", repo_path = "docs/POSTHOC_PREDICTION_LADDER_REGISTRY_v1.2.md",
  sha256 = "f1f7ff458d182b8b5704d289cdd8f78ed6509fb40f44f70b6f4d402ce4dd900d",
  canonical_rel = file.path("canonical", "posthoc_prediction_ladder_registry", "v1.2"), sha_file = "REGISTRY_SHA256.txt",
  freeze_commit = "e84919a3a8c76d920f8d6e9cefb4200f9f2d7a08", frozen_at = "2026-11-03T17:44:18+0100")
PPL_STAGE29 <- list(bundle_id = "ebb_v106_20261103_d4f3b7c",
                    manifest_sha256 = "046d4622d6212df143ab063f88e48c725251ce85fd5a20bcd8bd9eaf84549196",
                    files = c(C2 = "C2_estimates.csv", E = "E_multiplicity.csv", A2 = "A2_prediction_animals.csv", A3 = "A3_permutation_draws.csv"))
PPL_STAGE09 <- list(root_rel = "pipeline/09_early_prediction/10min",
                    input_file = "tables/model_ladder_input.csv",
                    input_sha256 = "50c3bc73529cfd7ee6692e765570d2616c2202463996ae282300888a8138839c")
PPL_STAGE14 <- list(root_rel = "analyses/systems_dashboard/5min",
                    scores_file = "tables/systems_sis_domain_heatmap_animal_scores.csv",
                    scores_sha256 = "be33cfb904a865f91e06844dd1999508fa435e626532c531814bdf1ec3bebf91",
                    record_repo_path = "docs/behavior_output_producer_reruns/stage14_20261102.csv",
                    record_sha256 = "6462e90f31a119272071da27026a857938aa15bb3be804769cccb6d4eef1cb83",  # LF form
                    heatmap_id = "cc1_a1", variant = "picked")
PPL_STAGE_DIR <- "29e_posthoc_prediction_ladder"
PPL_REAL_OUT_PATTERN <- "^(\\.tmp_)?v1\\.2_"
PPL_OPTIN_ENV <- "MMM_POSTHOC29E_REAL_RUN"

PPL_FEATURES <- c("Movement_mean", "Movement_rmssd", "Entropy_acf1")
PPL_DOMAINS <- c("shared_occupancy", "occupancy_dispersion", "temporal_flexibility", "temporal_volatility", "rest_like_posinact40")
PPL_CORR_ONLY <- "psychomotor_rate"
PPL_SEXES <- c("Female", "Male")
PPL_N <- list(animals = 111L, by_sex = c(Female = 58L, Male = 53L), max_missing_per_domain = 2L)
PPL_REGISTERED <- list(
  mean_only = character(0), movement_mean = "Movement_mean",
  primary_behavior_family = c("Movement_mean", "Movement_rmssd", "Entropy_acf1"),
  movement_mean_sex = c("Movement_mean", "Sex"),
  primary_behavior_family_sex = c("Movement_mean", "Movement_rmssd", "Entropy_acf1", "Sex"))
PPL_REGISTERED_ROLE <- c(mean_only = "reference_baseline", movement_mean = "primary_behavior_only",
                         primary_behavior_family = "primary_behavior_only", movement_mean_sex = "sex_adjusted_sensitivity",
                         primary_behavior_family_sex = "sex_adjusted_sensitivity")
PPL_SEX_MODELS <- c("movement_mean_sex", "primary_behavior_family_sex")
PPL_PR2_MODELS <- c("movement_mean", "primary_behavior_family")
PPL_EXPLORATORY <- c(
  stats::setNames(lapply(PPL_DOMAINS, function(d) d), paste0("alone_", PPL_DOMAINS)),
  stats::setNames(lapply(PPL_DOMAINS, function(d) c("Movement_mean", d)), paste0("movement_plus_", PPL_DOMAINS)),
  list(movement_plus_all_domains = c("Movement_mean", PPL_DOMAINS)))
PPL_PERM <- list(n = 1000L, seed = 20260811L)
PPL_CV <- list(k = 5L, repeats = 100L, seed = 521L)
PPL_GRID_N <- 101L
PPL_TOL <- 1e-12
PPL_TOL_MATRIX <- 1e-10
PPL_TIER <- c(A = "POST HOC sensitivity (registered model set; permutation added)", B = "POST HOC exploratory",
              C = "POST HOC descriptive display", D = "POST HOC descriptive display", E = "POST HOC descriptive reporting")
PPL_DECISION_BASIS <- "USER_REQUEST (2026-10-29): complete the permutation tests of the registered ladder and add the first-night Figure 1c domains as exploratory rungs (Extended Data 4 rework)"
PPL_TABLE_FILES <- c(ladder_registered = "tables/ladder_registered.csv", ladder_beyond_movement = "tables/ladder_beyond_movement.csv",
                     permutation_draws = "tables/permutation_draws.csv", feature_correlations = "tables/feature_correlations.csv",
                     animal_features = "tables/animal_features.csv", secondary_fit_lines = "tables/secondary_fit_lines.csv",
                     secondary_fit_coefficients = "tables/secondary_fit_coefficients.csv", interaction_per_sd = "tables/interaction_per_sd.csv")
PPL_AUDIT_FILES <- c(gates = "audit/gate_results.csv", inputs = "audit/input_hashes.csv", run = "audit/run_manifest.csv")
PPL_MANIFEST_FILE <- "audit/output_manifest.csv"
PPL_README <- "README.txt"

# ---------------------------------------------------------------- mode and identity
ppl_parse_mode <- function(args) {
  args <- as.character(args)
  if (!identical(args, "--real"))
    stop("Refusing to run: the only mode is --real (registry section 6: run once; no dry run on project data). ",
         "Synthetic checks: Rscript Testing/tests/test_posthoc_prediction_ladder.R", call. = FALSE)
  "REAL"
}
ppl_run_name <- function(commit) {
  if (!grepl("^[0-9a-f]{40}$", commit)) stop("Not a full git commit hash: ", commit, call. = FALSE)
  paste0("v", PPL_VERSION, "_", substr(commit, 1, 7))
}

# ---------------------------------------------------------------- Stage 09's functions (bodies unchanged)
# Copied from Analysis/09_early_prediction_model_ladder.R; Testing/tests/test_posthoc_prediction_ladder.R asserts that
# every body equals Stage 09's after the ppl_ prefix. outcome_col and bin_level are Stage 09's values.
ppl_safe_cor <- function(x, y, method = "pearson") {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < 4 || sd(x[ok]) == 0 || sd(y[ok]) == 0) return(NA_real_)
  suppressWarnings(cor(x[ok], y[ok], method = method))
}

ppl_impute_numeric_from_training <- function(train, test, predictors) {
  numeric_predictors <- predictors[
    predictors %in% names(train) &
      predictors %in% names(test) &
      vapply(train[predictors[predictors %in% names(train)]], is.numeric, logical(1))
  ]
  medians <- setNames(numeric(length(numeric_predictors)), numeric_predictors)

  for (predictor in numeric_predictors) {
    med <- median(train[[predictor]], na.rm = TRUE)
    if (!is.finite(med)) med <- 0
    medians[[predictor]] <- med
    train[[predictor]][is.na(train[[predictor]])] <- med
    test[[predictor]][is.na(test[[predictor]])] <- med
  }

  list(train = train, test = test, medians = medians)
}

ppl_prediction_metrics <- function(observed, predicted) {
  ok <- is.finite(observed) & is.finite(predicted)
  y <- observed[ok]
  p <- predicted[ok]
  baseline <- mean(y, na.rm = TRUE)
  tibble(
    n = length(y),
    pearson_r = ppl_safe_cor(y, p, "pearson"),
    spearman_rho = ppl_safe_cor(y, p, "spearman"),
    rmse = sqrt(mean((y - p)^2, na.rm = TRUE)),
    mae = mean(abs(y - p), na.rm = TRUE),
    baseline_rmse = sqrt(mean((y - baseline)^2, na.rm = TRUE)),
    cv_r2_vs_mean = 1 - sum((y - p)^2, na.rm = TRUE) / sum((y - baseline)^2, na.rm = TRUE)
  )
}

ppl_make_formula <- function(outcome = "outcome", predictors) {
  if (length(predictors) == 0) as.formula(paste0(outcome, " ~ 1")) else as.formula(paste(outcome, "~", paste(predictors, collapse = " + ")))
}

ppl_sanitize_model_predictors <- local({
  outcome_col <- "CombZ"
  function(predictors, dat, outcome = "outcome") {
    predictors <- unique(as.character(predictors))
    predictors <- predictors[!is.na(predictors) & predictors != ""]
    known_endpoint_cols <- if (exists("endpoint_cols")) endpoint_cols else character(0)
    leakage_cols <- unique(c(
      outcome,
      "outcome", "observed", "predicted", "residual", "abs_residual",
      outcome_col,
      known_endpoint_cols
    ))
    predictors <- setdiff(predictors, leakage_cols)
    predictors <- predictors[predictors %in% names(dat)]
    predictors
  }
})

ppl_loo_lm_predict <- function(dat, predictors, model_name, collect_coefficients = TRUE) {
  predictors <- ppl_sanitize_model_predictors(predictors, dat, outcome = "outcome")
  if (anyDuplicated(dat$AnimalNum)) {
    stop("loo_lm_predict() requires one model row per AnimalNum.", call. = FALSE)
  }
  pred <- rep(NA_real_, nrow(dat))
  coef_rows <- list()

  for (i in seq_len(nrow(dat))) {
    held_out_id <- dat$AnimalNum[i]
    train <- dat %>% filter(AnimalNum != held_out_id)
    test <- dat %>% filter(AnimalNum == held_out_id)
    prepared <- ppl_impute_numeric_from_training(train, test, predictors)
    train <- prepared$train
    test <- prepared$test
    form <- ppl_make_formula("outcome", predictors)
    fit <- try(lm(form, data = train), silent = TRUE)
    if (inherits(fit, "try-error")) next
    pred[i] <- tryCatch(as.numeric(predict(fit, newdata = test)), error = function(e) NA_real_)
    if (isTRUE(collect_coefficients)) {
      coef_rows[[i]] <- ppl_broom_like_coef(fit, held_out_animal = held_out_id, model_name = model_name)
    }
  }

  pred_tbl <- dat %>%
    transmute(
      AnimalNum, Group, Sex, BinLevel, ProximityInput,
      observed = outcome,
      predicted = pred,
      residual = observed - predicted,
      abs_residual = abs(residual),
      Model = model_name
    )

  list(predictions = pred_tbl, coefficients = bind_rows(coef_rows))
}

ppl_broom_like_coef <- function(fit, held_out_animal, model_name) {
  sm <- try(summary(fit)$coefficients, silent = TRUE)
  if (inherits(sm, "try-error")) return(tibble())
  tibble(
    held_out_animal = held_out_animal,
    Model = model_name,
    term = rownames(sm),
    estimate = sm[, 1],
    std_error = sm[, 2],
    statistic = sm[, 3],
    p_value = sm[, 4]
  )
}

ppl_make_grouped_folds <- function(dat, k = 5, repeats = 100, group_col = "AnimalNum", seed = 123) {
  if (!group_col %in% names(dat)) stop("Grouping column not found: ", group_col, call. = FALSE)
  if (anyNA(dat[[group_col]])) stop("Grouping IDs must not be missing.", call. = FALSE)
  set.seed(seed)
  ids <- unique(dat[[group_col]])
  k <- min(k, length(ids))
  fold_map <- map_dfr(seq_len(repeats), function(rep_i) {
    shuffled <- sample(ids)
    fold_id <- rep(seq_len(k), length.out = length(shuffled))
    tibble(Repeat = rep_i, Fold = fold_id, !!group_col := shuffled)
  })
  ppl_assert_grouped_fold_invariants(dat, fold_map, group_col)
  fold_map
}

ppl_assert_grouped_fold_invariants <- function(dat, fold_map, group_col = "AnimalNum") {
  ids <- unique(dat[[group_col]])
  if (!all(c("Repeat", "Fold", group_col) %in% names(fold_map))) {
    stop("Fold map is missing Repeat, Fold, or the grouping ID.", call. = FALSE)
  }
  fold_counts <- fold_map %>% count(Repeat, .data[[group_col]], name = "n_assignments")
  if (any(fold_counts$n_assignments != 1)) {
    stop("Each animal must have exactly one fold assignment per Repeat.", call. = FALSE)
  }
  coverage_ok <- fold_map %>%
    group_by(Repeat) %>%
    summarise(complete = setequal(.data[[group_col]], ids), .groups = "drop")
  if (!all(coverage_ok$complete)) {
    stop("Every Repeat must cover the complete animal set exactly once.", call. = FALSE)
  }
  fold_sizes <- fold_map %>% count(Repeat, Fold, name = "fold_size")
  balance <- fold_sizes %>%
    group_by(Repeat) %>%
    summarise(size_range = max(fold_size) - min(fold_size), .groups = "drop")
  if (any(balance$size_range > 1)) {
    stop("Fold sizes must differ by at most one animal within each Repeat.", call. = FALSE)
  }
  invisible(TRUE)
}

ppl_assert_repeated_cv_prediction_invariants <- function(pred_tbl) {
  required <- c("Model", "Repeat", "Fold", "AnimalNum")
  if (!all(required %in% names(pred_tbl))) {
    stop("Repeated-CV predictions are missing invariant-check columns.", call. = FALSE)
  }
  counts <- pred_tbl %>% count(Model, Repeat, AnimalNum, name = "n_predictions")
  if (any(counts$n_predictions != 1)) {
    stop("Every animal must have exactly one out-of-fold prediction row per Repeat and Model.", call. = FALSE)
  }
  if (any(!is.finite(pred_tbl$predicted))) {
    stop("Every animal must receive one finite out-of-fold prediction per Repeat and Model.", call. = FALSE)
  }
  model_animals <- pred_tbl %>% distinct(Model, AnimalNum) %>% count(Model, name = "n_animals")
  expected_n <- max(model_animals$n_animals)
  if (any(model_animals$n_animals != expected_n)) {
    stop("All repeated-CV models must cover the same complete animal set.", call. = FALSE)
  }
  repeat_coverage <- pred_tbl %>%
    distinct(Model, Repeat, AnimalNum) %>%
    count(Model, Repeat, name = "n_animals")
  if (any(repeat_coverage$n_animals != expected_n)) {
    stop("Every Model and Repeat must cover the complete animal set exactly once.", call. = FALSE)
  }
  invisible(TRUE)
}

ppl_kfold_lm_predict <- function(dat, predictors, model_name, fold_map, group_col = "AnimalNum") {
  predictors <- ppl_sanitize_model_predictors(predictors, dat, outcome = "outcome")
  if (anyDuplicated(dat[[group_col]])) {
    stop("kfold_lm_predict() requires one model row per animal.", call. = FALSE)
  }
  ppl_assert_grouped_fold_invariants(dat, fold_map, group_col)
  all_ids <- unique(dat[[group_col]])
  fold_keys <- fold_map %>% distinct(Repeat, Fold) %>% arrange(Repeat, Fold)
  pred_rows <- vector("list", nrow(fold_keys))

  for (i in seq_len(nrow(fold_keys))) {
    repeat_i <- fold_keys$Repeat[i]
    fold_i <- fold_keys$Fold[i]
    test_ids <- fold_map %>%
      filter(Repeat == repeat_i, Fold == fold_i) %>%
      pull(all_of(group_col))
    train_ids <- setdiff(all_ids, test_ids)
    if (length(intersect(train_ids, test_ids)) > 0) {
      stop("Training and test animal IDs overlap.", call. = FALSE)
    }
    train <- dat[dat[[group_col]] %in% train_ids, , drop = FALSE]
    test <- dat[dat[[group_col]] %in% test_ids, , drop = FALSE]
    prepared <- ppl_impute_numeric_from_training(train, test, predictors)
    train <- prepared$train
    test <- prepared$test
    fit <- try(lm(ppl_make_formula("outcome", predictors), data = train), silent = TRUE)
    pred <- if (inherits(fit, "try-error")) {
      rep(NA_real_, nrow(test))
    } else {
      tryCatch(as.numeric(predict(fit, newdata = test)), error = function(e) rep(NA_real_, nrow(test)))
    }
    pred_rows[[i]] <- test %>%
      transmute(
        Repeat = repeat_i,
        Fold = fold_i,
        AnimalNum, Group, Sex,
        observed = outcome,
        predicted = pred,
        Model = model_name
      )
  }
  predictions <- bind_rows(pred_rows)
  ppl_assert_repeated_cv_prediction_invariants(predictions)
  predictions
}

ppl_summarise_repeated_cv <- local({
  outcome_col <- "CombZ"
  bin_level <- "10min_based"
  function(pred_tbl, analysis_set) {
    if (nrow(pred_tbl) == 0) return(tibble())
    ppl_assert_repeated_cv_prediction_invariants(pred_tbl)
    pred_tbl %>%
      group_by(Model, Repeat) %>%
      group_modify(~ppl_prediction_metrics(.x$observed, .x$predicted)) %>%
      ungroup() %>%
      group_by(Model) %>%
      summarise(
        n_repeats = n_distinct(Repeat),
        mean_pearson_r = mean(pearson_r, na.rm = TRUE),
        median_pearson_r = median(pearson_r, na.rm = TRUE),
        mean_spearman_rho = mean(spearman_rho, na.rm = TRUE),
        mean_rmse = mean(rmse, na.rm = TRUE),
        mean_mae = mean(mae, na.rm = TRUE),
        mean_cv_r2 = mean(cv_r2_vs_mean, na.rm = TRUE),
        cv_r2_q025 = quantile(cv_r2_vs_mean, 0.025, na.rm = TRUE, names = FALSE),
        cv_r2_q975 = quantile(cv_r2_vs_mean, 0.975, na.rm = TRUE, names = FALSE),
        .groups = "drop"
      ) %>%
      mutate(
        cv_r2_ci_low = cv_r2_q025,
        cv_r2_ci_high = cv_r2_q975,
        interval_type = "2.5-97.5% quantiles across repeated CV splits",
        legacy_ci_column_note = "cv_r2_ci_low/high are compatibility aliases for resampling quantiles, not confidence intervals",
        BinLevel = bin_level,
        Outcome = outcome_col,
        CVScheme = "repeated_grouped_kfold_leave_animals_intact",
        DurationAnalysisSet = analysis_set
      )
  }
})

# ---------------------------------------------------------------- data
#' The model table: model_ladder_input (row order kept) with the five rung domains and psychomotor_rate joined as columns.
#' `mli` = model_ladder_input (AnimalNum character); `scores` = the Stage 14 animal-score file.
ppl_model_data <- function(mli, scores, st14 = PPL_STAGE14, domains = c(PPL_DOMAINS, PPL_CORR_ONLY)) {
  d <- as.data.frame(mli, stringsAsFactors = FALSE)
  s <- data.table::as.data.table(scores)[heatmap_id == st14$heatmap_id & variant == st14$variant & row_key %in% domains]
  w <- data.table::dcast(s[, .(AnimalNum = as.character(AnimalNum), row_key, DomainScore = as.numeric(DomainScore))],
                         AnimalNum ~ row_key, value.var = "DomainScore")
  idx <- match(as.character(d$AnimalNum), w$AnimalNum)
  for (k in domains) d[[k]] <- if (k %in% names(w)) w[[k]][idx] else NA_real_
  d
}

# ---------------------------------------------------------------- the exact matrix form of LOAO (registry section 2)
#' For a fixed design, the LOAO predictions of loo_lm_predict are W %*% y: row i holds the least-squares weights of the
#' fit without animal i (training-median imputation of that fit) applied to animal i. Computed once per model.
ppl_loo_weights <- function(dat, predictors) {
  d <- as.data.frame(dat, stringsAsFactors = FALSE)
  if ("Sex" %in% predictors) d$Sex <- factor(d$Sex, levels = PPL_SEXES)
  num <- setdiff(predictors, "Sex")
  rhs <- if (length(predictors)) stats::reformulate(predictors) else ~ 1
  n <- nrow(d); W <- matrix(0, n, n)
  for (i in seq_len(n)) {
    tr <- d[-i, , drop = FALSE]; te <- d[i, , drop = FALSE]
    for (p in num) { med <- stats::median(tr[[p]], na.rm = TRUE); if (!is.finite(med)) med <- 0
      tr[[p]][is.na(tr[[p]])] <- med; te[[p]][is.na(te[[p]])] <- med }
    Xtr <- stats::model.matrix(rhs, tr); Xte <- stats::model.matrix(rhs, te)
    q <- qr(Xtr)
    if (q$rank < ncol(Xtr)) stop("Rank-deficient design without animal ", i, call. = FALSE)
    A <- qr.coef(q, diag(n - 1L))                 # p x (n - 1): coefficient = A %*% y_train
    W[i, -i] <- as.numeric(Xte %*% A)
  }
  W
}
ppl_r2 <- function(y, p) 1 - sum((y - p)^2) / sum((y - mean(y))^2)

#' Full outcome permutation (Stage 09's scheme): seed set once, sample(y) per draw; statistic LOAO R2.
ppl_perm_full <- function(W, y, n = PPL_PERM$n, seed = PPL_PERM$seed) {
  set.seed(seed)
  vapply(seq_len(n), function(b) { yp <- sample(y, replace = FALSE); ppl_r2(yp, as.numeric(W %*% yp)) }, 0)
}
#' Within-sex outcome permutation: seed set once; per draw, for Sex in Female then Male, y[idx] <- y[idx][sample.int(length(idx))].
ppl_perm_within_sex <- function(W, y, sex, n = PPL_PERM$n, seed = PPL_PERM$seed, sexes = PPL_SEXES) {
  ix <- lapply(sexes, function(s) which(sex == s))
  set.seed(seed)
  vapply(seq_len(n), function(b) { yp <- y
    for (idx in ix) yp[idx] <- y[idx][sample.int(length(idx))]
    ppl_r2(yp, as.numeric(W %*% yp)) }, 0)
}
#' Freedman-Lane permutation of the increment over the reduced model: y* = f + e[sample.int(n)] with f, e from the
#' in-sample fit of the reduced model; statistic LOAO R2(full, y*) - LOAO R2(reduced, y*).
ppl_perm_freedman_lane <- function(W_full, W_red, y, f, e, n = PPL_PERM$n, seed = PPL_PERM$seed) {
  set.seed(seed)
  vapply(seq_len(n), function(b) { ys <- f + e[sample.int(length(e))]
    ppl_r2(ys, as.numeric(W_full %*% ys)) - ppl_r2(ys, as.numeric(W_red %*% ys)) }, 0)
}
ppl_perm_p <- function(null, observed) { fin <- null[is.finite(null)]; (sum(fin >= observed) + 1) / (length(fin) + 1) }
ppl_null_summary <- function(null) { fin <- null[is.finite(null)]
  list(null_median = stats::median(fin), null_q025 = stats::quantile(fin, 0.025, names = FALSE), null_q975 = stats::quantile(fin, 0.975, names = FALSE),
       n_finite = length(fin)) }

# ---------------------------------------------------------------- compute (registry section 3)
#' Everything of section 3. `md` = ppl_model_data(); `c2`, `em`, `a3` = the Stage 29 bundle tables. `checks` = the number
#' of permutation draws re-done with the copied loop function (gate on the matrix form). Returns the eight tables and the
#' reproduction values the gates compare.
ppl_compute <- function(md, c2, em, a3, checks = 3L, perm = PPL_PERM, cv = PPL_CV) {
  md <- as.data.frame(md, stringsAsFactors = FALSE); y <- md$outcome; n <- nrow(md)
  all_specs <- c(PPL_REGISTERED, PPL_EXPLORATORY)
  # LOAO by the copied Stage 09 loop, and the matrix form
  loo <- lapply(names(all_specs), function(m) ppl_loo_lm_predict(md, all_specs[[m]], m, collect_coefficients = FALSE)$predictions)
  names(loo) <- names(all_specs)
  W <- lapply(all_specs, function(p) ppl_loo_weights(md, p))
  loo_r2 <- vapply(names(all_specs), function(m) ppl_prediction_metrics(loo[[m]]$observed, loo[[m]]$predicted)$cv_r2_vs_mean, 0)
  matrix_dev <- vapply(names(all_specs), function(m) max(abs(as.numeric(W[[m]] %*% y) - loo[[m]]$predicted)), 0)
  # repeated grouped five-fold
  fm <- ppl_make_grouped_folds(md, k = cv$k, repeats = cv$repeats, seed = cv$seed)
  kp <- dplyr::bind_rows(lapply(names(all_specs), function(m) ppl_kfold_lm_predict(md, all_specs[[m]], m, fm)))
  cvs <- as.data.frame(ppl_summarise_repeated_cv(kp, "full"))
  per_rep <- kp %>% group_by(Model, Repeat) %>% group_modify(~ppl_prediction_metrics(.x$observed, .x$predicted)) %>% ungroup() %>%
    select(Model, Repeat, cv_r2_vs_mean) %>% as.data.frame()
  cv_of <- function(m, col) cvs[[col]][match(m, cvs$Model)]
  rep_r2 <- function(m) { r <- per_rep[per_rep$Model == m, ]; r$cv_r2_vs_mean[order(r$Repeat)] }

  # ---- A: registered ladder
  draws <- list(); add_draws <- function(m, scheme, stat, obs, null) draws[[length(draws) + 1L]] <<- data.table::data.table(
    model_id = m, permutation_scheme = scheme, statistic = stat, permutation_id = c(0L, seq_along(null)),
    is_observed = c(TRUE, rep(FALSE, length(null))), value = c(obs, null), seed = perm$seed)
  pr2 <- data.table::as.data.table(em)[family_id == "PR2"]
  null_pr2 <- lapply(PPL_PR2_MODELS, function(m) ppl_perm_full(W[[m]], y, perm$n, perm$seed)); names(null_pr2) <- PPL_PR2_MODELS
  null_sex <- lapply(PPL_SEX_MODELS, function(m) ppl_perm_within_sex(W[[m]], y, md$Sex, perm$n, perm$seed)); names(null_sex) <- PPL_SEX_MODELS
  for (m in PPL_PR2_MODELS) add_draws(m, "full outcome permutation (Stage 09 PR2; re-exported)", "loao_r2", loo_r2[[m]], null_pr2[[m]])
  for (m in PPL_SEX_MODELS) add_draws(m, "outcome permutation within sex", "loao_r2", loo_r2[[m]], null_sex[[m]])
  p_sex <- vapply(PPL_SEX_MODELS, function(m) ppl_perm_p(null_sex[[m]], loo_r2[[m]]), 0)
  holm_sex <- stats::p.adjust(p_sex, "holm")
  reg <- data.table::rbindlist(lapply(names(PPL_REGISTERED), function(m) {
    is_pr2 <- m %in% PPL_PR2_MODELS; is_sex <- m %in% PPL_SEX_MODELS
    nul <- if (is_pr2) null_pr2[[m]] else if (is_sex) null_sex[[m]] else NULL
    ns <- if (is.null(nul)) list(null_median = NA_real_, null_q025 = NA_real_, null_q975 = NA_real_, n_finite = NA_integer_) else ppl_null_summary(nul)
    r <- pr2[member == paste0("permutation|", m)]
    data.table::data.table(model_id = m, role = PPL_REGISTERED_ROLE[[m]], predictors = paste(PPL_REGISTERED[[m]], collapse = " + "), n = n,
      loao_r2 = loo_r2[[m]], repeated_cv_mean_r2 = cv_of(m, "mean_cv_r2"), cv_r2_q025 = cv_of(m, "cv_r2_q025"), cv_r2_q975 = cv_of(m, "cv_r2_q975"),
      permutation_scheme = if (is_pr2) "full outcome permutation with LOAO refit (Stage 09)" else if (is_sex) "outcome permutation within sex with LOAO refit" else "none",
      permutation_p = if (is_pr2) r$p_raw else if (is_sex) p_sex[[m]] else NA_real_,
      permutation_p_recomputed = if (is.null(nul)) NA_real_ else ppl_perm_p(nul, loo_r2[[m]]),
      p_source = if (is_pr2) "Stage 09 (ebb E_multiplicity PR2, stored)" else if (is_sex) "29e (new)" else "",
      family = if (is_pr2) "PR2 (Holm, m = 2)" else if (is_sex) "29e-SEX (Holm, m = 2)" else "",
      p_adjusted = if (is_pr2) r$p_adjusted else if (is_sex) holm_sex[[m]] else NA_real_,
      null_median = ns$null_median, null_q025 = ns$null_q025, null_q975 = ns$null_q975,
      n_permutations = if (is.null(nul)) NA_integer_ else perm$n, seed = if (is.null(nul)) NA_integer_ else perm$seed,
      not_tested_reason = if (is.null(nul)) "intercept only: no predictor to permute" else "",
      tier = if (is_sex) PPL_TIER[["A"]] else "registered (Stage 09)")
  }))

  # ---- B: beyond movement
  red <- stats::lm(outcome ~ Movement_mean, data = md); f <- unname(stats::fitted(red)); e <- unname(stats::residuals(red))
  rho_mov <- function(d) ppl_safe_cor(md[[d]], md$Movement_mean, "spearman")
  bm <- data.table::rbindlist(lapply(names(PPL_EXPLORATORY), function(m) {
    p <- PPL_EXPLORATORY[[m]]; alone <- startsWith(m, "alone_"); dom <- setdiff(p, "Movement_mean")
    if (alone) { nul <- ppl_perm_full(W[[m]], y, perm$n, perm$seed); obs <- loo_r2[[m]]; stat <- "loao_r2"; sch <- "full outcome permutation with LOAO refit (Stage 09 scheme)" }
    else { nul <- ppl_perm_freedman_lane(W[[m]], W[["movement_mean"]], y, f, e, perm$n, perm$seed); obs <- loo_r2[[m]] - loo_r2[["movement_mean"]]
           stat <- "delta_loao_r2"; sch <- "Freedman-Lane permutation of the increment over movement_mean, LOAO refit of both models" }
    add_draws(m, sch, stat, obs, nul)
    dr <- if (alone) rep(NA_real_, cv$repeats) else rep_r2(m) - rep_r2("movement_mean")
    ns <- ppl_null_summary(nul)
    data.table::data.table(model_id = m, kind = if (alone) "alone" else if (length(dom) > 1L) "added_all" else "added",
      domain = paste(dom, collapse = " + "), predictors = paste(p, collapse = " + "), n = n,
      n_missing_imputed = sum(vapply(dom, function(d) sum(is.na(md[[d]])), 0L)),
      domain_spearman_with_movement = if (length(dom) == 1L) rho_mov(dom) else NA_real_,
      loao_r2 = loo_r2[[m]], repeated_cv_mean_r2 = cv_of(m, "mean_cv_r2"), cv_r2_q025 = cv_of(m, "cv_r2_q025"), cv_r2_q975 = cv_of(m, "cv_r2_q975"),
      delta_loao_r2 = if (alone) NA_real_ else obs,
      delta_cv_mean = if (alone) NA_real_ else mean(dr), delta_cv_q025 = if (alone) NA_real_ else stats::quantile(dr, 0.025, names = FALSE),
      delta_cv_q975 = if (alone) NA_real_ else stats::quantile(dr, 0.975, names = FALSE),
      statistic = stat, observed_statistic = obs, null_median = ns$null_median, null_q025 = ns$null_q025, null_q975 = ns$null_q975,
      permutation_scheme = sch, permutation_p = ppl_perm_p(nul, obs), n_permutations = perm$n, seed = perm$seed,
      family = if (alone) "29e-ALONE (BH, m = 5)" else "29e-ADD (BH, m = 6)", tier = PPL_TIER[["B"]])
  }))
  bm[, q_bh := stats::p.adjust(permutation_p, "BH"), by = family]

  # ---- C: correlations
  vars <- c(PPL_FEATURES, PPL_CORR_ONLY, PPL_DOMAINS)
  cor_tab <- data.table::rbindlist(lapply(vars, function(a) data.table::rbindlist(lapply(vars, function(b) {
    ok <- is.finite(md[[a]]) & is.finite(md[[b]])
    data.table::data.table(variable_1 = a, variable_2 = b, n = sum(ok),
                           spearman_rho = if (a == b) 1 else ppl_safe_cor(md[[a]], md[[b]], "spearman")) }))))
  cor_tab[, `:=`(tier = PPL_TIER[["C"]], window = "first active phase after the first cage change (18:30-06:30)")]

  # ---- D: animals and display lines
  anim <- data.table::data.table(AnimalNum = as.character(md$AnimalNum), Group = md$Group, Sex = md$Sex, CombZ = md$outcome)
  for (k in c(PPL_FEATURES, PPL_CORR_ONLY, PPL_DOMAINS)) data.table::set(anim, j = k, value = md[[k]])
  fl <- list(); fc <- list()
  for (x in c("Movement_rmssd", "Entropy_acf1")) {
    dd <- data.frame(x = md[[x]], y = md$outcome); fit <- stats::lm(y ~ x, data = dd); dfr <- fit$df.residual; tc <- stats::qt(0.975, dfr)
    g <- data.frame(x = seq(min(dd$x), max(dd$x), length.out = PPL_GRID_N)); pr <- stats::predict(fit, newdata = g, se.fit = TRUE)
    fl[[x]] <- data.table::data.table(feature = x, grid_index = seq_len(PPL_GRID_N), x = g$x, fit = unname(pr$fit), se_fit = unname(pr$se.fit),
      df_residual = dfr, t_crit = tc, ci_low = unname(pr$fit - tc * pr$se.fit), ci_high = unname(pr$fit + tc * pr$se.fit), level = 0.95, n = nrow(dd))
    cf <- summary(fit)$coefficients
    fc[[x]] <- data.table::data.table(feature = x, term = c("intercept", "slope"), estimate = unname(cf[, 1]), se = unname(cf[, 2]),
      df_residual = dfr, n = nrow(dd), r_squared = summary(fit)$r.squared)
  }
  fl <- data.table::rbindlist(fl)[, tier := PPL_TIER[["D"]]]; fc <- data.table::rbindlist(fc)[, tier := PPL_TIER[["D"]]]
  anim[, tier := PPL_TIER[["D"]]]

  # ---- E: interactions per SD
  c2x <- data.table::as.data.table(c2)[source == "stage09" & model_id == "stage09_feature_x_sex"]
  pr3 <- data.table::as.data.table(em)[family_id == "PR3"]
  ix <- data.table::rbindlist(lapply(PPL_FEATURES, function(x) {
    s <- stats::sd(md[[x]]); z <- (md[[x]] - mean(md[[x]])) / s
    fit <- stats::lm(y ~ z * Sex, data = data.frame(y = md$outcome, z = z, Sex = factor(md$Sex, levels = PPL_SEXES)))
    cf <- summary(fit)$coefficients["z:SexMale", ]; dfr <- fit$df.residual; tc <- stats::qt(0.975, dfr)
    st <- c2x[construct == x]; pp <- pr3[member == paste0("feature_x_Sex|", x)]
    data.table::data.table(feature = x, n = nrow(md), feature_sd = s, estimate_per_sd = unname(cf[1]), se_per_sd = unname(cf[2]),
      t = unname(cf[3]), df = dfr, p_recomputed = unname(cf[4]), ci_low_per_sd = unname(cf[1] - tc * cf[2]), ci_high_per_sd = unname(cf[1] + tc * cf[2]),
      stored_estimate = st$estimate, stored_ci_low = st$ci_low, stored_ci_high = st$ci_high, p_stored = pp$p_raw, q_bh_stored = pp$p_adjusted,
      term = "slope difference per SD of the feature, male minus female (lm(outcome ~ z * Sex))", tier = PPL_TIER[["E"]])
  }))

  # ---- reproduction values for the gates
  a3 <- data.table::as.data.table(a3)
  a3_dev <- vapply(PPL_PR2_MODELS, function(m) {
    s <- a3[model_id == m & is_observed %in% c(FALSE, "FALSE")][order(as.integer(permutation_id))]
    if (nrow(s) != perm$n) return(Inf); max(abs(as.numeric(s$performance_value) - null_pr2[[m]])) }, 0)
  slow_dev <- vapply(c(PPL_SEX_MODELS, "alone_rest_like_posinact40"), function(m) {
    nul <- if (m %in% PPL_SEX_MODELS) null_sex[[m]] else ppl_perm_full(W[[m]], y, perm$n, perm$seed)
    sx <- lapply(PPL_SEXES, function(s) which(md$Sex == s))
    set.seed(perm$seed); dev <- 0                  # after ppl_perm_full, which sets and consumes the seed itself
    for (b in seq_len(checks)) { d2 <- md
      if (m %in% PPL_SEX_MODELS) { yp <- y; for (idx in sx) yp[idx] <- y[idx][sample.int(length(idx))] } else yp <- sample(y, replace = FALSE)
      d2$outcome <- yp; pr <- ppl_loo_lm_predict(d2, all_specs[[m]], m, collect_coefficients = FALSE)$predictions
      dev <- max(dev, abs(ppl_prediction_metrics(pr$observed, pr$predicted)$cv_r2_vs_mean - nul[b])) }
    dev }, 0)
  list(ladder_registered = reg, ladder_beyond_movement = bm, permutation_draws = data.table::rbindlist(draws),
       feature_correlations = cor_tab, animal_features = anim, secondary_fit_lines = fl, secondary_fit_coefficients = fc,
       interaction_per_sd = ix,
       repro = list(matrix_dev = matrix_dev, a3_dev = a3_dev, slow_perm_dev = slow_dev, loo_r2 = loo_r2, cvs = cvs))
}

# ---------------------------------------------------------------- gates (registry section 4)
ppl_population_gates <- function(mli, scores, a2, n = PPL_N, st14 = PPL_STAGE14) {
  d <- data.table::as.data.table(mli); g <- list(); add <- function(name, ok, detail = "") g[[length(g) + 1L]] <<- phc_gate("2-population", name, ok, detail)
  miss <- setdiff(c("AnimalNum", "Group", "Sex", "outcome", "BinLevel", "ProximityInput", PPL_FEATURES), names(d))
  add("model_ladder_input has AnimalNum, Group, Sex, outcome, BinLevel, ProximityInput and the three features", !length(miss), paste(miss, collapse = ","))
  if (length(miss)) return(data.table::rbindlist(g))
  add(sprintf("%d animals, one row each", n$animals), nrow(d) == n$animals && !anyDuplicated(d$AnimalNum), paste(nrow(d), data.table::uniqueN(d$AnimalNum)))
  cnt <- d[, .N, by = Sex]
  add(sprintf("animals per sex = %s", paste(names(n$by_sex), n$by_sex, collapse = ", ")),
      all(vapply(names(n$by_sex), function(s) isTRUE(cnt[Sex == s, N] == n$by_sex[[s]]), TRUE)), paste(cnt[order(Sex), paste(Sex, N)], collapse = ", "))
  add("no missing outcome or Stage 09 feature", !anyNA(d[, c("outcome", PPL_FEATURES), with = FALSE]))
  a <- data.table::as.data.table(a2); m <- match(d$AnimalNum, as.character(a$AnimalNum))
  add("Group and CombZ of model_ladder_input = the Stage 29 bundle's A2 (same animals)", !anyNA(m) && nrow(a) == nrow(d) &&
        identical(as.character(d$Group), as.character(a$Group[m])) && isTRUE(max(abs(d$outcome - as.numeric(a$observed_CombZ[m]))) <= PPL_TOL), sum(is.na(m)))
  s <- data.table::as.data.table(scores)[heatmap_id == st14$heatmap_id & variant == st14$variant]
  doms <- c(PPL_DOMAINS, PPL_CORR_ONLY)
  add("Stage 14 cc1_a1 / picked holds the six domains", all(doms %in% s$row_key), paste(setdiff(doms, s$row_key), collapse = ","))
  s <- s[row_key %in% doms]
  per <- s[, .(n = .N, n_animals = data.table::uniqueN(AnimalNum)), by = row_key]
  add("one score per animal and domain, covering exactly the 111 model animals",
      all(per$n == per$n_animals) && all(vapply(doms, function(k) setequal(as.character(s[row_key == k, AnimalNum]), d$AnimalNum), TRUE)),
      paste(per$row_key, per$n, collapse = "; "))
  nmiss <- s[, .(n_na = sum(!is.finite(as.numeric(DomainScore)))), by = row_key]
  add(sprintf("at most %d missing scores per domain", n$max_missing_per_domain), all(nmiss$n_na <= n$max_missing_per_domain),
      paste(nmiss$row_key, nmiss$n_na, collapse = "; "))
  data.table::rbindlist(g)
}

ppl_output_gates <- function(R, c2, em, tol = PPL_TOL, tol_m = PPL_TOL_MATRIX, perm = PPL_PERM) {
  g <- list(); add <- function(name, ok, detail = "") g[[length(g) + 1L]] <<- phc_gate("3-compute", name, ok, detail)
  c2 <- data.table::as.data.table(c2); reg <- R$ladder_registered; rp <- R$repro
  st <- function(m, est, col) c2[source == "stage09" & model_id == paste0("stage09_", m) & estimand == est][[col]]
  dv <- unlist(lapply(names(PPL_REGISTERED), function(m) { r <- reg[model_id == m]
    c(r$loao_r2 - st(m, "LOAO_R2", "estimate"), r$repeated_cv_mean_r2 - st(m, "repeated_CV_mean_R2", "estimate"),
      r$cv_r2_q025 - st(m, "repeated_CV_mean_R2", "ci_low"), r$cv_r2_q975 - st(m, "repeated_CV_mean_R2", "ci_high")) }))
  add(sprintf("the five registered models reproduce C2 (LOAO R2, repeated-CV mean, both quantiles) within %g", tol),
      length(dv) == 20L && all(abs(dv) <= tol), s30fb_num_chr(max(abs(dv))))
  add(sprintf("matrix form = loo_lm_predict for all %d models within %g", length(rp$matrix_dev), tol_m), all(rp$matrix_dev <= tol_m), s30fb_num_chr(max(rp$matrix_dev)))
  add(sprintf("matrix form reproduces Stage 09's 1000 draws (A3) of both behaviour-only models within %g", tol_m), all(rp$a3_dev <= tol_m), s30fb_num_chr(max(rp$a3_dev)))
  add(sprintf("the first permutation draws re-done with loo_lm_predict = the matrix form within %g", tol_m), all(rp$slow_perm_dev <= tol_m), s30fb_num_chr(max(rp$slow_perm_dev)))
  pr2 <- reg[model_id %in% PPL_PR2_MODELS]
  add(sprintf("recomputed P of both behaviour-only models = the stored PR2 P within %g", tol), nrow(pr2) == 2L &&
        all(abs(pr2$permutation_p_recomputed - pr2$permutation_p) <= tol), paste(pr2$permutation_p_recomputed, collapse = ","))
  ix <- R$interaction_per_sd
  rel <- function(a, b) abs(a - b) / pmax(abs(b), 1e-300)
  add("interaction per SD = stored estimate and interval x SD (relative 1e-9)", nrow(ix) == 3L &&
        all(rel(ix$estimate_per_sd, ix$stored_estimate * ix$feature_sd) <= 1e-9) && all(rel(ix$ci_low_per_sd, ix$stored_ci_low * ix$feature_sd) <= 1e-9) &&
        all(rel(ix$ci_high_per_sd, ix$stored_ci_high * ix$feature_sd) <= 1e-9))
  add(sprintf("interaction P = the stored PR3 P within %g", tol), all(abs(ix$p_recomputed - ix$p_stored) <= tol), s30fb_num_chr(max(abs(ix$p_recomputed - ix$p_stored))))
  ps <- c(reg$permutation_p[!is.na(reg$permutation_p)], R$ladder_beyond_movement$permutation_p)
  add("every permutation P in (0, 1]", all(ps > 0 & ps <= 1))
  dr <- R$permutation_draws[is_observed == FALSE, .(n = .N, fin = sum(is.finite(value))), by = model_id]
  add("1000 finite null draws per permuted model (4 registered + 11 exploratory)", nrow(dr) == 15L && all(dr$n == perm$n & dr$fin == perm$n), nrow(dr))
  bm <- R$ladder_beyond_movement
  add("intervals ordered (repeated-CV and paired increment quantiles)",
      all(reg$cv_r2_q025 <= reg$cv_r2_q975) && all(bm$cv_r2_q025 <= bm$cv_r2_q975) && all(bm$delta_cv_q025 <= bm$delta_cv_q975, na.rm = TRUE))
  ct <- R$feature_correlations; m <- data.table::dcast(ct, variable_1 ~ variable_2, value.var = "spearman_rho"); mm <- as.matrix(m[, -1])
  add("correlation matrix 9 x 9, symmetric, unit diagonal", nrow(mm) == 9L && ncol(mm) == 9L && max(abs(mm - t(mm))) <= tol && all(diag(mm) == 1))
  add("display lines: 101 grid rows per secondary feature, band contains the line",
      nrow(R$secondary_fit_lines) == 2L * PPL_GRID_N && all(R$secondary_fit_lines$ci_low <= R$secondary_fit_lines$fit & R$secondary_fit_lines$fit <= R$secondary_fit_lines$ci_high))
  data.table::rbindlist(g)
}

# ---------------------------------------------------------------- writer (once, read-only)
ppl_blocking_entries <- function(out_root) {
  if (!dir.exists(out_root)) return(character())
  e <- list.files(out_root, all.files = TRUE, no.. = TRUE)
  e[grepl(PPL_REAL_OUT_PATTERN, e)]
}
ppl_write_run <- function(out_root, run_name, tables, audit, readme, .before_verify = NULL) {
  blk <- ppl_blocking_entries(out_root)
  if (length(blk)) stop("Refusing to write: an earlier REAL run or staging folder exists (registry: run once): ",
                        paste(file.path(out_root, blk), collapse = ", "), call. = FALSE)
  if (!setequal(names(tables), names(PPL_TABLE_FILES)) || !setequal(names(audit), names(PPL_AUDIT_FILES)))
    stop("Table / audit set differs from the declared set.", call. = FALSE)
  bd <- file.path(out_root, run_name); stg <- file.path(out_root, paste0(".tmp_", run_name))
  if (!dir.exists(out_root)) dir.create(out_root, recursive = TRUE)
  dir.create(file.path(stg, "tables"), recursive = TRUE); dir.create(file.path(stg, "audit"))
  for (k in names(PPL_TABLE_FILES)) s30fb_write_csv(phc_no_dquote(tables[[k]]), file.path(stg, PPL_TABLE_FILES[[k]]))
  for (k in names(PPL_AUDIT_FILES)) s30fb_write_csv(phc_no_dquote(audit[[k]]), file.path(stg, PPL_AUDIT_FILES[[k]]))
  con <- file(file.path(stg, PPL_README), open = "wb"); writeLines(enc2utf8(readme), con, useBytes = TRUE); close(con)
  rel <- sort(c(unname(PPL_TABLE_FILES), unname(PPL_AUDIT_FILES), PPL_README))
  man <- data.table::data.table(file = rel, bytes = as.numeric(file.size(file.path(stg, rel))),
                                sha256 = vapply(file.path(stg, rel), s30fb_sha, "", USE.NAMES = FALSE))
  s30fb_write_csv(man, file.path(stg, PPL_MANIFEST_FILE))
  if (dir.exists(bd)) stop("Run folder appeared during the write: ", bd, call. = FALSE)
  if (!file.rename(stg, bd)) stop("Could not rename ", stg, " to ", bd, call. = FALSE)
  Sys.chmod(list.files(bd, recursive = TRUE, full.names = TRUE), mode = "0444")
  if (is.function(.before_verify)) .before_verify(bd)
  post <- ppl_verify_written(bd, man)
  if (!all(post$passed)) stop("Post-write verification failed (folder left for inspection): ", paste(post$gate[!post$passed], collapse = "; "), call. = FALSE)
  list(dir = bd, manifest = man, manifest_sha256 = s30fb_sha(file.path(bd, PPL_MANIFEST_FILE)), post_gates = post)
}
ppl_verify_written <- function(bd, manifest) {
  m <- data.table::as.data.table(manifest); mf <- file.path(bd, PPL_MANIFEST_FILE)
  back <- if (file.exists(mf)) data.table::fread(mf, colClasses = "character") else data.table::data.table(file = character(), sha256 = character())
  chk <- s30fb_manifest_check(bd, m); extra <- setdiff(s30fb_files_on_disk(bd), c(m$file, PPL_MANIFEST_FILE))
  fl <- list.files(bd, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  rbind(phc_gate("5-write", "output_manifest read back = the manifest written", identical(back$file, m$file) && identical(back$sha256, m$sha256), mf),
        phc_gate("5-write", "every file = output_manifest (bytes, SHA-256); nothing else in the folder", nrow(chk) > 0L && all(chk$ok) && !length(extra),
                 paste(c(chk$file[!chk$ok], extra), collapse = ",")),
        phc_gate("5-write", "every written file is read-only", length(fl) > 0L && all(file.access(fl, 2L) != 0L), bd))
}
