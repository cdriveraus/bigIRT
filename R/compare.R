## Comparing fits with each other and with simulation truth: parameters in
## one convention (extractMIRTpars), item-curve and parameter recovery
## (compareIRTmodels).

#' Extract Comparable MIRT Parameters
#'
#' Extracts a common set of multidimensional IRT parameters from either a
#' `bigIRT` fit or a [`mirt`](https://cran.r-project.org/package=mirt) fit.
#'
#' @param object A fitted `bigIRT` object or a `mirt` `SingleGroupClass`
#'   object.
#' @param score_method Character string passed to `mirt::fscores()` when
#'   extracting abilities from a `mirt` fit.
#'
#' @return A list with components `source`, `A`, `B`, `C`, `D`, `Ability`,
#'   `corr`, and `latent_mean` and `latent_sd`: the mean and standard
#'   deviation of the latent variable on the solution's own metric, which is
#'   what a normalisation should use. `Ability` holds point estimates, whose
#'   spread understates the latent scale. For a `bigIRT` fit they come from the
#'   posterior by the law of total variance (variance of the posterior modes
#'   plus the mean posterior variance), for a `mirt` fit from its estimated
#'   latent distribution; they are `NULL` for a simulation, whose `Ability` is
#'   the latent variable itself, and for a fit that kept no posterior
#'   precision.
#' @export
extractMIRTpars <- function(object, score_method = "EAP"){
  if(inherits(object, "bigIRT_simIRT")){
    ability <- as.matrix(object$Ability)
    if(is.null(dim(ability))) ability <- matrix(as.numeric(ability), ncol = 1)
    K <- ncol(ability)
    factor_names <- colnames(ability)
    if(is.null(factor_names)) factor_names <- paste0("F", seq_len(K))
    colnames(ability) <- factor_names

    ## The upper asymptote is taken from the simulation, like every other
    ## parameter. It used to be set to 1 for every item on both paths, so 4PL
    ## curve recovery was scored against curves the data did not come from
    ## (test-compare-truth.R).
    if(!is.null(object$primaryScale)){
      A <- as.matrix(object$A)
      B <- as.numeric(object$B)
      C <- as.numeric(object$C)
      D <- as.numeric(object$D)
      rownames(A) <- if(!is.null(rownames(A))) rownames(A) else as.character(seq_len(nrow(A)))
      colnames(A) <- factor_names
    } else {
      A_in <- as.matrix(object$A)
      B_in <- as.matrix(object$B)
      C_in <- as.matrix(object$C)
      D_in <- as.matrix(object$D)
      nitems_per_scale <- nrow(A_in)
      total_items <- nitems_per_scale * K
      A <- matrix(0, nrow = total_items, ncol = K)
      B <- numeric(total_items)
      C <- numeric(total_items)
      D <- rep(1, total_items)
      item_names <- character(total_items)
      idx <- 1L
      ## PARAMETERISATION. The two simIRT paths do not agree about B, and
      ## everything downstream here works in intercepts.
      ##
      ##   mirt = TRUE   generates logistic(a'theta - b), so B is already an
      ##                 intercept and is taken as given in the branch above.
      ##   legacy        generates logistic(a (theta - b)), so B is a
      ##                 difficulty and the intercept is a*b.
      ##
      ## Passing the difficulty through unconverted compared a difficulty
      ## against fitIRT's intercept, which inflated difficulty RMSE by about
      ## a factor of two and a half. It is invisible in mean bias, grows with
      ## |b|, and does not shrink with N, so it reads as a calibration
      ## failure rather than a units error. Verified against the simulator's
      ## own probabilities: dat$p matches logistic(A*(Ability - B)) to 2e-09
      ## in legacy mode and logistic(A*Ability - B) to 2e-09 under mirt.
      for(k in seq_len(K)){
        rows <- idx:(idx + nitems_per_scale - 1L)
        A[rows, k] <- A_in[, k]
        B[rows] <- A_in[, k] * B_in[, k]
        C[rows] <- C_in[, k]
        D[rows] <- D_in[, k]
        item_names[rows] <- paste0("S", factor_names[k], "_I", seq_len(nitems_per_scale))
        idx <- idx + nitems_per_scale
      }
      rownames(A) <- item_names
      colnames(A) <- factor_names
    }
    return(list(
      source = "simIRT",
      A = A,
      B = B,
      C = C,
      D = D,
      Ability = ability,
      corr = if(ncol(ability) > 1) stats::cor(ability, use = "pairwise.complete.obs") else matrix(1, 1, 1)
    ))
  }
  if(is.list(object) && !is.null(object$pars) && !is.null(object$pars$A)){
    A <- as.matrix(object$pars$A)
    if(is.null(dim(A))) A <- matrix(as.numeric(A), ncol = 1)
    ability <- as.matrix(object$pars$Ability)
    if(is.null(dim(ability))) ability <- matrix(as.numeric(ability), ncol = 1)
    lm <- bigIRT_latent_moments(object)
    return(list(
      source = "bigIRT",
      A = A,
      B = as.numeric(object$pars$B),
      C = if(!is.null(object$pars$C)) as.numeric(object$pars$C) else rep(0, length(object$pars$B)),
      D = if(!is.null(object$pars$D)) as.numeric(object$pars$D) else rep(1, length(object$pars$B)),
      Ability = ability,
      corr = if(!is.null(object$abilityPrior$corr)) as.matrix(object$abilityPrior$corr) else if(ncol(ability) > 1) stats::cor(ability) else matrix(1, 1, 1),
      latent_mean = lm$mean,
      latent_sd = lm$sd
    ))
  }
  if(requireNamespace("mirt", quietly = TRUE) && inherits(object, "SingleGroupClass")){
    coef_s <- mirt::coef(object, simplify = TRUE)
    items <- as.data.frame(coef_s$items)
    a_cols <- grep("^a[0-9]+$", names(items), value = TRUE)
    d_col <- if("d" %in% names(items)) "d" else grep("^d", names(items), value = TRUE)[1]
    if(length(a_cols) == 0L || is.na(d_col)) stop("Could not extract mirt item parameters.")
    return(list(
      source = "mirt",
      A = as.matrix(items[, a_cols, drop = FALSE]),
      B = -as.numeric(items[[d_col]]),
      C = if("g" %in% names(items)) as.numeric(items$g) else rep(0, nrow(items)),
      D = if("u" %in% names(items)) as.numeric(items$u) else rep(1, nrow(items)),
      Ability = as.matrix(mirt::fscores(object, method = score_method, full.scores = TRUE)),
      corr = cov2cor(coef_s$cov),
      latent_mean = as.numeric(coef_s$means),
      latent_sd = sqrt(diag(as.matrix(coef_s$cov)))
    ))
  }
  stop("Unsupported object type for extractMIRTpars().")
}

bigIRT_comparison_state_normalised <- function(state, referenceA = NULL,
  normaliseScale = 1, normaliseMean = 0){
  ## Each model is standardised by its latent distribution (latent_sd,
  ## latent_mean from extractMIRTpars), not by the spread of its point
  ## estimates, which are shrunk: that flattened a fit's loadings by about a
  ## fifth at ten responses per person while the simulated truth, standardised
  ## by its true abilities, was left alone.
  norm <- normaliseMIRT(
    B = state$B,
    Ability = state$Ability,
    A = state$A,
    AbilityCorr = state$corr,
    normaliseScale = normaliseScale,
    normaliseMean = normaliseMean,
    referenceA = referenceA,
    align = if(is.null(referenceA)) "none" else "orthogonal",
    AbilitySD = state$latent_sd,
    AbilityMean = state$latent_mean
  )
  K <- ncol(as.matrix(state$A))
  utils::modifyList(state, list(
    A = norm$A,
    B = norm$B,
    Ability = norm$Ability,
    corr = norm$AbilityCorr,
    latent_sd = if(!is.null(state$latent_sd)) rep(normaliseScale, K),
    latent_mean = if(!is.null(state$latent_mean)) rep_len(normaliseMean, K),
    transform = norm
  ))
}

bigIRT_comparison_standardize_names <- function(state, item_names, factor_names, person_names){
  state$A <- as.matrix(state$A)
  state$Ability <- as.matrix(state$Ability)
  rownames(state$A) <- item_names
  colnames(state$A) <- factor_names
  rownames(state$Ability) <- person_names
  colnames(state$Ability) <- factor_names
  state$corr <- as.matrix(state$corr)
  rownames(state$corr) <- factor_names
  colnames(state$corr) <- factor_names
  state
}

bigIRT_comparison_itempars_dt <- function(state, source, form){
  A <- as.matrix(state$A)
  item_names <- rownames(A)
  if(is.null(item_names)) item_names <- as.character(seq_len(nrow(A)))
  factor_names <- colnames(A)
  if(is.null(factor_names)) factor_names <- paste0("F", seq_len(ncol(A)))
  colnames(A) <- factor_names
  rownames(A) <- item_names

  dt_A <- data.table::as.data.table(as.table(A))
  data.table::setnames(dt_A, c("item", "factor", "value"))
  dt_A[, parameter := "A"]

  dt_B <- data.table::data.table(
    item = item_names,
    factor = NA_character_,
    parameter = "B",
    value = as.numeric(state$B)
  )
  loading_norm <- sqrt(rowSums(A^2))
  loading_norm[loading_norm <= 0] <- NA_real_
  dt_Bcorr <- data.table::data.table(
    item = item_names,
    factor = NA_character_,
    parameter = "B_loading_corrected",
    value = as.numeric(state$B) / loading_norm
  )
  dt_C <- data.table::data.table(
    item = item_names,
    factor = NA_character_,
    parameter = "C",
    value = as.numeric(state$C)
  )
  dt_D <- data.table::data.table(
    item = item_names,
    factor = NA_character_,
    parameter = "D",
    value = as.numeric(state$D)
  )

  out <- data.table::rbindlist(list(dt_A, dt_B, dt_Bcorr, dt_C, dt_D), fill = TRUE, use.names = TRUE)
  out[, `:=`(source = source, form = form)]
  data.table::setcolorder(out, c("source", "form", "parameter", "item", "factor", "value"))
  out[]
}

bigIRT_comparison_theta_sample <- function(state, n_points = 50L, jitter = 1e-8){
  Ability <- as.matrix(state$Ability)
  K <- ncol(Ability)
  mu <- colMeans(Ability, na.rm = TRUE)
  if(K <= 1L){
    sd1 <- stats::sd(Ability[, 1], na.rm = TRUE)
    if(!is.finite(sd1) || sd1 < jitter) sd1 <- 1
    return(matrix(stats::rnorm(as.integer(n_points), mean = mu[1], sd = sd1), ncol = 1L))
  }
  Sigma <- stats::cov(Ability, use = "pairwise.complete.obs")
  Sigma[!is.finite(Sigma)] <- 0
  Sigma <- (Sigma + t(Sigma)) / 2
  diag(Sigma) <- pmax(diag(Sigma), jitter)
  L <- chol(Sigma + diag(jitter, K))
  Z <- matrix(stats::rnorm(as.integer(n_points) * K), ncol = K)
  sweep(Z %*% L, 2, mu, "+")
}

bigIRT_comparison_item_curve_rmse <- function(state, reference_state, theta_sample){
  A <- as.matrix(state$A)
  A_ref <- as.matrix(reference_state$A)
  pred <- IRTcurve(A = A, B = state$B, C = state$C, D = state$D, theta = theta_sample, plot = FALSE)
  ref_pred <- IRTcurve(A = A_ref, B = reference_state$B, C = reference_state$C, D = reference_state$D, theta = theta_sample, plot = FALSE)
  pred <- as.matrix(pred)
  ref_pred <- as.matrix(ref_pred)
  sqrt(colMeans((pred - ref_pred)^2))
}

bigIRT_comparison_personpars_dt <- function(state, source, form){
  Ability <- as.matrix(state$Ability)
  factor_names <- colnames(Ability)
  if(is.null(factor_names)) factor_names <- paste0("F", seq_len(ncol(Ability)))
  person_names <- rownames(Ability)
  if(is.null(person_names)) person_names <- as.character(seq_len(nrow(Ability)))
  colnames(Ability) <- factor_names
  rownames(Ability) <- person_names

  out <- data.table::as.data.table(as.table(Ability))
  data.table::setnames(out, c("person", "factor", "value"))
  out[, `:=`(source = source, form = form)]
  data.table::setcolorder(out, c("source", "form", "person", "factor", "value"))
  out[]
}

bigIRT_comparison_matrix_dt <- function(mat, source, form, value_name = "value"){
  mat <- as.matrix(mat)
  out <- data.table::as.data.table(as.table(mat))
  data.table::setnames(out, c("row", "col", value_name))
  out[, `:=`(source = source, form = form)]
  data.table::setcolorder(out, c("source", "form", "row", "col", value_name))
  out[]
}

bigIRT_comparison_attach_reference <- function(dt, id_cols, ref_name){
  ref <- dt[source == ref_name, c(id_cols, "value"), with = FALSE]
  data.table::setnames(ref, "value", "referenceVal")
  out <- merge(dt, ref, by = id_cols, all.x = TRUE, sort = FALSE)
  out[]
}

#' Compare IRT Model Parameterizations
#'
#' Coerces simulated truth, `bigIRT` fits, and `mirt` fits onto a common raw
#' and normalized parameter representation for direct comparison.
#'
#' Which form to read: when every model identifies its metric the way the
#' reference does -- the same fixed latent distribution, a confirmatory
#' loading pattern -- the `"raw"` form is already on the reference's metric and
#' is the one to compare. The `"normalized"` form standardises each model by
#' the spread of its own ability estimates, which for a fitted model are point
#' estimates shrunk toward the prior mean: it flattens the fitted loadings by
#' roughly the square root of the reliability (about a fifth at ten responses
#' per person) while the reference, standardised by its true abilities, is
#' left alone, and so favours models with steeper loadings. Use it only when
#' the metrics genuinely differ, and treat its curve RMSE accordingly.
#'
#' @param models A named or unnamed list containing up to one `simIRT` object
#'   and any number of fitted `bigIRT` and/or `mirt` models.
#' @param score_method Character string passed to `mirt::fscores()` when
#'   extracting abilities from `mirt` fits.
#' @param normaliseScale Numeric scalar passed to [normaliseMIRT()].
#' @param normaliseMean Numeric scalar or vector passed to [normaliseMIRT()].
#' @param curveSampleN Integer. Number of multivariate-normal theta draws used
#'   to compute item-response-curve RMSE against the reference model for each
#'   item and form. Default is 50.
#'
#' @return A list with elements `itempars`, `personpars`, `loading_matrix`,
#'   `ability_corr_matrix`, `raw`, `normalized`, and `reference_model`.
#'   Each table is in long format with a `source` column, a source-specific
#'   `value` column, and a `referenceVal` column holding the aligned value from
#'   the reference model.
#' @export
compareIRTmodels <- function(models, score_method = "EAP", normaliseScale = 1,
  normaliseMean = 0, curveSampleN = 50L){
  if(!is.list(models) || length(models) == 0L) stop("models must be a non-empty list.")
  if(is.null(names(models))) names(models) <- rep("", length(models))
  empty_names <- names(models) == ""
  names(models)[empty_names] <- paste0("model", which(empty_names))

  sim_idx <- which(vapply(models, inherits, logical(1), what = "bigIRT_simIRT"))
  if(length(sim_idx) > 1L) stop("Provide at most one simIRT object in models.")

  raw_states <- lapply(models, extractMIRTpars, score_method = score_method)
  names(raw_states) <- names(models)
  ref_idx <- if(length(sim_idx) == 1L) sim_idx[1L] else 1L

  ref_state <- raw_states[[ref_idx]]
  ref_A <- as.matrix(ref_state$A)
  ref_Ability <- as.matrix(ref_state$Ability)
  item_names <- rownames(ref_A)
  if(is.null(item_names)) item_names <- as.character(seq_len(nrow(ref_A)))
  factor_names <- colnames(ref_A)
  if(is.null(factor_names)) factor_names <- paste0("F", seq_len(ncol(ref_A)))
  person_names <- rownames(ref_Ability)
  if(is.null(person_names)) person_names <- as.character(seq_len(nrow(ref_Ability)))

  raw_states <- lapply(raw_states, bigIRT_comparison_standardize_names,
    item_names = item_names, factor_names = factor_names, person_names = person_names)

  normalized_states <- vector("list", length(raw_states))
  names(normalized_states) <- names(raw_states)
  normalized_states[[ref_idx]] <- bigIRT_comparison_state_normalised(
    raw_states[[ref_idx]],
    referenceA = NULL,
    normaliseScale = normaliseScale,
    normaliseMean = normaliseMean
  )
  ref_A <- normalized_states[[ref_idx]]$A
  for(i in seq_along(raw_states)){
    if(i == ref_idx) next
    normalized_states[[i]] <- bigIRT_comparison_state_normalised(
      raw_states[[i]],
      referenceA = ref_A,
      normaliseScale = normaliseScale,
      normaliseMean = normaliseMean
    )
  }

  raw_theta_sample <- bigIRT_comparison_theta_sample(raw_states[[ref_idx]], n_points = curveSampleN)
  normalized_theta_sample <- bigIRT_comparison_theta_sample(normalized_states[[ref_idx]], n_points = curveSampleN)
  raw_curve_rmse <- lapply(raw_states, function(st) bigIRT_comparison_item_curve_rmse(st, raw_states[[ref_idx]], raw_theta_sample))
  normalized_curve_rmse <- lapply(normalized_states, function(st) bigIRT_comparison_item_curve_rmse(st, normalized_states[[ref_idx]], normalized_theta_sample))
  names(raw_curve_rmse) <- names(raw_states)
  names(normalized_curve_rmse) <- names(normalized_states)

  itempars <- data.table::rbindlist(c(
    Map(bigIRT_comparison_itempars_dt, raw_states, names(raw_states), MoreArgs = list(form = "raw")),
    Map(bigIRT_comparison_itempars_dt, normalized_states, names(normalized_states), MoreArgs = list(form = "normalized"))
  ), use.names = TRUE, fill = TRUE)
  itempars <- bigIRT_comparison_attach_reference(
    itempars,
    c("form", "parameter", "item", "factor"),
    ref_name = names(models)[ref_idx]
  )
  curve_dt <- data.table::rbindlist(c(
    Map(function(rmse, source_name){
      data.table::data.table(
        source = source_name,
        form = "raw",
        item = item_names,
        itemCurveRMSE = as.numeric(rmse)
      )
    }, raw_curve_rmse, names(raw_curve_rmse)),
    Map(function(rmse, source_name){
      data.table::data.table(
        source = source_name,
        form = "normalized",
        item = item_names,
        itemCurveRMSE = as.numeric(rmse)
      )
    }, normalized_curve_rmse, names(normalized_curve_rmse))
  ), use.names = TRUE, fill = TRUE)
  itempars <- merge(itempars, curve_dt, by = c("source", "form", "item"), all.x = TRUE, sort = FALSE)
  data.table::setcolorder(itempars, c("source", "form", "parameter", "item", "factor", "value", "referenceVal", "itemCurveRMSE"))

  personpars <- data.table::rbindlist(c(
    Map(bigIRT_comparison_personpars_dt, raw_states, names(raw_states), MoreArgs = list(form = "raw")),
    Map(bigIRT_comparison_personpars_dt, normalized_states, names(normalized_states), MoreArgs = list(form = "normalized"))
  ), use.names = TRUE, fill = TRUE)
  personpars <- bigIRT_comparison_attach_reference(
    personpars,
    c("form", "person", "factor"),
    ref_name = names(models)[ref_idx]
  )
  data.table::setcolorder(personpars, c("source", "form", "person", "factor", "value", "referenceVal"))

  loading_matrix <- data.table::rbindlist(c(
    Map(function(state, model, form){
      bigIRT_comparison_matrix_dt(state$A, source = model, form = form, value_name = "value")
    }, raw_states, names(raw_states), MoreArgs = list(form = "raw")),
    Map(function(state, model, form){
      bigIRT_comparison_matrix_dt(state$A, source = model, form = form, value_name = "value")
    }, normalized_states, names(normalized_states), MoreArgs = list(form = "normalized"))
  ), use.names = TRUE, fill = TRUE)
  loading_matrix <- bigIRT_comparison_attach_reference(
    loading_matrix,
    c("form", "row", "col"),
    ref_name = names(models)[ref_idx]
  )
  data.table::setcolorder(loading_matrix, c("source", "form", "row", "col", "value", "referenceVal"))

  ability_corr_matrix <- data.table::rbindlist(c(
    Map(function(state, model, form){
      est <- bigIRT_comparison_matrix_dt(state$corr, source = model, form = form, value_name = "value")
      est[, corr_type := "estimated"]
      emp_corr <- if(ncol(as.matrix(state$Ability)) > 1) {
        stats::cor(as.matrix(state$Ability), use = "pairwise.complete.obs")
      } else {
        matrix(1, 1, 1)
      }
      emp <- bigIRT_comparison_matrix_dt(emp_corr, source = model, form = form, value_name = "value")
      emp[, corr_type := "empirical"]
      data.table::rbindlist(list(est, emp), use.names = TRUE, fill = TRUE)
    }, raw_states, names(raw_states), MoreArgs = list(form = "raw")),
    Map(function(state, model, form){
      est <- bigIRT_comparison_matrix_dt(state$corr, source = model, form = form, value_name = "value")
      est[, corr_type := "estimated"]
      emp_corr <- if(ncol(as.matrix(state$Ability)) > 1) {
        stats::cor(as.matrix(state$Ability), use = "pairwise.complete.obs")
      } else {
        matrix(1, 1, 1)
      }
      emp <- bigIRT_comparison_matrix_dt(emp_corr, source = model, form = form, value_name = "value")
      emp[, corr_type := "empirical"]
      data.table::rbindlist(list(est, emp), use.names = TRUE, fill = TRUE)
    }, normalized_states, names(normalized_states), MoreArgs = list(form = "normalized"))
  ), use.names = TRUE, fill = TRUE)
  ability_corr_matrix <- bigIRT_comparison_attach_reference(
    ability_corr_matrix,
    c("form", "corr_type", "row", "col"),
    ref_name = names(models)[ref_idx]
  )
  data.table::setcolorder(ability_corr_matrix, c("source", "form", "corr_type", "row", "col", "value", "referenceVal"))

  list(
    itempars = itempars,
    personpars = personpars,
    loading_matrix = loading_matrix,
    ability_corr_matrix = ability_corr_matrix,
    # raw = raw_states,
    # normalized = normalized_states,
    reference_model = names(models)[ref_idx]
  )
}
