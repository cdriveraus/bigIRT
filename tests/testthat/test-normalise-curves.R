skip_on_cran()
library(data.table)

build_confirmatory_loading_mask <- function(A_true, scale_names = NULL){
  mask <- matrix(0, nrow = nrow(A_true), ncol = ncol(A_true))
  mask[abs(A_true) > 1e-8] <- NA_real_
  rownames(mask) <- rownames(A_true)
  colnames(mask) <- if(is.null(scale_names)) colnames(A_true) else as.character(scale_names)
  mask
}

build_mirt_model <- function(A_true){
  lines <- vapply(seq_len(ncol(A_true)), function(k){
    active <- which(abs(A_true[, k]) > 1e-8)
    paste0("F", k, " = ", paste(active, collapse = ","))
  }, character(1))
  mirt::mirt.model(paste(lines, collapse = "\n"))
}

response_surface <- function(state){
  theta <- state$Ability
  IRTcurve(
    A = state$A,
    B = state$B,
    C = state$C,
    D = state$D,
    theta = theta,
    plot = FALSE
  )
}

normalised_state <- function(state){
  norm <- bigIRT_normalise_whiten(
    B = state$B,
    Ability = state$Ability,
    A = state$A,
    AbilityCorr = state$corr
  )
  list(
    A = norm$A,
    B = norm$B,
    C = state$C,
    D = state$D,
    Ability = norm$Ability,
    corr = norm$AbilityCorr
  )
}

test_that("1D whitening resolves reference sign ambiguity and preserves curves", {
  set.seed(2500)
  Ability <- matrix(rnorm(200, mean = 0.2, sd = 1.4), ncol = 1)
  A <- matrix(runif(6, min = 0.7, max = 1.3), ncol = 1)
  B <- rnorm(6, sd = 0.9)
  C <- rep(0, 6)
  D <- rep(1, 6)

  ref_norm <- bigIRT_normalise_whiten(B = B, Ability = Ability, A = A)

  shift <- -0.4
  scale <- 1.8
  Ability_alt <- matrix((Ability - shift) / scale, ncol = 1)
  A_alt <- matrix(A * scale, ncol = 1)
  ## theta = scale * theta_alt + shift, hence preserve
  ## A * theta - B with A_alt = A * scale and B_alt = B - A * shift.
  B_alt <- B - A * shift

  alt_norm <- bigIRT_normalise_whiten(
    B = B_alt,
    Ability = Ability_alt,
    A = A_alt,
    referenceA = ref_norm$A,
    align = "orthogonal"
  )

  p_ref <- response_surface(list(A = ref_norm$A, B = ref_norm$B, C = C, D = D, Ability = ref_norm$Ability))
  p_alt <- response_surface(list(A = alt_norm$A, B = alt_norm$B, C = C, D = D, Ability = alt_norm$Ability))

  expect_equal_abs(alt_norm$A, ref_norm$A, tolerance = 1e-8)
  expect_equal_abs(alt_norm$B, ref_norm$B, tolerance = 1e-8)
  expect_equal_abs(alt_norm$Ability, ref_norm$Ability, tolerance = 1e-8)
  expect_equal_abs(p_alt, p_ref, tolerance = 1e-8)
})

test_that("normaliseIRT preserves 1D response curves with unequal discriminations", {
  Ability <- c(-1.3, -0.2, 0.4, 1.1)
  A <- c(0.45, 0.9, 1.7)
  B <- c(-0.6, 0.25, 1.1)
  before <- IRTcurve(A=A, B=B, theta=Ability, plot=FALSE)
  after <- normaliseIRT(B=B, Ability=Ability, A=A, normaliseScale=1.3,
    normaliseMean=-0.2, robust=FALSE)
  after_curve <- IRTcurve(A=after$A, B=after$B, theta=after$Ability, plot=FALSE)
  expect_equal_abs(after_curve, before, tolerance=1e-10)
})

test_that("normaliseIRT rescales each dimension on its own and preserves curves", {
  set.seed(2502)
  K <- 3L; n <- 4000L
  R <- matrix(.5, K, K); diag(R) <- 1
  Ability <- sweep(matrix(stats::rnorm(n * K), n, K) %*% chol(R), 2, c(2, .5, 1.5), "*")
  Ability <- sweep(Ability, 2, c(1, -2, .3), "+")
  A <- matrix(0, 12, K); for(k in 1:K) A[(4 * k - 3):(4 * k), k] <- stats::runif(4, .6, 1.6)
  A[1, 2] <- .4                                  # one cross-loading
  B <- stats::rnorm(12)
  out <- normaliseIRT(B = B, A = A, Ability = Ability, normaliseScale = 1.2,
    normaliseMean = c(0, .5, -1))
  ## Asserted first, so the rest cannot pass by nothing having moved.
  expect_gt(max(abs(out$A - A)), .5)
  expect_equal_abs(IRTcurve(A = out$A, B = out$B, theta = out$Ability, plot = FALSE),
    IRTcurve(A = A, B = B, theta = Ability, plot = FALSE), tolerance = 1e-10)
  expect_equal(unname(apply(out$Ability, 2, stats::sd)), rep(1.2, K), tolerance = 1e-10)
  expect_equal(unname(colMeans(out$Ability)), c(0, .5, -1), tolerance = 1e-10)
  ## The pattern and the correlation are the solution's own.
  expect_identical(out$A == 0, A == 0)
  expect_equal(stats::cor(out$Ability), stats::cor(Ability), tolerance = 1e-10)
  ## Given latent moments, those define the map, not the spread of Ability.
  shrunk <- normaliseIRT(B = B, A = A, Ability = Ability * .7,
    AbilitySD = apply(Ability, 2, stats::sd), AbilityMean = colMeans(Ability) * .7)
  expect_equal(unname(shrunk$scale), unname(apply(Ability, 2, stats::sd)), tolerance = 1e-10)
  expect_error(normaliseIRT(B, A, Ability), "give them by name")
  expect_error(normaliseIRT(B = B, A = A, Ability = Ability, AbilitySD = 1:2), "one value per dimension")
})

test_that("3D 4PL response curves are invariant to normalisation for bigIRT and mirt", {
  skip_if_not_installed("mirt")

  set.seed(2501)
  n_per_factor <- 4L
  n_scales <- 3L
  n_items <- n_per_factor * n_scales
  loadings <- matrix(0, nrow = n_items, ncol = n_scales)
  for(k in seq_len(n_scales)){
    rows <- ((k - 1L) * n_per_factor + 1L):(k * n_per_factor)
    loadings[rows, k] <- pmax(0.5, rnorm(n_per_factor, mean = 1, sd = 0.12))
  }
  rownames(loadings) <- as.character(seq_len(n_items))
  colnames(loadings) <- paste0("S", seq_len(n_scales))
  ability_corr <- matrix(
    c(1, 0.35, 0.15,
      0.35, 1, 0.25,
      0.15, 0.25, 1),
    nrow = n_scales, byrow = TRUE
  )

  sim <- simIRT(
    Nsubs = 1180,
    Nitems = n_items,
    Nscales = n_scales,
    NitemsAnswered = rep(n_per_factor, n_scales),
    mirt = TRUE,
    loadings = loadings,
    BSD = 0.9,
    BMean = 0,
    AMean = 1,
    ASD = 0.1,
    logitCMean = -2,
    logitCSD = 0.2,
    AbilityCorr = ability_corr
  )

  loading_mask <- build_confirmatory_loading_mask(sim$A, scale_names = sort(unique(sim$dat$Scale)))

  fit_bigirt <- fitIRT(
    sim$dat,
    pl = 4,
    # cores = 1,
    # priors = TRUE,
    ebayes = FALSE,
    marginalApprox = "laplace",
    estimateAbilityCorr = TRUE,
    loadings = loading_mask,
    dropPerfectScores = FALSE,
    normalise = FALSE,
    verbose = 0
  )

  wide <- dcast(copy(sim$dat), id ~ Item, value.var = "score")
  item_names <- colnames(wide)[-1]
  X <- as.data.frame(wide[, -1, with = FALSE])
  # colnames(X) <- paste0("I", seq_len(ncol(X)))
  mirt_fit <- suppressWarnings(mirt::mirt(
    X,
    model = build_mirt_model(sim$A),
    itemtype = rep("4PL", n_items),
    method = "EM",
    verbose = FALSE,
    technical = list(NCYCLES = 300L)
  ))




  bigirt_state <- extractMIRTpars(fit_bigirt)
  mirt_state <- extractMIRTpars(mirt_fit)

  rownames(bigirt_state$A) <- item_names
  names(bigirt_state$B) <- item_names
  names(bigirt_state$C) <- item_names
  names(bigirt_state$D) <- item_names

  rownames(mirt_state$A) <- item_names
  names(mirt_state$B) <- item_names
  names(mirt_state$C) <- item_names
  names(mirt_state$D) <- item_names

  bigirt_norm <- normalised_state(bigirt_state)
  mirt_norm <- normalised_state(mirt_state)

  p_bigirt_raw <- response_surface(bigirt_state)
  p_bigirt_norm <- response_surface(bigirt_norm)
  p_mirt_raw <- response_surface(mirt_state)
  p_mirt_norm <- response_surface(mirt_norm)

  expect_equal(dim(p_bigirt_raw), c(nrow(bigirt_state$Ability), n_items))
  expect_equal(dim(p_mirt_raw), c(nrow(mirt_state$Ability), n_items))
  expect_equal_abs(p_bigirt_norm, p_bigirt_raw, tolerance = 1e-8)
  expect_equal_abs(p_mirt_norm, p_mirt_raw, tolerance = 1e-8)

  ## The exported normalisation, straight from the fit: the same curves, the
  ## confirmatory pattern kept.
  nf <- normaliseIRT(fit_bigirt)
  p_fit_norm <- IRTcurve(A = nf$A, B = nf$B, C = bigirt_state$C, D = bigirt_state$D,
    theta = nf$Ability, plot = FALSE)
  expect_equal_abs(unname(p_fit_norm), unname(p_bigirt_raw), tolerance = 1e-8)
  expect_identical(unname(nf$A == 0), unname(as.matrix(fit_bigirt$pars$A) == 0))
})
