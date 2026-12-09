## Putting fits on a common metric: rescaling item and person parameters to
## a reference ability distribution.

#' Put IRT parameters on a chosen latent metric
#'
#' Re-expresses item and person parameters on a metric whose latent ability
#' distribution has mean `normaliseMean` and standard deviation
#' `normaliseScale` on every dimension, without changing a single response
#' curve. With the linear predictor `Ability %*% t(A) - B`, abilities move to
#' `(Ability - center) / scale + normaliseMean`, loadings to `A * scale` (by
#' dimension), and intercepts to match. Each dimension is rescaled on its own,
#' so a loading fixed at zero stays zero and the latent correlation is
#' unchanged.
#'
#' The transform has to come from the latent distribution, not from the
#' spread of ability point estimates. Point estimates (MAP, EAP) are shrunk
#' toward the prior mean, so their standard deviation understates the latent
#' one by roughly the square root of the reliability, and standardising by it
#' flattens the discriminations by the same factor: about a fifth at ten
#' responses per person. Given a fit, the latent mean and SD come from its
#' person posteriors (the variance of the posterior modes plus the mean
#' posterior variance). Given parameters, pass `AbilitySD` and `AbilityMean`
#' unless `Ability` is the latent variable itself, as a simulation's
#' generating abilities are.
#'
#' Normalising sets each solution's own latent distribution to the target.
#' Two solutions are on a common metric afterwards only if they describe the
#' same population; fits to different samples need their item parameters
#' linked instead. Conversely, two solutions that already share an
#' identification, such as a [fitIRT()] fit and the [simIRT()] data it was fitted
#' to (both with standard normal abilities), are on the same metric already and
#' need no normalising.
#'
#' Nor does normalising put a joint-MAP fit (`marginalApprox = "map"`) on the
#' metric of a marginal one. Its latent scale is set by the priors, and the
#' person posteriors do not recover it: on simulated 2PL data, loadings 5.9
#' times the generating values came out 1.3 times them after normalising. It
#' warns; link the item parameters instead.
#'
#' @param fit A fit from [fitIRT()]. Its item parameters, abilities and latent
#'   moments are used. Give either `fit` or `B`, `A` and `Ability`, by name.
#' @param B Item intercepts, one per item, on the convention [fitIRT()]
#'   reports: the linear predictor is `Ability %*% t(A) - B`. A difficulty `b`
#'   in `A * (Ability - b)` corresponds to the intercept `A * b`.
#' @param A Item loadings: a vector (one dimension) or an item-by-dimension
#'   matrix.
#' @param Ability Person abilities: a vector (one dimension) or a
#'   person-by-dimension matrix.
#' @param AbilitySD,AbilityMean The latent standard deviation and mean of each
#'   dimension on the solution's own metric. By default the latent moments of
#'   `fit`, or the spread and centre of `Ability`.
#' @param normaliseScale Target latent standard deviation.
#' @param normaliseMean Target latent mean, one value or one per dimension.
#' @param robust Logical. When the moments are taken from `Ability`, use the
#'   median and the interquartile range (converted to a standard deviation,
#'   divided by 1.349) in place of the mean and standard deviation.
#'
#' @return A list: `A`, `B` and `Ability` on the new metric, in the shapes
#'   they were given (a fit's `A` and `Ability` are matrices), and the
#'   transform, `center` and `scale`, one value per dimension.
#' @seealso [fitIRT()]'s `normalise` argument, which returns the whole fit on
#'   the new metric.
#' @export
#' @examples
#' ## A solution whose abilities have mean 3 and SD 0.5, put on the standard
#' ## normal metric. The response curves are unchanged.
#' set.seed(1)
#' Ability <- rnorm(500, 3, .5)
#' A <- rlnorm(20, 0, .2)
#' B <- rnorm(20, 3, 1)
#' n <- normaliseIRT(B = B, A = A, Ability = Ability, AbilitySD = .5, AbilityMean = 3)
#' range((Ability %o% A - rep(B, each = 500)) -
#'   (n$Ability %o% n$A - rep(n$B, each = 500)))
normaliseIRT <- function(fit = NULL, B = NULL, A = NULL, Ability = NULL,
  AbilitySD = NULL, AbilityMean = NULL, normaliseScale = 1, normaliseMean = 0,
  robust = FALSE){
  if(!is.null(fit)){
    if(!inherits(fit, "bigIRT_fit"))
      stop("`fit` must be a fit from fitIRT(). To normalise parameters, give them by name: ",
        "normaliseIRT(B = , A = , Ability = ).", call. = FALSE)
    if(!is.null(B) || !is.null(A) || !is.null(Ability))
      stop("Give either `fit`, or `B`, `A` and `Ability`, not both.", call. = FALSE)
    if(identical(fit$backend, "map")) bigIRT_map_normalise_warning()
    B <- fit$pars$B
    A <- as.matrix(fit$pars$A)
    Ability <- as.matrix(fit$pars$Ability)
    moments <- bigIRT_latent_moments(fit)
    if(is.null(moments) && (is.null(AbilitySD) || is.null(AbilityMean)))
      warning("This fit kept no person posterior precision, so the latent moments are taken ",
        "from the ability point estimates, whose spread understates the latent SD.", call. = FALSE)
    if(is.null(AbilitySD)) AbilitySD <- moments$sd
    if(is.null(AbilityMean)) AbilityMean <- moments$mean
  }
  if(is.null(B) || is.null(A) || is.null(Ability))
    stop("Give a fit from fitIRT(), or `B`, `A` and `Ability`.", call. = FALSE)

  B_names <- names(B)
  A_vector <- is.null(dim(A)); Ability_vector <- is.null(dim(Ability))
  Am <- if(A_vector) matrix(as.numeric(A), ncol = 1L, dimnames = list(names(A), NULL)) else as.matrix(A)
  Thm <- if(Ability_vector) matrix(as.numeric(Ability), ncol = 1L, dimnames = list(names(Ability), NULL)) else
    as.matrix(Ability)
  storage.mode(Am) <- "double"; storage.mode(Thm) <- "double"
  B <- as.numeric(B)
  K <- ncol(Am)
  if(nrow(Am) != length(B)) stop("`A` needs one row (or element) per item in `B`.", call. = FALSE)
  if(ncol(Thm) != K) stop("`A` and `Ability` must have the same number of dimensions.", call. = FALSE)
  per_dim <- function(x, what){
    if(is.null(x)) return(NULL)
    x <- as.numeric(x)
    if(length(x) == 1L) x <- rep(x, K)
    if(length(x) != K) stop("`", what, "` needs one value per dimension.", call. = FALSE)
    x
  }
  AbilitySD <- per_dim(AbilitySD, "AbilitySD")
  AbilityMean <- per_dim(AbilityMean, "AbilityMean")
  target_mean <- per_dim(normaliseMean, "normaliseMean")

  ## The interquartile range of a normal variable is 1.349 standard deviations.
  iqr_sd <- function(x) diff(stats::quantile(x, probs = c(.25, .75), na.rm = TRUE)) / (2 * stats::qnorm(.75))
  center <- if(!is.null(AbilityMean)) AbilityMean else
    apply(Thm, 2, if(robust) stats::median else mean, na.rm = TRUE)
  latent_sd <- if(!is.null(AbilitySD)) AbilitySD else
    apply(Thm, 2, if(robust) iqr_sd else function(x) stats::sd(x, na.rm = TRUE))
  bad <- !is.finite(latent_sd) | latent_sd <= 0
  if(any(bad)) stop("The latent SD of dimension ", paste(which(bad), collapse = ", "),
    " is zero or not finite.", call. = FALSE)
  center <- unname(as.numeric(center)); scale <- unname(as.numeric(latent_sd)) / normaliseScale

  ## Ability'_k = (Ability_k - center_k) / scale_k + mean_k and A'_k =
  ## A_k scale_k leave Ability'A' - B' equal to Ability A - B when
  ## B' = B - A center + A' mean: shifting B by itself would move every curve
  ## whose loading differs from one.
  Thn <- sweep(sweep(Thm, 2, center, "-"), 2, scale, "/")
  Thn <- sweep(Thn, 2, target_mean, "+")
  An <- sweep(Am, 2, scale, "*")
  Bn <- B - as.numeric(Am %*% center) + as.numeric(An %*% target_mean)
  names(Bn) <- B_names
  dimnames(An) <- dimnames(Am); dimnames(Thn) <- dimnames(Thm)

  list(
    A = if(A_vector) stats::setNames(as.numeric(An), rownames(An)) else An,
    B = Bn,
    Ability = if(Ability_vector) stats::setNames(as.numeric(Thn), rownames(Thn)) else Thn,
    center = center,
    scale = scale)
}

## Whitening, for comparing solutions up to rotation (compareIRTmodels): a
## curve-preserving affine map under which the latent distribution is centred
## with covariance normaliseScale^2 I, its signs set so each dimension's
## primary loadings are positive on average, optionally rotated onto
## `referenceA` by orthogonal Procrustes. Unlike normaliseIRT() it mixes the
## dimensions whenever they are correlated, so a confirmatory pattern does not
## survive it. `Ability`'s mean and covariance define the map unless
## AbilitySD/AbilityMean (latent moments, from extractMIRTpars) and
## AbilityCorr are given; point estimates are shrunk, and standardising by
## their spread flattens the loadings.
bigIRT_normalise_whiten <- function(B, Ability, A, AbilityCorr = NULL,
  normaliseScale = 1, normaliseMean = 0, jitter = 1e-8,
  referenceA = NULL, align = c("none", "orthogonal"),
  AbilitySD = NULL, AbilityMean = NULL){

  align <- match.arg(align)

  B_names <- names(B)
  ability_dimnames <- dimnames(as.matrix(Ability))
  A_dimnames <- dimnames(as.matrix(A))
  Ability <- as.matrix(Ability)
  A <- as.matrix(A)
  B <- as.numeric(B)
  if(nrow(A) != length(B)) stop("A must have one row per item in B.")
  if(ncol(A) != ncol(Ability)) stop("A and Ability must have the same number of dimensions.")
  K <- ncol(A)
  if(!is.null(AbilitySD) && length(AbilitySD) != K) stop("AbilitySD needs one value per factor.")
  if(!is.null(AbilityMean) && length(AbilityMean) != K) stop("AbilityMean needs one value per factor.")
  if(K <= 1L){
    out <- normaliseIRT(B = B, Ability = as.numeric(Ability[,1]), A = as.numeric(A[,1]),
      normaliseScale = normaliseScale, normaliseMean = normaliseMean, robust = FALSE,
      AbilitySD = AbilitySD, AbilityMean = AbilityMean)
    sd1 <- if(!is.null(AbilitySD)) as.numeric(AbilitySD) else stats::sd(Ability[,1], na.rm = TRUE)
    mu1 <- if(!is.null(AbilityMean)) as.numeric(AbilityMean) else mean(Ability[,1], na.rm = TRUE)
    A1 <- matrix(as.numeric(out$A), ncol = 1L)
    Ability1 <- matrix(as.numeric(out$Ability), ncol = 1L)
    B1 <- as.numeric(out$B)
    sign_val <- 1
    if(!is.null(referenceA) && identical(align, "orthogonal")){
      referenceA <- as.matrix(referenceA)
      if(!all(dim(referenceA) == dim(A1))) stop("referenceA must have the same dimensions as A.")
      align_score <- sum(A1 * referenceA, na.rm = TRUE)
      if(is.finite(align_score) && align_score < 0){
        sign_val <- -1
        A1 <- A1 * sign_val
        Ability1 <- Ability1 * sign_val
      }
    }
    dimnames(A1) <- A_dimnames
    dimnames(Ability1) <- ability_dimnames
    names(B1) <- B_names
    return(list(
      A = A1,
      B = B1,
      Ability = Ability1,
      center = mu1,
      chol_cov = matrix(sd1 / normaliseScale, 1, 1),
      inv_chol = matrix(normaliseScale / pmax(sd1, jitter), 1, 1),
      global_scale = 1,
      latent_shift = 0,
      AbilityCorr = matrix(1, 1, 1),
      sign = sign_val,
      rotation = matrix(sign_val, 1, 1)
    ))
  }

  mu <- if(!is.null(AbilityMean)) as.numeric(AbilityMean) else colMeans(Ability, na.rm = TRUE)
  ability_sd <- if(!is.null(AbilitySD)) as.numeric(AbilitySD) else apply(Ability, 2, stats::sd, na.rm = TRUE)
  ability_sd[!is.finite(ability_sd) | ability_sd < jitter] <- 1

  corr <- if(is.null(AbilityCorr)) {
    stats::cor(Ability, use = "pairwise.complete.obs")
  } else {
    as.matrix(AbilityCorr)
  }
  corr[!is.finite(corr)] <- 0
  corr <- (corr + t(corr)) / 2
  diag(corr) <- 1

  cov_mat <- diag(ability_sd, K) %*% corr %*% diag(ability_sd, K)
  cov_mat <- cov_mat + diag(jitter, K)
  chol_cov_raw <- chol(cov_mat)
  chol_cov <- chol_cov_raw / normaliseScale
  inv_chol <- solve(chol_cov)

  Ability0 <- sweep(Ability, 2, mu, "-") %*% inv_chol
  B0 <- as.numeric(B - A %*% mu)
  A0 <- A %*% t(chol_cov)
  latent_shift <- rep_len(as.numeric(normaliseMean), K)
  Ability2 <- sweep(Ability0, 2, latent_shift, "+")
  A1 <- A0
  B2 <- as.numeric(B0 + A1 %*% latent_shift)
  primary_factor <- max.col(abs(A1), ties.method = "first")
  sign_vec <- rep(1, K)
  for(k in seq_len(K)){
    idx <- which(primary_factor == k & abs(A1[,k]) > jitter)
    if(length(idx)){
      mean_loading <- mean(A1[idx, k], na.rm = TRUE)
      if(is.finite(mean_loading) && mean_loading < 0) sign_vec[k] <- -1
    }
  }
  sign_mat <- diag(sign_vec, K)
  Ability2 <- Ability2 %*% sign_mat
  A1 <- A1 %*% sign_mat
  AbilityCorr2 <- stats::cor(Ability2, use = "pairwise.complete.obs")

  rotation <- diag(1, K)
  if(!is.null(referenceA) && identical(align, "orthogonal")){
    referenceA <- as.matrix(referenceA)
    if(!all(dim(referenceA) == dim(A1))) stop("referenceA must have the same dimensions as A.")
    M <- crossprod(A1, referenceA)
    s <- svd(M)
    rotation <- s$u %*% t(s$v)
    A1 <- A1 %*% rotation
    Ability2 <- Ability2 %*% rotation
    AbilityCorr2 <- t(rotation) %*% AbilityCorr2 %*% rotation
  }
  dimnames(Ability2) <- ability_dimnames
  dimnames(A1) <- A_dimnames
  names(B2) <- B_names

  list(
    A = A1,
    B = B2,
    Ability = Ability2,
    center = mu,
    chol_cov = chol_cov,
    inv_chol = inv_chol,
    global_scale = 1,
    latent_shift = latent_shift,
    AbilityCorr = AbilityCorr2,
    sign = sign_vec,
    rotation = rotation
  )
}

## A joint-MAP fit's latent scale is set by the priors, and no latent variance
## read from its person posteriors undoes it. On simulated 2PL data, loadings
## 5.9 times the generating ones came out 1.32 times them after normalising,
## and still about 1.15 times with the modes' shrinkage undone, so it is not
## only the mean posterior variance counted on top of unshrunk modes: the joint
## mode distorts more than the scale.
bigIRT_map_normalise_warning <- function(){
  warning("This is a joint-MAP fit, whose latent scale is set by the priors. Normalising ",
    "removes most of that but not all (on simulated 2PL data, loadings 5.9 times the ",
    "generating values came out 1.3 times them). To compare it with another fit, link ",
    "the item parameters.", call. = FALSE)
}

## The latent mean and SD of a fit's ability metric, from the posterior rather
## than from the point estimates. By the law of total variance, Var(theta) =
## Var(E[theta | y]) + E[Var(theta | y)]; the posterior modes stand in for the
## means and the Laplace posterior precisions give the variances. On a
## simulated 2PL with ten responses per person and a N(0, 1) prior, the modes
## have SD .75 and this gives .98. Person covariates are included: the point
## estimates carry them and the posterior variance is that of the base. NULL
## when the fit kept no per-person precision.
bigIRT_latent_moments <- function(object){
  P <- object$personPosterior$precision
  ab <- as.matrix(object$pars$Ability)
  K <- ncol(ab)
  if(is.null(P) || length(dim(P)) != 3L || dim(P)[1] != K) return(NULL)
  pv <- if(K == 1L) matrix(1 / P[1, 1, ], ncol = 1L) else
    t(vapply(seq_len(dim(P)[3]), function(i) diag(solve(P[, , i])), numeric(K)))
  if(!all(is.finite(pv))) return(NULL)
  list(mean = colMeans(ab, na.rm = TRUE),
    sd = sqrt(apply(ab, 2, stats::var, na.rm = TRUE) + colMeans(pv)))
}

## Carry the person side of a fit across the affine reparameterisation that
## normalise = TRUE applies to the abilities, theta' = (theta - center) M +
## shift in row-vector form (M is K x K; a scalar in one dimension). Everything
## in ability units moves with it: the posterior modes (the base abilities),
## the person-covariate coefficients, beta' = M' beta, so that abilities stay
## base + xbar' beta, and the row-level abilities; the posterior covariance as
## M' V M and the precision as its inverse. Everything in loading units takes
## the inverse transpose, as the item parameters do: row loadings a' = a M^-T,
## row difficulties b' = b - a.center + a'.shift, so every row's linear
## predictor is unchanged. Both the one-dimensional and the multidimensional
## transform come through here, so anything computed from the posterior, such
## as reliability(), is invariant to the reparameterisation.
bigIRT_normalise_person_side <- function(fit, center, M, shift){
  K <- ncol(as.matrix(fit$pars$Ability))
  M <- matrix(as.numeric(M), K, K)
  Minv <- solve(M)
  center <- rep_len(as.numeric(center), K); shift <- rep_len(as.numeric(shift), K)
  move <- function(x){
    x <- matrix(as.numeric(x), ncol = K)
    sweep(sweep(x, 2, center, "-") %*% M, 2, shift, "+")
  }
  pp <- fit$personPosterior
  if(!is.null(pp$mode)) pp$mode <- move(pp$mode)
  if(!is.null(pp$covariance)){
    for(i in seq_len(dim(pp$covariance)[3]))
      pp$covariance[, , i] <- t(M) %*% matrix(pp$covariance[, , i], K, K) %*% M
  }
  if(!is.null(pp$precision)){
    for(i in seq_len(dim(pp$precision)[3])){
      P <- Minv %*% matrix(pp$precision[, , i], K, K) %*% t(Minv)
      P <- (P + t(P)) / 2
      pp$precision[, , i] <- P
      ch <- tryCatch(chol(P), error = function(e) NULL)
      if(!is.null(ch)){
        if(!is.null(pp$precision_chol)) pp$precision_chol[, , i] <- t(ch)
        if(!is.null(pp$logdet_precision)) pp$logdet_precision[i] <- 2 * sum(log(diag(ch)))
      }
    }
  }
  fit$personPosterior <- pp
  if(length(fit$pars$Abilitybeta))
    fit$pars$Abilitybeta <- t(M) %*% as.matrix(fit$pars$Abilitybeta)
  if(!is.null(fit$pars$row_ability)) fit$pars$row_ability <- move(fit$pars$row_ability)
  if(!is.null(fit$pars$row_loadings)){
    lo <- matrix(as.numeric(fit$pars$row_loadings), ncol = K)
    lo2 <- lo %*% t(Minv)
    if(!is.null(fit$pars$b_row))
      fit$pars$b_row <- as.numeric(fit$pars$b_row) - as.numeric(lo %*% center) + as.numeric(lo2 %*% shift)
    fit$pars$row_loadings <- lo2
  }
  fit
}
