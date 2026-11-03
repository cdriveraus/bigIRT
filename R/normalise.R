## Putting fits on a common metric: rescaling item and person parameters to
## a reference ability distribution.

#' Normalise one-dimensional IRT parameters
#'
#' Rescales item and person parameters to a reference ability distribution,
#' or to the distribution of the difficulties; [normaliseMIRT()] does the same
#' for several dimensions.
#'
#' @param B Vector of item difficulty parameters.
#' @param Ability Vector of persons' ability parameters.
#' @param A Vector of item discrimination parameters.
#' @param normbase The base from which the normalisation should be calculated. Can be 'Ability' or 'B'.
#' @param normaliseScale The scale to normalise to.
#' @param normaliseMean The mean to normalise to. The default is 0 for the
#'   supported \code{normbase} values ('Ability' or 'B').
#' @param robust If TRUE, the location and scale come from the median and the
#'   interquartile range, the latter converted to a standard deviation
#'   (divided by 1.349, its value for a normal distribution). Until October
#'   2026 the interquartile range itself was set to \code{normaliseScale},
#'   which left a normal latent variable with standard deviation .74.
#' @param AbilitySD,AbilityMean Optional latent standard deviation and mean of
#'   the solution, used in place of the spread and centre of \code{Ability}
#'   when \code{normbase = 'Ability'}. Supply them when \code{Ability} holds
#'   point estimates (MAP, EAP): those are shrunk toward the prior mean, so
#'   their spread understates the latent scale by roughly the square root of
#'   the reliability, and normalising by it flattens the discriminations by
#'   the same factor. For a \code{fitIRT} fit, \code{extractMIRTpars()} returns
#'   them as \code{latent_sd} and \code{latent_mean}.
#'
#' @return A list containing the normalised A, B, and Ability parameters, and
#'   for \code{normbase} 'Ability' or 'B' the \code{center} and \code{scale}
#'   of the transform: the normalised abilities are
#'   \code{(Ability - center) / scale + normaliseMean}.
#' @export
#' @examples
#' B <- rnorm(100,2,1)
#' Ability <- rnorm(500,3,.5)
#' A <- rnorm(100,1.4,.05)
#' normaliseIRT(B, Ability, A, normbase='B')
#'
#'
normaliseIRT <- function(B,Ability, A,normbase='Ability',normaliseScale=1,  normaliseMean=0,robust=TRUE,
                         AbilitySD=NULL, AbilityMean=NULL){

  # if(!robust){
  #   includePersons <- 1:length(Ability)
  #   includeItems <- 1:length(B)
  # }
  # if(robust){
  #   includePersons <- which(Ability %in% boxplot(Ability, plot = F)$out)
  #   includeItems <- which(B %in% boxplot(B, plot = F)$out & A %in% boxplot(A, plot = F)$out)
  # }

  ## The interquartile range of a normal variable is 1.349 standard deviations.
  iqr_sd <- function(x) diff(stats::quantile(x, probs = c(.25, .75), na.rm = TRUE)) / (2 * stats::qnorm(.75))
  if(normbase %in% c('Ability','B')){
    if(normbase =='Ability'){
      nsd <- (if(!is.null(AbilitySD)) as.numeric(AbilitySD)[1] else if(robust) iqr_sd(Ability) else sd(Ability)) / (normaliseScale)
      nm <- if(!is.null(AbilityMean)) as.numeric(AbilityMean)[1] else if(robust) median(Ability) else mean(Ability)
    }

    if(normbase =='B'){
      nsd <- (if(robust) iqr_sd(B) else sd(B)) / (normaliseScale)
      nm <- if(robust) median(B) else mean(B)
    }
    nsd <- unname(nsd); nm <- unname(nm)

    ## With eta = A * Ability - B, let Ability' = (Ability - nm) / nsd
    ## + normaliseMean.  The curve-preserving counterpart is A' = A * nsd
    ## and B' = B - A * nm + A' * normaliseMean.  The historical transform
    ## treated B as if it were on the latent scale independently of A, which
    ## changed response curves whenever discriminations differed from one.
    Ability <- (Ability - nm) / nsd + normaliseMean
    A <- A * nsd
    B <- B - A / nsd * nm + A * normaliseMean
    return(list(A=A,B=B,Ability=Ability,center=nm,scale=nsd))
  }

  # if(normbase == 'A'){
  #   logA <- log(A)
  #   nsd <- ifelse(robust,diff(quantile(logA,probs=c(.25,.75))), sd(logA)) / (normaliseScale)
  #   if(is.na(nsd)) stop('Error calculating sd of discrimination parameters -- do they vary or are any negative?')
  #   nm <- ifelse(robust, median(logA),mean(logA))
  #   normaliseMean <- log(normaliseMean)
  #
  #   Ability <- (Ability -nm)/ nsd +normaliseMean
  #   B  <- ( B-nm) / nsd +normaliseMean
  #   logA <-  (logA -nm)/nsd +normaliseMean
  # }

  return(list(A=A,B=B,Ability=Ability))
}

#' Normalize Multidimensional IRT Parameters
#'
#' Applies a curve-preserving affine transform to a multidimensional IRT
#' solution so that the latent ability distribution is centered and whitened,
#' with optional orthogonal alignment to a reference loading matrix.
#'
#' @param B Numeric vector of item intercept/difficulty parameters.
#' @param Ability Numeric matrix of person abilities with rows corresponding to
#'   persons and columns to latent factors. Its mean and covariance define the
#'   transform, so it should represent the latent distribution: true or
#'   generating abilities, or draws from the fitted posterior. Point estimates
#'   (MAP, EAP) are shrunk toward the prior mean, so their spread understates
#'   the latent scale by roughly the square root of the reliability, and the
#'   loadings come out flattened by the same factor -- about a fifth at ten
#'   responses per person. Solutions that already share an identification (the
#'   same fixed latent distribution and a confirmatory loading pattern) need
#'   no transform at all.
#' @param A Numeric item-by-factor loading matrix.
#' @param AbilityCorr Optional latent correlation matrix. If omitted, the
#'   correlation is estimated from `Ability`.
#' @param AbilitySD,AbilityMean Optional latent standard deviations and means,
#'   one per factor, used in place of the spread and centre of `Ability`. Pass
#'   them whenever `Ability` holds point estimates; [extractMIRTpars()]
#'   returns them for `bigIRT` and `mirt` fits as `latent_sd` and
#'   `latent_mean`.
#' @param normaliseScale Numeric scalar giving the target latent SD after
#'   whitening. Defaults to 1.
#' @param normaliseMean Numeric scalar or vector giving the target latent mean
#'   after normalization. Defaults to 0.
#' @param jitter Small positive constant added for numerical stability.
#' @param referenceA Optional reference loading matrix used for orthogonal
#'   Procrustes alignment.
#' @param align Character string, either `"none"` or `"orthogonal"`.
#'
#' @return A list containing normalized `A`, `B`, `Ability`, and associated
#'   affine transform pieces (`center`, `chol_cov`, `inv_chol`, `AbilityCorr`,
#'   `sign`, and `rotation`).
#' @export
normaliseMIRT <- function(B, Ability, A, AbilityCorr = NULL,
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
      normbase = "Ability", normaliseScale = normaliseScale, normaliseMean = normaliseMean, robust = FALSE,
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

## The latent mean and SD of a fit's ability metric, from the posterior rather
## than from the point estimates. By the law of total variance, Var(theta) =
## Var(E[theta | y]) + E[Var(theta | y)]; the posterior modes stand in for the
## means and the Laplace posterior precisions give the variances. On a
## simulated 2PL with ten responses per person and a N(0, 1) prior, the modes
## had SD .75 and this gave .98. Person covariates are included: the point
## estimates carry them and the posterior variance is that of the base. NULL
## when the fit kept no per-person precision (the JMAP path).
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
## predictor is unchanged. Until October 2026 the one-dimensional transform
## left the posterior and the rows on the old metric -- reliability() then
## changed under a pure reparameterisation, .859 to .868 in one check -- and
## neither branch moved the covariate coefficients, so the reported abilities
## stopped being base + xbar' beta.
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
