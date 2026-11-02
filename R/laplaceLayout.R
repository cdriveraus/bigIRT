## The packed parameter vector the optimisers see: which item, covariate,
## ability-mean and correlation parameters are free, where each sits in the
## vector, and its scale.

## How many parameters a layout covers. The layouts are built once per fit and
## then packed and unpacked on every iteration, and max(unlist(layout)) rebuilds
## an index vector the size of the whole parameter set each time it is asked.
## The constructors record the answer instead.
bigIRT_laplace_layout_size <- function(layout){
  n <- attr(layout, "n_par", exact = TRUE)
  if(!is.null(n)) return(n)
  max(unlist(layout), 0L)
}

bigIRT_laplace_layout_with_size <- function(layout){
  attr(layout, "n_par") <- max(unlist(layout), 0L)
  layout
}

bigIRT_laplace_item_layout <- function(sdat){
  itemBetaCount <- function(freeN, predN){
    if(freeN <= 0 || predN <= 0) return(0L)
    as.integer((if(sdat$itemSpecificBetas == 1L) freeN else 1L) * predN)
  }
  freeA <- sdat$NitemScales - sdat$NfixedA
  freeB <- sdat$Nitems - sdat$NfixedB
  freeC <- sdat$Nitems - sdat$NfixedC
  freeD <- sdat$Nitems - sdat$NfixedD
  cursor <- 1L
  take <- function(n){
    if(n <= 0) return(integer())
    idx <- seq.int(cursor, length.out = n)
    cursor <<- cursor + n
    idx
  }
  bigIRT_laplace_layout_with_size(list(
    B = take(freeB),
    B_mean = take(if(sdat$fixedBMean == 0L) 1L else 0L),
    B_beta = take(itemBetaCount(freeB, sdat$NBitemPreds)),
    A = take(freeA),
    A_mean = take(if(sdat$fixedAMean == 0L) 1L else 0L),
    A_beta = take(itemBetaCount(freeA, sdat$NAitemPreds)),
    C = take(freeC),
    C_mean = take(if(sdat$fixedCMean == 0L) 1L else 0L),
    C_beta = take(itemBetaCount(freeC, sdat$NCitemPreds)),
    D = take(freeD),
    D_mean = take(if(sdat$fixedDMean == 0L) 1L else 0L),
    D_beta = take(itemBetaCount(freeD, sdat$NDitemPreds))
  ))
}

bigIRT_laplace_item_context <- function(sdat, layout = bigIRT_laplace_item_layout(sdat), row_context = NULL){
  ## Same rebuild as in the person step: data-only, and repeated on every
  ## construction of the item context.
  if(is.null(row_context))
    row_context <- bigIRT_laplace_row_context(sdat, rows = bigIRT_laplace_training_rows(sdat))
  list(
    layout = layout,
    train_rows = row_context$rows,
    grain_size = 64L,
    items = row_context$items,
    A_ref = row_context$A_ref,
    A_pred = row_context$A_pred,
    A_signed = row_context$A_signed,
    B_ref = row_context$B_ref,
    B_pred = row_context$B_pred,
    C_ref = row_context$C_ref,
    C_pred = row_context$C_pred,
    D_ref = row_context$D_ref,
    D_pred = row_context$D_pred,
    row_context = row_context
  )
}

bigIRT_laplace_pack_item_state <- function(state, sdat, layout = bigIRT_laplace_item_layout(sdat)){
  out <- numeric(bigIRT_laplace_layout_size(layout))
  if(length(layout$B)) out[layout$B] <- state$Bpars
  if(length(layout$B_mean)) out[layout$B_mean] <- state$BMean
  if(length(layout$B_beta)) out[layout$B_beta] <- as.numeric(state$Bbeta)
  if(length(layout$A)) out[layout$A] <- state$invspApars
  if(length(layout$A_mean)) out[layout$A_mean] <- state$invspAMean
  if(length(layout$A_beta)) out[layout$A_beta] <- as.numeric(state$invspAbeta)
  if(length(layout$C)) out[layout$C] <- state$logitCpars
  if(length(layout$C_mean)) out[layout$C_mean] <- state$logitCMean
  if(length(layout$C_beta)) out[layout$C_beta] <- as.numeric(state$logitCbeta)
  if(length(layout$D)) out[layout$D] <- state$logitDpars
  if(length(layout$D_mean)) out[layout$D_mean] <- state$logitDMean
  if(length(layout$D_beta)) out[layout$D_beta] <- as.numeric(state$logitDbeta)
  out
}

bigIRT_laplace_unpack_item_state <- function(par, state, sdat, layout = bigIRT_laplace_item_layout(sdat)){
  out <- state
  if(length(layout$B)) out$Bpars <- as.numeric(par[layout$B])
  if(length(layout$B_mean)) out$BMean <- as.numeric(par[layout$B_mean])[1]
  if(length(layout$B_beta)) out$Bbeta <- matrix(as.numeric(par[layout$B_beta]), nrow = nrow(state$Bbeta))
  if(length(layout$A)) out$invspApars <- as.numeric(par[layout$A])
  if(length(layout$A_mean)) out$invspAMean <- as.numeric(par[layout$A_mean])[1]
  if(length(layout$A_beta)) out$invspAbeta <- matrix(as.numeric(par[layout$A_beta]), nrow = nrow(state$invspAbeta))
  if(length(layout$C)) out$logitCpars <- as.numeric(par[layout$C])
  if(length(layout$C_mean)) out$logitCMean <- as.numeric(par[layout$C_mean])[1]
  if(length(layout$C_beta)) out$logitCbeta <- matrix(as.numeric(par[layout$C_beta]), nrow = nrow(state$logitCbeta))
  if(length(layout$D)) out$logitDpars <- as.numeric(par[layout$D])
  if(length(layout$D_mean)) out$logitDMean <- as.numeric(par[layout$D_mean])[1]
  if(length(layout$D_beta)) out$logitDbeta <- matrix(as.numeric(par[layout$D_beta]), nrow = nrow(state$logitDbeta))
  out
}

## Extend the packed item/global layout with optional AbilityCorr parameters
## for the direct Laplace backend. Inputs: standata and a boolean toggle.
## Returns item-layout indices plus `corr` when enabled; mutates nothing.
bigIRT_laplace_direct_layout <- function(sdat, estimateAbilityCorr = FALSE){
  item_layout <- bigIRT_laplace_item_layout(sdat)
  n_item_par <- bigIRT_laplace_layout_size(item_layout)
  cursor <- n_item_par + 1L
  take <- function(n){
    if(n <= 0L) return(integer())
    idx <- seq.int(cursor, length.out = n)
    cursor <<- cursor + n
    idx
  }
  item_layout$ability_beta <- take(bigIRT_beta_nfree(sdat))
  item_layout$ability_mean <- take(if(sdat$fixedAbilityMean == 0L) sdat$Nscales else 0L)
  n_corr <- if(isTRUE(estimateAbilityCorr) && sdat$Nscales > 1L) sdat$Nscales * (sdat$Nscales - 1L) / 2L else 0L
  item_layout$corr <- take(n_corr)
  attr(item_layout, "n_par") <- max(unlist(item_layout), 0L)
  attr(item_layout, "n_item_par") <- n_item_par
  attr(item_layout, "beta_scale") <- bigIRT_laplace_beta_scale(sdat)
  attr(item_layout, "par_scale") <- bigIRT_laplace_par_scale(sdat, item_layout)
  item_layout
}

## Whether the person-predictor coefficients were kept out of estimation.
##
## The reported flag used to be `sdat$NpersonPreds > 0`, which is backwards: it
## read TRUE for exactly the fits that estimate the coefficients, and FALSE
## whenever there was nothing that could be frozen. The freezing it was named
## for belonged to the withdrawn alternating backend, which took its item step
## against a frozen posterior; the direct backend puts `ability_beta` into the
## free parameter vector whenever person predictors exist.
##
## Ask the layout rather than the data, so the flag stays true to whatever a
## backend actually does: coefficients are frozen only if they exist and the
## optimiser did not carry them. A missing layout means nothing was optimised,
## which is frozen too.
bigIRT_laplace_beta_frozen <- function(sdat, layout){
  npred <- sdat$NpersonPreds %||% 0L
  if(!isTRUE(npred > 0L)) return(FALSE)
  !isTRUE(length(layout$ability_beta) > 0L)
}

## The person-predictor coefficients as estimated. The Nscales x NpersonPreds
## matrix Abilitybeta, unrolled column major, maps entry by entry onto the
## free coefficients (`sdat$abilityBetaMap`): 0 holds an entry at zero, and
## entries with the same number share one coefficient. A covariate's effect
## can so be common to several dimensions, or absent from one, as when a
## dimension is to be judged on the dependence it explains rather than on a
## group difference it could absorb (improveModel). Without a map every entry
## is its own coefficient, which is what every fit did before.
bigIRT_beta_map <- function(sdat){
  n <- as.integer(sdat$Nscales) * as.integer(sdat$NpersonPreds %||% 0L)
  m <- sdat$abilityBetaMap
  if(is.null(m) || !length(m)) return(seq_len(n))
  m <- as.integer(m)
  if(length(m) != n) stop("abilityBetaMap must have one entry per scale and person predictor (", n, "), not ",
    length(m), ".", call. = FALSE)
  m
}
bigIRT_beta_nfree <- function(sdat) max(c(0L, bigIRT_beta_map(sdat)))
## Whether the map is the identity (every entry its own coefficient, in order).
bigIRT_beta_identity <- function(sdat){
  m <- sdat$abilityBetaMap
  is.null(m) || !length(m) || identical(as.integer(m), seq_along(m))
}
## Full (K x P, column major) to free: a gradient sums over the entries a
## coefficient stands for, a value is their mean (they are equal in a state
## the map produced).
bigIRT_beta_collapse <- function(x, sdat, how = c("sum", "mean")){
  how <- match.arg(how)
  x <- as.numeric(x)
  if(bigIRT_beta_identity(sdat)) return(x)
  m <- bigIRT_beta_map(sdat); nf <- max(c(0L, m))
  if(nf == 0L) return(numeric(0))
  x <- x[seq_along(m)]; keep <- m > 0L
  s <- as.numeric(rowsum(x[keep], m[keep], reorder = TRUE))
  if(how == "mean") s <- s / tabulate(m[keep], nf)
  s
}
## Free to full: the K x P coefficient matrix.
bigIRT_beta_expand <- function(free, sdat){
  K <- as.integer(sdat$Nscales)
  if(bigIRT_beta_identity(sdat)) return(matrix(as.numeric(free), nrow = K))
  matrix(c(0, as.numeric(free))[bigIRT_beta_map(sdat) + 1L], nrow = K)
}
## The parameter index each entry draws on, 0 for an entry held at zero: for
## code that walks the K x P entries (the Fisher metric).
bigIRT_beta_index_full <- function(layout, sdat){
  idx <- layout$ability_beta
  if(!length(idx)) return(integer(0))
  m <- bigIRT_beta_map(sdat)
  out <- integer(length(m)); out[m > 0L] <- idx[m[m > 0L]]
  out
}
## The map as a K*P x nfree matrix: full = T free.
bigIRT_beta_T <- function(sdat){
  m <- bigIRT_beta_map(sdat); nf <- max(c(0L, m))
  Tm <- matrix(0, length(m), nf)
  if(nf > 0L) Tm[cbind(which(m > 0L), m[m > 0L])] <- 1
  Tm
}

## Per-covariate scale for the ability_beta block, one per free coefficient
## (the column-major unrolling of the Nscales x NpersonPreds matrix when every
## entry is free).
bigIRT_laplace_beta_scale <- function(sdat){
  npred <- as.integer(sdat$NpersonPreds)
  nscale <- as.integer(sdat$Nscales)
  if(!isTRUE(npred > 0L) || !isTRUE(nscale > 0L)) return(numeric(0))
  nsub <- max(as.numeric(sdat$Nsubs), 1)
  nobs <- max(as.numeric(if(!is.null(sdat$Nobs)) sdat$Nobs else length(sdat$score)), 1)
  nitem <- max(as.numeric(sdat$Nitems), 1)
  ## curvature of an item parameter goes as its response count, of a covariate
  ## coefficient as the person count times the covariate variance
  base <- sqrt((nobs / nitem) / nsub)
  preds <- sdat$personPreds
  sdk <- if(!is.null(preds) && length(preds) && NCOL(preds) == npred){
    apply(as.matrix(preds), 2, stats::sd)
  } else rep(1, npred)
  sdk[!is.finite(sdk) | sdk <= 0] <- 1
  full <- rep(pmin(pmax(base / sdk, 1e-4), 1e4), each = nscale)
  if(bigIRT_beta_identity(sdat)) return(full)
  ## A shared coefficient takes its covariate's scale (entries sharing one are
  ## of one covariate, or of covariates the caller chose to tie).
  m <- bigIRT_beta_map(sdat)
  vapply(seq_len(bigIRT_beta_nfree(sdat)), function(j) full[which(m == j)[1]], 0)
}

## Per-parameter optimiser scaling for every block whose gradient aggregates
## over many units while holding few parameters.
##
## Each such block was found the hard way, one at a time. A covariate
## coefficient's gradient sums over every person while an item parameter's sums
## only over its own responses, so one curvature estimate cannot size steps for
## both. The mean hyperparameters have the same shape -- each is informed by
## every item -- and at Mindsteps scale A_mean alone held 78 per cent of the
## gradient norm while the fit reported convergence. So do the item covariates:
## with `itemSpecificBetas = FALSE`, the default, a single shared coefficient
## held 92 per cent of it on a 2,000-item fit. The rule is the same throughout,
## the square root of the ratio of contributing units, and they are listed
## together here so the next block added is not missed as these three were.
bigIRT_laplace_par_scale <- function(sdat, layout){
  n <- bigIRT_laplace_layout_size(layout)
  out <- rep(1, n)
  if(n == 0L) return(out)
  nsub <- max(as.numeric(sdat$Nsubs), 1)
  nobs <- max(as.numeric(if(!is.null(sdat$Nobs)) sdat$Nobs else length(sdat$score)), 1)
  nitem <- max(as.numeric(sdat$Nitems), 1)
  per_item <- nobs / nitem                    # responses behind one item parameter
  bs <- attr(layout, "beta_scale")
  if(length(layout$ability_beta) && length(bs) == length(layout$ability_beta))
    out[layout$ability_beta] <- bs
  ## A mean hyperparameter is informed by every item, an item parameter by its
  ## own responses only.
  mean_scale <- sqrt(per_item / nitem)
  for(nm in c("B_mean", "A_mean", "C_mean", "D_mean")){
    idx <- layout[[nm]]
    if(length(idx)) out[idx] <- min(max(mean_scale, 1e-4), 1e4)
  }
  ## The ability mean is informed by every person.
  if(length(layout$ability_mean))
    out[layout$ability_mean] <- min(max(sqrt(per_item / nsub), 1e-4), 1e4)
  ## So is each latent correlation, and leaving it out was the reason the
  ## correlation estimator saturated. Its gradient sums over every person while
  ## an item parameter's sums over its own responses, so a step sized for the
  ## item block overshoots it by orders of magnitude. The correlation is
  ## bounded -- rho = tanh(par) under the default parameterisation -- so
  ## overshooting does not merely slow convergence, it lands in the flat tail
  ## where the gradient is numerically zero and the fit can never come back.
  ## That produced exactly 1.000 for any generating value from about .6 up,
  ## while still reporting convergence, because the vanished gradient left
  ## nothing for the total norm to notice.
  if(length(layout$corr))
    out[layout$corr] <- min(max(sqrt(per_item / nsub), 1e-4), 1e4)
  ## Item covariates, where the default is the bad case: one coefficient per
  ## predictor whose gradient sums over every response. With item-specific betas
  ## each sees only its own item and is already on the item scale.
  item_beta_preds <- c(A_beta = "AitemPreds", B_beta = "BitemPreds",
                       C_beta = "CitemPreds", D_beta = "DitemPreds")
  shared_beta <- !identical(as.integer(sdat$itemSpecificBetas)[1], 1L)
  ipred <- if(!is.null(sdat$itemPreds)) as.matrix(sdat$itemPreds) else NULL
  for(nm in names(item_beta_preds)){
    idx <- layout[[nm]]
    if(!length(idx)) next
    prednames <- sdat[[item_beta_preds[[nm]]]]
    npred <- max(length(prednames), 1L)
    per_pred <- max(length(idx) %/% npred, 1L)
    sdk <- rep(1, npred)
    if(!is.null(ipred) && length(prednames)){
      ## sdat stores these as column indices, and itemPreds without dimnames,
      ## so the name lookup this once was never matched and every SD was 1.
      cols <- if(is.numeric(prednames)) as.integer(prednames[prednames >= 1 & prednames <= ncol(ipred)])
        else intersect(prednames, colnames(ipred))
      if(length(cols) == npred){
        v <- apply(ipred[, cols, drop = FALSE], 2, stats::sd)
        v[!is.finite(v) | v <= 0] <- 1
        sdk <- as.numeric(v)
      }
    }
    base_ib <- if(shared_beta) sqrt(1 / nitem) else 1
    ## Bbeta is rows-by-predictors and packs column major, so a predictor's
    ## scale repeats across its rows.
    sc <- rep(pmin(pmax(base_ib / sdk, 1e-4), 1e4), each = per_pred)
    if(length(sc) == length(idx)) out[idx] <- sc
  }
  out
}

## Pack the direct Laplace parameter vector, optionally including the latent
## correlation parameters. Inputs: current state, standata, and a direct layout.
bigIRT_laplace_pack_direct_state <- function(state, sdat,
  layout = bigIRT_laplace_direct_layout(sdat, estimateAbilityCorr = FALSE)){
  out <- numeric(bigIRT_laplace_layout_size(layout))
  item_slots <- layout[intersect(names(layout), names(bigIRT_laplace_item_layout(sdat)))]
  ## The item blocks come first in the direct layout, so where they end is
  ## recorded when it is built rather than rediscovered from the indices here.
  n_item_par <- attr(layout, "n_item_par", exact = TRUE)
  if(is.null(n_item_par)) n_item_par <- max(unlist(item_slots), 0L)
  if(n_item_par > 0L){
    out[seq_len(n_item_par)] <- bigIRT_laplace_pack_item_state(state, sdat, layout = item_slots)
  }
  if(length(layout$ability_beta)){
    out[layout$ability_beta] <- bigIRT_beta_collapse(state$Abilitybeta, sdat, "mean")
  }
  if(length(layout$ability_mean)){
    out[layout$ability_mean] <- as.numeric(state$AbilityMean)
  }
  if(length(layout$corr)){
    out[layout$corr] <- as.numeric(state$AbilityCorrPars)
  }
  ## Hand the optimiser the rescaled coordinates; see bigIRT_laplace_par_scale.
  ps <- attr(layout, "par_scale")
  if(length(ps) == length(out)) out <- out / ps
  out
}

## Unpack the direct Laplace parameter vector, including latent correlation
## parameters when present. Returns an updated state list; mutates nothing.
bigIRT_laplace_unpack_direct_state <- function(par, state, sdat,
  layout = bigIRT_laplace_direct_layout(sdat, estimateAbilityCorr = FALSE),
  corr_paramization = c("normalized_chol", "cpc")){
  corr_paramization <- match.arg(corr_paramization)
  ## Back to natural coordinates before anything reads a parameter.
  ps <- attr(layout, "par_scale")
  if(length(ps) == length(par)) par <- par * ps
  out <- state
  item_slots <- layout[intersect(names(layout), names(bigIRT_laplace_item_layout(sdat)))]
  out <- bigIRT_laplace_unpack_item_state(par, out, sdat, layout = item_slots)
  if(length(layout$ability_beta)){
    out$Abilitybeta <- matrix(
      bigIRT_beta_expand(par[layout$ability_beta], sdat),
      nrow = nrow(state$Abilitybeta),
      ncol = ncol(state$Abilitybeta)
    )
  }
  if(length(layout$ability_mean)){
    out$AbilityMean <- as.numeric(par[layout$ability_mean])
  }
  if(length(layout$corr)){
    out$AbilityCorrPars <- as.numeric(par[layout$corr])
    out$AbilityCorr <- bigIRT_laplace_corr_from_packed(out$AbilityCorrPars, sdat$Nscales, paramization = corr_paramization)
  } else if(is.null(out$AbilityCorr)) {
    out$AbilityCorr <- as.matrix(sdat$AbilityCorr)
  }
  out
}
