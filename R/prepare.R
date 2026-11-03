## The data preparation behind fitIRT(): everything between the resolved
## arguments and the estimators. Returns the prepared data (fit$prepared,
## `sdat`), the item setup and index tables, the counts, the predictor
## names, and two closures that map a finished fit back to the caller's row
## order and labels. Moved out of fitIRT() in November 2026; the code is
## unchanged, so its comments still speak of "fitIRT".
## The codes as.integer(factor(x)) gives, without factor()'s conversion of
## every value to character first: for a few million integer ids that
## conversion was most of the recoding. Levels are the sorted unique values,
## as factor() sorts them (in the locale's collation for character data), and
## NA stays NA. Doubles and factors take factor() itself, whose character
## conversion is what decides when two doubles count as one level.
bigIRT_level_codes <- function(x){
  if(is.integer(x) && !is.factor(x) || is.character(x)){
    y <- unique(x)
    y <- y[order(y)]
    return(match(x, y[!is.na(y)]))
  }
  as.integer(factor(x))
}

bigIRT_fit_prepare <- function(dat, score, id, item, scale, pl, personDat, personPreds,
  itemDat, loadings, loadingsFixed, signedLoadings, AitemPreds, BitemPreds, CitemPreds,
  DitemPreds, itemSpecificBetas, priors, pri, AbilityCorr, estMeans, abilityBetaMap,
  dropPerfectScores, trainingRows, normalise){
  ## The prior settings (irtPriors, completed), under the names the prepared
  ## data has always used.
  ## Without a scale column the data are one-dimensional.
  scaleGiven <- scale %in% names(dat)
  Kdat <- if(scaleGiven) length(unique(dat[[scale]])) else 1L
  invspAMeandat <- pri$Amean; invspASD <- pri$Asd; AMeanSD <- pri$AmeanSD
  BMeandat <- pri$Bmean; BSD <- pri$Bsd; BMeanSD <- pri$BmeanSD %||% BSD
  logitCMeandat <- pri$Cmean; logitCSD <- pri$Csd; logitCMeanSD <- pri$CmeanSD %||% logitCSD
  logitDMeandat <- pri$Dmean; logitDSD <- pri$Dsd; logitDMeanSD <- pri$DmeanSD %||% logitDSD
  AbilityMeandat <- array(rep_len(as.numeric(pri$abilityMean), Kdat))
  AbilitySD <- array(rep_len(as.numeric(pri$abilitySD), Kdat))
  AbilityMeanSD <- array(rep_len(as.numeric(pri$abilityMeanSD), Kdat))
  betaScale <- pri$betaSD
  itemPreds <- unique(c(AitemPreds,BitemPreds,CitemPreds,DitemPreds))

  #setup unlikely names to use in data.table calls to avoid overlap from user defined names
  idref. <- id; scaleref. <- scale; itemref. <- item;
  scoreref. <- score;
  personPredsref. <- personPreds;
  itemPredsref. <- itemPreds

  keepCols <- c(idref., scoreref., itemref., if(scaleGiven) scaleref., itemPredsref., personPredsref.)
  if(!'data.table' %in% class(dat)){  #drop unused columns from dat and set to data.table (copy if already data table)
    dat <- data.table::as.data.table(dat)[, keepCols, with = FALSE]
  } else {
    dat <- data.table::copy(dat[, keepCols, with = FALSE])
  }
  if(!scaleGiven){
    dat[, (scaleref.) := 1L]
    data.table::setcolorder(dat, c(idref., scoreref., itemref., scaleref.))
  }
  dat[, `__bigIRT_input_row__` := seq_len(.N)]
  ## trainingRows is validated unique and in range, so as many of them as
  ## there are rows is every row (and the default): no need to hash them.
  if(length(trainingRows) == nrow(dat)) dat[, `__bigIRT_training__` := 1L] else
    dat[, `__bigIRT_training__` := as.integer(get("__bigIRT_input_row__") %in% trainingRows)]

  #drop problem people and items
  if(dropPerfectScores)    dat <- dropPerfectScores(dat,scoreref. = scoreref.,itemref. = itemref.,idref. = idref.,
    trainref. = "__bigIRT_training__")
  if(!nrow(dat)) stop("No observations remain after filtering perfect-score rows.")

  #sort data by subject
  dat <- dat[order(get(idref.)),]

  #setup indices to map user specified categories to sequential integers.
  ## Each column's first occurrences, taken once: recoding is one-to-one, so
  ## they are the same rows before and after (they were recomputed six times).
  first_item <- !duplicated(dat[[itemref.]])
  first_scale <- !duplicated(dat[[scaleref.]])
  first_id <- !duplicated(dat[[idref.]])
  itemIndex <- data.table(original=as.character(dat[[itemref.]][first_item]))
  scaleIndex <- data.table(original=as.character(dat[[scaleref.]][first_scale]))
  idIndex <- data.table(original=as.character(dat[[idref.]][first_id]))

  #convert categories to sequential integers
  indx <- c(idref.,itemref.,scaleref.)
  for( ci in indx) set(dat,j = ci,value = bigIRT_level_codes(dat[[ci]]))

  #include new sequential integers in index lists
  itemIndex$new <- dat[[itemref.]][first_item]
  itemIndex$scale <- dat[[scaleref.]][first_item]
  scaleIndex$new <-dat[[scaleref.]][first_scale]
  idIndex$new <- dat[[idref.]][first_id]

  #order indices by new integer

  itemIndex=itemIndex[order(new),]
  scaleIndex=scaleIndex[order(new),]
  idIndex=idIndex[order(new),]

  #checks...
  if(any(vapply(dat, anyNA, logical(1)))) stop('Missings found in data! Probably just remove the row/s...')
  if(normalise && any(!is.na(c(itemDat,personDat)))) warning(
    'With fixed values provided you might want to set normalise= FALSE',immediate. = TRUE)

  ## (Codes are 1..n, one per first occurrence.)
  Nitems <- sum(first_item)
  Nsubs <- sum(first_id)
  Nscales <- sum(first_scale)

  # setup item structure to define fixed / free pars
  itemSetup <- data.table(itemIndex, A=as.numeric(NA), B=as.numeric(NA),
    C=ifelse(pl>2,as.numeric(NA),0),D=ifelse(pl>3,as.numeric(NA),1))
  legacyLoadingMat <- matrix(0, nrow = Nitems, ncol = Nscales)
  legacyLoadingMat[cbind(seq_len(Nitems), itemSetup$scale)] <- if(pl > 1) NA_real_ else 1

  if(!all(is.na(itemDat))){ # if fixed item pars
    if(!'data.table' %in% class(itemDat)) itemDat <- as.data.table(itemDat)
    itemDat <- itemDat[get(itemref.) %in% itemSetup$original,]
    setupRows <- match(itemDat[[itemref.]],itemSetup$original)
    ## Only the columns given are fixed (an NA leaves that value free). B and C
    ## used to be assigned together, so a 2PL itemDat without a C column failed.
    for(par in intersect(c('B', 'C', 'D'), colnames(itemDat)))
      itemSetup[setupRows, (par) := as.numeric(itemDat[[par]])]
    if('A' %in% colnames(itemDat)){
      legacyLoadingMat[cbind(setupRows, itemSetup$scale[setupRows])] <- itemDat$A
    }
    if(pl<3) itemSetup[,'C':=0]
    if(pl<4) itemSetup[,'D':=1]
  }

  loadingIsDefault <- length(loadings) == 1 && is.na(loadings[1])
  if(loadingIsDefault){
    loadingValues <- legacyLoadingMat
  } else {
    if(pl < 2) stop("Custom `loadings` require pl >= 2.")
    loadingsInput <- as.matrix(loadings)
    storage.mode(loadingsInput) <- "double"
    if(length(dim(loadingsInput)) != 2) stop("`loadings` must be a matrix-like object.")
    if(nrow(loadingsInput) != Nitems || ncol(loadingsInput) != Nscales){
      stop("`loadings` must have dimensions Nitems x Nscales after indexing.")
    }
    if(!is.null(rownames(loadingsInput))){
      rowMap <- match(itemSetup$original, rownames(loadingsInput))
      if(any(is.na(rowMap))) stop("Could not align `loadings` row names to items.")
      loadingsInput <- loadingsInput[rowMap,,drop=FALSE]
    }
    if(!is.null(colnames(loadingsInput))){
      colMap <- match(scaleIndex$original, colnames(loadingsInput))
      if(any(is.na(colMap))) stop("Could not align `loadings` column names to scales.")
      loadingsInput <- loadingsInput[,colMap,drop=FALSE]
    }
    loadingValues <- loadingsInput
  }

  loadingFixedFromValues <- !is.na(loadingValues)
  loadingMaskDefault <- length(loadingsFixed) == 1 && is.na(loadingsFixed[1])
  if(!loadingMaskDefault){
    loadingMask <- as.matrix(loadingsFixed)
    if(length(dim(loadingMask)) != 2 || nrow(loadingMask) != Nitems || ncol(loadingMask) != Nscales){
      stop("`loadingsFixed` must have dimensions Nitems x Nscales after indexing.")
    }
    if(!is.null(rownames(loadingMask))){
      rowMap <- match(itemSetup$original, rownames(loadingMask))
      if(any(is.na(rowMap))) stop("Could not align `loadingsFixed` row names to items.")
      loadingMask <- loadingMask[rowMap,,drop=FALSE]
    }
    if(!is.null(colnames(loadingMask))){
      colMap <- match(scaleIndex$original, colnames(loadingMask))
      if(any(is.na(colMap))) stop("Could not align `loadingsFixed` column names to scales.")
      loadingMask <- loadingMask[,colMap,drop=FALSE]
    }
    loadingMask <- as.logical(loadingMask)
    loadingMaskSelector <- !is.na(loadingMask)
    loadingFixedFromValues[loadingMaskSelector] <- loadingMask[loadingMaskSelector]
  }
  if(any(loadingFixedFromValues & is.na(loadingValues))){
    stop("All fixed loading entries must have numeric values.")
  }
  loadingValues[!loadingFixedFromValues] <- NA_real_
  if(pl < 2){
    loadingValues[,] <- 0
    loadingValues[cbind(seq_len(Nitems), itemSetup$scale)] <- 1
    loadingFixedFromValues[,] <- TRUE
  }
  ## Which free loadings take the identity link; see signedLoadings.
  signedMat <- bigIRT_resolve_signed_loadings(signedLoadings, fixed = loadingFixedFromValues,
    itemScale = itemSetup$scale, itemNames = itemSetup$original,
    scaleNames = scaleIndex$original)

  itemSetup$A <- loadingValues[cbind(seq_len(Nitems), itemSetup$scale)]
  itemSetup[,paste0(c('B','C','D'),'data'):= .SD, .SDcols=c('B','C','D')] #create data columns
  setnafill(itemSetup,fill = -99,cols = paste0(c('B','C','D'),'data')) #placeholder; read only where the parameter is fixed
  Adata <- a_matrix_to_vector(loadingValues)
  Adata[is.na(Adata)] <- -99
  fixedAlog <- as.integer(a_matrix_to_vector(loadingFixedFromValues))

  #setup person structure to define fixed / free pars
  AbilitySetup <- data.table(idIndex)
  AbilitySetup[,c(scaleIndex$original):=as.numeric(NA)]

  if(!all(is.na(personDat))){ #if fixed person pars
    if(!'data.table' %in% class(personDat)) personDat <- as.data.table(personDat)
    personDat <- personDat[get(idref.) %in% AbilitySetup$original,]
    setupRows <- match(personDat[[idref.]],AbilitySetup$original)
    AbilitySetup[setupRows,c(scaleIndex$original):=personDat[,c(scaleIndex$original),with=FALSE]]
  }
  AbilitySetup[,paste0(c(scaleIndex$original),'data'):= .SD, .SDcols=c(scaleIndex$original)] #create data columns
  setnafill(AbilitySetup,fill = -99,cols = paste0(c(scaleIndex$original),'data')) #placeholder; read only where the ability is fixed

  #which abilities are fixed
  fixedAbilityLogical <- AbilitySetup[order(new),c(scaleIndex$original),with=FALSE]
  fixedAbilityLogical<-fixedAbilityLogical[,lapply(.SD,function(x) as.integer(!is.na(x)))]

  #include long predictors:

  if(length(itemPredsref.)==0){
    itemPreds <- array(0,dim = c(nrow(dat),0))
  } else{
    itemPreds <- dat[,itemPredsref.,with=FALSE]
  }

  if(length(personPredsref.)==0){
    personPreds <- array(0,dim = c(nrow(dat),0))
  } else{
    personPreds <- dat[,personPredsref.,with=FALSE]
  }

  trainingLogical <- array(as.integer(dat[["__bigIRT_training__"]]))
  if(!any(trainingLogical)) stop("No selected `trainingRows` remain after filtering.")
  ## (The items with a training response, without copying the training rows.)
  train_items <- unique(dat[[itemref.]][trainingLogical == 1L])
  ## Items and persons are not in the same position here. An item with no
  ## training response has no data from which to calibrate its parameters, so
  ## it remains an error. A person with no training response does not: their
  ## ability is simply the prior, which is the covariate prediction when
  ## `personPreds` are supplied and the prior mean otherwise. Allowing that is
  ## what makes it possible to hold out whole people and ask what the
  ## covariates alone say about them.
  if(length(train_items) < Nitems)
    stop("`trainingRows` must include at least one response for every item retained for estimation.")
  ## Persons with no training response are permitted: their posterior is the
  ## prior, so their fitted ability is the covariate prediction exactly. This
  ## is what makes a whole-person holdout possible, which is the only design
  ## that can measure whether person covariates carry information about
  ## somebody the model has not seen.

  ## The prepared data: indices, response vectors, fixed-value maps and prior
  ## hyperparameters, in the person-sorted internal order. Returned as
  ## fit$prepared.
  abilityBetaMap <- bigIRT_ability_beta_map_input(abilityBetaMap, scaleIndex$original,
    if(NCOL(personPreds) > 0L) colnames(personPreds) else character(0))
  if(!is.null(abilityBetaMap) && isTRUE(normalise))
    warning("normalise = TRUE rescales the person-predictor coefficients dimension by dimension, ",
      "which can undo abilityBetaMap's shared ones; prefer normalise = FALSE.", call. = FALSE)
  sdat <- list(
    Nobs=nrow(dat),
    Nsubs=Nsubs,
    Nitems=Nitems,
    Nscales=Nscales,
    NitemScales=as.integer(Nitems * Nscales),
    id=array(dat[[idref.]]),
    dopriors=as.integer(priors),
    NfixedA=as.integer(sum(fixedAlog)),
    NfixedB=as.integer(sum(!is.na(itemSetup$B))),
    NfixedC=as.integer(sum(!is.na(itemSetup$C))),
    NfixedD=as.integer(sum(!is.na(itemSetup$D))),
    fixedAlog=array(as.integer(fixedAlog)),
    fixedB=array(as.integer((!is.na(itemSetup$B)))),
    fixedClogit=array(as.integer((!is.na(itemSetup$C)))),
    fixedDlogit=array(as.integer((!is.na(itemSetup$D)))),
    fixedAbilityLogical=array(unlist(fixedAbilityLogical),c(Nsubs,Nscales)),
    trainingLogical=trainingLogical,
    score=array(as.integer(dat[[scoreref.]])),
    item = array(dat[[itemref.]]),
    scale=array(dat[[scaleref.]]),
    Adata=Adata,
    Bdata=array(itemSetup$Bdata),
    Cdata=array(itemSetup$Cdata),
    Ddata=array(itemSetup$Ddata),
    Abilitydata=matrix(unlist(AbilitySetup[,paste0(c(scaleIndex$original),'data'),with=FALSE]),Nsubs,Nscales),
    NitemPreds=ncol(itemPreds),
    NAitemPreds=length(AitemPreds),
    NBitemPreds=length(BitemPreds),
    NCitemPreds=length(CitemPreds),
    NDitemPreds=length(DitemPreds),
    AitemPreds=array(as.integer(which(colnames(itemPreds) %in% AitemPreds))),
    BitemPreds=array(as.integer(which(colnames(itemPreds) %in% BitemPreds))),
    CitemPreds=array(as.integer(which(colnames(itemPreds) %in% CitemPreds))),
    DitemPreds=array(as.integer(which(colnames(itemPreds) %in% DitemPreds))),
    itemPreds=bigIRT_as_numeric_matrix(itemPreds),
    NpersonPreds=ncol(personPreds),
    personPreds=bigIRT_as_numeric_matrix(personPreds),
    itemSpecificBetas=as.integer(itemSpecificBetas),
    betaScale=betaScale,
    invspAMeandat=invspAMeandat,
    invspASD=invspASD,
    BMeandat=BMeandat,
    BSDx=BSD,
    logitCMeandat=logitCMeandat,
    logitCSD=logitCSD,
    logitDMeandat=logitDMeandat,
    logitDSD=logitDSD,
    AbilityMeandat=AbilityMeandat,
    AbilitySD=array(AbilitySD),
    AbilityCorr=AbilityCorr,
    AMeanSD=AMeanSD,
    BMeanSD=BMeanSD,
    logitCMeanSD=logitCMeanSD,
    logitDMeanSD=logitDMeanSD,
    AbilityMeanSD=array(AbilityMeanSD),
    ## A family's prior centre is estimated only if the family has a free item
    ## parameter: with every item of a family fixed (scoring new persons
    ## against a calibrated bank through itemDat) the centre describes nothing,
    ## its curvature is zero, and the Laplace optimiser failed with "missing
    ## value where TRUE/FALSE needed" -- the common use, once Laplace became
    ## the default in 0.1.9.
    fixedAMean=as.integer(!'A' %in% estMeans || pl < 2 || !any(fixedAlog == 0L)),
    fixedBMean=as.integer(!'B' %in% estMeans || !any(is.na(itemSetup$B))),
    fixedCMean=as.integer(!'C' %in% estMeans || pl < 3 || !any(is.na(itemSetup$C))),
    fixedDMean=as.integer(!'D' %in% estMeans || pl < 4 || !any(is.na(itemSetup$D))),
    fixedAbilityMean=as.integer(!'Ability' %in% estMeans & !'ability' %in% estMeans),
    originalRow=array(as.integer(dat[["__bigIRT_input_row__"]]))
  )
  ## estMeans was matched by %in% and never checked, so a misspelt entry
  ## silently held that mean fixed, and the unidentified pair the docs warn
  ## about was accepted.
  bad_means <- setdiff(estMeans, c("A", "B", "C", "D", "Ability", "ability"))
  if(length(bad_means))
    stop("estMeans takes 'A', 'B', 'C', 'D' and 'ability'; not ",
      paste0("'", bad_means, "'", collapse = ", "), ".", call. = FALSE)
  if(sdat$fixedAbilityMean == 0L && sdat$fixedBMean == 0L &&
     all(is.na(itemSetup$B)) && !any(sdat$fixedAbilityLogical == 1L))
    stop("estMeans asks for both the ability mean and the difficulty (B) mean, and nothing ",
      "else pins the location of the scale (no fixed difficulties or abilities): shifting ",
      "every ability and every B by the same amount changes no probability. Drop 'B', or ",
      "drop 'ability'.", call. = FALSE)
  if(!is.null(abilityBetaMap)) sdat$abilityBetaMap <- abilityBetaMap

  sdat$freeAref=array(as.integer(cumsum(1-as.numeric(sdat$fixedAlog))))
  sdat$freeBref=array(as.integer(cumsum(1-as.numeric(sdat$fixedB))))
  sdat$freeCref=array(as.integer(cumsum(1-as.numeric(sdat$fixedClogit))))
  sdat$freeDref=array(as.integer(cumsum(1-as.numeric(sdat$fixedDlogit))))
  ## Signed loadings, one entry per item-by-scale cell in the order of
  ## fixedAlog; read through bigIRT_laplace_signed_A(). Present only when
  ## something is signed, so the prepared data of every other fit are exactly
  ## what they were.
  if(any(signedMat)){
    sdat$signedA <- array(as.integer(a_matrix_to_vector(signedMat)))
    ## With every free loading signed there is no softplus mean to estimate.
    if(all(signedMat[!loadingFixedFromValues])) sdat$fixedAMean <- 1L
  }

  ## fitIRT sorts the data by person before fitting, so every row-aligned
  ## internal quantity is in that sorted order.  `p` and `pcorrect` are the
  ## per-response predictions users index with their own row numbers (see the
  ## trainingRows argument), so they are mapped back to the order of the data
  ## that was passed in.  The remaining row-level objects (b_row, row_loadings,
  ## row_ability, ...) stay in internal order because the person-covariance
  ## code pairs them with sdat$id.
  restore_input_row_order <- function(fit){
    if(isTRUE(attr(fit, "bigIRT_rows_restored"))) return(fit)
    orig <- as.integer(sdat$originalRow)
    if(!length(orig) || anyNA(orig)) return(fit)
    n_in <- max(orig)
    for(nm in c("p", "pcorrect")){
      v <- fit$pars[[nm]]
      if(is.null(v) || length(v) != length(orig)) next
      out <- rep(NA_real_, n_in)
      out[orig] <- as.numeric(v)
      fit$pars[[nm]] <- out
    }
    fit$pars$originalRow <- orig
    attr(fit, "bigIRT_rows_restored") <- TRUE
    fit
  }

  apply_fit_dimnames <- function(fit){
    fit <- restore_input_row_order(fit)
    rownames(fit$pars$Ability)[idIndex$new] <- idIndex$original
    colnames(fit$pars$Ability)[scaleIndex$new] <- scaleIndex$original
    if(!is.null(dim(fit$pars$A)) && length(dim(fit$pars$A)) == 2){
      rownames(fit$pars$A)[itemIndex$new] <- itemIndex$original
      colnames(fit$pars$A)[scaleIndex$new] <- scaleIndex$original
    } else {
      rownames(fit$pars$A)[itemIndex$new] <- itemIndex$original
    }
    rownames(fit$pars$B)[itemIndex$new] <- itemIndex$original
    rownames(fit$pars$C)[itemIndex$new] <- itemIndex$original
    rownames(fit$pars$D)[itemIndex$new] <- itemIndex$original
    fit
  }

  ## The predictors are in sdat now. Kept, these per-response tables held a
  ## full copy of every predictor through the whole fit.
  item_pred_names <- colnames(itemPreds); person_pred_names <- colnames(personPreds)
  rm(dat, personPreds, itemPreds)
  list(sdat = sdat, itemSetup = itemSetup, itemIndex = itemIndex, scaleIndex = scaleIndex,
    idIndex = idIndex, fixedAbilityLogical = fixedAbilityLogical,
    loadingValues = loadingValues, Nitems = Nitems, Nsubs = Nsubs, Nscales = Nscales,
    item_pred_names = item_pred_names, person_pred_names = person_pred_names,
    restore_input_row_order = restore_input_row_order,
    apply_fit_dimnames = apply_fit_dimnames)
}

#' Drop subjects and items with all perfect scores
#'
#' This function drops variables/items and subjects that have all perfect scores (either all 0's or all 1's) in a data table.
#'
#' @param dat The input data table
#' @param scoreref. The column name of the score variable in \code{dat}
#' @param itemref. The column name of the item variable in \code{dat}
#' @param idref. The column name of the id variable in \code{dat}
#' @param tol. Tolerance level for checking perfect scores -- .01 would drop subjects with less than 1% correct or incorrect
#' @param trainref. Optional name of a 0/1 column marking training rows. When
#'   given, whether a person or item is perfect is decided from its training
#'   rows only, and all its rows (held-out ones too) are dropped; a person or
#'   item with no training rows is kept. \code{fitIRT} passes its
#'   \code{trainingRows} this way, so held-out responses never decide who is
#'   fitted.
#'
#' @return The input data table (\code{dat}) without variables/items and subjects with all perfect scores.
#'
#' @import data.table
#' @export
#'
#' @examples
#' dat <- data.table(id=c(1,1,1,2,2,2,3,3,3), Item=c('I1','I2','I3','I1','I2','I3','I1','I2','I3'),
#'    score=c(1,0,1,0,0,0,0,1,1))
#' print(dropPerfectScores(dat))
## `trainref.` names a 0/1 column marking training rows; when given, the means
## that decide what is dropped are taken over training rows only, and every
## row (held-out ones too) of a dropped person or item goes. Until October
## 2026 the means ran over all rows, so held-out responses decided who was
## dropped: a person correct on every training response was kept or dropped
## according to their held-out answers. A person or item with no training
## rows has no mean and is kept (a whole-person holdout is predicted from the
## prior).
## The means are taken on plain vectors and a row mask, and the caller's table
## is only ever subset, never written to. Until November 2026 the working
## columns were added to it by reference before the first subset, so a direct
## caller got `__bigIRT_counts__`, itemMean and personMean left behind in its
## own table.
dropPerfectScores <- function(dat,scoreref.='score',itemref.='Item',idref.='id',tol.=.001,trainref.=NULL){
  if(!'data.table' %in% class(dat)) stop('Not a data.table!')
  train <- if(!is.null(trainref.) && trainref. %in% names(dat)) as.logical(dat[[trainref.]]) else rep(TRUE, nrow(dat))
  s <- as.numeric(dat[[scoreref.]])
  item <- match(dat[[itemref.]], unique(dat[[itemref.]]))
  id <- match(dat[[idref.]], unique(dat[[idref.]]))
  extreme <- function(m) !is.na(m) & (abs(m - .5) + tol.) >= .5
  ## Mean training score of each group over the rows still kept; NA for a
  ## group with no such rows (and, as before, for one with a missing score).
  group_mean <- function(g, keep){
    w <- keep & train
    tot <- n <- numeric(max(g, 0L))
    if(any(w)){
      agg <- rowsum(cbind(s[w], 1), g[w])
      at <- as.integer(rownames(agg))
      tot[at] <- agg[, 1]; n[at] <- agg[, 2]
    }
    ifelse(n > 0, tot / pmax(n, 1), NA_real_)
  }

  keep <- rep(TRUE, length(s))
  repeat{
    dropping <- FALSE
    bad <- keep & extreme(group_mean(item, keep))[item]
    if(any(bad)){
      warning('Dropping items with all 0 or 1',immediate. = TRUE)
      keep[bad] <- FALSE; dropping <- TRUE
    }
    bad <- keep & extreme(group_mean(id, keep))[id]
    if(any(bad)){
      warning('Dropping subjects with all 0 or 1',immediate. = TRUE)
      keep[bad] <- FALSE; dropping <- TRUE
    }
    if(!dropping) break
  }
  if(all(keep)) dat else dat[keep]
}
