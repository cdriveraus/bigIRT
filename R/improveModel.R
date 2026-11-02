## improveModel(): refit the changes modificationTests() (R/modify.R) finds
## promising, keeping each only if the held-out persons' marginal likelihood
## improves; with its checkpointing.

#' Improve a model by score tests and held-out likelihood
#'
#' Starting from a base model, repeatedly tests candidate changes at the
#' current fit ([modificationTests()]), refits the promising ones, and keeps
#' a change only if it improves the marginal likelihood of persons held out of
#' the fit entirely ([heldoutLogLik()]). Changes come in four kinds, each
#' refitted as a batch: covariates of ability (indicators, or a 3-df natural
#' spline), DIF on item intercepts or slopes for the flagged items along
#' person or response covariates, freed lower or upper asymptotes for the
#' flagged items, and group dimensions for item sets with local dependence
#' (each set's items load on a dimension of its own, uncorrelated with the
#' rest). A candidate must be significant after Benjamini-Hochberg within its
#' kind and large enough to matter (`minEffect` change in the probability of
#' a correct answer for DIF, `minAsymptote` for an asymptote, `minGroupSD` for
#' a group dimension's SD on the logit scale); a batch must raise the held-out
#' log-likelihood by at least `minGain`.
#'
#' Within a round the kinds are taken in turn (`order`), the more general
#' first: ability, then dimensions, then asymptotes, then DIF (with the
#' impact of DIF covariates just before it). Each kind is screened and judged
#' at the model as it stands after the batches kept before it. So DIF is
#' judged with the dimensions in, where a group difference specific to one
#' subdomain can be the covariate's effect on that dimension rather than DIF
#' on its items (in one dimension it looks exactly like DIF, and was kept as
#' such in 90 to 100 per cent of simulated runs with none). An unmodelled
#' asymptote likewise looks like DIF between groups of different ability. A
#' covariate's effect on ability is in the model before DIF along it is
#' judged (DIF absorbs impact otherwise). Each kind is screened when its turn
#' comes, for itself alone.
#'
#' * DIF along each covariate (and parameter) is a batch of its own, the
#'   strongest first, so each covariate's DIF has to earn its place.
#' * With `difImpact`, a DIF covariate whose effect on ability the model lacks
#'   in any form (judged by the span of the ability predictors) first gets it,
#'   as a batch of its own; a response covariate's within-person effect
#'   included.
#' * With `asymptotePooled`, the screened asymptotes have an alternative: the
#'   asymptote free on every item, pooled by its prior.
#' * Group dimensions go in one per round, the strongest first. With
#'   `partitions`, an item-set column that covers every item (a partition,
#'   such as subdomains) is offered as an alternative: its levels as
#'   correlated ability dimensions.
#' * With `commonEffects`, a dimension is judged on the dependence it
#'   explains, not on group differences: the ability predictors keep one
#'   effect common to a partition's dimensions and have none on a group
#'   dimension. Freed by dimension, a covariate's effects would let a
#'   dimension take in DIF on a few of its items. In the DIF stage each DIF
#'   covariate's effect on ability is then also screened for differing by
#'   dimension (DIF on all of a dimension's items at once), by a score test
#'   of its own: a dimension's abilities take up most of such a gap, so the
#'   item DIF screens barely see it. Where a covariate has both, the two are
#'   alternatives; the next round screens both again. A covariate's effect is
#'   carried by the predictor of that name, the terms added for it here, and
#'   any `abilityTerms` names for it.
#'
#' Of alternatives that pass the gate, the one with fewer terms is kept,
#' unless a larger one beats it on the held-out persons by the gate itself
#' (`minGain`, `minZ`, the larger against the smaller). Chosen by the larger
#' gain alone, near ties went to noise: DIF on all of a subdomain's items
#' beat the subdomain's own effect, 20 terms against 2, by under 3 nats out
#' of about 100. The comparison is in `path` (`vs_smaller_gain`,
#' `vs_smaller_z`).
#'
#' The next round screens the result, for the kinds whose verdict could have
#' changed: a kind is tried again only if it was kept, or a kind after it
#' was, in the round before (a kind rejected in a round was already judged
#' against every batch kept before it). The final model is refitted on all
#' persons.
#'
#' Selection uses the data, so the final model's estimates and standard
#' errors are conditional on it: the held-out gain is the honest measure of
#' what the changes are worth, not the in-sample fit.
#'
#' On large data a run takes hours, so with `checkpoint` a directory keeps
#' each completed step (the base fit, each round's screens, each batch's
#' result and the fits kept) and a rerun resumes from them. A step is reused
#' only when the data size, holdout, settings and model specification it was
#' made under are identical; anything else is recomputed. Only completed steps
#' are written. Fits are kept uncompressed and can be gigabytes.
#'
#' @param dat Long data, one row per response.
#' @param score,id,item,scale,pl As for [fitIRT()]; the base model.
#' @param personPreds Person predictors in the base model's ability
#'   regression.
#' @param personCovariates,responseCovariates,itemSets,dif,difCovariates,asymptotes
#'   What to test; see [modificationTests()].
#' @param holdout Share of persons held out to judge changes.
#' @param alpha FDR level for candidates.
#' @param minEffect,minAsymptote,minGroupSD Smallest changes worth adding.
#' @param minZ,minGain A batch is kept when the held-out persons' log-
#'   likelihood rises, compared person by person: by at least `minGain` nats
#'   in total and by at least `minZ` standard errors of the per-person
#'   differences (default the one-sided 5 per cent point). In simulation (50
#'   replications per truth) this found 80 per cent of DIF items and the
#'   testlet in 88 to 94 per cent of runs, where z = 2 found 70 and 72 to 84,
#'   and with no true change it added nothing at either.
#' @param nsimDim Simulations for the null of the exploratory dimensions (0
#'   turns them off); see [modificationTests()].
#' @param maxRounds,maxGroups Limits on rounds and on group dimensions. Group
#'   dimensions are added one per round, the strongest set first, so two
#'   dimensions need two rounds: until a real dimension is modelled, other sets
#'   look dependent too.
#' @param seed For the holdout split.
#' @param cores Threads.
#' @param verbose Print progress.
#' @param fitArgs Further [fitIRT()] arguments (default `irtControl(refine = "agq")`).
#'   Leave `dropPerfectScores` at its default (FALSE): dropping all-correct
#'   persons biases the upper-asymptote screen (null size 15 per cent on a
#'   simulated adaptive bank, against 5 with them kept).
#' @param checkpoint A directory to keep completed steps in, so that an
#'   interrupted run resumes; `NULL` (default) keeps nothing.
#' @param checkpointCompress Logical. Write checkpoint steps gzip-compressed:
#'   a large fit shrinks about sevenfold, at a few minutes a write, which
#'   suits a disk shared with other work. Default `FALSE`, for speed.
#' @param difImpact,asymptotePooled,partitions Offer the impact of DIF
#'   covariates, pooled asymptotes and partitions into correlated dimensions
#'   (see Details).
#' @param order The kinds in the order they are screened and judged within a
#'   round: each of "ability", "dimensions", "asymptotes" and "dif" once
#'   (default in that order, the more general first; see Details).
#' @param commonEffects Judge dimensions with the ability predictors'
#'   effects common to them, and offer each DIF covariate's effect by
#'   dimension as an alternative to its item DIF (see Details). `FALSE`
#'   gives every dimension its own effects as soon as it is added.
#' @param abilityTerms A named list: for a covariate, the `personPreds` that
#'   carry its effect on ability under other names (an age covariate entering
#'   as a person mean and a deviation, say), freed with it by dimension.
#' @param combineBydim Where a covariate's effect by dimension and its item
#'   DIF both pass their screens, offer a third alternative besides the two:
#'   the effect by dimension together with item DIF screened again at the
#'   model that has the effect. Item DIF flagged against a common effect
#'   covers a dimension's items wholesale where the gap differs by
#'   dimension, so without this a gap specific to one dimension with true
#'   DIF inside it can be described only as one or the other: on simulated
#'   data the item DIF won, took in the gap on many of the dimension's items,
#'   and the next round could not undo it.
#' @param gateCluster Optional: a column of `dat`, constant within person,
#'   naming the cluster each person belongs to (a school, say). The gate's z
#'   (and the comparison between alternatives) then uses a cluster-robust
#'   (CR1) standard error of the summed per-person gain, for held-out persons
#'   who are not independent. With every person their own cluster it equals
#'   the default.
#' @return A `bigIRT_improved` object: `fit` (final model, all persons),
#'   `spec` (the terms added), `path` (each batch tried: round, kind, terms,
#'   held-out log-likelihood before and after, gain and its z, accepted,
#'   seconds to fit and evaluate, for a larger alternative its gain and z
#'   over the smaller, the batch fit's warnings, such as a fit that stopped
#'   on unresolved person modes, and the training log-likelihood and free
#'   parameters before and after, `train_loglik_before`,
#'   `train_loglik_after`, `df_before`, `df_after`, `train_persons`: what a
#'   likelihood ratio, AIC or BIC would judge the batch by; the free
#'   parameters leave out item-specific coefficients whose covariate is zero
#'   on all of the item's training responses), `screens` (each kind's tests, from the
#'   screen it was last judged on), `screens_all` (every screen made, named by
#'   step: a round's first screen `round1_screens`, then
#'   `round1_screens-<kind>`), `base_fit` (the base model on the training persons),
#'   `holdout_persons`, `timing` (seconds: base fit, each screen, final fit),
#'   `base` (the settings a specification is built under: to refit `spec`
#'   elsewhere, pass this rather than rebuilding it), `fit_warnings` (the
#'   base and final fits' warnings).
#' @seealso [modificationTests()], [heldoutLogLik()]
#' @export
improveModel <- function(dat, score = "score", id = "id", item = "Item", scale = "Scale", pl = 2L,
  personPreds = character(), personCovariates = character(), responseCovariates = character(),
  itemSets = character(), dif = c("B", "A"), difCovariates = NULL, asymptotes = c("lower", "upper"),
  holdout = 0.2, alpha = 0.05, minEffect = 0.03, minAsymptote = 0.05, minGroupSD = 0.3,
  minZ = stats::qnorm(.95), minGain = 0, nsimDim = 19L, maxRounds = 3L, maxGroups = 2L, seed = 1L, cores = 1L,
  verbose = TRUE, fitArgs = list(control = irtControl(refine = "agq")), checkpoint = NULL,
  checkpointCompress = FALSE,
  difImpact = TRUE, asymptotePooled = TRUE, partitions = TRUE,
  order = c("ability", "dimensions", "asymptotes", "dif"), commonEffects = TRUE, abilityTerms = list(),
  combineBydim = TRUE, gateCluster = NULL){
  bigIRT_check_options()
  kinds_all <- c("ability", "dimensions", "asymptotes", "dif")
  order <- match.arg(order, kinds_all, several.ok = TRUE)
  if(length(order) != length(kinds_all) || anyDuplicated(order))
    stop("order must name each of 'ability', 'dimensions', 'asymptotes' and 'dif' once.", call. = FALSE)
  if(length(abilityTerms) && (!is.list(abilityTerms) || is.null(names(abilityTerms)) || any(names(abilityTerms) == "")))
    stop("abilityTerms must be a named list: covariate = the ability predictors that carry its effect.", call. = FALSE)
  if(length(bad <- setdiff(unlist(abilityTerms), personPreds)))
    stop("abilityTerms names predictors not in personPreds: ", paste(bad, collapse = ", "), call. = FALSE)
  dat <- data.table::as.data.table(dat)
  if(!scale %in% names(dat)) { dat <- data.table::copy(dat); data.table::set(dat, j = scale, value = 1L) }
  ## Every covariate a batch can put into fitIRT has to be complete: fitIRT
  ## refuses missing values, the screens drop them, and the bases carried
  ## them as NA, so a screen could flag items for a covariate whose batch then
  ## could not be built (the error escaped mid-run, from qr()). Say so first.
  covs <- intersect(unique(c(personPreds, personCovariates, responseCovariates, difCovariates)), names(dat))
  na_n <- vapply(covs, function(v) sum(is.na(dat[[v]])), numeric(1))
  if(any(na_n > 0))
    stop("improveModel needs complete covariates; missing values in ",
      paste(sprintf("%s (%d rows)", covs[na_n > 0], na_n[na_n > 0]), collapse = ", "),
      ". Impute them or drop those rows first.", call. = FALSE)
  persons <- unique(dat[[id]])
  ## The gate's clusters, by person (gateCluster), if any.
  clus <- NULL
  if(!is.null(gateCluster)){
    if(!gateCluster %in% names(dat)) stop("gateCluster names no column of dat.", call. = FALSE)
    cl <- dat[, list(n = data.table::uniqueN(get(gateCluster)), c = get(gateCluster)[1]), by = c(id)]
    if(any(cl$n != 1L) || anyNA(cl$c)) stop("gateCluster must be one non-missing value per person.", call. = FALSE)
    clus <- stats::setNames(as.character(cl$c), as.character(cl[[id]]))
  }
  ho <- local({ bigIRT_local_seed(seed)
    sample(persons, round(holdout * length(persons))) })
  train <- which(!dat[[id]] %in% ho)
  ## (modifyList merges the two control lists: irtControl() keeps only what is set.)
  fa <- utils::modifyList(list(cores = cores, verbose = 0, control = irtControl(certify = FALSE)), fitArgs)
  base <- list(score = score, id = id, item = item, scale = scale, pl = as.integer(pl), fitArgs = fa,
    commonEffects = isTRUE(commonEffects), abilityTerms = abilityTerms)
  ## A batch is the current model with terms added, so it starts from the
  ## current model's estimates (`start`): it begins at the model it extends
  ## and can only climb, in far fewer evaluations. (On Mindsteps one batch, a
  ## 3-D 4PL with four DIF terms added, came back 16,551 held-out nats worse
  ## than the model it extended, in a run at its memory limit; refitted alone
  ## from the priors it was 2.7 nats worse. The cause was not established; a
  ## nested batch that starts where the current model ends cannot do that.)
  fit_spec <- function(spec, rows, start = NULL){
    a <- bigIRT_modify_build(dat, spec, base)
    if(!is.null(rows)) a$trainingRows <- rows
    if(!is.null(start)) a$startFrom <- start
    ## A fit's warnings are kept (attribute fit_warnings; the batch's row of
    ## `path`), not dropped. Suppressed, a fit that stopped short -- on
    ## unresolved person modes, say, which on simulated data left fits up to
    ## 33,000 nats below a normal one -- looked exactly like a batch that did
    ## not help.
    w <- character()
    f <- withCallingHandlers(do.call(fitIRT, a), warning = function(x){
      w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning")
    })
    attr(f, "fit_warnings") <- unique(w)
    f
  }
  fit_warns <- function(f) if(is.null(f)) character() else attr(f, "fit_warnings") %||% character()
  say <- function(...) if(isTRUE(verbose)) message(sprintf(...))
  ## What a cached step must match to be reused. Threads and printing do not
  ## change results, so they are left out.
  fp <- list(n = nrow(dat), cols = names(dat), holdout = sort(as.character(ho)),
    base = base[c("score", "id", "item", "scale", "pl", "commonEffects", "abilityTerms")],
    fitArgs = base$fitArgs[setdiff(names(base$fitArgs), c("cores", "verbose"))],
    tests = list(personCovariates, responseCovariates, itemSets, dif, difCovariates, asymptotes, alpha, minEffect,
      minAsymptote, minGroupSD, minZ, minGain, nsimDim, maxGroups, difImpact, asymptotePooled, partitions,
      order))
  ## The data's content and the build of bigIRT that made each step. Until
  ## November 2026 only the row count and column names were recorded, so
  ## re-cleaned data of the same shape, or a fixed package, silently reused
  ## steps made from something else -- results assembled from two versions.
  fp$data <- bigIRT_modify_data_digest(dat, c(score, id, item, scale,
    personPreds, personCovariates, responseCovariates, difCovariates, gateCluster))
  fp$build <- bigIRT_build_id()
  ## (Only when set: a checkpoint made without them stays valid.)
  if(isTRUE(combineBydim)) fp$combineBydim <- TRUE
  if(!is.null(gateCluster)) fp$gateCluster <- gateCluster
  ## Each fit's training log-likelihood and parameter count (from the fit).
  train_ll <- function(f) if(!is.null(f)) tryCatch(bigIRT_modify_train_loglik(f), error = function(e) NULL) else NULL
  step <- bigIRT_modify_checkpoint(checkpoint, fp, compress = checkpointCompress)
  secs <- function(t0) proc.time()[[3]] - t0
  timing <- list()
  spec <- list(personPreds = personPreds, abil = list(), impact = character(), dif = list(), lower = character(),
    upper = character(), pooled = character(), groups = list(), partition = character(), bydim = character())
  base_spec <- spec
  b <- step("base", spec, function(){
    t0 <- proc.time()[[3]]; f <- fit_spec(spec, train)
    list(fit = f, h = heldoutLogLik(f, cores = cores), tl = train_ll(f), seconds = secs(t0), warnings = fit_warns(f))
  })
  cur <- b$fit; cur_ho <- b$h; cur_tl <- b$tl; timing$base <- b$seconds; b_warnings <- b$warnings %||% character()
  ## With a checkpoint the base fit is read back at the end rather than held
  ## through the rounds: on large data each fit is many GB, and a refit holds
  ## the current fit and the new one besides.
  base_fit <- if(is.null(checkpoint)) cur else NULL
  rm(b)
  say("base model: held-out log-likelihood %.1f", cur_ho$loglik)
  path <- list()
  ## The kinds, in the order they are screened and judged within a round
  ## (`order`; "dif" brings its impact stage with it). A kind rejected in a
  ## round already met every batch kept before it, so it is tried again only
  ## if it was kept or a kind after it was (otherwise nothing that could
  ## change its verdict changed, and a retry would only refit the same
  ## candidates).
  kinds <- unname(c(ability = "ability", dimensions = "groups", asymptotes = "asymptotes", dif = "dif")[order])
  live <- kinds
  ## The accepted step whose stored fit is the current model's (none while
  ## the base is current: the base fit is returned and kept).
  holder <- NULL
  ## The current model's fit when it is needed (a screen, a batch's start,
  ## the final refit). A resumed run whose choice between alternatives now
  ## falls the other way has no fit for the chosen one in the checkpoint;
  ## it is refitted here, once, and stored under its step.
  ensure_cur <- function(){
    if(is.null(cur)){
      say("refitting the current model: its fit is not in the checkpoint")
      cur <<- fit_spec(spec, train)
      if(!is.null(checkpoint) && !is.null(holder)){
        v <- holder$tr; v$fit <- cur
        bigIRT_modify_store(checkpoint, holder$name, fp, holder$s, v, compress = checkpointCompress)
      }
    }
    cur
  }
  ## The screen each kind was last judged on (returned as `screens`) and every
  ## screen made (`screens_all`).
  judged_on <- list(); screens_all <- list()
  ## Whether the model has dimensions whose covariate effects are shared
  ## (commonEffects), so that an effect by dimension can be screened.
  multi_dims <- function(s) isTRUE(base$commonEffects) && (length(s$partition) > 0L || length(s$groups) > 0L)
  ## The screen of one kind, at the model as it stands when its turn comes.
  ## A screen made before a batch was kept no longer describes the model, so
  ## each kind is screened at the model it will be judged against. (Screened
  ## once per round, at the round's start, DIF was judged against a
  ## one-dimensional model whose subdomain dimensions came later in the round.
  ## A group gap specific to one subdomain then looks like DIF on that
  ## subdomain's items: on a simulated bank with no DIF it was kept in 90 to
  ## 100 per cent of runs, and on Mindsteps it moved the gender and
  ## first-language gaps by up to 0.14 years of growth.) Each kind is screened
  ## alone: screened ahead, while nothing was yet kept, a later kind's tests
  ## were wasted whenever a batch before it was kept, and a DIF screen takes
  ## hours on Mindsteps (it also warned about anchors for a screen that was
  ## never used).
  screen_at <- function(left, name){
    more_groups <- "groups" %in% left && !length(spec$partition) && length(spec$groups) < maxGroups
    sr <- step(name, spec, function(){
      t0 <- proc.time()[[3]]
      a_cur <- bigIRT_modify_build(dat, spec, base)
      ## With dimensions whose covariate effects are shared (commonEffects),
      ## the DIF screen also tests each DIF covariate's effect by dimension.
      bdt <- list()
      if("dif" %in% left && multi_dims(spec)){
        dcovs <- setdiff(if(is.null(difCovariates)) c(personCovariates, responseCovariates) else difCovariates, spec$bydim)
        bdt <- Filter(length, stats::setNames(lapply(dcovs, bigIRT_modify_cov_terms, pp = a_cur$personPreds,
          abilityTerms = base$abilityTerms), dcovs))
      }
      s <- modificationTests(ensure_cur(), a_cur$dat, personCovariates = personCovariates,
        responseCovariates = responseCovariates, itemSets = if(more_groups) itemSets else character(),
        dif = if("dif" %in% left) dif else character(), difCovariates = difCovariates,
        asymptotes = if("asymptotes" %in% left) asymptotes else character(),
        exploratory = more_groups && nsimDim > 0L, nsimDim = nsimDim,
        cores = cores, byDimension = bdt)
      list(screens = s, seconds = secs(t0))
    })
    timing[[name]] <<- sr$seconds
    s <- sr$screens; attr(s, "more_groups") <- more_groups
    screens_all[[name]] <<- s
    s
  }
  ## The batches one kind offers, from its screen: one stage per batch, or a
  ## choice between alternative batches of the kind.
  stages_for <- function(kind, screens){
    stages <- list()
    stage <- function(kind, ...) list(kind = kind, alts = list(...))
    alt <- function(label, apply, terms) list(label = label, apply = apply, terms = terms)
    if(kind == "ability"){
      ab <- screens$ability
      covs_in <- vapply(spec$abil, function(a) a$covariate, "")
      pc_left <- setdiff(personCovariates, c(covs_in, personPreds))
      if(!is.null(ab) && nrow(ab)){
        ab <- ab[covariate %in% pc_left & p_fdr < alpha]
        if(nrow(ab)) local({
          ## (local: each batch's function must keep its own terms, not a loop
          ## variable that later candidates overwrite.)
          xa <- lapply(seq_len(nrow(ab)), function(k) list(covariate = ab$covariate[k], kind = ab$kind[k]))
          stages[[length(stages) + 1L]] <<- stage("ability", alt("ability", function(s){ s$abil <- c(s$abil, xa); s }, length(xa)))
        })
      }
    }
    if(kind == "dif"){
      di <- screens$dif
      dif_groups <- list()
      if(!is.null(di) && nrow(di)){
        di <- di[!is.na(p_fdr) & p_fdr < alpha & !is.na(dP_abs) & dP_abs >= minEffect]
        done <- data.table::rbindlist(lapply(spec$dif, function(t) data.table::data.table(covariate = t$covariate,
          parameter = t$parameter, item = t$items)))
        if(nrow(done)) di <- di[!done, on = c("covariate", "parameter", "item")]
        ## DIF along each covariate (and parameter) is its own batch, the
        ## strongest first, so each covariate's DIF has to earn its place.
        if(nrow(di)) dif_groups <- lapply(split(di, by = c("covariate", "parameter"), keep.by = TRUE), function(x)
          list(covariate = x$covariate[1], parameter = x$parameter[1], kind = x$kind[1], items = x$item,
            strength = sum(x$LM, na.rm = TRUE)))
        dif_groups <- dif_groups[order(-vapply(dif_groups, `[[`, 0, "strength"))]
      }
      ## A DIF covariate whose effect on ability the model lacks (in any form)
      ## gets it first, as a batch of its own: DIF along it would otherwise
      ## absorb impact, and judged together the two could not be told apart.
      ## What is missing is judged against the model as it stands when the
      ## stage is reached: a batch before it may have added the covariate
      ## already.
      if(isTRUE(difImpact) && length(dif_groups)){
        dif_covs <- unique(vapply(dif_groups, `[[`, "", "covariate"))
        need_for <- function(s){
          cand <- setdiff(dif_covs, s$impact)
          if(!length(cand)) return(character())
          a <- bigIRT_modify_build(dat, s, base)
          Filter(function(v){
            z <- a$dat[[v]]
            B <- bigIRT_modify_basis(z, if(is.character(z) || is.factor(z) || is.logical(z) ||
              length(unique(stats::na.omit(z))) <= 4L) "factor" else "linear", NULL)
            length(bigIRT_modify_unspanned(a$dat, a$personPreds, B)) > 0L
          }, cand)
        }
        if(length(need_for(spec))) stages[[length(stages) + 1L]] <- stage("impact",
          alt("impact", function(s){ s$impact <- union(s$impact, need_for(s)); s },
            function(s) length(need_for(s))))
      }
      ## With dimensions in the model and the covariates' effects common to
      ## them (commonEffects), a covariate's effect on ability may differ by
      ## dimension: DIF in a broad sense, on all of a dimension's items at
      ## once. It has a screen of its own (bigIRT_modify_bydim_tests), since
      ## a dimension's abilities take up most of such a gap and item DIF
      ## screens barely see it. Where the covariate also has item DIF, the
      ## two are alternatives, judged against each other, and the better that
      ## passes the gate is kept; the next round screens both again at the
      ## new model. (Judged after dimensions with free effects instead, a
      ## dimension took in DIF on a few of its items: recall of true DIF fell
      ## from 66 to 34 per cent on a simulated bank.) Effects by dimension
      ## without item DIF are offered first, as the more general change.
      bd <- screens$bydim
      bd_ok <- if(multi_dims(spec) && !is.null(bd) && nrow(bd)) bd[!is.na(p_fdr) & p_fdr < alpha & !covariate %in% spec$bydim] else NULL
      bydim_alt <- function(v){
        nd <- if(length(spec$partition)) data.table::uniqueN(dat[[spec$partition]]) - 1L else length(spec$groups)
        alt(paste("bydim", make.names(v), sep = "-"), function(s){ s$bydim <- union(s$bydim, v); s },
          nd * bd_ok$terms[match(v, bd_ok$covariate)])
      }
      dif_covs <- unique(vapply(dif_groups, `[[`, "", "covariate"))
      if(!is.null(bd_ok)) for(v in bd_ok[order(-LM)][!covariate %in% dif_covs, covariate]) local({ vv <- v
        stages[[length(stages) + 1L]] <<- stage("dif", bydim_alt(vv))
      })
      offered <- character()
      for(x in dif_groups) local({ xx <- x[c("covariate", "parameter", "kind", "items")]
        alts <- list(alt(paste("dif", make.names(xx$covariate), xx$parameter, sep = "-"),
          function(s){ s$dif <- bigIRT_modify_merge_dif(c(s$dif, list(xx))); s }, length(xx$items)))
        if(!is.null(bd_ok) && xx$covariate %in% bd_ok$covariate && !xx$covariate %in% offered){
          b_alt <- bydim_alt(xx$covariate); offered <<- c(offered, xx$covariate)
          if(isTRUE(combineBydim)){
            ## A third alternative: the effect by dimension AND item DIF,
            ## screened again at the model that has the effect (the DIF the
            ## current screen flags is measured against a common effect, so
            ## where the gap differs by dimension it covers the dimension's
            ## items wholesale). Without it, a gap specific to one subdomain
            ## with true DIF inside it had to be either one or the other: on
            ## simulated data the item DIF won, took in the gap on half the
            ## subdomain's items, and could not be undone by the next round
            ## (false DIF on 9 to 11 items a run). The effect by dimension is
            ## tried first and keeps its fit, which the combination is
            ## screened at and starts from; then the combination; then item
            ## DIF alone.
            b_alt$keep_fit <- TRUE
            combo <- list(label = paste0(b_alt$label, "+dif"), terms = NA_integer_,
              combo = list(after = b_alt$label, base_terms = b_alt$terms, covariate = xx$covariate,
                parameter = xx$parameter, kind = xx$kind))
            alts <- c(list(b_alt, combo), alts)
          } else alts <- c(alts, list(b_alt))
        }
        stages[[length(stages) + 1L]] <<- do.call(stage, c(list("dif"), alts))
      })
    }
    if(kind == "asymptotes"){
      as <- screens$asymptotes
      as_alts <- list()
      if(!is.null(as) && nrow(as) && length(setdiff(asymptotes, spec$pooled))){
        as <- as[p_fdr < alpha & estimate >= minAsymptote]
        if(nrow(as)){
          lo <- as[side == "lower", item]; up <- as[side == "upper", item]
          as_alts[[1]] <- alt("asymptotes", function(s){ s$lower <- union(s$lower, lo); s$upper <- union(s$upper, up); s },
            length(lo) + length(up))
        }
        ## The alternative: the asymptote free on EVERY item, pooled by the
        ## asymptote priors. Where slips or guesses are many, small and each
        ## barely identified, screening finds only the large ones (on Mindsteps
        ## a 4PL everywhere beat the screened selection by 431 held-out nats).
        sa <- screens$asymptotes
        sides <- setdiff(intersect(asymptotes, unique(sa[!is.na(p_fdr) & p_fdr < alpha, side])), spec$pooled)
        if(isTRUE(asymptotePooled) && length(sides))
          as_alts[[length(as_alts) + 1L]] <- alt(paste0("asymptotes-pooled-", paste(sides, collapse = "-")),
            function(s){ s$pooled <- union(s$pooled, sides); s }, length(unique(screens$asymptotes$item)) * length(sides))
      }
      if(length(as_alts)) stages[[length(stages) + 1L]] <- do.call(stage, c(list("asymptotes"), as_alts))
    }
    if(kind == "groups"){
      gr <- screens$groups
      gr_alts <- list()
      if(isTRUE(attr(screens, "more_groups")) && !is.null(gr) && nrow(gr)){
        ## One group dimension per round, the strongest first. Until a real
        ## dimension is modelled the general ability leans towards its items,
        ## and the other items share the leftover covariance: tried together
        ## with a real testlet, a 15-item set with no structure of its own rode
        ## in with it in 10 per cent of simulated runs. The next round re-screens
        ## with the first dimension in the model.
        keep <- bigIRT_modify_pick_groups(gr, attr(gr, "sets"), unlist(lapply(spec$groups, `[[`, "items")),
          min(1L, maxGroups - length(spec$groups)), alpha, minGroupSD)
        if(length(keep)) gr_alts[[1]] <- alt("groups", function(s){ s$groups <- c(s$groups, keep); s }, length(keep))
        ## The alternative when an item-set column covers every item (a
        ## partition, such as subdomains): its levels as correlated dimensions,
        ## which is what a partition calls for; group factors on a general
        ## ability can add at most maxGroups of its levels, orthogonally.
        if(isTRUE(partitions) && !length(spec$groups) && !length(spec$partition)){
          for(v in itemSets){
            lv <- unique(dat[, c(item, v), with = FALSE])
            if(anyNA(lv[[v]]) || data.table::uniqueN(lv[[v]]) < 2L || anyDuplicated(lv[[item]])) next
            gv <- gr[source == v]
            if(!nrow(gv) || !any(gv$p_fdr < alpha & sqrt(gv$tau2) >= minGroupSD, na.rm = TRUE)) next
            local({ vv <- v; nl <- data.table::uniqueN(lv[[v]])
              gr_alts[[length(gr_alts) + 1L]] <<- alt(paste0("partition-", make.names(vv)),
                function(s){ s$partition <- vv; s }, nl) })
          }
        }
      }
      if(length(gr_alts)) stages[[length(stages) + 1L]] <- do.call(stage, c(list("groups"), gr_alts))
    }
    stages
  }
  ## Whether a kind has anything to test against the model as it stands (a
  ## screen costs a pass over the data even when it has nothing to do).
  has_tests <- function(kind) switch(kind,
    ability = length(setdiff(personCovariates, c(vapply(spec$abil, function(a) a$covariate, ""), personPreds))) > 0L,
    groups = !length(spec$partition) && length(spec$groups) < maxGroups && (length(itemSets) > 0L || nsimDim > 0L),
    asymptotes = length(setdiff(asymptotes, spec$pooled)) > 0L,
    dif = length(dif) > 0L && length(if(is.null(difCovariates)) c(personCovariates, responseCovariates) else difCovariates) > 0L)
  for(round in seq_len(maxRounds)){
    ho_start <- cur_ho$loglik; kept <- character(); passed <- list(); tried <- FALSE
    first_screen <- TRUE
    for(ki in seq_along(kinds)){
      kind <- kinds[ki]
      if(!kind %in% live || !has_tests(kind)) next
      scr <- screen_at(kind, if(first_screen) sprintf("round%d_screens", round) else sprintf("round%d_screens-%s", round, kind))
      first_screen <- FALSE
      judged_on[[kind]] <- scr
      for(sg in stages_for(kind, scr)){
        tried <- TRUE
        ## Each alternative judged against the current model. Of those that
        ## pass the gate, the one with fewer terms is kept unless a larger one
        ## beats it by the gate as well (bigIRT_modify_prefer).
        best <- NULL
        ## Fits an alternative keeps for a later one of the same stage (the
        ## effect by dimension, for its combination with item DIF).
        stage_fits <- list()
        for(a in sg$alts){
          if(!is.null(a$combo)){
            ## Item DIF screened again at the model with the covariate's effect
            ## by dimension, and that model plus the items flagged there.
            pr <- stage_fits[[a$combo$after]]
            if(is.null(pr)){ say("round %d, %s: the effect by dimension has no fit to screen at", round, a$label); next }
            sname <- sprintf("round%d_%s-screen", round, a$label)
            rs <- step(sname, pr$s, function(){
              t0 <- proc.time()[[3]]
              a_b <- bigIRT_modify_build(dat, pr$s, base)
              sc <- tryCatch(suppressWarnings(modificationTests(pr$fit, a_b$dat, personCovariates = personCovariates,
                responseCovariates = responseCovariates, itemSets = character(), dif = a$combo$parameter,
                difCovariates = a$combo$covariate, asymptotes = character(), exploratory = FALSE, cores = cores)),
                error = function(e) NULL)
              d <- if(is.null(sc)) NULL else sc$dif
              items <- if(!is.null(d) && nrow(d)) as.character(d[!is.na(p_fdr) & p_fdr < alpha & !is.na(dP_abs) &
                dP_abs >= minEffect, item]) else character()
              list(items = items, seconds = secs(t0))
            })
            timing[[sname]] <- rs$seconds
            if(!length(rs$items)){ say("round %d, %s: screened at the effect by dimension, no item has DIF", round, a$label); next }
            local({ xx <- list(covariate = a$combo$covariate, parameter = a$combo$parameter, kind = a$combo$kind,
              items = rs$items); s_b <- pr$s
              a$apply <<- function(s0){ s <- s_b; s$dif <- bigIRT_modify_merge_dif(c(s$dif, list(xx))); s } })
            a$terms <- a$combo$base_terms + length(rs$items)
            a$start <- pr$fit
          }
          if(is.function(a$terms)) a$terms <- a$terms(spec)
          s <- a$apply(spec)
          ## Nothing left to add once the batches before it are in: no refit.
          if(identical(s, spec)){ say("round %d, %s: nothing left to add", round, a$label); next }
          tr <- step(sprintf("round%d_%s", round, a$label), s, function(){
            t0 <- proc.time()[[3]]
            ## A batch whose fit or held-out evaluation fails is rejected, and
            ## the reason kept: a failure is not evidence against the change.
            err <- NULL
            f <- tryCatch(fit_spec(s, train, start = if(!is.null(a$start)) a$start else ensure_cur()),
              error = function(e){ err <<- conditionMessage(e); NULL })
            h <- if(is.null(f)) NULL else tryCatch(heldoutLogLik(f, cores = cores),
              error = function(e){ err <<- paste("heldoutLogLik:", conditionMessage(e)); NULL })
            gm <- if(is.null(h)) list(gain = NA_real_, z = NA_real_) else bigIRT_modify_gain(cur_ho, h, clusters = clus)
            ok <- isTRUE(gm$gain >= minGain && gm$z >= minZ)
            ## Only a fit that passes is needed again, or one a later
            ## alternative starts from.
            list(fit = if(ok || isTRUE(a$keep_fit)) f else NULL, h = h, tl = train_ll(f), gain = gm$gain, z = gm$z, ok = ok,
              seconds = secs(t0), error = err, warnings = fit_warns(f))
          })
          if(isTRUE(a$keep_fit) && !is.null(tr$fit))
            stage_fits[[a$label]] <- list(fit = tr$fit, s = s, name = sprintf("round%d_%s", round, a$label), tr = tr)
          path[[length(path) + 1L]] <- data.table::data.table(round = round, kind = sg$kind, batch = a$label,
            terms = a$terms, heldout_before = cur_ho$loglik, heldout_after = if(is.null(tr$h)) NA_real_ else tr$h$loglik,
            gain = tr$gain, z = tr$z, accepted = FALSE, seconds = tr$seconds,
            error = if(is.null(tr$error)) NA_character_ else tr$error,
            vs_smaller_gain = NA_real_, vs_smaller_z = NA_real_,
            fit_warnings = if(length(tr$warnings)) paste(tr$warnings, collapse = " | ") else NA_character_)
          path[[length(path)]][, `:=`(
            train_loglik_before = cur_tl$loglik %||% NA_real_, train_loglik_after = tr$tl$loglik %||% NA_real_,
            df_before = cur_tl$df %||% NA_real_, df_after = tr$tl$df %||% NA_real_,
            train_persons = cur_tl$persons %||% NA_real_)]
          if(!is.null(tr$error)) say("round %d, %s: %d terms, failed (%s)", round, a$label, a$terms, tr$error)
          else say("round %d, %s: %d terms, held-out gain %.1f (z %.1f)%s", round, a$label, a$terms,
            tr$gain, tr$z, if(tr$ok) " (passes)" else "")
          if(length(tr$warnings)) say("  (the fit warned: %s)", paste(tr$warnings, collapse = " | "))
          if(tr$ok){
            ## Only the stage's best fit is held in memory; the others keep
            ## their verdicts.
            cand <- list(tr = tr, s = s, at = length(path), terms = a$terms)
            is_best <- is.null(best) || {
              pr <- bigIRT_modify_prefer(best, cand, minGain, minZ, clusters = clus)
              ## The comparison, recorded on the larger alternative's row.
              li <- if(isTRUE(all.equal(cand$terms, best$terms))) NA_integer_ else
                if(cand$terms > best$terms) cand$at else best$at
              if(!is.na(li)){ path[[li]]$vs_smaller_gain <- pr$gain; path[[li]]$vs_smaller_z <- pr$z }
              pr$cand
            }
            slim_tr <- tr; slim_tr$fit <- NULL
            passed[[length(passed) + 1L]] <- list(name = sprintf("round%d_%s", round, a$label), s = s,
              tr = if(is_best) tr else slim_tr)
            if(is_best){
              if(!is.null(best)) passed[[best$slot]]$tr$fit <- NULL
              best <- c(cand, list(slot = length(passed)))
            }
            cand <- NULL
          }
          tr <- NULL; gc(verbose = FALSE)
        }
        if(!is.null(best)){
          ## (On a resumed run the chosen alternative's fit may not be in the
          ## checkpoint, if it lost under the rule the run was made with:
          ## ensure_cur refits it when it is next needed.)
          spec <- best$s; cur <- best$tr$fit; cur_ho <- best$tr$h; cur_tl <- best$tr$tl; kept <- c(kept, sg$kind)
          path[[best$at]]$accepted <- TRUE
          ## Only the latest accepted fit is needed again (a resumed run takes
          ## its model from it), so the checkpoint keeps every other step's
          ## verdict but not its fit: the alternatives that passed and lost,
          ## and the fit this one supersedes. On Mindsteps each fit is 13 GB,
          ## and a round can accept a batch per DIF covariate.
          if(!is.null(checkpoint)){
            slim <- c(passed[-best$slot], if(!is.null(holder)) list(holder))
            for(x in slim){ v <- x$tr; v$fit <- NULL; bigIRT_modify_store(checkpoint, x$name, fp, x$s, v) }
          }
          holder <- passed[[best$slot]]
        }
        ## A fit kept for the combination and not chosen stays in the
        ## checkpoint only as a verdict, like any other step.
        if(!is.null(checkpoint) && length(stage_fits)){
          bn <- if(!is.null(best)) passed[[best$slot]]$name else ""
          for(x in stage_fits) if(!identical(x$name, bn)){ v <- x$tr; v$fit <- NULL; bigIRT_modify_store(checkpoint, x$name, fp, x$s, v) }
        }
        stage_fits <- NULL
        passed <- list()
      }
    }
    if(!tried){ say("round %d: nothing to add", round); break }
    if(!length(kept)) break
    say("round %d: held-out log-likelihood %.1f -> %.1f", round, ho_start, cur_ho$loglik)
    ## (An impact batch belongs to the DIF kind.)
    kk <- ifelse(kept == "impact", "dif", kept)
    last_kept <- max(match(kk, kinds))
    live <- kinds[kinds %in% kk | seq_along(kinds) < last_kept]
  }
  fin <- step("final", spec, function(){
    t0 <- proc.time()[[3]]; f <- fit_spec(spec, NULL, start = ensure_cur())
    list(fit = f, seconds = secs(t0), warnings = fit_warns(f))
  })
  timing$final <- fin$seconds
  rm(cur)
  if(is.null(base_fit)) base_fit <- step("base", base_spec, function() stop("the checkpoint lost the base step"))$fit
  ## Each kind's tests as it was last judged on them.
  screens <- list(ability = judged_on$ability$ability, dif = judged_on$dif$dif,
    asymptotes = judged_on$asymptotes$asymptotes, groups = judged_on$groups$groups,
    dimensions = judged_on$groups$dimensions, bydim = judged_on$dif$bydim)
  structure(list(fit = fin$fit, spec = spec, path = data.table::rbindlist(path, fill = TRUE), screens = screens,
    screens_all = screens_all, base_fit = base_fit, holdout_persons = ho, timing = unlist(timing), base = base,
    fit_warnings = list(base = b_warnings, final = fin$warnings %||% character())),
    class = "bigIRT_improved")
}

## Group dimensions to try: significant sets above the size floor that share
## no item with a group already in the model or with one picked before them,
## at most `slots` of them. Named sets (from item labels) come first, by z,
## then sets found from the scores alone: a labelled set was specified in
## advance and says what the dimension is, and the exploratory route is for
## structure the labels miss.
bigIRT_modify_pick_groups <- function(gr, sets, used, slots, alpha, minGroupSD){
  gr <- gr[p_fdr < alpha & sqrt(tau2) >= minGroupSD]
  gr <- gr[order(source == "eigen", -z)]
  keep <- list()
  for(k in seq_len(nrow(gr))){
    if(length(keep) >= slots) break
    its <- sets[[gr$set[k]]]
    if(any(its %in% c(used, unlist(lapply(keep, `[[`, "items"))))) next
    keep[[length(keep) + 1L]] <- list(name = gr$set[k], items = its)
  }
  keep
}

## A step runner for improveModel(): with no directory, runs the step; with
## one, returns the stored result when it was made under the same fingerprint
## and specification, else runs the step and stores the result. Only a step
## that completed without error is written, and it is written to a temporary
## name first so that an interrupted write cannot leave a truncated file
## behind.
## A content fingerprint of the columns a run uses: per column, position-
## weighted sums of the values (of the codes, for text and factors), so a
## changed, moved or missing value changes it. Not cryptographic; it only has
## to notice that the data are not the data the checkpoint was made from.
bigIRT_modify_data_digest <- function(dat, cols){
  cols <- intersect(unique(cols), names(dat))
  n <- nrow(dat)
  w <- (seq_len(n) %% 1009L) + 1
  wsum <- function(s) sum(s * ((seq_along(s) %% 1013L) + 1))
  out <- lapply(cols, function(v){
    x <- dat[[v]]
    if(is.factor(x)) x <- as.character(x)
    lab <- NULL
    if(is.character(x)){
      ## The labels themselves, not only which rows share one.
      u <- sort(unique(x[!is.na(x)]))
      lab <- c(length(u), wsum(utf8ToInt(enc2utf8(paste(u, collapse = "\001")))))
      x <- match(x, u)
    }
    x <- as.numeric(x)
    ok <- !is.na(x)
    signif(c(sum(ok), sum(x[ok]), sum(x[ok] * w[ok]), sum(x[ok]^2 * w[ok]), lab), 15)
  })
  names(out) <- cols
  out
}

## Which build of bigIRT is loaded: checksums of the installed R code and
## compiled library, or the version alone when they cannot be found (a
## development load_all()).
bigIRT_build_id <- function(){
  p <- find.package("bigIRT", quiet = TRUE)
  f <- c(file.path(p, "R", "bigIRT.rdb"),
    list.files(file.path(p, "libs"), pattern = "\\.(dll|so)$", recursive = TRUE, full.names = TRUE))
  f <- f[file.exists(f)]
  c(version = as.character(utils::packageVersion("bigIRT")),
    if(length(f)) unname(tools::md5sum(f)))
}

bigIRT_modify_checkpoint <- function(dir, fp, compress = FALSE){
  if(is.null(dir)) return(function(name, spec, run) run())
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  function(name, spec, run){
    f <- file.path(dir, paste0(name, ".rds"))
    if(file.exists(f)){
      x <- tryCatch(readRDS(f), error = function(e) NULL)
      if(!is.null(x) && identical(x$fp, fp) && identical(x$spec, spec)) return(x$value)
    }
    v <- run()
    ## A step that failed (it carries an error) is not stored, so a rerun
    ## tries it again rather than reusing the failure.
    if(!is.null(v$error)) return(v)
    bigIRT_modify_store(dir, name, fp, spec, v, compress = compress)
    v
  }
}

## Writes a checkpoint step, to a temporary name first so that an interrupted
## write cannot leave a truncated file behind.
bigIRT_modify_store <- function(dir, name, fp, spec, value, compress = FALSE){
  f <- file.path(dir, paste0(name, ".rds"))
  tmp <- paste0(f, ".part")
  ## Uncompressed by default, for speed (improveModel(checkpointCompress)).
  saveRDS(list(fp = fp, spec = spec, value = value), tmp, compress = isTRUE(compress))
  if(file.exists(f)) unlink(f)
  file.rename(tmp, f)
  invisible(f)
}

#' @export
print.bigIRT_improved <- function(x, ...){
  s <- x$spec
  cat("Model improved by score tests and held-out likelihood\n")
  cat(sprintf("  ability terms: %s\n", if(length(s$abil)) paste(vapply(s$abil, function(a) a$covariate, ""), collapse = ", ") else "none"))
  if(length(s$impact)) cat(sprintf("  impact of DIF covariates: %s\n", paste(s$impact, collapse = ", ")))
  cat(sprintf("  DIF terms: %d items (%s)\n", sum(lengths(lapply(s$dif, `[[`, "items"))),
    if(length(s$dif)) paste(unique(vapply(s$dif, function(t) paste0(t$covariate, ":", t$parameter), "")), collapse = ", ") else "none"))
  cat(sprintf("  lower asymptotes freed: %s; upper: %s\n",
    if("lower" %in% s$pooled) "all (pooled)" else length(s$lower), if("upper" %in% s$pooled) "all (pooled)" else length(s$upper)))
  if(length(s$partition)) cat(sprintf("  correlated dimensions: the levels of %s\n", s$partition))
  if(length(s$bydim)) cat(sprintf("  covariates with an effect of their own on each dimension: %s\n", paste(s$bydim, collapse = ", ")))
  cat(sprintf("  group dimensions: %s\n", if(length(s$groups)) paste(vapply(s$groups, `[[`, "", "name"), collapse = ", ") else "none"))
  if(nrow(x$path)) { cat("Batches tried:\n"); print(x$path) }
  invisible(x)
}
