## The four item-parameter blocks, and what each is called where.
##
## Each block -- A loadings, B intercepts, C lower and D upper asymptotes --
## keeps its raw parameters, the prior's mean and its covariate coefficients
## in the state (`pars`, `mean`, `beta`), and in the prepared data the prior
## SD (`sd`), the centre of the prior mean's hyperprior (`centre`), the
## hyperprior's SD (`meansd`) and whether that mean is fixed (`fixed`). The
## names grew one block at a time and follow no single pattern -- the prior SD
## is BSDx for B but invspASD for A, the hyperprior SD AMeanSD for A but
## logitCMeanSD for C -- and nine places once spelled the table out for
## themselves. Code that treats the blocks alike reads it from here.
##
## The order is the one the item prior sums in, so a loop over it adds the
## same numbers in the same order the written-out code did.
bigIRT_item_blocks <- list(
  A = c(pars = "invspApars", mean = "invspAMean", beta = "invspAbeta",
        sd = "invspASD", centre = "invspAMeandat", meansd = "AMeanSD", fixed = "fixedAMean"),
  B = c(pars = "Bpars", mean = "BMean", beta = "Bbeta",
        sd = "BSDx", centre = "BMeandat", meansd = "BMeanSD", fixed = "fixedBMean"),
  C = c(pars = "logitCpars", mean = "logitCMean", beta = "logitCbeta",
        sd = "logitCSD", centre = "logitCMeandat", meansd = "logitCMeanSD", fixed = "fixedCMean"),
  D = c(pars = "logitDpars", mean = "logitDMean", beta = "logitDbeta",
        sd = "logitDSD", centre = "logitDMeandat", meansd = "logitDMeanSD", fixed = "fixedDMean"))

## One field of the given blocks, named by block:
## bigIRT_block_field("sd") is c(A = "invspASD", B = "BSDx", C = ..., D = ...).
bigIRT_block_field <- function(field, blocks = names(bigIRT_item_blocks))
  vapply(bigIRT_item_blocks[blocks], function(b) b[[field]], character(1))

## The first value of a prepared-data field for each block, named by block.
bigIRT_block_value <- function(sdat, field, blocks = names(bigIRT_item_blocks))
  vapply(bigIRT_block_field(field, blocks), function(f) as.numeric(sdat[[f]])[1], numeric(1))
