## simIRT's personPars and its item-predictor merge at K > 1.
##
## personPars must carry every dimension. Taken from each person's first row
## of dat$Ability -- the ability on that row's own scale -- "Ability_1" would hold
## an arbitrary dimension and the rest would be missing, and the merge recipe
## in CLAUDE.md would compare it against the fit's Ability_1 without complaint. The
## legacy-mode item-predictor merge must keep every scale's responses; an
## inner join on Item = 1:Nitems would drop every response to scales 2..K.

test_that("personPars carries every dimension, in fitIRT's column names", {
  for(mirt in c(FALSE, TRUE)){
    set.seed(1102)
    s <- simIRT(Nsubs = 50, Nitems = 10, Nscales = 3, NitemsAnswered = 6, mirt = mirt)
    expect_identical(colnames(s$personPars), c("id", "Ability_1", "Ability_2", "Ability_3"))
    expect_equal(unname(as.matrix(s$personPars[, -1])), unname(as.matrix(s$Ability)))
    expect_equal(s$personPars$id, seq_len(50))
  }
  expect_identical(colnames(simIRT(Nsubs = 20, Nitems = 5)$personPars), c("id", "Ability"))
})

test_that("legacy item predictors keep every scale's responses", {
  set.seed(1103)
  ip <- matrix(rnorm(12), 12, 1)
  s <- simIRT(Nsubs = 40, Nitems = 12, Nscales = 2, NitemsAnswered = 5,
    itemPreds = ip, BitemPredEffects = matrix(.5, 1, 1))
  expect_equal(nrow(s$dat), 40L * 5L * 2L)
  expect_setequal(unique(s$dat$Scale), 1:2)
  ## Item i of each scale carries row i of itemPreds.
  within <- (s$dat$Item - 1L) %% 12L + 1L
  expect_equal(s$dat$V1, ip[within, 1])
})

test_that("sim and fit personPars merge dimension by dimension", {
  skip_on_cran()
  set.seed(1104)
  s <- simIRT(Nsubs = 400, Nitems = 20, Nscales = 2, NitemsAnswered = 14,
    ASD = .2, logitCMean = -20, logitCSD = 0)
  f <- fitIRT(s$dat, pl = 2, cores = 1, verbose = 0, control = irtControl(refine = "none"))
  m <- merge(s$personPars, f$personPars, by = "id", suffixes = c(".true", ".fit"))
  expect_equal(nrow(m), 400L)
  expect_gt(cor(m$Ability_1.true, m$Ability_1.fit), .7)
  expect_gt(cor(m$Ability_2.true, m$Ability_2.fit), .7)
})
