## A fit with trainingRows must be the fit to the training rows alone: the
## held-out rows may carry nothing into estimation, neither their scores nor
## their design. test-trainingRows.R flips the held-out scores, which cannot
## see design information; this compares against the fit to the subset. It
## caught the empirical-Bayes update counting every row (fixed November 2026).

subset_fixture <- function(){
  set.seed(1102)
  sim <- simIRT(Nsubs = 160, Nitems = 20, Nscales = 1, NitemsAnswered = 14,
    ASD = .3, BSD = 1, logitCMean = -20, logitCSD = 0)
  dat <- data.table::copy(sim$dat)
  ## Hold out about half of each person's responses, keeping at least one
  ## training response for every person and item.
  set.seed(2)
  train <- dat[, .(r = .I[sample(.N, max(1L, floor(.N / 2)))]), by = id]$r
  miss <- setdiff(unique(dat$Item), unique(dat$Item[train]))
  if(length(miss)) train <- c(train, dat[Item %in% miss, .I[1L], by = Item]$V1)
  train <- sort(unique(train))
  stopifnot(setequal(dat$id[train], dat$id), setequal(dat$Item[train], dat$Item))
  list(dat = dat, train = train)
}

compare_subset <- function(...){
  d <- subset_fixture()
  full <- fitIRT(d$dat, trainingRows = d$train, cores = 1, verbose = 0, ...)
  part <- fitIRT(d$dat[d$train], cores = 1, verbose = 0, ...)
  m <- merge(full$itemPars, part$itemPars, by = "Item", suffixes = c(".full", ".part"))
  expect_equal(nrow(m), length(unique(d$dat$Item)))
  list(m = m, full = full, part = part)
}

test_that("an empirical-Bayes fit with trainingRows equals the fit to the training rows", {
  skip_on_cran()
  r <- compare_subset(pl = 2, ebayes = TRUE)
  expect_equal(r$full$prepared$BSDx, r$part$prepared$BSDx, tolerance = 1e-4)
  expect_equal(r$full$prepared$invspASD, r$part$prepared$invspASD, tolerance = 1e-4)
  expect_equal(r$m$B.full, r$m$B.part, tolerance = 1e-4)
  expect_equal(r$m$A.full, r$m$A.part, tolerance = 1e-4)
})

test_that("without empirical Bayes the same holds", {
  skip_on_cran()
  r <- compare_subset(pl = 2)
  expect_equal(r$m$B.full, r$m$B.part, tolerance = 1e-4)
  expect_equal(r$m$A.full, r$m$A.part, tolerance = 1e-4)
})
