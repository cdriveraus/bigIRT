## Items and dimensions are chosen by their labels in the data, and returned
## under them. The fit's internal order sorts the labels, so it differs from
## the order they read in whenever they are not plain integers: with items
## Q1..Q12, the second item internally is Q10. testInformation() and
## plot(fit, "icc") used to take positions, empiricalICC() internal indices
## (and returned them), itemFit() returned labels only when the item column
## was called "Item", and testInformation() read a number given as `scale` as
## a position. personPars named the ability column for dimension 1 "X1", as
## data.frame() mangled the label 1, and its SD "1_SD".
skip_on_cran()

relabelled_fit <- function(K){
  set.seed(60 + K)
  s <- simIRT(Nsubs = 400, Nitems = 12, Nscales = K, NitemsAnswered = 12,
    AMean = 1.2, ASD = .2, logitCMean = -20, logitCSD = 0)
  d <- data.table::copy(s$dat)
  d[, question := paste0("Q", Item)]
  d[, domain := c("math", "read")[Scale]]
  suppressWarnings(fitIRT(d, pl = 2, item = "question", scale = "domain", cores = 1,
    verbose = 0, dropPerfectScores = FALSE, control = irtControl(refine = "none")))
}

test_that("items are chosen and reported by label", {
  f <- relabelled_fit(1)
  ip <- as.data.frame(f$itemPars)
  expect_identical(names(ip)[1], "question")
  expect_false(identical(ip$question, paste0("Q", seq_len(nrow(ip)))))  # sorted, not reading order

  ## testInformation: the information of exactly the items named.
  th <- seq(-2, 2, 1)
  ti <- testInformation(f, theta = th, items = c("Q2", "Q10"))
  expect_identical(ti$item_ids, c("Q2", "Q10"))
  on <- match(c("Q2", "Q10"), ip$question)
  g <- plogis(outer(th, ip$A[on]) - matrix(ip$B[on], length(th), 2, byrow = TRUE))
  expect_equal(ti$test_information, rowSums(sweep(g * (1 - g), 2, ip$A[on]^2, `*`)),
    tolerance = 1e-8)

  ## empiricalICC: selects by label and returns labels.
  e <- empiricalICC(f, items = c("Q2", "Q10"), bins = 4L)
  expect_setequal(unique(e$item), c("Q2", "Q10"))
  expect_equal(sum(e$n), sum(f$prepared$trainingLogical == 1 &
    f$prepared$item %in% on))

  ## itemFit: labels whatever the item column is called.
  expect_identical(itemFit(f)$item, ip$question)

  ## plot: draws the items named, under their names.
  pdf(NULL); on.exit(dev.off(), add = TRUE)
  drawn <- plot(f, "icc", items = c("Q2", "Q10"), bins = 4L)
  expect_setequal(unique(drawn$item), c("Q2", "Q10"))

  ## A position, or any label the fit does not have, is an error.
  expect_error(testInformation(f, items = 2), "Unknown items")
  expect_error(empiricalICC(f, items = "Q99"), "Unknown items")
  expect_error(plot(f, "icc", items = 3), "Unknown items")
  sc <- scoreContributions(f)
  expect_error(scoreTest(sc, covariates = list(z = rnorm(nrow(sc$persons))), items = "Q99"),
    "Unknown items")
})

test_that("a dimension is chosen by label", {
  f <- relabelled_fit(2)
  A <- as.matrix(f$pars$A)
  expect_identical(colnames(A), c("math", "read"))
  th <- seq(-2, 2, 1)
  ti <- testInformation(f, theta = th, scale = "read")
  on <- which(A[, "read"] != 0)
  B <- as.numeric(f$pars$B)
  g <- plogis(outer(th, A[on, "read"]) - matrix(B[on], length(th), length(on), byrow = TRUE))
  expect_equal(ti$test_information, rowSums(sweep(g * (1 - g), 2, A[on, "read"]^2, `*`)),
    tolerance = 1e-8)
  expect_error(testInformation(f, scale = 2), "dimension labels")
  expect_error(testInformation(f), "dimensions")
  expect_error(empiricalICC(f), "dimensions")
  pdf(NULL); on.exit(dev.off(), add = TRUE)
  expect_error(plot(f, "wright"), "dimensions")
  w <- plot(f, "wright", scale = "read")
  expect_equal(unname(w$ability), unname(as.matrix(f$pars$Ability)[, "read"]))
  ## Binned on the dimension named.
  e1 <- empiricalICC(f, scale = "math", bins = 4L); e2 <- empiricalICC(f, scale = "read", bins = 4L)
  expect_false(isTRUE(all.equal(e1$theta, e2$theta)))
})

test_that("ability and SD columns are named by quantity and dimension label", {
  for(K in 1:2){
    f <- if(K == 1) {
      set.seed(5)
      s <- simIRT(Nsubs = 200, Nitems = 10, NitemsAnswered = 10, logitCMean = -20, logitCSD = 0)
      suppressWarnings(fitIRT(s$dat, pl = 2, cores = 1, verbose = 0, dropPerfectScores = FALSE,
        control = irtControl(refine = "none")))
    } else relabelled_fit(2)
    pp <- f$personPars
    want <- if(K == 1) c("Ability", "AbilitySD") else
      c("Ability_math", "Ability_read", "AbilitySD_math", "AbilitySD_read")
    expect_identical(names(pp)[1 + seq_len(2 * K)], want)
    expect_equal(unname(as.matrix(pp[want[seq_len(K)]])), unname(as.matrix(f$pars$Ability)))
  }
})
