## The exported interface, exactly. A function joins it on purpose, with its
## own help page and a reason to be maintained; one that only serves the
## package (or its development studies) stays internal.
test_that("the package exports exactly its public interface", {
  expected <- c(
    "fitIRT", "irtControl", "irtPriors", "simIRT",
    "checkConvergence", "itemInformation", "testInformation", "reliability",
    "itemFit", "empiricalICC", "wleIRT",
    "heldoutResponseMetrics", "heldoutPersonLogLik", "heldoutGain",
    "informationCriteria", "looIRT",
    "scoreTest", "scoreContributions", "modificationTests", "improveModel",
    "fitArgsFromSpec",
    "normaliseIRT", "as.mirt", "tidyIRT", "reportIRT")
  expect_setequal(getNamespaceExports("bigIRT"), expected)
})
