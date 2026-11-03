test_that("normalization and comparison helpers are publicly exported", {
  ns_exports <- getNamespaceExports("bigIRT")
  expect_true(all(c("normaliseMIRT", "extractMIRTpars", "IRTcurve") %in% ns_exports))
  ## The descriptive names are exported, and no abbreviated aliases of them.
  expect_true(all(c("fitArgsFromSpec", "informationCriteria", "checkAsMirt",
    "heldoutPersonLogLik", "heldoutResponseMetrics", "heldoutGain") %in% ns_exports))
  expect_false(any(c("specArgs", "IRTic", "checkMirtBridge", "heldoutLogLik",
    "heldoutMetrics") %in% ns_exports))
  expect_true(is.function(getExportedValue("bigIRT", "normaliseMIRT")))
  expect_true(is.function(getExportedValue("bigIRT", "extractMIRTpars")))
  expect_true(is.function(getExportedValue("bigIRT", "IRTcurve")))
})
