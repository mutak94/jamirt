test_that("IRT fills its tables", {
  r <- runAnalysis(jamirt::IRT, data = smokeData(), items = smokeItems, itemtype = "2PL")
  expect_gt(filledTables(r), 0L)
})

test_that("IRTDIF fills its tables", {
  r <- runAnalysis(jamirt::IRTDIF, data = smokeData(), items = smokeItems, group = "grp", focal_group = "B", itemtype = "2PL")
  expect_gt(filledTables(r), 0L)
})

test_that("IRTMD fills its tables", {
  r <- runAnalysis(jamirt::IRTMD, data = smokeData(), items = smokeItems, itemtype = "2PL", ndim = 2L)
  expect_gt(filledTables(r), 0L)
})

test_that("IRTCAL fills its tables", {
  r <- runAnalysis(jamirt::IRTCAL, data = smokeData(), items = smokeItems, itemtype = "2PL")
  expect_gt(filledTables(r), 0L)
})

test_that("IRTOTD fills its tables", {
  r <- runAnalysis(jamirt::IRTOTD, data = smokeData(), items = smokeItems, itemtype = "2PL", ota_length = 4L, ota_shape = "peak", ota_peak = 0, ota_peak_sd = 1)
  expect_gt(filledTables(r), 0L)
})

test_that("IRTEQ fills its tables", {
  x <- smokeData()
  x[1:150, c("Item_7", "Item_8")] <- NA
  x[151:300, c("Item_5", "Item_6")] <- NA
  r <- runAnalysis(jamirt::IRTEQ, data = x, items = smokeItems, itemtype = "2PL", eq_anchors = smokeItems[1:4])
  expect_gt(filledTables(r), 0L)
})

test_that("IRTSEC fills its tables", {
  r <- runAnalysis(jamirt::IRTSEC, data = smokeData(), items = smokeItems, itemtype = "2PL", sec_id = "id")
  expect_gt(filledTables(r), 0L)
})

test_that("IRTDES fills its tables", {
  r <- runAnalysis(jamirt::IRTDES, data = smokeData(), items = smokeItems, itemtype = "Rasch", focal_group = NULL)
  expect_gt(filledTables(r), 0L)
})
