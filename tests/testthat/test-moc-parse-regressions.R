test_that("moc_parse_all parses hypoxia25 fixtures without closure-coercion error", {
  input_dir <- testthat::test_path("fixtures", "field_sheets")

  expect_true(dir.exists(input_dir))

  out <- fieldsheetConversion::moc_parse_all(input_dir = input_dir)

  expect_type(out, "list")
  expect_named(out, c("headers", "nets"), ignore.order = TRUE)
  expect_s3_class(out$headers, "data.frame")
  expect_s3_class(out$nets, "data.frame")
  expect_gt(nrow(out$headers), 0)
  expect_gt(nrow(out$nets), 0)

  # Regression guard: this call previously failed in mutate(net_time_raw)
  expect_true("net_time_raw" %in% names(out$nets))
  expect_true(is.character(out$nets$net_time_raw) || is.factor(out$nets$net_time_raw))
})

test_that("moc_parse_single accepts a file path and returns parsed tibbles", {
  fixture <- testthat::test_path("fixtures", "field_sheets", "tow_2.json")

  expect_true(file.exists(fixture))

  out <- fieldsheetConversion::moc_parse_single(fixture)

  expect_type(out, "list")
  expect_named(out, c("header", "nets"), ignore.order = TRUE)
  expect_s3_class(out$header, "data.frame")
  expect_s3_class(out$nets, "data.frame")
  expect_gt(nrow(out$header), 0)
  expect_gt(nrow(out$nets), 0)
  expect_true("tow_file" %in% names(out$nets))
})
