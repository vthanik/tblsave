test_that("each loss is told once, and an error leaves nothing behind", {
  out <- .collect({
    .lose("dropped", "a")
    .lose("dropped", "a")
    .lose("approximated", "b {x}")
    1
  })
  expect_identical(out$value, 1)
  expect_identical(out$losses$what, c("a", "b {x}"))
  expect_error(.collect({
    .lose("dropped", "a")
    stop("no")
  }))
  expect_identical(nrow(.collect(1)$losses), 0L)
})

test_that("losses are a warning, or an error when strict", {
  losses <- data.frame(kind = "dropped", what = "the {stop('ran')} part")
  expect_warning(
    .report_losses(losses, FALSE, NULL),
    "stop\\('ran'\\)",
    class = "tblsave_warning_loss"
  )
  expect_error(
    .report_losses(losses, TRUE, NULL),
    class = "tblsave_error_strict"
  )
  expect_snapshot(error = TRUE, .report_losses(losses, TRUE, NULL))
  expect_silent(.report_losses(losses[0, ], TRUE, NULL))
})
