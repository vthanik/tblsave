# A gt table of `n` number columns with long names, which cannot wrap.
wide_gt <- function(n) {
  data <- as.data.frame(matrix(123456.78, 3, n))
  names(data) <- paste0("measurement_", seq_len(n))
  gt::gt(cbind(row = c("Alpha", "Beta", "Gamma"), data), rowname_col = "row")
}

# What the saving reports, and whether tabular still finds the table too wide.
saved <- function(x, ...) {
  notes <- character()
  file <- withr::local_tempfile(fileext = ".rtf")
  withCallingHandlers(
    tblsave(x, file, ...),
    warning = \(w) {
      notes <<- c(notes, paste(class(w)[[1L]], conditionMessage(w)))
      invokeRestart("muffleWarning")
    }
  )
  rtf <- paste(readLines(file, warn = FALSE), collapse = "\n")
  edge <- regmatches(rtf, gregexpr("(?<=\\\\cellx)[0-9]+", rtf, perl = TRUE))
  list(
    notes = notes,
    rtf = rtf,
    wide = max(as.numeric(edge[[1L]])) / 1440,
    tables = suppressMessages(read_tables(file))
  )
}

test_that("a table a little too wide is made smaller until it fits", {
  out <- saved(wide_gt(7))
  expect_lte(out$wide, 9 + 0.01)
  expect_length(out$notes, 1L)
  expect_match(out$notes, "tblsave_warning_loss.*% smaller")
  # Every column is still there, on one page across.
  expect_identical(dim(out$tables[[1L]]), c(3L, 8L))
  # The text shrank, but not below 8 points.
  size <- as.numeric(sub(
    "\\\\fs",
    "",
    regmatches(out$rtf, gregexpr("\\\\fs[0-9]+", out$rtf))[[1L]]
  ))
  expect_true(any(size < 24 & size >= 16))
})

test_that("a much wider table is split, with the row labels on each page", {
  out <- saved(wide_gt(14))
  expect_lte(out$wide, 9 + 0.01)
  expect_match(out$notes, "split over [2-9] pages")
  for (k in 1:14) {
    expect_match(out$rtf, paste0("measurement_", k, "\\b"))
  }
  expect_gte(lengths(regmatches(out$rtf, gregexpr("Alpha", out$rtf))), 2L)
})

test_that("the size follows the page that is asked for", {
  expect_length(saved(wide_gt(6))$notes, 0L)
  out <- saved(wide_gt(6), orientation = "portrait")
  expect_match(out$notes, "smaller")
  expect_lte(out$wide, 6.5 + 0.01)
})

test_that("a table that fits, and as_tabular(), keep their size", {
  expect_length(saved(wide_gt(2))$notes, 0L)
  spec <- as_tabular(wide_gt(7))
  expect_identical(spec@preset@font_size, 12)
  expect_length(spec@pagination, 0L)
})

test_that("rtables tables and data frames are fitted too", {
  frame <- as.data.frame(matrix("some_longer_text_here", 2, 9))
  out <- saved(frame)
  expect_lte(out$wide, 9 + 0.01)
  expect_match(out$notes, "split over|smaller")

  skip_if_not_installed("rtables")
  data <- data.frame(arm = factor(sprintf("Treatment_arm_%02d", 1:12)), x = 1)
  tab <- rtables::basic_table() |>
    rtables::split_cols_by("arm") |>
    rtables::analyze("x", mean) |>
    rtables::build_table(data)
  out <- saved(tab)
  expect_match(out$notes, "split over")
  expect_match(out$rtf, "Treatment_arm_12")
})

test_that("a picture shrinks with its table", {
  # The heights of the pictures in an RTF file, in twips.
  height <- function(rtf) {
    goal <- regmatches(
      rtf,
      gregexpr("(?<=\\\\pichgoal)[0-9]+", rtf, perl = TRUE)
    )
    as.numeric(goal[[1L]])
  }
  with_picture <- function(n) {
    tab <- wide_gt(n)
    tab[["_data"]]$measurement_1 <- gt::test_image("png")
    gt::fmt_image(tab, measurement_1, height = 40)
  }
  full <- saved(with_picture(2))
  small <- saved(with_picture(7))
  expect_length(full$notes, 0L)
  expect_match(small$notes, "% smaller")
  expect_length(height(small$rtf), 3L)
  share <- 1 -
    as.numeric(sub(".*made ([0-9]+)% smaller.*", "\\1", small$notes)) / 100
  expect_equal(
    height(small$rtf) / height(full$rtf),
    rep(share, 3),
    tolerance = 0.02
  )
})

test_that("a word wider than the page keeps its size, with a warning", {
  one <- \(word) saved(data.frame(row = "Alpha", word = word, x = "1"))
  size <- \(out) {
    unique(regmatches(out$rtf, gregexpr("\\\\fs[0-9]+", out$rtf))[[1L]])
  }
  out <- one(strrep("unbreakable", 20))
  expect_identical(size(out), size(one("short")))
  expect_match(out$notes, "tabular_warning_layout", all = FALSE)
  expect_no_match(out$notes, "smaller|split")
})
