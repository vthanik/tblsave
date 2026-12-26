one <- function() tabular::tabular(data.frame(a = "1"))

test_that("each format is written and the path comes back", {
  skip_without_gt()
  tab <- gt::gt(data.frame(a = "1"))
  first <- c(.rtf = "{\\rtf", .docx = "PK", .pdf = "%PDF")
  for (ext in names(first)) {
    if (ext == ".pdf") {
      skip_on_cran()
    }
    file <- withr::local_tempfile(fileext = ext)
    expect_identical(suppressMessages(tblsave(tab, file)), file)
    size <- nchar(first[[ext]])
    expect_identical(rawToChar(readBin(file, "raw", size)), first[[ext]])
  }
})

test_that("strict writes no file when something would be lost", {
  skip_without_gt()
  tab <- gt::gt(data.frame(a = "1")) |> gt::tab_caption("C")
  file <- withr::local_tempfile(fileext = ".rtf")
  expect_error(
    tblsave(tab, file, strict = TRUE),
    class = "tblsave_error_strict"
  )
  expect_false(file.exists(file))
  expect_warning(tblsave(tab, file), class = "tblsave_warning_loss")
  expect_true(file.exists(file))
})

test_that("a list becomes one file, with gt groups in place", {
  skip_without_gt()
  tab <- \(x) gt::gt(data.frame(a = x))
  cells <- docx_cells(list(
    one(),
    gt::gt_group(tab("2"), tab("3")),
    data.frame(a = "4")
  ))
  expect_identical(
    cells$text[cells$text %in% as.character(1:4)],
    as.character(1:4)
  )
})

test_that("a figure in a list passes", {
  skip_without_gt()
  file <- withr::local_tempfile(fileext = ".rtf")
  figure <- tabular::figure(\() graphics::plot.new())
  suppressMessages(tblsave(list(figure, one()), file))
  expect_match(paste(readLines(file), collapse = ""), "\\\\pict")
})

test_that("orientation turns the page", {
  turned <- \(way) {
    file <- withr::local_tempfile(fileext = ".rtf")
    suppressMessages(tblsave(one(), file, orientation = way))
    any(grepl("landscape|lndscpsxn", readLines(file)))
  }
  expect_true(turned("landscape"))
  expect_false(turned("portrait"))
})

test_that("bad arguments are named", {
  bad <- \(...) expect_error(tblsave(...), class = "tblsave_error_input")
  bad(one(), 1)
  bad(one(), "")
  bad(one(), "a.rtf", strict = NA)
  bad(list(), "a.rtf")
  expect_error(tblsave(one(), "a.rtf", orientation = "up"), "portrait")
  expect_error(tblsave(one(), withr::local_tempfile(fileext = ".xyz")))
  expect_snapshot(error = TRUE, tblsave(list(), "a.rtf"))
  expect_snapshot(error = TRUE, tblsave(one(), 1))
})
