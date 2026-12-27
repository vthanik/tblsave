# What these tests cannot show: files made by Word or SAS themselves. The SAS
# text below was written by hand, with the row layout of real SAS files.

saved <- function(x, ext, ..., env = parent.frame()) {
  file <- withr::local_tempfile(fileext = ext, .local_envir = env)
  suppressMessages(tblsave(x, file, ...))
  file
}

rtf <- function(..., head = "\\ansi\\ansicpg1252", env = parent.frame()) {
  file <- withr::local_tempfile(fileext = ".rtf", .local_envir = env)
  writeLines(
    paste0("{\\rtf1", head, "\n", paste0(..., collapse = "\n"), "}"),
    file
  )
  file
}
rtf_row <- function(..., def = "\\cellx3000\\cellx5000") {
  cells <- paste0("\\pard\\intbl ", c(...), "\\cell", collapse = "\n")
  paste0("\\trowd", def, "\n", cells, "\\row\n")
}

# A DOCX file with `body` in its document part.
docx <- function(body, start = "", env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(dir, "word"))
  ns <- "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
  writeLines(
    paste0(
      "<?xml version=\"1.0\" encoding=\"UTF-8\"?>",
      start,
      "<w:document xmlns:w=\"",
      ns,
      "\"><w:body>",
      body,
      "</w:body></w:document>"
    ),
    file.path(dir, "word", "document.xml")
  )
  file <- withr::local_tempfile(fileext = ".docx", .local_envir = env)
  withr::with_dir(dir, utils::zip(file, "word", flags = "-qr"))
  file
}

plain <- function(x) {
  x <- as.data.frame(lapply(x, as.character))
  rownames(x) <- NULL
  x
}
skip_without_pdf <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("pdftools", "3.4.0")
}
drawing <- function(title = "Figure 1") {
  tabular::figure(\() graphics::plot(1:3), titles = title)
}

# Tables that tabular writes --------------------------------------------

demo <- tabular::cdisc_saf_demo
demo <- demo[c("stat_label", "placebo", "Total")]

# Each case: a table, its data as printed, and its column names.
long <- data.frame(
  id = sprintf("Row %03d", 1:90),
  n = sprintf("%d (%.1f)", 1:90, (1:90) / 3)
)
wide <- data.frame(id = sprintf("Subject %02d", 1:5))
for (k in 1:12) {
  wide[[paste0("visit", k)]] <- sprintf("%d.%d", k * 10:14, 1:5)
}

test_that("RTF and DOCX give back the data of a table", {
  for (ext in c(".rtf", ".docx")) {
    spec <- tabular::tabular(demo, titles = c("Table 1", "Safety")) |>
      tabular::define_cols(c(placebo, Total), align = "decimal") |>
      tabular::footnote("A note")
    got <- read_tables(saved(spec, ext))
    expect_length(got, 1L)
    expect_identical(plain(got[[1L]]), plain(demo), info = ext)
    details <- attr(got, "details")
    expect_identical(details$titles[[1L]], c("Table 1", "Safety"))
    expect_identical(details$notes[[1L]], "A note")
    expect_identical(details$confidence, "high")
  }
})

test_that("pages and sets of columns become one table again", {
  for (ext in c(".rtf", ".docx")) {
    got <- read_tables(saved(tabular::tabular(long, titles = "T"), ext))
    expect_identical(lapply(got, plain), list(plain(long)), info = ext)
    split <- tabular::tabular(wide, titles = "T") |>
      tabular::define_cols(id, width = 1.2) |>
      tabular::paginate(panels = 3)
    got <- read_tables(saved(split, ext))
    expect_identical(lapply(got, plain), list(plain(wide)), info = ext)
  }
})

test_that("each subgroup is a table with its line as a title", {
  vital <- data.frame(
    sex = rep(c("F", "M"), each = 2),
    stat = c("n", "Mean", "n", "Mean"),
    value = c("10", "", "12", "71.5")
  )
  spec <- tabular::tabular(vital, titles = "T") |>
    tabular::subgroup(by = "sex", label = "Sex: {sex}")
  for (ext in c(".rtf", ".docx")) {
    got <- read_tables(saved(spec, ext))
    expect_identical(got[[1L]]$value, c("10", ""))
    expect_identical(got[[2L]]$value, c("12", "71.5"))
    titles <- attr(got, "details")$titles
    expect_identical(titles, list(c("T", "Sex: F"), c("T", "Sex: M")))
  }
})

test_that("spanning headers tell equal labels apart, and blanks stay blank", {
  spec <- tabular::tabular(
    data.frame(id = c("a", "b"), x = c("1", ""), y = c("", "4"))
  ) |>
    tabular::define_cols(label = c(id = "", x = "n", y = "n")) |>
    tabular::spanners("Active" = "x", "Placebo" = "y")
  for (ext in c(".rtf", ".docx")) {
    got <- read_tables(saved(spec, ext))[[1L]]
    expect_named(got, c("V1", "Active: n", "Placebo: n"))
    expect_identical(got[[2L]], c("1", ""))
    expect_identical(got[[3L]], c("", "4"))
  }
})

test_that("figures are skipped and counted", {
  one <- tabular::tabular(demo, titles = "Table 1")
  for (ext in c(".rtf", ".docx")) {
    file <- saved(list(drawing(), one, drawing("Figure 2")), ext)
    expect_message(
      got <- read_tables(file),
      "2 figures skipped",
      class = "tblsave_message_figures"
    )
    expect_identical(lapply(got, plain), list(plain(demo)), info = ext)
    file <- saved(drawing(), ext)
    expect_message(
      expect_message(got <- read_tables(file), "1 figure skipped"),
      "only figures"
    )
    expect_length(got, 0L)
  }
})

# Tables that other packages write --------------------------------------

test_that("merged cells and marks from gt come back", {
  tab <- gt::gt(data.frame(a = c("x", "y"), b = c("1", "2"))) |>
    gt::tab_header("Title") |>
    gt::tab_footnote("Why", gt::cells_body(b, 1))
  for (ext in c(".rtf", ".docx")) {
    file <- withr::local_tempfile(fileext = ext)
    suppressMessages(gt::gtsave(tab, file))
    got <- suppressMessages(read_tables(file))[[1L]]
    expect_identical(got$a, c("x", "y"), info = ext)
    expect_identical(got$b, c("1", "2"), info = ext)
    got <- read_tables(saved(tab, ext))[[1L]]
    expect_identical(got$b, c("1", "2"), info = ext)
  }
})

test_that("a flextable with merged cells comes back", {
  skip_if_not_installed("flextable", "0.10.5")
  tab <- flextable::flextable(data.frame(a = c("x", "x"), b = c("1", "2"))) |>
    flextable::merge_v(j = "a")
  file <- withr::local_tempfile(fileext = ".docx")
  flextable::save_as_docx(tab, path = file)
  got <- read_tables(file)[[1L]]
  expect_identical(got$a, c("x", ""))
  expect_identical(got$b, c("1", "2"))
})

test_that("the RTF of SAS is read, with the title from the page header", {
  file <- rtf(
    "{\\fonttbl{\\f1\\froman\\fcharset0 Times;}}",
    "{\\*\\generator SAS 9.4}",
    "{\\header\\trowd\\cellx9000\\pard\\intbl{Table 14.1.1\\cell}{\\row}\\pard}",
    "{\\footer\\trowd\\cellx9000\\pard\\intbl{Source: ADSL\\cell}{\\row}\\pard}",
    "\\trowd\\trhdr\\cellx3000\\cellx5000",
    "\\pard\\intbl{ \\cell}\\pard\\intbl{Placebo\\line (N=86)\\cell}{\\row}",
    rtf_row(
      "{Age \\u8805\\'3d65 \\'b1 caf\\'e9 m{\\super 2}}",
      "{53 (61.6)}"
    ),
    rtf_row("{Sex}", "{ 7 ( 8.1)}")
  )
  got <- read_tables(file)
  expect_named(got[[1L]], c("V1", "Placebo (N=86)"))
  expect_identical(
    got[[1L]]$V1,
    c("Age \u226565 \u00b1 caf\u00e9 m2", "Sex")
  )
  expect_identical(attr(got, "details")$titles[[1L]], "Table 14.1.1")
  expect_identical(attr(got, "details")$notes[[1L]], "Source: ADSL")
})

# `ods tagsets.rtf` prints titles as rows without a mark, wider than the table,
# and marks the header rows below them.
sas_page <- function(..., by = NULL) {
  label <- function(...) {
    sub("trowd", "trowd\\trhdr", rtf_row(...), fixed = TRUE)
  }
  paste0(
    "{\\pard\\par}\n",
    rtf_row(
      "Protocol: X",
      "Page {}{ of }{}",
      def = "\\cellx6800\\cellx13600"
    ),
    rtf_row("Table 14.1.1", def = "\\cellx13600"),
    rtf_row("", def = "\\cellx10"),
    rtf_row("Safety Set", def = "\\cellx13600"),
    if (!is.null(by)) rtf_row(by, def = "\\cellx612"),
    label("", "Active", def = "\\cellx3000\\cellx9000"),
    label("Sex", "Low", "High", def = "\\cellx3000\\cellx5000\\cellx9000"),
    ...,
    rtf_row("Source: ADSL", def = "\\cellx13630"),
    "{\\pard\\par}\n\\pard\\sect\\sectd\n"
  )
}
sas_line <- function(...) {
  rtf_row(..., def = "\\cellx3000\\cellx5000\\cellx9000")
}

test_that("titles that SAS prints as table rows are titles, not data", {
  file <- rtf(
    sas_page(sas_line("F", "53", "50")),
    sas_page(sas_line("M", "33", "34"))
  )
  got <- read_tables(file)
  expect_length(got, 1L)
  expect_identical(
    got[[1L]],
    data.frame(Sex = c("F", "M"), Low = c("53", "33"), High = c("50", "34"))
  )
  details <- attr(got, "details")
  expect_identical(details$titles[[1L]], c("Table 14.1.1", "Safety Set"))
  expect_identical(details$header[[1L]][1L, ], c("", "Active", "Active"))
  expect_identical(details$notes[[1L]], "Source: ADSL")
  expect_identical(details$confidence, "high")
})

test_that("the by line of SAS keeps its tables apart", {
  got <- read_tables(rtf(
    sas_page(sas_line("F", "53", "50"), by = "Age=1"),
    sas_page(sas_line("F", "33", "34"), by = "Age=2")
  ))
  titles <- attr(got, "details")$titles
  expect_identical(vapply(titles, `[[`, "", 3L), c("Age=1", "Age=2"))
  expect_identical(got[[2L]]$Low, "33")
})

test_that("a table right above another one is not lost", {
  label <- function(...) {
    sub("trowd", "trowd\\trhdr", rtf_row(...), fixed = TRUE)
  }
  got <- read_tables(rtf(
    rtf_row("a", "b"),
    rtf_row("1", "2"),
    label("c", "d"),
    rtf_row("3", "4"),
    label("e", "f"),
    rtf_row("5", "6")
  ))
  expect_identical(
    lapply(got, names),
    list(c("a", "b"), c("c", "d"), c("e", "f"))
  )
  expect_identical(vapply(got, \(t) t[[1L]], ""), c("1", "3", "5"))
})

test_that("a group heading that is marked as a header stays in its table", {
  mark <- function(...) {
    sub("trowd", "trowd\\trhdr", rtf_row(...), fixed = TRUE)
  }
  got <- read_tables(rtf(
    mark("Grade", "Placebo"),
    mark("ALT", def = "\\cellx5000"),
    rtf_row("0", "77"),
    mark("AST", def = "\\cellx5000"),
    rtf_row("0", "80")
  ))
  expect_length(got, 1L)
  expect_identical(got[[1L]][[1L]], c("0", "AST", "0"))
})

# The details of RTF ------------------------------------------------------

test_that("binary data, long characters and code pages are read", {
  file <- rtf(
    rtf_row("{h1}", "{h2}"),
    rtf_row("{a{\\pict\\bin4 }\\}\\row}b}", "{\\u-10179?\\u-8704?}"),
    rtf_row("{\\uc2\\u8805\\'81\\'86x\\uc1}", "{1\\~x\\_2\\endash 3\\tab 4}")
  )
  got <- read_tables(file)[[1L]]
  expect_identical(got$h1, c("ab", "\u2265x"))
  expect_identical(got$h2, c("\U1F600", "1 x-2\u20133 4"))
  # 0xE9 is a Greek letter in code page 1253.
  file <- rtf(
    rtf_row("a", "b"),
    rtf_row("\\'e9", "1"),
    head = "\\ansi\\ansicpg1253"
  )
  expect_identical(read_tables(file)[[1L]]$a, "\u03b9")
})

test_that("cells merged across and down are placed by their edges", {
  file <- rtf(
    rtf_row("Both", def = "\\cellx5000"),
    rtf_row("x", "y"),
    rtf_row("one", "1", def = "\\clvmgf\\cellx3000\\cellx5000"),
    rtf_row("", "2", def = "\\clvmrg\\cellx3000\\cellx5000")
  )
  got <- read_tables(file)[[1L]]
  expect_identical(unlist(got, use.names = FALSE), c("one", "", "1", "2"))
})

# The list that comes back --------------------------------------------------

test_that("a part of the list keeps its own details, and it prints", {
  file <- saved(
    list(
      tabular::tabular(demo, titles = "First"),
      tabular::tabular(long),
      tabular::tabular(wide[1:3], titles = "Third")
    ),
    ".rtf"
  )
  got <- read_tables(file)
  expect_length(got, 3L)
  part <- got[c(3L, 1L)]
  expect_s3_class(part, "tblsave_tables")
  expect_identical(attr(part, "details")$titles, list("Third", "First"))
  expect_identical(part[[1L]], got[[3L]])
  expect_identical(class(got[[1L]]), "data.frame")
  expect_null(attr(got[[1L]], "details"))
  expect_output(print(got), "3 tables")
  expect_output(print(got), "[[1]] First: ", fixed = TRUE)
  expect_output(print(got), "[[2]] (no title): 90 x 2", fixed = TRUE)
})

# Files that cannot be read ----------------------------------------------------

test_that("files that are not readable stop with a clear error", {
  bad <- \(file) expect_error(read_tables(file), class = "tblsave_error_read")
  bad("no-such-file.rtf")
  bad(tempdir())
  bad(1)
  file <- withr::local_tempfile(fileext = ".doc")
  writeBin(as.raw(c(0xd0, 0xcf, 0x11, 0xe0, rep(0, 20))), file)
  bad(file)
  file <- withr::local_tempfile(fileext = ".docx")
  writeBin(as.raw(c(0x50, 0x4b, 0x03, 0x04, rep(0, 40))), file)
  bad(file)
  writeLines("{\\rtf1\\ansi \\trowd\\cellx3000\\intbl a", file)
  bad(file)
  file.create(file)
  bad(file)
  local_mocked_bindings(.read_limit = 10)
  bad(saved(tabular::tabular(demo), ".rtf"))
  bad(saved(tabular::tabular(demo), ".docx"))
})

test_that("a DOCX cannot pull in other files", {
  secret <- withr::local_tempfile(lines = "secret")
  file <- docx(
    "<w:p><w:r><w:t>&x;</w:t></w:r></w:p>",
    paste0("<!DOCTYPE d [<!ENTITY x SYSTEM \"file://", secret, "\">]>")
  )
  expect_error(read_tables(file), class = "tblsave_error_read")
  expect_error(read_tables(docx("<w:p>")), class = "tblsave_error_read")
})

test_that("a file without tables says so", {
  expect_message(
    got <- read_tables(rtf("\\pard Hello\\par")),
    "no tables",
    class = "tblsave_message_empty"
  )
  expect_length(got, 0L)
  expect_output(print(got), "0 tables")
  file <- docx("<w:p><w:r><w:t>Hello</w:t></w:r></w:p>")
  expect_message(read_tables(file), class = "tblsave_message_empty")
})

# PDF ---------------------------------------------------------------------------

test_that("PDF pages of both engines come back", {
  skip_without_pdf()
  for (engine in c("typst", "latex")) {
    if (engine == "latex") {
      skip_if_not(nzchar(Sys.which("xelatex")), "no xelatex")
    }
    pdf <- \(x) {
      file <- withr::local_tempfile(
        fileext = ".pdf",
        .local_envir = parent.frame()
      )
      suppressMessages(tabular::emit(x, file, format = engine))
      file
    }
    spec <- tabular::tabular(long, titles = "Table 1") |>
      tabular::define_cols(n, align = "decimal") |>
      tabular::footnote("A note")
    got <- read_tables(pdf(spec))
    expect_identical(lapply(got, plain), list(plain(long)), info = engine)
    details <- attr(got, "details")
    expect_identical(details$confidence, "low")
    expect_identical(details$titles[[1L]], "Table 1")
    expect_identical(details$notes[[1L]], "A note")
    both <- pdf(list(tabular::tabular(demo, titles = "Table 1"), drawing()))
    expect_message(got <- read_tables(both), "1 figure skipped")
    expect_identical(lapply(got, plain), list(plain(demo)), info = engine)
    expect_message(
      expect_message(got <- read_tables(pdf(drawing())), "1 figure"),
      "only figures"
    )
    expect_length(got, 0L)
  }
})

test_that("a scanned or damaged PDF is an error", {
  skip_without_pdf()
  file <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(file)
  graphics::plot.new()
  graphics::rect(0, 0, 1, 1)
  grDevices::dev.off()
  expect_error(read_tables(file), "no text", class = "tblsave_error_read")
  writeLines("%PDF-1.7 broken", file)
  expect_error(read_tables(file), "opened", class = "tblsave_error_read")
})

# Words as pdftools gives them: each line is c(y, text = x, ...).
page <- function(..., bold = 0L) {
  lines <- list(...)
  do.call(
    rbind,
    lapply(seq_along(lines), \(k) {
      x <- lines[[k]]
      data.frame(
        width = 6 * nchar(names(x)[-1L]),
        height = 8,
        x = unname(x[-1L]),
        y = x[[1L]],
        text = names(x)[-1L],
        font_name = if (k <= bold) "F-Bold" else "F",
        font_size = 10
      )
    })
  )
}
cells <- function(words) {
  found <- .pdf_page(words, 10, 300)
  if (!is.null(found)) .pdf_tables(list(found))[[1L]]
}

test_that("spanning headers, bands and wrapped cells of a PDF are placed", {
  got <- cells(page(
    c(20, Protocol = 20, Page = 540, "1" = 570),
    c(60, Active = 222),
    c(80, Label = 100, low = 200, high = 260, all = 330),
    c(100, first = 100, "1" = 206, "2" = 266, "3" = 336),
    c(120, second = 100, "4" = 206, "5" = 266, "61" = 330),
    c(131, "(9)" = 330),
    c(160, note = 100)
  ))
  expect_identical(
    got$body,
    rbind(c("first", "1", "2", "3"), c("second", "4", "5", "61\n(9)"))
  )
  expect_identical(got$header[1L, ], c("", "Active", "Active", ""))
  expect_length(got$titles, 0L)
  expect_identical(got$notes, "note")
})

test_that("a bold row of numbers belongs to the body of a PDF table", {
  got <- cells(page(
    c(40, Label = 100, low = 200, high = 260),
    c(60, All = 100, "1" = 206, "2" = 266),
    c(80, some = 100, "0" = 206, "1" = 266),
    bold = 2L
  ))
  expect_identical(got$body[, 1L], c("All", "some"))
})

test_that("text spread over a drawing is no table", {
  expect_null(cells(page(
    c(40, "75" = 40, Mean = 60),
    c(60, "74" = 40),
    c(80, "73" = 40),
    c(100, Week1 = 200, Week2 = 300)
  )))
})

test_that("spanning headers on two lines and raised marks are read", {
  words <- page(
    c(40, "Low dose" = 212, "High dose" = 332),
    c(52, "(N=8)" = 222, "(N=9)" = 342),
    c(80, Label = 100, n = 206, pct = 260, n = 326, pct = 380),
    c(100, first = 100, "1" = 206, "2" = 266, "3" = 326, "4" = 386),
    c(120, "a section that is long" = 100),
    c(140, second = 100, "5" = 206, "6" = 266, "7" = 326, "8" = 386),
    c(170, "a" = 100, "Why" = 112)
  )
  # Small text: a raised mark beside "first", and a small note of its own.
  small <- words[c(1L, 1L), ]
  small$text <- c("a", "small")
  small$font_size <- 6
  small$width <- c(4, 20)
  small$height <- 5
  small$x <- c(130, 100)
  small$y <- c(98, 200)
  got <- cells(rbind(words, small))
  expect_identical(
    got$header[1L, ],
    c("", rep(c("Low dose\n(N=8)", "High dose\n(N=9)"), each = 2L))
  )
  expect_identical(
    got$body[, 1L],
    c("first", "a section that is long", "second")
  )
  expect_identical(got$body[, 2L], c("1", "", "5"))
  expect_identical(got$notes, c("a Why", "small"))
})

test_that("a page in one small font is read", {
  words <- page(
    c(40, Label = 100, low = 200),
    c(60, one = 100, "1" = 206),
    c(80, two = 100, "2" = 206)
  )
  words$font_size <- 6
  expect_identical(cells(words)$body[, 2L], c("1", "2"))
})

test_that("a single column in a PDF is no table", {
  expect_null(cells(page(
    c(40, "a" = 100, "b" = 110),
    c(60, "c" = 100, "d" = 110)
  )))
  expect_null(cells(page(c(40, "alone" = 100))))
})

test_that("a DOCX that lies about its size is an error", {
  file <- docx(paste0(
    "<w:p><w:r><w:t>",
    strrep("a", 5000),
    "</w:t></w:r></w:p>"
  ))
  bytes <- readBin(file, "raw", file.size(file))
  at <- grepRaw(as.raw(c(0x50, 0x4b, 0x01, 0x02)), bytes, all = TRUE)
  # Bytes 25 to 28 of an entry in the directory hold its size.
  for (entry in at) {
    bytes[entry + 24:27] <- as.raw(c(9L, 0L, 0L, 0L))
  }
  writeBin(bytes, file)
  expect_error(read_tables(file), class = "tblsave_error_read")
})

test_that("an RTF file whose rows have no cells has no tables", {
  file <- withr::local_tempfile(fileext = ".rtf")
  writeLines("{\\rtf1 \\trowd\\row}", file)
  expect_message(tables <- read_tables(file), "no tables")
  expect_length(tables, 0L)
})
