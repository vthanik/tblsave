#' Read the tables of an RTF, DOCX or PDF file into data frames
#'
#' Get the printed text of each table back, one data frame for each table, to
#' compare a finished file with your data. It reads files made by [`tblsave()`]
#' and by other programs.
#'
#' @details
#'
#' **What you get.** The text as printed: `"53 (61.6)"` stays one text, and
#' every column is a character column. Spaces that only line up numbers are
#' removed, and so are blank rows. A merged cell gives its text once, in its
#' first row and column.
#'
#' **Column names** are the lowest header text above each column. When two
#' columns have the same text, the spanning header goes in front of it, as in
#' `"Active: n"`.
#'
#' **Footnote marks.** A raised mark is removed from a cell when a note starts
#' with the same mark. Other raised text, such as the 2 of a square metre,
#' stays.
#'
#' **Tables over several pages** come back as one table when their titles are
#' the same. A wide table that was split over sets of columns is joined again.
#' In RTF and DOCX files, tables without a title are never joined.
#'
#' **Figures are skipped**, because a picture has no rows or columns. A message
#' says how many.
#'
#' **PDF files are experimental.** A PDF holds words and positions, not cells,
#' so columns are worked out from the gaps between the words. Check the result:
#' in our own test, 39 of 618 files came back with something wrong. A space
#' after a bracket, as in `"5 ( 8.1)"`, is always taken for padding. You need the
#' pdftools package. RTF and DOCX files hold real cells.
#'
#' @param file *The file to read.* `<character(1)>: required`. An RTF, DOCX or
#'   PDF file. The content decides how it is read, not the file name.
#'
#' @return *A list of data frames, even for one table.* Use
#'   `read_tables(file)[[1]]` for the first. `attr(x, "details")` holds one row
#'   for each table with its titles, header, notes, and a `confidence`:
#'   `"high"` when the file marks its header rows, `"medium"` when they were
#'   guessed, `"low"` for a PDF.
#'
#' @examples
#' # ---- Example 1: Check a saved table against the data ----
#' #
#' # Save a table, read it back, and compare one column with the source.
#' demo <- tabular::cdisc_saf_demo[1:4, c("stat_label", "placebo", "Total")]
#' file <- tempfile(fileext = ".rtf")
#' tblsave(tabular::tabular(demo, titles = "Table 14.1.1"), file)
#' tables <- read_tables(file)
#' all.equal(tables[[1]]$placebo, demo$placebo)
#'
#' # ---- Example 2: Titles and notes ----
#' #
#' # The details stay with the list, also when you take a part of it.
#' attr(tables, "details")$titles[[1]]
#' tables
#'
#' @seealso [`tblsave()`] to write such a file.
#'
#' @export
read_tables <- function(file) {
  call <- rlang::current_env()
  if (!rlang::is_string(file) || !file.exists(file) || dir.exists(file)) {
    .stop_read("{.arg file} must be the path of one file that exists.", call)
  }
  if (file.size(file) > .read_limit) {
    .stop_read("The file is larger than {(.read_limit / 1e6)} MB.", call)
  }
  start <- readBin(file, "raw", 1024L)
  found <- if (length(grepRaw("^\\s*\\{\\\\rtf", start)) > 0L) {
    .read_rtf(file, call)
  } else if (identical(start[1:4], as.raw(c(0x50, 0x4b, 0x03, 0x04)))) {
    .read_docx(file, call)
  } else if (length(grepRaw("%PDF-", start, fixed = TRUE)) > 0L) {
    .read_pdf(file, call)
  } else {
    .stop_read(
      c(
        "{.file {basename(file)}} is not an RTF, DOCX or PDF file.",
        "i" = "An old Word file ({.val .doc}) has to be saved as {.val .docx} first."
      ),
      call
    )
  }
  tables <- .join_pages(found$tables)
  if (found$figures > 0L) {
    cli::cli_inform(
      "{found$figures} figure{?s} skipped: a figure has no rows or columns.",
      class = "tblsave_message_figures"
    )
  }
  if (length(tables) == 0L) {
    cli::cli_inform(
      if (found$figures > 0L) {
        "The file has no tables, only figures."
      } else {
        "The file has no tables."
      },
      class = "tblsave_message_empty"
    )
  }
  .new_tables(tables)
}

# Read no more than this many bytes, also after a DOCX is unpacked.
.read_limit <- 200e6

.stop_read <- function(message, call, .envir = parent.frame()) {
  cli::cli_abort(
    message,
    class = "tblsave_error_read",
    call = call,
    .envir = .envir
  )
}

# ---------------------------------------------------------------------
# From cells to data frames
# ---------------------------------------------------------------------

# Marks inside the text of a cell while a file is read. They come from the
# private range of Unicode, which no reader passes on from a file.
.raised <- c("\ue000", "\ue001")
.picture <- "\ue002"
.private <- "[\ue000-\ue002]"

.clean_text <- function(x) {
  x <- gsub(.private, "", x)
  # Spaces that line up numbers inside brackets and around separators.
  x <- gsub(
    "([(\\[/<>=\u2013-])[\u00a0\u2007]+(?=[-\u2212<>=.0-9])",
    "\\1",
    x,
    perl = TRUE
  )
  x <- gsub(
    "(?<=[0-9])[\u00a0\u2007]+([]),;:/%\u2013-])",
    "\\1",
    x,
    perl = TRUE
  )
  x <- gsub("[\u00a0\u2002\u2003\u2007\u2009\u202f]", " ", x)
  x <- gsub("[ \t]+", " ", x)
  x <- gsub(" ?\n ?", "\n", x)
  gsub("^[ \n]+|[ \n]+$", "", x)
}

# The tables in one block of rows. A repeated header only works at the top of a
# table, so rows above a marked header are something else: the titles of SAS,
# which prints them as rows, or another table right above this one.
.shape_tables <- function(cells, before, after, top = NULL) {
  marked <- vapply(split(cells$header, cells$row), all, NA)
  run <- cumsum(c(TRUE, marked[-1L] != marked[-length(marked)]))
  # A marked row of one cell alone is a group heading, not the labels.
  labels <- marked &
    tabulate(match(cells$row, as.numeric(names(marked)))) > 1L
  starts <- marked & !duplicated(run) & run > 1L & run %in% run[labels]
  part <- cumsum(starts)
  parts <- split(cells, part[match(cells$row, as.numeric(names(marked)))])
  out <- vector("list", length(parts))
  for (k in seq_along(parts)) {
    own <- parts[[k]]
    text <- split(own$text, own$row)
    text <- text[vapply(text, \(t) any(nzchar(.clean_text(t))), NA)]
    several <- lengths(text) > 1L
    # Two rows of several cells, the last row one of them: a table. A single
    # one is a band, such as a protocol beside a page number.
    if (
      k < length(parts) &&
        !any(own$header) &&
        !(sum(several) > 1L && several[[length(several)]])
    ) {
      before <- c(before, .foot_lines(character(), text))
      next
    }
    own <- .used_columns(own)
    nc <- max(own$col + own$span - 1L)
    out[[k]] <- .shape_table(own, nc, before, after, top)
    before <- character()
  }
  out
}

# Number the columns by the rows with several cells. A title or note that is
# wider than the table, or a row of another table, adds no column.
.used_columns <- function(cells) {
  end <- cells$col + cells$span - 1L
  several <- cells$row %in% cells$row[duplicated(cells$row)]
  if (!any(several)) {
    return(cells)
  }
  ends <- sort(unique(end[several]))
  at <- \(x) pmin(findInterval(x, ends, left.open = TRUE) + 1L, length(ends))
  from <- at(cells$col)
  cells$span <- at(end) - from + 1L
  cells$col <- from
  cells
}

# One table as it stands in the file. `cells` has a row for each cell with
# `row`, `col`, `span`, `text` and `header`, `nc` columns in all; `before` are
# the lines above the table, `after` those at the foot of the page and `top`
# those in its header.
# Returns NULL for a table without text.
.shape_table <- function(cells, nc, before, after, top = NULL) {
  blank <- !nzchar(.clean_text(cells$text))
  keep <- cells$row %in% cells$row[!blank]
  cells <- cells[keep & !(blank & cells$span == 1L), , drop = FALSE]
  if (nrow(cells) == 0L) {
    return(NULL)
  }
  rows <- unique(cells$row)
  cells$row <- match(cells$row, rows)
  nr <- length(rows)
  full <- vapply(
    split(cells, cells$row),
    \(r) nrow(r) == 1L && r$col == 1L && r$span >= nc,
    NA
  )
  head <- vapply(split(cells$header, cells$row), all, NA)
  marked <- any(head)
  head <- seq_len(nr) <= match(FALSE, head, nr + 1L) - 1L
  if (!marked) {
    # No header is marked: the first row with more than one cell is one, and
    # below a row of spanning headers so is the next.
    spanning <- seq_len(nr) %in% cells$row[cells$span > 1L] & !full
    first <- match(FALSE, full, 0L)
    head <- seq_len(nr) <= first
    if (first > 0L) {
      head <- seq_len(nr) <= first + match(FALSE, spanning[first:nr], 1L) - 1L
    }
  }

  # Full lines above the first row of labels are titles; those below the last
  # row of cells are notes.
  if (nc > 1L) {
    first <- match(FALSE, full | !head, sum(head) + 1L)
    title <- head & seq_len(nr) < first
    last <- max(which(!full), 0L)
    note <- !head & seq_len(nr) > last
  } else {
    title <- seq_len(nr) < sum(head)
    note <- logical(nr)
  }
  line <- \(on) cells$text[cells$row %in% which(on)]
  titles <- c(before, line(title))
  if (!any(nzchar(.clean_text(titles)))) {
    # SAS prints its titles in the page header.
    titles <- top
  }
  notes <- c(line(note), after)
  labels <- which(head & !title)
  body <- which(!head & !note)

  grid <- matrix("", nr, nc)
  grid[cbind(cells$row, cells$col)] <- cells$text
  grid[] <- .drop_marks(grid, notes)
  spans <- cells[cells$span > 1L & cells$row %in% labels, ]
  over <- grid
  for (k in seq_len(nrow(spans))) {
    at <- spans$col[[k]] +
      seq_len(min(spans$span[[k]], nc - spans$col[[k]] + 1L))
    at <- at - 1L
    over[spans$row[[k]], at] <- grid[spans$row[[k]], spans$col[[k]]]
  }
  list(
    body = grid[body, , drop = FALSE],
    header = over[labels, , drop = FALSE],
    titles = .clean_text(titles[nzchar(.clean_text(titles))]),
    notes = .clean_text(notes[nzchar(.clean_text(notes))]),
    confidence = if (marked) "high" else "medium"
  )
}

# Remove a raised mark when a note starts with it; keep other raised text.
.drop_marks <- function(text, notes) {
  at <- grep(.raised[[1L]], text, fixed = TRUE)
  if (length(at) > 0L) {
    # The mark of a note is its first word, or its raised start.
    marks <- unique(c(
      sub("[ \t\u00a0].*$", "", gsub(.private, "", notes)),
      .clean_text(sub(
        paste0("^", .raised[[1L]], "([^", .raised[[2L]], "]*).*"),
        "\\1",
        notes
      ))
    ))
    pattern <- paste0(
      " ?",
      .raised[[1L]],
      "[^",
      .raised[[2L]],
      "]*",
      .raised[[2L]]
    )
    found <- gregexpr(pattern, text[at])
    regmatches(text[at], found) <- lapply(regmatches(text[at], found), \(m) {
      own <- strsplit(.clean_text(m), "[, ]+")
      m[vapply(own, \(o) length(o) > 0L && all(o %in% marks), NA)] <- ""
      m
    })
  }
  .clean_text(text)
}

# Titles without what changes from page to page.
.title_key <- function(titles) {
  continued <- "[[:space:]]*[(]?(continued|cont[.'\u2019]?d?)[)]?[[:space:]]*$"
  line <- sub(continued, "", titles, ignore.case = TRUE)
  line[nzchar(line) & !grepl("^page [0-9]+( of [0-9]+)?$", line, TRUE)]
}

# The parts of a table on several pages are one table again: first the rows
# under the same header, then the sets of columns beside the same labels.
.join_pages <- function(tables) {
  tables <- Filter(Negate(is.null), tables)
  if (length(tables) < 2L) {
    return(tables)
  }
  key <- vapply(
    tables,
    \(t) paste(.title_key(t$titles), collapse = "\n"),
    ""
  )
  run <- cumsum(c(TRUE, key[-1L] != key[-length(key)] | key[-1L] == ""))
  out <- lapply(split(tables, run), \(parts) {
    head <- vapply(
      parts,
      \(t) {
        paste(
          dim(t$header)[[2L]],
          paste(t$header, collapse = "\r"),
          sep = "\r"
        )
      },
      ""
    )
    parts <- lapply(split(parts, factor(head, unique(head))), \(same) {
      one <- same[[1L]]
      one$body <- do.call(rbind, lapply(same, `[[`, "body"))
      one$notes <- unique(unlist(lapply(same, `[[`, "notes")))
      one
    })
    Reduce(.join_columns, unname(parts), accumulate = FALSE, init = list())
  })
  unlist(unname(out), recursive = FALSE)
}

.join_columns <- function(done, part) {
  last <- if (length(done) > 0L) done[[length(done)]]
  if (
    !is.null(last) &&
      nrow(last$body) == nrow(part$body) &&
      nrow(part$body) > 0L
  ) {
    # How many columns at the left are the same on both pages?
    n <- min(ncol(last$body), ncol(part$body))
    low <- \(t, j) t$header[nrow(t$header), j]
    same <- vapply(
      seq_len(n),
      \(j) {
        identical(last$body[, j], part$body[, j]) &&
          identical(low(last, j), low(part, j))
      },
      NA
    )
    stub <- match(FALSE, same, n + 1L) - 1L
    if (stub < ncol(part$body)) {
      rest <- setdiff(seq_len(ncol(part$body)), seq_len(stub))
      deep <- max(nrow(last$header), nrow(part$header))
      pad <- \(h) rbind(matrix("", deep - nrow(h), ncol(h)), h)
      last$header <- cbind(
        pad(last$header),
        pad(part$header)[, rest, drop = FALSE]
      )
      last$body <- cbind(last$body, part$body[, rest, drop = FALSE])
      last$notes <- unique(c(last$notes, part$notes))
      done[[length(done)]] <- last
      return(done)
    }
  }
  c(done, list(part))
}

.column_names <- function(header, nc) {
  names <- rep("", nc)
  above <- names
  for (row in seq_len(nrow(header))) {
    new <- gsub("\n", " ", header[row, ], fixed = TRUE)
    has <- nzchar(new) & new != names
    above[has] <- names[has]
    names[has] <- new[has]
  }
  twin <- names %in% names[duplicated(names)] & nzchar(above)
  names[twin] <- paste0(above[twin], ": ", names[twin])
  names[!nzchar(names)] <- paste0("V", seq_len(nc))[!nzchar(names)]
  make.unique(names)
}

.new_tables <- function(tables) {
  frames <- lapply(tables, \(t) {
    out <- as.data.frame(t$body, stringsAsFactors = FALSE)
    names(out) <- .column_names(t$header, ncol(t$body))
    out
  })
  field <- \(name) lapply(tables, `[[`, name)
  details <- data.frame(
    rows = vapply(frames, nrow, 1L),
    columns = vapply(frames, ncol, 1L),
    confidence = vapply(tables, `[[`, "", "confidence")
  )
  details$titles <- field("titles")
  details$header <- field("header")
  details$notes <- field("notes")
  structure(frames, details = details, class = "tblsave_tables")
}

#' @export
`[.tblsave_tables` <- function(x, i) {
  at <- seq_along(x)[i]
  structure(
    unclass(x)[at],
    details = attr(x, "details")[at, , drop = FALSE],
    class = "tblsave_tables"
  )
}

#' @export
print.tblsave_tables <- function(x, ...) {
  details <- attr(x, "details")
  cat(cli::pluralize("{length(x)} table{?s}"), "\n", sep = "")
  for (k in seq_along(x)) {
    title <- details$titles[[k]]
    cat(
      sprintf(
        "[[%d]] %s: %d x %d, confidence %s\n",
        k,
        if (length(title) > 0L) {
          paste(title, collapse = " / ")
        } else {
          "(no title)"
        },
        details$rows[[k]],
        details$columns[[k]],
        details$confidence[[k]]
      )
    )
  }
  invisible(x)
}
