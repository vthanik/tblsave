# read_pdf.R: the cells of a PDF file, for read_tables().
#
# A PDF holds words with positions and no cells. Words become lines and lines
# become rows by the distance between them; columns are the strips of the page
# that no line of the table crosses. tabular's own PDFs, and others with room
# between the columns, come back whole. Anything denser may not, which is why
# the confidence is always "low".

.read_pdf <- function(file, call) {
  .need("pdftools", "3.4.0", call)
  pages <- tryCatch(
    suppressMessages(pdftools::pdf_data(file, font_info = TRUE)),
    error = \(e) {
      .stop_read(
        c(
          "The PDF cannot be opened.",
          "i" = "It is damaged, or it needs a password."
        ),
        call
      )
    }
  )
  bytes <- readBin(file, "raw", file.size(file))
  drawn <- length(grepRaw("/Subtype ?/(Image|Form)", bytes)) > 0L
  words <- vapply(pages, NROW, 1L)
  if (sum(words) == 0L) {
    .stop_read(
      c(
        "The PDF has no text.",
        "i" = "Scanned pages are pictures, and pictures cannot be read."
      ),
      call
    )
  }
  # Some fonts name the wrong characters for these.
  pages <- lapply(pages, \(page) {
    page$text <- chartr("\ufd3e\ufd3f\u037e", "();", page$text)
    page
  })
  wide <- pdftools::pdf_pagesize(file)$width
  size <- stats::median(unlist(lapply(pages, `[[`, "font_size")))
  found <- lapply(seq_along(pages), \(k) {
    if (words[[k]] > 0L) {
      .pdf_page(as.data.frame(pages[[k]]), size, wide[[k]] / 2)
    }
  })
  # Pages with the same titles and headers are one table, whose columns stand
  # at the same places: look for them on all its pages together.
  key <- vapply(found, \(p) if (is.null(p)) "" else p$key, "")
  runs <- split(
    seq_along(found),
    cumsum(c(TRUE, key[-1L] != key[-length(key)]))
  )
  tables <- lapply(runs, \(k) {
    if (is.null(found[[k[[1L]]]])) found[k] else .pdf_tables(found[k])
  })
  tables <- unlist(unname(tables), recursive = FALSE)
  # A page without a table in a file with drawings holds a figure.
  none <- vapply(tables, is.null, NA)
  list(tables = tables, figures = if (drawn) sum(none) else 0L)
}

# The rows of one page and where its table starts and ends; NULL without one.
# `size` is the usual font size of the file, `middle` that of the page.
.pdf_page <- function(words, size, middle) {
  size <- max(size, stats::median(words$font_size))
  words$left <- words$x
  words$right <- words$x + words$width
  lines <- .pdf_lines(words, size)
  nl <- max(lines$line)
  chunks <- .pdf_chunks(lines, size)
  count <- tabulate(chunks$line, nl)
  base <- vapply(split(lines$base, lines$line), max, 0)
  gap <- c(diff(base), Inf)
  text <- vapply(split(chunks$text, chunks$line), paste, "", collapse = " ")

  # Page bands: a page number, or text at both sides away from the rest.
  paged <- grepl("\\bpage +[0-9]+\\b", text, ignore.case = TRUE)
  band <- logical(nl)
  band[[1L]] <- paged[[1L]] ||
    (count[[1L]] > 1L && gap[[1L]] > 1.7 * size && c(count, 1L)[[2L]] == 1L)
  if (nl > 1L) {
    band[[nl]] <- paged[[nl]] ||
      (count[[nl]] > 1L &&
        gap[[nl - 1L]] > 2 * size &&
        count[[nl - 1L]] == 1L)
  }
  many <- which(count > 1L & !band)
  if (length(many) < 2L) {
    return(NULL)
  }
  # So is a line that starts left of the table and does not end inside it.
  left <- vapply(split(chunks$left, chunks$line), min, 0)
  right <- vapply(split(chunks$right, chunks$line), max, 0)
  core <- many[count[many] >= max(count[many]) / 2]
  side <- c(min(left[core]), max(right[core]))
  band[many] <- left[many] < side[[1L]] - size &
    (right[many] > side[[2L]] + size | right[many] < side[[1L]])
  many <- many[!band[many]]
  first <- min(many)
  last <- max(many)
  # A lone spanning header stands over some of the columns; a title stands in
  # the middle or at the left.
  side <- c(min(left[many]), max(right[many]))
  while (first > 1L && !band[[first - 1L]]) {
    one <- chunks[chunks$line == first - 1L, ]
    center <- (one$left + one$right) / 2
    if (
      one$left < side[[1L]] + size ||
        abs(center - mean(side)) < size ||
        abs(center - middle) < size / 4
    ) {
      break
    }
    first <- first - 1L
  }
  # The end of a wrapped cell stands close below, away from the left side.
  while (last < nl && !band[[last + 1L]] && gap[[last]] < 1.35 * size) {
    if (
      count[[last + 1L]] > 1L ||
        left[[last + 1L]] < side[[1L]] + size ||
        abs((left[[last + 1L]] + right[[last + 1L]]) / 2 - middle) < size
    ) {
      break
    }
    last <- last + 1L
  }
  inside <- first:last
  # Text spread over a drawing has few lines that look like rows.
  if (length(many) < length(inside) / 3) {
    return(NULL)
  }

  # Lines closer than the usual distance of rows are one row. Where all lines
  # are equally far apart, each is a row.
  step <- gap[inside[-length(inside)]]
  blank <- step > 2.2 * size & !all(step > 2.2 * size)
  near <- step < 1.35 * size &
    step < 0.85 * stats::quantile(step[!blank], 0.9, names = FALSE)
  row <- cumsum(c(TRUE, !near))
  # A single line of text next to a full line is wrapped text, not a heading.
  bold <- vapply(
    split(
      grepl("bold|black|heavy|semibold", lines$font_name, TRUE),
      lines$line
    ),
    all,
    NA
  )
  plain <- match(FALSE, bold[inside], length(inside) + 1L)
  labelled <- which(count[inside] > 1L & seq_along(inside) < plain)
  # A bold row of numbers is a row of the table.
  number <- "^[0-9][0-9.,]*%?( ?[(/[].*)?$"
  values <- vapply(
    split(grepl(number, chunks$text), chunks$line),
    \(x) sum(x) >= length(x) / 2,
    NA
  )[inside[labelled]]
  if (any(values[-1L])) {
    labelled <- labelled[seq_len(which(values[-1L])[[1L]])]
    plain <- min(plain, length(inside))
  }
  head <- if (length(labelled) > 0L && plain <= length(inside)) {
    row[[max(labelled)]]
  } else {
    1L
  }
  if (head == 1L && max(row) > 2L) {
    # Below a row of spanning headers comes one of labels, bold or not.
    most <- \(k) max(count[inside[row == k]])
    second <- chunks$text[chunks$line %in% inside[row == 2L]]
    if (
      most(2L) > 1.5 * most(1L) &&
        mean(grepl("^[(,]? *-?[0-9]", second)) < 0.4
    ) {
      head <- 2L
    }
  }

  at <- lines$line %in% inside
  lines <- lines[at, ]
  chunks <- chunks[chunks$line %in% inside, ]
  chunks$row <- row[chunks$line - first + 1L]
  lines$row <- row[lines$line - first + 1L]
  # The labels stand over the values; the texts of a drawing do not.
  label <- chunks[chunks$row <= head, ]
  value <- chunks[chunks$row > head & count[chunks$line] > 1L, ]
  over <- outer(label$left, value$right, `<`) &
    outer(label$right, value$left, `>`)
  if (!any(over)) {
    return(NULL)
  }
  others <- \(on) unname(text[on & !band])
  titles <- others(seq_len(nl) < first)
  list(
    lines = lines,
    chunks = chunks,
    shaping = chunks[chunks$row >= head & count[chunks$line] > 1L, ],
    head = head,
    size = size,
    titles = titles,
    notes = others(seq_len(nl) > last),
    key = paste(
      c(.title_key(titles), chunks$text[chunks$row <= head]),
      collapse = "\r"
    )
  )
}

.pdf_tables <- function(pages) {
  cols <- .pdf_columns(
    do.call(rbind, lapply(pages, `[[`, "shaping")),
    pages[[1L]]$size
  )
  if (nrow(cols) < 2L) {
    return(vector("list", length(pages)))
  }
  parts <- lapply(pages, \(p) {
    .shape_table(
      .pdf_cells(p$lines, p$chunks, cols, p$head),
      nrow(cols),
      p$titles,
      p$notes
    ) |>
      replace("confidence", list("low"))
  })
  # One table: its first page takes the rows of the others.
  head <- vapply(parts, \(t) paste(t$header, collapse = "\r"), "")
  if (length(parts) > 1L && length(unique(head)) == 1L) {
    parts[[1L]]$body <- do.call(rbind, lapply(parts, `[[`, "body"))
    parts[[1L]]$notes <- unique(unlist(lapply(parts, `[[`, "notes")))
    parts <- parts[1L]
  }
  parts
}

# Give each word its line. A small word beside larger ones is raised or
# lowered text and belongs to the line it touches.
.pdf_lines <- function(words, size) {
  words$base <- words$y + words$height
  small <- words$font_size < 0.8 * size
  main <- which(!small)
  if (length(main) == 0L) {
    main <- seq_len(nrow(words))
    small[] <- FALSE
  }
  order <- main[order(words$base[main])]
  line <- cumsum(c(TRUE, diff(words$base[order]) > 0.35 * size))
  words$line <- NA_integer_
  words$line[order] <- line
  base <- vapply(split(words$base[order], line), stats::median, 0)
  raised <- logical(nrow(words))
  for (k in which(small)) {
    off <- base - words$base[[k]]
    near <- which.min(abs(off))
    beside <- main[words$line[main] == near]
    touches <- any(abs(words$right[beside] - words$left[[k]]) < 0.4 * size)
    if (abs(off[[near]]) < 0.8 * size && touches) {
      words$line[[k]] <- near
      raised[[k]] <- off[[near]] > 0
    }
  }
  # Small text on a line of its own, such as notes in a smaller font.
  rest <- which(is.na(words$line))
  if (length(rest) > 0L) {
    order <- rest[order(words$base[rest])]
    own <- cumsum(c(TRUE, diff(words$base[order]) > 0.35 * size))
    words$line[order] <- own + length(base)
  }
  level <- vapply(split(words$base, words$line), stats::median, 0)
  words$line <- match(words$line, as.integer(names(level))[order(level)])
  words$text[raised] <- paste0(
    .raised[[1L]],
    words$text[raised],
    .raised[[2L]]
  )
  words$raised <- raised
  words[order(words$line, words$left), ]
}

# Words with no more than a space between them. Places are whole points, so
# half a point more is still a space.
.pdf_chunks <- function(lines, size) {
  n <- nrow(lines)
  space <- c(Inf, lines$left[-1L] - lines$right[-n])
  start <- c(TRUE, diff(lines$line) != 0L) | space > 0.75 * size + 0.5
  id <- cumsum(start)
  between <- ifelse(start | space < 0.12 * size | lines$raised, "", " ")
  data.frame(
    line = lines$line[start],
    left = vapply(split(lines$left, id), min, 0),
    right = vapply(split(lines$right, id), max, 0),
    text = vapply(
      split(paste0(between, lines$text), id),
      paste,
      "",
      collapse = ""
    )
  )
}

# The strips that text covers in any line, from left to right.
.pdf_columns <- function(chunks, size) {
  chunks <- chunks[order(chunks$left), ]
  reach <- cummax(chunks$right)
  start <- c(
    TRUE,
    chunks$left[-1L] - reach[-nrow(chunks)] > 0.75 * size + 0.5
  )
  data.frame(
    left = chunks$left[start],
    right = reach[c(which(start)[-1L] - 1L, nrow(chunks))]
  )
}

.pdf_cells <- function(lines, chunks, cols, head) {
  nc <- nrow(cols)
  edge <- (cols$left[-1L] + cols$right[-nc]) / 2
  middle <- (cols$left + cols$right) / 2
  # Headers over several columns stand in the middle of them.
  over <- chunks[chunks$row < head, ]
  spanning <- lapply(seq_len(nrow(over)), \(k) {
    from <- findInterval(over$left[[k]], edge) + 1L
    to <- findInterval(over$right[[k]], edge) + 1L
    sets <- expand.grid(a = seq_len(from), b = to:nc)
    off <- abs(
      (cols$left[sets$a] + cols$right[sets$b]) /
        2 -
        (over$left[[k]] + over$right[[k]]) / 2
    )
    best <- sets[order(round(off / 4), sets$b - sets$a)[[1L]], ]
    data.frame(
      row = over$row[[k]],
      col = best$a,
      span = best$b - best$a + 1L,
      text = over$text[[k]]
    )
  })
  # The lines of one label: their columns overlap.
  spanning <- do.call(rbind, spanning)
  k <- 1L
  while (k < NROW(spanning)) {
    a <- spanning[k, ]
    end <- spanning$col + spanning$span
    same <- which(
      seq_along(end) > k &
        spanning$row == a$row &
        spanning$col < a$col + a$span &
        end > a$col
    )
    if (length(same) == 0L) {
      k <- k + 1L
      next
    }
    all <- c(k, same)
    spanning$text[[k]] <- paste(spanning$text[all], collapse = "\n")
    spanning$col[[k]] <- min(spanning$col[all])
    spanning$span[[k]] <- max(end[all]) - spanning$col[[k]]
    spanning <- spanning[-same, ]
  }
  below <- lines[lines$row >= head, ]
  below$col <- findInterval((below$left + below$right) / 2, edge) + 1L
  # One run of text over several columns stays together, in its first column.
  wide <- chunks[
    chunks$row >= head &
      chunks$right > c(edge, Inf)[findInterval(chunks$left, edge) + 1L],
  ]
  for (k in seq_len(nrow(wide))) {
    on <- below$line == wide$line[[k]] &
      below$left >= wide$left[[k]] - 0.01 &
      below$right <= wide$right[[k]] + 0.01
    below$col[on] <- findInterval(wide$left[[k]], edge) + 1L
  }
  key <- paste(below$row, below$col)
  part <- split(below, factor(key, unique(key)))
  body <- lapply(part, \(p) {
    gap <- c(Inf, p$left[-1L] - p$right[-nrow(p)])
    new <- c(FALSE, diff(p$line) != 0L)
    glue <- ifelse(
      new,
      "\n",
      ifelse(gap < 0.12 * p$font_size | p$raised, "", " ")
    )
    glue[[1L]] <- ""
    data.frame(
      row = p$row[[1L]],
      col = p$col[[1L]],
      span = 1L,
      text = paste0(glue, p$text, collapse = "")
    )
  })
  body <- do.call(rbind, unname(body))
  # Gaps that line up numbers look like spaces: "( 8.1)", "40 , 110".
  body$text <- gsub(
    "([(\\[]) +(?=[-<]?[.0-9])",
    "\\1",
    body$text,
    perl = TRUE
  )
  body$text <- gsub("(?<=[0-9%]) +(?=[]),;])", "", body$text, perl = TRUE)
  cells <- rbind(spanning, body)
  cells <- cells[order(cells$row, cells$col), ]
  cells$header <- cells$row <= head
  cells
}
