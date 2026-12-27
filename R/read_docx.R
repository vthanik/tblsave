# read_docx.R: the cells of a Word file, for read_tables().
#
# The parts of the archive are read into memory by their fixed names, so no
# path inside it is ever used, and no entity or DTD is accepted.

.docx_part <- function(file, name, sizes, call) {
  if (!name %in% names(sizes)) {
    return(NULL)
  }
  con <- unz(file, name, "rb")
  on.exit(close(con))
  # A size in the archive may be wrong, so the limit is on what is read.
  size <- min(sizes[[name]], .read_limit)
  bytes <- tryCatch(
    readBin(con, "raw", size + 1),
    error = \(e) raw(),
    warning = \(w) raw()
  )
  if (length(bytes) > size) {
    .stop_read("The file is larger inside than it says.", call)
  }
  if (length(grepRaw("<!DOCTYPE", bytes, fixed = TRUE)) > 0L) {
    .stop_read(
      "The file has a document type, which a Word file never has.",
      call
    )
  }
  tryCatch(
    xml2::read_xml(bytes, options = c("NOBLANKS", "NONET")),
    error = \(e) {
      .stop_read("The file is damaged: a part cannot be read.", call)
    }
  )
}

.word_ns <- c(
  w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main",
  mc = "http://schemas.openxmlformats.org/markup-compatibility/2006"
)

.find <- function(x, path, ...) {
  xml2::xml_find_all(x, path, ns = .word_ns, ...)
}

.is <- function(x, path) {
  xml2::xml_find_lgl(x, paste0("boolean(", path, ")"), ns = .word_ns)
}

.read_docx <- function(file, call) {
  list <- tryCatch(
    utils::unzip(file, list = TRUE),
    error = \(e) NULL,
    warning = \(w) NULL
  )
  if (is.null(list) || !"word/document.xml" %in% list$Name) {
    .stop_read(
      c(
        "The file is damaged, or it is not a Word document.",
        "i" = "An archive without {.file word/document.xml} was found."
      ),
      call
    )
  }
  if (sum(list$Length) > .read_limit) {
    .stop_read("The file is larger than {(.read_limit / 1e6)} MB.", call)
  }
  sizes <- stats::setNames(list$Length, list$Name)
  doc <- .docx_part(file, "word/document.xml", sizes, call)
  links <- .docx_part(file, "word/_rels/document.xml.rels", sizes, call)
  .docx_prepare(doc)

  blocks <- .find(
    doc,
    paste(
      "//w:body//w:tbl[not(ancestor::w:tbl)]",
      "//w:body//w:p[not(ancestor::w:tbl) and not(ancestor::w:txbxContent)]",
      sep = " | "
    )
  )
  is_table <- xml2::xml_name(blocks) == "tbl"
  text <- rep("", length(blocks))
  text[!is_table] <- xml2::xml_text(blocks[!is_table])
  breaks <- .is(blocks, "self::w:p/w:pPr/w:sectPr")
  figures <- sum(lengths(regmatches(text, gregexpr(.picture, text))))

  # Section properties stand at the end of their section.
  sections <- .find(doc, "//w:body//w:p/w:pPr/w:sectPr | //w:body/w:sectPr")
  notes <- .docx_bands("footer", sections, links, file, sizes, call)
  tops <- .docx_bands("header", sections, links, file, sizes, call)
  section <- cumsum(c(0L, breaks))[seq_along(blocks)] + 1L

  tables <- vector("list", length(blocks))
  last <- 0L
  for (k in which(is_table)) {
    cells <- .docx_cells(blocks[[k]])
    lines <- .lines_above(text, last, k, breaks)
    last <- k
    if (is.null(cells)) {
      next
    }
    if (.is_figure(cells$text)) {
      figures <- figures + 1L
      next
    }
    own <- \(x) if (section[[k]] <= length(x)) x[[section[[k]]]]
    tables[[k]] <- .shape_tables(cells, lines, own(notes), own(tops))
  }
  list(tables = unlist(tables, recursive = FALSE), figures = figures)
}

# Turn what is not text, but prints, into text; drop what does not print.
.docx_prepare <- function(doc) {
  drop <- paste(
    "//w:instrText | //w:delText | //w:del | //w:moveFrom | //w:r[w:rPr/w:vanish]",
    "| //mc:Fallback | //w:drawing/* | //w:pict/* | //w:object/*"
  )
  xml2::xml_remove(.find(doc, drop))
  set <- \(path, text) {
    nodes <- .find(doc, path)
    if (length(nodes) > 0L) xml2::xml_set_text(nodes, text)
  }
  set("//w:r/w:tab", "\t")
  set("//w:r/w:br | //w:r/w:cr", "\n")
  set("//w:r/w:noBreakHyphen", "-")
  set("//w:r/w:drawing | //w:r/w:pict | //w:r/w:object", .picture)
  raised <- .find(
    doc,
    "//w:r[w:rPr/w:vertAlign[@w:val = 'superscript']]/w:t"
  )
  if (length(raised) > 0L) {
    xml2::xml_set_text(
      raised,
      paste0(.raised[[1L]], xml2::xml_text(raised), .raised[[2L]])
    )
  }
  more <- .find(doc, "//w:tc//w:p[following-sibling::w:p]")
  if (length(more) > 0L) {
    xml2::xml_add_child(more, "t", "\n")
  }
  invisible(doc)
}

.docx_cells <- function(table) {
  rows <- .find(table, "./w:tr | ./w:sdt/w:sdtContent/w:tr")
  nodes <- .find(rows, "./w:tc | ./w:sdt/w:sdtContent/w:tc", flatten = FALSE)
  count <- lengths(nodes)
  if (sum(count) == 0L) {
    return(NULL)
  }
  cells <- .find(rows, "./w:tc | ./w:sdt/w:sdtContent/w:tc")
  row <- rep(seq_along(rows), count)
  whole <- \(x, path, default) {
    value <- suppressWarnings(as.integer(
      xml2::xml_attr(xml2::xml_find_first(x, path, ns = .word_ns), "val")
    ))
    # Not more columns than Word allows, whatever the file says.
    ifelse(is.na(value) | value < 0L, default, pmin(value, 63L))
  }
  span <- pmax(whole(cells, "./w:tcPr/w:gridSpan", 1L), 1L)
  before <- whole(rows, "./w:trPr/w:gridBefore", 0L)
  start <- unlist(lapply(split(span, row), \(s) {
    cumsum(c(0L, s))[seq_along(s)]
  }))
  merged <- .is(
    cells,
    "./w:tcPr/w:vMerge[not(@w:val) or @w:val = 'continue'] | ./w:tcPr/w:hMerge[not(@w:val) or @w:val = 'continue']"
  )
  mark <- "./w:trPr/w:tblHeader[not(@w:val) or (@w:val != '0' and @w:val != 'false' and @w:val != 'off')]"
  text <- xml2::xml_text(cells)
  text[merged] <- ""
  data.frame(
    row = row,
    col = start + before[row] + 1L,
    span = span,
    text = text,
    header = .is(rows, mark)[row],
    row.names = NULL
  )
}

# The lines in the header or footer of the page, for each section.
.docx_bands <- function(kind, sections, links, file, sizes, call) {
  known <- list()
  now <- NULL
  out <- vector("list", length(sections))
  for (k in seq_along(sections)) {
    refs <- .find(sections[[k]], paste0("./w:", kind, "Reference"))
    ids <- xml2::xml_attr(refs, "id")
    if (length(ids) > 0L && !is.null(links)) {
      all <- xml2::xml_children(links)
      target <- xml2::xml_attr(all, "Target")[match(
        ids,
        xml2::xml_attr(all, "Id")
      )]
      now <- unlist(lapply(target[!is.na(target)], \(one) {
        name <- if (startsWith(one, "/")) {
          sub("^/", "", one)
        } else {
          paste0("word/", one)
        }
        if (is.null(known[[name]])) {
          part <- .docx_part(file, name, sizes, call)
          known[[name]] <<- if (is.null(part)) {
            ""
          } else {
            .docx_prepare(part)
            .foot_lines(
              xml2::xml_text(.find(part, "/*/w:p | /*/w:sdt//w:p")),
              lapply(.find(part, "//w:tbl//w:tr"), \(r) {
                xml2::xml_text(.find(r, "./w:tc"))
              })
            )
          }
        }
        known[[name]]
      }))
    }
    if (!is.null(now)) {
      out[[k]] <- unique(now)
    }
  }
  out
}

# ---------------------------------------------------------------------
# Shared by the readers
# ---------------------------------------------------------------------

# A picture and nothing else: a figure in its frame, not a table.
.is_figure <- function(text) {
  any(grepl(.picture, text, fixed = TRUE)) && !any(nzchar(.clean_text(text)))
}

# The lines right above table `k`: the last run of lines with text, not
# further up than the last table or section break.
.lines_above <- function(text, last, k, breaks) {
  from <- max(last, which(breaks[seq_len(k - 1L)]), 0L)
  at <- seq_len(k - 1L)
  at <- at[at > from]
  has <- nzchar(.clean_text(text[at]))
  if (!any(has)) {
    return(character())
  }
  end <- max(which(has))
  start <- max(which(!has & seq_along(has) < end), 0L) + 1L
  text[at[start:end]]
}

# Lines at the foot of a page: paragraphs, and table rows with one cell. A row
# with more cells is a page band, such as a program name beside a date.
.foot_lines <- function(paragraphs, rows) {
  one <- vapply(rows, \(r) length(r) == 1L, NA)
  out <- unlist(strsplit(
    as.character(c(paragraphs, unlist(rows[one]))),
    "\n",
    fixed = TRUE
  ))
  as.character(out[nzchar(.clean_text(out))])
}
