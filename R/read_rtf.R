# read_rtf.R: the cells of an RTF file, for read_tables().
#
# The file is cut into tokens (control words, braces, text) and read by
# position: which tokens print, which row and cell they belong to, and where
# the row says its cells end. Written from the RTF 1.9.1 specification.

.read_rtf <- function(file, call) {
  bytes <- readBin(file, "raw", file.size(file))
  bytes <- .rtf_drop_binary(bytes)
  bytes <- bytes[bytes != as.raw(0L)]
  source <- rawToChar(bytes)
  Encoding(source) <- "bytes"
  tokens <- .rtf_tokens(source)
  if (sum(tokens$open) != sum(tokens$close)) {
    .stop_read(
      "The file is damaged: it ends too early, or braces are missing.",
      call
    )
  }

  # Headers and footers are texts of their own, for the section they stand in.
  # Those for first or even pages only repeat them.
  bands <- lapply(c(top = "header", foot = "footer"), \(word) {
    groups <- .rtf_groups(tokens, word)
    groups$lines <- lapply(seq_len(nrow(groups)), \(k) {
      inside <- seq(
        groups$from[[k]] + 1L,
        length.out = groups$to[[k]] - groups$from[[k]] - 1L
      )
      page <- .rtf_blocks(.rtf_text(tokens[inside, ]))
      rows <- lapply(page$cells[page$table], \(c) split(c$text, c$row))
      .foot_lines(page$text[!page$table], unlist(rows, recursive = FALSE))
    })
    groups
  })
  band <- function(name, at) {
    own <- utils::tail(which(bands[[name]]$at < at), 1L)
    if (length(own) > 0L) bands[[name]]$lines[[own]]
  }

  page <- .rtf_blocks(.rtf_text(tokens))
  figures <- sum(lengths(regmatches(
    page$text[!page$table],
    gregexpr(.picture, page$text[!page$table])
  )))
  sections <- tokens$at[tokens$word %in% c("sect", "sectd")]
  tables <- vector("list", length(page$table))
  last <- 0L
  for (k in which(page$table)) {
    before <- page$at[seq_len(k)]
    breaks <- c(
      FALSE,
      findInterval(before[-1L], sections) !=
        findInterval(before[-k], sections)
    )
    # A break stands before the block, `.lines_above()` counts it after one.
    lines <- .lines_above(page$text, last, k, c(breaks[-1L], FALSE))
    last <- k
    cells <- page$cells[[k]]
    if (.is_figure(cells$text)) {
      figures <- figures + 1L
      next
    }
    tables[[k]] <- .shape_tables(
      cells,
      lines,
      band("foot", page$at[[k]]),
      band("top", page$at[[k]])
    )
  }
  list(tables = unlist(tables, recursive = FALSE), figures = figures)
}

# `\binN` is followed by N bytes of anything, also braces.
.rtf_drop_binary <- function(bytes) {
  at <- grepRaw("\\\\bin[0-9]+ ?", bytes, all = TRUE, value = FALSE)
  if (length(at) == 0L) {
    return(bytes)
  }
  keep <- rep(TRUE, length(bytes))
  end <- 0
  for (from in at) {
    if (from <= end) {
      next
    }
    head <- rawToChar(bytes[from:min(from + 15, length(bytes))])
    word <- regmatches(
      head,
      regexpr("^\\\\bin[0-9]+ ?", head, useBytes = TRUE)
    )
    size <- as.numeric(gsub("[^0-9]", "", word))
    end <- min(from + nchar(word, "bytes") - 1 + size, length(bytes))
    keep[from:end] <- FALSE
  }
  bytes[keep]
}

.rtf_tokens <- function(source) {
  pattern <- paste(
    "\\\\'[0-9a-fA-F]{2}",
    "\\\\[a-zA-Z]+-?[0-9]* ?",
    "\\\\[^a-zA-Z']",
    "[{}]",
    "[^\\\\{}\r\n]+",
    sep = "|"
  )
  found <- gregexpr(pattern, source, perl = TRUE, useBytes = TRUE)
  token <- regmatches(source, found)[[1L]]
  control <- startsWith(token, "\\")
  word <- rep("", length(token))
  word[control] <- sub(
    "(?s)^\\\\([a-zA-Z]+|.).*$",
    "\\1",
    token[control],
    useBytes = TRUE,
    perl = TRUE
  )
  value <- rep(NA_real_, length(token))
  number <- control & grepl("^\\\\[a-zA-Z]+-?[0-9]", token, useBytes = TRUE)
  value[number] <- as.numeric(gsub(
    "^\\\\[a-zA-Z]+| $",
    "",
    token[number],
    useBytes = TRUE
  ))
  # A backslash at the end of a line ends the paragraph.
  word[word %in% c("\n", "\r")] <- "par"
  open <- token == "{"
  close <- token == "}"
  data.frame(
    at = seq_along(token),
    token = token,
    word = word,
    value = value,
    open = open,
    close = close,
    group = cumsum(open) - cumsum(close) + close,
    # Text outside any control word.
    plain = !control & !open & !close
  )
}

# Where the group around each token ends. Groups are pairs of braces: the
# n-th "{" of a level closes at the n-th "}" of that level.
.rtf_ends <- function(tokens) {
  ends <- rep(NA_integer_, nrow(tokens))
  open <- which(tokens$open)
  close <- which(tokens$close)
  open <- open[order(tokens$group[open], open)]
  close <- close[order(tokens$group[close], close)]
  ends[open] <- close
  ends
}

# The groups that start with one of `words`, also after `\*`.
.rtf_groups <- function(tokens, words) {
  ends <- .rtf_ends(tokens)
  open <- which(tokens$open)
  first <- tokens$word[pmin(open + 1L, nrow(tokens))]
  star <- first == "*"
  first[star] <- tokens$word[pmin(open[star] + 2L, nrow(tokens))]
  open <- open[first %in% words]
  data.frame(from = open, to = ends[open], at = tokens$at[open])
}

.rtf_hidden <- c(
  "fonttbl",
  "colortbl",
  "stylesheet",
  "info",
  "fldinst",
  "header",
  "headerl",
  "headerr",
  "headerf",
  "footer",
  "footerl",
  "footerr",
  "footerf",
  "footnote",
  "nonshppict",
  "object",
  "datafield",
  "bkmkstart",
  "bkmkend",
  "listtext",
  "pntext",
  "deleted"
)

.rtf_symbols <- c(
  par = "\n",
  line = "\n",
  softline = "\n",
  tab = "\t",
  "~" = "\u00a0",
  "_" = "-",
  emdash = "\u2014",
  endash = "\u2013",
  bullet = "\u2022",
  lquote = "\u2018",
  rquote = "\u2019",
  ldblquote = "\u201c",
  rdblquote = "\u201d",
  emspace = " ",
  enspace = " ",
  qmspace = " ",
  "\\" = "\\",
  "{" = "{",
  "}" = "}",
  nestcell = "\n",
  nestrow = "\n"
)

# Reduce the tokens to those that print or that shape a table, with their text
# in `text`.
.rtf_text <- function(tokens) {
  n <- nrow(tokens)
  ends <- .rtf_ends(tokens)
  inside <- \(from, to) {
    cumsum(tabulate(from, n + 1L) - tabulate(to + 1L, n + 1L))[seq_len(n)] >
      0L
  }
  # Unknown groups marked `\*` do not print, except the picture of Word.
  open <- which(tokens$open)
  open <- open[open + 2L <= n]
  star <- tokens$word[open + 1L] == "*" & tokens$word[open + 2L] != "shppict"
  known <- tokens$word[open + 1L] %in% .rtf_hidden
  hide <- open[star | known]
  hidden <- inside(hide, ends[hide])
  picture <- .rtf_groups(tokens, "pict")
  picture <- picture[!hidden[picture$from], ]
  drawn <- inside(picture$from, picture$to)

  text <- rep(NA_character_, n)
  page <- tokens$value[match("ansicpg", tokens$word)]
  page <- if (is.na(page) || page %in% c(0, 1)) 1252 else page
  # A file may name a code page that this computer does not know.
  code <- paste0("CP", page)
  if (
    is.na(suppressWarnings(tryCatch(iconv("a", code, "UTF-8"), error = \(e) {
      NA
    })))
  ) {
    code <- "CP1252"
  }
  decode <- \(x) iconv(x, code, "UTF-8", sub = "?")
  plain <- which(tokens$plain)
  text[plain] <- decode(tokens$token[plain])
  symbol <- match(tokens$word, names(.rtf_symbols))
  text[!is.na(symbol)] <- unname(.rtf_symbols)[symbol[!is.na(symbol)]]

  # `\'e9`: bytes of the code page, one after another for some scripts.
  hex <- which(tokens$word == "'")
  text[hex] <- ""
  uni <- which(tokens$word == "u" & !is.na(tokens$value))
  if (length(uni) > 0L) {
    point <- tokens$value[uni]
    point <- ifelse(point < 0, point + 65536, point)
    text[uni] <- .rtf_unicode(point)
    skip <- .rtf_skips(tokens, uni)
    # The characters after `\uN` are for old programs only.
    for (step in seq_len(max(skip, 0L))) {
      on <- which(skip >= step)
      after <- uni[on] + step
      byte <- after <= n & tokens$word[pmin(after, n)] == "'"
      hex <- setdiff(hex, after[byte])
      # Only the first can be plain text; later ones are inside the same text.
      if (step == 1L) {
        word <- after <= n & tokens$plain[pmin(after, n)]
        at <- after[word]
        text[at] <- substring(text[at], skip[on][word] + 1L)
      }
    }
  }
  if (length(hex) > 0L) {
    run <- cumsum(c(TRUE, diff(hex) != 1L))
    byte <- substring(tokens$token[hex], 3L, 4L)
    joined <- vapply(
      split(byte, run),
      \(b) decode(rawToChar(as.raw(strtoi(b, 16L)))),
      ""
    )
    text[hex[!duplicated(run)]] <- joined
  }

  raised <- .rtf_raised(tokens, ends)
  up <- raised & !is.na(text) & nzchar(text) & tokens$word != "par"
  text[up] <- paste0(.raised[[1L]], text[up], .raised[[2L]])
  text[hidden | drawn] <- NA
  text[picture$from] <- .picture
  shape <- c(
    "cell",
    "row",
    "trowd",
    "trhdr",
    "cellx",
    "clmgf",
    "clmrg",
    "clvmgf",
    "clvmrg",
    "intbl",
    "pard",
    "par",
    "sect",
    "page"
  )
  keep <- !is.na(text) | (tokens$word %in% shape & !hidden)
  out <- tokens[keep, c("at", "word", "value")]
  out$text <- ifelse(is.na(text[keep]), "", text[keep])
  out$word[out$at %in% tokens$at[picture$from]] <- ""
  out
}

# Code points as text; two halves of a pair make one character.
.rtf_unicode <- function(point) {
  high <- point >= 0xD800 & point <= 0xDBFF
  low <- point >= 0xDC00 & point <= 0xDFFF
  out <- character(length(point))
  single <- !high & !low & point > 0 & point <= 0x10FFFF
  out[single] <- vapply(point[single], intToUtf8, "")
  pair <- which(high & c(low[-1L], FALSE))
  out[pair] <- vapply(
    pair,
    \(k) {
      intToUtf8(
        (point[[k]] - 0xD800) * 1024 + point[[k + 1L]] - 0xDC00 + 65536
      )
    },
    ""
  )
  gsub(.private, "", out)
}

# How many characters to skip after each `\uN`: the `\ucN` in force, which ends
# with its group.
.rtf_skips <- function(tokens, uni) {
  set <- which(tokens$word == "uc")
  if (length(set) == 0L) {
    return(rep(1L, length(uni)))
  }
  value <- pmin(ifelse(is.na(tokens$value[set]), 1, tokens$value[set]), 8)
  if (
    length(unique(value)) == 1L &&
      set[[1L]] < uni[[1L]] &&
      tokens$group[[set[[1L]]]] <= 1L
  ) {
    return(rep(value[[1L]], length(uni)))
  }
  events <- sort(c(which(tokens$open | tokens$close), set, uni))
  now <- 1
  stack <- numeric()
  out <- numeric(length(uni))
  given <- numeric(nrow(tokens))
  given[set] <- value
  k <- 0L
  for (e in events) {
    if (tokens$open[[e]]) {
      stack[[length(stack) + 1L]] <- now
    } else if (tokens$close[[e]]) {
      now <- stack[[length(stack)]]
      stack <- stack[-length(stack)]
    } else if (tokens$word[[e]] == "uc") {
      now <- given[[e]]
    } else {
      k <- k + 1L
      out[[k]] <- now
    }
  }
  out
}

# Which tokens are raised: from `\super` to the end of its group, or to what
# switches it off.
.rtf_raised <- function(tokens, ends) {
  n <- nrow(tokens)
  on <- which(tokens$word == "super" & !tokens$value %in% 0)
  if (length(on) == 0L) {
    return(logical(n))
  }
  stop <- c(
    which(
      tokens$word %in%
        c("nosupersub", "plain", "sub") |
        tokens$word == "super" & tokens$value %in% 0
    ),
    n + 1L
  )
  stop <- stop[findInterval(on, stop) + 1L]
  # The next "}" of the token's own level.
  level <- cumsum(tokens$open) - cumsum(tokens$close)
  close <- which(tokens$close)
  by <- split(close, tokens$group[close])
  end <- vapply(
    on,
    \(k) {
      own <- by[[as.character(level[[k]])]]
      c(own[findInterval(k, own) + 1L], n + 1L)[[1L]]
    },
    1
  )
  end[is.na(end)] <- n + 1L
  end <- pmin(end, stop)
  cumsum(tabulate(on, n + 1L) - tabulate(end, n + 1L))[seq_len(n)] > 0L
}

# Paragraphs and tables, in order. `cells` holds the cells of each table.
.rtf_blocks <- function(text) {
  n <- nrow(text)
  ends <- text$word %in% c("cell", "row")
  # A paragraph outside tables ends with `\par`; one inside a cell is followed
  # by the end of the cell, or says `\intbl`.
  shaping <- which(text$word %in% c("cell", "row", "trowd"))
  following <- c(text$word[shaping], "")[
    findInterval(seq_len(n) - 0.5, shaping) + 1L
  ]
  latest <- \(on) cummax(ifelse(on, seq_len(n), 0L))
  in_table <- latest(text$word == "intbl") > latest(text$word == "pard")
  outside <- text$word %in%
    c("par", "sect", "page") &
    following != "cell" &
    !in_table
  # The text of a cell or paragraph runs from the end of the one before.
  mark <- ends | outside
  if (n == 0L || !mark[[n]]) {
    text[n + 1L, ] <- list(
      if (n > 0L) max(text$at) + 1L else 1L,
      "par",
      NA,
      ""
    )
    mark <- c(mark, TRUE)
    outside <- c(outside, TRUE)
    n <- n + 1L
  }
  text$text[outside] <- ""
  piece <- cumsum(c(0L, mark[-n])) + 1L
  marks <- which(mark)
  words <- vapply(split(text$text, piece), paste, "", collapse = "")
  kind <- text$word[marks]
  kind[outside[marks]] <- "par"

  # Rows: the cells between two `\row`.
  row_end <- which(kind == "row")
  row_of <- findInterval(seq_along(kind) - 0.5, row_end) + 1L
  defined <- .rtf_definitions(text, marks[row_end])
  is_cell <- kind == "cell" & row_of <= length(row_end)
  # Neighbouring rows are one table when nothing prints between them.
  prints <- which(
    kind == "par" &
      (nzchar(.clean_text(words)) | grepl(.picture, words, fixed = TRUE))
  )
  breaks <- which(kind == "par" & text$word[marks] %in% c("sect", "page"))
  sections <- findInterval(row_end, sort(c(prints, breaks)))
  table_of <- cumsum(c(TRUE, diff(sections) != 0L))[seq_along(row_end)]

  tables <- lapply(split(seq_along(row_end), table_of), \(rows) {
    .rtf_grid(rows, defined, words, which(is_cell), row_of)
  })
  first <- vapply(split(row_end, table_of), min, 1L)
  par <- which(kind == "par")
  at <- c(text$at[marks[par]], text$at[marks[unname(first)]])
  order <- order(at)
  is_table <- c(logical(length(par)), rep(TRUE, length(tables)))
  list(
    at = at[order],
    table = is_table[order],
    text = c(unname(words[par]), rep("", length(tables)))[order],
    cells = c(vector("list", length(par)), unname(tables))[order]
  )
}

# What each row says about its cells: right edges, merges, repeated header.
# A row without a definition of its own has the one of the row before.
.rtf_definitions <- function(text, row_end) {
  start <- which(text$word == "trowd")
  own <- findInterval(row_end, start)
  from <- c(1L, start)[own + 1L]
  # The definition ends where the next one starts or the row ends.
  lapply(seq_along(row_end), \(k) {
    if (own[[k]] == 0L) {
      return(NULL)
    }
    at <- from[[k]]:row_end[[k]]
    word <- text$word[at]
    edges <- which(word == "cellx")
    of <- \(w) {
      hit <- which(word == w)
      seq_along(edges) %in% (findInterval(hit, edges) + 1L)
    }
    list(
      right = text$value[at][edges],
      joined = of("clmrg"),
      below = of("clvmrg"),
      header = "trhdr" %in% word
    )
  })
}

.rtf_grid <- function(rows, defined, words, cell_at, row_of) {
  parts <- lapply(rows, \(r) {
    d <- defined[[r]]
    own <- words[cell_at[row_of[cell_at] == r]]
    n <- length(own)
    if (n == 0L) {
      return(NULL)
    }
    # A damaged or bare row: count the cells instead of measuring them.
    right <- d$right[seq_len(min(n, length(d$right)))]
    right <- c(right, max(right, 0) + seq_len(n - length(right)) * 1440)
    flag <- \(x) c(x, rep(FALSE, n))[seq_len(n)]
    joined <- flag(d$joined)
    joined[[1L]] <- FALSE
    first <- which(!joined)
    last <- c(first[-1L] - 1L, n)
    data.frame(
      row = r,
      left = c(-Inf, right)[first],
      right = right[last],
      text = ifelse(flag(d$below)[first], "", own[first]),
      header = isTRUE(d$header),
      simple = last == first
    )
  })
  cells <- do.call(rbind, parts)
  if (is.null(cells)) {
    return(data.frame(
      row = 1L,
      col = 1L,
      span = 1L,
      text = "",
      header = FALSE
    ))
  }
  # Columns are the distinct right edges, give or take a point.
  edges <- sort(unique(cells$right))
  edges <- edges[c(TRUE, diff(edges) > 20)]
  near <- \(x) pmax(findInterval(x + 20, edges), 1L)
  to <- near(cells$right)
  from <- ifelse(is.infinite(cells$left), 1L, near(cells$left) + 1L)
  data.frame(
    row = cells$row,
    col = pmin(from, to),
    span = pmax(to - from + 1L, 1L),
    text = cells$text,
    header = cells$header
  )
}
