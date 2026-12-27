# fit.R: paper does not scroll, so tblsave() makes a wide table fit.
#
# The text is made smaller first. Below `.least_size` points it is hard to
# read, so then the columns are split over pages, with the row labels on each.
# as_tabular() leaves the size alone: its user can still choose.

.least_size <- 8

# `build` makes the table from the arguments of new_tabular().
.fit <- function(args, build = \(args) do.call(tabular::new_tabular, args)) {
  if (!is.null(the$orientation)) {
    args$page$orientation <- the$orientation
  }
  .fit_scaled(
    \(scale) build(if (scale == 1) args else .scale(args, scale)),
    .body_size(args)
  )
}

# `at` builds the table at a share of its size; `size` is its usual font size.
.fit_scaled <- function(at, size) {
  spec <- at(1)
  if (!isTRUE(the$fit)) {
    return(spec)
  }
  need <- .overflow(spec)
  if (need <= 1) {
    return(spec)
  }
  least <- min(1, .least_size / size)

  # One page across: straight to the size that should fit, then a little less.
  scale <- floor(1000 / need) / 1000
  while (scale >= least) {
    small <- at(scale)
    if (.overflow(small) <= 1) {
      .lose_size(scale)
      return(small)
    }
    scale <- scale - 0.02
  }

  # Several pages across: as few as possible, then the largest text.
  columns <- ncol(spec@data)
  first <- names(spec@data)[[1L]]
  for (pages in seq_len(max(columns - 2L, 0L)) + 1L) {
    split <- function(scale) {
      tabular::paginate(at(scale), panels = pages, repeat_cols = first)
    }
    if (.overflow(split(least)) > 1) {
      next
    }
    for (scale in unique(c(seq(1, least, by = -0.1), least))) {
      small <- split(scale)
      if (.overflow(small) <= 1) {
        break
      }
    }
    .lose(
      "approximated",
      paste0(
        "the width of the table, split over ",
        pages,
        " pages across with the first column on each"
      )
    )
    if (scale < 1) {
      .lose_size(scale)
    }
    return(small)
  }
  # A single word is wider than the page; tabular says so.
  spec
}

.lose_size <- function(scale) {
  .lose(
    "approximated",
    paste0(
      "the size of the table, made ",
      max(1, round(100 * (1 - scale))),
      "% smaller to fit the page"
    )
  )
}

# How many times wider than the page a table is; 1 or less when it fits.
.overflow <- function(spec) {
  wide <- FALSE
  grid <- withCallingHandlers(
    tabular::as_grid(spec),
    tabular_warning_layout = \(w) {
      wide <<- TRUE
      invokeRestart("muffleWarning")
    }
  )
  if (!wide) {
    return(1)
  }
  cols <- grid@metadata$cols
  shown <- vapply(cols, \(col) !isFALSE(col@visible), NA)
  width <- vapply(cols[shown], \(col) as.numeric(col@width), 0)
  max(sum(width) / .inside(grid@metadata$preset), 1.001)
}

# The font size most body cells have.
.body_size <- function(args) {
  own <- args$styles$font_size[as.vector(args$body$style)]
  size <- c(own, if (is.null(own)) args$font_size)
  size[is.na(size)] <- args$font_size %||% 12
  as.numeric(names(which.max(table(size))))
}

# All lengths of a table, but not its set widths: those give way by themselves.
.scale <- function(args, scale) {
  lengths <- c(
    "font_size",
    "row_height",
    paste0("padding_", c("top", "right", "bottom", "left"))
  )
  for (name in intersect(lengths, names(args$styles))) {
    args$styles[[name]] <- round(args$styles[[name]] * scale, 2)
  }
  if (!is.null(args$font_size)) {
    args$font_size <- round(args$font_size * scale, 2)
  }
  for (part in c("body", "header", "titles", "footnotes")) {
    text <- args[[part]]$text
    if (is.list(text)) {
      args[[part]]$text[] <- lapply(text, .scale_images, scale)
    }
  }
  args
}

.scale_images <- function(pieces, scale) {
  if (!is.list(pieces)) {
    return(pieces)
  }
  lapply(pieces, \(piece) {
    if (is.list(piece) && !is.null(piece$image)) {
      for (side in intersect(c("width", "height"), names(piece))) {
        piece[[side]] <- piece[[side]] * scale
      }
    }
    piece
  })
}
