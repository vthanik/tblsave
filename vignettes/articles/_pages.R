# Used by the articles: save a table with tblsave() and show its pages without
# the empty paper around them. The PDF is made with the Typst of Quarto.
show_saved <- function(x, pages = 1L, dpi = 200, ...) {
  pdf <- tempfile(fileext = ".pdf")
  # A missing font is a matter of the computer that builds the website.
  suppressWarnings(suppressMessages(tblsave(x, pdf, ...)))
  pages <- intersect(pages, seq_len(pdftools::pdf_info(pdf)$pages))
  alt <- knitr::opts_current$get("fig.alt")
  shown <- vapply(
    pages,
    \(page) {
      # Colour, column, row; white is 255 in the first three colours.
      bitmap <- pdftools::pdf_render_page(pdf, page = page, dpi = dpi)
      ink <- colSums(bitmap[1:3, , ] != as.raw(255)) > 0
      reach <- \(used, size) {
        seq(max(1, min(used) - dpi / 10), min(size, max(used) + dpi / 10))
      }
      # The same cut on both sides, so that the table stays in the middle also
      # when a page number stands at the right margin.
      across <- which(rowSums(ink) > 0)
      columns <- reach(c(across, nrow(ink) + 1 - across), nrow(ink))
      rows <- reach(which(colSums(ink) > 0), ncol(ink))
      file <- knitr::fig_path("png", number = page)
      dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
      png::writePNG(bitmap[, columns, rows], file)
      # Nine inches, the width between the margins, fill the column.
      width <- min(100, round(100 * length(columns) / dpi / 9))
      sprintf(
        '![](%s){fig-alt="%s" fig-align="center" width=%d%%}',
        file,
        alt,
        width
      )
    },
    ""
  )
  knitr::asis_output(paste(shown, collapse = "\n\n"))
}
