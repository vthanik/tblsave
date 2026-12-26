# Read the cells of a saved table back, from the XML of a Word file. This
# knows nothing of how tabular writes one.
docx_cells <- function(x, ...) {
  file <- withr::local_tempfile(fileext = ".docx")
  suppressMessages(tblsave(x, file, ...))
  dir <- withr::local_tempdir()
  utils::unzip(file, exdir = dir)
  part <- function(name) {
    path <- file.path(dir, "word", name)
    if (file.exists(path)) xml2::read_xml(path)
  }
  cells <- lapply(
    Filter(Negate(is.null), list(part("document.xml"), part("footer1.xml"))),
    \(doc) as.list(xml2::xml_find_all(doc, "//w:tc"))
  )
  cells <- unlist(cells, recursive = FALSE)
  get <- function(node, path, name = "val") {
    xml2::xml_attr(xml2::xml_find_first(node, path), name)
  }
  on <- function(node, path) {
    found <- xml2::xml_find_first(node, path)
    !is.na(found) && !xml2::xml_attr(found, "val") %in% c("0", "none")
  }
  rows <- lapply(cells, \(tc) {
    edge <- \(side) get(tc, paste0("./w:tcPr/w:tcBorders/w:", side), "color")
    data.frame(
      text = paste(
        xml2::xml_text(xml2::xml_find_all(tc, ".//w:t")),
        collapse = ""
      ),
      bold = on(tc, ".//w:r/w:rPr/w:b"),
      italic = on(tc, ".//w:r/w:rPr/w:i"),
      underline = on(tc, ".//w:r/w:rPr/w:u"),
      strike = on(tc, ".//w:r/w:rPr/w:strike"),
      color = get(tc, ".//w:r/w:rPr/w:color"),
      size = as.numeric(get(tc, ".//w:r/w:rPr/w:sz")) / 2,
      font = get(tc, ".//w:r/w:rPr/w:rFonts", "ascii"),
      fill = get(tc, "./w:tcPr/w:shd", "fill"),
      align = get(tc, "./w:p/w:pPr/w:jc"),
      indent = as.numeric(get(tc, "./w:tcPr/w:tcMar/w:left", "w")),
      top = edge("top"),
      right = edge("right"),
      bottom = edge("bottom"),
      left = edge("left")
    )
  })
  do.call(rbind, rows)
}

docx_cell <- function(cells, text) {
  found <- cells[gsub("\u00a0", " ", cells$text) == text, ]
  testthat::expect_identical(nrow(found), 1L, label = paste("cells with", text))
  found
}

skip_without_gt <- function() {
  testthat::skip_if_not_installed("gt", "1.4.0")
}
