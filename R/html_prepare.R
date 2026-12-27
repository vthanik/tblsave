# html_prepare.R: bring the HTML of other packages into the form that
# .read_html_table() reads: every look in a `style` attribute.

# Write the rules of <style> blocks into the elements they name. Only rules
# for one class (`.name { }`) count; these two packages use no others for the
# look of a cell.
.inline_classes <- function(doc) {
  css <- paste(
    xml2::xml_text(xml2::xml_find_all(doc, "//style")),
    collapse = "\n"
  )
  found <- regmatches(
    css,
    gregexpr("(?<=^|[}\\s])\\.[\\w-]+\\s*\\{[^}]*\\}", css, perl = TRUE)
  )[[1L]]
  rules <- trimws(sub("^[^{]*\\{([^}]*)\\}$", "\\1", found))
  names(rules) <- sub("^\\.([A-Za-z0-9_-]+).*$", "\\1", found)
  nodes <- xml2::xml_find_all(doc, "//table | //table//*[@class]")
  class <- strsplit(xml2::xml_attr(nodes, "class", default = ""), "\\s+")
  from_class <- vapply(
    class,
    \(k) paste(rules[names(rules) %in% k], collapse = ";"),
    ""
  )
  own <- xml2::xml_attr(nodes, "style", default = "")
  xml2::xml_set_attr(nodes, "style", paste0(from_class, ";", own))
  doc
}

# A cell whose only content is one <p> or <div> takes over the look of that
# block, where packages put alignment, padding and rotation. The lines of the
# block stay on it, and a heading with a line below is a spanner;
# .read_html_table() reads both.
.fold_blocks <- function(doc) {
  cells <- xml2::xml_find_all(
    doc,
    paste0(
      "//table//*[(self::td or self::th) and count(*) = 1",
      " and (p or div[not(parent::th and contains(@style, 'border-bottom'))])",
      " and not(text()[normalize-space()])]"
    )
  )
  if (length(cells) == 0L) {
    return(doc)
  }
  blocks <- xml2::xml_find_first(cells, "./*")
  outer <- xml2::xml_attr(cells, "style", default = "")
  inner <- xml2::xml_attr(blocks, "style", default = "")
  key <- paste(outer, inner, sep = "\r")
  first <- which(!duplicated(key))
  both <- vapply(
    first,
    \(k) .css_fold(.css_parse(outer[[k]]), .css_parse(inner[[k]])),
    ""
  )
  xml2::xml_set_attr(cells, "style", both[match(key, key[first])])
  lines <- vapply(inner[first], .css_lines, "")[match(key, key[first])]
  has <- nzchar(lines)
  xml2::xml_set_name(blocks[!has], "span")
  xml2::xml_set_attr(blocks[!has], "style", NULL)
  xml2::xml_set_name(blocks[has], "div")
  xml2::xml_set_attr(blocks[has], "style", lines[has])
  doc
}

# The borders in `style`, if any prints.
.css_lines <- function(style) {
  css <- .css_parse(style)
  css <- css[startsWith(as.character(names(css)), "border-")]
  style <- css[endsWith(as.character(names(css)), "-style")]
  if (all(style %in% c("none", "hidden", "initial"))) {
    return("")
  }
  paste0(names(css), ":", css, collapse = ";")
}

.css_fold <- function(cell, block) {
  names(block) <- as.character(names(block))
  none <- startsWith(names(block), "border-") |
    startsWith(names(block), "margin") |
    block == "transparent"
  block <- block[!none]
  for (name in intersect(paste0("padding-", .sides), names(block))) {
    outer <- if (name %in% names(cell)) .css_length(cell[[name]]) else 0
    block[[name]] <- paste0(outer + .css_length(block[[name]]), "pt")
  }
  cell[names(block)] <- block
  paste0(names(cell), ":", cell, collapse = ";")
}
