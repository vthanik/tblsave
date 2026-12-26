# scorecard.R: one feature per table, saved by the package itself and by tblsave, then looked up in the raw file.
# The check reads RTF control words and DOCX XML directly; it uses no code of tblsave.
suppressMessages(pkgload::load_all(".", quiet = TRUE))
options(warn = 1)
D <- file.path(tempdir(), "sc")
dir.create(D)
W <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
df <- data.frame(
  id = c("r1", "r2", "r3"),
  val = c("TARGET", "bb", "bb"),
  num = c("1.5", "22.25", "333")
)
png <- file.path(D, "dot.png")
grDevices::png(png, 40, 40)
graphics::par(mar = rep(0, 4))
graphics::plot.new()
invisible(grDevices::dev.off())
# ---- the same feature in each package's own words
library(gt)
g <- \(...) gt(df)
at <- cells_body(val, 1)
sty <- \(s) tab_style(gt(df), s, at)
GT <- list(
  bold = sty(cell_text(weight = "bold")),
  italic = sty(cell_text(style = "italic")),
  underline = sty(cell_text(decorate = "underline")),
  strike = sty(cell_text(decorate = "line-through")),
  color = sty(cell_text(color = "#C00000")),
  fill = sty(cell_fill("#FFFF00")),
  font = sty(cell_text(font = "Georgia")),
  size = sty(cell_text(size = px(24))),
  border = sty(cell_borders("bottom", "#0000FF", weight = px(2))),
  align = sty(cell_text(align = "right")),
  valign = sty(cell_text(v_align = "bottom")),
  indent = sty(cell_text(indent = px(24))),
  super = gt(transform(df, val = c("TARGET^2", "b", "b"))) |>
    fmt_units(val, rows = 1),
  spanner = tab_spanner(gt(df), "SPAN", c(val, num)),
  across = NULL,
  down = NULL,
  note = tab_footnote(gt(df), "NOTE", at),
  title = tab_header(gt(df), "TITLE"),
  decimal = cols_align_decimal(
    gt(transform(df, num = c(1.5, 22.25, 333))),
    num
  ),
  rotate = NULL,
  image = text_transform(gt(df), \(x) local_image(png), cells_body(val, 2)),
  repeats = gt(data.frame(val = sprintf("v%d", 1:120)))
)
library(flextable)
f <- flextable(df)
FT <- list(
  bold = flextable::bold(f, 1, 2),
  italic = flextable::italic(f, 1, 2),
  underline = compose(
    f,
    1,
    2,
    as_paragraph(as_chunk("TARGET", officer::fp_text(underlined = TRUE)))
  ),
  strike = compose(
    f,
    1,
    2,
    as_paragraph(as_chunk("TARGET", officer::fp_text(strike = TRUE)))
  ),
  color = flextable::color(f, 1, 2, "#C00000"),
  fill = bg(f, 1, 2, "#FFFF00"),
  font = flextable::font(f, 1, 2, "Georgia"),
  size = fontsize(f, 1, 2, 18),
  border = border(
    f,
    1,
    2,
    border.bottom = officer::fp_border("#0000FF", width = 1.5)
  ),
  align = flextable::align(f, 1, 2, "right"),
  valign = flextable::valign(f, 1, 2, "bottom"),
  indent = padding(f, 1, 2, padding.left = 18),
  super = compose(f, 1, 2, as_paragraph("TARGET", as_sup("2"))),
  spanner = add_header_row(f, values = c("", "SPAN"), colwidths = c(1, 2)),
  across = merge_at(f, 1, 2:3),
  down = merge_at(f, 2:3, 2),
  note = flextable::footnote(f, 1, 2, as_paragraph("NOTE"), "a"),
  title = set_caption(f, "TITLE"),
  decimal = NULL,
  rotate = flextable::rotate(f, 1, 2, rotation = "btlr"),
  image = compose(
    f,
    2,
    2,
    as_paragraph(as_image(png, width = .4, height = .4))
  ),
  repeats = flextable(data.frame(val = sprintf("v%d", 1:120)))
)
library(huxtable)
h <- as_hux(df)
HX <- list(
  bold = set_bold(h, 2, 2),
  italic = set_italic(h, 2, 2),
  underline = NULL,
  strike = NULL,
  color = set_text_color(h, 2, 2, "#C00000"),
  fill = set_background_color(h, 2, 2, "#FFFF00"),
  font = set_font(h, 2, 2, "Georgia"),
  size = set_font_size(h, 2, 2, 18),
  border = set_bottom_border(h, 2, 2, brdr(1.5, "solid", "#0000FF")),
  align = set_align(h, 2, 2, "right"),
  valign = set_valign(h, 2, 2, "bottom"),
  indent = set_left_padding(h, 2, 2, 18),
  super = NULL,
  spanner = merge_cells(
    huxtable::insert_row(h, "", "SPAN", "", after = 0),
    1,
    2:3
  ),
  across = merge_cells(h, 2, 2:3),
  down = merge_cells(h, 3:4, 2),
  note = add_footnote(h, "NOTE"),
  title = set_caption(h, "TITLE"),
  decimal = set_align(h, everywhere, 3, "."),
  rotate = set_rotation(h, 2, 2, 90),
  image = NULL,
  repeats = as_hux(data.frame(val = sprintf("v%d", 1:120)))
)
own <- list(
  gt = \(x, p) gtsave(x, p),
  flextable = \(x, p) {
    if (grepl("rtf$", p)) {
      save_as_rtf(x, path = p)
    } else {
      save_as_docx(x, path = p)
    }
  },
  huxtable = \(x, p) {
    if (grepl("rtf$", p)) {
      quick_rtf(x, file = p, open = FALSE)
    } else {
      quick_docx(x, file = p, open = FALSE)
    }
  }
)
# ---- what the file says
rtf <- \(p) {
  s <- paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  tab <- regmatches(s, regexpr("\\{\\\\colortbl[^}]*\\}", s))
  col <- strsplit(sub("^\\{\\\\colortbl ?", "", tab), ";")[[1]]
  col <- vapply(
    col,
    \(x) {
      n <- as.integer(regmatches(
        x,
        gregexpr("(?<=red|green|blue)[0-9]+", x, perl = TRUE)
      )[[1]])
      if (length(n) == 3) sprintf("%02X%02X%02X", n[1], n[2], n[3]) else ""
    },
    "",
    USE.NAMES = FALSE
  )
  list(s = s, col = col)
}
seen_rtf <- \(p, w) {
  r <- rtf(p)
  s <- r$s
  pos <- regexpr(
    if (w %in% c("down", "image")) {
      "bb"
    } else if (w == "spanner") {
      "SPAN"
    } else {
      "TARGET"
    },
    s
  )
  pre <- if (pos > 0) substr(s, 1, pos - 1) else s
  row <- sub("(?s).*\\\\trowd", "", pre, perl = TRUE)
  cell <- sub("(?s).*(\\\\cell\\b|\\\\cellx-?[0-9]+)", "", pre, perl = TRUE)
  n <- lengths(regmatches(
    row,
    gregexpr("\\\\cell(?![a-z])", row, perl = TRUE)
  )) +
    1L
  defs <- strsplit(row, "\\\\cellx-?[0-9]+")[[1]]
  def <- if (n <= length(defs)) defs[n] else ""
  hue <- \(word, x, code) {
    m <- regmatches(x, gregexpr(paste0("\\\\", word, "([0-9]+)"), x))[[1]]
    any(r$col[as.integer(gsub("[^0-9]", "", m)) + 1L] == code, na.rm = TRUE)
  }
  has <- \(re, x = cell) grepl(re, x, perl = TRUE)
  after <- substr(s, pos, pos + 200)
  switch(
    w,
    bold = has("\\\\b(1)?(?![a-z0-9])"),
    italic = has("\\\\i(1)?(?![a-z0-9])"),
    underline = has("\\\\ul(?!none|0)"),
    strike = has("\\\\strike(?!0)"),
    color = hue("cf", cell, "C00000"),
    fill = hue("clcbpat", def, "FFFF00") || hue("cb", cell, "FFFF00"),
    font = {
      k <- regmatches(cell, gregexpr("\\\\f([0-9]+)", cell))[[1]]
      length(k) &&
        any(vapply(
          k,
          \(z) grepl(paste0("\\", z, "(?![0-9])[^;]*Georgia"), s, perl = TRUE),
          NA
        ))
    },
    size = has("\\\\fs3[5-7]"),
    border = {
      m <- regmatches(
        def,
        gregexpr("\\\\clbrdrb[^c]*(\\\\brdrcf[0-9]+)?", def)
      )[[1]]
      any(vapply(m, \(z) hue("brdrcf", z, "0000FF"), NA))
    },
    align = has("\\\\qr"),
    valign = has("\\\\clvertalb", def),
    indent = has(
      "\\\\(li|clpadl|clpadt|lin)(3[0-9]{2}|4[0-9]{2})",
      paste(cell, def)
    ),
    super = grepl(
      "TARGET.{0,80}\\\\(super|up[0-9]+) ?(\\\\fs[0-9]+ ?)?2",
      after
    ),
    spanner = has("\\\\clmgf", row) ||
      lengths(gregexpr(
        "\\\\cellx",
        sub("(?s)\\\\row.*", "", row, perl = TRUE)
      )) <=
        2,
    across = has("\\\\clmgf", def) || length(defs) - 1L <= 2,
    down = grepl("\\\\clvmrg", s),
    note = grepl("NOTE", s),
    title = grepl("TITLE", s),
    rotate = has("\\\\cltx(btlr|tbrl)", def),
    image = grepl("\\\\pict", s),
    repeats = grepl("\\\\trhdr", s),
    decimal = NA
  )
}
seen_docx <- \(p, w) {
  x <- file.path(D, "x")
  unlink(x, TRUE)
  utils::unzip(p, exdir = x)
  d <- xml2::read_xml(file.path(x, "word/document.xml"))
  st <- xml2::read_xml(file.path(x, "word/styles.xml"))
  q <- if (w %in% c("down", "image")) {
    "bb"
  } else if (w == "spanner") {
    "SPAN"
  } else {
    "TARGET"
  }
  tc <- xml2::xml_find_first(
    d,
    sprintf("//w:tc[contains(string(.), '%s')]", q),
    W
  )
  one <- \(xp, n = tc) length(xml2::xml_find_all(n, xp, W)) > 0
  run <- sprintf(".//w:r[contains(string(.), '%s')]/w:rPr", q)
  on <- "[not(@w:val) or not(@w:val='false' or @w:val='0' or @w:val='none')]"
  sid <- xml2::xml_attr(xml2::xml_find_first(tc, ".//w:pStyle", W), "val")
  sty <- \(xp) {
    !is.na(sid) && one(sprintf("//w:style[@w:styleId='%s']/%s", sid, xp), st)
  }
  switch(
    w,
    bold = one(paste0(run, "/w:b", on)),
    italic = one(paste0(run, "/w:i", on)),
    underline = one(paste0(run, "/w:u", on)),
    strike = one(paste0(run, "/w:strike", on)),
    color = one(paste0(run, "/w:color[@w:val='C00000']")),
    fill = one("./w:tcPr/w:shd[@w:fill='FFFF00' or @w:fill='ffff00']") ||
      one(".//w:shd[@w:fill='FFFF00']"),
    font = one(paste0(run, "/w:rFonts[@w:ascii='Georgia']")),
    size = one(paste0(run, "/w:sz[@w:val>=35 and @w:val<=37]")),
    border = one(
      "./w:tcPr/w:tcBorders/w:bottom[translate(@w:color,'f','F')='0000FF']"
    ),
    align = one(".//w:jc[@w:val='right' or @w:val='end']") ||
      sty("w:pPr/w:jc[@w:val='right']"),
    valign = one("./w:tcPr/w:vAlign[@w:val='bottom']"),
    indent = one(
      ".//w:ind[@w:left>=300 or @w:start>=300 or @w:firstLine>=300]"
    ) ||
      one(
        "./w:tcPr/w:tcMar/*[(local-name()='left' or local-name()='start') and @w:w>=300]"
      ),
    super = one(
      ".//w:r[contains(string(.),'2')]/w:rPr/w:vertAlign[@w:val='superscript']"
    ),
    spanner = ,
    across = one("./w:tcPr/w:gridSpan[@w:val>1]"),
    down = one("//w:vMerge", d),
    note = grepl(
      "NOTE",
      paste(
        vapply(
          list.files(file.path(x, "word"), "xml$", full.names = TRUE),
          \(z) xml2::xml_text(xml2::read_xml(z)),
          ""
        ),
        collapse = ""
      )
    ),
    title = grepl("TITLE", xml2::xml_text(d)),
    rotate = one("./w:tcPr/w:textDirection"),
    image = one("//w:drawing", d),
    repeats = one("//w:tblHeader", d),
    decimal = NA
  )
}
out <- list()
for (pk in c("gt", "flextable", "huxtable")) {
  for (w in names(GT)) {
    x <- list(gt = GT, flextable = FT, huxtable = HX)[[pk]][[w]]
    if (is.null(x)) {
      next
    }
    for (ext in c("rtf", "docx")) {
      for (by in c("own", "tblsave")) {
        p <- file.path(D, paste(pk, w, by, ext, sep = "."))
        r <- tryCatch(
          {
            suppressWarnings(suppressMessages(
              if (by == "own") own[[pk]](x, p) else tblsave(x, p)
            ))
            isTRUE((if (ext == "rtf") seen_rtf else seen_docx)(p, w))
          },
          error = \(e) {
            cat("ERR", pk, w, by, ext, conditionMessage(e), "\n")
            NA
          }
        )
        out[[length(out) + 1]] <- data.frame(pk, w, ext, by, ok = r)
      }
    }
  }
}
o <- do.call(rbind, out)
o <- o[o$w != "decimal", ]
o$col <- paste(o$pk, o$ext, o$by)
m <- tapply(o$ok, list(factor(o$w, unique(names(GT))), o$col), \(x) {
  if (is.na(x)) {
    "ERR"
  } else if (x) {
    "yes"
  } else {
    "NO"
  }
})
m[is.na(m)] <- "."
colnames(m) <- gsub(
  "flextable",
  "ft",
  gsub("huxtable", "hx", gsub("tblsave", "TS", colnames(m)))
)
print(m[rownames(m) != "decimal", ], quote = FALSE)
cat("---- control: checks that say yes on a table WITHOUT the feature\n")
plain <- list(gt = gt(df), flextable = f, huxtable = h)
for (pk in names(plain)) {
  for (ext in c("rtf", "docx")) {
    for (by in c("own", "tblsave")) {
      p <- file.path(D, paste(pk, "plain", by, ext, sep = "."))
      suppressWarnings(suppressMessages(
        if (by == "own") own[[pk]](plain[[pk]], p) else tblsave(plain[[pk]], p)
      ))
      w <- setdiff(names(GT), c("decimal", "repeats"))
      bad <- w[vapply(
        w,
        \(k) {
          isTRUE(tryCatch(
            (if (ext == "rtf") seen_rtf else seen_docx)(p, k),
            error = \(e) FALSE
          ))
        },
        NA
      )]
      cat(pk, ext, by, ":", bad, "\n")
    }
  }
}
