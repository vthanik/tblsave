# The names under which each package stores its styles. A new name fails here:
# decide how tblsave() saves it, or report it as a loss, and then accept the
# snapshot. A new value of a known name is not seen.

test_that("gt has no style that tblsave does not know", {
  skip_on_cran()
  skip_without_gt()
  tab <- gt::gt(data.frame(a = 1))
  expect_snapshot({
    cat(names(formals(gt::cell_text)), fill = 78)
    cat(names(formals(gt::cell_fill)), fill = 78)
    cat(names(formals(gt::cell_borders)), fill = 78)
    cat(names(tab), fill = 78)
    cat(tab$`_options`$parameter, fill = 78)
  })
})

test_that("flextable has no style that tblsave does not know", {
  skip_on_cran()
  skip_if_not_installed("flextable", "0.10.5")
  tab <- flextable::flextable(data.frame(a = 1))
  expect_snapshot({
    cat(names(tab), names(tab$properties), fill = 78)
    cat(names(tab$body), fill = 78)
    cat(names(tab$body$styles$cells), fill = 78)
    cat(names(tab$body$styles$pars), fill = 78)
    cat(names(tab$body$styles$text), fill = 78)
    cat(names(tab$body$content$data[[1]]), fill = 78)
  })
})

test_that("huxtable has no style that tblsave does not know", {
  skip_on_cran()
  skip_if_not_installed("huxtable", "6.0.2")
  tab <- huxtable::as_hux(data.frame(a = 1))
  expect_snapshot(cat(names(attributes(tab)), fill = 78))
})
