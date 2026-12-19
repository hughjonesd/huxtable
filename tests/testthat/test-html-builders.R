local_edition(3)

test_that("builders reproduce to_html output", {
  ht <- hux(a = 1:2, b = 3:4)
  expect_identical(
    to_html(ht, dependencies = FALSE),
    paste0(
      huxtable:::build_table_style(ht),
      huxtable:::build_colgroup(ht),
      huxtable:::build_row_html(ht, huxtable:::build_cell_html(ht)),
      "</table>\n"
    )
  )
})


test_that("HTML dependencies can be included or omitted", {
  ht <- hux(a = 1)
  expect_match(to_html(ht), "<style>", fixed = TRUE)
  expect_no_match(to_html(ht, dependencies = FALSE), "<style>", fixed = TRUE)
})


test_that("build_cell_html returns correct dimensions", {
  ht <- hux(a = 1:2, b = 3:4)
  cells <- huxtable:::build_cell_html(ht)
  expect_equal(dim(cells), dim(ht))
})


test_that("HTML applies table and row break rules", {
  ht <- hux(a = 1:2)
  html <- to_html(ht)
  expect_match(html, "break-inside: avoid; page-break-inside: avoid;", fixed = TRUE)

  breakable(ht) <- TRUE
  html <- to_html(ht)
  expect_match(html, "break-inside: auto; page-break-inside: auto;", fixed = TRUE)
  expect_match(
    html_css(),
    ".huxtable tr {\n  break-inside: avoid;\n  page-break-inside: avoid;",
    fixed = TRUE
  )
})


test_that("HTML applies a background to the table element", {
  ht <- set_table_background_color(hux(a = 1), "red")
  html <- to_html(ht)
  expect_match(html, "background-color: rgb(255, 0, 0);", fixed = TRUE)
  expect_false(any(grepl("background-color", huxtable:::build_cell_html(ht), fixed = TRUE)))

  background_color(ht)[1, 1] <- "blue"
  expect_match(
    huxtable:::build_cell_html(ht)[1, 1],
    "background-color: rgb(0, 0, 255);",
    fixed = TRUE
  )
})


test_that("Bugfix: HTML keeps point units when padding mixes numbers and CSS lengths", {
  ht <- hux(a = 1:2)
  top_padding(ht) <- 4.5
  top_padding(ht)[1, 1] <- "6px"

  cells <- huxtable:::build_cell_html(ht)
  expect_match(cells[1, 1], "padding: 6px 6pt 6pt 6pt;", fixed = TRUE)
  expect_match(cells[2, 1], "padding: 4.5pt 6pt 6pt 6pt;", fixed = TRUE)
})


test_that("Bugfix: HTML padding keeps percentages across decimal settings", {
  old <- options(OutDec = ",")
  on.exit(options(old), add = TRUE)
  ht <- hux(a = 1:2)
  top_padding(ht) <- 2.5
  top_padding(ht)[1, 1] <- "15%"

  options(OutDec = "%")
  cells <- huxtable:::build_cell_html(ht)
  expect_match(cells[1, 1], "padding: 15% 6pt 6pt 6pt;", fixed = TRUE)
  expect_match(cells[2, 1], "padding: 2.5pt 6pt 6pt 6pt;", fixed = TRUE)
})
