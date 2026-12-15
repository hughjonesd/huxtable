local_edition(3)

test_that("to_typst basic table structure", {
  ht <- hux(a = 1:2, b = 3:4, add_colnames = FALSE)
  valign(ht) <- NA
  res <- to_typst(ht)
  expect_match(res, "#figure(", fixed = TRUE)
  expect_match(res, "table(", fixed = TRUE)
  expect_match(res, "columns: (auto, auto)", fixed = TRUE)
  expect_equal(length(gregexpr("table.cell", res, fixed = TRUE)[[1]]), 4L)
  expect_match(res, "caption: none", fixed = TRUE)
})


test_that("header rows rendered separately", {
  ht <- hux(a = 1:2, b = 3:4, add_colnames = FALSE)
  header_rows(ht) <- c(TRUE, FALSE)
  res <- to_typst(ht)
  expect_match(res, "table.header(", fixed = TRUE)
  expect_match(res, "table.cell(align: (right + top))[1]", fixed = TRUE)
  expect_match(res, "table.cell(align: (right + top))[3]", fixed = TRUE)
})

test_that("Bugfix: Typst keeps separate header groups in row order", {
  ht <- hux(a = c("Fruit", "Name", "Apple", "Vegetables", "Carrot"),
            b = 1:5, add_colnames = FALSE)
  header_rows(ht) <- c(TRUE, TRUE, FALSE, TRUE, FALSE)
  ht <- merge_cells(ht, 4, 1:2)
  breakable(ht) <- TRUE

  res <- to_typst(ht)
  parts <- strsplit(res, "table.header(", fixed = TRUE)[[1]]
  expect_length(parts, 3L)
  expect_match(parts[2], "(?s)Fruit.*Name.*?\\n  \\),.*Apple", perl = TRUE)
  expect_match(parts[3], "(?s)colspan: 2.*Vegetables.*?\\n  \\),.*Carrot", perl = TRUE)
})

test_that("Bugfix: a later Typst header follows the preceding data", {
  ht <- hux(a = c("First", "Section", "Last"), add_colnames = FALSE)
  header_rows(ht) <- c(FALSE, TRUE, FALSE)
  res <- to_typst(ht)
  expect_match(res, "(?s)First.*table\\.header\\(.*Section.*Last", perl = TRUE)
})

test_that("to_typst handles vertical alignment", {
  ht <- hux(a = 1:2, b = 3:4, add_colnames = FALSE)
  valign(ht) <- matrix(c("middle", "top", "top", "bottom"), 2, 2)
  res <- to_typst(ht)
  expect_match(res, "table.cell\\(align: \\(right \\+ horizon\\)\\)\\[1\\]")
  expect_match(res, "table.cell\\(align: \\(right \\+ bottom\\)\\)\\[4\\]")
})

test_that("to_typst maps properties", {
  ht <- hux(a = 1:3, b = 4:6, c = 7:9, add_colnames = FALSE)
  valign(ht) <- NA
  caption(ht) <- "A cap"
  col_width(ht) <- c(.2, .3, .5)
  align(ht)[1, 3] <- "right"
  colspan(ht)[1, 1] <- 2
  rowspan(ht)[2, 3] <- 2
  background_color(ht)[1, 1] <- "red"
  top_border(ht)[1, 1] <- brdr(1, "solid", "blue")
  bold(ht)[1, 1] <- TRUE
  italic(ht)[1, 1] <- TRUE
  font_size(ht)[1, 1] <- 12
  font(ht)[1, 1] <- "Courier"
  text_color(ht)[1, 1] <- "blue"

  left_padding(ht)[1, 3] <- 1
  right_padding(ht)[1, 3] <- 2
  top_padding(ht)[1, 3] <- 3
  bottom_padding(ht)[1, 3] <- 4

  res <- to_typst(ht)
  expect_match(res, "#figure(", fixed = TRUE)
  expect_match(
    res,
    "caption: figure.caption(position: top, align(center)[A cap])",
    fixed = TRUE
  )
  expect_match(res, "columns: \\(0.2fr, 0.3fr, 0.5fr\\)")
  expect_match(res, "colspan: 2")
  expect_match(res, "rowspan: 2")
  expect_match(res, "align: (right + top)", fixed = TRUE)
  expect_match(res, "fill: rgb")
  expect_match(
    res,
    "stroke: \\(top: stroke\\(thickness: 1pt, paint: rgb\\(0, 0, 255\\)\\)\\)"
  )
  expect_match(
    res,
    "text\\(weight: \"bold\", style: \"italic\", size: 12pt, font: \"Courier\", fill: rgb\\(0, 0, 255\\)\\)\\[1\\]"
  )
  expect_match(res, "inset: \\(top: 3pt, right: 2pt, bottom: 4pt, left: 1pt\\)")
})


test_that("Typst uses table fill with cell overrides", {
  ht <- set_table_background_color(
    hux(a = 1:2, b = 3:4, add_colnames = FALSE),
    "red"
  )
  background_color(ht)[1, 1] <- "blue"
  res <- to_typst(ht)
  expect_match(res, "fill: rgb(255, 0, 0)", fixed = TRUE)
  expect_match(res, "fill: rgb(0, 0, 255)", fixed = TRUE)
  expect_length(gregexpr("fill: rgb", res, fixed = TRUE)[[1]], 2L)
})

test_that("Bugfix: solid border generates valid typst", {
  ht <- hux(a = 1:2, b = 3:4)
  ht <- set_top_border(ht, 1, 1)
  res <- to_typst(ht)
  expect_match(
    res,
    "stroke: \\(top: stroke\\(thickness: 0.4pt, paint: rgb\\(0, 0, 0\\)\\)\\)"
  )
})

test_that("Bugfix: merge_cells in Typst output produces no empty rows", {
  ht <- hux(a = 1:3, b = 4:6)
  ht <- merge_cells(ht, 1:2, 1:2)
  typ <- to_typst(ht)
  lines <- strsplit(typ, "\n")[[1]]
  expect_false(any(trimws(lines) == ","))
})

test_that("Bugfix: typst tables without borders have no stroke", {
  ht <- hux(a = 1:2, b = 3:4, add_colnames = FALSE)
  valign(ht) <- NA
  res <- to_typst(ht)
  expect_match(res, "stroke: none", fixed = TRUE)
  expect_false(grepl("stroke\\(", res))
})

test_that("Bugfix: caption escapes special characters", {
  ht <- hux(a = 1:2, b = 3:4)
  caption(ht) <- "#notfun"
  res <- to_typst(ht)
  expect_match(
    res,
    "caption: figure.caption(position: top, align(center)[\\#notfun])",
    fixed = TRUE
  )
})

test_that("markdown block quotes render in Typst", {
  ht <- hux("> quoted", add_colnames = FALSE)
  ht <- set_markdown(ht, 1, 1)
  res <- to_typst(ht)
  expect_match(res, "#quote", fixed = TRUE)
})

test_that("markdown code blocks render in Typst", {
  cb <- "```\ncode\n```"
  ht <- hux(cb, add_colnames = FALSE)
  ht <- set_markdown(ht, 1, 1)
  res <- to_typst(ht)
  expect_match(res, "```\ncode\n```", fixed = TRUE)
})

test_that("markdown horizontal rules render in Typst", {
  ht <- hux("---", add_colnames = FALSE)
  ht <- set_markdown(ht, 1, 1)
  res <- to_typst(ht)
  expect_match(res, "#line(", fixed = TRUE)
})

test_that("caption position and width render in Typst", {
  ht <- hux(a = 1:2, b = 3:4)
  caption(ht) <- "A cap"
  caption_pos(ht) <- "topleft"
  caption_width(ht) <- 0.6
  res <- to_typst(ht)
  expect_match(
    res,
    "caption: figure.caption(position: top, align(left)[block(width: 60%)[A cap]])",
    fixed = TRUE
  )

  caption_pos(ht) <- "bottomcenter"
  caption_width(ht) <- NA
  res <- to_typst(ht)
  expect_match(
    res,
    "caption: figure.caption(position: bottom, align(center)[A cap])",
    fixed = TRUE
  )

  caption_pos(ht) <- "topright"
  caption_width(ht) <- "30pt"
  res <- to_typst(ht)
  expect_match(
    res,
    "caption: figure.caption(position: top, align(right)[block(width: 30pt)[A cap]])",
    fixed = TRUE
  )
})

test_that("to_typst outputs labels", {
  ht <- hux(a = 1:2, b = 3:4)
  label(ht) <- "tab:test"
  res <- to_typst(ht)
  expect_match(res, "\\) <tab:test>")
})

test_that("print_typst outputs to stdout", {
  ht <- hux(a = 1)
  expect_output(print_typst(ht), "#figure", fixed = TRUE)
})

test_that("to_typst handles table alignment", {
  ht <- hux(a = 1:2, b = 3:4, add_colnames = FALSE)
  position(ht) <- "left"
  expect_match(to_typst(ht), "align: left")
  position(ht) <- "right"
  expect_match(to_typst(ht), "align: right")
})

test_that("to_typst respects wrap", {
  long <- strrep("a", 100)
  ht <- hux(a = long, add_colnames = FALSE)
  res_wrap <- to_typst(ht)
  expect_false(grepl("block\\(breakable: false\\)", res_wrap))

  wrap(ht) <- FALSE
  res_nowrap <- to_typst(ht)
  expect_match(res_nowrap, paste0("block\\(breakable: false\\)\\[", long, "\\]"))
})

test_that("numeric width and col_width generate block and fractional columns", {
  ht <- hux(a = 1:2, b = 3:4, add_colnames = FALSE)
  width(ht) <- 0.5
  col_width(ht) <- c(0.3, 0.7)
  res <- to_typst(ht)
  expect_match(res, "block\\(width: 50%\\)")
  expect_match(res, "columns: (0.3fr, 0.7fr)", fixed = TRUE)
})

test_that("fixed width with unspecified col_width defaults to equal columns", {
  ht <- hux(a = 1:2, b = 3:4, add_colnames = FALSE)
  width(ht) <- "300pt"
  res <- to_typst(ht)
  expect_match(res, "block\\(width: 300pt\\)")
  expect_match(res, "columns: (1fr, 1fr)", fixed = TRUE)
})

test_that("height and row_height render in Typst", {
  ht <- hux(a = 1:2, b = 3:4, add_colnames = FALSE)
  height(ht) <- 0.4
  row_height(ht) <- c(0.25, 0.75)
  res <- to_typst(ht)
  expect_match(res, "block\\(height: 40%\\)")
  expect_match(res, "rows: (0.25fr, 0.75fr)", fixed = TRUE)
})

test_that("rotation renders in Typst", {
  ht <- hux(a = 1:2, b = 3:4, add_colnames = FALSE)
  rotation(ht)[1, 1] <- 90
  res <- to_typst(ht)
  expect_match(res, "#rotate(90deg)[1]", fixed = TRUE)
})


test_that("Typst applies locally scoped break rules", {
  ht <- hux(a = 1:2)
  typst <- to_typst(ht)
  expect_false(grepl("#show figure", typst, fixed = TRUE))

  breakable(ht) <- TRUE
  typst <- to_typst(ht)
  expect_match(typst, "#show figure: set block(breakable: true)", fixed = TRUE)
  expect_match(
    typst,
    "#show table.cell: set table.cell(breakable: false)",
    fixed = TRUE
  )
})
