local_edition(3)

test_that("column_to_header works", {
  expect_silent(column_to_header(jams, "Price"))
  expect_silent(column_to_header(jams, "Type"))
  expect_silent(column_to_header(jams, 1))
})


test_that("column_to_header arguments work", {
  expect_silent(jams2 <- column_to_header(jams, 1, italic = TRUE))
  expect_equal(italic(jams2), matrix(c(F, T, F, T, F, T, F), ncol = 1), ignore_attr = TRUE)
  expect_equal(header_rows(jams2), c(T, T, F, T, F, T, F), ignore_attr = TRUE)

  expect_silent(jams3 <- column_to_header(jams, "Type", glue = "Type: {value}"))
  expect_equal(as.character(contents(jams3)[[2, 1]]), "Type: Strawberry")

  expect_silent(jams4 <- column_to_header(jams, 1, set_headers = FALSE))
  expect_equal(header_rows(jams4), c(TRUE, rep(FALSE, 6)), ignore_attr = TRUE)

  expect_silent(jams5 <- column_to_header(jams, 1, ignore_headers = FALSE))
  expect_equal(as.character(contents(jams5)[1, 1]), "Type")

  iris_hux <- as_hux(iris, add_colnames = FALSE)[c(1:3, 51:53, 101:103), ]
  expect_silent(iris_hux <- column_to_header(iris_hux, "Species", start_col = 3))
  expect_equal(as.character(contents(iris_hux)[1, 3]), "setosa")
  expect_equal(colspan(iris_hux)[1, 3], 2)
})


test_that("Bugfix: column_to_header adds headers before and after NA values", {
  ht <- hux(g = c("a", NA, NA, "b"), v = 1:4, add_colnames = FALSE)
  res <- column_to_header(ht, "g")
  expect_equal(res$v, c("a", "1", "NA", "2", "3", "b", "4"))
  expect_equal(header_rows(res), c(T, F, T, F, F, T, F), ignore_attr = TRUE)

  # dplyr::group_by() has three groups here
  skip_if_not_installed("dplyr")
  df <- dplyr::group_by(data.frame(g = c("a", NA, NA, "b"), v = 1:4), g)
  res <- as_hux(df, groups_to_headers = TRUE)
  expect_equal(res$v, c("v", "g: a", "1", "g: NA", "2", "3", "g: b", "4"))
})
