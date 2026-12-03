## The predicate builders and the grain detection behind the index path.

test_that("predicates render to SQL", {
  expect_equal(hfsubset:::.where_sql(list(hfsubset:::.p_range(3, 9))), '("upstream_id" BETWEEN 3 AND 9)')
  expect_equal(hfsubset:::.where_sql(list(hfsubset:::.p_in("flowpath_id", c("fp-1", NA, "o'k")))),
    "\"flowpath_id\" IN ('fp-1', 'o''k')")
  expect_equal(hfsubset:::.where_sql(list(hfsubset:::.p_in("x", character()))), "0")
  expect_equal(hfsubset:::.where_sql(list()), "0")
  expect_equal(hfsubset:::.where_sql(list(hfsubset:::.p_range(1, 2), hfsubset:::.p_in("id", 5))),
    '("upstream_id" BETWEEN 1 AND 2) OR "id" IN (5)')
})

test_that("predicates filter a data frame the same way", {
  df <- dplyr::tibble(upstream_id = 1:10, id = letters[1:10])
  r <- hfsubset:::.filter_preds(df, list(hfsubset:::.p_range(2, 3), hfsubset:::.p_in("id", "j")))
  expect_equal(r$id, c("b", "c", "j"))
  expect_equal(nrow(hfsubset:::.filter_preds(df, list(hfsubset:::.p_in("id", character())))), 0L)
})

test_that("the flowline grain is detected from the origin's flowlines", {
  g <- hfsubset:::.flowline_grain
  expect_equal(g(data.frame(upstream_id = c(4L, 4L), num_upstreams = c(2L, 2L)), 4L, 2L), "flowpath")
  expect_equal(g(data.frame(upstream_id = c(7L, 8L), num_upstreams = c(5L, 4L)), 4L, 2L), "flowline")
  expect_true(is.na(g(data.frame(upstream_id = c(4L, 9L), num_upstreams = c(2L, 0L)), 4L, 2L)))
  expect_true(is.na(g(data.frame(upstream_id = integer(), num_upstreams = integer()), 4L, 2L)))
})
