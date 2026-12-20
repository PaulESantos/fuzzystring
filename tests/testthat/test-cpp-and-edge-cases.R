test_that("C++ edit distance matcher agrees exactly with stringdist across methods and thresholds", {
  x_vals <- c(
    "",
    "a",
    "ab",
    "ba",
    "ca",
    "abc",
    "acb",
    "abcd",
    "abdc",
    "kitten",
    "sitting",
    "caf\u00e9",
    "cafe",
    "ni\u00f1o",
    "nino",
    "flaw",
    "lawn",
    NA_character_,
    "abc"
  )
  y_vals <- c(
    "",
    "a",
    "b",
    "ab",
    "ba",
    "abc",
    "bac",
    "acbd",
    "sitting",
    "kitten",
    "caf\u00e9",
    "caf\u00e8",
    "ni\u00f1a",
    "lawn",
    "flaws",
    NA_character_
  )

  for (method in c("osa", "lv", "dl", "hamming", "lcs")) {
    for (md in c(0, 1, 2, 3)) {
      actual <- fst_stringdist_single_col_matches(
        x_vals,
        y_vals,
        max_dist = md,
        method = method,
        distance_col = "distance"
      )

      grid <- expand.grid(x = seq_along(x_vals), y = seq_along(y_vals))
      grid$distance <- stringdist::stringdist(
        x_vals[grid$x],
        y_vals[grid$y],
        method = method
      )
      expected <- grid[!is.na(grid$distance) & grid$distance <= md, ]
      attr(expected, "out.attrs") <- NULL

      actual <- actual[order(actual$x, actual$y), ]
      expected <- expected[order(expected$x, expected$y), ]
      rownames(expected) <- NULL

      expect_equal(
        as.data.frame(actual),
        expected,
        info = paste(method, "max_dist =", md)
      )
    }
  }
})

test_that("soundex fast path agrees exactly with stringdist", {
  x <- data.frame(
    name = c(
      "Robert",
      "Rupert",
      "Rubin",
      "Ashcraft",
      "Tymczak",
      "",
      NA_character_
    )
  )
  y <- data.frame(
    ref = c(
      "Rupert",
      "Robert",
      "Rabin",
      "Ashcroft",
      "Pfister",
      "",
      NA_character_
    )
  )

  res <- fuzzystring_inner_join(
    x,
    y,
    by = c(name = "ref"),
    method = "soundex",
    distance_col = "distance"
  )

  grid <- expand.grid(x = seq_len(nrow(x)), y = seq_len(nrow(y)))
  d <- stringdist::stringdist(x$name[grid$x], y$ref[grid$y], method = "soundex")
  keep <- !is.na(d) & d <= 0.5
  expected <- data.frame(
    name = x$name[grid$x[keep]],
    ref = y$ref[grid$y[keep]],
    distance = d[keep]
  )
  expected <- expected[order(grid$x[keep], grid$y[keep]), ]
  rownames(expected) <- NULL

  expect_equal(res, expected)
})

test_that("custom weights < 1 and useBytes = TRUE are not dropped by length pruning", {
  x <- data.frame(a = c("ab", "caf\u00e9"))
  y <- data.frame(b = c("abcd", "cafe"))

  res_weight <- fuzzystring_inner_join(
    x,
    y,
    by = c(a = "b"),
    method = "lv",
    max_dist = 1,
    weight = c(d = 0.5, i = 0.5, s = 1, t = 1),
    distance_col = "distance"
  )
  expect_equal(res_weight$a, c("ab", "caf\u00e9"))
  expect_equal(res_weight$b, c("abcd", "cafe"))
  expect_equal(res_weight$distance, c(1, 1))

  res_bytes <- fuzzystring_inner_join(
    data.frame(a = "caf\u00e9"),
    data.frame(b = "cafe"),
    by = c(a = "b"),
    method = "lv",
    max_dist = 1,
    useBytes = TRUE,
    distance_col = "distance"
  )
  expect_equal(nrow(res_bytes), 0L)

  res_bytes2 <- fuzzystring_inner_join(
    data.frame(a = "caf\u00e9"),
    data.frame(b = "cafe"),
    by = c(a = "b"),
    method = "lv",
    max_dist = 2,
    useBytes = TRUE,
    distance_col = "distance"
  )
  expect_equal(nrow(res_bytes2), 1L)
  expect_equal(res_bytes2$distance, 2)
})

test_that("returned data.table supports in-place modification without selfref warning", {
  x <- data.table::data.table(id = 1:3, label = c("alpha", "bravo", "charlie"))
  y <- data.table::data.table(id = 10:12, label = c("alphx", "bravo", "delta"))

  res <- fuzzystring_inner_join(x, y, by = "label", max_dist = 1)
  expect_s3_class(res, "data.table")
  expect_no_warning(res[, added := 1L])
  expect_equal(res$added, c(1L, 1L))
  expect_identical(names(x), c("id", "label"))
  expect_identical(names(y), c("id", "label"))
})

test_that("custom suffix works and distance_col collision with suffixed overlap is rejected", {
  x <- data.frame(key = c("alpha", "beta"), val = 1:2)
  y <- data.frame(key = c("alphx", "gamma"), val = 10:11)

  res <- fuzzystring_inner_join(
    x,
    y,
    by = "key",
    max_dist = 1,
    suffix = c("_left", "_right")
  )
  expect_named(res, c("key_left", "val_left", "key_right", "val_right"))

  expect_error(
    fuzzystring_inner_join(
      x,
      y,
      by = "key",
      max_dist = 1,
      distance_col = "key.x"
    ),
    "must not collide"
  )
  expect_error(
    fuzzystring_inner_join(x, y, by = "key", suffix = "only_one"),
    "length 2"
  )
})

test_that("zero-row inputs and all-NA columns behave cleanly across all modes", {
  empty_x <- data.frame(a = character(0), v = integer(0))
  nonempty_y <- data.frame(b = c("alpha", "beta"), w = 1:2)

  expect_equal(
    nrow(fuzzystring_inner_join(empty_x, nonempty_y, by = c(a = "b"))),
    0L
  )
  expect_equal(
    nrow(fuzzystring_left_join(empty_x, nonempty_y, by = c(a = "b"))),
    0L
  )
  expect_equal(
    nrow(fuzzystring_right_join(empty_x, nonempty_y, by = c(a = "b"))),
    2L
  )
  expect_equal(
    nrow(fuzzystring_full_join(empty_x, nonempty_y, by = c(a = "b"))),
    2L
  )
  expect_equal(
    nrow(fuzzystring_semi_join(empty_x, nonempty_y, by = c(a = "b"))),
    0L
  )
  expect_equal(
    nrow(fuzzystring_anti_join(empty_x, nonempty_y, by = c(a = "b"))),
    0L
  )

  na_x <- data.frame(a = c(NA_character_, NA_character_))
  na_y <- data.frame(b = c(NA_character_, "alpha"))
  expect_equal(nrow(fuzzystring_inner_join(na_x, na_y, by = c(a = "b"))), 0L)
  expect_equal(nrow(fuzzystring_left_join(na_x, na_y, by = c(a = "b"))), 2L)
})

test_that("full join places unmatched y rows at the end and multi-column handles cardinality order", {
  x <- data.frame(k = c("alpha", "beta"))
  y <- data.frame(k = c("alphx", "omega"))

  res_full <- fuzzystring_full_join(x, y, by = "k", max_dist = 1)
  expect_equal(res_full$k.x, c("alpha", "beta", NA_character_))
  expect_equal(res_full$k.y, c("alphx", NA_character_, "omega"))

  x_mc <- data.frame(
    high = paste0("item_", sprintf("%02d", 1:50), "_", sprintf("%02d", 1:50)),
    low = rep(c("north", "south"), each = 25)
  )
  y_mc <- data.frame(
    high2 = c("item_01_01", "item_26_26", "other_99_99"),
    low2 = c("nort", "sout", "west")
  )
  res_mc <- fuzzystring_inner_join(
    x_mc,
    y_mc,
    by = c(high = "high2", low = "low2"),
    max_dist = 1,
    distance_col = "dist"
  )
  expect_equal(nrow(res_mc), 2L)
  expect_equal(res_mc$high, c("item_01_01", "item_26_26"))
  expect_equal(res_mc$dist, c(1, 1))
})
