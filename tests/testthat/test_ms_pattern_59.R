# Tests for the 59 convergence patterns: map_2_patt_59() and ms_pattern_59().
#
# The expected codes are derived from the definitions of the patterns (the
# conditions on the change of the EU average, the change of the Member State,
# its position with respect to the average and the change of the absolute gap),
# not from running the functions. One case per pattern was chosen so that it
# satisfies the conditions of that pattern and of no other.
#
# Notation in each case: Member State m1 -> m2, EU average e1 -> e2.

# ---------------------------------------------------------------------------
# 1. One case for each of the 59 patterns
# ---------------------------------------------------------------------------
patt_cases <- dplyr::tribble(
  ~code, ~m1, ~m2, ~e1, ~e2,
  # C1-C20: absolute gap to the average narrows (convergence)
  1,  5, 6, 4, 6,    # EU up, MS up, above at start, still at/above at end
  2,  6, 7, 4, 8,    # EU up, MS up, from above to below
  3,  3, 6, 4, 6,    # EU up, MS up, from below to at/below
  4,  2, 7, 4, 6,    # EU up, MS up, from below to above
  5,  6, 6, 4, 6,    # EU up, MS flat, above -> at/above
  6,  6, 6, 4, 7,    # EU up, MS flat, above -> below
  7,  7, 6, 4, 6,    # EU up, MS down, above -> at/above
  8,  6, 5, 4, 6,    # EU up, MS down, above -> below
  9,  3, 4, 4, 4,    # EU flat, MS up, below -> at/below
  10, 2, 5, 4, 4,    # EU flat, MS up, below -> above
  11, 5, 4, 4, 4,    # EU flat, MS down, above -> at/above
  12, 6, 3, 4, 4,    # EU flat, MS down, above -> below
  13, 1, 2, 4, 2,    # EU down, MS up, below -> at/below
  14, 1, 3, 4, 2,    # EU down, MS up, below -> above
  15, 2, 2, 4, 2,    # EU down, MS flat, below -> at/below
  16, 2, 2, 4, 1,    # EU down, MS flat, below -> above
  17, 5, 2, 4, 2,    # EU down, MS down, above -> at/above
  18, 2, 1, 4, 0,    # EU down, MS down, below -> above
  19, 3, 2, 4, 2,    # EU down, MS down, below -> at/below
  20, 6, 1, 4, 2,    # EU down, MS down, above -> below
  # D1-D20: absolute gap widens (divergence)
  21, 4, 5, 4, 6,    # EU up, MS up, at/below -> below
  22, 5, 6, 4, 8,    # EU up, MS up, above -> below
  23, 4, 7, 4, 6,    # EU up, MS up, at/above -> above
  24, 3, 8, 4, 6,    # EU up, MS up, below -> above
  25, 4, 4, 4, 6,    # EU up, MS flat, at/below -> below
  26, 5, 5, 4, 7,    # EU up, MS flat, above -> below
  27, 4, 3, 4, 6,    # EU up, MS down, at/below -> below
  28, 5, 3, 4, 6,    # EU up, MS down, above -> below
  29, 4, 5, 4, 4,    # EU flat, MS up, at/above -> above
  30, 3, 6, 4, 4,    # EU flat, MS up, below -> above
  31, 4, 3, 4, 4,    # EU flat, MS down, at/below -> below
  32, 5, 2, 4, 4,    # EU flat, MS down, above -> below
  33, 4, 5, 4, 2,    # EU down, MS up, at/above -> above
  34, 3, 4, 4, 2,    # EU down, MS up, below -> above
  35, 4, 4, 4, 2,    # EU down, MS flat, at/above -> above
  36, 3, 3, 4, 1,    # EU down, MS flat, below -> above
  37, 4, 1, 4, 2,    # EU down, MS down, at/below -> below
  38, 5, 0, 4, 2,    # EU down, MS down, above -> below
  39, 4, 3, 4, 2,    # EU down, MS down, at/above -> above
  40, 3, 2, 4, 0,    # EU down, MS down, below -> above
  # S1-S19: absolute gap unchanged (same gap)
  41, 3, 5, 4, 6,    # EU up, MS up, below -> below
  42, 5, 7, 4, 6,    # EU up, MS up, above -> above
  43, 4, 6, 4, 6,    # EU up, MS up, equal -> equal
  44, 5, 6, 4, 7,    # EU up, MS up, above -> below
  45, 3, 7, 4, 6,    # EU up, MS up, below -> above
  46, 5, 5, 4, 6,    # EU up, MS flat, above -> below
  47, 6, 4, 4, 6,    # EU up, MS down, above -> below
  48, 3, 5, 4, 4,    # EU flat, MS up, below -> above
  49, 3, 3, 4, 4,    # EU flat, MS flat, below -> below
  50, 5, 5, 4, 4,    # EU flat, MS flat, above -> above
  51, 4, 4, 4, 4,    # EU flat, MS flat, equal -> equal
  52, 5, 3, 4, 4,    # EU flat, MS down, above -> below
  53, 2, 4, 4, 2,    # EU down, MS up, below -> above
  54, 3, 3, 4, 2,    # EU down, MS flat, below -> above
  55, 3, 1, 4, 2,    # EU down, MS down, below -> below
  56, 5, 3, 4, 2,    # EU down, MS down, above -> above
  57, 4, 2, 4, 2,    # EU down, MS down, equal -> equal
  58, 5, 1, 4, 2,    # EU down, MS down, above -> below
  59, 3, 2, 4, 1     # EU down, MS down, below -> above
)

test_that("each of the 59 patterns is assigned as defined", {
  expect_equal(sort(patt_cases$code), 1:59)
  for (i in seq_len(nrow(patt_cases))) {
    cs <- patt_cases[i, ]
    got <- map_2_patt_59(vaMS = c(cs$m1, cs$m2), vaEU = c(cs$e1, cs$e2), vaT = c(2000, 2001))
    expect_equal(got, cs$code,
                 label = paste0("pattern for MS ", cs$m1, "->", cs$m2, ", EU ", cs$e1, "->", cs$e2))
    # remap = TRUE keeps the same numbering (identity map since version 0.6.4)
    got_remap <- map_2_patt_59(vaMS = c(cs$m1, cs$m2), vaEU = c(cs$e1, cs$e2),
                               vaT = c(2000, 2001), remap = TRUE)
    expect_equal(got_remap, cs$code)
  }
})

# ---------------------------------------------------------------------------
# 2. Properties that must hold for any input
# ---------------------------------------------------------------------------
test_that("pattern family matches the change of the absolute gap", {
  # codes 1-20: gap narrows; 21-40: gap widens; 41-59: gap unchanged
  grid <- expand.grid(m1 = 0:6, m2 = 0:6, e1 = 0:6, e2 = 0:6)
  codes <- mapply(function(m1, m2, e1, e2)
    map_2_patt_59(c(m1, m2), c(e1, e2), c(2000, 2001)), grid$m1, grid$m2, grid$e1, grid$e2)
  gap_change <- abs(grid$e1 - grid$m1) - abs(grid$e2 - grid$m2)   # > 0 means narrowing

  expect_true(all(codes %in% 1:59))                # every integer case gets a pattern (never 60)
  expect_true(all(codes[gap_change > 0] %in% 1:20))
  expect_true(all(codes[gap_change < 0] %in% 21:40))
  expect_true(all(codes[gap_change == 0] %in% 41:59))
  expect_setequal(unique(codes), 1:59)             # all 59 patterns are reachable
})

test_that("direction of the EU average is consistent with the pattern", {
  # EU rising: C1-C8, D1-D8, S1-S7 (codes 1-8, 21-28, 41-47)
  # EU flat:   C9-C12, D9-D12, S8-S12 (codes 9-12, 29-32, 48-52)
  # EU falling: the remaining codes
  up   <- c(1:8, 21:28, 41:47)
  flat <- c(9:12, 29:32, 48:52)
  grid <- expand.grid(m1 = 0:5, m2 = 0:5, e1 = 1:4, e2 = 1:4)
  codes <- mapply(function(m1, m2, e1, e2)
    map_2_patt_59(c(m1, m2), c(e1, e2), c(2000, 2001)), grid$m1, grid$m2, grid$e1, grid$e2)
  expect_true(all(codes[grid$e2 > grid$e1] %in% up))
  expect_true(all(codes[grid$e2 == grid$e1] %in% flat))
  expect_true(all(codes[grid$e2 < grid$e1] %in% setdiff(1:59, c(up, flat))))
})

# ---------------------------------------------------------------------------
# 3. ms_pattern_59() on a small dataset, checked by hand
# ---------------------------------------------------------------------------
test_that("ms_pattern_59 assigns the expected patterns year by year", {
  testTB <- dplyr::tribble(
    ~time, ~countryA, ~countryB, ~countryC,
    2000,  2,         4,         6,         # EU average 4
    2001,  4,         4,         7,         # EU average 5
    2002,  4,         6,         5          # EU average 5
  )
  res <- ms_pattern_59(testTB, timeName = "time")
  expect_null(res$err)
  tags <- res$res$mat_num_tags

  expect_equal(names(tags), c("Country", "2000/2001", "2001/2002"))
  expect_equal(tags$Country, c("countryA", "countryB", "countryC"))

  # 2000/2001: EU 4 -> 5 (up)
  #   A 2 -> 4: rises, below -> below, gap 2 -> 1 (narrows)    -> C3
  #   B 4 -> 4: flat, equal -> below, gap 0 -> 1 (widens)       -> D5 (25)
  #   C 6 -> 7: rises, above -> above, gap 2 -> 2 (same)        -> S2 (42)
  expect_equal(as.numeric(tags[["2000/2001"]]), c(3, 25, 42))

  # 2001/2002: EU 5 -> 5 (flat)
  #   A 4 -> 4: flat, below -> below, gap 1 -> 1                -> S9 (49)
  #   B 4 -> 6: rises, below -> above, gap 1 -> 1               -> S8 (48)
  #   C 7 -> 5: falls, above -> equal, gap 2 -> 0 (narrows)     -> C11
  expect_equal(as.numeric(tags[["2001/2002"]]), c(49, 48, 11))

  # the label matrix carries the same codes as text
  expect_equal(as.character(res$res$mat_label_tags[["2000/2001"]]), c("3", "25", "42"))
})

test_that("ms_pattern_59 rejects invalid data", {
  okTB <- dplyr::tribble(
    ~time, ~A, ~B, ~C,
    2000,  1,  2,  3,
    2001,  2,  2,  4
  )
  # missing value
  naTB <- okTB; naTB$A[2] <- NA
  expect_false(is.null(ms_pattern_59(naTB, timeName = "time")$err))
  # time variable not present
  expect_false(is.null(ms_pattern_59(okTB, timeName = "year")$err))
  # time not ordered
  expect_false(is.null(ms_pattern_59(okTB[c(2, 1), ], timeName = "time")$err))
  # string column
  chTB <- okTB; chTB$A <- as.character(chTB$A)
  expect_false(is.null(ms_pattern_59(chTB, timeName = "time")$err))
})
