domains <- function() {
  data.frame(element = c("A", "B"), start = c(1, 51), end = c(50, 100))
}

test_that("data frames are drawn to scale", {
  f <- tidyscheme() |> add_scheme(domains(), length = 200) |> adjust_size(width = 100)
  e <- get_elements(f)
  expect_equal(attr(e, "mm_per_unit"), 0.5)
  expect_equal(e$xmin, c(0, 25))
  expect_equal(e$width, c(25, 25))
  expect_equal(e$start, c(1, 51))
  gt <- tidyschemes:::scheme_gtable(f)
  expect_equal(as.numeric(gt$widths)[2], 100)
})

test_that("all schemes share the scale of the longest", {
  f <- tidyscheme() |> add_scheme(domains(), length = 200) |>
    add_scheme(domains(), length = 100) |>
    adjust_size(width = 100)
  lay <- tidyschemes:::scheme_layout(f)
  expect_equal(lay$lines$x1, c(100, 50))
  expect_equal(lay$elements$width, rep(25, 4))
})

test_that("length defaults to the largest end and is checked", {
  lay <- tidyschemes:::scheme_layout(tidyscheme() |> add_scheme(domains()))
  expect_equal(lay$lines$x1, 80)
  expect_error(tidyscheme() |> add_scheme(domains(), length = 50), "at least the largest")
  expect_error(add_scheme(tidyscheme() |> add_scheme("A-B"), "C", length = 10), "only used")
})

test_that("single positions become sites centred on their position", {
  df <- data.frame(element = c("A", "pY"), start = c(1, 10), end = c(20, NA))
  e <- get_elements(tidyscheme() |> add_scheme(df, length = 20) |> adjust_size(width = 20) |>
    adjust_shapes(c(pY = "tick")))
  expect_equal(e$end, c(20, 10))
  expect_equal(e$xmin[2], 9.5)
  expect_true(e$label_above[2])
})

test_that("labels that don't fit go above their box", {
  df <- data.frame(element = c("tiny", "a long domain name"), start = c(1, 11), end = c(2, 100))
  e <- get_elements(tidyscheme() |> add_scheme(df) |> adjust_size(width = 100))
  expect_equal(e$label_above, c(TRUE, FALSE))
  expect_equal(e$text_color[1], "black")
})

test_that("overlapping labels above give a warning", {
  df <- data.frame(element = c("first", "second"), start = c(1, 3), end = c(1, 3))
  f <- tidyscheme() |> add_scheme(df, length = 100) |> adjust_shapes(c(first = "tick", second = "tick"))
  expect_warning(get_elements(f), "overlap")
})

test_that("data frames are checked", {
  expect_error(tidyscheme(data.frame(name = "A")), "element")
  expect_error(tidyscheme(data.frame(element = "A", end = 2)), "needs a")
  expect_error(tidyscheme(data.frame(element = "A", start = 0, end = 2)), "at least 1")
  expect_error(tidyscheme(data.frame(element = "A", start = 5, end = 2)), "not be before")
  expect_error(tidyscheme(data.frame(element = NA, start = 1, end = 2)), "missing")
  expect_error(tidyscheme(data.frame(element = "A", start = 1, end = 2, strand = "x")), "strand")
  expect_error(tidyscheme(data.frame(element = character(), start = numeric())), "at least one row")
})

test_that("strings and data frames don't mix", {
  expect_error(add_scheme(tidyscheme() |> add_scheme("A-B"), domains()), "Can't mix")
  expect_error(add_scheme(tidyscheme() |> add_scheme(domains()), "A-B"), "Can't mix")
})

test_that("width can only be set for schemes drawn to scale", {
  expect_error(adjust_size(tidyscheme() |> add_scheme("A-B"), width = 50), "can't be set")
  expect_error(adjust_size(tidyscheme() |> add_scheme(domains()), height = 50), "can't be set")
})

test_that("schemes drawn to scale align on an element", {
  a <- data.frame(element = c("X", "K"), start = c(1, 101), end = c(100, 150))
  b <- data.frame(element = "K", start = 1, end = 50)
  e <- get_elements(tidyscheme() |> add_scheme(a) |> add_scheme(b) |> align_schemes("K"))
  k <- e[e$element == "K", ]
  expect_equal(k$xmin[1], k$xmin[2])
})
