test_that("// in a string is a break that cuts the backbone", {
  f <- tidyscheme() |> add_scheme("A-//-B") |> adjust_size(spacing = 2, break_width = 3, extend = 1)
  lay <- tidyschemes:::scheme_layout(f)
  e <- lay$elements
  expect_equal(e$shape, c("box", "break", "box"))
  expect_equal(e$width[2], 3)
  expect_true(is.na(e$fill[2]))
  expect_equal(e$stroke[2], "grey30")
  # two pieces of backbone, ending at the break
  expect_equal(nrow(lay$lines), 2)
  expect_equal(lay$lines$x1[1], e$xmin[2])
  expect_equal(lay$lines$x0[2], e$xmax[2])
})

test_that("breaks are drawn as two slashes", {
  gt <- tidyschemes:::scheme_gtable(tidyscheme() |> add_scheme("A-//-B"))
  panel <- gt$grobs[[which(gt$layout$name == "panel-1")]]
  slashes <- panel$children[[length(panel$children)]]
  expect_s3_class(slashes, "segments")
  expect_length(slashes$x0, 2)
  backbone <- panel$children[[1]]
  expect_length(backbone$x0, 2)
})

test_that("breaks can't be recoloured into boxes or misused as separators", {
  f <- tidyscheme() |> add_scheme("A-//-B") |> adjust_shapes(c(`//` = "box"))
  expect_equal(get_elements(f)$shape[2], "break")
  expect_error(tidyscheme() |> add_scheme("A/B", sep = "/"), "break")
  # a strand mark on a break is dropped
  expect_equal(get_elements(tidyscheme() |> add_scheme("A-<//-B"))$shape[2], "break")
})

test_that("breaks hide positions in schemes drawn to scale", {
  df <- data.frame(element = c("A", "//", "B"), start = c(1, 11, 61), end = c(10, 60, 70))
  f <- tidyscheme() |> add_scheme(df) |> adjust_size(width = 23, break_width = 3)
  e <- get_elements(f)
  # 20 visible positions in 20 mm, plus a 3 mm break
  expect_equal(attr(e, "mm_per_unit"), 1)
  expect_equal(e$xmin, c(0, 10, 13))
  expect_equal(e$xmax, c(10, 13, 23))
})

test_that("breaks must not overlap elements", {
  df <- data.frame(element = c("A", "//"), start = c(1, 5), end = c(10, 20))
  expect_error(tidyscheme() |> add_scheme(df), "overlaps")
  df2 <- data.frame(element = c("//", "//"), start = c(1, 5), end = c(10, 20))
  expect_error(tidyscheme() |> add_scheme(df2), "another break")
})
