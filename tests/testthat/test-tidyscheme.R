test_that("schemes are parsed into elements", {
  v <- tidyscheme() |> add_scheme(" CMV - EGFP -WPRE ")
  e <- get_elements(v)
  expect_equal(e$element, c("CMV", "EGFP", "WPRE"))
  expect_equal(e$position, 1:3)
  expect_true(all(is.na(e$strand)))
  expect_true(all(e$shape == "box"))
})

test_that("strand marks are parsed and stripped", {
  e <- get_elements(tidyscheme() |> add_scheme("CAG-<EGFP->WPRE"))
  expect_equal(e$element, c("CAG", "EGFP", "WPRE"))
  expect_equal(e$strand, c(NA, "-", "+"))
})

test_that("separators are literal and can be set per scheme", {
  v <- tidyscheme() |> add_scheme("A.B|C", sep = ".") |> add_scheme("D|E", sep = "|")
  e <- get_elements(v)
  expect_equal(e$element[e$scheme == 1], c("A", "B|C"))
  expect_equal(e$element[e$scheme == 2], c("D", "E"))
})

test_that("bad schemes give clear errors", {
  expect_error(tidyscheme() |> add_scheme("A--B"), "empty element")
  expect_error(tidyscheme() |> add_scheme("-A-B"), "start or end")
  expect_error(tidyscheme() |> add_scheme("A-B-"), "start or end")
  expect_error(tidyscheme() |> add_scheme(""), "at least one")
  expect_error(tidyscheme() |> add_scheme(c("A", "B")), "single string")
  expect_error(tidyscheme() |> add_scheme("A-<-B"), "empty element")
  expect_error(tidyscheme() |> add_scheme("A", sep = ""), "sep")
  expect_error(tidyscheme() |> add_scheme("A", sep = "<"), "strand")
  expect_error(tidyscheme() |> add_scheme("A", label = 1), "label")
  expect_error(add_scheme("A-B", "C"), "tidyscheme")
})

test_that("schemes stack in the order they are added", {
  v <- tidyscheme() |> add_scheme("A-B", label = "one") |> add_scheme("C", label = "two")
  e <- get_elements(v)
  expect_equal(unique(e$scheme_label), c("one", "two"))
  expect_equal(e$scheme, c(1L, 1L, 2L))
})

test_that("boxes are as wide as their labels, with a minimum", {
  v <- tidyscheme() |> add_scheme("A-mCherry-mCherry") |> adjust_size(padding = 1, min_width = 4, spacing = 2, extend = 3)
  e <- get_elements(v)
  expect_equal(e$width[1], 4)
  expect_gt(e$width[2], e$width[1])
  expect_equal(e$width[2], e$width[3])
  expect_equal(e$xmin[1], 3)
  expect_equal(e$xmin[2], e$xmax[1] + 2)
})
