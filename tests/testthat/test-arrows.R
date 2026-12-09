test_that("boxes with a strand are arrows; boxes without stay plain", {
  f <- tidyscheme() |> add_scheme("A->B-<C") |> adjust_size(tip = 2, padding = 1, min_width = 0)
  e <- get_elements(f)
  expect_equal(e$tip, c(0, 2, 2))
  # the tip is added to the width, so labels keep their padding
  expect_equal(e$width - e$tip, e$label_width + 2)
})

test_that("the tip defaults to 40% of the box height", {
  e <- get_elements(tidyscheme() |> add_scheme(">A") |> adjust_size(box_height = 5))
  expect_equal(e$tip, 2)
})

test_that("arrows can be turned off, keeping the strand", {
  e <- get_elements(tidyscheme() |> add_scheme(">A-<B") |> adjust_shapes(arrows = FALSE))
  expect_equal(e$tip, c(0, 0))
  expect_equal(e$strand, c("+", "-"))
  expect_error(adjust_shapes(tidyscheme(), arrows = "yes"), "TRUE")
})

test_that("arrows drawn to scale keep their extent; the tip is capped", {
  d <- data.frame(element = c("long", "short"), start = c(1, 91), end = c(80, 92), strand = c("+", "-"), length = 100)
  e <- get_elements(tidyscheme(d) |> adjust_size(width = 100, tip = 2))
  expect_equal(e$width[1], 80)
  expect_equal(e$tip, c(2, 1))
})

test_that("arrows point along their strand, and labels sit in the body", {
  f <- tidyscheme() |> add_scheme(">A-<B") |> adjust_size(tip = 2)
  gt <- tidyschemes:::scheme_gtable(f)
  panel <- gt$grobs[[which(gt$layout$name == "panel-1")]]
  arrows <- panel$children[[3]]
  expect_s3_class(arrows, "polygon")
  e <- get_elements(f)
  x <- as.numeric(arrows$x)
  id <- arrows$id
  # forward: the rightmost point is the tip, at xmax; reverse: leftmost at xmin
  expect_equal(max(x[id == 1]), e$xmax[1])
  expect_equal(min(x[id == 2]), e$xmin[2])
  text <- panel$children[[6]]
  expect_equal(as.numeric(text$x), c((e$xmin[1] + e$xmax[1] - 2) / 2, (e$xmin[2] + 2 + e$xmax[2]) / 2))
})

test_that("strand in tables can be missing, + or -", {
  e <- get_elements(tidyscheme(data.frame(element = c("A", "B", "C"), strand = c(NA, "+", ""))))
  expect_equal(e$strand, c(NA, "+", NA))
  expect_error(tidyscheme(data.frame(element = "A", strand = "x")), "strand")
})

test_that("ticks, triangles and breaks never become arrows", {
  e <- get_elements(tidyscheme() |> add_scheme(">loxP-<EcoRI->//-A"))
  expect_equal(e$tip, c(0, 0, 0, 0))
  expect_true(is.na(e$strand[3]))
})

test_that("arrow outlines have square backs without a radius", {
  p <- tidyschemes:::arrow_outline(10, 4, 2, 0)
  expect_equal(p$x, c(8, 10, 8, 0, 0))
  expect_equal(p$y, c(2, 0, -2, -2, 2))
})

test_that("format shows strand marks", {
  expect_match(format(tidyscheme() |> add_scheme("A->B-<C"))[2], "A->B-<C", fixed = TRUE)
})
