test_that("common sites get their shape by name, ignoring case", {
  e <- get_elements(tidyscheme() |> add_scheme("CMV-LoxP-EGFP-ecori-FRT-NotI"))
  expect_equal(e$shape, c("box", "triangle", "box", "tick", "triangle", "tick"))
  expect_true(all(c("loxP", "lox2272", "FRT") %in% site_names()$recombination))
  expect_true(all(c("EcoRI", "BamHI", "NotI") %in% site_names()$restriction))
})

test_that("adjust_shapes() overrides by name and scheme", {
  v <- tidyscheme() |> add_scheme("A-rox-F3", label = "a") |>
    add_scheme("A-rox", label = "b") |>
    adjust_shapes(c(rox = "triangle", F3 = "box", A = "tick")) |>
    adjust_shapes(c(rox = "box"), scheme = "b")
  e <- get_elements(v)
  expect_equal(e$shape, c("tick", "triangle", "box", "tick", "box"))
})

test_that("adjust_shapes() checks its input", {
  v <- tidyscheme() |> add_scheme("A")
  expect_error(adjust_shapes(v, "box"), "named")
  expect_error(adjust_shapes(v, c(A = "circle")), "unknown shape")
  expect_error(adjust_shapes(v, c(A = "box", A = "tick")), "more than once")
  expect_error(adjust_shapes(v, scheme = 1), "needs")
  expect_error(adjust_shapes(v, site_labels = "yes"), "site_labels")
})

test_that("ticks take no width and have no fill", {
  e <- get_elements(tidyscheme() |> add_scheme("A-EcoRI-B") |> adjust_shapes(site_labels = FALSE) |>
    adjust_size(spacing = 2))
  tick <- e[e$element == "EcoRI", ]
  expect_equal(tick$width, 0)
  expect_true(is.na(tick$fill))
  expect_equal(tick$stroke, "grey30")
  expect_equal(tick$xmin - e$xmax[1], 2)
  expect_equal(e$xmin[3] - tick$xmin, 2)
})

test_that("ticks can be coloured", {
  e <- get_elements(tidyscheme() |> add_scheme("A-EcoRI") |> adjust_colors(c(EcoRI = "red")))
  expect_equal(e$stroke[2], "red")
})

test_that("neighbouring ticks without labels are 1 mm apart", {
  e <- get_elements(tidyscheme() |> add_scheme("A-EcoRI-BamHI-B") |> adjust_shapes(site_labels = FALSE))
  expect_equal(e$xmin[3] - e$xmin[2], 1)
})

test_that("site labels don't overlap", {
  e <- get_elements(tidyscheme() |> add_scheme("A-lox2272-loxP-HA-lox2272-EcoRI-BamHI-B"))
  s <- e[e$label_above, ]
  centre <- (s$xmin + s$xmax) / 2
  left <- centre - s$label_width / 2
  right <- centre + s$label_width / 2
  expect_true(all(left[-1] - right[-nrow(s)] >= 1 - 1e-9))
})

test_that("site labels stay inside the drawing area", {
  v <- tidyscheme() |> add_scheme("lox2272-A-lox2272")
  e <- get_elements(v)
  centre <- (e$xmin + e$xmax) / 2
  expect_gte(min(centre - e$label_width / 2), 0)
  gt <- tidyschemes:::scheme_gtable(v)
  expect_gte(as.numeric(gt$widths)[2], max(centre + e$label_width / 2) - 1e-9)
})

test_that("triangles use their own default palette", {
  e <- get_elements(tidyscheme() |> add_scheme("A-loxP-B-FRT"))
  expect_equal(e$fill[e$element == "A"], "#0072B2")
  expect_equal(e$fill[e$element == "B"], "#56B4E9")
  expect_equal(e$fill[e$element == "loxP"], "#CC6677")
  expect_equal(e$fill[e$element == "FRT"], "#882255")
})

test_that("triangles point along their strand", {
  gt <- tidyschemes:::scheme_gtable(tidyscheme() |> add_scheme("loxP-A-<loxP"))
  tri <- gt$grobs[[which(gt$layout$name == "panel-1")]]$children[[4]]
  x <- as.numeric(tri$x)
  # forward: tip (3rd point) right of the base; reverse: left of it
  expect_gt(x[3], x[1])
  expect_lt(x[6], x[4])
})

test_that("site labels get their own row above the scheme", {
  v <- tidyscheme() |> add_scheme("A-loxP") |> add_scheme("B")
  gt <- tidyschemes:::scheme_gtable(v)
  expect_true("sites-1" %in% gt$layout$name)
  expect_false("sites-2" %in% gt$layout$name)
  expect_length(gt$heights, 6)
  gt2 <- tidyschemes:::scheme_gtable(adjust_shapes(v, site_labels = FALSE))
  expect_length(gt2$heights, 5)
})
