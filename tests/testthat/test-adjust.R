test_that("colours go by element name across schemes", {
  v <- tidyscheme() |> add_scheme("CMV-EGFP-WPRE") |>
    add_scheme("CAG-EGFP-EGFP") |>
    adjust_colors(c(EGFP = "#009E73"))
  e <- get_elements(v)
  expect_true(all(e$fill[e$element == "EGFP"] == "#009E73"))
})

test_that("default colours are shared by name and skip coloured elements", {
  v <- tidyscheme() |> add_scheme("A-B-C") |> add_scheme("C-A") |> adjust_colors(c(A = "grey80"))
  e <- get_elements(v)
  expect_equal(e$fill[e$element == "B"], "#0072B2")
  expect_equal(unique(e$fill[e$element == "C"]), "#56B4E9")
  expect_true(all(e$fill[e$element == "A"] == "grey80"))
})

test_that("many elements still get distinct default colours", {
  e <- get_elements(tidyscheme() |> add_scheme(paste(LETTERS[1:10], collapse = "-")))
  expect_equal(length(unique(e$fill)), 10)
})

test_that("colours can be limited to schemes and add up", {
  v <- tidyscheme() |> add_scheme("A-B", label = "x") |>
    add_scheme("A-B", label = "y") |>
    adjust_colors(c(A = "red", B = "blue")) |>
    adjust_colors(c(A = "black"), scheme = "y")
  e <- get_elements(v)
  expect_equal(e$fill, c("red", "blue", "black", "blue"))
  v2 <- adjust_colors(v, c(B = "green"), scheme = 1)
  expect_equal(get_elements(v2)$fill, c("red", "green", "black", "blue"))
})

test_that("adjust_colors() checks its input", {
  v <- tidyscheme() |> add_scheme("A-B")
  expect_error(adjust_colors(v, "red"), "named")
  expect_error(adjust_colors(v, c(A = "notacolour")), "invalid")
  expect_error(adjust_colors(v, c(A = "red", A = "blue")), "more than once")
  expect_error(adjust_colors(v, c(A = "red"), scheme = "nope"), "Can't find")
  expect_error(adjust_colors(v, c(A = "red"), scheme = 3), "between 1 and 1")
  expect_warning(adjust_colors(v, c(Z = "red")), "No element")
  expect_error(adjust_colors(1, c(A = "red")), "tidyscheme")
})

test_that("outlines are a darker shade of the fill", {
  e <- get_elements(tidyscheme() |> add_scheme("A-B") |> adjust_colors(c(A = "#009E73", B = "white")))
  expect_equal(e$stroke, c("#005F45", "#999999"))
  expect_equal(tidyschemes:::darken(c("#FF000080", "red")), c("#99000080", "#990000"))
})

test_that("label colour contrasts with the box", {
  expect_equal(tidyschemes:::text_color(c("white", "black", "grey40", "yellow", "navy")),
               c("black", "white", "white", "black", "white"))
})

test_that("schemes align on the centre of an element", {
  v <- tidyscheme() |> add_scheme("CMV-EGFP-WPRE") |>
    add_scheme("CAG-HA-tag-EGFP-WPRE") |>
    align_schemes("EGFP")
  e <- get_elements(v)
  g <- e[e$element == "EGFP", ]
  expect_equal((g$xmin[1] + g$xmax[1]) / 2, (g$xmin[2] + g$xmax[2]) / 2)
  # the scheme reaching furthest left starts at the left edge
  expect_equal(min(e$xmin), scheme_style_extend(v))
})

test_that("alignment can use a later occurrence", {
  v <- tidyscheme() |> add_scheme("A-X-B-X") |>
    add_scheme("X-C-X") |>
    align_schemes("X", occurrence = 2)
  e <- get_elements(v)
  centre <- function(r) (r$xmin + r$xmax) / 2
  expect_equal(centre(e[e$scheme == 1 & e$position == 4, ]), centre(e[e$scheme == 2 & e$position == 3, ]))
  short <- add_scheme(v, "X-D")
  expect_warning(get_elements(short), "\"X\" 2 times")
})

test_that("schemes without the element warn and stay at the left", {
  v <- tidyscheme() |> add_scheme("CMV-EGFP-WPRE", label = "a") |>
    add_scheme("CAG-HA-EGFP", label = "b") |>
    add_scheme("EF1a-Cre", label = "c") |>
    align_schemes("EGFP")
  expect_warning(e <- get_elements(v), "\"c\" does not have")
  expect_equal(min(e$xmin[e$scheme == 3]), scheme_style_extend(v))
  expect_warning(get_elements(align_schemes(v, "nope")), "No scheme has")
  expect_silent(get_elements(align_schemes(v, NULL)))
})

test_that("align_schemes() checks its input", {
  v <- tidyscheme() |> add_scheme("A")
  expect_error(align_schemes(v, 1), "by")
  expect_error(align_schemes(v, "A", occurrence = 0), "occurrence")
})

test_that("sizes can be adjusted and set as options", {
  v <- tidyscheme() |> add_scheme("A-B")
  expect_error(adjust_size(v, width = 50), "can't be set")
  expect_error(adjust_size(v, box_height = 0), "positive")
  expect_error(adjust_size(v, gap = -1), "non-negative")
  v2 <- adjust_size(v, box_height = 0.5, units = "cm")
  gt <- tidyschemes:::scheme_gtable(v2)
  expect_equal(as.numeric(gt$heights), c(1, 5, 1))
  withr::with_options(list(tidyschemes.box_height = 7), {
    expect_equal(as.numeric(tidyschemes:::scheme_gtable(v)$heights), c(1, 7, 1))
  })
  old <- tidyschemes_options(fontsize = 9)
  on.exit(options(old))
  expect_equal(getOption("tidyschemes.fontsize"), 9)
})
