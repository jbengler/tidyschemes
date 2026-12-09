test_that("tidyscheme() splits a table into schemes by the scheme column", {
  tbl <- data.frame(
    scheme = c("WT", "WT", "mut", "mut", "mut"),
    element = c("CMV", "EGFP", "CMV", "EGFP", "WPRE")
  )
  f <- tidyscheme(tbl)
  expect_equal(f$mode, "label")
  e <- get_elements(f)
  expect_equal(e$scheme, c(1, 1, 2, 2, 2))
  expect_equal(unique(e$scheme_label), c("WT", "mut"))
  expect_equal(e$position, c(1, 2, 1, 2, 3))
})

test_that("factor levels set the order; numbers group without labels", {
  tbl <- data.frame(scheme = factor(c("a", "b"), levels = c("b", "a")), element = c("X", "Y"))
  expect_equal(get_elements(tidyscheme(tbl))$scheme_label, c("b", "a"))
  expect_equal(get_elements(tidyscheme(tbl))$element, c("Y", "X"))
  num <- data.frame(scheme = c(2, 2, 1), element = c("A", "B", "C"))
  e <- get_elements(tidyscheme(num))
  expect_true(all(is.na(e$scheme_label)))
  expect_equal(e$element, c("A", "B", "C"))
  expect_error(tidyscheme(data.frame(scheme = c("a", NA), element = c("A", "B"))), "missing")
})

test_that("a table without a scheme column is one scheme", {
  f <- tidyscheme(data.frame(element = c("A", "B", "C")))
  expect_length(f$schemes, 1)
  expect_null(f$schemes[[1]]$label)
})

test_that("a table with start is drawn to scale, with length per scheme", {
  tbl <- data.frame(
    scheme = c("P1", "P1", "P2"), element = c("A", "B", "A"),
    start = c(1, 51, 1), end = c(50, 100, 50), length = c(200, 200, 100)
  )
  f <- tidyscheme(tbl) |> adjust_size(width = 100)
  expect_equal(f$mode, "scaled")
  expect_equal(vapply(f$schemes, `[[`, numeric(1), "length"), c(200, 100))
  expect_equal(attr(get_elements(f), "mm_per_unit"), 0.5)
  bad <- tbl
  bad$length[2] <- 300
  expect_error(tidyscheme(bad), "same in all rows")
})

test_that("fill, shape and label columns style single elements", {
  tbl <- scheme_table(WT = "CMV-EGFP", mut = "CMV-EGFP")
  tbl$fill <- c(NA, NA, NA, "#D55E00")
  tbl$shape <- c(NA, NA, "tick", NA)
  tbl$label <- c(NA, "EGFP (WT)", NA, NA)
  e <- get_elements(tidyscheme(tbl))
  expect_equal(e$fill[4], "#D55E00")
  expect_equal(e$fill[2], "#56B4E9")
  expect_equal(e$shape, c("box", "box", "tick", "box"))
  expect_equal(e$label, c("CMV", "EGFP (WT)", "CMV", "EGFP"))
  expect_equal(e$element[2], "EGFP")
  # the label sets the box width
  expect_gt(e$width[2], e$width[4])
})

test_that("verbs override the table's columns", {
  tbl <- data.frame(element = c("A", "B"), fill = c("red", NA), shape = c(NA, "tick"))
  e <- get_elements(tidyscheme(tbl) |>
    adjust_colors(c(A = "blue")) |>
    adjust_shapes(c(B = "box")))
  expect_equal(e$fill[1], "blue")
  expect_equal(e$shape[2], "box")
})

test_that("elements coloured in every row don't use up default colours", {
  tbl <- data.frame(element = c("A", "B"), fill = c("red", NA))
  e <- get_elements(tidyscheme(tbl))
  expect_equal(e$fill, c("red", "#0072B2"))
})

test_that("table columns are checked", {
  expect_error(tidyscheme(data.frame(element = "A", fill = "nocolour")), "invalid colour")
  expect_error(tidyscheme(data.frame(element = "A", shape = "star")), "unknown shape")
  expect_error(tidyscheme(data.frame(element = "A", length = 10)), "only used")
  expect_error(tidyscheme(data.frame(element = character())), "at least one row")
  expect_error(tidyscheme("A-B"), "add_scheme")
  expect_error(tidyscheme(list(1)), "data frame")
})

test_that("extra columns are kept out of the way", {
  tbl <- data.frame(element = c("A", "B"), note = c("x", "y"), source = 1:2)
  expect_equal(get_elements(tidyscheme(tbl))$element, c("A", "B"))
})

test_that("add_scheme() takes one scheme, also from a table", {
  f <- tidyscheme() |> add_scheme(data.frame(scheme = "X", element = c("A", "B")))
  expect_equal(f$schemes[[1]]$label, "X")
  f2 <- tidyscheme() |> add_scheme(data.frame(scheme = "X", element = "A"), label = "Y")
  expect_equal(f2$schemes[[1]]$label, "Y")
  expect_error(
    tidyscheme() |> add_scheme(data.frame(scheme = c("X", "Y"), element = c("A", "B"))),
    "adds one scheme"
  )
  # tables and strings mix, as long as neither is drawn to scale
  f3 <- tidyscheme(scheme_table(a = "A-B")) |> add_scheme("C-D", label = "b")
  expect_equal(get_elements(f3)$scheme_label, c("a", "a", "b", "b"))
  expect_error(f3 |> add_scheme(data.frame(element = "A", start = 1)), "Can't mix")
})

test_that("scheme_table() splits strings into a table", {
  tbl <- scheme_table(WT = "CMV-EGFP", inv = "CMV-<EGFP")
  expect_s3_class(tbl, "tbl_df")
  expect_equal(names(tbl), c("scheme", "element", "strand"))
  expect_equal(tbl$scheme, c("WT", "WT", "inv", "inv"))
  expect_equal(tbl$strand, c(NA, NA, NA, "-"))
  un <- scheme_table("A-B", "C")
  expect_equal(un$scheme, c(1L, 1L, 2L))
  expect_equal(scheme_table("A_B", sep = "_")$element, c("A", "B"))
  expect_error(scheme_table(a = "A", "B"), "all schemes or none")
  expect_error(scheme_table(a = "A", a = "B"), "unique")
  expect_error(scheme_table(), "one or more")
  expect_error(scheme_table("A--B"), "empty element")
})

test_that("an empty figure shows a dashed placeholder line", {
  f <- tidyscheme()
  expect_null(f$mode)
  gt <- tidyschemes:::scheme_gtable(f)
  expect_equal(as.numeric(gt$widths), c(0, 80))
  expect_equal(sum(as.numeric(gt$heights)), 4 + 2)
  line <- gt$grobs[[which(gt$layout$name == "panel-1")]]
  expect_equal(line$gp$lty, "22")
  expect_equal(nrow(get_elements(f)), 0)
  expect_equal(format(f), "<tidyscheme> no schemes yet")
  expect_message(print(f), "no schemes yet")
  file <- withr::local_tempfile(fileext = ".pdf")
  expect_warning(save_scheme(f, file), "no schemes")
})

test_that("the first scheme sets the mode of an empty figure", {
  f <- tidyscheme() |> adjust_size(width = 50)
  expect_equal(get_elements(f |> add_scheme(data.frame(element = "A", start = 1, end = 10)))$width, 50)
  expect_error(f |> add_scheme("A-B"), "can't have a set")
  expect_equal((tidyscheme() |> add_scheme("A"))$mode, "label")
})
