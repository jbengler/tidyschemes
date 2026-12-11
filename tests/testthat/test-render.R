test_that("the gtable has one panel per scheme, sized in mm", {
  v <- tidyscheme() |> add_scheme("A-B", label = "one") |>
    add_scheme("C") |>
    adjust_size(box_height = 4, gap = 2)
  gt <- tidyschemes:::scheme_gtable(v)
  expect_s3_class(gt, "gtable")
  expect_equal(sort(grep("^panel", gt$layout$name, value = TRUE)), c("panel-1", "panel-2"))
  expect_equal(as.numeric(gt$heights), c(1, 4, 2, 4, 1))
  e <- get_elements(v)
  expect_equal(as.numeric(gt$widths)[2], max(e$xmax) + tidyschemes:::scheme_style(v)$extend)
  expect_gt(as.numeric(gt$widths)[1], 0)
})

test_that("boxes have rounded corners, capped at half their size", {
  v <- tidyscheme() |> add_scheme("A-B")
  boxes <- function(v) {
    gt <- tidyschemes:::scheme_gtable(v)
    gt$grobs[[which(gt$layout$name == "panel-1")]]$children[[2]]
  }
  b <- boxes(adjust_size(v, radius = 1.5))
  expect_s3_class(b$children[[1]], "roundrect")
  expect_equal(as.numeric(b$children[[1]]$r), 1.5)
  expect_equal(b$children[[1]]$gp$col, get_elements(v)$stroke[1])
  big <- boxes(adjust_size(v, radius = 10, box_height = 4))
  expect_equal(as.numeric(big$children[[1]]$r), 2)
  expect_s3_class(boxes(adjust_size(v, radius = 0)), "rect")
  expect_error(adjust_size(v, radius = -1), "non-negative")
})

test_that("without labels the label column has no width", {
  gt <- tidyschemes:::scheme_gtable(tidyscheme() |> add_scheme("A-B"))
  expect_equal(as.numeric(gt$widths)[1], 0)
})

test_that("schemes print and save at their size", {
  v <- tidyscheme() |> add_scheme("CMV-EGFP-WPRE", label = "x")
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  expect_invisible(print(v))
  svg_ok <- requireNamespace("svglite", quietly = TRUE) || capabilities("cairo")
  for (ext in c("pdf", "png", if (svg_ok) "svg")) {
    f <- withr::local_tempfile(fileext = paste0(".", ext))
    # returned visibly, so a pipe ending in save_scheme() also draws it
    expect_visible(save_scheme(v, f))
    expect_true(file.exists(f))
  }
  expect_error(save_scheme(v, withr::local_tempfile(fileext = ".doc")), "Can't save")
})

test_that("schemes work in tidylayouts", {
  skip_if_not_installed("tidylayouts")
  v <- tidyscheme() |> add_scheme("CMV-EGFP-WPRE") |> add_scheme("CAG-EGFP")
  gt <- tidylayouts::as_layout_gtable(v)
  expect_s3_class(gt, "gtable")
  layout <- tidylayouts::new_row(v, v)
  f <- withr::local_tempfile(fileext = ".pdf")
  expect_no_error(suppressMessages(tidylayouts::save_layout(layout, f)))
  expect_true(file.exists(f))
})

test_that("the backbone is dark grey", {
  gt <- tidyschemes:::scheme_gtable(tidyscheme() |> add_scheme("A-B"))
  backbone <- gt$grobs[[which(gt$layout$name == "panel-1")]]$children[[1]]
  expect_equal(backbone$gp$col, "grey30")
})
