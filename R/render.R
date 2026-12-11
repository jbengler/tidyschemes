# Drawing a figure scheme ---------------------------------------------------------
#
# A figure renders to a gtable with two columns: scheme labels and schemes.
# Each scheme is a row, with gaps between them. All tracks are in mm. The
# schemes are named "panel-<i>", so tidylayouts aligns figures on them.

line_lwd <- 1.5
line_col <- "grey30"
box_lwd <- 0.75
# white space above the first and below the last scheme, so box outlines
# (drawn half outside the boxes) are not cut off
margin_mm <- 1

pt_to_mm <- 25.4 / 72.27

scheme_gtable <- function(figure, call = rlang::caller_env()) {
  if (n_schemes(figure) == 0) {
    return(placeholder_gtable(scheme_style(figure)))
  }
  lay <- scheme_layout(figure, call = call)
  st <- lay$style
  gp_text <- grid::gpar(fontsize = st$fontsize)
  n <- n_schemes(figure)

  labels <- vapply(figure$schemes, function(s) s$label %||% "", character(1))
  label_w <- if (any(nzchar(labels))) max(text_mm(labels, st$fontsize)) + 2 else 0

  # rows: margin, then per scheme an optional row for site labels and the
  # scheme itself, with gaps between schemes, then margin
  site_row_h <- st$fontsize * pt_to_mm + 1
  has_sites <- vapply(seq_len(n), function(i) {
    any(lay$elements$label_above[lay$elements$scheme == i])
  }, logical(1))
  heights <- margin_mm
  rows <- site_rows <- integer(n)
  for (i in seq_len(n)) {
    if (i > 1) heights <- c(heights, st$gap)
    if (has_sites[i]) {
      heights <- c(heights, site_row_h)
      site_rows[i] <- length(heights)
    }
    heights <- c(heights, st$box_height)
    rows[i] <- length(heights)
  }
  heights <- c(heights, margin_mm)
  gt <- gtable::gtable(
    widths = grid::unit(c(label_w, lay$width), "mm"),
    heights = grid::unit(heights, "mm"),
    name = "tidyscheme"
  )

  mm <- function(x) grid::unit(x, "mm")
  for (i in seq_len(n)) {
    e <- lay$elements[lay$elements$scheme == i, ]
    ln <- lay$lines[lay$lines$scheme == i, ]
    backbone <- grid::segmentsGrob(
      x0 = mm(ln$x0), x1 = mm(ln$x1), y0 = 0.5, y1 = 0.5,
      gp = grid::gpar(col = line_col, lwd = line_lwd, lineend = "butt")
    )
    box <- e[e$shape == "box", ]
    inside <- box[!box$label_above, ]
    text <- grid::textGrob(
      inside$label, x = mm(label_x(inside)), y = 0.5,
      gp = grid::gpar(fontsize = st$fontsize, col = inside$text_color)
    )
    gt <- gtable::gtable_add_grob(
      gt, grid::gTree(children = grid::gList(
        backbone, box_grobs(box[box$tip == 0, ], st), arrow_grobs(box[box$tip > 0, ], st),
        triangle_grobs(e[e$shape == "triangle", ], lay$sizes),
        tick_grobs(e[e$shape == "tick", ], lay$sizes), text,
        break_grobs(e[e$shape == "break", ], st)
      )),
      t = rows[i], l = 2, name = paste0("panel-", i), clip = "off"
    )
    if (has_sites[i]) {
      s <- e[e$label_above, ]
      gt <- gtable::gtable_add_grob(
        gt, grid::textGrob(s$label, x = mm((s$xmin + s$xmax) / 2), y = mm(0.6),
                           vjust = 0, gp = gp_text),
        t = site_rows[i], l = 2, name = paste0("sites-", i), clip = "off"
      )
    }
    if (nzchar(labels[i])) {
      gt <- gtable::gtable_add_grob(
        gt, grid::textGrob(labels[i], x = grid::unit(1, "npc") - grid::unit(2, "mm"),
                           hjust = 1, gp = gp_text),
        t = rows[i], l = 1, name = paste0("label-", i), clip = "off"
      )
    }
  }
  gt
}

# An empty figure: a light, dashed line where the first scheme will go, as
# wide as a scheme drawn to scale and as tall as one scheme.
placeholder_col <- "grey70"

placeholder_gtable <- function(st) {
  gt <- gtable::gtable(
    widths = grid::unit(c(0, st$width), "mm"),
    heights = grid::unit(c(margin_mm, st$box_height, margin_mm), "mm"),
    name = "tidyscheme"
  )
  line <- grid::segmentsGrob(
    x0 = 0, x1 = 1, y0 = 0.5, y1 = 0.5,
    gp = grid::gpar(col = placeholder_col, lwd = line_lwd, lty = "22", lineend = "butt")
  )
  gtable::gtable_add_grob(gt, line, t = 2, l = 2, name = "panel-1", clip = "off")
}

# Labels inside boxes sit in the middle of the box, without an arrow's tip.
label_x <- function(e) {
  left <- e$xmin + ifelse(!is.na(e$strand) & e$strand == "-", e$tip, 0)
  right <- e$xmax - ifelse(!is.na(e$strand) & e$strand == "+", e$tip, 0)
  (left + right) / 2
}

# Arrows of one scheme: boxes with a pointed end along their strand. The
# back corners are rounded like boxes; the tip is sharp.
arrow_grobs <- function(e, st) {
  if (nrow(e) == 0) {
    return(grid::nullGrob())
  }
  x <- y <- numeric(0)
  id <- integer(0)
  for (j in seq_len(nrow(e))) {
    p <- arrow_outline(e$width[j], st$box_height, e$tip[j], st$radius)
    # drawn pointing right from 0; mirror for the reverse strand
    px <- if (e$strand[j] == "-") e$xmax[j] - p$x else e$xmin[j] + p$x
    x <- c(x, px)
    y <- c(y, p$y)
    id <- c(id, rep(j, length(px)))
  }
  grid::polygonGrob(
    x = grid::unit(x, "mm"), y = grid::unit(0.5, "npc") + grid::unit(y, "mm"), id = id,
    gp = grid::gpar(fill = e$fill, col = e$stroke, lwd = box_lwd, linejoin = "round")
  )
}

# Outline of an arrow pointing right, from x = 0 to `width`, centred on
# y = 0: rounded back corners, straight sides, and a tip of length `tip`.
arrow_outline <- function(width, height, tip, radius) {
  h <- height / 2
  body <- width - tip
  r <- min(radius, h, body / 2)
  if (r > 0) {
    a <- seq(pi / 2, pi, length.out = 7) # top-left corner, top to left
    top_left <- list(x = r + r * cos(a), y = h - r + r * sin(a))
    b <- seq(pi, 3 * pi / 2, length.out = 7) # bottom-left corner, left to bottom
    bottom_left <- list(x = r + r * cos(b), y = -h + r + r * sin(b))
  } else {
    top_left <- list(x = 0, y = h)
    bottom_left <- list(x = 0, y = -h)
  }
  # clockwise: top of the body, tip, bottom of the body, then the back
  list(
    x = c(body, width, body, rev(bottom_left$x), rev(top_left$x)),
    y = c(h, 0, -h, rev(bottom_left$y), rev(top_left$y))
  )
}

# Boxes of one scheme, with rounded corners. The radius is at most half the
# box's height or width, so very small boxes become pills, not odd shapes.
box_grobs <- function(e, st) {
  if (st$radius == 0) {
    return(grid::rectGrob(
      x = grid::unit(e$xmin, "mm"), y = 0.5, width = grid::unit(e$width, "mm"),
      height = grid::unit(1, "npc"), just = c("left", "centre"),
      gp = grid::gpar(fill = e$fill, col = e$stroke, lwd = box_lwd, linejoin = "mitre")
    ))
  }
  boxes <- lapply(seq_len(nrow(e)), function(j) {
    r <- min(st$radius, st$box_height / 2, e$width[j] / 2)
    grid::roundrectGrob(
      x = grid::unit(e$xmin[j], "mm"), y = 0.5, width = grid::unit(e$width[j], "mm"),
      height = grid::unit(1, "npc"), just = c("left", "centre"), r = grid::unit(r, "mm"),
      gp = grid::gpar(fill = e$fill[j], col = e$stroke[j], lwd = box_lwd)
    )
  })
  grid::gTree(children = do.call(grid::gList, boxes))
}

# Triangles of one scheme, centred on the backbone, pointing right on the
# forward strand (and without a strand) and left on the reverse strand.
triangle_grobs <- function(e, sz) {
  if (nrow(e) == 0) {
    return(grid::nullGrob())
  }
  h <- sz$triangle_height / 2
  x <- y <- numeric(0)
  for (j in seq_len(nrow(e))) {
    reverse <- identical(e$strand[j], "-")
    back <- if (reverse) e$xmax[j] else e$xmin[j]
    tip <- if (reverse) e$xmin[j] else e$xmax[j]
    x <- c(x, back, back, tip)
    y <- c(y, -h, h, 0)
  }
  grid::polygonGrob(
    x = grid::unit(x, "mm"), y = grid::unit(0.5, "npc") + grid::unit(y, "mm"),
    id = rep(seq_len(nrow(e)), each = 3),
    gp = grid::gpar(fill = e$fill, col = e$stroke, lwd = box_lwd, linejoin = "mitre")
  )
}

# Breaks of one scheme: the backbone stops, and each end gets a slash.
break_grobs <- function(e, st) {
  if (nrow(e) == 0) {
    return(grid::nullGrob())
  }
  h <- st$box_height * 0.3
  dx <- h * 0.45
  x <- c(e$xmin, e$xmax)
  grid::segmentsGrob(
    x0 = grid::unit(x - dx, "mm"), x1 = grid::unit(x + dx, "mm"),
    y0 = grid::unit(0.5, "npc") - grid::unit(h, "mm"),
    y1 = grid::unit(0.5, "npc") + grid::unit(h, "mm"),
    gp = grid::gpar(col = rep(e$stroke, 2), lwd = line_lwd * 0.8, lineend = "butt")
  )
}

# Ticks of one scheme: vertical lines across the backbone.
tick_grobs <- function(e, sz) {
  if (nrow(e) == 0) {
    return(grid::nullGrob())
  }
  h <- sz$tick_height / 2
  grid::segmentsGrob(
    x0 = grid::unit(e$xmin, "mm"), x1 = grid::unit(e$xmin, "mm"),
    y0 = grid::unit(0.5, "npc") - grid::unit(h, "mm"),
    y1 = grid::unit(0.5, "npc") + grid::unit(h, "mm"),
    gp = grid::gpar(col = e$stroke, lwd = line_lwd, lineend = "butt")
  )
}

# Draw a gtable at its fixed size, centred on a new page.
draw_fixed <- function(gt) {
  size <- gtable_size(gt)
  grid::grid.newpage()
  vp <- grid::viewport(width = grid::unit(size[1], "mm"), height = grid::unit(size[2], "mm"))
  grid::pushViewport(vp)
  grid::grid.draw(gt)
  grid::popViewport()
}

# All tracks are in mm, so the size is known without a device.
gtable_size <- function(gt) {
  c(sum(as.numeric(gt$widths)), sum(as.numeric(gt$heights)))
}

#' Save a scheme figure
#'
#' Saves the scheme at its exact physical size. To combine it with other
#' panels, place it in a 'tidylayouts' layout instead and save the layout.
#'
#' @param figure A [tidyscheme()].
#' @param filename File name; the extension sets the format: pdf, svg, png,
#'   tiff or jpg. SVG files are written with 'svglite' if it is installed.
#' @param dpi Resolution of bitmap formats.
#'
#' @returns The figure, visibly, so a pipe that ends in `save_scheme()` also
#'   draws it.
#' @examples
#' file <- tempfile(fileext = ".pdf")
#' tidyscheme() |>
#'   add_scheme("CMV-EGFP-WPRE") |> save_scheme(file)
#' @export
save_scheme <- function(figure, filename, dpi = 300) {
  check_tidyscheme(figure)
  if (n_schemes(figure) == 0) {
    cli::cli_warn(c(
      "{.arg figure} has no schemes; saving its placeholder line.",
      "i" = "Add schemes with {.fn add_scheme}."
    ))
  }
  save_gtable(scheme_gtable(figure), filename, dpi)
  figure
}

save_gtable <- function(gt, filename, dpi, call = rlang::caller_env()) {
  if (!rlang::is_string(filename)) {
    cli::cli_abort("{.arg filename} must be a single file name.", call = call)
  }
  size <- gtable_size(gt) / 25.4
  ext <- tolower(tools::file_ext(filename))
  open <- switch(ext,
    pdf = function() grDevices::pdf(filename, width = size[1], height = size[2], useDingbats = FALSE),
    svg = svg_device(filename, size, call),
    png = bitmap_device("png", filename, size, dpi),
    tif = ,
    tiff = bitmap_device("tiff", filename, size, dpi),
    jpg = ,
    jpeg = bitmap_device("jpeg", filename, size, dpi),
    cli::cli_abort("Can't save as {.val {ext}}: use pdf, png, tiff, jpg or svg.", call = call)
  )
  before <- grDevices::dev.cur()
  open()
  dev <- grDevices::dev.cur()
  if (dev == before || dev == 1) {
    cli::cli_abort("Can't open a {.val {ext}} device to save {.file {filename}}.", call = call)
  }
  on.exit(grDevices::dev.off(dev))
  grid::grid.newpage()
  grid::grid.draw(gt)
  invisible()
}

# SVG: svglite if installed, else R's own svg(), which needs cairo. Without
# cairo, svg() only warns and opens no device.
svg_device <- function(filename, size, call) {
  function() {
    if (requireNamespace("svglite", quietly = TRUE)) {
      svglite::svglite(filename, width = size[1], height = size[2])
    } else if (capabilities("cairo")) {
      grDevices::svg(filename, width = size[1], height = size[2])
    } else {
      cli::cli_abort(c(
        "Can't save as svg: this R has no cairo support.",
        "i" = "Install {.pkg svglite} to save svg files."
      ), call = call)
    }
  }
}

bitmap_device <- function(type, filename, size, dpi) {
  function() {
    if (requireNamespace("ragg", quietly = TRUE)) {
      f <- switch(type, png = ragg::agg_png, tiff = ragg::agg_tiff, jpeg = ragg::agg_jpeg)
    } else {
      f <- switch(type, png = grDevices::png, tiff = grDevices::tiff, jpeg = grDevices::jpeg)
    }
    f(filename, width = size[1], height = size[2], units = "in", res = dpi)
  }
}

# tidylayouts integration -----------------------------------------------------------
#
# tidylayouts (in Suggests) places any object with an `as_layout_gtable()`
# method. The method is registered when tidylayouts is loaded, so neither
# package depends on the other.

as_layout_gtable.tidyscheme <- function(x, ...) {
  scheme_gtable(x)
}
