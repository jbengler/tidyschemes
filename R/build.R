#' Get the elements of a scheme figure
#'
#' Returns the elements of all schemes with their colours and positions, as
#' they are drawn. Useful to check colours and alignment, or to draw the
#' schemes with other tools.
#'
#' @param figure A [tidyscheme()].
#'
#' @returns A tibble with one row per element and the columns:
#'   * `scheme`: number of the scheme, from the top.
#'   * `scheme_label`: label of the scheme, or `NA`.
#'   * `position`: position of the element in its scheme, from the left
#'     (row order for schemes drawn to scale).
#'   * `element`: name of the element.
#'   * `label`: text drawn for the element: the `label` column of a table,
#'     else the name. Empty for breaks.
#'   * `strand`: `"+"` for the forward strand, `"-"` for the reverse strand,
#'     `NA` for elements without a direction.
#'   * `start`, `end`: positions of the element, for schemes drawn to
#'     scale; `NA` otherwise.
#'   * `shape`: `"box"`, `"triangle"`, `"tick"` or `"break"`, see
#'     [adjust_shapes()].
#'   * `fill`, `stroke`, `text_color`: colours of the shape, its outline (a
#'     darker shade of the fill; for ticks and breaks the line itself) and
#'     its label. Ticks and breaks have no fill.
#'   * `label_above`: whether the label is drawn above the backbone, as for
#'     sites and boxes too narrow for their label.
#'   * `xmin`, `xmax`, `width`: horizontal extent of the shape in mm, from
#'     the left edge of the drawing area, tips of arrows included. Ticks
#'     have no width.
#'   * `tip`: length of the tip of an arrow in mm; `0` for other shapes.
#'   * `label_width`: width of the label in mm.
#'
#'   For schemes drawn to scale, the attribute `"mm_per_unit"` gives the
#'   scale: mm per position.
#' @examples
#' tidyscheme() |>
#'   add_scheme("CMV-EGFP-WPRE") |>
#'   add_scheme("CAG-HA-EGFP-WPRE") |>
#'   align_schemes("EGFP") |>
#'   get_elements()
#' @export
get_elements <- function(figure) {
  check_tidyscheme(figure)
  if (n_schemes(figure) == 0) {
    return(empty_elements())
  }
  lay <- scheme_layout(figure)
  out <- lay$elements
  if (figure$mode == "scaled") attr(out, "mm_per_unit") <- lay$scale
  out
}

empty_elements <- function() {
  tibble::tibble(
    scheme = integer(), scheme_label = character(), position = integer(),
    element = character(), label = character(), strand = character(),
    start = numeric(), end = numeric(), shape = character(), fill = character(),
    stroke = character(), text_color = character(), label_above = logical(),
    xmin = numeric(), xmax = numeric(), width = numeric(), tip = numeric(),
    label_width = numeric()
  )
}

# Positions and colours of all elements, plus the backbone lines, the
# breaks, and the size of the drawing area. All lengths in mm.
scheme_layout <- function(figure, call = rlang::caller_env()) {
  st <- scheme_style(figure)
  scaled <- figure$mode == "scaled"
  elements <- lapply(seq_along(figure$schemes), function(i) {
    s <- figure$schemes[[i]]
    e <- s$elements
    tibble::tibble(
      scheme = i,
      scheme_label = s$label %||% NA_character_,
      position = seq_len(nrow(e)),
      element = e$element,
      label = ifelse(is.na(e$label), e$element, e$label),
      strand = e$strand,
      start = e$start,
      end = e$end,
      fill_col = e$fill,
      shape_col = e$shape
    )
  })
  elements <- do.call(rbind, elements)
  elements$shape <- element_shapes(figure, elements)
  is_break <- elements$shape == "break"

  elements$label[is_break] <- ""
  labels <- unique(elements$label)
  text_w <- stats_setnames(text_mm(labels, st$fontsize), labels)
  elements$label_width <- ifelse(is_break, 0, unname(text_w[elements$label]))
  sz <- site_sizes(st)

  # boxes with a strand are arrows, unless arrows are off
  arrow <- st$arrows & elements$shape == "box" & !is.na(elements$strand)
  scale <- NA_real_
  x0 <- numeric(nrow(elements))
  if (scaled) {
    scale <- scheme_scale(figure, st, call = call)
    pos <- scaled_positions(figure, elements, scale, st, sz)
    x0 <- pos$x0
    elements$width <- pos$width
    # positions are fixed: the tip comes out of the box, at most half of it
    elements$tip <- ifelse(arrow, pmin(st$tip, elements$width / 2), 0)
    elements$label_above <- (st$site_labels & elements$shape %in% c("triangle", "tick")) |
      (elements$shape == "box" &
        elements$label_width + 2 * min(st$padding, 0.6) > elements$width - elements$tip)
    extend <- 0
  } else {
    # the tip is added to the box, so the label keeps its padding
    elements$tip <- ifelse(arrow, st$tip, 0)
    elements$width <- switch_shape(
      elements$shape,
      box = pmax(elements$label_width + 2 * st$padding, st$min_width) + elements$tip,
      triangle = sz$triangle_width,
      tick = 0,
      `break` = st$break_width
    )
    elements$label_above <- st$site_labels & elements$shape %in% c("triangle", "tick")
    for (i in unique(elements$scheme)) {
      rows <- which(elements$scheme == i)
      x0[rows] <- scheme_x0(elements[rows, ], st)
    }
    extend <- st$extend
  }
  offset <- scheme_offsets(figure, elements, x0, call = call)
  elements$xmin <- x0 + offset[elements$scheme] + extend
  elements$xmax <- elements$xmin + elements$width

  # colours: ticks and breaks take the backbone colour unless coloured
  elements$fill <- element_fills(figure, elements)
  line_like <- elements$shape %in% c("tick", "break")
  elements$stroke <- ifelse(line_like, ifelse(is.na(elements$fill), line_col, elements$fill),
                            darken(ifelse(is.na(elements$fill), "white", elements$fill)))
  elements$fill[line_like] <- NA_character_
  inside <- elements$shape == "box" & !elements$label_above
  elements$text_color <- "black"
  elements$text_color[inside] <- text_color(elements$fill[inside])

  # backbone: from the first to the last element (plus `extend`), or from
  # position 1 to the scheme's length when drawn to scale; cut at breaks
  ends <- lapply(seq_len(n_schemes(figure)), function(i) {
    rows <- elements$scheme == i
    if (scaled) {
      s <- figure$schemes[[i]]
      c(offset[i], offset[i] + scaled_x(s, s$length, scale, st))
    } else {
      c(min(elements$xmin[rows]) - extend, max(elements$xmax[rows]) + extend)
    }
  })
  lines <- do.call(rbind, lapply(seq_along(ends), function(i) {
    b <- elements[elements$scheme == i & is_break, ]
    b <- b[order(b$xmin), ]
    tibble::tibble(
      scheme = i,
      x0 = c(ends[[i]][1], b$xmax),
      x1 = c(b$xmin, ends[[i]][2])
    )
  }))

  # labels above may reach beyond the lines: shift everything right so they
  # stay inside the drawing area
  centre <- (elements$xmin + elements$xmax) / 2
  above <- elements$label_above
  left <- min(c(lines$x0, centre[above] - elements$label_width[above] / 2))
  if (left < 0) {
    elements$xmin <- elements$xmin - left
    elements$xmax <- elements$xmax - left
    lines$x0 <- lines$x0 - left
    lines$x1 <- lines$x1 - left
    centre <- centre - left
  }
  width <- max(c(lines$x1, elements$xmax, centre[above] + elements$label_width[above] / 2))
  if (scaled) warn_label_overlap(figure, elements, call = call)

  elements <- elements[c(
    "scheme", "scheme_label", "position", "element", "label", "strand", "start", "end", "shape",
    "fill", "stroke", "text_color", "label_above", "xmin", "xmax", "width", "tip", "label_width"
  )]
  list(elements = elements, lines = lines, width = width, style = st, sizes = sz, scale = scale)
}

# Sizes of triangles and ticks, from the box height.
site_sizes <- function(st) {
  h <- st$box_height * 0.75
  list(triangle_height = h, triangle_width = h * 0.85, tick_height = st$box_height * 0.9)
}

switch_shape <- function(shape, ...) {
  values <- list(...)
  out <- rep(NA_real_, length(shape))
  for (nm in names(values)) {
    i <- shape == nm
    v <- values[[nm]]
    out[i] <- if (length(v) == 1) rep(v, sum(i)) else v[i]
  }
  out
}

# Schemes not drawn to scale ---------------------------------------------------------------
#
# Left edges of the elements of one scheme, starting at 0. Neighbours are
# `spacing` apart; a tick takes no width and has `spacing` on each side, and
# neighbouring ticks only 1 mm. Labelled sites (above the backbone) are
# spread so that each label clears the previous one, even with boxes in
# between.
site_label_gap <- 1

scheme_x0 <- function(e, st) {
  n <- nrow(e)
  x0 <- numeric(n)
  cursor <- 0
  last_right <- -Inf # right end of the previous label above
  for (j in seq_len(n)) {
    if (j > 1) {
      both_ticks <- e$shape[j - 1] == "tick" && e$shape[j] == "tick"
      cursor <- cursor + if (both_ticks) 1 else st$spacing
    }
    if (e$label_above[j]) {
      # centre must be at least half a label plus a gap past the last label
      min_centre <- last_right + site_label_gap + e$label_width[j] / 2
      cursor <- max(cursor, min_centre - e$width[j] / 2)
      last_right <- cursor + e$width[j] / 2 + e$label_width[j] / 2
    }
    x0[j] <- cursor
    cursor <- cursor + e$width[j]
  }
  x0
}

# Schemes drawn to scale -----------------------------------------------------------
#
# Positions map to mm in a continuous coordinate from 0 to `length`: element
# `start`..`end` covers start - 1 to end. Breaks hide their positions and
# take `break_width` instead.

# mm per position, shared by all schemes: the longest scheme (with its
# breaks) gets the figure's width.
scheme_scale <- function(figure, st, call = rlang::caller_env()) {
  scales <- vapply(figure$schemes, function(s) {
    b <- s$elements[s$elements$element == break_token, ]
    visible <- s$length - sum(b$end - b$start + 1)
    room <- st$width - nrow(b) * st$break_width
    if (room <= 0 || visible <= 0) {
      cli::cli_abort(c(
        "The breaks of a scheme leave no room for the rest of it.",
        "i" = "Make the figure wider or the breaks narrower with {.fn adjust_size}."
      ), call = call)
    }
    room / visible
  }, numeric(1))
  min(scales)
}

# x in mm of coordinate `c` (0 to length) in a scheme.
scaled_x <- function(s, c, scale, st) {
  b <- s$elements[s$elements$element == break_token, ]
  vapply(c, function(ci) {
    before <- b$end <= ci
    hidden <- sum(b$end[before] - b$start[before] + 1)
    (ci - hidden) * scale + sum(before) * st$break_width
  }, numeric(1))
}

scaled_positions <- function(figure, elements, scale, st, sz) {
  x0 <- width <- numeric(nrow(elements))
  for (i in seq_along(figure$schemes)) {
    s <- figure$schemes[[i]]
    rows <- which(elements$scheme == i)
    e <- elements[rows, ]
    left <- scaled_x(s, e$start - 1, scale, st)
    right <- scaled_x(s, e$end, scale, st)
    centre <- (left + right) / 2
    w <- switch_shape(
      e$shape,
      box = right - left,
      triangle = sz$triangle_width,
      tick = 0,
      `break` = st$break_width
    )
    # boxes and breaks start at their first position; sites sit centred on it
    x <- ifelse(e$shape %in% c("box", "break"), left, centre - w / 2)
    x0[rows] <- x
    width[rows] <- w
  }
  list(x0 = x0, width = width)
}

# Labels above can't be moved when drawn to scale: warn when they overlap.
warn_label_overlap <- function(figure, elements, call = rlang::caller_env()) {
  clash <- character(0)
  for (i in unique(elements$scheme)) {
    e <- elements[elements$scheme == i & elements$label_above, ]
    if (nrow(e) < 2) next
    centre <- (e$xmin + e$xmax) / 2
    o <- order(centre)
    left <- (centre - e$label_width / 2)[o]
    right <- (centre + e$label_width / 2)[o]
    hit <- which(left[-1] < right[-length(right)])
    if (length(hit) > 0) {
      clash <- c(clash, paste0(scheme_ids(figure)[i], ": ", e$element[o][hit], " and ", e$element[o][hit + 1]))
    }
  }
  if (length(clash) > 0) {
    cli::cli_warn(c(
      "Labels above the backbone overlap:",
      stats_setnames(clash, rep("*", length(clash))),
      "i" = "Make the figure wider or the font smaller with {.fn adjust_size}, or turn site labels off with {.fn adjust_shapes}."
    ), call = call)
  }
}

# Alignment --------------------------------------------------------------------------

# Horizontal shift of each scheme, so that the element to align on has its
# centre at the same x in all schemes that contain it.
scheme_offsets <- function(figure, elements, x0, call = rlang::caller_env()) {
  n <- n_schemes(figure)
  offset <- numeric(n)
  al <- figure$align
  if (is.null(al)) {
    return(offset)
  }
  centre <- rep(NA_real_, n)
  for (i in seq_len(n)) {
    hits <- which(elements$scheme == i & elements$element == al$by)
    if (length(hits) >= al$occurrence) {
      h <- hits[al$occurrence]
      centre[i] <- x0[h] + elements$width[h] / 2
    }
  }
  missing <- is.na(centre)
  if (all(missing)) {
    cli::cli_warn(c(
      "No scheme has {.val {al$by}}{if (al$occurrence > 1) paste0(' ', al$occurrence, ' times') else ''} to align on.",
      "i" = "The schemes are not aligned."
    ), call = call)
    return(offset)
  }
  if (any(missing)) {
    ids <- scheme_ids(figure)[missing]
    what <- if (al$occurrence > 1) {
      paste0("{.val ", al$by, "} ", al$occurrence, " times")
    } else {
      paste0("{.val ", al$by, "}")
    }
    cli::cli_warn(c(
      paste0("{cli::qty(length(ids))}Scheme{?s} {.val {ids}} {?does/do} not have ", what, "."),
      "i" = "{cli::qty(length(ids))}{?It stays/They stay} at the left."
    ), call = call)
  }
  offset[!missing] <- max(centre, na.rm = TRUE) - centre[!missing]
  offset
}

stats_setnames <- function(x, nm) {
  names(x) <- nm
  x
}

# Width of text in mm, measured on an off-screen device.
text_mm <- function(labels, fontsize) {
  if (length(labels) == 0) {
    return(numeric(0))
  }
  old <- grDevices::dev.cur()
  grDevices::pdf(NULL)
  on.exit({
    grDevices::dev.off()
    if (old > 1) grDevices::dev.set(old)
  })
  vapply(labels, function(l) {
    grid::convertWidth(
      grid::grobWidth(grid::textGrob(l, gp = grid::gpar(fontsize = fontsize))),
      "mm", valueOnly = TRUE
    )
  }, numeric(1), USE.NAMES = FALSE)
}
