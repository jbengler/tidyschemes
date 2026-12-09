#' Adjust the colours of elements
#'
#' Colours go by element name: `c(EGFP = "#009E73")` colours every EGFP box
#' in all schemes. Elements without a colour get one from a colour-blind
#' friendly palette, in the order they first appear. Labels are drawn in
#' black or white, whichever contrasts more with the box.
#'
#' Colours add up: later calls change only the elements they name. To colour
#' an element differently in some schemes, give `scheme`.
#'
#' @param figure A [tidyscheme()].
#' @param colors A named character vector of colours, with element names as
#'   names, for example `c(EGFP = "#009E73", mCherry = "#D55E00")`. Any colour
#'   that R understands works: names, hex codes or [grDevices::rgb()] output.
#' @param scheme Labels or numbers of the schemes to colour. By default all
#'   schemes, including schemes added later.
#' @param ... Not used; an error if anything is given.
#'
#' @returns The figure with the new colours.
#' @examples
#' tidyscheme() |>
#'   add_scheme("CMV-EGFP-P2A-mCherry-WPRE") |>
#'   adjust_colors(c(CMV = "grey80", EGFP = "#009E73", mCherry = "#D55E00"))
#' @export
adjust_colors <- function(figure, colors, scheme = NULL, ...) {
  if (!is_tidyscheme(figure)) {
    return(forward_verb("adjust_colors", figure, sys.call(), parent.frame()))
  }
  rlang::check_dots_empty()
  if (!is.character(colors) || length(colors) == 0 || is.null(names(colors)) ||
    any(!nzchar(names(colors))) || anyNA(names(colors))) {
    cli::cli_abort(c(
      "{.arg colors} must be a named character vector, with element names as names.",
      "i" = "For example {.code c(EGFP = \"#009E73\")}."
    ))
  }
  bad <- !is_color(colors)
  if (any(bad)) {
    cli::cli_abort("{.arg colors} has invalid colour{?s} {.val {unname(colors[bad])}}.")
  }
  if (anyDuplicated(names(colors))) {
    cli::cli_abort("{.arg colors} names {.val {unique(names(colors)[duplicated(names(colors))])}} more than once.")
  }
  known <- unique(unlist(lapply(figure$schemes, function(s) s$elements$element)))
  unknown <- setdiff(names(colors), known)
  if (length(unknown) > 0) {
    cli::cli_warn(c(
      "{cli::qty(length(unknown))}No element{?s} named {.val {unknown}} in the schemes so far.",
      "i" = "{cli::qty(length(unknown))}{?It/They} will be coloured if added later."
    ))
  }
  schemes <- if (is.null(scheme)) NULL else find_schemes(figure, scheme)
  figure$colors[[length(figure$colors) + 1]] <- list(colors = colors, schemes = schemes)
  figure
}

is_color <- function(x) {
  vapply(x, function(col) {
    !is.na(col) && !inherits(try(grDevices::col2rgb(col), silent = TRUE), "try-error")
  }, logical(1), USE.NAMES = FALSE)
}

#' Align schemes on an element
#'
#' Shifts the schemes sideways so that the centres of one element line up,
#' for example the coding sequence that all variants share. A scheme without
#' this element stays at the left, with a warning.
#'
#' @param figure A [tidyscheme()].
#' @param by Name of the element to align on, as written in the schemes
#'   (without a strand mark). `NULL` removes the alignment: all schemes start
#'   at the left.
#' @param occurrence Which occurrence of `by` to align on, in schemes that
#'   contain it more than once. Counted from the left.
#'
#' @returns The figure with the alignment.
#' @examples
#' tidyscheme() |>
#'   add_scheme("CMV-EGFP-WPRE", label = "short") |>
#'   add_scheme("CAG-HA-EGFP-WPRE", label = "tagged") |>
#'   align_schemes("EGFP")
#' @export
align_schemes <- function(figure, by, occurrence = 1) {
  check_tidyscheme(figure)
  if (is.null(by)) {
    figure$align <- NULL
    return(figure)
  }
  if (!rlang::is_string(by) || is.na(by) || !nzchar(by)) {
    cli::cli_abort("{.arg by} must be the name of one element, such as {.val EGFP}.")
  }
  if (!is.numeric(occurrence) || length(occurrence) != 1 || is.na(occurrence) ||
    occurrence < 1 || occurrence != round(occurrence)) {
    cli::cli_abort("{.arg occurrence} must be a single positive whole number.")
  }
  figure$align <- list(by = by, occurrence = as.integer(occurrence))
  figure
}

#' Adjust the size of a scheme figure
#'
#' Schemes are drawn at an exact physical size. For schemes that are not
#' drawn to scale it follows from the font size, the labels and the settings
#' below. For schemes drawn to scale (with `start` positions), `width` sets
#' how wide the longest scheme is, and the scale follows from it.
#'
#' @param figure A [tidyscheme()].
#' @param width For schemes drawn to scale: the width of the longest
#'   scheme's backbone, 80 mm by default. All schemes share the scale that
#'   follows. Can't be set for schemes that are not drawn to scale, whose
#'   width follows from their labels.
#' @param height Not supported: the height follows from the schemes. Given
#'   for consistency with the sibling packages; an error if used.
#' @param units Units of the lengths below: `"mm"`, `"cm"` or `"in"`.
#' @param fontsize Font size of labels, in points.
#' @param box_height Height of the boxes.
#' @param padding Space between a label and the sides of its box.
#' @param min_width Smallest width of a box, so that short labels such as
#'   `"P2A"` don't get cramped boxes. Not used for schemes drawn to scale.
#' @param spacing Length of backbone line between neighbouring boxes. Not
#'   used for schemes drawn to scale.
#' @param extend Length the backbone line runs past the first and last box.
#'   Not used for schemes drawn to scale, whose backbone ends at position 1
#'   and `length`.
#' @param gap Vertical space between stacked schemes.
#' @param radius Radius of the boxes' rounded corners; `0` for square
#'   corners. At most half the box height, which gives pill-shaped boxes.
#' @param break_width Width of a break (`//`) in the backbone.
#' @param tip Length of the pointed end of arrows (boxes with a strand), by
#'   default 40% of `box_height`. `0` gives flat ends.
#' @param ... Not used; an error if anything is given.
#'
#' @returns The figure with the new sizes.
#' @examples
#' tidyscheme() |>
#'   add_scheme("CMV-EGFP-WPRE") |>
#'   adjust_size(fontsize = 8, box_height = 5)
#'
#' domains <- data.frame(element = "Kinase", start = 261, end = 512)
#' tidyscheme() |>
#'   add_scheme(domains, length = 1130) |>
#'   adjust_size(width = 120)
#' @export
adjust_size <- function(figure, width = NULL, height = NULL, units = c("mm", "cm", "in"),
                        fontsize = NULL, box_height = NULL, padding = NULL, min_width = NULL,
                        spacing = NULL, extend = NULL, gap = NULL, radius = NULL,
                        break_width = NULL, tip = NULL, ...) {
  if (!is_tidyscheme(figure)) {
    return(forward_verb("adjust_size", figure, sys.call(), parent.frame()))
  }
  rlang::check_dots_empty()
  if (!is.null(height)) {
    cli::cli_abort(c(
      "The height of a scheme figure can't be set.",
      "i" = "It follows from the schemes; change {.arg box_height} or {.arg gap} instead."
    ))
  }
  if (!is.null(width) && identical(figure$mode, "label")) {
    cli::cli_abort(c(
      "The width of schemes that are not drawn to scale can't be set.",
      "i" = "It follows from the labels; change {.arg fontsize}, {.arg padding} or {.arg spacing} instead.",
      "i" = "Schemes with {.field start} positions are drawn to scale, and their width can be set."
    ))
  }
  units <- rlang::arg_match(units)
  f <- c(mm = 1, cm = 10, `in` = 25.4)[[units]]
  if (!is.null(fontsize)) {
    check_length(fontsize, "fontsize")
    figure$style$fontsize <- fontsize
  }
  lengths <- list(
    width = width, box_height = box_height, padding = padding, min_width = min_width,
    spacing = spacing, extend = extend, gap = gap, radius = radius, break_width = break_width,
    tip = tip
  )
  for (nm in names(lengths)) {
    x <- lengths[[nm]]
    if (is.null(x)) next
    check_length(x, nm, zero = nm %in% zero_ok)
    figure$style[[nm]] <- x * f
  }
  figure
}

zero_ok <- c("padding", "min_width", "spacing", "extend", "gap", "radius", "tip")

#' Set default sizes for scheme figures
#'
#' Sets the defaults that [adjust_size()] overrides for single figures, for
#' the rest of the session. Lengths are in mm. Call without arguments to go
#' back to the built-in defaults.
#'
#' @inheritParams adjust_size
#' @param width Width of the longest scheme drawn to scale.
#'
#' @returns The previous options, invisibly.
#' @examples
#' old <- tidyschemes_options(fontsize = 8)
#' options(old)
#' @export
tidyschemes_options <- function(fontsize = NULL, box_height = NULL, padding = NULL,
                                min_width = NULL, spacing = NULL, extend = NULL, gap = NULL,
                                radius = NULL, break_width = NULL, tip = NULL, width = NULL) {
  args <- list(
    fontsize = fontsize, box_height = box_height, padding = padding,
    min_width = min_width, spacing = spacing, extend = extend, gap = gap, radius = radius,
    break_width = break_width, tip = tip, width = width
  )
  for (nm in names(args)) {
    if (!is.null(args[[nm]])) check_length(args[[nm]], nm, zero = nm %in% zero_ok)
  }
  names(args) <- paste0("tidyschemes.", names(args))
  invisible(do.call(options, args))
}

scheme_style <- function(figure) {
  s <- figure$style
  opt <- function(nm, default) s[[nm]] %||% getOption(paste0("tidyschemes.", nm), default)
  box_height <- opt("box_height", 4)
  list(
    fontsize = opt("fontsize", 7),
    box_height = box_height,
    padding = opt("padding", 1.2),
    min_width = opt("min_width", 5),
    spacing = opt("spacing", 1.5),
    extend = opt("extend", 2.5),
    gap = opt("gap", 2),
    radius = opt("radius", 1),
    break_width = opt("break_width", 1.5),
    tip = opt("tip", 0.4 * box_height),
    width = opt("width", 80),
    site_labels = s$site_labels %||% TRUE,
    arrows = s$arrows %||% TRUE
  )
}

check_length <- function(x, arg, zero = FALSE, call = rlang::caller_env()) {
  ok <- is.numeric(x) && length(x) == 1 && is.finite(x) && (if (zero) x >= 0 else x > 0)
  if (!ok) {
    what <- if (zero) "a single non-negative number" else "a single positive number"
    cli::cli_abort("{.arg {arg}} must be {what}.", call = call)
  }
  invisible(x)
}

# Shared verbs ----------------------------------------------------------------------
#
# adjust_colors() and adjust_size() are also exported by tidyplots, tidymontage
# and tidygels. Until they become generics in tidygenerics, tidyschemes passes
# objects of those packages on to their own function, so loading tidyschemes
# last doesn't break them.

forward_verb <- function(verb, x, call, env) {
  owners <- c(tidyplot = "tidyplots", tidymontage = "tidymontage", tidygel = "tidygels")
  for (cl in names(owners)) {
    pkg <- owners[[cl]]
    if (inherits(x, cl) && requireNamespace(pkg, quietly = TRUE) &&
      verb %in% getNamespaceExports(pkg)) {
      call[[1]] <- getExportedValue(pkg, verb)
      # the object is already evaluated: don't build it twice
      call[[2]] <- x
      return(eval(call, env))
    }
  }
  cli::cli_abort(
    "{.fn {verb}} needs a figure from {.fn tidyscheme}, not {.obj_type_friendly {x}}.",
    call = env
  )
}
