#' Start a scheme figure
#'
#' A scheme is a row of elements on a dark grey backbone line: the parts of
#' a genetic construct, or the domains of a protein. Further schemes are
#' stacked below with [add_scheme()], coloured with [adjust_colors()] and
#' aligned on a shared element with [align_schemes()]. The figure is drawn
#' when it is printed, saved with [save_scheme()] or placed in a
#' 'tidylayouts' layout.
#'
#' @section Schemes from a string:
#' Elements are separated by `sep`; spaces around them are dropped. Elements
#' follow each other, boxes are as wide as their labels, and the scheme is
#' not drawn to scale. This suits genetic constructs.
#'
#' An element on the reverse strand is marked with a leading `<`, as in
#' `"CAG-<EGFP-WPRE"`; a leading `>` marks the forward strand, which is the
#' default. The element `//` breaks the backbone, to leave out a part that
#' is not of interest.
#'
#' @section Schemes from a data frame:
#' With a data frame, elements are placed at their positions and drawn to
#' scale, as for protein domains. The data frame has the columns:
#'
#' * `element`: names of the elements.
#' * `start`, `end`: first and last position of each element, such as
#'   residue numbers, counted from 1. Without `end`, or where `end` is
#'   missing, the element is a single position, such as a site.
#' * `strand` (optional): `"+"` or `"-"`.
#'
#' The backbone runs from position 1 to `length`. Elements may overlap; later
#' rows are drawn on top. A row named `//` hides the positions from `start`
#' to `end` behind a break in the backbone, so long uninteresting stretches
#' don't dominate the figure.
#'
#' All schemes of a figure share one scale, chosen so that the longest
#' scheme is as wide as set with [adjust_size()] (`width`, 80 mm by
#' default). Labels that don't fit into their box are drawn above it.
#'
#' A figure holds either schemes from strings or schemes from data frames,
#' not both.
#'
#' @param elements The elements of the scheme: a string such as
#'   `"CMV-EGFP-P2A-mCherry-WPRE"`, or a data frame with the columns
#'   `element`, `start` and `end` (see below).
#' @param label A label drawn to the left of the scheme, such as `"WT"`.
#' @param sep The separator between elements in a string. It is matched
#'   literally, not as a regular expression.
#' @param length For a data frame: the length of the backbone, such as the
#'   number of residues of the protein. By default the largest `end`.
#'
#' @returns A `tidyscheme` object.
#' @examples
#' tidyscheme("CMV-EGFP-P2A-mCherry-WPRE")
#'
#' tidyscheme("CMV-EGFP-WPRE", label = "pEGFP") |>
#'   add_scheme("CMV-mCherry-WPRE", label = "pmCherry")
#'
#' # protein domains, to scale
#' domains <- data.frame(
#'   element = c("SH3", "SH2", "Kinase"),
#'   start = c(84, 150, 261),
#'   end = c(145, 240, 512)
#' )
#' tidyscheme(domains, label = "ABL1", length = 1130)
#' @export
tidyscheme <- function(elements, label = NULL, sep = "-", length = NULL) {
  check_sep(sep)
  figure <- structure(
    list(
      schemes = list(),
      mode = if (is.data.frame(elements)) "scaled" else "label",
      sep = sep,
      colors = list(),
      shapes = list(),
      align = NULL,
      style = list()
    ),
    class = "tidyscheme"
  )
  add_scheme(figure, elements, label = label, length = length)
}

#' Add a scheme below the others
#'
#' @param figure A [tidyscheme()].
#' @inheritParams tidyscheme
#' @param sep The separator between elements. By default the one given to
#'   [tidyscheme()].
#'
#' @returns The figure with the new scheme at the bottom.
#' @examples
#' tidyscheme("CAG-EGFP-WPRE", label = "Cre-off") |>
#'   add_scheme("CAG-<EGFP-WPRE", label = "Cre-on")
#' @export
add_scheme <- function(figure, elements, label = NULL, sep = NULL, length = NULL) {
  check_tidyscheme(figure)
  if (!is.null(label) && !(rlang::is_string(label) && !is.na(label))) {
    cli::cli_abort("{.arg label} must be a single string.")
  }
  scaled <- is.data.frame(elements)
  if (scaled != (figure$mode == "scaled")) {
    cli::cli_abort(c(
      "Can't mix schemes from strings and from data frames in one figure.",
      "i" = if (scaled) {
        "This figure has schemes from strings, which are not drawn to scale."
      } else {
        "This figure has schemes from data frames, which are drawn to scale."
      }
    ))
  }
  if (scaled) {
    parsed <- parse_table(elements, length)
    scheme <- list(label = label, elements = parsed$elements, length = parsed$length)
  } else {
    if (!is.null(length)) {
      cli::cli_abort("{.arg length} is only used with a data frame of elements.")
    }
    sep <- sep %||% figure$sep
    check_sep(sep)
    scheme <- list(label = label, elements = parse_scheme(elements, sep), length = NA_real_)
  }
  figure$schemes[[length(figure$schemes) + 1]] <- scheme
  figure
}

break_token <- "//"

# Split a scheme string into a tibble with one row per element.
parse_scheme <- function(scheme, sep, call = rlang::caller_env()) {
  if (!rlang::is_string(scheme) || is.na(scheme)) {
    cli::cli_abort(c(
      "{.arg elements} must be a single string, such as {.val CMV-EGFP-WPRE}, or a data frame.",
      "x" = "Got {.obj_type_friendly {scheme}}."
    ), call = call)
  }
  trimmed <- trimws(scheme)
  if (!nzchar(trimmed)) {
    cli::cli_abort("{.arg elements} must contain at least one element.", call = call)
  }
  if (startsWith(trimmed, sep) || endsWith(trimmed, sep)) {
    cli::cli_abort(c(
      "{.arg elements} must not start or end with the separator {.val {sep}}.",
      "x" = "Got {.val {scheme}}."
    ), call = call)
  }
  parts <- trimws(strsplit(trimmed, sep, fixed = TRUE)[[1]])
  strand <- ifelse(startsWith(parts, "<"), "-", "+")
  is_break <- parts == break_token
  parts[!is_break] <- trimws(sub("^[<>]", "", parts[!is_break]))
  strand[is_break] <- "+"
  if (any(!nzchar(parts))) {
    cli::cli_abort(c(
      "{.arg elements} has an empty element.",
      "x" = "Got {.val {scheme}}.",
      "i" = "Elements are separated by {.val {sep}}."
    ), call = call)
  }
  tibble::tibble(element = parts, strand = strand, start = NA_real_, end = NA_real_)
}

# Check a data frame of elements with positions.
parse_table <- function(df, length, call = rlang::caller_env()) {
  missing <- setdiff(c("element", "start"), names(df))
  if (length(missing) > 0) {
    cli::cli_abort(c(
      "{.arg elements} lacks column{?s} {.field {missing}}.",
      "i" = "A data frame of elements needs {.field element}, {.field start} and {.field end}."
    ), call = call)
  }
  if (nrow(df) == 0) {
    cli::cli_abort("{.arg elements} must have at least one row.", call = call)
  }
  element <- trimws(as.character(df$element))
  if (anyNA(element) || any(!nzchar(element))) {
    cli::cli_abort("{.field element} must not have missing or empty names.", call = call)
  }
  start <- df$start
  end <- if ("end" %in% names(df)) df$end else rep(NA_real_, nrow(df))
  if (!is.numeric(start) || anyNA(start) || any(!is.finite(start))) {
    cli::cli_abort("{.field start} must be numbers without missing values.", call = call)
  }
  if (!is.numeric(end) && !all(is.na(end))) {
    cli::cli_abort("{.field end} must be numbers.", call = call)
  }
  end <- ifelse(is.na(end), start, end)
  if (any(start < 1)) {
    cli::cli_abort("{.field start} must be at least 1: positions are counted from 1.", call = call)
  }
  bad <- end < start
  if (any(bad)) {
    cli::cli_abort(c(
      "{.field end} must not be before {.field start}.",
      "x" = "Check {.val {unique(element[bad])}}."
    ), call = call)
  }
  strand <- if ("strand" %in% names(df)) as.character(df$strand) else rep("+", nrow(df))
  strand[is.na(strand)] <- "+"
  if (any(!strand %in% c("+", "-"))) {
    cli::cli_abort("{.field strand} must be {.val +} or {.val -}.", call = call)
  }
  length <- length %||% max(end)
  if (!is.numeric(length) || base::length(length) != 1 || !is.finite(length) || length < max(end)) {
    cli::cli_abort(c(
      "{.arg length} must be a single number, at least the largest {.field end}.",
      "i" = "The largest {.field end} is {max(end)}."
    ), call = call)
  }
  check_breaks(element, start, end, call = call)
  list(
    elements = tibble::tibble(element = element, strand = strand, start = as.numeric(start), end = as.numeric(end)),
    length = as.numeric(length)
  )
}

# Breaks hide positions: they must not overlap each other or other elements.
check_breaks <- function(element, start, end, call = rlang::caller_env()) {
  is_break <- element == break_token
  if (!any(is_break)) {
    return(invisible())
  }
  b <- which(is_break)
  for (i in b) {
    others <- setdiff(seq_along(element), i)
    hit <- others[start[others] <= end[i] & end[others] >= start[i]]
    if (length(hit) > 0) {
      names <- ifelse(element[hit] == break_token, "another break", element[hit])
      cli::cli_abort(c(
        "The break from {start[i]} to {end[i]} overlaps {.val {unique(names)}}.",
        "i" = "A break hides its positions; elements in it can't be shown."
      ), call = call)
    }
  }
  invisible()
}

check_sep <- function(sep, call = rlang::caller_env()) {
  if (!rlang::is_string(sep) || is.na(sep) || !nzchar(sep) || grepl("^\\s+$", sep)) {
    cli::cli_abort("{.arg sep} must be a single, non-empty string such as {.val -}.", call = call)
  }
  if (sep %in% c("<", ">", "/", "//")) {
    cli::cli_abort(
      "{.arg sep} can't be {.val {sep}}: it marks the strand of an element or a break.",
      call = call
    )
  }
  invisible(sep)
}

#' Test if an object is a scheme figure
#'
#' @param x An object.
#' @returns `TRUE` if `x` is a [tidyscheme()], otherwise `FALSE`.
#' @export
is_tidyscheme <- function(x) {
  inherits(x, "tidyscheme")
}

check_tidyscheme <- function(x, arg = rlang::caller_arg(x), call = rlang::caller_env()) {
  if (!is_tidyscheme(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a figure from {.fn tidyscheme}, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  invisible(x)
}

n_schemes <- function(figure) length(figure$schemes)

# Display names of the schemes, for messages: the label, else "scheme <i>".
scheme_ids <- function(figure) {
  vapply(seq_along(figure$schemes), function(i) {
    figure$schemes[[i]]$label %||% paste("scheme", i)
  }, character(1))
}

# Indices of schemes chosen by label or number; all schemes for NULL.
find_schemes <- function(figure, scheme, call = rlang::caller_env()) {
  n <- n_schemes(figure)
  if (is.null(scheme)) {
    return(seq_len(n))
  }
  if (is.numeric(scheme)) {
    if (anyNA(scheme) || any(scheme != round(scheme)) || any(scheme < 1) || any(scheme > n)) {
      cli::cli_abort("{.arg scheme} must be scheme numbers between 1 and {n}.", call = call)
    }
    return(unique(as.integer(scheme)))
  }
  if (is.character(scheme)) {
    labels <- vapply(figure$schemes, function(s) s$label %||% NA_character_, character(1))
    unknown <- setdiff(scheme, labels)
    if (length(unknown) > 0) {
      cli::cli_abort(c(
        "Can't find scheme{?s} labelled {.val {unknown}}.",
        "i" = if (any(!is.na(labels))) "Scheme labels: {.val {labels[!is.na(labels)]}}." else
          "No scheme has a label; choose schemes by number."
      ), call = call)
    }
    return(which(labels %in% scheme))
  }
  cli::cli_abort("{.arg scheme} must be scheme labels or numbers.", call = call)
}

#' @export
print.tidyscheme <- function(x, ...) {
  draw_fixed(scheme_gtable(x))
  invisible(x)
}

#' @export
format.tidyscheme <- function(x, ...) {
  ids <- scheme_ids(x)
  rows <- vapply(x$schemes, function(s) {
    e <- s$elements
    if (x$mode == "scaled") {
      paste0(paste(sprintf("%s (%g-%g)", e$element, e$start, e$end), collapse = ", "),
             " / ", s$length)
    } else {
      paste(ifelse(e$strand == "-", paste0("<", e$element), e$element), collapse = x$sep)
    }
  }, character(1))
  c(sprintf("<tidyscheme> %d scheme%s", length(rows), if (length(rows) == 1) "" else "s"),
    sprintf("  %s: %s", ids, rows))
}
