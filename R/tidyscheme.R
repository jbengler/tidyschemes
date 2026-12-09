#' Start a scheme figure
#'
#' A scheme is a row of elements on a dark grey backbone line: the parts of
#' a genetic construct, or the domains of a protein. There are two ways to
#' build a figure:
#'
#' * **Step by step:** start with an empty `tidyscheme()`, which shows a
#'   dashed placeholder line, and add schemes one at a time with
#'   [add_scheme()], from strings such as `"CMV-EGFP-WPRE"` or small data
#'   frames.
#' * **From a table:** give `tidyscheme()` a data frame with one row per
#'   element and a `scheme` column, for example prepared with
#'   [scheme_table()] or read from a file. Extra columns can set the fill,
#'   shape and label of single elements.
#'
#' Either way the figure is refined with [adjust_colors()],
#' [adjust_shapes()], [adjust_size()] and [align_schemes()], and drawn when
#' it is printed, saved with [save_scheme()] or placed in a 'tidylayouts'
#' layout.
#'
#' @section Tables of elements:
#' A table has one row per element. Columns with other names are ignored, so
#' tables can carry their own metadata.
#'
#' * `scheme` (optional): which scheme a row belongs to. Schemes are stacked
#'   in order of first appearance, or in the order of the levels of a
#'   factor. Text or factor values are also the schemes' labels; numbers
#'   only group rows, without labels. Without this column, all rows form one
#'   scheme.
#' * `element`: names of the elements. Colours, shapes and alignment go by
#'   these names.
#' * `start`, `end` (optional): first and last position of each element,
#'   such as residue numbers, counted from 1. With a `start` column, the
#'   schemes are drawn to scale (see below); without it, elements follow
#'   each other in row order and boxes are as wide as their labels. Where
#'   `end` is missing, the element is a single position, such as a site.
#' * `strand` (optional): `"+"` (forward) or `"-"` (reverse), which turn
#'   boxes into arrows, or `NA` for no direction, the default.
#' * `fill` (optional): colour of the element. `NA` takes the default
#'   colour. [adjust_colors()] overrides it.
#' * `shape` (optional): `"box"`, `"triangle"` or `"tick"`, see
#'   [adjust_shapes()]. `NA` takes the default shape. [adjust_shapes()]
#'   overrides it.
#' * `label` (optional): text drawn for the element, if it should differ from
#'   its name, such as `"SH3 (84-145)"` for `SH3`. `NA` shows the name.
#' * `length` (optional): for schemes drawn to scale, the length of the
#'   backbone, the same in all rows of a scheme. By default the largest
#'   `end`.
#'
#' The element `//` breaks the backbone. In a scheme drawn to scale it
#' hides the positions from `start` to `end`, so long uninteresting
#' stretches don't dominate the figure.
#'
#' @section Schemes drawn to scale:
#' All schemes of a figure share one scale, chosen so that the longest
#' scheme is as wide as set with [adjust_size()] (`width`, 80 mm by
#' default). The backbone runs from position 1 to `length`. Elements may
#' overlap; later rows are drawn on top. Labels that don't fit into their
#' box are drawn above it.
#'
#' A figure holds either schemes drawn to scale or schemes that are not, not
#' both.
#'
#' @param data A data frame with one row per element (see below), or `NULL`
#'   for an empty figure.
#' @param sep The separator between elements in strings given to
#'   [add_scheme()]. It is matched literally, not as a regular expression.
#'
#' @returns A `tidyscheme` object.
#' @examples
#' # step by step
#' tidyscheme() |>
#'   add_scheme("CMV-EGFP-WPRE", label = "pEGFP") |>
#'   add_scheme("CMV-mCherry-WPRE", label = "pmCherry")
#'
#' # from a table
#' constructs <- scheme_table(pEGFP = "CMV-EGFP-WPRE", pmCherry = "CMV-mCherry-WPRE")
#' tidyscheme(constructs)
#'
#' # protein domains, to scale
#' domains <- data.frame(
#'   scheme = "ABL1",
#'   element = c("SH3", "SH2", "Kinase"),
#'   start = c(84, 150, 261),
#'   end = c(145, 240, 512),
#'   length = 1130
#' )
#' tidyscheme(domains)
#' @export
tidyscheme <- function(data = NULL, sep = "-") {
  check_sep(sep)
  figure <- structure(
    list(
      schemes = list(),
      mode = NULL,
      sep = sep,
      colors = list(),
      shapes = list(),
      align = NULL,
      style = list()
    ),
    class = "tidyscheme"
  )
  if (is.null(data)) {
    return(figure)
  }
  if (!is.data.frame(data)) {
    cli::cli_abort(c(
      "{.arg data} must be a data frame with one row per element, not {.obj_type_friendly {data}}.",
      "i" = if (is.character(data)) {
        "To start from a string, use {.code tidyscheme() |> add_scheme(\"{data[1]}\")}."
      } else {
        "Start an empty figure with {.code tidyscheme()} and add schemes with {.fn add_scheme}."
      },
      "i" = if (is.character(data)) "Or turn strings into a table with {.fn scheme_table}."
    ))
  }
  if (nrow(data) == 0) {
    cli::cli_abort("{.arg data} must have at least one row.")
  }
  groups <- table_groups(data)
  for (g in groups) {
    rows <- data[g$rows, , drop = FALSE]
    figure <- append_scheme(figure, parse_table(rows, NULL, arg = "data"), g$label)
  }
  figure
}

# Rows of each scheme in a table, in stacking order, with their labels.
table_groups <- function(data, call = rlang::caller_env()) {
  if (!"scheme" %in% names(data)) {
    return(list(list(rows = seq_len(nrow(data)), label = NULL)))
  }
  key <- data$scheme
  if (anyNA(key)) {
    cli::cli_abort("{.field scheme} must not have missing values.", call = call)
  }
  numeric_key <- is.numeric(key)
  levels <- if (is.factor(key)) levels(droplevels(key)) else unique(as.character(key))
  key <- as.character(key)
  lapply(levels, function(l) {
    list(rows = which(key == l), label = if (numeric_key) NULL else l)
  })
}

#' Add a scheme below the others
#'
#' Adds one scheme at the bottom of the figure. Start with an empty
#' [tidyscheme()] and add schemes one at a time.
#'
#' @param figure A [tidyscheme()].
#' @param elements The elements of the scheme: a string such as
#'   `"CMV-EGFP-P2A-mCherry-WPRE"`, or a data frame with one row per element,
#'   with the columns described in [tidyscheme()].
#'
#'   In a string, elements are separated by `sep`, and spaces around them
#'   are dropped. A leading `>` marks an element on the forward strand and a
#'   leading `<` one on the reverse strand, as in `"CAG->Cre-<EGFP-WPRE"`:
#'   their boxes become arrows pointing along the strand. Elements without a
#'   mark have no direction and stay plain boxes. The element `//` breaks
#'   the backbone.
#' @param label A label drawn to the left of the scheme, such as `"WT"`.
#' @param sep The separator between elements in a string. By default the
#'   one given to [tidyscheme()].
#' @param length For schemes drawn to scale: the length of the backbone,
#'   such as the number of residues of the protein. By default the largest
#'   `end`.
#'
#' @returns The figure with the new scheme at the bottom.
#' @examples
#' tidyscheme() |>
#'   add_scheme("CAG-EGFP-WPRE", label = "Cre-off") |>
#'   add_scheme("CAG-<EGFP-WPRE", label = "Cre-on")
#'
#' # protein domains, to scale
#' domains <- data.frame(
#'   element = c("SH3", "SH2", "Kinase"),
#'   start = c(84, 150, 261),
#'   end = c(145, 240, 512)
#' )
#' tidyscheme() |>
#'   add_scheme(domains, label = "ABL1", length = 1130)
#' @export
add_scheme <- function(figure, elements, label = NULL, sep = NULL, length = NULL) {
  check_tidyscheme(figure)
  if (!is.null(label) && !(rlang::is_string(label) && !is.na(label))) {
    cli::cli_abort("{.arg label} must be a single string.")
  }
  if (is.data.frame(elements)) {
    if ("scheme" %in% names(elements)) {
      groups <- table_groups(elements)
      if (base::length(groups) > 1) {
        cli::cli_abort(c(
          "{.arg elements} has {base::length(groups)} schemes in its {.field scheme} column.",
          "i" = "{.fn add_scheme} adds one scheme; give a table with several schemes to {.fn tidyscheme}."
        ))
      }
      label <- label %||% groups[[1]]$label
    }
    parsed <- parse_table(elements, length)
  } else {
    if (!is.null(length)) {
      cli::cli_abort("{.arg length} is only used for schemes drawn to scale, from a data frame with {.field start}.")
    }
    sep <- sep %||% figure$sep
    check_sep(sep)
    parsed <- list(elements = parse_scheme(elements, sep), length = NA_real_, scaled = FALSE)
  }
  append_scheme(figure, parsed, label)
}

# Add a parsed scheme to the figure; the first scheme sets the mode.
append_scheme <- function(figure, parsed, label, call = rlang::caller_env()) {
  mode <- if (parsed$scaled) "scaled" else "label"
  if (!is.null(figure$mode) && mode != figure$mode) {
    cli::cli_abort(c(
      "Can't mix schemes drawn to scale and schemes that are not in one figure.",
      "i" = if (parsed$scaled) {
        "This figure's schemes are not drawn to scale; the new one has positions ({.field start})."
      } else {
        "This figure's schemes are drawn to scale; the new one has no positions ({.field start})."
      }
    ), call = call)
  }
  if (mode == "label" && !is.null(figure$style$width)) {
    cli::cli_abort(c(
      "Schemes that are not drawn to scale can't have a set {.arg width}.",
      "i" = "Their width follows from their labels; remove {.arg width} from {.fn adjust_size}."
    ), call = call)
  }
  figure$mode <- mode
  figure$schemes[[base::length(figure$schemes) + 1]] <- list(
    label = label, elements = parsed$elements, length = parsed$length
  )
  figure
}

#' Turn scheme strings into a table
#'
#' Splits strings such as `"CMV-EGFP-WPRE"` into a table with one row per
#' element, the input of [tidyscheme()]. Add columns such as `fill`, `shape`
#' or `label` to style single elements before drawing.
#'
#' @param ... Scheme strings, or character vectors of them. Names become the
#'   `scheme` column and the schemes' labels; without names, schemes are
#'   numbered and unlabelled.
#' @param sep The separator between elements. It is matched literally, not
#'   as a regular expression.
#'
#' @returns A tibble with the columns `scheme`, `element` and `strand`.
#' @examples
#' scheme_table(WT = "CMV-EGFP-WPRE", inverted = "CMV-<EGFP-WPRE")
#'
#' # style single elements, then draw
#' tbl <- scheme_table(WT = "CMV-EGFP-WPRE", mutant = "CMV-EGFP-WPRE")
#' tbl$fill <- NA
#' tbl$fill[tbl$scheme == "mutant" & tbl$element == "EGFP"] <- "#D55E00"
#' tidyscheme(tbl)
#' @export
scheme_table <- function(..., sep = "-") {
  check_sep(sep)
  x <- c(...)
  if (!is.character(x) || base::length(x) == 0) {
    cli::cli_abort("{.arg ...} must be one or more scheme strings, such as {.val CMV-EGFP-WPRE}.")
  }
  nms <- names(x)
  named <- !is.null(nms) && all(!is.na(nms) & nzchar(nms))
  if (!is.null(nms) && !named) {
    cli::cli_abort("Name all schemes or none of them.")
  }
  if (named && anyDuplicated(nms)) {
    cli::cli_abort("Scheme names must be unique: {.val {unique(nms[duplicated(nms)])}} {?is/are} repeated.")
  }
  rows <- lapply(seq_along(x), function(i) {
    p <- parse_scheme(x[[i]], sep, arg = "...")
    tibble::tibble(scheme = if (named) nms[[i]] else i, element = p$element, strand = p$strand)
  })
  do.call(rbind, rows)
}

break_token <- "//"

# Split a scheme string into a tibble with one row per element.
parse_scheme <- function(scheme, sep, arg = "elements", call = rlang::caller_env()) {
  if (!rlang::is_string(scheme) || is.na(scheme)) {
    cli::cli_abort(c(
      "{.arg {arg}} must be a single string, such as {.val CMV-EGFP-WPRE}, or a data frame.",
      "x" = "Got {.obj_type_friendly {scheme}}."
    ), call = call)
  }
  trimmed <- trimws(scheme)
  if (!nzchar(trimmed)) {
    cli::cli_abort("{.arg {arg}} must contain at least one element.", call = call)
  }
  if (startsWith(trimmed, sep) || endsWith(trimmed, sep)) {
    cli::cli_abort(c(
      "{.arg {arg}} must not start or end with the separator {.val {sep}}.",
      "x" = "Got {.val {scheme}}."
    ), call = call)
  }
  parts <- trimws(strsplit(trimmed, sep, fixed = TRUE)[[1]])
  strand <- ifelse(startsWith(parts, "<"), "-", ifelse(startsWith(parts, ">"), "+", NA_character_))
  parts <- trimws(sub("^[<>]", "", parts))
  # a break has no strand
  strand[parts == break_token] <- NA_character_
  if (any(!nzchar(parts))) {
    cli::cli_abort(c(
      "{.arg {arg}} has an empty element.",
      "x" = "Got {.val {scheme}}.",
      "i" = "Elements are separated by {.val {sep}}."
    ), call = call)
  }
  element_rows(parts, strand)
}

# The per-element columns every scheme stores.
element_rows <- function(element, strand, start = NA_real_, end = NA_real_,
                         fill = NA_character_, shape = NA_character_, label = NA_character_) {
  tibble::tibble(
    element = element, strand = strand, start = start, end = end,
    fill = fill, shape = shape, label = label
  )
}

# Check a data frame of elements. With a `start` column the scheme is drawn
# to scale; without, elements follow each other in row order.
parse_table <- function(df, length, arg = "elements", call = rlang::caller_env()) {
  if (!"element" %in% names(df)) {
    cli::cli_abort(c(
      "{.arg {arg}} lacks the column {.field element}.",
      "i" = "A table of elements needs {.field element}; {.field start} and {.field end} place them to scale."
    ), call = call)
  }
  if (nrow(df) == 0) {
    cli::cli_abort("{.arg {arg}} must have at least one row.", call = call)
  }
  n <- nrow(df)
  element <- trimws(as.character(df$element))
  if (anyNA(element) || any(!nzchar(element))) {
    cli::cli_abort("{.field element} must not have missing or empty names.", call = call)
  }
  col <- function(nm, default) if (nm %in% names(df)) df[[nm]] else rep(default, n)

  strand <- as.character(col("strand", NA_character_))
  strand[!is.na(strand) & !nzchar(strand)] <- NA_character_
  if (any(!is.na(strand) & !strand %in% c("+", "-"))) {
    cli::cli_abort("{.field strand} must be {.val +}, {.val -} or {.code NA}.", call = call)
  }
  strand[element == break_token] <- NA_character_

  fill <- as.character(col("fill", NA_character_))
  bad <- !is.na(fill) & !is_color(ifelse(is.na(fill), "black", fill))
  if (any(bad)) {
    cli::cli_abort("{.field fill} has invalid colour{?s} {.val {unique(fill[bad])}}.", call = call)
  }

  shape <- as.character(col("shape", NA_character_))
  bad <- !is.na(shape) & !shape %in% shape_names
  if (any(bad)) {
    cli::cli_abort(c(
      "{.field shape} has unknown shape{?s} {.val {unique(shape[bad])}}.",
      "i" = "Shapes are {.or {.val {shape_names}}}."
    ), call = call)
  }

  label <- as.character(col("label", NA_character_))

  table_length <- NULL
  if ("length" %in% names(df)) {
    l <- unique(df$length[!is.na(df$length)])
    if (base::length(l) > 1) {
      cli::cli_abort("{.field length} must be the same in all rows of a scheme.", call = call)
    }
    if (base::length(l) == 1) table_length <- l
  }
  if (!is.null(length) && !is.null(table_length) && length != table_length) {
    cli::cli_abort("{.arg length} ({length}) and the {.field length} column ({table_length}) disagree.", call = call)
  }
  length <- length %||% table_length

  scaled <- "start" %in% names(df)
  if (!scaled) {
    if ("end" %in% names(df)) {
      cli::cli_abort("{.field end} needs a {.field start} column.", call = call)
    }
    if (!is.null(length)) {
      cli::cli_abort(
        "{.arg length} is only used for schemes drawn to scale, with a {.field start} column.",
        call = call
      )
    }
    return(list(
      elements = element_rows(element, strand, fill = fill, shape = shape, label = label),
      length = NA_real_,
      scaled = FALSE
    ))
  }

  start <- df$start
  end <- col("end", NA_real_)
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
  length <- length %||% max(end)
  if (!is.numeric(length) || base::length(length) != 1 || !is.finite(length) || length < max(end)) {
    cli::cli_abort(c(
      "{.arg length} must be a single number, at least the largest {.field end}.",
      "i" = "The largest {.field end} is {max(end)}."
    ), call = call)
  }
  check_breaks(element, start, end, call = call)
  list(
    elements = element_rows(element, strand, as.numeric(start), as.numeric(end), fill, shape, label),
    length = as.numeric(length),
    scaled = TRUE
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
  if (n_schemes(x) == 0) {
    cli::cli_inform(c(
      "This figure has no schemes yet.",
      "i" = "Add one with {.fn add_scheme}, or start from a table with {.code tidyscheme(data)}."
    ))
  }
  draw_fixed(scheme_gtable(x))
  invisible(x)
}

#' @export
format.tidyscheme <- function(x, ...) {
  if (n_schemes(x) == 0) {
    return("<tidyscheme> no schemes yet")
  }
  ids <- scheme_ids(x)
  rows <- vapply(x$schemes, function(s) {
    e <- s$elements
    if (x$mode == "scaled") {
      paste0(paste(sprintf("%s (%g-%g)", e$element, e$start, e$end), collapse = ", "),
             " / ", s$length)
    } else {
      mark <- ifelse(is.na(e$strand), "", ifelse(e$strand == "-", "<", ">"))
      paste(paste0(mark, e$element), collapse = x$sep)
    }
  }, character(1))
  c(sprintf("<tidyscheme> %d scheme%s", length(rows), if (length(rows) == 1) "" else "s"),
    sprintf("  %s: %s", ids, rows))
}
