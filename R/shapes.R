#' Adjust the shapes of elements
#'
#' Elements are drawn in one of three shapes:
#'
#' * `"box"`: a rounded box with the label inside, for promoters, coding
#'   sequences, tags and other parts. The default. A box with a strand (a
#'   leading `>` or `<` in the scheme) is drawn as an arrow pointing along
#'   it, so the direction of coding sequences can be read from the figure.
#' * `"triangle"`: a small triangle on the backbone, for recombination sites
#'   such as loxP or FRT. It points left on the reverse strand (a leading
#'   `<`) and right otherwise, so excision and inversion designs can be read
#'   from the figure.
#' * `"tick"`: a vertical line across the backbone, for restriction sites.
#'   It takes no space of its own: it sits in the gap between its
#'   neighbours, and runs of ticks spread out only as far as their labels
#'   need.
#'
#' The element `//` is always a break in the backbone (see [tidyscheme()]).
#'
#' Common recombination sites and restriction enzymes get their shape
#' automatically, matched by name without regard to case; see
#' [site_names()]. Shapes given here override that. Like colours, shapes go
#' by element name and add up over calls.
#'
#' Triangles and ticks are labelled above the backbone. Triangles get colours
#' from their own default palette, so that sites don't use up the colours of
#' boxes; ticks are drawn in the colour of the backbone unless coloured with
#' [adjust_colors()].
#'
#' @param figure A [tidyscheme()].
#' @param shapes A named character vector of shapes, with element names as
#'   names, for example `c(rox = "triangle", BsmBI = "tick", F3 = "box")`.
#' @param scheme Labels or numbers of the schemes to change. By default all
#'   schemes, including schemes added later.
#' @param site_labels `TRUE` to label triangles and ticks above the
#'   backbone, `FALSE` to leave them unlabelled.
#' @param arrows `TRUE` to draw boxes with a strand as arrows, `FALSE` to
#'   draw all boxes plain. The strand is kept either way.
#' @param ... Not used; an error if anything is given.
#'
#' @returns The figure with the new shapes.
#' @examples
#' tidyscheme() |>
#'   add_scheme("CAG-loxP-STOP-loxP->EGFP-WPRE")
#'
#' tidyscheme() |>
#'   add_scheme("EcoRI-CMV-BamHI-EGFP-NotI-WPRE") |>
#'   adjust_shapes(site_labels = FALSE)
#'
#' tidyscheme() |>
#'   add_scheme("EF1a-rox-STOP-rox-EGFP") |>
#'   adjust_shapes(c(rox = "triangle"))
#' @export
adjust_shapes <- function(figure, shapes = NULL, scheme = NULL, site_labels = NULL,
                          arrows = NULL, ...) {
  check_tidyscheme(figure)
  rlang::check_dots_empty()
  if (!is.null(shapes)) {
    if (!is.character(shapes) || length(shapes) == 0 || is.null(names(shapes)) ||
      any(!nzchar(names(shapes))) || anyNA(names(shapes))) {
      cli::cli_abort(c(
        "{.arg shapes} must be a named character vector, with element names as names.",
        "i" = "For example {.code c(rox = \"triangle\")}."
      ))
    }
    bad <- !shapes %in% shape_names
    if (any(bad)) {
      cli::cli_abort(c(
        "{.arg shapes} has unknown shape{?s} {.val {unname(shapes[bad])}}.",
        "i" = "Shapes are {.or {.val {shape_names}}}."
      ))
    }
    if (anyDuplicated(names(shapes))) {
      cli::cli_abort("{.arg shapes} names {.val {unique(names(shapes)[duplicated(names(shapes))])}} more than once.")
    }
    schemes <- if (is.null(scheme)) NULL else find_schemes(figure, scheme)
    figure$shapes[[length(figure$shapes) + 1]] <- list(shapes = shapes, schemes = schemes)
  } else if (!is.null(scheme)) {
    cli::cli_abort("{.arg scheme} needs {.arg shapes}.")
  }
  if (!is.null(site_labels)) {
    if (!rlang::is_bool(site_labels)) {
      cli::cli_abort("{.arg site_labels} must be {.code TRUE} or {.code FALSE}.")
    }
    figure$style$site_labels <- site_labels
  }
  if (!is.null(arrows)) {
    if (!rlang::is_bool(arrows)) {
      cli::cli_abort("{.arg arrows} must be {.code TRUE} or {.code FALSE}.")
    }
    figure$style$arrows <- arrows
  }
  figure
}

shape_names <- c("box", "triangle", "tick")

#' Names of sites that get their shape automatically
#'
#' Elements with these names are drawn as triangles (recombination sites) or
#' ticks (restriction sites) without [adjust_shapes()]. Names are matched
#' without regard to case.
#'
#' @returns A named list with the character vectors `recombination` and
#'   `restriction`.
#' @examples
#' site_names()
#' @export
site_names <- function() {
  list(recombination = recombination_sites, restriction = restriction_sites)
}

recombination_sites <- c(
  # Cre
  "loxP", "lox2272", "lox511", "loxN", "lox5171", "lox71", "lox66", "loxFAS", "lox257",
  # Flp
  "FRT", "F3", "F5", "F13", "F14", "FRT3", "FRT5", "FRT14", "FRT15", "FRT545", "FRT32",
  # Dre, Vika
  "rox", "vox",
  # phiC31, Bxb1 and Gateway
  "attB", "attP", "attL", "attR",
  "attB1", "attB2", "attB3", "attB4", "attB5",
  "attP1", "attP2", "attP3", "attP4", "attP5",
  "attL1", "attL2", "attL3", "attL4", "attL5",
  "attR1", "attR2", "attR3", "attR4", "attR5"
)

restriction_sites <- c(
  "AatII", "Acc65I", "AflII", "AgeI", "ApaI", "AscI", "AvrII", "BamHI", "BbsI",
  "BclI", "BglII", "BmtI", "BsaI", "BsiWI", "BsmBI", "BspEI", "BsrGI", "BstBI",
  "ClaI", "DraIII", "EagI", "EcoRI", "EcoRV", "Esp3I", "FseI", "HindIII", "HpaI",
  "KpnI", "MfeI", "MluI", "NcoI", "NdeI", "NheI", "NotI", "NruI", "NsiI", "PacI",
  "PmeI", "PmlI", "PstI", "PvuI", "PvuII", "SacI", "SacII", "SalI", "SbfI", "ScaI",
  "SfiI", "SmaI", "SnaBI", "SpeI", "SphI", "SrfI", "StuI", "SwaI", "XbaI", "XhoI",
  "XmaI", "ZraI"
)

# Shape of each element: from the site names, then the `shape` column of a
# table, then the rules from
# adjust_shapes(), applied in the order they were given.
element_shapes <- function(figure, elements) {
  key <- tolower(elements$element)
  shape <- rep("box", nrow(elements))
  shape[key %in% tolower(recombination_sites)] <- "triangle"
  shape[key %in% tolower(restriction_sites)] <- "tick"
  if (!is.null(elements$shape_col)) {
    given <- !is.na(elements$shape_col)
    shape[given] <- elements$shape_col[given]
  }
  for (rule in figure$shapes) {
    hit <- elements$element %in% names(rule$shapes)
    if (!is.null(rule$schemes)) hit <- hit & elements$scheme %in% rule$schemes
    shape[hit] <- unname(rule$shapes[elements$element[hit]])
  }
  shape[elements$element == break_token] <- "break"
  shape
}
