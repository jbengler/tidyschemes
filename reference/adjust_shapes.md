# Adjust the shapes of elements

Elements are drawn in one of three shapes:

## Usage

``` r
adjust_shapes(
  figure,
  shapes = NULL,
  scheme = NULL,
  site_labels = NULL,
  arrows = NULL,
  ...
)
```

## Arguments

- figure:

  A
  [`tidyscheme()`](https://jbengler.github.io/tidyschemes/reference/tidyscheme.md).

- shapes:

  A named character vector of shapes, with element names as names, for
  example `c(rox = "triangle", BsmBI = "tick", F3 = "box")`.

- scheme:

  Labels or numbers of the schemes to change. By default all schemes,
  including schemes added later.

- site_labels:

  `TRUE` to label triangles and ticks above the backbone, `FALSE` to
  leave them unlabelled.

- arrows:

  `TRUE` to draw boxes with a strand as arrows, `FALSE` to draw all
  boxes plain. The strand is kept either way.

- ...:

  Not used; an error if anything is given.

## Value

The figure with the new shapes.

## Details

- `"box"`: a rounded box with the label inside, for promoters, coding
  sequences, tags and other parts. The default. A box with a strand (a
  leading `>` or `<` in the scheme) is drawn as an arrow pointing along
  it, so the direction of coding sequences can be read from the figure.

- `"triangle"`: a small triangle on the backbone, for recombination
  sites such as loxP or FRT. It points left on the reverse strand (a
  leading `<`) and right otherwise, so excision and inversion designs
  can be read from the figure.

- `"tick"`: a vertical line across the backbone, for restriction sites.
  It takes no space of its own: it sits in the gap between its
  neighbours, and runs of ticks spread out only as far as their labels
  need.

The element `//` is always a break in the backbone (see
[`tidyscheme()`](https://jbengler.github.io/tidyschemes/reference/tidyscheme.md)).

Common recombination sites and restriction enzymes get their shape
automatically, matched by name without regard to case; see
[`site_names()`](https://jbengler.github.io/tidyschemes/reference/site_names.md).
Shapes given here override that. Like colours, shapes go by element name
and add up over calls.

Triangles and ticks are labelled above the backbone. Triangles get
colours from their own default palette, so that sites don't use up the
colours of boxes; ticks are drawn in the colour of the backbone unless
coloured with
[`adjust_colors()`](https://jbengler.github.io/tidyschemes/reference/adjust_colors.md).

## Examples

``` r
tidyscheme() |>
  add_scheme("CAG-loxP-STOP-loxP->EGFP-WPRE")


tidyscheme() |>
  add_scheme("EcoRI-CMV-BamHI-EGFP-NotI-WPRE") |>
  adjust_shapes(site_labels = FALSE)


tidyscheme() |>
  add_scheme("EF1a-rox-STOP-rox-EGFP") |>
  adjust_shapes(c(rox = "triangle"))
```
