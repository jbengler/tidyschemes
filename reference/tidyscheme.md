# Start a scheme figure

A scheme is a row of elements on a dark grey backbone line: the parts of
a genetic construct, or the domains of a protein. There are two ways to
build a figure:

## Usage

``` r
tidyscheme(data = NULL, sep = "-")
```

## Arguments

- data:

  A data frame with one row per element (see below), or `NULL` for an
  empty figure.

- sep:

  The separator between elements in strings given to
  [`add_scheme()`](https://jbengler.github.io/tidyschemes/reference/add_scheme.md).
  It is matched literally, not as a regular expression.

## Value

A `tidyscheme` object.

## Details

- **Step by step:** start with an empty `tidyscheme()`, which shows a
  dashed placeholder line, and add schemes one at a time with
  [`add_scheme()`](https://jbengler.github.io/tidyschemes/reference/add_scheme.md),
  from strings such as `"CMV-EGFP-WPRE"` or small data frames.

- **From a table:** give `tidyscheme()` a data frame with one row per
  element and a `scheme` column, for example prepared with
  [`scheme_table()`](https://jbengler.github.io/tidyschemes/reference/scheme_table.md)
  or read from a file. Extra columns can set the fill, shape and label
  of single elements.

Either way the figure is refined with
[`adjust_colors()`](https://jbengler.github.io/tidyschemes/reference/adjust_colors.md),
[`adjust_shapes()`](https://jbengler.github.io/tidyschemes/reference/adjust_shapes.md),
[`adjust_size()`](https://jbengler.github.io/tidyschemes/reference/adjust_size.md)
and
[`align_schemes()`](https://jbengler.github.io/tidyschemes/reference/align_schemes.md),
and drawn when it is printed, saved with
[`save_scheme()`](https://jbengler.github.io/tidyschemes/reference/save_scheme.md)
or placed in a 'tidylayouts' layout.

## Tables of elements

A table has one row per element. Columns with other names are ignored,
so tables can carry their own metadata.

- `scheme` (optional): which scheme a row belongs to. Schemes are
  stacked in order of first appearance, or in the order of the levels of
  a factor. Text or factor values are also the schemes' labels; numbers
  only group rows, without labels. Without this column, all rows form
  one scheme.

- `element`: names of the elements. Colours, shapes and alignment go by
  these names.

- `start`, `end` (optional): first and last position of each element,
  such as residue numbers, counted from 1. With a `start` column, the
  schemes are drawn to scale (see below); without it, elements follow
  each other in row order and boxes are as wide as their labels. Where
  `end` is missing, the element is a single position, such as a site.

- `strand` (optional): `"+"` (forward) or `"-"` (reverse), which turn
  boxes into arrows, or `NA` for no direction, the default.

- `fill` (optional): colour of the element. `NA` takes the default
  colour.
  [`adjust_colors()`](https://jbengler.github.io/tidyschemes/reference/adjust_colors.md)
  overrides it.

- `shape` (optional): `"box"`, `"triangle"` or `"tick"`, see
  [`adjust_shapes()`](https://jbengler.github.io/tidyschemes/reference/adjust_shapes.md).
  `NA` takes the default shape.
  [`adjust_shapes()`](https://jbengler.github.io/tidyschemes/reference/adjust_shapes.md)
  overrides it.

- `label` (optional): text drawn for the element, if it should differ
  from its name, such as `"SH3 (84-145)"` for `SH3`. `NA` shows the
  name.

- `length` (optional): for schemes drawn to scale, the length of the
  backbone, the same in all rows of a scheme. By default the largest
  `end`.

The element `//` breaks the backbone. In a scheme drawn to scale it
hides the positions from `start` to `end`, so long uninteresting
stretches don't dominate the figure.

## Schemes drawn to scale

All schemes of a figure share one scale, chosen so that the longest
scheme is as wide as set with
[`adjust_size()`](https://jbengler.github.io/tidyschemes/reference/adjust_size.md)
(`width`, 80 mm by default). The backbone runs from position 1 to
`length`. Elements may overlap; later rows are drawn on top. Labels that
don't fit into their box are drawn above it.

A figure holds either schemes drawn to scale or schemes that are not,
not both.

## Examples

``` r
# step by step
tidyscheme() |>
  add_scheme("CMV-EGFP-WPRE", label = "pEGFP") |>
  add_scheme("CMV-mCherry-WPRE", label = "pmCherry")


# from a table
constructs <- scheme_table(pEGFP = "CMV-EGFP-WPRE", pmCherry = "CMV-mCherry-WPRE")
tidyscheme(constructs)


# protein domains, to scale
domains <- data.frame(
  scheme = "ABL1",
  element = c("SH3", "SH2", "Kinase"),
  start = c(84, 150, 261),
  end = c(145, 240, 512),
  length = 1130
)
tidyscheme(domains)
```
