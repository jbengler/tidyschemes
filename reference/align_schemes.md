# Align schemes on an element

Shifts the schemes sideways so that the centres of one element line up,
for example the coding sequence that all variants share. A scheme
without this element stays at the left, with a warning.

## Usage

``` r
align_schemes(figure, by, occurrence = 1)
```

## Arguments

- figure:

  A
  [`tidyscheme()`](https://jbengler.github.io/tidyschemes/reference/tidyscheme.md).

- by:

  Name of the element to align on, as written in the schemes (without a
  strand mark). `NULL` removes the alignment: all schemes start at the
  left.

- occurrence:

  Which occurrence of `by` to align on, in schemes that contain it more
  than once. Counted from the left.

## Value

The figure with the alignment.

## Examples

``` r
tidyscheme() |>
  add_scheme("CMV-EGFP-WPRE", label = "short") |>
  add_scheme("CAG-HA-EGFP-WPRE", label = "tagged") |>
  align_schemes("EGFP")
```
