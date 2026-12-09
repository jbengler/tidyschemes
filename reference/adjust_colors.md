# Adjust the colours of elements

Colours go by element name: `c(EGFP = "#009E73")` colours every EGFP box
in all schemes. Elements without a colour get one from a colour-blind
friendly palette, in the order they first appear. Labels are drawn in
black or white, whichever contrasts more with the box.

## Usage

``` r
adjust_colors(figure, colors, scheme = NULL, ...)
```

## Arguments

- figure:

  A
  [`tidyscheme()`](https://jbengler.github.io/tidyschemes/reference/tidyscheme.md).

- colors:

  A named character vector of colours, with element names as names, for
  example `c(EGFP = "#009E73", mCherry = "#D55E00")`. Any colour that R
  understands works: names, hex codes or
  [`grDevices::rgb()`](https://rdrr.io/r/grDevices/rgb.html) output.

- scheme:

  Labels or numbers of the schemes to colour. By default all schemes,
  including schemes added later.

- ...:

  Not used; an error if anything is given.

## Value

The figure with the new colours.

## Details

Colours add up: later calls change only the elements they name. To
colour an element differently in some schemes, give `scheme`.

## Examples

``` r
tidyscheme() |>
  add_scheme("CMV-EGFP-P2A-mCherry-WPRE") |>
  adjust_colors(c(CMV = "grey80", EGFP = "#009E73", mCherry = "#D55E00"))
```
