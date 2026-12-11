# Save a scheme figure

Saves the scheme at its exact physical size. To combine it with other
panels, place it in a 'tidylayouts' layout instead and save the layout.

## Usage

``` r
save_scheme(figure, filename, dpi = 300)
```

## Arguments

- figure:

  A
  [`tidyscheme()`](https://jbengler.github.io/tidyschemes/reference/tidyscheme.md).

- filename:

  File name; the extension sets the format: pdf, svg, png, tiff or jpg.
  SVG files are written with 'svglite' if it is installed.

- dpi:

  Resolution of bitmap formats.

## Value

The figure, visibly, so a pipe that ends in `save_scheme()` also draws
it.

## Examples

``` r
file <- tempfile(fileext = ".pdf")
tidyscheme() |>
  add_scheme("CMV-EGFP-WPRE") |> save_scheme(file)
```
