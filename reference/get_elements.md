# Get the elements of a scheme figure

Returns the elements of all schemes with their colours and positions, as
they are drawn. Useful to check colours and alignment, or to draw the
schemes with other tools.

## Usage

``` r
get_elements(figure)
```

## Arguments

- figure:

  A
  [`tidyscheme()`](https://jbengler.github.io/tidyschemes/reference/tidyscheme.md).

## Value

A tibble with one row per element and the columns:

- `scheme`: number of the scheme, from the top.

- `scheme_label`: label of the scheme, or `NA`.

- `position`: position of the element in its scheme, from the left (row
  order for schemes drawn to scale).

- `element`: name of the element.

- `label`: text drawn for the element: the `label` column of a table,
  else the name. Empty for breaks.

- `strand`: `"+"` for the forward strand, `"-"` for the reverse strand,
  `NA` for elements without a direction.

- `start`, `end`: positions of the element, for schemes drawn to scale;
  `NA` otherwise.

- `shape`: `"box"`, `"triangle"`, `"tick"` or `"break"`, see
  [`adjust_shapes()`](https://jbengler.github.io/tidyschemes/reference/adjust_shapes.md).

- `fill`, `stroke`, `text_color`: colours of the shape, its outline (a
  darker shade of the fill; for ticks and breaks the line itself) and
  its label. Ticks and breaks have no fill.

- `label_above`: whether the label is drawn above the backbone, as for
  sites and boxes too narrow for their label.

- `xmin`, `xmax`, `width`: horizontal extent of the shape in mm, from
  the left edge of the drawing area, tips of arrows included. Ticks have
  no width.

- `tip`: length of the tip of an arrow in mm; `0` for other shapes.

- `label_width`: width of the label in mm.

For schemes drawn to scale, the attribute `"mm_per_unit"` gives the
scale: mm per position.

## Examples

``` r
tidyscheme() |>
  add_scheme("CMV-EGFP-WPRE") |>
  add_scheme("CAG-HA-EGFP-WPRE") |>
  align_schemes("EGFP") |>
  get_elements()
#> # A tibble: 7 × 18
#>   scheme scheme_label position element label strand start   end shape fill   
#>    <int> <chr>           <int> <chr>   <chr> <chr>  <dbl> <dbl> <chr> <chr>  
#> 1      1 NA                  1 CMV     CMV   NA        NA    NA box   #0072B2
#> 2      1 NA                  2 EGFP    EGFP  NA        NA    NA box   #56B4E9
#> 3      1 NA                  3 WPRE    WPRE  NA        NA    NA box   #009E73
#> 4      2 NA                  1 CAG     CAG   NA        NA    NA box   #F5C710
#> 5      2 NA                  2 HA      HA    NA        NA    NA box   #E69F00
#> 6      2 NA                  3 EGFP    EGFP  NA        NA    NA box   #56B4E9
#> 7      2 NA                  4 WPRE    WPRE  NA        NA    NA box   #009E73
#> # ℹ 8 more variables: stroke <chr>, text_color <chr>, label_above <lgl>,
#> #   xmin <dbl>, xmax <dbl>, width <dbl>, tip <dbl>, label_width <dbl>
```
