# Set default sizes for scheme figures

Sets the defaults that
[`adjust_size()`](https://jbengler.github.io/tidyschemes/reference/adjust_size.md)
overrides for single figures, for the rest of the session. Lengths are
in mm. Call without arguments to go back to the built-in defaults.

## Usage

``` r
tidyschemes_options(
  fontsize = NULL,
  box_height = NULL,
  padding = NULL,
  min_width = NULL,
  spacing = NULL,
  extend = NULL,
  gap = NULL,
  radius = NULL,
  break_width = NULL,
  tip = NULL,
  width = NULL
)
```

## Arguments

- fontsize:

  Font size of labels, in points.

- box_height:

  Height of the boxes.

- padding:

  Space between a label and the sides of its box.

- min_width:

  Smallest width of a box, so that short labels such as `"P2A"` don't
  get cramped boxes. Not used for schemes drawn to scale.

- spacing:

  Length of backbone line between neighbouring boxes. Not used for
  schemes drawn to scale.

- extend:

  Length the backbone line runs past the first and last box. Not used
  for schemes drawn to scale, whose backbone ends at position 1 and
  `length`.

- gap:

  Vertical space between stacked schemes.

- radius:

  Radius of the boxes' rounded corners; `0` for square corners. At most
  half the box height, which gives pill-shaped boxes.

- break_width:

  Width of a break (`//`) in the backbone.

- tip:

  Length of the pointed end of arrows (boxes with a strand), by default
  40% of `box_height`. `0` gives flat ends.

- width:

  Width of the longest scheme drawn to scale.

## Value

The previous options, invisibly.

## Examples

``` r
old <- tidyschemes_options(fontsize = 8)
options(old)
```
