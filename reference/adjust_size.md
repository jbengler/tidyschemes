# Adjust the size of a scheme figure

Schemes are drawn at an exact physical size. For schemes that are not
drawn to scale it follows from the font size, the labels and the
settings below. For schemes drawn to scale (with `start` positions),
`width` sets how wide the longest scheme is, and the scale follows from
it.

## Usage

``` r
adjust_size(
  figure,
  width = NULL,
  height = NULL,
  units = c("mm", "cm", "in"),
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
  ...
)
```

## Arguments

- figure:

  A
  [`tidyscheme()`](https://jbengler.github.io/tidyschemes/reference/tidyscheme.md).

- width:

  For schemes drawn to scale: the width of the longest scheme's
  backbone, 80 mm by default. All schemes share the scale that follows.
  Can't be set for schemes that are not drawn to scale, whose width
  follows from their labels.

- height:

  Not supported: the height follows from the schemes. Given for
  consistency with the sibling packages; an error if used.

- units:

  Units of the lengths below: `"mm"`, `"cm"` or `"in"`.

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

- ...:

  Not used; an error if anything is given.

## Value

The figure with the new sizes.

## Examples

``` r
tidyscheme() |>
  add_scheme("CMV-EGFP-WPRE") |>
  adjust_size(fontsize = 8, box_height = 5)


domains <- data.frame(element = "Kinase", start = 261, end = 512)
tidyscheme() |>
  add_scheme(domains, length = 1130) |>
  adjust_size(width = 120)
```
