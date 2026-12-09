# Changelog

## tidyschemes 0.0.0.9000

- First version, for genetic constructs and protein domains.
- Step by step:
  [`tidyscheme()`](https://jbengler.github.io/tidyschemes/reference/tidyscheme.md)
  starts an empty figure, drawn as a dashed placeholder line, and
  [`add_scheme()`](https://jbengler.github.io/tidyschemes/reference/add_scheme.md)
  adds schemes one at a time from strings such as `"CMV-EGFP-WPRE"` or
  small data frames.
- From a table: `tidyscheme(data)` takes one row per element, with a
  `scheme` column that groups and labels the schemes, and optional
  `fill`, `shape`, `label` and `length` columns. Other columns are
  ignored.
  [`scheme_table()`](https://jbengler.github.io/tidyschemes/reference/scheme_table.md)
  turns strings into such a table.
- Schemes without positions: elements follow each other, boxes are as
  wide as their labels.
- Schemes with `start` and `end` positions: drawn to a scale shared by
  all schemes; labels that don’t fit go above their box.
- [`adjust_colors()`](https://jbengler.github.io/tidyschemes/reference/adjust_colors.md),
  [`adjust_shapes()`](https://jbengler.github.io/tidyschemes/reference/adjust_shapes.md),
  [`align_schemes()`](https://jbengler.github.io/tidyschemes/reference/align_schemes.md),
  [`adjust_size()`](https://jbengler.github.io/tidyschemes/reference/adjust_size.md),
  [`tidyschemes_options()`](https://jbengler.github.io/tidyschemes/reference/tidyschemes_options.md),
  [`get_elements()`](https://jbengler.github.io/tidyschemes/reference/get_elements.md),
  [`save_scheme()`](https://jbengler.github.io/tidyschemes/reference/save_scheme.md),
  [`site_names()`](https://jbengler.github.io/tidyschemes/reference/site_names.md).
  Verbs apply on top of a table’s columns. Figures work in tidylayouts
  layouts.
- Shapes: rounded boxes, triangles for recombination sites, ticks for
  restriction sites and single positions, and `//` breaks in the
  backbone.
- Strand: `>` and `<` in strings, or a `strand` column of `"+"` and
  `"-"`, turn boxes into arrows along the strand; elements without a
  strand stay plain boxes. `adjust_size(tip = )` sets the length of the
  tip and `adjust_shapes(arrows = FALSE)` draws all boxes plain.
