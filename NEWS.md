# tidyschemes (development version)

* First version, for genetic constructs and protein domains.
* Two ways to build a figure:
  * Step by step: `tidyscheme()` starts an empty figure, drawn as a dashed
    placeholder line, and `add_scheme()` adds schemes one at a time from
    strings such as `"CMV-EGFP-WPRE"` or small data frames.
  * From a table: `tidyscheme(data)` takes one row per element, with a
    `scheme` column that groups and labels the schemes, and optional
    `fill`, `shape`, `label` and `length` columns. Other columns are
    ignored. `scheme_table()` turns strings into such a table.
* Schemes without positions: elements follow each other, boxes are as wide
  as their labels.
* Schemes with `start` and `end` positions: drawn to a scale shared by all
  schemes; labels that don't fit go above their box.
* `adjust_colors()`, `adjust_shapes()`, `align_schemes()`, `adjust_size()`,
  `tidyschemes_options()`, `get_elements()`, `save_scheme()`,
  `site_names()`. Verbs apply on top of a table's columns. Figures work in
  tidylayouts layouts.
* Shapes: rounded boxes, triangles for recombination sites, ticks for
  restriction sites and single positions, and `//` breaks in the backbone.
* Strand: `>` and `<` in strings, or a `strand` column of `"+"` and `"-"`,
  turn boxes into arrows along the strand; elements without a strand stay
  plain boxes. `adjust_size(tip = )` sets the length of the tip and
  `adjust_shapes(arrows = FALSE)` draws all boxes plain.
