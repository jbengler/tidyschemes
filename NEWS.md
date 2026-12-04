# tidyschemes (development version)

* First version, for genetic constructs and protein domains.
* Schemes from strings (`tidyscheme("CMV-EGFP-WPRE")`): elements follow each
  other, boxes are as wide as their labels.
* Schemes from data frames with `element`, `start` and `end`: drawn to a
  scale shared by all schemes; labels that don't fit go above their box.
* `add_scheme()`, `adjust_colors()`, `adjust_shapes()`, `align_schemes()`,
  `adjust_size()`, `tidyschemes_options()`, `get_elements()`,
  `save_scheme()`, `site_names()`. Figures work in tidylayouts layouts.
* Shapes: rounded boxes, triangles for recombination sites, ticks for
  restriction sites and single positions, and `//` breaks in the backbone.
