# Add a scheme below the others

Adds one scheme at the bottom of the figure. Start with an empty
[`tidyscheme()`](https://jbengler.github.io/tidyschemes/reference/tidyscheme.md)
and add schemes one at a time.

## Usage

``` r
add_scheme(figure, elements, label = NULL, sep = NULL, length = NULL)
```

## Arguments

- figure:

  A
  [`tidyscheme()`](https://jbengler.github.io/tidyschemes/reference/tidyscheme.md).

- elements:

  The elements of the scheme: a string such as
  `"CMV-EGFP-P2A-mCherry-WPRE"`, or a data frame with one row per
  element, with the columns described in
  [`tidyscheme()`](https://jbengler.github.io/tidyschemes/reference/tidyscheme.md).

  In a string, elements are separated by `sep`, and spaces around them
  are dropped. A leading `>` marks an element on the forward strand and
  a leading `<` one on the reverse strand, as in
  `"CAG->Cre-<EGFP-WPRE"`: their boxes become arrows pointing along the
  strand. Elements without a mark have no direction and stay plain
  boxes. The element `//` breaks the backbone.

- label:

  A label drawn to the left of the scheme, such as `"WT"`.

- sep:

  The separator between elements in a string. By default the one given
  to
  [`tidyscheme()`](https://jbengler.github.io/tidyschemes/reference/tidyscheme.md).

- length:

  For schemes drawn to scale: the length of the backbone, such as the
  number of residues of the protein. By default the largest `end`.

## Value

The figure with the new scheme at the bottom.

## Examples

``` r
tidyscheme() |>
  add_scheme("CAG-EGFP-WPRE", label = "Cre-off") |>
  add_scheme("CAG-<EGFP-WPRE", label = "Cre-on")


# protein domains, to scale
domains <- data.frame(
  element = c("SH3", "SH2", "Kinase"),
  start = c(84, 150, 261),
  end = c(145, 240, 512)
)
tidyscheme() |>
  add_scheme(domains, label = "ABL1", length = 1130)
```
