
<!-- README.md is generated from README.Rmd. Please edit that file -->

# tidyschemes

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

tidyschemes draws linear schemes for publication figures: genetic
constructs (plasmids, viral vectors, transgenes) and protein domains. It
is a sibling of [tidyplots](https://github.com/jbengler/tidyplots),
[tidymontage](https://github.com/jbengler/tidymontage) and
[tidygels](https://github.com/jbengler/tidygels): a short string or a
data frame goes in, colours and alignment are added with pipeable verbs,
and a figure of exact physical size comes out, ready to be placed next
to other panels with
[tidylayouts](https://github.com/jbengler/tidylayouts).

## Installation

You can install the development version of tidyschemes from
[GitHub](https://github.com/jbengler/tidyschemes) with:

``` r
# install.packages("pak")
pak::pak("jbengler/tidyschemes")
```

tidyschemes is experimental: functions and arguments may still change.

## A single scheme

Write the elements of the construct as one string, separated by `-`.
Each element becomes a box on a backbone line, as wide as its label.

``` r
library(tidyschemes)

tidyscheme("CMV-EGFP-P2A-mCherry-WPRE-bGH pA")
```

<img src="man/figures/README-single.png" alt="" width="525" />

## Colours

Colours go by element name, so an element has the same colour wherever
it appears. Elements without a colour get one from a colour-blind
friendly palette. Labels switch between black and white for contrast.

``` r
tidyscheme("CMV-EGFP-P2A-mCherry-WPRE-bGH pA") |>
  adjust_colors(c(CMV = "grey85", `bGH pA` = "grey85", WPRE = "grey40"))
```

<img src="man/figures/README-colors.png" alt="" width="525" />

## Stacked and aligned schemes

Add schemes with `add_scheme()`, label them, and line them up on a
shared element with `align_schemes()`. A scheme without that element
stays at the left, with a warning. A leading `<` marks an element on the
reverse strand.

``` r
constructs <- tidyscheme("CMV-EGFP-WPRE", label = "pEGFP") |>
  add_scheme("CAG-HA-EGFP-WPRE", label = "pHA-EGFP") |>
  add_scheme("hSyn-<mCherry-<EGFP-WPRE", label = "pDIO") |>
  adjust_colors(c(
    CMV = "grey85", CAG = "grey85", hSyn = "grey85", WPRE = "grey40",
    EGFP = "#009E73", mCherry = "#D55E00"
  )) |>
  align_schemes("EGFP")

constructs
```

<img src="man/figures/README-stacked.png" alt="" width="479" />

## Recombination and restriction sites

Common recombination sites (loxP, lox2272, FRT, attB, …) are drawn as
triangles that point along their strand, and common restriction enzymes
as ticks across the backbone, both labelled above. Ticks take no space
of their own. `site_names()` lists the names that are recognised;
`adjust_shapes()` sets the shape of any other element and turns the
labels off.

``` r
tidyscheme("CAG-loxP-STOP-loxP-EGFP-WPRE", label = "LSL") |>
  add_scheme("EF1a-lox2272-loxP-<mCherry-lox2272-loxP-WPRE", label = "DIO") |>
  add_scheme("EcoRI-CMV-BamHI-EGFP-NotI", label = "cloning") |>
  adjust_colors(c(
    CAG = "grey85", EF1a = "grey85", CMV = "grey85", STOP = "grey60",
    WPRE = "grey40", EGFP = "#009E73", mCherry = "#D55E00"
  ))
```

<img src="man/figures/README-sites.png" alt="" width="545" />

## Breaks

The element `//` breaks the backbone, to leave out a part that is not of
interest.

``` r
tidyscheme("CMV-EGFP-//-WPRE-bGH pA")
```

<img src="man/figures/README-breaks.png" alt="" width="393" />

## Protein domains, to scale

With a data frame of `element`, `start` and `end`, elements are placed
at their positions and drawn to scale. All schemes share one scale,
chosen so that the longest scheme is 80 mm wide (set it with
`adjust_size(width = )`). Labels that don’t fit into their box go above
it, single positions such as modified residues become sites, and a `//`
row hides a stretch of positions behind a break.

``` r
abl1 <- data.frame(
  element = c("Cap", "SH3", "SH2", "Kinase", "//", "DNA", "Actin"),
  start = c(1, 84, 150, 261, 560, 869, 1027),
  end = c(83, 145, 240, 512, 860, 968, 1130)
)
variant <- data.frame(
  element = c("SH3", "SH2", "Kinase", "Y412"),
  start = c(84, 150, 261, 412),
  end = c(145, 240, 512, NA)
)

tidyscheme(abl1, label = "ABL1", length = 1130) |>
  add_scheme(variant, label = "variant", length = 600) |>
  adjust_shapes(c(Y412 = "tick")) |>
  adjust_colors(c(
    Cap = "grey85", DNA = "grey60", Actin = "grey60",
    SH3 = "#E69F00", SH2 = "#009E73", Kinase = "#0072B2"
  ))
```

<img src="man/figures/README-protein.png" alt="" width="675" />

## The elements as data

`get_elements()` returns what is drawn, as a tidy data frame:

``` r
get_elements(constructs)
#> # A tibble: 11 × 16
#>    scheme scheme_label position element strand start   end shape fill    stroke 
#>     <int> <chr>           <int> <chr>   <chr>  <dbl> <dbl> <chr> <chr>   <chr>  
#>  1      1 pEGFP               1 CMV     +         NA    NA box   grey85  #828282
#>  2      1 pEGFP               2 EGFP    +         NA    NA box   #009E73 #005F45
#>  3      1 pEGFP               3 WPRE    +         NA    NA box   grey40  #3D3D3D
#>  4      2 pHA-EGFP            1 CAG     +         NA    NA box   grey85  #828282
#>  5      2 pHA-EGFP            2 HA      +         NA    NA box   #0072B2 #00446B
#>  6      2 pHA-EGFP            3 EGFP    +         NA    NA box   #009E73 #005F45
#>  7      2 pHA-EGFP            4 WPRE    +         NA    NA box   grey40  #3D3D3D
#>  8      3 pDIO                1 hSyn    +         NA    NA box   grey85  #828282
#>  9      3 pDIO                2 mCherry -         NA    NA box   #D55E00 #803800
#> 10      3 pDIO                3 EGFP    -         NA    NA box   #009E73 #005F45
#> 11      3 pDIO                4 WPRE    +         NA    NA box   grey40  #3D3D3D
#> # ℹ 6 more variables: text_color <chr>, label_above <lgl>, xmin <dbl>,
#> #   xmax <dbl>, width <dbl>, label_width <dbl>
```

## Size

Schemes are drawn at an exact size in mm: 7 pt labels in 4 mm high boxes
with 1 mm rounded corners by default. Change it with `adjust_size()`, or
for all schemes of a session with `tidyschemes_options()`. Box outlines
are a darker shade of the fill.

``` r
tidyscheme("CMV-EGFP-WPRE") |>
  adjust_size(fontsize = 9, box_height = 6, spacing = 3, radius = 3)
```

<img src="man/figures/README-size.png" alt="" width="328" />

## Layouts

Scheme figures can be placed in
[tidylayouts](https://github.com/jbengler/tidylayouts) layouts with
other panels, and saved with `save_scheme()` on their own.

``` r
tidylayouts::new_column(constructs, my_tidyplot)
save_scheme(constructs, "constructs.pdf")
```
