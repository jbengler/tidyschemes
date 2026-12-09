# tidyschemes

tidyschemes draws linear schemes for publication figures: genetic
constructs (plasmids, viral vectors, transgenes) and protein domains. It
is a sibling of [tidyplots](https://github.com/jbengler/tidyplots),
[tidymontage](https://github.com/jbengler/tidymontage) and
[tidygels](https://github.com/jbengler/tidygels): schemes go in as short
strings or as a table, colours and alignment are added with pipeable
verbs, and a figure of exact physical size comes out, ready to be placed
next to other panels with
[tidylayouts](https://github.com/jbengler/tidylayouts).

## Installation

You can install the development version of tidyschemes from
[GitHub](https://github.com/jbengler/tidyschemes) with:

``` r

# install.packages("pak")
pak::pak("jbengler/tidyschemes")
```

tidyschemes is experimental: functions and arguments may still change.

## Two ways in

Build a figure **step by step**: start with an empty
[`tidyscheme()`](https://jbengler.github.io/tidyschemes/reference/tidyscheme.md)
and add schemes with
[`add_scheme()`](https://jbengler.github.io/tidyschemes/reference/add_scheme.md).
This suits exploring and drawing a few constructs by hand. Or start
**from a table** with one row per element: `tidyscheme(data)`. This
suits schemes that come with data, such as protein domains, or elements
styled one by one.

An empty figure shows a dashed placeholder line, where the first scheme
will go:

``` r

library(tidyschemes)

tidyscheme()
```

![](reference/figures/README-empty.png)

## A single scheme

Write the elements of the construct as one string, separated by `-`.
Each element becomes a box on a backbone line, as wide as its label.

``` r

tidyscheme() |>
  add_scheme("CMV-EGFP-P2A-mCherry-WPRE-bGH pA")
```

![](reference/figures/README-single.png)

## Colours

Colours go by element name, so an element has the same colour wherever
it appears. Elements without a colour get one from a colour-blind
friendly palette. Labels switch between black and white for contrast.

``` r

tidyscheme() |>
  add_scheme("CMV-EGFP-P2A-mCherry-WPRE-bGH pA") |>
  adjust_colors(c(CMV = "grey85", `bGH pA` = "grey85", WPRE = "grey40"))
```

![](reference/figures/README-colors.png)

## Stacked and aligned schemes

Add more schemes with
[`add_scheme()`](https://jbengler.github.io/tidyschemes/reference/add_scheme.md),
label them, and line them up on a shared element with
[`align_schemes()`](https://jbengler.github.io/tidyschemes/reference/align_schemes.md).
A scheme without that element stays at the left, with a warning. A
leading `>` or `<` gives an element a direction: its box becomes an
arrow along the forward or reverse strand. Elements without a mark stay
plain boxes.

``` r

constructs <- tidyscheme() |>
  add_scheme("CMV->EGFP-WPRE", label = "pEGFP") |>
  add_scheme("CAG-HA->EGFP-WPRE", label = "pHA-EGFP") |>
  add_scheme("hSyn-<mCherry-<EGFP-WPRE", label = "pDIO") |>
  adjust_colors(c(
    CMV = "grey85", CAG = "grey85", hSyn = "grey85", WPRE = "grey40",
    EGFP = "#009E73", mCherry = "#D55E00"
  )) |>
  align_schemes("EGFP")

constructs
```

![](reference/figures/README-stacked.png)

## Recombination and restriction sites

Common recombination sites (loxP, lox2272, FRT, attB, …) are drawn as
triangles that point along their strand, and common restriction enzymes
as ticks across the backbone, both labelled above. Ticks take no space
of their own.
[`site_names()`](https://jbengler.github.io/tidyschemes/reference/site_names.md)
lists the names that are recognised;
[`adjust_shapes()`](https://jbengler.github.io/tidyschemes/reference/adjust_shapes.md)
sets the shape of any other element and turns the labels off.

``` r

tidyscheme() |>
  add_scheme("CAG-loxP-STOP-loxP-EGFP-WPRE", label = "LSL") |>
  add_scheme("EF1a-lox2272-loxP-<mCherry-lox2272-loxP-WPRE", label = "DIO") |>
  add_scheme("EcoRI-CMV-BamHI-EGFP-NotI", label = "cloning") |>
  adjust_colors(c(
    CAG = "grey85", EF1a = "grey85", CMV = "grey85", STOP = "grey60",
    WPRE = "grey40", EGFP = "#009E73", mCherry = "#D55E00"
  ))
```

![](reference/figures/README-sites.png)

## Breaks

The element `//` breaks the backbone, to leave out a part that is not of
interest.

``` r

tidyscheme() |>
  add_scheme("CMV-EGFP-//-WPRE-bGH pA")
```

![](reference/figures/README-breaks.png)

## From a table

A table has one row per element. The `scheme` column groups rows into
schemes and labels them; `fill`, `shape` and `label` columns style
single elements, and other columns are ignored.
[`scheme_table()`](https://jbengler.github.io/tidyschemes/reference/scheme_table.md)
turns strings into such a table, ready for your own columns:

``` r

tbl <- scheme_table(WT = "CMV-EGFP-WPRE", mutant = "CMV-EGFP-WPRE")
tbl$fill <- NA
tbl$label <- NA
mutated <- tbl$scheme == "mutant" & tbl$element == "EGFP"
tbl$fill[mutated] <- "#D55E00"
tbl$label[mutated] <- "EGFP Y66H"
tbl
#> # A tibble: 6 x 5
#>   scheme element strand fill    label    
#>   <chr>  <chr>   <chr>  <chr>   <chr>    
#> 1 WT     CMV     <NA>   <NA>    <NA>     
#> 2 WT     EGFP    <NA>   <NA>    <NA>     
#> 3 WT     WPRE    <NA>   <NA>    <NA>     
#> 4 mutant CMV     <NA>   <NA>    <NA>     
#> 5 mutant EGFP    <NA>   #D55E00 EGFP Y66H
#> 6 mutant WPRE    <NA>   <NA>    <NA>

tidyscheme(tbl) |>
  align_schemes("EGFP")
```

![](reference/figures/README-table.png)

Verbs such as
[`adjust_colors()`](https://jbengler.github.io/tidyschemes/reference/adjust_colors.md)
apply on top of the table’s columns.

## Protein domains, to scale

With `start` and `end` columns, elements are placed at their positions
and drawn to scale; a `length` column sets the length of each backbone.
All schemes share one scale, chosen so that the longest scheme is 80 mm
wide (set it with `adjust_size(width = )`). Labels that don’t fit into
their box go above it, single positions such as modified residues become
sites, and a `//` row hides a stretch of positions behind a break.

``` r

domains <- data.frame(
  scheme = c(rep("ABL1", 7), rep("variant", 4)),
  element = c("Cap", "SH3", "SH2", "Kinase", "//", "DNA", "Actin",
              "SH3", "SH2", "Kinase", "Y412"),
  start = c(1, 84, 150, 261, 560, 869, 1027, 84, 150, 261, 412),
  end = c(83, 145, 240, 512, 860, 968, 1130, 145, 240, 512, NA),
  shape = c(rep(NA, 10), "tick"),
  length = c(rep(1130, 7), rep(600, 4))
)

tidyscheme(domains) |>
  adjust_colors(c(
    Cap = "grey85", DNA = "grey60", Actin = "grey60",
    SH3 = "#E69F00", SH2 = "#009E73", Kinase = "#0072B2"
  ))
```

![](reference/figures/README-protein.png)

## The elements as data

[`get_elements()`](https://jbengler.github.io/tidyschemes/reference/get_elements.md)
returns what is drawn, as a tidy data frame:

``` r

get_elements(constructs)
#> # A tibble: 11 x 18
#>    scheme scheme_label position element label   strand start   end shape fill   
#>     <int> <chr>           <int> <chr>   <chr>   <chr>  <dbl> <dbl> <chr> <chr>  
#>  1      1 pEGFP               1 CMV     CMV     <NA>      NA    NA box   grey85 
#>  2      1 pEGFP               2 EGFP    EGFP    +         NA    NA box   #009E73
#>  3      1 pEGFP               3 WPRE    WPRE    <NA>      NA    NA box   grey40 
#>  4      2 pHA-EGFP            1 CAG     CAG     <NA>      NA    NA box   grey85 
#>  5      2 pHA-EGFP            2 HA      HA      <NA>      NA    NA box   #0072B2
#>  6      2 pHA-EGFP            3 EGFP    EGFP    +         NA    NA box   #009E73
#>  7      2 pHA-EGFP            4 WPRE    WPRE    <NA>      NA    NA box   grey40 
#>  8      3 pDIO                1 hSyn    hSyn    <NA>      NA    NA box   grey85 
#>  9      3 pDIO                2 mCherry mCherry -         NA    NA box   #D55E00
#> 10      3 pDIO                3 EGFP    EGFP    -         NA    NA box   #009E73
#> 11      3 pDIO                4 WPRE    WPRE    <NA>      NA    NA box   grey40 
#> # i 8 more variables: stroke <chr>, text_color <chr>, label_above <lgl>,
#> #   xmin <dbl>, xmax <dbl>, width <dbl>, tip <dbl>, label_width <dbl>
```

## Size

Schemes are drawn at an exact size in mm: 7 pt labels in 4 mm high boxes
with 1 mm rounded corners by default. Change it with
[`adjust_size()`](https://jbengler.github.io/tidyschemes/reference/adjust_size.md),
or for all schemes of a session with
[`tidyschemes_options()`](https://jbengler.github.io/tidyschemes/reference/tidyschemes_options.md).
Box outlines are a darker shade of the fill.

``` r

tidyscheme() |>
  add_scheme("CMV-EGFP-WPRE") |>
  adjust_size(fontsize = 9, box_height = 6, spacing = 3, radius = 3)
```

![](reference/figures/README-size.png)

## Layouts

Scheme figures can be placed in
[tidylayouts](https://github.com/jbengler/tidylayouts) layouts with
other panels, and saved with
[`save_scheme()`](https://jbengler.github.io/tidyschemes/reference/save_scheme.md)
on their own.

``` r

tidylayouts::new_column(constructs, my_tidyplot)
save_scheme(constructs, "constructs.pdf")
```
