# Turn scheme strings into a table

Splits strings such as `"CMV-EGFP-WPRE"` into a table with one row per
element, the input of
[`tidyscheme()`](https://jbengler.github.io/tidyschemes/reference/tidyscheme.md).
Add columns such as `fill`, `shape` or `label` to style single elements
before drawing.

## Usage

``` r
scheme_table(..., sep = "-")
```

## Arguments

- ...:

  Scheme strings, or character vectors of them. Names become the
  `scheme` column and the schemes' labels; without names, schemes are
  numbered and unlabelled.

- sep:

  The separator between elements. It is matched literally, not as a
  regular expression.

## Value

A tibble with the columns `scheme`, `element` and `strand`.

## Examples

``` r
scheme_table(WT = "CMV-EGFP-WPRE", inverted = "CMV-<EGFP-WPRE")
#> # A tibble: 6 × 3
#>   scheme   element strand
#>   <chr>    <chr>   <chr> 
#> 1 WT       CMV     NA    
#> 2 WT       EGFP    NA    
#> 3 WT       WPRE    NA    
#> 4 inverted CMV     NA    
#> 5 inverted EGFP    -     
#> 6 inverted WPRE    NA    

# style single elements, then draw
tbl <- scheme_table(WT = "CMV-EGFP-WPRE", mutant = "CMV-EGFP-WPRE")
tbl$fill <- NA
tbl$fill[tbl$scheme == "mutant" & tbl$element == "EGFP"] <- "#D55E00"
tidyscheme(tbl)
```
