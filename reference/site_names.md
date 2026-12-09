# Names of sites that get their shape automatically

Elements with these names are drawn as triangles (recombination sites)
or ticks (restriction sites) without
[`adjust_shapes()`](https://jbengler.github.io/tidyschemes/reference/adjust_shapes.md).
Names are matched without regard to case.

## Usage

``` r
site_names()
```

## Value

A named list with the character vectors `recombination` and
`restriction`.

## Examples

``` r
site_names()
#> $recombination
#>  [1] "loxP"    "lox2272" "lox511"  "loxN"    "lox5171" "lox71"   "lox66"  
#>  [8] "loxFAS"  "lox257"  "FRT"     "F3"      "F5"      "F13"     "F14"    
#> [15] "FRT3"    "FRT5"    "FRT14"   "FRT15"   "FRT545"  "FRT32"   "rox"    
#> [22] "vox"     "attB"    "attP"    "attL"    "attR"    "attB1"   "attB2"  
#> [29] "attB3"   "attB4"   "attB5"   "attP1"   "attP2"   "attP3"   "attP4"  
#> [36] "attP5"   "attL1"   "attL2"   "attL3"   "attL4"   "attL5"   "attR1"  
#> [43] "attR2"   "attR3"   "attR4"   "attR5"  
#> 
#> $restriction
#>  [1] "AatII"   "Acc65I"  "AflII"   "AgeI"    "ApaI"    "AscI"    "AvrII"  
#>  [8] "BamHI"   "BbsI"    "BclI"    "BglII"   "BmtI"    "BsaI"    "BsiWI"  
#> [15] "BsmBI"   "BspEI"   "BsrGI"   "BstBI"   "ClaI"    "DraIII"  "EagI"   
#> [22] "EcoRI"   "EcoRV"   "Esp3I"   "FseI"    "HindIII" "HpaI"    "KpnI"   
#> [29] "MfeI"    "MluI"    "NcoI"    "NdeI"    "NheI"    "NotI"    "NruI"   
#> [36] "NsiI"    "PacI"    "PmeI"    "PmlI"    "PstI"    "PvuI"    "PvuII"  
#> [43] "SacI"    "SacII"   "SalI"    "SbfI"    "ScaI"    "SfiI"    "SmaI"   
#> [50] "SnaBI"   "SpeI"    "SphI"    "SrfI"    "StuI"    "SwaI"    "XbaI"   
#> [57] "XhoI"    "XmaI"    "ZraI"   
#> 
```
