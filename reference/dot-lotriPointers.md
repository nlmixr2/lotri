# This function is used to get the pointers to the C objects that are used in the lotri package.

This function is used to get the pointers to the C objects that are used
in the lotri package.

## Usage

``` r
.lotriPointers()
```

## Value

A list of function pointers

## Author

Matthew L. Fidler

## Examples

``` r

.lotriPointers()
#> $lotriLstToMat
#> <pointer: 0x7afe63c262f0>
#> 
#> $asLotriMat
#> <pointer: 0x7afe63c23ee0>
#> 
#> $lotriSep
#> <pointer: 0x7afe63c28810>
#> 
#> $lotriAllNames
#> <pointer: 0x7afe63c28da0>
#> 
#> $lotriGetBounds
#> <pointer: 0x7afe63c245d0>
#> 
#> $lotriMaxNu
#> <pointer: 0x7afe63c282b0>
#> 
#> $isLotri
#> <pointer: 0x7afe63c28c80>
#> 
#> $lotriRcm
#> <pointer: 0x7afe63c3a200>
#> 
#> $lotriNearPDc
#> <pointer: 0x7afe63c2e330>
#> 
#> $lotriNearPDsexp
#> <pointer: 0x7afe63c2e980>
#> 
```
