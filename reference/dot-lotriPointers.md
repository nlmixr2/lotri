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
#> <pointer: 0x7daba8fbc2f0>
#> 
#> $asLotriMat
#> <pointer: 0x7daba8fb9ee0>
#> 
#> $lotriSep
#> <pointer: 0x7daba8fbe810>
#> 
#> $lotriAllNames
#> <pointer: 0x7daba8fbeda0>
#> 
#> $lotriGetBounds
#> <pointer: 0x7daba8fba5d0>
#> 
#> $lotriMaxNu
#> <pointer: 0x7daba8fbe2b0>
#> 
#> $isLotri
#> <pointer: 0x7daba8fbec80>
#> 
#> $lotriRcm
#> <pointer: 0x7daba8fd0200>
#> 
#> $lotriNearPDc
#> <pointer: 0x7daba8fc4330>
#> 
#> $lotriNearPDsexp
#> <pointer: 0x7daba8fc4980>
#> 
```
