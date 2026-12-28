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
#> <pointer: 0x7f51c93e8b70>
#> 
#> $asLotriMat
#> <pointer: 0x7f51c93e6760>
#> 
#> $lotriSep
#> <pointer: 0x7f51c93eb090>
#> 
#> $lotriAllNames
#> <pointer: 0x7f51c93eb620>
#> 
#> $lotriGetBounds
#> <pointer: 0x7f51c93e6e50>
#> 
#> $lotriMaxNu
#> <pointer: 0x7f51c93eab30>
#> 
#> $isLotri
#> <pointer: 0x7f51c93eb500>
#> 
#> $lotriRcm
#> <pointer: 0x7f51c93fc580>
#> 
#> $lotriNearPDc
#> <pointer: 0x7f51c93f0be0>
#> 
#> $lotriNearPDsexp
#> <pointer: 0x7f51c93f1230>
#> 
```
