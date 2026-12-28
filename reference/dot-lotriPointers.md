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
#> <pointer: 0x7fcd9aed2b70>
#> 
#> $asLotriMat
#> <pointer: 0x7fcd9aed0760>
#> 
#> $lotriSep
#> <pointer: 0x7fcd9aed5090>
#> 
#> $lotriAllNames
#> <pointer: 0x7fcd9aed5620>
#> 
#> $lotriGetBounds
#> <pointer: 0x7fcd9aed0e50>
#> 
#> $lotriMaxNu
#> <pointer: 0x7fcd9aed4b30>
#> 
#> $isLotri
#> <pointer: 0x7fcd9aed5500>
#> 
#> $lotriRcm
#> <pointer: 0x7fcd9aee6580>
#> 
#> $lotriNearPDc
#> <pointer: 0x7fcd9aedabe0>
#> 
#> $lotriNearPDsexp
#> <pointer: 0x7fcd9aedb230>
#> 
```
