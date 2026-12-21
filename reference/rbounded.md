# Random draw from bounded distribution

Draws from a bounded distribution through a combination of steps, namely
(a) by transforming a set of mean values in the bounded space to the
real numbers through probit transformation, (b) drawing random numbers
from a normal distribution with the means being the transformed values
and using a particular standard deviation, and (c) transforming this
back to the bounded space through the inverse probit transformation. In
practice can be useful for the definition of random variations in but
yet informative initial conditions for estimation with `DEoptim`.

## Usage

``` r
rbounded(n, x, lower, upper, sd = 0.25, adjust = FALSE)
```

## Arguments

- n:

  Integer denoting the number of values to generate

- x:

  Vector of mean values in the bounded space

- lower, upper:

  Vector of upper and lower bounds on the bounded space in the same
  order as `x`

- sd:

  Numeric denoting the standard deviation to use in the real space for
  the random generation of values. Defaults to `0.25`

- adjust:

  Logical denoting whether to provide a lower bound to the real values.
  If set to `TRUE`, a lower and upper bound of -3 and 3 will be
  established in the real space, ensuring that variation in the
  parameters even if values of `x` lie on the boundaries. Defaults to
  `FALSE`.

## Value

Matrix of randomly generated values that respect the bounds

## Examples

``` r
rbounded(
  10,
  seq(0, 1, 0.1), 
  rep(0, 11), 
  rep(1, 11)
)
#>       [,1]       [,2]      [,3]      [,4]      [,5]      [,6]      [,7]
#>  [1,]    0 0.12127550 0.1091475 0.4330738 0.5788610 0.4446699 0.6328673
#>  [2,]    0 0.07557756 0.2523866 0.1442148 0.2455345 0.4081414 0.5411540
#>  [3,]    0 0.11524570 0.2165738 0.4702022 0.3992900 0.5097437 0.5210007
#>  [4,]    0 0.04664144 0.1349543 0.2541137 0.3774407 0.3448737 0.4710704
#>  [5,]    0 0.18014849 0.2144130 0.3496754 0.6131125 0.5014410 0.5690141
#>  [6,]    0 0.11724004 0.1723371 0.2072864 0.4327786 0.6880678 0.5012255
#>  [7,]    0 0.09805721 0.2761324 0.3047331 0.3390406 0.3587607 0.5797961
#>  [8,]    0 0.05748115 0.1627732 0.2162990 0.4721377 0.5630128 0.7131742
#>  [9,]    0 0.10485865 0.2455116 0.3849612 0.4822230 0.4695434 0.6518039
#> [10,]    0 0.05571617 0.2901562 0.3720515 0.3677257 0.6870200 0.6605618
#>            [,8]      [,9]     [,10] [,11]
#>  [1,] 0.5317542 0.7709075 0.8305422     1
#>  [2,] 0.7758584 0.7387313 0.9395779     1
#>  [3,] 0.7835404 0.8362382 0.9179129     1
#>  [4,] 0.7603581 0.8901381 0.8607936     1
#>  [5,] 0.5955151 0.8190665 0.8343138     1
#>  [6,] 0.7267123 0.8261499 0.9383232     1
#>  [7,] 0.6361260 0.6682106 0.9366669     1
#>  [8,] 0.7668627 0.7758684 0.9279625     1
#>  [9,] 0.6710138 0.7629262 0.9182263     1
#> [10,] 0.7630652 0.8949698 0.8723734     1

rbounded(
  10,
  seq(0, 1, 0.1), 
  rep(0, 11), 
  rep(1, 11), 
  adjust = TRUE
)
#>               [,1]       [,2]       [,3]      [,4]      [,5]      [,6]
#>  [1,] 0.0018020491 0.04225117 0.14030770 0.3888322 0.6303351 0.5628433
#>  [2,] 0.0026481055 0.09860709 0.27915883 0.2220780 0.4491312 0.5153136
#>  [3,] 0.0006460701 0.07236903 0.16175236 0.1894801 0.5326759 0.5866955
#>  [4,] 0.0017487752 0.04483193 0.15335270 0.2590298 0.2803181 0.6532116
#>  [5,] 0.0017973165 0.07038827 0.20984662 0.1501708 0.4152887 0.3624669
#>  [6,] 0.0004987375 0.05346256 0.14240007 0.2660281 0.2769580 0.4455807
#>  [7,] 0.0001379292 0.10176558 0.16436849 0.4271864 0.4715219 0.5854332
#>  [8,] 0.0008087385 0.07941265 0.20269581 0.2445020 0.5058329 0.5872393
#>  [9,] 0.0013519004 0.13161020 0.08205435 0.2575115 0.2326118 0.4492774
#> [10,] 0.0018626785 0.04389312 0.29733058 0.2617820 0.4719594 0.4423615
#>            [,7]      [,8]      [,9]     [,10]     [,11]
#>  [1,] 0.5438583 0.6502159 0.7177173 0.9341798 0.9986049
#>  [2,] 0.5683188 0.7377804 0.8620524 0.8095645 0.9973380
#>  [3,] 0.4329775 0.5374783 0.8751654 0.9147960 0.9974069
#>  [4,] 0.6742475 0.6829445 0.7859760 0.9234413 0.9978380
#>  [5,] 0.6126405 0.7223117 0.7705607 0.7985414 0.9991453
#>  [6,] 0.6758017 0.7184379 0.7527292 0.8839981 0.9987764
#>  [7,] 0.6902055 0.6447240 0.8823308 0.9122192 0.9937241
#>  [8,] 0.4246213 0.8027340 0.8297809 0.8921103 0.9995480
#>  [9,] 0.4890803 0.7850320 0.8081421 0.8750392 0.9944601
#> [10,] 0.6991822 0.7133953 0.7857770 0.9023340 0.9982467
```
