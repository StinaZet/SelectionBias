
<!-- README.md is generated from README.Rmd. Please edit that file -->

# SelectionBias

<!-- badges: start -->

<!-- badges: end -->

The goal of SelectionBias is to calculate different bounds for the
selection bias for binary outcome and treatment variables. The
sensitivity parameters for the SV (Smith and VanderWeele) bound and the
GAF (generalized assumption-free) bound are calculated for the
generalized M-structure based on user input parameters. The SV and GAF
bounds can then be calculated either based on these or other sensitivity
parameter given by the. The CAF (counterfactual assumption-free) bound
is calculated based on sensitivity parameters and a dataset/probabilites
from data given by the user. The AF (assumption-free) bound is
calculated for a dataset/probabilities from data.

## Installation

You can install the development version of SelectionBias from Github
(<https://github.com/StinaZet/SelectionBias>) with:

``` r
# install.packages("devtools") 
# devtools::install_github("StinaZet/SelectionBias")
```

## Bound examples

Selections of the study population can be the source of bias. Here,
different types of bounds for the selection bias is calculated; the
bound by Smith and VanderWeele (2019) and the GAF bounds, which depends
on untestable assumptions, and the CAF and AF bounds.

The simulated dataset `zika_learner` is included for the purpose of
illustration of the bounds. The simulated dataset is created to emulate
real data as well as a previous example. See references in corresponding
article and the data documentation.

The zika data can be reached through

``` r
library(SelectionBias)
data(zika_learner)
attach(zika_learner)
```

The sensitivity parameters in the SV and GAF bounds are calculated in
`sensitivityparametersM()` for user defined parameters in the extended
M-structure, where causal dependencies are modeled with either probit or
logit models. Which sensitivity parameters are indicated by the argument
`whichBound`. Below is an example with binary unobserved variables and
two selection variables (zika example in corresponding article):

``` r
# library(SelectionBias)
V = matrix(c(1, 0, 0.85, 0.15), nrow = 2)
U = matrix(c(1, 0, 0.5, 0.5), nrow = 2)
Tr = c(-6.2, 1.75)
Y = c(-5.2, 5, -1)
S = matrix(c(1.2, 2.2, 0, 0.5, 2, -2.75, -4, 0), ncol = 4)

# SV bound.
sensitivityparametersM(whichEst = "RR_sub", whichBound = "SV", Vval = V,
                       Uval = U, Tcoef = Tr, Ycoef = Y, Scoef = S, Mmodel = "L",
                       pY1_T1_S1 = 0.286, pY1_T0_S1 = 0.004)
#> $parameter
#> [1] "BF_1"      "BF_0"      "RR_UY|S=1" "RR_TU|1"   "RR_TU|0"  
#> 
#> $value
#> [1] 1.4284 1.5625 2.7089 1.9064 2.3293
#> 
#> attr(,"class")
#> [1] "sensparams"
#> attr(,"row.names")
#> [1] 1 2 3 4 5

# Sharp bound.
sensitivityparametersM(whichEst = "RR_sub", whichBound = "sharp", Vval = V,
                       Uval = U, Tcoef = Tr, Ycoef = Y, Scoef = S, Mmodel = "L",
                       pY1_T1_S1 = 0.286, pY1_T0_S1 = 0.004)
#> $parameter
#> [1] "BF_1"      "BF_0"      "RR_UY|S=1" "RR_TU|1"   "RR_TU|0"  
#> 
#> $value
#> [1] 1.4284 1.5625 2.7089 1.9064 2.3293
#> 
#> attr(,"class")
#> [1] "sensparams"
#> attr(,"row.names")
#> [1] 1 2 3 4 5

# GAF bound.
sensitivityparametersM(whichEst = "RR_sub", whichBound = "GAF", Vval = V,
                       Uval = U, Tcoef = Tr, Ycoef = Y, Scoef = S, Mmodel = "L",
                       pY1_T1_S1 = 0.286, pY1_T0_S1 = 0.004)
#> $parameter
#> [1] "m_S" "M_S"
#> 
#> $value
#> [1] 0.0020 0.4502
#> 
#> attr(,"class")
#> [1] "sensparams"
#> attr(,"row.names")
#> [1] 1 2
```

The output for the is the sensitivity parameters for the respective
bound.

The SV bound is calculated in `SVbound()` where the user input is the
sensitivity parameters. These can either be found for the extended
M-structure in `sensitivityparametersM()`, or from another source. Below
is an example where the input is the output from
`sensitivityparametersM()` above:

``` r
# library(SelectionBias)
SVbound(whichEst = "RR_sub", pY1_T1_S1 = 0.004, pY1_T0_S1 = 0.286,
        RR_UY_S1 = 2.71, RR_TU_1 = 1.91, RR_TU_0 = 2.33)
#>      [,1]             [,2]
#> [1,] "SV lower bound" 0.01
#> [2,] "SV upper bound" 0.02
```

The output is the lower and upper SV bound. The upper SV bound was
presented in Zetterstrom, Sjölander and Waernbaum (2025).

The sharp bound is calculated in `sharpbound()` where the user input is
the sensitivity parameters and some observed probabilities. The
sensitivity parameters can either be found for the extended M-structure
in `sensitivityparametersM()`, or from another source. Below is an
example where the input is the output from `sensitivityparametersM()`
above:

``` r
# library(SelectionBias)
sharpbound(whichEst = "RR_sub", pY1_T1_S1 = 0.004, pY1_T0_S1 = 0.286,
           pT1_S1 = 0.01, pT0_S1 = 0.99,
           RR_UY_S1 = 2.71, RR_TU_1 = 1.91, RR_TU_0 = 2.33)
#>      [,1]                [,2]
#> [1,] "Sharp lower bound" 0.01
#> [2,] "Sharp upper bound" 0.02
```

The output is the lower and upper sharp bound, presented in Zetterstrom,
Sjölander and Waernbaum (2025).

The GAF bounds are calculated in `GAFbound()` where the user input is
the sensitivity parameters and either a dataset or probabilities from
the data. The sensitivity parameters can either be found for the
extended M-structure in `sensitivityparametersM()`, or from another
source. If interest lies in the total population, the selection variable
or selection probability must be given. If interest lies in the
subpopulation, only data on the selected individuals must be given.
Below is an example where the input is the output from
`sensitivityparametersM()` above and the `zika_learner` dataset:

``` r
# library(SelectionBias)
GAFbound(whichEst = "RR_sub", M = 0.4502, m = 0.002, 
         outcome = mic_ceph[sel_ind == 1], treatment = zika[sel_ind == 1])
#>      [,1]              [,2]  
#> [1,] "GAF lower bound" 0.55  
#> [2,] "GAF upper bound" 117.45
```

The output is the GAF lower and upper bounds.

The CAF bounds are calculated in `CAFbound()` where the user input is
the sensitivity parameters and either a dataset or probabilities from
the data. If interest lies in the total population, the selection
variable or selection probability must be given. If interest lies in the
subpopulation, only data on the selected individuals must be given.
Below is an example where the input is sensitivity parameters given by
the user and the conditional outcome and treatment probabilities (see
the documentation for more details) from the `zika_learner` dataset:

``` r
# library(SelectionBias)
CAFbound(whichEst = "RR_sub", M = 0.5, m = 0.001, outcome = c(0.286, 0.004),
          treatment = c(0.002, 0.998))
#>      [,1]              [,2]  
#> [1,] "CAF lower bound" 0.31  
#> [2,] "CAF upper bound" 125.08
```

The output is the CAF lower and upper bounds.

The AF bound is calculated in `AFbound()` where the user input is either
a dataset or probabilities from the data. If interest lies in the total
population, the selection variable or selection probability must be
given. If interest lies in the subpopulation, only data on the selected
individuals must be given.

``` r
# library(SelectionBias)
AFbound(whichEst = "RR_sub", outcome = mic_ceph[sel_ind == 1],
        treatment = zika[sel_ind == 1])
#>      [,1]             [,2]
#> [1,] "AF lower bound" 0.11
#> [2,] "AF upper bound" 261
AFbound(whichEst = "RR_sub", outcome = c(0.286, 0.004),
        treatment = c(0.002, 0.998))
#>      [,1]             [,2]  
#> [1,] "AF lower bound" 0.1   
#> [2,] "AF upper bound" 250.14
```

The output is the AF lower and upper bounds. The difference in these two
examples comes from rounding errors.

## Sharp example

The sharpness of the SV bound in the subpopulation can be assessed in
the function `checksharpSVbound()`. The input is $`BF_U`$ and
$`P(Y=1|T=0,I_S=1)`$. Below is an example where the input is the output
from previous functions:

``` r
V = matrix(c(1, 0, 0.85, 0.15), ncol = 2)
U = matrix(c(1, 0, 0.5, 0.5), ncol = 2)
Tr = c(-6.2, 1.75)
Y = c(-5.2, 5.0, -1.0)
S = matrix(c(1.2, 2.2, 0.0, 0.5, 2.0, -2.75, -4.0, 0.0), ncol = 4)
probT1 = 0.286
probT0 = 0.004
senspar = sensitivityparametersM(whichEst = "RR_sub", whichBound = "SV",
  Vval = V,  Uval = U, Tcoef = Tr, Ycoef = Y, Scoef = S, Mmodel = "L",
  pY1_T1_S1 = probT1, pY1_T0_S1 = probT0)
checksharpSVbound(whichEst = "RR_sub", sens = senspar, pY1 = c(probT1, probT0))
#> [[1]]
#> [1] "The lower SV bound for the risk ratio in the subpopulation is sharp."
#> 
#> [[2]]
#> [1] "The upper SV bound for the risk ratio in the subpopulation is sharp."
```

The output states if the bound is sharp, or if it is inconclusive. Note
that the eventual recoding of the treatment has to be done manually, as
discussed in the corresponding article.
