# midpack

Multiple imputation, then deletion (MID), is an extension of multiple imputation (MI) used to address observations with missing outcome values. This package contains three functions to facilitate MID and associated comparisons of missing data and model estimates. These include:

`compare_missobs()` for comparing observations with and without missing outcomes. `mid_imp()` to implement MID `compare_midmi()` for comparing regression estimates of MID and MI for sensitivity analyses.

## Rationale

The goal of these functions is to make MID easier to implement, so that users do not need to manually identify missing outcome values, perform imputation, and carry out the deletion step by step. This package also enables the comparison of observations with missing and observed outcomes, to assess potential bias. It also facilitates sensitivity analyses by allowing users to compare MID and MI estimates to help justify their chosen analytical approach.

## Installation

You can install the development version of `midpack` like so:

``` r
install.packages("devtools")
library(devtools)
devtools::install_github("kishanabalakrishnar/midpack") #to install the package without vignettes
devtools::install_github("kishanabalakrishnar/midpack", build_vignettes = TRUE) #to install the package with vignettes 
library(midpack)
```

## Example

In this example, we will use the `nhanes2` dataset from the `mice` package in R. Our outcome of interest is BMI. First we will compare observations with and without missing BMI values.

``` r
compare_missobs(mice::nhanes2, outcome="bmi", categorical="hyp")
```

Now we will facilitate MID and print the pooled summary beta estimates.

``` r
bmi_mid <- mid_imp(nhanes2, y=bmi, 
formula = bmi ~ age + hyp + chl, model=lm,
m = 10, maxit=20, seed = 100)
summary(mice::pool(bmi_mid)) 
```

Finally, we will compare the pooled MID beta estimates to the MI beta estimates using a table.

``` r
#first we will fit normal multiple imputation 
mice1 <- mice(nhanes2, seed=100, m=10, maxit=20, print=FALSE)
bmi_mi <- with(mice1, lm(bmi~age+hyp+chl)) 
#comparison of MI vs MID 
compare_midmi(bmi_mid, bmi_mi, var= c("hyp","chl"))
```

## Credits 

This package was created by Kishana Balakrishnar (https://github.com/kishanabalakrishnar), Patience Fakembe (https://github.com/spfakembe), and Vicki Yiannakis (https://github.com/yiannakv) as part of the course CHL5233H Statistical Programming and Computation for Health Data, taught by Dr. Aya Mitani at the University of Toronto.