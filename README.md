
<!-- README.md is generated from README.Rmd. Please edit the .rmd file and then use devtools::build_readme() to update the md file -->

# elicitr <a href="#"><img src="man/figures/logo.png" height="138" align="right">

<!-- badges: start -->

[![Project Status: Active – The project has reached a stable, usable
state and is being actively
developed.](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![R-CMD-check](https://github.com/CREWdecisions/elicitr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/CREWdecisions/elicitr/actions/workflows/R-CMD-check.yaml)
[![lint](https://github.com/CREWdecisions/elicitr/actions/workflows/lint.yaml/badge.svg)](https://github.com/CREWdecisions/elicitr/actions/workflows/lint.yaml)
[![Codecov test
coverage](https://codecov.io/gh/CREWdecisions/elicitr/graph/badge.svg)](https://app.codecov.io/gh/CREWdecisions/elicitr)
<!-- badges: end -->

## Description

elicitr is an R package used to standardise, visualise and aggregate
data from expert elicitation.  
The package is in active development and will implement functions based
on two formal elicitation methods:

- Elicitation of continuous variables  
  Adapted from Hemming, V. et al. (2018). A practical guide to
  structured expert elicitation using the IDEA protocol. Methods in
  Ecology and Evolution, 9(1), 169–180.  
  <https://doi.org/10.1111/2041-210X.12857>
- Elicitation of categorical data  
  Adapted from Vernet, M. et al. (2024). Assessing invasion risks using
  EICAT-based expert elicitation: application to a conservation
  translocation. Biological Invasions, 26(8), 2707–2721.  
  <https://doi.org/10.1007/s10530-024-03341-2>

## Installation

You can install the development version of elicitr from R universe using

``` r
install.packages("elicitr", 
                 repos = c('https://crewdecisions.r-universe.dev',
                 'https://cloud.r-project.org'))
```

## How elicitr works

Just as one creates a form to collect estimates in an elicitation
process, with elicitr one creates an object to store metadata
information. This allows to check whether experts have given their
answers in the expected way.  
All the functions in the elicitr package start with two prefixes: `cont`
and `cat`. This design choice is intended to enhance functions
discovery. `cont` functions are used for the elicitation of continuous
variables while `cat` functions for the elicitation of categorical
variables.

## Getting started

``` r
library(elicitr)
```

### Elicitation of continuous variables

Create the elic_cont object holding the metadata. Later, that object
will be able to hold continuous data and check whether the data fits
expectations based on the elicitation design described in the metadata:

``` r
my_elic_cont <- cont_start(var_names = c("var1", "var2", "var3"),
                           var_types = "ZNp",
                           elic_types = "134",
                           experts = 6)
#> ✔ <elic_cont> object for "Elicitation" correctly initialised

my_elic_cont
#> 
#> ── Elicitation ──
#> 
#> • Variables: "var1", "var2", and "var3"
#> • Variable types: "Z", "N", and "p"
#> • Elicitation types: "1p", "3p", and "4p"
#> • Number of experts: 6
#> • Number of rounds: 0
```

Load the continuous data into the elic object (round_1 and round_2 data
are provided as example datasets in the package). This is how your data
should look like before they are added to the metadata:

``` r
round_1
#> # A tibble: 6 × 9
#>   name         var1_best var2_min var2_max var2_best var3_min var3_max var3_best
#>   <chr>            <int>    <int>    <int>     <int>    <dbl>    <dbl>     <dbl>
#> 1 Derek Macle…         1       20       24        22     0.43     0.83      0.73
#> 2 Christopher…         0        7       10         9     0.67     0.87      0.77
#> 3 Mar'Quasa B…         0       10       15        12     0.65     0.95      0.85
#> 4 Mastoora al…        -7        4       12         9     0.44     0.84      0.64
#> 5 Eriberto Mu…        -5       13       18        16     0.38     0.88      0.68
#> 6 Paul Bol             3       20       26        25     0.35     0.85      0.65
#> # ℹ 1 more variable: var3_conf <int>

round_2
#> # A tibble: 6 × 9
#>   name         var1_best var2_min var2_max var2_best var3_min var3_max var3_best
#>   <chr>            <int>    <int>    <int>     <int>    <dbl>    <dbl>     <dbl>
#> 1 Mar'Quasa B…        -2       15       21        18     0.62     0.82      0.72
#> 2 Mastoora al…        -4       11       15        12     0.52     0.82      0.72
#> 3 Eriberto Mu…         1       15       20        17     0.58     0.78      0.68
#> 4 Derek Macle…         0       11       18        15     0.52     0.82      0.72
#> 5 Christopher…        -2       14       18        15     0.55     0.85      0.75
#> 6 Paul Bol             1       18       23        20     0.66     0.86      0.76
#> # ℹ 1 more variable: var3_conf <int>
```

Load the data into the elic_cont object: Data can also be imported from
a GoogleSheet. See the function documentation for more details.

As proposed in the IDEA protocol, a continuous elicitation can hold two
elicitation rounds.  
Load and sample the revised judgements as follows:

``` r
my_elic_cont <- cont_add_data(my_elic_cont,
                              data_source = round_1,
                              round = 1)
#> ✔ Data added to "Round 1" from "data.frame"
my_elic_cont <- cont_add_data(my_elic_cont,
                              data_source = round_2,
                              round = 2)
#> ✔ Data added to "Round 2" from "data.frame"
my_elic_cont
#> 
#> ── Elicitation ──
#> 
#> • Variables: "var1", "var2", and "var3"
#> • Variable types: "Z", "N", and "p"
#> • Elicitation types: "1p", "3p", and "4p"
#> • Number of experts: 6
#> • Number of rounds: 2
```

View the data stored in the elic_cont object:

``` r
cont_get_data(my_elic_cont, round = 1)
#> # A tibble: 6 × 9
#>   id      var1_best var2_min var2_max var2_best var3_min var3_max var3_best
#>   <chr>       <int>    <int>    <int>     <int>    <dbl>    <dbl>     <dbl>
#> 1 5ac97e0         1       20       24        22     0.43     0.83      0.73
#> 2 e51202e         0        7       10         9     0.67     0.87      0.77
#> 3 e78cbf4         0       10       15        12     0.65     0.95      0.85
#> 4 9fafbee        -7        4       12         9     0.44     0.84      0.64
#> 5 3cc9c29        -5       13       18        16     0.38     0.88      0.68
#> 6 3d32ab9         3       20       26        25     0.35     0.85      0.65
#> # ℹ 1 more variable: var3_conf <int>
```

Plot raw data for variable 2 in round 1:

``` r
plot(my_elic_cont, round = 1, var = "var2")
```

<img src="man/figures/README-plot-raw-data-1.png" alt="" width="40%" />

When the elicitation process is part of a workshop and is used for
demonstration, it can be useful to show a truth argument on the plot.
This argument can be added as a list of estimates.

``` r
plot(my_elic_cont, round = 1, var = "var2",
     truth = list(min = 10, max = 20, best = 15))
```

<img src="man/figures/README-plot-truth-1.png" alt="" width="40%" />

Estimates can also be plotted grouped across experts:

``` r
plot(my_elic_cont, round = 1, var = "var2",
     truth = list(min = 10, max = 20, best = 15),
     group = TRUE)
```

<img src="man/figures/README-plot-group-1.png" alt="" width="40%" />

Data can be sampled from the elicitation object:

``` r
samp_cont <- cont_sample_data(my_elic_cont, round = 2)
#> ✔ Rescaled min and max based on confidence estimates for variable "var3".
#> ✔ Data for "var1", "var2", and "var3" sampled successfully using the "PERT" method.

samp_cont
#> # A tibble: 18,000 × 3
#>    id      var   value
#>    <chr>   <chr> <dbl>
#>  1 5ac97e0 var1      0
#>  2 5ac97e0 var1      0
#>  3 5ac97e0 var1      0
#>  4 5ac97e0 var1      0
#>  5 5ac97e0 var1      0
#>  6 5ac97e0 var1      0
#>  7 5ac97e0 var1      0
#>  8 5ac97e0 var1      0
#>  9 5ac97e0 var1      0
#> 10 5ac97e0 var1      0
#> # ℹ 17,990 more rows
```

And the sample summarised:

``` r
summary(samp_cont)
#> # A tibble: 3 × 7
#>   Var      Min     Q1 Median   Mean     Q3    Max
#>   <chr>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>
#> 1 var1  -4     -2     -1     -1      1      1    
#> 2 var2  11.1   14.4   16.3   16.3   18.4   22.6  
#> 3 var3   0.485  0.671  0.718  0.716  0.763  0.875
```

And plotted as violin plots:

``` r
plot(samp_cont, var = "var2", type = "violin")
```

<img src="man/figures/README-sample-plot-violin-1.png" alt="Violin plot of the sampled data for variable 2." width="40%" />

Or plotted as density plots:

``` r
plot(samp_cont, var = "var3", type = "density")
```

<img src="man/figures/README-sample-plot-density-1.png" alt="Density plot of the sampled data for variable 3." width="40%" />

And can be grouped across experts:

``` r
plot(samp_cont, var = "var3", type = "density",
     group = TRUE)
```

<img src="man/figures/README-sample-plot-density-group-1.png" alt="Density plot of the sampled data for variable 3, grouped by experts." width="40%" />

### Elicitation of categorical variables

Create the elic_cat object holding the metadata. Later, that object will
be able to hold categorical data and check whether the data fits
expectations based on the elicitation design described in the
metadata:  
Categories correspond to impact levels and options to islands in Vernet,
M. et al. (2024).

``` r
my_elic_cat <- cat_start(topics = c("Mechanism1",
                                    "Mechanism2",
                                    "Mechanism3"),
                         options = c("option_1",
                                     "option_2",
                                     "option_3",
                                     "option_4"),
                         categories = c("category_1",
                                        "category_2",
                                        "category_3",
                                        "category_4",
                                        "category_5"),
                         experts = 6)
#> ✔ <elic_cat> object for "Elicitation" correctly initialised

my_elic_cat
#> 
#> ── Elicitation ──
#> 
#> • Categories: "category_1", "category_2", "category_3", "category_4", and
#> "category_5"
#> • Options: "option_1", "option_2", "option_3", and "option_4"
#> • Number of experts: 6
#> • Topics: "Mechanism1", "Mechanism2", and "Mechanism3"
#> • Data available for 0 topics
```

Load the categorical data into the elic_cat object (topic_1, topic_2 and
topic_3 data are provided as example datasets in the package):  
Here is an example of data correctly formatted for an elicitation with
two options and five categories (only one expert is shown):

    name         option       category      confidence      estimate
    ----------------------------------------------------------------
    expert 1     option 1     category 1            15          0.08
    expert 1     option 1     category 2            15          0
    expert 1     option 1     category 3            15          0.84
    expert 1     option 1     category 4            15          0.02
    expert 1     option 1     category 5            15          0.06
    expert 1     option 2     category 1            35          0.02
    expert 1     option 2     category 2            35          0.11
    expert 1     option 2     category 3            35          0.19
    expert 1     option 2     category 4            35          0.02
    expert 1     option 2     category 5            35          0.66

``` r
my_elic_cat <- cat_add_data(my_elic_cat,
                            data_source = topic_1,
                            topic = "Mechanism1",
                            round = 1)
#> ℹ Estimates sum to 1. Rescaling to 100.
#> ✔ Data added to Topic "Mechanism1", Round 1 from "data.frame"

my_elic_cat <- cat_add_data(my_elic_cat,
                            data_source = topic_2,
                            topic = "Mechanism2",
                            round = 1)
#> ℹ Estimates sum to 1. Rescaling to 100.
#> ✔ Data added to Topic "Mechanism2", Round 1 from "data.frame"

my_elic_cat <- cat_add_data(my_elic_cat,
                            data_source = topic_3,
                            topic = "Mechanism3",
                            round = 1)
#> ℹ Estimates sum to 1. Rescaling to 100.
#> ✔ Data added to Topic "Mechanism3", Round 1 from "data.frame"

my_elic_cat
#> 
#> ── Elicitation ──
#> 
#> • Categories: "category_1", "category_2", "category_3", "category_4", and
#> "category_5"
#> • Options: "option_1", "option_2", "option_3", and "option_4"
#> • Number of experts: 6
#> • Topics: "Mechanism1", "Mechanism2", and "Mechanism3"
#> • Round 1 available for topics "Mechanism1", "Mechanism2", and "Mechanism3"
```

As proposed in the IDEA protocol, each topic can hold two elicitation
rounds.  
Load and sample the revised judgements as follows:

``` r
my_elic_cat <- cat_add_data(my_elic_cat, 
                            revised_responses,
                            topic = "Mechanism1",
                            round = 2)
```

Use `overwrite = TRUE` to replace a previously loaded round.

View the data stored in the elicitation object:

``` r
cat_get_data(my_elic_cat,
             topic = "Mechanism1",
             round = 1)
#> # A tibble: 120 × 5
#>    id      option   category   confidence estimate
#>    <chr>   <chr>    <chr>           <dbl>    <dbl>
#>  1 5ac97e0 option_1 category_1         66       57
#>  2 5ac97e0 option_1 category_2         66       18
#>  3 5ac97e0 option_1 category_3         66        2
#>  4 5ac97e0 option_1 category_4         66        2
#>  5 5ac97e0 option_1 category_5         66       21
#>  6 5ac97e0 option_2 category_1         86        6
#>  7 5ac97e0 option_2 category_2         86        4
#>  8 5ac97e0 option_2 category_3         86       12
#>  9 5ac97e0 option_2 category_4         86       42
#> 10 5ac97e0 option_2 category_5         86       36
#> # ℹ 110 more rows
```

Data can be sampled from the elicitation object using the unweighted or
weighted method:

``` r
samp_cat_unweighted <- cat_sample_data(my_elic_cat,
                            topic = "Mechanism1",
                            method = "unweighted",
                            round = 1)
#> ✔ Data sampled successfully using "unweighted" method.
samp_cat_unweighted
#> # A tibble: 2,400 × 7
#>    id      option   category_1 category_2 category_3 category_4 category_5
#>    <chr>   <chr>         <dbl>      <dbl>      <dbl>      <dbl>      <dbl>
#>  1 5ac97e0 option_1      0.563     0.181    0.0564      0.0272       0.172
#>  2 5ac97e0 option_1      0.566     0.222    0.0287      0.0188       0.164
#>  3 5ac97e0 option_1      0.607     0.0854   0.00223     0.0293       0.277
#>  4 5ac97e0 option_1      0.566     0.155    0.0520      0.0121       0.215
#>  5 5ac97e0 option_1      0.479     0.191    0.0105      0.0363       0.284
#>  6 5ac97e0 option_1      0.607     0.121    0.0378      0.0387       0.195
#>  7 5ac97e0 option_1      0.646     0.133    0.00968     0.0123       0.198
#>  8 5ac97e0 option_1      0.621     0.164    0.000527    0.0258       0.188
#>  9 5ac97e0 option_1      0.492     0.156    0.0140      0.0392       0.299
#> 10 5ac97e0 option_1      0.513     0.189    0.0384      0.00825      0.251
#> # ℹ 2,390 more rows

samp_cat_weighted <- cat_sample_data(my_elic_cat,
                            topic = "Mechanism3",
                            method = "weighted",
                            round = 1)
#> ✔ Data sampled successfully using "weighted" method.
samp_cat_weighted
#> # A tibble: 1,800 × 7
#>    id      option   category_1 category_2 category_3 category_4 category_5
#>    <chr>   <chr>         <dbl>      <dbl>      <dbl>      <dbl>      <dbl>
#>  1 5ac97e0 option_1     0.148       0.545     0.0921    0.0261       0.189
#>  2 5ac97e0 option_1     0.0913      0.601     0.142     0.00923      0.157
#>  3 5ac97e0 option_1     0.195       0.509     0.115     0.0304       0.151
#>  4 5ac97e0 option_1     0.153       0.529     0.168     0.00557      0.144
#>  5 5ac97e0 option_1     0.0669      0.591     0.125     0.0201       0.197
#>  6 5ac97e0 option_1     0.137       0.481     0.192     0.0206       0.171
#>  7 5ac97e0 option_1     0.0837      0.464     0.172     0.0160       0.264
#>  8 5ac97e0 option_1     0.119       0.399     0.215     0.0137       0.253
#>  9 5ac97e0 option_1     0.129       0.445     0.145     0.0354       0.245
#> 10 5ac97e0 option_1     0.107       0.545     0.160     0.0167       0.170
#> # ℹ 1,790 more rows
```

And the sample summarised:

``` r
summary(samp_cat_unweighted,
        option = "option_2")
#> $option_2
#> # A tibble: 5 × 7
#>   category        Min      Q1 Median   Mean     Q3   Max
#>   <chr>         <dbl>   <dbl>  <dbl>  <dbl>  <dbl> <dbl>
#> 1 category_1 0.000751 0.0283  0.0558 0.0649 0.0915 0.245
#> 2 category_2 0.00716  0.0656  0.145  0.183  0.244  0.613
#> 3 category_3 0.0189   0.0897  0.130  0.192  0.279  0.630
#> 4 category_4 0        0.00961 0.0984 0.197  0.426  0.666
#> 5 category_5 0.0318   0.252   0.330  0.363  0.441  0.788
```

And plotted as violin plots:

``` r
plot(samp_cat_unweighted,
     title = "Sampled data for Mechanism 1, unweighted")
```

<img src="man/figures/README-sample-plot-categorical-data-violin-1.png" alt="Violin plot of the sampled categorical data for Mechanism 1" width="60%" />

## Similar packages

- {shelf} : Oakley, J. et al. (2024). Package “SHELF” Tools to Support
  the Sheffield Elicitation Framework.  
  <https://doi.org/10.32614/CRAN.package.SHELF>

- {prefR} : Lepird, J. et al. (2022). Package “prefeR” R Package for
  Pairwise Preference Elicitation.  
  <https://doi.org/10.32614/CRAN.package.prefeR>

- {aggreCAT} : Gould, E. et al. (2023). Package “aggreCAT”:An R Package
  for Mathematically Aggregating Expert Judgments.  
  <https://doi.org/10.1371/journal.pone.0256919>
