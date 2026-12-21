# Categorical variables

``` r

library(elicitr)
```

Many of the concepts introduced in
[`vignette("continuous_variables")`](https://crewdecisions.github.io/elicitr/articles/continuous_variables.md)
are also applicable to categorical variables, and the name of the
functions are the same but have the prefix `cat` instead of `cont`.
However, there are some differences in the workflow for loading and
analysing data collected during the elicitation of categorical
variables. This vignette will guide you through the process of loading
and analysing categorical data.

## Datasets

There are three datasets included in the package for demonstration
purposes:
[`?topic_1`](https://crewdecisions.github.io/elicitr/reference/cat_data.md),
[`?topic_2`](https://crewdecisions.github.io/elicitr/reference/cat_data.md),
and
[`?topic_3`](https://crewdecisions.github.io/elicitr/reference/cat_data.md):

``` r

topic_1
#> # A tibble: 120 × 5
#>    name            option   category   confidence estimate
#>    <chr>           <chr>    <chr>           <dbl>    <dbl>
#>  1 Derek Maclellan option_1 category_1         66     0.57
#>  2 Derek Maclellan option_1 category_2         66     0.18
#>  3 Derek Maclellan option_1 category_3         66     0.02
#>  4 Derek Maclellan option_1 category_4         66     0.02
#>  5 Derek Maclellan option_1 category_5         66     0.21
#>  6 Derek Maclellan option_2 category_1         86     0.06
#>  7 Derek Maclellan option_2 category_2         86     0.04
#>  8 Derek Maclellan option_2 category_3         86     0.12
#>  9 Derek Maclellan option_2 category_4         86     0.42
#> 10 Derek Maclellan option_2 category_5         86     0.36
#> # ℹ 110 more rows
```

``` r

topic_2
#> # A tibble: 100 × 5
#>    name              option   category   confidence estimate
#>    <chr>             <chr>    <chr>           <dbl>    <dbl>
#>  1 Christopher Felix option_1 category_1         86     0.28
#>  2 Christopher Felix option_1 category_2         86     0.13
#>  3 Christopher Felix option_1 category_3         86     0.55
#>  4 Christopher Felix option_1 category_4         86     0.04
#>  5 Christopher Felix option_1 category_5         86     0   
#>  6 Christopher Felix option_2 category_1         81     0.06
#>  7 Christopher Felix option_2 category_2         81     0.26
#>  8 Christopher Felix option_2 category_3         81     0.02
#>  9 Christopher Felix option_2 category_4         81     0.47
#> 10 Christopher Felix option_2 category_5         81     0.19
#> # ℹ 90 more rows
```

``` r

topic_3
#> # A tibble: 90 × 5
#>    name            option   category   confidence estimate
#>    <chr>           <chr>    <chr>           <dbl>    <dbl>
#>  1 Derek Maclellan option_1 category_1         61     0.12
#>  2 Derek Maclellan option_1 category_2         61     0.5 
#>  3 Derek Maclellan option_1 category_3         61     0.16
#>  4 Derek Maclellan option_1 category_4         61     0.02
#>  5 Derek Maclellan option_1 category_5         61     0.2 
#>  6 Derek Maclellan option_2 category_1         91     0.02
#>  7 Derek Maclellan option_2 category_2         91     0.76
#>  8 Derek Maclellan option_2 category_3         91     0.15
#>  9 Derek Maclellan option_2 category_4         91     0.06
#> 10 Derek Maclellan option_2 category_5         91     0.01
#> # ℹ 80 more rows
```

In each dataset the first column contains the name of the expert, the
second the options considered and the third the categories of the
categorical variable. The fourth column contains the expert’s
confidence, and the fifth the expert’s estimate. Expert estimates for
each option should represent probabilities or percentages, and should
thus sum up to 1 or 100. Both are accepted and data scaled to 1 will be
automatically rescaled to 100.

## Load data

We start by creating the
[`?elic_cat`](https://crewdecisions.github.io/elicitr/reference/elic_cat.md)
object with the function
[`cat_start()`](https://crewdecisions.github.io/elicitr/reference/cat_start.md).
As for the continuous variables, this objects stores the metadata of the
elicitation process:

``` r

my_categories <- c("category_1", "category_2", "category_3",
                   "category_4", "category_5")
my_options <- c("option_1", "option_2", "option_3", "option_4")
my_topics <- c("topic_1", "topic_2", "topic_3")
my_elicitation <- cat_start(categories = my_categories,
                            options = my_options,
                            experts = 6,
                            topics = my_topics)
#> ✔ <elic_cat> object for "Elicitation" correctly initialised
my_elicitation
#> 
#> ── Elicitation ──
#> 
#> • Categories: "category_1", "category_2", "category_3", "category_4", and
#> "category_5"
#> • Options: "option_1", "option_2", "option_3", and "option_4"
#> • Number of experts: 6
#> • Topics: "topic_1", "topic_2", and "topic_3"
#> • Data available for 0 topics
```

This elicitation process is for a categorical variables with 5
categories estimated for four options and three topics by six experts.

As we did for continuous variables, we can load the data with the
function
[`cat_add_data()`](https://crewdecisions.github.io/elicitr/reference/cat_add_data.md):

``` r

my_elicitation <- cat_add_data(my_elicitation,
                               data_source = topic_1,
                               topic = "topic_1", round = 1) |>
  cat_add_data(data_source = topic_2, topic = "topic_2", round = 1) |>
  cat_add_data(data_source = topic_3, topic = "topic_3", round = 1)
#> ℹ Estimates sum to 1. Rescaling to 100.
#> ✔ Data added to Topic "topic_1", Round 1 from "data.frame"
#> 
#> ℹ Estimates sum to 1. Rescaling to 100.
#> ✔ Data added to Topic "topic_2", Round 1 from "data.frame"
#> 
#> ℹ Estimates sum to 1. Rescaling to 100.
#> ✔ Data added to Topic "topic_3", Round 1 from "data.frame"
```

As mentioned before, estimates can also sum up to 100.

``` r

topic_1_percent <- dplyr::mutate(topic_1,
                                 estimate = estimate * 100)

my_elicitation <- cat_add_data(my_elicitation,
                               data_source = topic_1_percent,
                               overwrite = TRUE,
                               topic = "topic_1", round = 1)
#> ✔ Data added to Topic "topic_1", Round 1 from "data.frame"
```

Expert anonymisation is automatic but optional. If expert names are not
to be anonymised, the argument `anonymise` can be set to `FALSE` in the
[`cat_add_data()`](https://crewdecisions.github.io/elicitr/reference/cat_add_data.md)
function.

``` r

my_elicitation <- cat_add_data(my_elicitation,
                               data_source = topic_1,
                               topic = "topic_1",
                               anonymise = FALSE, overwrite = TRUE, round = 1)
#> ℹ Estimates sum to 1. Rescaling to 100.
#> ✔ Data added to Topic "topic_1", Round 1 from "data.frame"
```

Again, metadata are used to validate the data. If the data is not
consistent with the metadata, an error message will be displayed. For
example, if we try to load data with a category not defined in the
metadata:

``` r

malformed_data <- topic_1
malformed_data[1, 3] <- "category_6"
cat_add_data(my_elicitation,
             data_source = malformed_data,
             overwrite = TRUE,
             topic = "topic_1", round = 1)
#> Error in `cat_add_data()`:
#> ! The column with the name of the categories contains unexpected values:
#> ✖ The value "category_6" is not included in the metadata.
#> ℹ Check raw data or modify the <elic_cat> object by setting the `category_6`,
#>   `category_2`, `category_3`, `category_4`, `category_5`, and `category_1`
#>   argument to include "category_6" in `elicitr::cat_start()` and load the data
#>   again.
```

## Get data

Data can be retrieved from the `elic_cat` object with the
[`cat_get_data()`](https://crewdecisions.github.io/elicitr/reference/cat_get_data.md)
function:

``` r

cat_get_data(my_elicitation, topic = "topic_1", round = 1)
#> # A tibble: 120 × 5
#>    id              option   category   confidence estimate
#>    <chr>           <chr>    <chr>           <dbl>    <dbl>
#>  1 Derek Maclellan option_1 category_1         66       57
#>  2 Derek Maclellan option_1 category_2         66       18
#>  3 Derek Maclellan option_1 category_3         66        2
#>  4 Derek Maclellan option_1 category_4         66        2
#>  5 Derek Maclellan option_1 category_5         66       21
#>  6 Derek Maclellan option_2 category_1         86        6
#>  7 Derek Maclellan option_2 category_2         86        4
#>  8 Derek Maclellan option_2 category_3         86       12
#>  9 Derek Maclellan option_2 category_4         86       42
#> 10 Derek Maclellan option_2 category_5         86       36
#> # ℹ 110 more rows
```

Notice that the name of the expert is not anonymised in this case and
assigned to the column `id`.

Data can also be retrieved only for given options:

``` r

cat_get_data(my_elicitation, topic = "topic_2", option = "option_1", round = 1)
#> # A tibble: 25 × 5
#>    id      option   category   confidence estimate
#>    <chr>   <chr>    <chr>           <dbl>    <dbl>
#>  1 e51202e option_1 category_1         86       28
#>  2 e51202e option_1 category_2         86       13
#>  3 e51202e option_1 category_3         86       55
#>  4 e51202e option_1 category_4         86        4
#>  5 e51202e option_1 category_5         86        0
#>  6 e78cbf4 option_1 category_1         71        5
#>  7 e78cbf4 option_1 category_2         71       20
#>  8 e78cbf4 option_1 category_3         71        7
#>  9 e78cbf4 option_1 category_4         71       47
#> 10 e78cbf4 option_1 category_5         71       21
#> # ℹ 15 more rows
```

Here, the data is anonymised, following what was specified when loading
the data.

### A second round for one topic

Suppose that after discussion each expert revised the order of the
category probabilities in their response. Here we construct illustrative
revised data by reversing the probabilities within each expert and
option. A second-round file from a workshop has the same five columns as
the first-round file.

``` r

revised <- topic_1 |>
  dplyr::group_by(name, option) |>
  dplyr::mutate(estimate = rev(estimate)) |>
  dplyr::ungroup()

my_elicitation <- cat_add_data(my_elicitation, revised, topic = "topic_1",
                               round = 2, anonymise = FALSE)
#> ℹ Estimates sum to 1. Rescaling to 100.
#> ✔ Data added to Topic "topic_1", Round 2 from "data.frame"
cat_get_data(my_elicitation, topic = "topic_1", round = 2, option = "option_1")
#> # A tibble: 30 × 5
#>    id                option   category   confidence estimate
#>    <chr>             <chr>    <chr>           <dbl>    <dbl>
#>  1 Derek Maclellan   option_1 category_1         66       21
#>  2 Derek Maclellan   option_1 category_2         66        2
#>  3 Derek Maclellan   option_1 category_3         66        2
#>  4 Derek Maclellan   option_1 category_4         66       18
#>  5 Derek Maclellan   option_1 category_5         66       57
#>  6 Christopher Felix option_1 category_1         51        9
#>  7 Christopher Felix option_1 category_2         51       48
#>  8 Christopher Felix option_1 category_3         51       19
#>  9 Christopher Felix option_1 category_4         51       10
#> 10 Christopher Felix option_1 category_5         51       14
#> # ℹ 20 more rows
revised_sample <- cat_sample_data(my_elicitation, "weighted", "topic_1",
                                  round = 2)
#> ✔ Data sampled successfully using "weighted" method.
summary(revised_sample, option = "option_1")
#> $option_1
#> # A tibble: 5 × 7
#>   category        Min     Q1 Median  Mean    Q3   Max
#>   <chr>         <dbl>  <dbl>  <dbl> <dbl> <dbl> <dbl>
#> 1 category_1 0.0136   0.0886 0.144  0.142 0.190 0.338
#> 2 category_2 0.00269  0.0482 0.214  0.202 0.287 0.599
#> 3 category_3 0.000789 0.0481 0.0985 0.131 0.198 0.434
#> 4 category_4 0        0.0407 0.110  0.113 0.175 0.376
#> 5 category_5 0.0776   0.232  0.402  0.411 0.581 0.779
```

Other topics still contain only Round 1. Always specify the round when
adding, retrieving or sampling responses. If a known expert skips a
round, their ID and the round’s option/category labels are retained with
missing estimates and confidence. If the panels cannot be reconciled,
check the submitted IDs and replace the affected round with
`overwrite = TRUE`.

## Data analysis

Contrary to continuous variables, there is not yet a function for
plotting the raw data. However, we can plot the distribution of the
sampled data.

### Sample data

Data can be sampled using the function
[`cat_sample_data()`](https://crewdecisions.github.io/elicitr/reference/cat_sample_data.md)
(see the variable documentation for the explanation of the sampling
methods). Two sampling methods are available, which sample data from a
Dirichlet distribution using the expert estimates as parameters. When
only one estimate is provided, i.e. 100 % for one category, the method
assigns 100 % to all votes for this category.

- The unweighted method: This method samples data based on the expert
  estimates without accounting for their confidence.

- The weighted method: This method samples data based on the expert
  estimates accounting for their confidence. The confidence is used to
  weight the number of votes assigned to each expert.

Here we sample 100 values for each expert in each option (all options in
topic_1 are sampled). Each expert are basically given 100 votes.

``` r

samp <- cat_sample_data(my_elicitation,
                        method = "unweighted",
                        topic = "topic_1",
                        n_votes = 100, round = 1)
#> ✔ Data sampled successfully using "unweighted" method.
samp
#> # A tibble: 2,400 × 7
#>    id              option category_1 category_2 category_3 category_4 category_5
#>    <chr>           <chr>       <dbl>      <dbl>      <dbl>      <dbl>      <dbl>
#>  1 Derek Maclellan optio…      0.538      0.199    0.00914    0.0167       0.236
#>  2 Derek Maclellan optio…      0.511      0.153    0.0127     0.0747       0.248
#>  3 Derek Maclellan optio…      0.499      0.164    0.0218     0.0226       0.293
#>  4 Derek Maclellan optio…      0.561      0.236    0.0173     0.0283       0.158
#>  5 Derek Maclellan optio…      0.561      0.224    0.0134     0.0107       0.191
#>  6 Derek Maclellan optio…      0.602      0.176    0.0249     0.00346      0.194
#>  7 Derek Maclellan optio…      0.571      0.239    0.0153     0.0239       0.151
#>  8 Derek Maclellan optio…      0.531      0.177    0.0361     0.0265       0.229
#>  9 Derek Maclellan optio…      0.577      0.197    0.00831    0.0281       0.190
#> 10 Derek Maclellan optio…      0.536      0.221    0.0195     0.0160       0.208
#> # ℹ 2,390 more rows
```

Here we sample 100 values for each expert in each option (all options in
topic_1 are sampled). Each expert gets a portion of the total number of
vote based on their self-expressed confidence level.

``` r

samp <- cat_sample_data(my_elicitation,
                        method = "weighted",
                        topic = "topic_1",
                        n_votes = 100, round = 1)
#> ✔ Data sampled successfully using "weighted" method.
samp
#> # A tibble: 2,400 × 7
#>    id              option category_1 category_2 category_3 category_4 category_5
#>    <chr>           <chr>       <dbl>      <dbl>      <dbl>      <dbl>      <dbl>
#>  1 Derek Maclellan optio…      0.519      0.218    0.0267     0.0170       0.220
#>  2 Derek Maclellan optio…      0.665      0.131    0.0310     0.0190       0.154
#>  3 Derek Maclellan optio…      0.621      0.152    0.0236     0.00460      0.199
#>  4 Derek Maclellan optio…      0.518      0.189    0.00792    0.0141       0.271
#>  5 Derek Maclellan optio…      0.575      0.190    0.00243    0.0124       0.220
#>  6 Derek Maclellan optio…      0.628      0.137    0.0222     0.00452      0.208
#>  7 Derek Maclellan optio…      0.530      0.200    0.0145     0.0288       0.227
#>  8 Derek Maclellan optio…      0.552      0.190    0.00653    0.0114       0.240
#>  9 Derek Maclellan optio…      0.577      0.256    0.0215     0.0124       0.133
#> 10 Derek Maclellan optio…      0.582      0.169    0.0171     0.0152       0.217
#> # ℹ 2,390 more rows
```

Data can be sampled using the function
[`cat_sample_data()`](https://crewdecisions.github.io/elicitr/reference/cat_sample_data.md)
(see the variable documentation for the explanation of the sampling
methods). Here we sample 100 values for each expert in each option:

``` r

samp <- cat_sample_data(my_elicitation,
                        method = "unweighted",
                        topic = "topic_1",
                        n_votes = 100, round = 1)
#> ✔ Data sampled successfully using "unweighted" method.
samp
#> # A tibble: 2,400 × 7
#>    id              option category_1 category_2 category_3 category_4 category_5
#>    <chr>           <chr>       <dbl>      <dbl>      <dbl>      <dbl>      <dbl>
#>  1 Derek Maclellan optio…      0.538      0.139     0.0568    0.0133       0.253
#>  2 Derek Maclellan optio…      0.592      0.195     0.0142    0.00687      0.191
#>  3 Derek Maclellan optio…      0.578      0.150     0.0117    0.0413       0.219
#>  4 Derek Maclellan optio…      0.544      0.256     0.0115    0.0210       0.167
#>  5 Derek Maclellan optio…      0.516      0.177     0.0136    0.00434      0.289
#>  6 Derek Maclellan optio…      0.601      0.181     0.0249    0.0258       0.167
#>  7 Derek Maclellan optio…      0.564      0.143     0.0379    0.00130      0.253
#>  8 Derek Maclellan optio…      0.579      0.200     0.0188    0.0488       0.153
#>  9 Derek Maclellan optio…      0.647      0.156     0.0102    0.0181       0.169
#> 10 Derek Maclellan optio…      0.594      0.141     0.0228    0.0761       0.166
#> # ℹ 2,390 more rows
```

Sampled data can be summarised for any option:

``` r

summary(samp, option = "option_1")
#> $option_1
#> # A tibble: 5 × 7
#>   category       Min     Q1 Median  Mean    Q3   Max
#>   <chr>        <dbl>  <dbl>  <dbl> <dbl> <dbl> <dbl>
#> 1 category_1 0.0586  0.182   0.381 0.386 0.578 0.767
#> 2 category_2 0       0.0570  0.117 0.119 0.178 0.311
#> 3 category_3 0.00182 0.0467  0.101 0.129 0.188 0.446
#> 4 category_4 0.00130 0.0475  0.237 0.221 0.316 0.584
#> 5 category_5 0.0168  0.0887  0.146 0.145 0.195 0.328
```

And plotted as violin plot:

``` r

plot(samp)
```

![Violin plot of the sampled data for all
options.](categorical_variables_files/figure-html/plot-all-1.png)

Or as beeswarm plot, which can be adapted as needed:

``` r

plot(samp, type = "beeswarm")
```

![Beeswarm plot of the sampled data for all options. Each point
represents a sampled
value.](categorical_variables_files/figure-html/cat-plot-beeswarm-1.png)

``` r

plot(samp, type = "beeswarm",
     beeswarm_cex = 0.9, beeswarm_corral = "wrap")
```

![Beeswarm plot of the sampled data for all options. Each point
represents a sampled
value.](categorical_variables_files/figure-html/cat-plot-beeswarm-wrap-1.png)

We can also plot the distribution for a specific option:

``` r

plot(samp, option = "option_2")
```

![Violin plot of the sampled data for option
2.](categorical_variables_files/figure-html/plot-option2-1.png)
