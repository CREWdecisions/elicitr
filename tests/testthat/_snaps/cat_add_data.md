# Errors

    Code
      cat_add_data("abc", data_source = topic_1, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Invalid value for `x`:
      x Argument `x` must be a `?elicitr::elic_cat()` object created with `elicitr::cat_start()`.
        `x` should be of class <elic_cat> and not of class <character>.
      i See `elicitr::cat_add_data()`.

---

    Code
      cat_add_data(x, data_source = "test.csv", topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      x File 'test.csv' doesn't exist!
      i See `elicitr::cat_add_data()` for more information.

---

    Code
      cat_add_data(x, data_source = file, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Unsupported file extension:
      x The extension of the provided file is ".txt", supported are ".csv" or ".xlsx".
      i See `elicitr::cat_add_data()`.

---

    Code
      cat_add_data(x, data_source = topic_1, topic = 1, round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Invalid value for `topic`:
      x Argument `topic` must be <character> not <numeric>.
      i See `elicitr::cat_start()`.

---

    Code
      cat_add_data(x, data_source = topic_1, topic = c("topic_1", "topic_2"), round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Incorrect value for `topic`:
      x Argument `topic` must have length 1 not 2.
      i See `elicitr::cat_add_data()`.

---

    Code
      cat_add_data(x, data_source = topic_1, topic = "topic_3", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Invalid value for `topic`:
      x "topic_3" not present in the <elic_cat> object.
      i Available topics: "topic_1" and "topic_2".
        See `elicitr::cat_add_data()` for more information.

---

    Code
      cat_add_data(x, data_source = topic_1[, 1:4], topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Unexpected number of columns:
      x The imported dataset has 4 columns but 5 are expected.
        The columns in the data should be:
      (1) the expert names, (2) the options, (3) the categories, (4) the confidence and (5) the estimates. If you prefer to not use confidence levels, please provide a confidence column with confidence set to 100 for all experts.
      i See Data format in `elicitr::cat_add_data()`.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Unexpected column type:
      x The column "confidence" is not of type "numeric" or "integer" but of type "character".
      i See Data format in `elicitr::cat_add_data()`.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Unexpected column types:
      x The columns "option" and "category" are not of type "character" but of type "factor". avoid using expert names, options or categories containing numbers only.
      i See Data format in `elicitr::cat_add_data()`.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! The number of experts is wrong.
      x There are 7 experts in the dataset but the metadata expects no more than 6.
      i Check raw data or modify the <elic_cat> object by setting the number of experts to 7 in `elicitr::cat_start()` and load the data again.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! The column with the name of the categories contains unexpected values:
      x The value "category_6" is not included in the metadata.
      i Check raw data or modify the <elic_cat> object by setting the `category_6`, `category_2`, `category_3`, `category_4`, `category_5`, and `category_1` argument to include "category_6" in `elicitr::cat_start()` and load the data again.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! The column with the name of the categories contains unexpected values:
      x The values "category_6" and "category_7" are not included in the metadata.
      i Check raw data or modify the <elic_cat> object by setting the `category_6`, `category_7`, `category_3`, `category_4`, `category_5`, `category_1`, and `category_2` argument to include "category_6" and "category_7" in `elicitr::cat_start()` and load the data again.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! The column with the name of the options contains unexpected values:
      x The value "option_5" is not included in the metadata.
      i Check raw data or modify the <elic_cat> object by setting the `option_5`, `option_2`, `option_3`, `option_4`, and `option_1` argument to include "option_5" in `elicitr::cat_start()` and load the data again.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! The column with the name of the options contains unexpected values:
      x The values "option_5" and "option_6" are not included in the metadata.
      i Check raw data or modify the <elic_cat> object by setting the `option_5`, `option_6`, `option_3`, `option_4`, `option_1`, and `option_2` argument to include "option_5" and "option_6" in `elicitr::cat_start()` and load the data again.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Malformatted dataset:
      x The column containing the expert names is not formatted as expected.
      i See Data format in `elicitr::cat_add_data()`.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Malformatted dataset:
      x The column containing the categories is not formatted as expected.
      i See Data format in `elicitr::cat_add_data()`.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Malformatted dataset:
      x The column containing the options is not formatted as expected.
      i See Data format in `elicitr::cat_add_data()`.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Malformatted dataset:
      x The column containing the confidence values is not formatted as expected.
      i See Data format in `elicitr::cat_add_data()`.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Invalid value for `estimate`:
      x Estimates of one expert and one option don't sum to 1 or 100.
      * Check id "5ac97e0" for option "option_1": sum 1.42

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Invalid value for `estimate`:
      x Estimates of one/some experts for one/some options don't sum to 1 or 100.
      * Check id "5ac97e0" for option "option_1": sum 1.42
      * Check id "5ac97e0" for option "option_4": sum 1.59
      * Check id "3d32ab9" for option "option_4": sum 1.99

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Invalid estimates
      x Estimates must be nonnegative probabilities or percentages.
      i See `elicitr::cat_add_data()` for more information.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Invalid estimates
      x Estimates must be nonnegative probabilities or percentages.
      i See `elicitr::cat_add_data()` for more information.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Invalid estimates
      x Estimates must be nonnegative probabilities or percentages.
      i See `elicitr::cat_add_data()` for more information.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Invalid confidence values
      x Confidence must be greater than 50 and at most 100.
      i See `elicitr::cat_add_data()` for more information.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Data is empty.
      x Please add data
      i To test whether the data is correctly formed, add a test response.

---

    Code
      cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Unexpected number of columns:
      x The imported dataset has 4 columns but 5 are expected.
        The columns in the data should be:
      (1) the expert names, (2) the options, (3) the categories, (4) the confidence and (5) the estimates. If you prefer to not use confidence levels, please provide a confidence column with confidence set to 100 for all experts.
      i See Data format in `elicitr::cat_add_data()`.

---

    Code
      cat_add_data(x, topic_1, topic = "topic_1")
    Condition
      Error in `cat_add_data()`:
      ! Incorrect value for `round`:
      x Argument `round` must be specified as 1 or 2.
      i See `elicitr::cat_add_data()`.

---

    Code
      cat_add_data(x, topic_1, topic = "topic_1", round = "1")
    Condition
      Error in `cat_add_data()`:
      ! Incorrect value for `round`:
      x Argument `round` can only be equal to 1 (for "Round 1") or to 2 (for "Round 2").
      i See `elicitr::cat_add_data()`.

---

    Code
      cat_add_data(x, topic_2, topic = "topic_2", round = 2)
    Condition
      Error in `cat_add_data()`:
      ! "Round 1" is empty.
      x Wrong value provided for `round`.
        Data can only be loaded in "Round 2" after data was loaded in "Round 1".
      i See `elicitr::cat_add_data()` for more information.

---

    Code
      cat_add_data(x, topic_1, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Data for "Round 1" already present:
      x Set `overwrite = TRUE` if you want to overwrite them.
      i See `elicitr::cat_add_data()` for more information.

---

    Code
      cat_add_data(x, topic_1, topic = "topic_1", round = 2, anonymise = FALSE)
    Message
      i Estimates sum to 1. Rescaling to 100.
    Condition
      Error:
      ! Rounds loaded previously with `anonymise = TRUE`. Use the same setting for this round.
      x Reload the data for using `elicitr::cat_add_data()` with `anonymise = TRUE`.
      i See `elicitr::eval()`

# Accepts all estimates summing to 100

    Code
      out <- cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Message
      v Data added to Topic "topic_1", Round 1 from "data.frame"

# Accepts some estimates summing to 1 and some to 100

    Code
      out <- cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Message
      i Estimates sum to 100 for some experts/options, and to 1 for others. Rescaling the 1-sums to 100.
      v Data added to Topic "topic_1", Round 1 from "data.frame"

# Accepts all estimates summing to 1

    Code
      out <- cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Message
      i Estimates sum to 1. Rescaling to 100.
      v Data added to Topic "topic_1", Round 1 from "data.frame"

# NA accepted only if full option is NA

    Code
      cat_add_data(x, data_source = z, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Malformatted dataset:
      x The column containing the confidence values is not formatted as expected.
      i See Data format in `elicitr::cat_add_data()`.

---

    Code
      cat_add_data(x, data_source = z, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Invalid raw data:
      x Expert 5ac97e0 gave estimates for only part of an option.
      i Check raw data. See `elicitr::cat_add_data()` for more information.

---

    Code
      cat_add_data(x, data_source = z, topic = "topic_1", round = 1)
    Condition
      Error in `cat_add_data()`:
      ! Malformatted dataset:
      x The column containing the confidence values is not formatted as expected.
      i See Data format in `elicitr::cat_add_data()`.

---

    Code
      cat_add_data(x, data_source = z, topic = "topic_1", round = 1)
    Message
      i Estimates sum to 1. Rescaling to 100.
    Condition
      Error in `cat_add_data()`:
      ! Invalid value for `confidence` or `estimate`:
      x Expert "5ac97e0" reported NA values for only part of an estimation.
      i Check raw data. See `elicitr::cat_add_data()` for more information.

---

    Code
      cat_add_data(x, data_source = z, topic = "topic_1", round = 1)
    Message
      i Estimates sum to 1. Rescaling to 100.
    Condition
      Error in `cat_add_data()`:
      ! Invalid value for `confidence` or `estimate`:
      x Expert "5ac97e0" reported NA values for only part of an estimation.
      i Check raw data. See `elicitr::cat_add_data()` for more information.

---

    Code
      out <- cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Message
      i Estimates sum to 1. Rescaling to 100.
      v Data added to Topic "topic_1", Round 1 from "data.frame"

---

    Code
      out <- cat_add_data(x, data_source = y, topic = "topic_1", round = 1)
    Message
      i Estimates sum to 1. Rescaling to 100.
      v Data added to Topic "topic_1", Round 1 from "data.frame"

# Info

    Code
      out <- cat_add_data(x, data_source = topic_1, topic = "topic_1", round = 1)
    Message
      i Estimates sum to 1. Rescaling to 100.
      v Data added to Topic "topic_1", Round 1 from "data.frame"

---

    Code
      out <- cat_add_data(x, data_source = topic_1, topic = "topic_1", round = 1,
        anonymise = FALSE)
    Message
      i Estimates sum to 1. Rescaling to 100.
      v Data added to Topic "topic_1", Round 1 from "data.frame"

---

    Code
      out <- cat_add_data(x, data_source = files[[1]], topic = "topic_1", round = 1)
    Message
      i Estimates sum to 1. Rescaling to 100.
      v Data added to Topic "topic_1", Round 1 from "csv file"

---

    Code
      out <- cat_add_data(x, data_source = files[[1]], topic = "topic_1", round = 1,
      anonymise = FALSE)
    Message
      i Estimates sum to 1. Rescaling to 100.
      v Data added to Topic "topic_1", Round 1 from "csv file"

---

    Code
      out <- cat_add_data(x, data_source = file, topic = "topic_1", round = 1)
    Message
      i Estimates sum to 1. Rescaling to 100.
      v Data added to Topic "topic_1", Round 1 from "xlsx file"

---

    Code
      out <- cat_add_data(x, data_source = file, topic = "topic_1", round = 1,
        anonymise = FALSE)
    Message
      i Estimates sum to 1. Rescaling to 100.
      v Data added to Topic "topic_1", Round 1 from "xlsx file"

---

    Code
      out <- googlesheets4::with_gs4_quiet(cat_add_data(x, data_source = gs, topic = "topic_1",
        round = 1))
    Message
      i Estimates sum to 1. Rescaling to 100.
      v Data added to Topic "topic_1", Round 1 from "Google Sheets"

---

    Code
      out <- cat_add_data(x, data_source = gs, topic = "topic_1", round = 1,
        anonymise = FALSE)
    Message
      i Estimates sum to 1. Rescaling to 100.
      v Data added to Topic "topic_1", Round 1 from "Google Sheets"

# Get and overwrite data for one round and topic

    Code
      out <- cat_add_data(x, y, topic = "topic_1", round = 2)
    Message
      i Estimates sum to 1. Rescaling to 100.
      v Data added to Topic "topic_1", Round 2 from "data.frame"

---

    Code
      cat_add_data(out, y, topic = "topic_1", round = 2)
    Condition
      Error in `cat_add_data()`:
      ! Data for "Round 2" already present:
      x Set `overwrite = TRUE` if you want to overwrite them.
      i See `elicitr::cat_add_data()` for more information.

---

    Code
      cat_add_data(out, y, topic = "topic_1", round = 1, overwrite = TRUE, anonymise = FALSE)
    Message
      i Estimates sum to 1. Rescaling to 100.
    Condition
      Error:
      ! Rounds loaded previously with `anonymise = TRUE`. Use the same setting for this round.
      x Reload the data for using `elicitr::cat_add_data()` with `anonymise = TRUE`.
      i See `elicitr::eval()`

# Missing experts in both rounds

    Code
      out <- cat_add_data(x, z, topic = "topic_1", round = 2, anonymise = FALSE,
        verbose = FALSE)
    Condition
      Warning:
      The dataset in "Round 2" has 1 <id> not present in "Round 1". <id> added to "Round 1" with "NA" values but could be a typo in the raw data.
      i Check raw data and if you want to update the dataset in "Round 2" use `elicitr::cat_add_data()` with `overwrite = TRUE`.

---

    Code
      out <- cat_add_data(x, z, topic = "topic_1", round = 2, anonymise = FALSE,
        verbose = FALSE)
    Condition
      Warning:
      The dataset in "Round 2" has 1 <id> not present in "Round 1". <id> added to "Round 1" with "NA" values but could be a typo in the raw data.
      i Check raw data and if you want to update the dataset in "Round 2" use `elicitr::cat_add_data()` with `overwrite = TRUE`.

---

    Code
      cat_add_data(x, z, topic = "topic_1", round = 2, anonymise = FALSE)
    Message
      i Estimates sum to 1. Rescaling to 100.
    Condition
      Error in `cat_add_data()`:
      ! Impossible to combine "Round 1" and "Round 2" datasets:
      x "Round 2" has 3 <id> not present in "Round 1".
        This brings the total number of expert to 7 while `experts` was set to 6 in `elicitr::cat_start()`.
      i Check raw data. Either modify the metadata using `elicitr::cat_start()` with `experts` = 7 and reupload the data for both rounds, or modify the dataset manually and upload it again with `elicitr::cat_add_data()`.

# Typos and ambiguous matches

    Code
      out <- cat_add_data(x, y, topic = "topic_1", round = 2, anonymise = FALSE,
        verbose = FALSE)
    Condition
      Warning:
      ! Dataset for "Round 2" has 1 <id> not present in "Round 1". This is considered a typo by expert "Derek Maclellan" in "Round 2" and the <id> has been replaced.
      i Check the expert IDs in the raw data.

---

    Code
      out <- cat_add_data(out, y, topic = "topic_1", round = 1, anonymise = FALSE,
        overwrite = TRUE, verbose = FALSE)
    Condition
      Warning:
      ! Dataset for "Round 1" has 1 <id> not present in "Round 2". This is considered a typo by expert "Derek Maclellan" in "Round 1" and the <id> has been replaced.
      i Check the expert IDs in the raw data.

---

    Code
      cat_add_data(x, y[1:100, ], topic = "topic_1", round = 2, anonymise = FALSE)
    Message
      i Estimates sum to 1. Rescaling to 100.
    Condition
      Error in `cat_add_data()`:
      ! Automatic match between the dataset in "Round 1" and "Round 2" is not possible:
      x "Round 2" has 1 <id> not present in "Round 1" and 1 entries with NAs.
        The <id> not present in "Round 1" is "Derek Maclelan".
      i Check raw data. See `elicitr::cat_add_data()` for more information.

---

    Code
      cat_add_data(x, y, topic = "topic_1", round = 2, anonymise = FALSE)
    Message
      i Estimates sum to 1. Rescaling to 100.
    Condition
      Error in `cat_add_data()`:
      ! Automatic match between the dataset in "Round 1" and "Round 2" is not possible:
      x "Round 2" has 2 <id> not present in "Round 1" and 0 entries with NAs.
        The <id> not present in "Round 1" are "Derek Maclelan" and "Christopher Feli".
      i Check raw data. See `elicitr::cat_add_data()` for more information.

