# Errors

    Code
      cat_sample_data("abc", method = "unweighted", topic = "topic_1", round = 1)
    Condition
      Error in `cat_sample_data()`:
      ! Invalid value for `x`:
      x Argument `x` must be a `?elicitr::elic_cat()` object created with `elicitr::cat_start()` and with data added with `elicitr::cat_add_data()`.
        `x` should be of class <elic_cat> and not of class <character>.
      i See `elicitr::cat_sample_data()`.

---

    Code
      cat_sample_data(x, method = "unweighted", topic = "topic_1", round = 1)
    Condition
      Error in `cat_get_data()`:
      ! Invalid value for `x`:
      x Argument `x` must be a `?elicitr::elic_cat()` object created with `elicitr::cat_start()` and with data added with `elicitr::cat_add_data()`.
      i See `elicitr::cat_get_data()`.

---

    Code
      cat_sample_data(x, method = "unweighted", topic = "topic_2", round = 1)
    Condition
      Error in `cat_get_data()`:
      ! Invalid value for `x`:
      x Argument `x` must be a `?elicitr::elic_cat()` object created with `elicitr::cat_start()` and with data added with `elicitr::cat_add_data()`.
      i See `elicitr::cat_get_data()`.

---

    Code
      cat_sample_data(x, method = "unweighted", topic = "topic_3", round = 1)
    Condition
      Error in `cat_get_data()`:
      ! Invalid value for `x`:
      x Argument `x` must be a `?elicitr::elic_cat()` object created with `elicitr::cat_start()` and with data added with `elicitr::cat_add_data()`.
      i See `elicitr::cat_get_data()`.

---

    Code
      cat_sample_data(obj, method = c("unweighted", "weighted"), topic = "topic_1",
      round = 1)
    Condition
      Error in `cat_sample_data()`:
      ! Incorrect value for `method`:
      x Argument `method` must have length 1 not 2.
      i See `elicitr::cat_sample_data()`.

---

    Code
      cat_sample_data(obj, method = "new_method", topic = "topic_1", round = 1)
    Condition
      Error in `cat_sample_data()`:
      ! Invalid value for `method`:
      x The method "new_method" is not available for categorical data.
      i See Methods in `elicitr::cat_sample_data()`.

---

    Code
      cat_sample_data(obj, method = "unweighted", topic = "topic_1", round = 1,
        n_votes = -1)
    Condition
      Error in `cat_sample_data()`:
      ! Invalid value for `n_votes`:
      x Argument `n_votes` must be a single positive integer.
      See `elicitr::cat_sample_data()`.

---

    Code
      cat_sample_data(obj, method = "unweighted", topic = "topic_1", round = 1,
        n_votes = c(1, 2, 4, 5, 3, 6))
    Condition
      Error in `cat_sample_data()`:
      ! Invalid value for `n_votes`:
      x Argument `n_votes` must be a single positive integer.
      See `elicitr::cat_sample_data()`.

---

    Code
      cat_sample_data(obj, method = "unweighted", topic = "topic_1", round = 1,
        n_votes = NA)
    Condition
      Error in `cat_sample_data()`:
      ! Invalid value for `n_votes`:
      x Argument `n_votes` must be a single positive integer.
      See `elicitr::cat_sample_data()`.

---

    Code
      cat_sample_data(x, method = "weighted", topic = "topic_1")
    Condition
      Error in `cat_get_data()`:
      ! Incorrect value for `round`:
      x Argument `round` must be specified as 1 or 2.
      i See `elicitr::cat_get_data()`.

---

    Code
      cat_sample_data(x, method = "weighted", topic = "topic_1", round = NA)
    Condition
      Error in `cat_get_data()`:
      ! Incorrect value for `round`:
      x Argument `round` can only be equal to 1 (for "Round 1") or to 2 (for "Round 2").
      i See `elicitr::cat_get_data()`.

---

    Code
      cat_sample_data(x, method = "weighted", topic = "topic_1", round = "1")
    Condition
      Error in `cat_get_data()`:
      ! Incorrect value for `round`:
      x Argument `round` can only be equal to 1 (for "Round 1") or to 2 (for "Round 2").
      i See `elicitr::cat_get_data()`.

# Info

    Code
      out <- cat_sample_data(obj, method = "unweighted", topic = "topic_1", round = 1,
        option = c("option_1", "option_2"), n_votes = 50)
    Message
      v Data sampled successfully using "unweighted" method.

---

    Code
      out <- cat_sample_data(obj, method = "weighted", topic = "topic_1", round = 1)
    Message
      v Data sampled successfully using "weighted" method.

