test_that("Errors", {
  obj <- create_cat_obj()

  # When x is not an elic_cat object
  expect_snapshot(cat_sample_data("abc",
                                  method = "unweighted",
                                  topic = "topic_1",
                                  round = 1),
                  error = TRUE)

  # When x is an empty elic_cat object (topic 1)
  x <- cat_start(topics = c("topic_1",
                            "topic_2",
                            "topic_3"),
                 options = c("option_1",
                             "option_2",
                             "option_3",
                             "option_4"),
                 categories = c("category_1",
                                "category_2",
                                "category_3",
                                "category_4",
                                "category_5"),
                 experts = 6,
                 verbose = FALSE)
  expect_snapshot(cat_sample_data(x,
                                  method = "unweighted",
                                  topic = "topic_1",
                                  round = 1),
                  error = TRUE)

  # When x is not an empty elic_cat object (topic 2)
  x <- cat_add_data(x, data_source = topic_1,
                    topic = "topic_1", round = 1, verbose = FALSE)
  expect_snapshot(cat_sample_data(x,
                                  method = "unweighted",
                                  topic = "topic_2",
                                  round = 1),
                  error = TRUE)

  # When x is not an empty elic_cat object (topic 3)
  x <- cat_add_data(x, data_source = topic_2,
                    topic = "topic_2", round = 1, verbose = FALSE)
  expect_snapshot(cat_sample_data(x,
                                  method = "unweighted",
                                  topic = "topic_3",
                                  round = 1),
                  error = TRUE)

  # When method is given as character vector of length > 1
  expect_snapshot(cat_sample_data(obj,
                                  method = c("unweighted", "weighted"),
                                  topic = "topic_1",
                                  round = 1),
                  error = TRUE)

  # When method is not a available
  expect_snapshot(cat_sample_data(obj,
                                  method = "new_method",
                                  topic = "topic_1",
                                  round = 1),
                  error = TRUE)

  # n_votes is negative
  expect_snapshot(cat_sample_data(obj,
                                  method = "unweighted",
                                  topic = "topic_1",
                                  round = 1,
                                  n_votes = -1),
                  error = TRUE)

  # n_votes is longer than 1
  expect_snapshot(cat_sample_data(obj,
                                  method = "unweighted",
                                  topic = "topic_1",
                                  round = 1,
                                  n_votes = c(1, 2, 4, 5, 3, 6)),
                  error = TRUE)

  # n_votes is NA
  expect_snapshot(cat_sample_data(obj,
                                  method = "unweighted",
                                  topic = "topic_1",
                                  round = 1,
                                  n_votes = NA),
                  error = TRUE)

  # round forgotten or not acceptable
  expect_snapshot(cat_sample_data(x,
                                  method = "weighted",
                                  topic = "topic_1"),
                  error = TRUE)
  expect_snapshot(cat_sample_data(x,
                                  method = "weighted",
                                  topic = "topic_1",
                                  round = NA),
                  error = TRUE)
  expect_snapshot(cat_sample_data(x,
                                  method = "weighted",
                                  topic = "topic_1",
                                  round = "1"),
                  error = TRUE)
})

test_that("Info", {
  obj <- create_cat_obj()

  # unweighted method
  expect_snapshot(out <- cat_sample_data(obj,
                                         method = "unweighted",
                                         topic = "topic_1", round = 1,
                                         option = c("option_1", "option_2"),
                                         n_votes = 50))
  expect_s3_class(out, class = "cat_sample")
  expect_identical(attr(out, "topic"), "topic_1")
  expect_identical(nrow(out), as.integer(obj[["experts"]] * 2 * 50))

  # weighted method
  expect_snapshot(out <- cat_sample_data(obj,
                                         method = "weighted",
                                         topic = "topic_1", round = 1))
  expect_s3_class(out, class = "cat_sample")
  expect_identical(attr(out, "topic"), "topic_1")
  res <- as.integer(obj[["experts"]] * length(obj[["options"]]) * 100)
  expect_identical(nrow(out), res)
})

test_that("output all", {
  obj <- create_cat_obj()

  # unweighted method
  out <- cat_sample_data(obj,
                         method = "unweighted",
                         topic = "topic_1",
                         round = 1,
                         verbose = FALSE)
  expect_named(out, c("id", "option", "category_1", "category_2",
                      "category_3", "category_4", "category_5"))
  expect_true(all(unique(out[["option"]]) == c("option_1", "option_2",
                                               "option_3", "option_4")))
  expect_false(any(out[["category_1"]] == 1))
  expect_false(any(out[["category_2"]] == 1))
  expect_false(any(out[["category_3"]] == 1))
  expect_false(any(out[["category_4"]] == 1))
  expect_false(any(out[["category_5"]] == 1))
  expect_false(anyNA(out[["category_1"]]))
  expect_false(anyNA(out[["category_2"]]))
  expect_false(anyNA(out[["category_3"]]))
  expect_false(anyNA(out[["category_4"]]))
  expect_false(anyNA(out[["category_5"]]))
  expect_identical(nrow(out), 2400L)
  experts <- unique(obj[["data"]][["topic_1"]][["round_1"]][["id"]])
  expect_identical(as.double(table(factor(out[["id"]],
                                          levels = experts))),
                   as.double(rep(400L, 6)))

  # weighted method
  out <- cat_sample_data(obj,
                         method = "weighted",
                         topic = "topic_1",
                         round = 1,
                         verbose = FALSE)
  expect_named(out, c("id", "option", "category_1", "category_2",
                      "category_3", "category_4", "category_5"))
  expect_true(all(unique(out[["option"]]) == c("option_1", "option_2",
                                               "option_3", "option_4")))
  expect_false(any(out[["category_1"]] == 1))
  expect_false(any(out[["category_2"]] == 1))
  expect_false(any(out[["category_3"]] == 1))
  expect_false(any(out[["category_4"]] == 1))
  expect_false(any(out[["category_5"]] == 1))
  expect_false(anyNA(out[["category_1"]]))
  expect_false(anyNA(out[["category_2"]]))
  expect_false(anyNA(out[["category_3"]]))
  expect_false(anyNA(out[["category_4"]]))
  expect_false(anyNA(out[["category_5"]]))
  expect_identical(nrow(out), 2400L)
  experts <- unique(obj[["data"]][["topic_1"]][["round_1"]][["id"]])
  n_samp_expected <- NULL
  n_samp_actual <- NULL
  for (i in unique(out[["option"]])) {
    # Determine n sample of each expert
    conf <- get_conf(obj[["data"]][["topic_1"]][["round_1"]], i, experts)
    n_samp <- get_boostrap_n_sample(experts,
                                    n_votes = 100,
                                    weights = conf,
                                    elic_type = "weighted")
    n_samp_expected <- c(n_samp_expected, n_samp)
    option_i <- which(out[["option"]] == i)
    n_samp_actual <- c(n_samp_actual,
                       as.double(table(factor(out[["id"]][option_i],
                                              levels = experts))))
  }
  expect_identical(n_samp_actual,
                   n_samp_expected)
})

test_that("output 1 option", {
  obj <- create_cat_obj()

  # unweighted method
  out <- cat_sample_data(obj,
                         method = "unweighted",
                         topic = "topic_1",
                         round = 1,
                         option = "option_1",
                         verbose = FALSE)
  expect_named(out, c("id", "option", "category_1", "category_2",
                      "category_3", "category_4", "category_5"))
  expect_identical(unique(out[["option"]]), "option_1")
  expect_false(any(out[["category_1"]] == 1))
  expect_false(any(out[["category_2"]] == 1))
  expect_false(any(out[["category_3"]] == 1))
  expect_false(any(out[["category_4"]] == 1))
  expect_false(any(out[["category_5"]] == 1))
  expect_false(anyNA(out[["category_1"]]))
  expect_false(anyNA(out[["category_2"]]))
  expect_false(anyNA(out[["category_3"]]))
  expect_false(anyNA(out[["category_4"]]))
  expect_false(anyNA(out[["category_5"]]))
  expect_identical(nrow(out), 600L)
  experts <- unique(obj[["data"]][["topic_1"]][["round_1"]][["id"]])
  expect_identical(as.double(table(factor(out[["id"]],
                                          levels = experts))),
                   as.double(rep(100L, 6)))

  # weighted method
  out <- cat_sample_data(obj,
                         method = "weighted",
                         topic = "topic_1",
                         round = 1,
                         option = "option_1",
                         verbose = FALSE)
  expect_named(out, c("id", "option", "category_1", "category_2",
                      "category_3", "category_4", "category_5"))
  expect_identical(unique(out[["option"]]), "option_1")
  expect_false(any(out[["category_1"]] == 1))
  expect_false(any(out[["category_2"]] == 1))
  expect_false(any(out[["category_3"]] == 1))
  expect_false(any(out[["category_4"]] == 1))
  expect_false(any(out[["category_5"]] == 1))
  expect_false(anyNA(out[["category_1"]]))
  expect_false(anyNA(out[["category_2"]]))
  expect_false(anyNA(out[["category_3"]]))
  expect_false(anyNA(out[["category_4"]]))
  expect_false(anyNA(out[["category_5"]]))
  expect_identical(nrow(out), 600L)
  experts <- unique(obj[["data"]][["topic_1"]][["round_1"]][["id"]])
  n_samp_expected <- NULL
  n_samp_actual <- NULL
  for (i in unique(out[["option"]])) {
    # Determine n sample of each expert
    conf <- get_conf(obj[["data"]][["topic_1"]][["round_1"]], i, experts)
    n_samp <- get_boostrap_n_sample(experts,
                                    n_votes = 100,
                                    weights = conf,
                                    elic_type = "weighted")
    n_samp_expected <- c(n_samp_expected, n_samp)
    option_i <- which(out[["option"]] == i)
    n_samp_actual <- c(n_samp_actual,
                       as.double(table(factor(out[["id"]][option_i],
                                              levels = experts))))
  }
  expect_identical(n_samp_actual,
                   n_samp_expected)
})

test_that("output multiple options", {
  obj <- create_cat_obj()

  # unweighted method
  out <- cat_sample_data(obj,
                         method = "unweighted",
                         topic = "topic_1",
                         round = 1,
                         option = c("option_1", "option_2"),
                         verbose = FALSE)
  expect_named(out, c("id", "option", "category_1", "category_2",
                      "category_3", "category_4", "category_5"))
  expect_true(all(unique(out[["option"]]) == c("option_1", "option_2")))
  expect_false(any(out[["category_1"]] == 1))
  expect_false(any(out[["category_2"]] == 1))
  expect_false(any(out[["category_3"]] == 1))
  expect_false(any(out[["category_4"]] == 1))
  expect_false(any(out[["category_5"]] == 1))
  expect_false(anyNA(out[["category_1"]]))
  expect_false(anyNA(out[["category_2"]]))
  expect_false(anyNA(out[["category_3"]]))
  expect_false(anyNA(out[["category_4"]]))
  expect_false(anyNA(out[["category_5"]]))
  expect_identical(nrow(out), 1200L)
  experts <- unique(obj[["data"]][["topic_1"]][["round_1"]][["id"]])
  expect_identical(as.double(table(factor(out[["id"]],
                                          levels = experts))),
                   as.double(rep(200L, 6)))

  # weighted method
  out <- cat_sample_data(obj,
                         method = "weighted",
                         topic = "topic_1",
                         round = 1,
                         option = c("option_1", "option_2"),
                         verbose = FALSE)
  expect_named(out, c("id", "option", "category_1", "category_2",
                      "category_3", "category_4", "category_5"))
  expect_true(all(unique(out[["option"]]) == c("option_1", "option_2")))
  expect_false(any(out[["category_1"]] == 1))
  expect_false(any(out[["category_2"]] == 1))
  expect_false(any(out[["category_3"]] == 1))
  expect_false(any(out[["category_4"]] == 1))
  expect_false(any(out[["category_5"]] == 1))
  expect_false(anyNA(out[["category_1"]]))
  expect_false(anyNA(out[["category_2"]]))
  expect_false(anyNA(out[["category_3"]]))
  expect_false(anyNA(out[["category_4"]]))
  expect_false(anyNA(out[["category_5"]]))
  expect_identical(nrow(out), 1200L)
  experts <- unique(obj[["data"]][["topic_1"]][["round_1"]][["id"]])
  n_samp_expected <- NULL
  n_samp_actual <- NULL
  for (i in unique(out[["option"]])) {
    # Determine n sample of each expert
    conf <- get_conf(obj[["data"]][["topic_1"]][["round_1"]], i, experts)
    n_samp <- get_boostrap_n_sample(experts,
                                    n_votes = 100,
                                    weights = conf,
                                    elic_type = "weighted")
    n_samp_expected <- c(n_samp_expected, n_samp)
    option_i <- which(out[["option"]] == i)
    n_samp_actual <- c(n_samp_actual,
                       as.double(table(factor(out[["id"]][option_i],
                                              levels = experts))))
  }
  expect_identical(n_samp_actual,
                   n_samp_expected)
})

test_that("Accepts 1vs0 estimates", {
  obj <- create_cat_obj()

  #One expert with estimate of 100 for one category for one option
  obj[["data"]][["topic_1"]][["round_1"]][["estimate"]][1] <- 1
  obj[["data"]][["topic_1"]][["round_1"]][["estimate"]][2:5] <- 0

  # unweighted method
  out <- cat_sample_data(obj,
                         method = "unweighted",
                         topic = "topic_1",
                         round = 1,
                         verbose = FALSE)
  option1_expert1 <- which(out[["option"]] == "option_1" &
                             out[["id"]] == unique(out[["id"]])[1])
  option1_expert26 <- which(out[["option"]] == "option_1" &
                              out[["id"]] %in% unique(out[["id"]])[-1])
  option1 <- which(out[["option"]] == "option_1")
  expect_named(out, c("id", "option", "category_1", "category_2",
                      "category_3", "category_4", "category_5"))
  expect_true(all(unique(out[["option"]]) == c("option_1", "option_2",
                                               "option_3", "option_4")))
  expect_true(all(out[["category_1"]][option1_expert1] == 1))
  expect_true(all(out[["category_2"]][option1_expert1] == 0))
  expect_true(all(out[["category_3"]][option1_expert1] == 0))
  expect_true(all(out[["category_4"]][option1_expert1] == 0))
  expect_true(all(out[["category_5"]][option1_expert1] == 0))
  expect_false(any(out[["category_1"]][option1_expert26] == 1))
  expect_false(any(out[["category_2"]][option1_expert26] == 1))
  expect_false(any(out[["category_3"]][option1_expert26] == 1))
  expect_false(any(out[["category_4"]][option1_expert26] == 1))
  expect_false(any(out[["category_5"]][option1_expert26] == 1))
  expect_false(anyNA(out[["category_1"]][option1_expert26]))
  expect_false(anyNA(out[["category_2"]][option1_expert26]))
  expect_false(anyNA(out[["category_3"]][option1_expert26]))
  expect_false(anyNA(out[["category_4"]][option1_expert26]))
  expect_false(anyNA(out[["category_5"]][option1_expert26]))
  experts <- unique(obj[["data"]][["topic_1"]][["round_1"]][["id"]])
  expect_identical(as.double(table(factor(out[["id"]][option1],
                                          levels = experts))),
                   as.double(rep(100L, length(experts))))
  expect_false(any(out[["category_1"]][-option1] == 1))
  expect_false(any(out[["category_2"]][-option1] == 1))
  expect_false(any(out[["category_3"]][-option1] == 1))
  expect_false(any(out[["category_4"]][-option1] == 1))
  expect_false(any(out[["category_5"]][-option1] == 1))
  expect_false(anyNA(out[["category_1"]][-option1]))
  expect_false(anyNA(out[["category_2"]][-option1]))
  expect_false(anyNA(out[["category_3"]][-option1]))
  expect_false(anyNA(out[["category_4"]][-option1]))
  expect_false(anyNA(out[["category_5"]][-option1]))
  expect_identical(nrow(out), 2400L)
  expect_identical(as.double(table(factor(out[["id"]][-option1],
                                          levels = experts))),
                   as.double(rep(300L, length(experts))))

  # weighted method
  out <- cat_sample_data(obj,
                         method = "weighted",
                         topic = "topic_1",
                         round = 1,
                         verbose = FALSE)
  option1_expert1 <- which(out[["option"]] == "option_1" &
                             out[["id"]] == unique(out[["id"]])[1])
  option1_expert26 <- which(out[["option"]] == "option_1" &
                              out[["id"]] %in% unique(out[["id"]])[-1])
  option1 <- which(out[["option"]] == "option_1")
  expect_named(out, c("id", "option", "category_1", "category_2",
                      "category_3", "category_4", "category_5"))
  expect_true(all(unique(out[["option"]]) == c("option_1", "option_2",
                                               "option_3", "option_4")))
  expect_true(all(out[["category_1"]][option1_expert1] == 1))
  expect_true(all(out[["category_2"]][option1_expert1] == 0))
  expect_true(all(out[["category_3"]][option1_expert1] == 0))
  expect_true(all(out[["category_4"]][option1_expert1] == 0))
  expect_true(all(out[["category_5"]][option1_expert1] == 0))
  expect_false(any(out[["category_1"]][option1_expert26] == 1))
  expect_false(any(out[["category_2"]][option1_expert26] == 1))
  expect_false(any(out[["category_3"]][option1_expert26] == 1))
  expect_false(any(out[["category_4"]][option1_expert26] == 1))
  expect_false(any(out[["category_5"]][option1_expert26] == 1))
  expect_false(anyNA(out[["category_1"]][option1_expert26]))
  expect_false(anyNA(out[["category_2"]][option1_expert26]))
  expect_false(anyNA(out[["category_3"]][option1_expert26]))
  expect_false(anyNA(out[["category_4"]][option1_expert26]))
  expect_false(anyNA(out[["category_5"]][option1_expert26]))
  experts <- unique(obj[["data"]][["topic_1"]][["round_1"]][["id"]])
  n_samp_expected <- NULL
  n_samp_actual <- NULL
  for (i in unique(out[["option"]])) {
    # Determine n sample of each expert
    conf <- get_conf(obj[["data"]][["topic_1"]][["round_1"]], i, experts)
    n_samp <- get_boostrap_n_sample(experts,
                                    n_votes = 100,
                                    weights = conf,
                                    elic_type = "weighted")
    n_samp_expected <- c(n_samp_expected, n_samp)
    option_i <- which(out[["option"]] == i)
    n_samp_actual <- c(n_samp_actual,
                       as.double(table(factor(out[["id"]][option_i],
                                              levels = experts))))
  }
  expect_identical(n_samp_actual,
                   n_samp_expected)
  expect_false(any(out[["category_1"]][-option1] == 1))
  expect_false(any(out[["category_2"]][-option1] == 1))
  expect_false(any(out[["category_3"]][-option1] == 1))
  expect_false(any(out[["category_4"]][-option1] == 1))
  expect_false(any(out[["category_5"]][-option1] == 1))
  expect_false(anyNA(out[["category_1"]][-option1]))
  expect_false(anyNA(out[["category_2"]][-option1]))
  expect_false(anyNA(out[["category_3"]][-option1]))
  expect_false(anyNA(out[["category_4"]][-option1]))
  expect_false(anyNA(out[["category_5"]][-option1]))
  expect_identical(nrow(out), 2400L)
  n_samp_expected <- NULL
  n_samp_actual <- NULL
  for (i in unique(out[["option"]])) {
    # Determine n sample of each expert
    conf <- get_conf(obj[["data"]][["topic_1"]][["round_1"]], i, experts)
    n_samp <- get_boostrap_n_sample(experts,
                                    n_votes = 100,
                                    weights = conf,
                                    elic_type = "weighted")
    n_samp_expected <- c(n_samp_expected, n_samp)
    option_i <- which(out[["option"]] == i)
    n_samp_actual <- c(n_samp_actual,
                       as.double(table(factor(out[["id"]][option_i],
                                              levels = experts))))
  }
  expect_identical(n_samp_actual,
                   n_samp_expected)
})

test_that("Accepts NAs from one expert", {
  obj <- create_cat_obj()

  # Modify one expert estimate to have NAs for all categories in option 1
  obj_na <- obj
  obj_na[["data"]][["topic_1"]][["round_1"]][1:5, 4:5] <- NA

  # unweighted method
  out_na <- cat_sample_data(obj_na,
                            method = "unweighted",
                            topic = "topic_1",
                            round = 1,
                            verbose = FALSE)

  option1_expert1 <- which(out_na[["option"]] == "option_1" &
                             out_na[["id"]] == unique(out_na[["id"]])[1])
  option1_expert26 <- which(out_na[["option"]] == "option_1" &
                              out_na[["id"]] %in% unique(out_na[["id"]])[-1])
  option1 <- which(out_na[["option"]] == "option_1")
  expect_named(out_na, c("id", "option", "category_1", "category_2",
                         "category_3", "category_4", "category_5"))
  expect_true(all(unique(out_na[["option"]]) == c("option_1", "option_2",
                                                  "option_3", "option_4")))
  expect_true(all(is.na(out_na[["category_1"]][option1_expert1])))
  expect_true(all(is.na(out_na[["category_2"]][option1_expert1])))
  expect_true(all(is.na(out_na[["category_3"]][option1_expert1])))
  expect_true(all(is.na(out_na[["category_4"]][option1_expert1])))
  expect_true(all(is.na(out_na[["category_5"]][option1_expert1])))
  expect_false(anyNA(out_na[["category_1"]][option1_expert26]))
  expect_false(anyNA(out_na[["category_2"]][option1_expert26]))
  expect_false(anyNA(out_na[["category_3"]][option1_expert26]))
  expect_false(anyNA(out_na[["category_4"]][option1_expert26]))
  expect_false(anyNA(out_na[["category_5"]][option1_expert26]))
  experts <- unique(obj[["data"]][["topic_1"]][["round_1"]][["id"]])
  expect_identical(as.double(table(factor(out_na[["id"]][option1],
                                          levels = experts))),
                   as.double(c(1, rep(100L, length(experts) - 1))))
  expect_false(anyNA(out_na[["category_1"]][-option1]))
  expect_false(anyNA(out_na[["category_2"]][-option1]))
  expect_false(anyNA(out_na[["category_3"]][-option1]))
  expect_false(anyNA(out_na[["category_4"]][-option1]))
  expect_false(anyNA(out_na[["category_5"]][-option1]))
  expect_identical(nrow(out_na), 2301L)
  expect_identical(as.double(table(factor(out_na[["id"]][-option1],
                                          levels = experts))),
                   as.double(rep(300L, length(experts))))

  # weighted method
  out_na <- cat_sample_data(obj_na,
                            method = "weighted",
                            topic = "topic_1",
                            round = 1,
                            verbose = FALSE)
  option1_expert1 <- which(out_na[["option"]] == "option_1" &
                             out_na[["id"]] == unique(out_na[["id"]])[1])
  option1_expert26 <- which(out_na[["option"]] == "option_1" &
                              out_na[["id"]] %in% unique(out_na[["id"]])[-1])
  option1 <- which(out_na[["option"]] == "option_1")
  expect_named(out_na, c("id", "option", "category_1", "category_2",
                         "category_3", "category_4", "category_5"))
  expect_true(all(unique(out_na[["option"]]) == c("option_1", "option_2",
                                                  "option_3", "option_4")))
  expect_true(all(is.na(out_na[["category_1"]][option1_expert1])))
  expect_true(all(is.na(out_na[["category_2"]][option1_expert1])))
  expect_true(all(is.na(out_na[["category_3"]][option1_expert1])))
  expect_true(all(is.na(out_na[["category_4"]][option1_expert1])))
  expect_true(all(is.na(out_na[["category_5"]][option1_expert1])))
  expect_false(anyNA(out_na[["category_1"]][option1_expert26]))
  expect_false(anyNA(out_na[["category_2"]][option1_expert26]))
  expect_false(anyNA(out_na[["category_3"]][option1_expert26]))
  expect_false(anyNA(out_na[["category_4"]][option1_expert26]))
  expect_false(anyNA(out_na[["category_5"]][option1_expert26]))
  experts <- unique(obj[["data"]][["topic_1"]][["round_1"]][["id"]])
  n_samp_expected <- NULL
  n_samp_actual <- NULL
  for (i in unique(out_na[["option"]])) {
    # Determine n sample of each expert
    conf <- get_conf(obj_na[["data"]][["topic_1"]][["round_1"]], i, experts)
    n_samp <- get_boostrap_n_sample(experts,
                                    n_votes = 100,
                                    weights = conf,
                                    elic_type = "weighted")
    n_samp_expected <- c(n_samp_expected, n_samp)
    option_i <- which(out_na[["option"]] == i)
    n_samp_actual <- c(n_samp_actual,
                       as.double(table(factor(out_na[["id"]][option_i],
                                              levels = experts))))
  }
  expect_identical(n_samp_actual,
                   n_samp_expected)
  expect_false(anyNA(out_na[["category_1"]][-option1]))
  expect_false(anyNA(out_na[["category_2"]][-option1]))
  expect_false(anyNA(out_na[["category_3"]][-option1]))
  expect_false(anyNA(out_na[["category_4"]][-option1]))
  expect_false(anyNA(out_na[["category_5"]][-option1]))
  expect_identical(nrow(out_na), 2401L)
  n_samp_expected <- NULL
  n_samp_actual <- NULL
  for (i in unique(out_na[["option"]])) {
    # Determine n sample of each expert
    conf <- get_conf(obj_na[["data"]][["topic_1"]][["round_1"]], i, experts)
    n_samp <- get_boostrap_n_sample(experts,
                                    n_votes = 100,
                                    weights = conf,
                                    elic_type = "weighted")
    n_samp_expected <- c(n_samp_expected, n_samp)
    option_i <- which(out_na[["option"]] == i)
    n_samp_actual <- c(n_samp_actual,
                       as.double(table(factor(out_na[["id"]][option_i],
                                              levels = experts))))
  }
  expect_identical(n_samp_actual,
                   n_samp_expected)
})

test_that("Accepts NAs from all experts for one option", {
  obj <- create_cat_obj()

  # Modify one option to have NAs for all categories and all experts
  obj_na <- obj
  position <- obj_na[["data"]][["topic_1"]][["round_1"]]["option"] == "option_1"
  obj_na[["data"]][["topic_1"]][["round_1"]][position, 4:5] <- NA

  # unweighted method
  out_na <- cat_sample_data(obj_na,
                            method = "unweighted",
                            topic = "topic_1",
                            round = 1,
                            verbose = FALSE)
  option1 <- which(out_na[["option"]] == "option_1")
  expect_named(out_na, c("id", "option", "category_1", "category_2",
                         "category_3", "category_4", "category_5"))
  expect_true(all(unique(out_na[["option"]]) == c("option_1", "option_2",
                                                  "option_3", "option_4")))
  expect_true(all(is.na(out_na[["category_1"]][option1])))
  expect_true(all(is.na(out_na[["category_2"]][option1])))
  expect_true(all(is.na(out_na[["category_3"]][option1])))
  expect_true(all(is.na(out_na[["category_4"]][option1])))
  expect_true(all(is.na(out_na[["category_5"]][option1])))
  expect_length(which(is.na(out_na[["category_1"]])), 6L)
  expect_length(which(is.na(out_na[["category_2"]])), 6L)
  expect_length(which(is.na(out_na[["category_3"]])), 6L)
  expect_length(which(is.na(out_na[["category_4"]])), 6L)
  expect_length(which(is.na(out_na[["category_5"]])), 6L)
  experts <- unique(obj[["data"]][["topic_1"]][["round_1"]][["id"]])
  expect_identical(as.double(table(factor(out_na[["id"]][option1],
                                          levels = experts))),
                   as.double(rep(1L, length(experts))))
  expect_false(anyNA(out_na[["catgeory_1"]][-option1]))
  expect_false(anyNA(out_na[["catgeory_2"]][-option1]))
  expect_false(anyNA(out_na[["catgeory_3"]][-option1]))
  expect_false(anyNA(out_na[["catgeory_4"]][-option1]))
  expect_false(anyNA(out_na[["catgeory_5"]][-option1]))
  expect_identical(nrow(out_na), 1806L)
  expect_identical(as.double(table(factor(out_na[["id"]][-option1],
                                          levels = experts))),
                   as.double(rep(300L, length(experts))))

  # weighted method
  out_na <- cat_sample_data(obj_na,
                            method = "weighted",
                            topic = "topic_1",
                            round = 1,
                            verbose = FALSE)
  option1 <- which(out_na[["option"]] == "option_1")
  expect_named(out_na, c("id", "option", "category_1", "category_2",
                         "category_3", "category_4", "category_5"))
  expect_true(all(unique(out_na[["option"]]) == c("option_1", "option_2",
                                                  "option_3", "option_4")))
  expect_true(all(is.na(out_na[["category_1"]][option1])))
  expect_true(all(is.na(out_na[["category_2"]][option1])))
  expect_true(all(is.na(out_na[["category_3"]][option1])))
  expect_true(all(is.na(out_na[["category_4"]][option1])))
  expect_true(all(is.na(out_na[["category_5"]][option1])))
  expect_length(which(is.na(out_na[["category_1"]])), 6L)
  expect_length(which(is.na(out_na[["category_2"]])), 6L)
  expect_length(which(is.na(out_na[["category_3"]])), 6L)
  expect_length(which(is.na(out_na[["category_4"]])), 6L)
  expect_length(which(is.na(out_na[["category_5"]])), 6L)
  experts <- unique(obj[["data"]][["topic_1"]][["round_1"]][["id"]])
  n_samp_expected <- NULL
  n_samp_actual <- NULL
  for (i in unique(out_na[["option"]])) {
    # Determine n sample of each expert
    conf <- get_conf(obj_na[["data"]][["topic_1"]][["round_1"]], i, experts)
    n_samp <- get_boostrap_n_sample(experts,
                                    n_votes = 100,
                                    weights = conf,
                                    elic_type = "weighted")
    n_samp_expected <- c(n_samp_expected, n_samp)
    option_i <- which(out_na[["option"]] == i)
    n_samp_actual <- c(n_samp_actual,
                       as.double(table(factor(out_na[["id"]][option_i],
                                              levels = experts))))
  }
  expect_identical(n_samp_actual,
                   n_samp_expected)
  expect_false(anyNA(out_na[["catgeory_1"]][-option1]))
  expect_false(anyNA(out_na[["catgeory_2"]][-option1]))
  expect_false(anyNA(out_na[["catgeory_3"]][-option1]))
  expect_false(anyNA(out_na[["catgeory_4"]][-option1]))
  expect_false(anyNA(out_na[["catgeory_5"]][-option1]))
  expect_identical(nrow(out_na), 1806L)
  n_samp_expected <- NULL
  n_samp_actual <- NULL
  for (i in unique(out_na[["option"]])) {
    # Determine n sample of each expert
    conf <- get_conf(obj_na[["data"]][["topic_1"]][["round_1"]], i, experts)
    n_samp <- get_boostrap_n_sample(experts,
                                    n_votes = 100,
                                    weights = conf,
                                    elic_type = "weighted")
    n_samp_expected <- c(n_samp_expected, n_samp)
    option_i <- which(out_na[["option"]] == i)
    n_samp_actual <- c(n_samp_actual,
                       as.double(table(factor(out_na[["id"]][option_i],
                                              levels = experts))))
  }
  expect_identical(n_samp_actual,
                   n_samp_expected)
})

test_that("Sampling the selected round", {
  x <- create_cat_obj()
  y <- topic_1
  y$estimate[1:5] <- c(0, 1, 0, 0, 0)
  x <- cat_add_data(x,
                    y,
                    topic = "topic_1",
                    round = 2,
                    verbose = FALSE)
  out <- cat_sample_data(x,
                         method = "unweighted",
                         topic = "topic_1",
                         round = 2,
                         option = "option_1",
                         verbose = FALSE)
  expect_identical(attr(out, "round"), 2)
  expect_true(all(out$category_2[1:100] == 1))
})

test_that("Confidence and estimates follow expert IDs for each option", {
  obj <- cat_start(categories = c("low", "high"),
                   options = c("one", "two"),
                   topics = "topic_1", experts = 2, verbose = FALSE)
  # The second option has the experts in reverse order
  x <- tibble::tibble(id = rep(c("A", "B", "B", "A"), each = 2),
                      option = rep(c("one", "two"), each = 4),
                      category = rep(c("low", "high"), 4),
                      confidence = rep(c(75, 75, 100, 50), each = 2),
                      estimate = c(100, 0, 0, 100, 100, 0, 0, 100))
  obj[["data"]][["topic_1"]][["round_1"]] <- x
  out <- cat_sample_data(obj,
                         method = "weighted",
                         topic = "topic_1",
                         round = 1,
                         n_votes = 15,
                         verbose = FALSE)
  y <- out[out$option == "two", ]
  expect_identical(y$id, rep(c("A", "B"), c(10, 20)))
  expect_true(all(y$high[y$id == "A"] == 1))
  expect_true(all(y$low[y$id == "B"] == 1))
})
