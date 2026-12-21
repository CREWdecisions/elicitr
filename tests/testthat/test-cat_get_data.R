test_that("Errors", {
  obj <- create_cat_obj()

  # When x is not an elic_cat object
  expect_snapshot(cat_get_data("abc", topic = "topic_1", round = 1),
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
  expect_snapshot(cat_get_data(x,
                               method = "unweighted",
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # When x is an empty elic_cat object (topic 2)
  x <- cat_add_data(x, data_source = topic_1,
                    topic = "topic_1", round = 1, verbose = FALSE)
  expect_snapshot(cat_get_data(x,
                               method = "unweighted",
                               topic = "topic_2",
                               round = 1),
                  error = TRUE)

  # When x is an empty elic_cat object (topic 3)
  x <- cat_add_data(x, data_source = topic_2,
                    topic = "topic_2", round = 1, verbose = FALSE)
  expect_snapshot(cat_get_data(x,
                               method = "unweighted",
                               topic = "topic_3",
                               round = 1),
                  error = TRUE)

  # When topic is not a character string
  expect_snapshot(cat_get_data(obj, topic = 1, round = 1),
                  error = TRUE)

  # When topic is a character string of length > 1
  expect_snapshot(cat_get_data(obj,
                               topic = c("topic_1", "topic_2"), round = 1),
                  error = TRUE)

  # When topic is not among the available topics
  expect_snapshot(cat_get_data(obj, topic = "topic_4", round = 1),
                  error = TRUE)

  # When option is not available in the object
  expect_snapshot(cat_get_data(obj, topic = "topic_1", round = 1,
                               option = "option_5"),
                  error = TRUE)

  # When option is not among the available options in the object
  expect_snapshot(cat_get_data(obj, topic = "topic_3", round = 1,
                               option = "option_4"),
                  error = TRUE)

  # When round is missing or invalid
  expect_snapshot(cat_get_data(obj, topic = "topic_1"),
                  error = TRUE)
  expect_snapshot(cat_get_data(obj, topic = "topic_1", round = c(1, 2)),
                  error = TRUE)
  expect_snapshot(cat_get_data(obj, topic = "topic_1", round = 3),
                  error = TRUE)
  expect_snapshot(cat_get_data(obj, topic = "topic_1", round = 2),
                  error = TRUE)
})

test_that("Output", {
  obj <- create_cat_obj()
  # Get all variables
  expect_identical(cat_get_data(obj, topic = "topic_1", round = 1),
                   obj[["data"]][["topic_1"]][["round_1"]])
  expect_identical(cat_get_data(obj, topic = "topic_2", round = 1),
                   obj[["data"]][["topic_2"]][["round_1"]])
  expect_identical(cat_get_data(obj, topic = "topic_3", round = 1),
                   obj[["data"]][["topic_3"]][["round_1"]])

  # Get only 1 option
  data <- obj[["data"]][["topic_1"]][["round_1"]]
  expect_identical(cat_get_data(obj,
                                topic = "topic_1",
                                round = 1,
                                option = "option_1"),
                   data[data[["option"]] == "option_1", ])

  # Get multiple options
  data <- obj[["data"]][["topic_1"]][["round_1"]]
  expect_identical(cat_get_data(obj,
                                topic = "topic_1",
                                round = 1,
                                option = c("option_1", "option_3")),
                   data[data[["option"]] %in% c("option_1", "option_3"), ])
})

test_that("Options available in one round only", {
  x <- create_cat_obj()
  y <- topic_1[topic_1$option != "option_4", ]
  x <- cat_add_data(x,
                    data_source = y,
                    topic = "topic_1",
                    round = 2,
                    verbose = FALSE)
  expect_snapshot(cat_get_data(x,
                               topic = "topic_1",
                               round = 2,
                               option = "option_4"),
                  error = TRUE)
  out <- cat_get_data(x,
                      topic = "topic_1",
                      round = 1,
                      option = "option_4")
  expect_identical(unique(out$option), "option_4")
  out <- cat_get_data(x,
                      topic = "topic_1",
                      round = 2)
  expect_identical(unique(out$option), paste0("option_", 1:3))
  expect_identical(cat_get_data(x,
                                topic = "topic_1",
                                round = 2,
                                option = "option_1"),
                   out[out$option == "option_1", ])
})
