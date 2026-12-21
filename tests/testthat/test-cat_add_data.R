test_that("Errors", {
  x <- cat_start(categories = paste0("category_", 1:5),
                 options = paste0("option_", 1:4),
                 experts = 6,
                 topics = c("topic_1", "topic_2"),
                 verbose = FALSE)

  # When x is not an elic_cat object
  expect_snapshot(cat_add_data("abc",
                               data_source = topic_1,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  file <- withr::local_file("test.txt",
                            code = {writeLines("", "test.txt")}) # nolint

  # When the file doesn't exist
  expect_snapshot(cat_add_data(x,
                               data_source = "test.csv",
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # When the file extension is not supported
  expect_snapshot(cat_add_data(x,
                               data_source = file,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # When topic is not a character string
  expect_snapshot(cat_add_data(x,
                               data_source = topic_1,
                               topic = 1,
                               round = 1),
                  error = TRUE)

  # When topic is a character string of length > 1
  expect_snapshot(cat_add_data(x,
                               data_source = topic_1,
                               topic = c("topic_1", "topic_2"),
                               round = 1),
                  error = TRUE)

  # When topic is not among the available topics
  expect_snapshot(cat_add_data(x,
                               data_source = topic_1,
                               topic = "topic_3",
                               round = 1),
                  error = TRUE)

  # When data has the wrong number of columns
  expect_snapshot(cat_add_data(x,
                               data_source = topic_1[, 1:4],
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # When data has 1 column with the wrong column type
  y <- topic_1 |>
    dplyr::mutate(confidence = as.character(confidence))
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)
  # When data has 2 columns with the wrong column types
  y <- topic_1 |>
    dplyr::mutate(dplyr::across(2:3, as.factor))
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # When there are more experts than expected
  y <- topic_1
  new_expert <- y[1:5, ]
  new_expert[["name"]] <- "new_expert"
  y <- rbind(y, new_expert)
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # When one category is not on the metadata
  y <- topic_1
  y[1, 3] <- "category_6"
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # When two categories are not on the metadata
  y <- topic_1
  y[1, 3] <- "category_6"
  y[2, 3] <- "category_7"
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # When one option is not on the metadata
  y <- topic_1
  y[1:5, 2] <- "option_5"
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # When two options are not on the metadata
  y <- topic_1
  y[1:5, 2] <- "option_5"
  y[6:10, 2] <- "option_6"
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # When the column with the names is malformed
  y <- topic_1[-1, ]
  y[1:4, 5] <- 0.25
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # When the column with the categories is malformed
  y <- topic_1
  y[1:5, 3] <- "category_1"
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # When the column with the options is malformed
  y <- topic_1
  y[1:5, 2] <- c(paste0("option_", 1:4), "option_1")
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # When the column with the confidence values is malformed
  y <- topic_1
  y[1:5, 4] <- 61:65
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # When estimates don't sum to 1 or 100 for one expert and option
  y <- topic_1
  y[1, 5] <- 0.99
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # When estimates don't sum to 1 or 100 for more experts and options
  y[19, 5] <- 0.99
  y[120, 5] <- 0.99
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  #When an estimate is not between 0 and 100
  y <- topic_1
  y[1, 5] <- 150
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)
  y <- topic_1
  y[1, 5] <- -2
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)
  y <- topic_1
  y[c(10, 12, 60, 79, 80), 5] <- c(-2, -40, 7150, 450, -300)
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  #When the confidence is not in (50,100]
  y <- topic_1
  y[1, 4] <- 49
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  #When data is empty
  y <- topic_1[0, ]
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  #When the first column is not the expert names
  y <- topic_1[, -1]
  expect_snapshot(cat_add_data(x,
                               data_source = y,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  # Missing or invalid round
  expect_snapshot(cat_add_data(x, topic_1, topic = "topic_1"), error = TRUE)
  expect_snapshot(cat_add_data(x, topic_1, topic = "topic_1", round = "1"),
                  error = TRUE)

  # Round 1 must be available for the same topic
  x <- cat_add_data(x, topic_1, topic = "topic_1", round = 1, verbose = FALSE)
  expect_snapshot(cat_add_data(x, topic_2, topic = "topic_2", round = 2),
                  error = TRUE)

  # Overwrite forgotten
  expect_snapshot(cat_add_data(x, topic_1, topic = "topic_1", round = 1),
                  error = TRUE)

  # anonymise argument doesn't match first round
  expect_snapshot(cat_add_data(x, topic_1, topic = "topic_1", round = 2,
                               anonymise = FALSE),
                  error = TRUE)

  # Anonymisation is recorded separately for each topic
  x <- cat_add_data(x, topic_2, topic = "topic_2", round = 1,
                    anonymise = FALSE, verbose = FALSE)
  expect_true(attr(x[["data"]][["topic_1"]], "anonymise"))
  expect_false(attr(x[["data"]][["topic_2"]], "anonymise"))
})

test_that("Accepts all estimates summing to 100", {
  x <- cat_start(categories = paste0("category_", 1:5),
                 options = paste0("option_", 1:4),
                 experts = 6,
                 topics = c("topic_1", "topic_2"),
                 verbose = FALSE)

  # All estimates sum to 100, they are not again multiplied by 100
  y <- topic_1
  y[, 5] <- y[, 5] * 100 # Convert to percentages

  z <- topic_1
  z[, 5] <- z[, 5] * 100 # Convert to percentages

  expect_snapshot(out <- cat_add_data(x,
                                      data_source = y,
                                      topic = "topic_1",
                                      round = 1))
  expect_identical(out[["data"]][["topic_1"]][["round_1"]][, -1], z[, -1])
})

test_that("Accepts some estimates summing to 1 and some to 100", {
  x <- cat_start(categories = paste0("category_", 1:5),
                 options = paste0("option_", 1:4),
                 experts = 6,
                 topics = c("topic_1", "topic_2"),
                 verbose = FALSE)

  # Some estimates sum to 1, some to 100
  y <- topic_1
  exp1 <- y[[1, 1]]
  opt1 <- y[[1, 2]]

  z <- topic_1
  z[, 5] <- z[, 5] * 100 # Convert to percentages

  idx <- which(y[, 1] == exp1 & y[, 2] == opt1)
  y[idx, 5] <- y[idx, 5] * 100 # Convert to percentages
  expect_snapshot(out <- cat_add_data(x,
                                      data_source = y,
                                      topic = "topic_1",
                                      round = 1))
  expect_identical(out[["data"]][["topic_1"]][["round_1"]][, -1], z[, -1])
})

test_that("Accepts all estimates summing to 1", {
  x <- cat_start(categories = paste0("category_", 1:5),
                 options = paste0("option_", 1:4),
                 experts = 6,
                 topics = c("topic_1", "topic_2"),
                 verbose = FALSE)

  # All estimates sum to 1, they are rescaled at 100
  y <- topic_1
  y[, 5] <- y[, 5]

  z <- topic_1
  z[, 5] <- z[, 5] * 100 # Convert to percentages

  expect_snapshot(out <- cat_add_data(x,
                                      data_source = y,
                                      topic = "topic_1",
                                      round = 1))
  expect_identical(out[["data"]][["topic_1"]][["round_1"]][, -1], z[, -1])
})

test_that("NA accepted only if full option is NA", {
  x <- cat_start(categories = paste0("category_", 1:5),
                 options = paste0("option_", 1:4),
                 experts = 6,
                 topics = c("topic_1", "topic_2"),
                 verbose = FALSE)

  y <- topic_1

  #if only one confidence is NA in an option
  z <- y
  z[1, 4] <- NA
  expect_snapshot(cat_add_data(x,
                               data_source = z,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  #if only one estimate is NA in an option
  z <- y
  z[1, 5] <- NA
  expect_snapshot(cat_add_data(x,
                               data_source = z,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  #if only one part of an option is NA
  z <- y
  z[1, 4:5] <- NA
  expect_snapshot(cat_add_data(x,
                               data_source = z,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  #if only confidences are NA in an option
  z <- y
  z[1:5, 4] <- NA
  expect_snapshot(cat_add_data(x,
                               data_source = z,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  #if only estimates are NA in an option
  z <- y
  z[1:5, 5] <- NA
  expect_snapshot(cat_add_data(x,
                               data_source = z,
                               topic = "topic_1",
                               round = 1),
                  error = TRUE)

  #if one whole option is NA
  y[1:5, 4:5] <- NA
  z <- y
  z[, 5] <- z[, 5] * 100
  expect_snapshot(out <- cat_add_data(x,
                                      data_source = y,
                                      topic = "topic_1",
                                      round = 1))
  expect_identical(out[["data"]][["topic_1"]][["round_1"]][, -1], z[, -1])

  #if multiple full options are NA
  y[21:25, 4:5] <- NA
  z <- y
  z[, 5] <- z[, 5] * 100
  expect_snapshot(out <- cat_add_data(x,
                                      data_source = y,
                                      topic = "topic_1",
                                      round = 1))
  expect_identical(out[["data"]][["topic_1"]][["round_1"]][, -1], z[, -1])
})

test_that("Info", {
  x <- cat_start(categories = paste0("category_", 1:5),
                 options = paste0("option_", 1:4),
                 experts = 6,
                 topics = c("topic_1", "topic_2"),
                 verbose = FALSE)

  z <- topic_1
  z[, 5] <- z[, 5] * 100 # Convert to percentages

  # Success adding data.frame with and without anonymisation
  expect_snapshot(out <- cat_add_data(x,
                                      data_source = topic_1,
                                      topic = "topic_1",
                                      round = 1))
  expect_identical(out[["data"]][["topic_1"]][["round_1"]][, -1], z[, -1])
  hashed_id <- dplyr::pull(topic_1, "name") |>
    stand_names() |>
    hash_names()
  expect_identical(dplyr::pull(out[["data"]][["topic_1"]][["round_1"]], "id"),
                   hashed_id)

  expect_snapshot(out <- cat_add_data(x,
                                      data_source = topic_1,
                                      topic = "topic_1",
                                      round = 1,
                                      anonymise = FALSE))
  expect_identical(out[["data"]][["topic_1"]][["round_1"]][, -1], z[, -1])
  expect_identical(dplyr::pull(out[["data"]][["topic_1"]][["round_1"]], "id"),
                   topic_1$name)

  # Success adding csv file
  files <- list.files(path = system.file("extdata", package = "elicitr"),
                      pattern = "topic_",
                      full.names = TRUE)
  expect_snapshot(out <- cat_add_data(x,
                                      data_source = files[[1]],
                                      topic = "topic_1",
                                      round = 1))
  # Test equal and not identical because when saved as file we loose precision
  expect_equal(out[["data"]][["topic_1"]][["round_1"]][, -1], z[, -1],
               tolerance = testthat_tolerance())
  hashed_id <- dplyr::pull(topic_1, "name") |>
    stand_names() |>
    hash_names()
  expect_identical(dplyr::pull(out[["data"]][["topic_1"]][["round_1"]], "id"),
                   hashed_id)

  expect_snapshot(out <- cat_add_data(x,
                                      data_source = files[[1]],
                                      topic = "topic_1", round = 1,
                                      anonymise = FALSE))
  # Test equal and not identical because when saved as file we loose precision
  expect_equal(out[["data"]][["topic_1"]][["round_1"]][, -1], z[, -1],
               tolerance = testthat_tolerance())
  hashed_id <- dplyr::pull(topic_1, "name") |>
    stand_names() |>
    hash_names()
  expect_identical(dplyr::pull(out[["data"]][["topic_1"]][["round_1"]], "id"),
                   topic_1$name)

  # Success adding xlsx file
  file <- list.files(path = system.file("extdata", package = "elicitr"),
                     pattern = "topics",
                     full.names = TRUE)
  expect_snapshot(out <- cat_add_data(x,
                                      data_source = file,
                                      topic = "topic_1",
                                      round = 1))
  # Test equal and not identical because when saved as file we loose precision
  expect_equal(out[["data"]][["topic_1"]][["round_1"]][, -1], z[, -1],
               tolerance = testthat_tolerance())
  hashed_id <- dplyr::pull(topic_1, "name") |>
    stand_names() |>
    hash_names()
  expect_identical(dplyr::pull(out[["data"]][["topic_1"]][["round_1"]], "id"),
                   hashed_id)

  expect_snapshot(out <- cat_add_data(x,
                                      data_source = file,
                                      topic = "topic_1",
                                      round = 1,
                                      anonymise = FALSE))
  # Test equal and not identical because when saved as file we loose precision
  expect_equal(out[["data"]][["topic_1"]][["round_1"]][, -1], z[, -1],
               tolerance = testthat_tolerance())
  hashed_id <- dplyr::pull(topic_1, "name") |>
    stand_names() |>
    hash_names()
  expect_identical(dplyr::pull(out[["data"]][["topic_1"]][["round_1"]], "id"),
                   topic_1$name)

  # Data imported from Google Sheets
  googlesheets4::gs4_deauth()
  # Google Sheet used for testing
  gs <- "18VHeHB89P1s-6banaVoqOP-ggFmQZYx-z_31nMffAb8"
  x <- cat_start(categories = paste0("category_", 1:5),
                 options = paste0("option_", 1:4),
                 experts = 6,
                 topics = c("topic_1", "topic_2"),
                 verbose = FALSE)
  expect_snapshot(out <- cat_add_data(x,
                                      data_source = gs,
                                      topic = "topic_1",
                                      round = 1) |>
                    googlesheets4::with_gs4_quiet())
  # Test equal and not identical because when saved as file we loose precision
  expect_equal(out[["data"]][["topic_1"]][["round_1"]][, -1], z[, -1],
               tolerance = testthat_tolerance())
  hashed_id <- dplyr::pull(topic_1, "name") |>
    stand_names() |>
    hash_names()
  expect_identical(dplyr::pull(out[["data"]][["topic_1"]][["round_1"]], "id"),
                   hashed_id)

  x <- cat_start(categories = paste0("category_", 1:5),
                 options = paste0("option_", 1:4),
                 experts = 6,
                 topics = c("topic_1", "topic_2"),
                 verbose = FALSE)
  expect_snapshot(out <- cat_add_data(x,
                                      data_source = gs,
                                      topic = "topic_1",
                                      round = 1,
                                      anonymise = FALSE))
  # Test equal and not identical because when saved as file we loose precision
  expect_equal(out[["data"]][["topic_1"]][["round_1"]][, -1], z[, -1],
               tolerance = testthat_tolerance())
  hashed_id <- dplyr::pull(topic_1, "name") |>
    stand_names() |>
    hash_names()
  expect_identical(dplyr::pull(out[["data"]][["topic_1"]][["round_1"]], "id"),
                   topic_1$name)
})

test_that("Get and overwrite data for one round and topic", {
  x <- create_cat_obj()
  y <- topic_1
  y[1:5, 4:5] <- NA
  expect_snapshot(out <- cat_add_data(x, y, topic = "topic_1", round = 2))
  expect_snapshot(cat_add_data(out, y, topic = "topic_1", round = 2),
                  error = TRUE)
  expect_snapshot(cat_add_data(out, y, topic = "topic_1", round = 1,
                               overwrite = TRUE, anonymise = FALSE),
                  error = TRUE)

  first <- cat_get_data(x, topic = "topic_1", round = 1)
  second <- cat_get_data(out, topic = "topic_1", round = 2)
  expect_true(all(is.na(second[1:5, 4:5])))
  expect_identical(second$id, first$id)

  # Replace Round 1 when both rounds are present
  z <- topic_1
  z[6:10, 4:5] <- NA
  out <- cat_add_data(out, z, topic = "topic_1", round = 1,
                      overwrite = TRUE, verbose = FALSE)
  expect_named(out[["data"]][["topic_1"]], c("round_1", "round_2"))
  first <- cat_get_data(out, topic = "topic_1", round = 1)
  expect_true(all(is.na(first[6:10, 4:5])))
  expect_false(anyNA(first[1:5, 4:5]))
  expect_identical(cat_get_data(out, topic = "topic_1", round = 2), second)

  # Replace Round 2
  out <- cat_add_data(out, topic_1, topic = "topic_1", round = 2,
                      overwrite = TRUE, verbose = FALSE)
  expect_identical(cat_get_data(out, topic = "topic_1", round = 1), first)
  second <- cat_get_data(out, topic = "topic_1", round = 2)
  expect_false(anyNA(second[1:5, 4:5]))
  expect_identical(out[["data"]][["topic_2"]], x[["data"]][["topic_2"]])
})

test_that("Experts are matched by ID across rounds", {
  x <- create_cat_obj()
  y <- topic_1[c(21:120, 1:20), ]
  y[1:5, 4:5] <- NA
  out <- cat_add_data(x, y, topic = "topic_1", round = 2, verbose = FALSE)
  first <- cat_get_data(out, topic = "topic_1", round = 1)
  second <- cat_get_data(out, topic = "topic_1", round = 2)
  expect_identical(first$id, second$id)
  expect_true(all(is.na(second[21:25, 4:5])))
  expect_identical(first[-(21:25), ], second[-(21:25), ])

  # One expert only replied in Round 1
  out <- cat_add_data(x, topic_1[-(21:40), ], topic = "topic_1",
                      round = 2, verbose = FALSE)
  second <- cat_get_data(out, topic = "topic_1", round = 2)
  expect_identical(first[, 1:3], second[, 1:3])
  expect_true(all(is.na(second[21:40, 4:5])))
  expect_identical(first[-(21:40), ], second[-(21:40), ])
})

test_that("Missing experts in both rounds", {
  x <- cat_start(categories = paste0("category_", 1:5),
                 options = paste0("option_", 1:4),
                 experts = 6,
                 topics = "topic_1",
                 verbose = FALSE)
  y <- topic_1[1:80, ]
  x <- cat_add_data(x, y, topic = "topic_1", round = 1,
                    anonymise = FALSE, verbose = FALSE)

  # One new expert, with one place still available
  z <- topic_1[1:100, ]
  expect_snapshot(out <- cat_add_data(x, z, topic = "topic_1", round = 2,
                                      anonymise = FALSE, verbose = FALSE))
  first <- cat_get_data(out, topic = "topic_1", round = 1)
  second <- cat_get_data(out, topic = "topic_1", round = 2)
  expect_identical(first$id, z$name)
  expect_identical(second$id, z$name)
  expect_true(all(is.na(first[81:100, 4:5])))
  expect_identical(second$estimate, z$estimate * 100)

  # Different experts are missing in each round
  z <- topic_1[21:100, ]
  expect_snapshot(out <- cat_add_data(x, z, topic = "topic_1", round = 2,
                                      anonymise = FALSE, verbose = FALSE))
  first <- cat_get_data(out, topic = "topic_1", round = 1)
  second <- cat_get_data(out, topic = "topic_1", round = 2)
  expect_identical(first[, 1:3], second[, 1:3])
  expect_true(all(is.na(first[81:100, 4:5])))
  expect_true(all(is.na(second[1:20, 4:5])))
  expect_identical(second$estimate[21:100], z$estimate * 100)

  # The combined number of experts exceeds the number specified
  z <- topic_1[61:120, ]
  z$name[1:20] <- "New expert"
  expect_snapshot(cat_add_data(x, z, topic = "topic_1", round = 2,
                               anonymise = FALSE),
                  error = TRUE)
})

test_that("Typos and ambiguous matches", {
  x <- cat_start(categories = paste0("category_", 1:5),
                 options = paste0("option_", 1:4),
                 experts = 6,
                 topics = "topic_1",
                 verbose = FALSE)
  x <- cat_add_data(x, topic_1, topic = "topic_1", round = 1,
                    anonymise = FALSE, verbose = FALSE)
  y <- topic_1
  y$name[1:20] <- "Derek Maclelan"
  y[1:5, 4:5] <- NA
  expect_snapshot(out <- cat_add_data(x, y, topic = "topic_1", round = 2,
                                      anonymise = FALSE, verbose = FALSE))
  second <- cat_get_data(out, topic = "topic_1", round = 2)
  expect_identical(second$id, topic_1$name)
  expect_true(all(is.na(second[1:5, 4:5])))

  # The typo is in Round 1 when replacing Round 1
  y[6:10, 4:5] <- NA
  expect_snapshot(out <- cat_add_data(out, y, topic = "topic_1", round = 1,
                                      anonymise = FALSE, overwrite = TRUE,
                                      verbose = FALSE))
  first <- cat_get_data(out, topic = "topic_1", round = 1)
  expect_identical(first$id, topic_1$name)
  expect_true(all(is.na(first[6:10, 4:5])))
  expect_identical(cat_get_data(out, topic = "topic_1", round = 2), second)

  # One typo and one missing expert
  expect_snapshot(cat_add_data(x, y[1:100, ], topic = "topic_1", round = 2,
                               anonymise = FALSE),
                  error = TRUE)
  # Two typos
  y$name[21:40] <- "Christopher Feli"
  expect_snapshot(cat_add_data(x, y, topic = "topic_1", round = 2,
                               anonymise = FALSE),
                  error = TRUE)
})
