test_that("Errors ", {
  x <- cont_start(var_names = c("var1", "var2", "var3"),
                  var_types = "ZNp",
                  elic_types = "134",
                  experts = 6,
                  verbose = FALSE)

  file <- withr::local_file("test.txt",
                            code = {writeLines("", "test.txt")}) # nolint

  # When the file doesn't exist
  expect_snapshot(cont_add_data(x,
                                data_source = "test.csv",
                                round = 1),
                  error = TRUE)
  # When the file extension is not supported
  expect_snapshot(cont_add_data(x,
                                data_source = file,
                                round = 1),
                  error = TRUE)
  # When data for round 2 are added before those for round 1
  expect_snapshot(cont_add_data(x, data_source = round_1, round = 2),
                  error = TRUE)
  # When trying to overwrite a dataset
  y <- cont_add_data(x, data_source = round_1, round = 1, verbose = FALSE)
  expect_snapshot(cont_add_data(y, data_source = round_1, round = 1),
                  error = TRUE)
  # When the number of columns is different from expected
  expect_snapshot(cont_add_data(x, data_source = round_1[, -2], round = 1),
                  error = TRUE)
  # When there are less experts than number of rows in dataset for round 1
  expect_snapshot(cont_add_data(x, data_source = rbind(round_1, round_1),
                                round = 1, verbose = FALSE),
                  error = TRUE)
  # When there are less experts than number of rows in dataset for round 2
  expect_snapshot(cont_add_data(y, data_source = rbind(round_2, round_2),
                                round = 2, verbose = FALSE),
                  error = TRUE)
  # When x is not an elic_cont object
  expect_snapshot(cont_add_data("abc", data_source = round_1, round = 1),
                  error = TRUE)
  # When round is neither 1 nor 2
  expect_snapshot(cont_add_data(x, data_source = round_1, round = 3),
                  error = TRUE)
  expect_snapshot(cont_add_data(x, data_source = round_1, round = 0),
                  error = TRUE)
  expect_snapshot(cont_add_data(x, data_source = round_1, round = round_1),
                  error = TRUE)
  # When >=2 id are present in Round 2 but not in Round 1 and there are not NAs
  y <- cont_add_data(x, data_source = round_1, round = 1, verbose = FALSE)
  z <- round_2
  z[["name"]][[3]] <- "Jane Doe"
  z[["name"]][[4]] <- "John Smith"
  expect_snapshot(out <- cont_add_data(y, data_source = z,
                                       round = 2, verbose = FALSE),
                  error = TRUE)
  # When 1 id is present in Round 2 but not in Round 1 and there are NAs in
  # Round 2
  z <- round_2[1:4, ]
  z[["name"]][[3]] <- "Jane Doe"
  expect_snapshot(out <- cont_add_data(y, data_source = z,
                                       round = 2, verbose = FALSE),
                  error = TRUE)
  # When >=2 id are present in Round 2 but not in Round 1 and there are NAs in
  # Round 2
  z[["name"]][[4]] <- "John Smith"
  expect_snapshot(out <- cont_add_data(y, data_source = z,
                                       round = 2, verbose = FALSE),
                  error = TRUE)
  # Round 2 has several ids not present in Round 1 which has not enough NA rows
  z <- round_1[1:4, ]
  z[["name"]][[1]] <- "Jane Doe"
  z[["name"]][[2]] <- "John Doe"
  z[["name"]][[3]] <- "Joe Bloggs"
  z[["name"]][[4]] <- "John Smith"
  expect_snapshot(out <- cont_add_data(y, data_source = z,
                                       round = 2, verbose = FALSE),
                  error = TRUE)

  # When Round 1 has NAs and Round 2 has several ids not present in Round 1
  y <- cont_add_data(x, data_source = round_1[1:4, ],
                     round = 1, verbose = FALSE) |>
    suppressWarnings()
  expect_snapshot(out <- cont_add_data(y, data_source = z,
                                       round = 2, verbose = FALSE),
                  error = TRUE)

  # When a R variable contains full NAs
  z <- cont_start(var_names = c("var1", "var2", "var3"),
                  var_types = "ZRp",
                  elic_types = "134",
                  experts = 6,
                  verbose = FALSE)
  y <- round_1
  y[1, 3:5] <- NA
  expect_snapshot(out <- cont_add_data(z, data_source = y, round = 1))

  #When it contains 1 NA
  y <- round_1
  y[1, 3] <- NA
  expect_snapshot(cont_add_data(z, data_source = y, round = 1),
                  error = TRUE)

  # When a Z variable contains non integer numbers
  y <- round_1
  y[, 2] <- y[, 2] * 0.1
  expect_snapshot(cont_add_data(x, data_source = y, round = 1),
                  error = TRUE)
  # When a Z variable contains NAs
  y <- round_1
  y[1, 2] <- NA
  expect_snapshot(out <- cont_add_data(x, data_source = y, round = 1))

  # When a N variable contains non positive integer numbers
  y <- round_1
  y[, 3] <- y[1, 3] * -1
  expect_snapshot(cont_add_data(x, data_source = y, round = 1),
                  error = TRUE)
  # When a N variable contains NAs
  y <- round_1
  y[1, 3:5] <- NA
  expect_snapshot(out <- cont_add_data(x, data_source = y, round = 1))

  # When a z variable contains positive integer numbers
  y <- x
  y[["var_types"]][[1]] <- "z"
  expect_snapshot(cont_add_data(y, data_source = round_1, round = 1),
                  error = TRUE)

  # When a s variable contains negative numbers
  y <- x
  y[["var_types"]][[3]] <- "s"
  z <- round_1
  z[1, 6] <- -0.5
  expect_snapshot(cont_add_data(y, data_source = z, round = 1),
                  error = TRUE)
  # When a s variable contains NAs
  y <- x
  y[["var_types"]][[2]] <- "s"
  z <- round_1
  z[1, 3:5] <- NA
  expect_snapshot(out <- cont_add_data(y, data_source = z, round = 1))

  # When a r variable contains positive numbers
  y <- x
  y[["var_types"]][[3]] <- "r"
  expect_snapshot(cont_add_data(y, data_source = round_1, round = 1),
                  error = TRUE)
  # When a r variable contains NAs
  y <- x
  y[["var_types"]][[2]] <- "r"
  z <- round_1
  z[, 3:5] <- z[, 3:5] * -1
  z[1, 3:5] <- NA
  expect_snapshot(out <- cont_add_data(y, data_source = z, round = 1))

  # When a p variable contains non probability numbers
  y <- round_1
  y[1, 6] <- -0.5
  expect_snapshot(cont_add_data(x, data_source = y, round = 1),
                  error = TRUE)
  y <- round_1
  y[1, 6] <- 1.5
  expect_snapshot(cont_add_data(x, data_source = y, round = 1),
                  error = TRUE)
  # When a p variable contains NAs
  y <- round_1
  y[1, 6:9] <- NA
  expect_snapshot(out <- cont_add_data(x, data_source = y, round = 1))

  # When conf contains values not in the range (50, 100]
  y <- round_1
  y[1, 9] <- 50
  expect_snapshot(cont_add_data(x, data_source = y, round = 1),
                  error = TRUE)
  y <- round_1
  y[1, 9] <- 101
  expect_snapshot(cont_add_data(x, data_source = y, round = 1),
                  error = TRUE)
  # When conf contains NAs while the rest isn't
  y <- round_1
  y[1, 9] <- NA
  expect_snapshot(cont_add_data(x, data_source = y, round = 1),
                  error = TRUE)

  #When data is empty
  y <- round_1[0, ]
  expect_snapshot(cont_add_data(x, data_source = y, round = 1),
                  error = TRUE)

  #When the first column is not the expert names
  y <- round_1[, -1]
  y <- cbind(new_v = rep(3, nrow(y)), y)
  expect_snapshot(cont_add_data(x, data_source = y, round = 1),
                  error = TRUE)

  #When the expert names is not the first column
  y <- round_1[, -1]
  y <- cbind(y, round_1[, 1])
  expect_snapshot(cont_add_data(x, data_source = y, round = 1),
                  error = TRUE)

  # Combination of issues (var type + NA)
  z <- cont_start(var_names = c("var1", "var2", "var3"),
                  var_types = "Npr",
                  elic_types = "134",
                  experts = 6,
                  verbose = FALSE)
  y <- round_1
  y[1, 3:5] <- NA
  y[1, 2] <- NA
  expect_snapshot(out <- cont_add_data(z, data_source = y, round = 1),
                  error = TRUE)

  # Combination of issues (conf + NA)
  z <- cont_start(var_names = c("var1", "var2", "var3"),
                  var_types = "pRp",
                  elic_types = "434",
                  experts = 6,
                  verbose = FALSE)
  y <- cbind(round_1[, 1], round_1[, 6:9], round_1[, 3:5], round_1[, 6:9])
  names(y) <- c(names(y)[1], "var1_min", "var1_max", "var1_best", "var1_conf",
                names(y)[6:12])
  y[1, 6:8] <- NA
  y[1, 2:5] <- NA
  y[3:4, c(5, 12)] <- 21
  expect_snapshot(out <- cont_add_data(z, data_source = y, round = 1),
                  error = TRUE)

  # Combination of issues (NA good + NA bad)
  z <- cont_start(var_names = c("var1", "var2", "var3"),
                  var_types = "ZRp",
                  elic_types = "134",
                  experts = 6,
                  verbose = FALSE)
  y <- round_1
  y[1, 3:5] <- NA
  y[1, 2] <- NA
  y[c(3, 4), 3:4] <- NA
  y[c(3, 5), 7:9] <- NA
  expect_snapshot(out <- cont_add_data(z, data_source = y, round = 1),
                  error = TRUE)

})

test_that("Warnings", {
  x <- cont_start(var_names = c("var1", "var2", "var3"),
                  var_types = "ZNp",
                  elic_types = "134",
                  experts = 6,
                  verbose = FALSE)
  # When there are less entries in dataset than experts for Round 1
  expect_snapshot(y <- cont_add_data(x, data_source = round_1[1:4, ],
                                     round = 1, verbose = FALSE))
  idx <- setdiff(seq_along(round_1[["name"]]),
                 seq_along(round_1[["name"]][1:4]))
  for (i in seq_along(idx)) {
    expect_identical(as.numeric(y[["data"]][["round_1"]][idx[i], -1]),
                     rep(NA_real_, (ncol(round_1) - 1)))
  }
  # When one id is present in Round 2 but not in Round 1 and there are not NAs
  y <- cont_add_data(x, data_source = round_1, round = 1, verbose = FALSE)
  z <- round_2
  z[["name"]][[3]] <- "Jane Doe"
  expect_snapshot(out <- cont_add_data(y, data_source = z,
                                       round = 2, verbose = FALSE))
  expect_identical(out[["data"]][["round_1"]][["id"]],
                   out[["data"]][["round_2"]][["id"]])
  idx <- match(round_1[["name"]], round_2[["name"]])
  expect_identical(out[["data"]][["round_2"]][, -1], round_2[idx, -1])
  # When Round 2 has less entries than Round 1 but all its ids are in Round 1
  z <- round_2[1:4, ]
  expect_snapshot(out <- cont_add_data(y, data_source = z,
                                       round = 2, verbose = FALSE))
  idx <- setdiff(seq_along(round_1[["name"]]),
                 match(z[["name"]], round_1[["name"]]))
  for (i in seq_along(idx)) {
    expect_identical(as.numeric(out[["data"]][["round_2"]][idx[i], -1]),
                     rep(NA_real_, (ncol(round_2) - 1)))
  }

  # All id in Round 1 are also in Round 2 and those not in Round 1 are NAs
  # Round 1 => 3 NA, Round 2 => 1 NA
  y <- cont_add_data(x, data_source = round_1[1:3, ],
                     round = 1, verbose = FALSE) |>
    suppressWarnings()
  expect_snapshot(out <- cont_add_data(y, data_source = round_2[1:5, ],
                                       round = 2, verbose = FALSE))
  out_round_1 <- out[["data"]][["round_1"]]
  out_round_2 <- out[["data"]][["round_2"]]
  expect_identical(as.numeric(out_round_2[nrow(out_round_2), -1]),
                   rep(NA_real_, (ncol(round_2) - 1)))
  expect_identical(out_round_1[["id"]], out_round_2[["id"]])
  for (i in seq(4, 6)) {
    expect_identical(as.numeric(out_round_1[i, -1]),
                     rep(NA_real_, (ncol(round_1) - 1)))
  }

  # Not all id in Round 1 are also in Round 2 and those not in Round 1 are NAs
  # Round 1 => 3 NA, Round 2 => 1 NA
  expect_snapshot(out <- cont_add_data(y, data_source = round_2[1:4, ],
                                       round = 2, verbose = FALSE))
  out_round_1 <- out[["data"]][["round_1"]]
  out_round_2 <- out[["data"]][["round_2"]]
  expect_identical(as.numeric(out_round_2[nrow(out_round_2), ]),
                   rep(NA_real_, ncol(round_2)))
  expect_identical(as.numeric(out_round_2[2, -1]),
                   rep(NA_real_, (ncol(round_2) - 1)))
  expect_identical(as.numeric(out_round_1[nrow(out_round_1), ]),
                   rep(NA_real_, ncol(round_1)))
  expect_identical(as.numeric(out_round_1[4, -1]),
                   rep(NA_real_, (ncol(round_1) - 1)))
  expect_identical(as.numeric(out_round_1[5, -1]),
                   rep(NA_real_, (ncol(round_1) - 1)))

  # When values of a variable are not in the order min-max-best
  z <- round_1
  z[1, 3:4] <- list(24, 20)
  z[3, 4:5] <- list(12, 15)
  z[6, 7:8] <- list(0.65, 0.85)
  expect_snapshot(out <- cont_add_data(x, data_source = z,
                                       round = 1, verbose = FALSE))
  out_round_1 <- out[["data"]][["round_1"]]
  # Check that values have been reordered
  expect_false(is_not_min_max_best(as.numeric(out_round_1[1, 3:5])))
  expect_false(is_not_min_max_best(as.numeric(out_round_1[3, 3:5])))
  expect_false(is_not_min_max_best(as.numeric(out_round_1[6, 6:8])))
})

test_that("Info", {
  x <- cont_start(var_names = c("var1", "var2", "var3"),
                  var_types = "ZNp",
                  elic_types = "134",
                  experts = 6,
                  verbose = FALSE)
  # All id in Round 1 are also in Round 2 and those not in Round 1 are <=NAs
  # Round 1 => 1 NA, Round 2 => 0 NA
  y <- cont_add_data(x, data_source = round_1[1:5, ],
                     round = 1, verbose = FALSE) |>
    suppressWarnings()
  expect_snapshot(out <- cont_add_data(y, data_source = round_2,
                                       round = 2, verbose = FALSE))
  out_round_1 <- out[["data"]][["round_1"]]
  out_round_2 <- out[["data"]][["round_2"]]
  expect_identical(out_round_1[["id"]], out_round_2[["id"]])
  expect_identical(as.numeric(out_round_1[6, -1]),
                   rep(NA_real_, (ncol(round_1) - 1)))

  # Round 1 => 3 NAs, Round 2 => 0 NA
  y <- cont_add_data(x, data_source = round_1[1:3, ],
                     round = 1, verbose = FALSE) |>
    suppressWarnings()
  expect_snapshot(out <- cont_add_data(y, data_source = round_2,
                                       round = 2, verbose = FALSE))
  out_round_1 <- out[["data"]][["round_1"]]
  out_round_2 <- out[["data"]][["round_2"]]
  expect_identical(out_round_1[["id"]], out_round_2[["id"]])
  for (i in seq(4, 6)) {
    expect_identical(as.numeric(out_round_1[i, -1]),
                     rep(NA_real_, (ncol(round_1) - 1)))
  }

  # Success adding data.frame
  expect_snapshot(out <- cont_add_data(x, data_source = round_1, round = 1))
  expect_identical(out[["data"]][["round_1"]][, -1], round_1[, -1])
  hashed_id <- dplyr::pull(round_1, "name") |>
    stand_names() |>
    hash_names()
  expect_identical(dplyr::pull(out[["data"]][["round_1"]], "id"), hashed_id)

  expect_snapshot(out <- cont_add_data(x, data_source = round_1, round = 1,
                                       anonymise = FALSE))
  expect_identical(out[["data"]][["round_1"]][, -1], round_1[, -1])
  hashed_id <- dplyr::pull(round_1, "name") |>
    stand_names() |>
    hash_names()
  expect_identical(dplyr::pull(out[["data"]][["round_1"]], "id"), round_1$name)

  # Success adding csv file
  files <- list.files(path = system.file("extdata", package = "elicitr"),
                      pattern = "round_",
                      full.names = TRUE)
  expect_snapshot(out <- cont_add_data(x, data_source = files[[1]], round = 1))
  expect_identical(out[["data"]][["round_1"]][, -1], round_1[, -1])
  hashed_id <- dplyr::pull(round_1, "name") |>
    stand_names() |>
    hash_names()
  expect_identical(dplyr::pull(out[["data"]][["round_1"]], "id"), hashed_id)

  expect_snapshot(out <- cont_add_data(x, data_source = files[[1]], round = 1,
                                       anonymise = FALSE))
  expect_identical(out[["data"]][["round_1"]][, -1], round_1[, -1])
  hashed_id <- dplyr::pull(round_1, "name") |>
    stand_names() |>
    hash_names()
  expect_identical(dplyr::pull(out[["data"]][["round_1"]], "id"), round_1$name)

  # Success adding xlsx file
  file <- list.files(path = system.file("extdata", package = "elicitr"),
                     pattern = "rounds",
                     full.names = TRUE)
  expect_snapshot(out <- cont_add_data(x, data_source = file, round = 1))
  expect_equal(out[["data"]][["round_1"]][, -1], round_1[, -1],
               tolerance = testthat_tolerance())
  expect_identical(dplyr::pull(out[["data"]][["round_1"]], "id"),
                   hash_names(stand_names(dplyr::pull(round_1, "name"))))

  expect_snapshot(out <- cont_add_data(x, data_source = file, round = 1,
                                       anonymise = FALSE))
  expect_equal(out[["data"]][["round_1"]][, -1], round_1[, -1],
               tolerance = testthat_tolerance())
  expect_identical(dplyr::pull(out[["data"]][["round_1"]], "id"), round_1$name)

  # Data imported from Google Sheets
  googlesheets4::gs4_deauth()
  # Google Sheet used for testing
  gs <- "1broW_vnD1qDbeXqWxcuijOs7386m2zXNM7yw9mh5RJg"
  x <- cont_start(var_names = c("var1", "var2"),
                  var_types = "pp",
                  elic_types = "11",
                  experts = 6,
                  verbose = FALSE)
  expect_snapshot(out <- cont_add_data(x, data_source = gs, round = 1) |>
                    googlesheets4::with_gs4_quiet())
  # Double entry has been removed
  expect_length(unique(out[["data"]][["round_1"]][["id"]]), 6L)
  # Commas have been replaced with periods and both columns are numeric
  expect_vector(out[["data"]][["round_1"]][["var1_best"]],
                ptype = double(), size = 6)
  expect_vector(out[["data"]][["round_1"]][["var2_best"]],
                ptype = double(), size = 6)
})

test_that("Output", {
  # Column names are taken from the metadata and have the correct suffix
  x <- cont_start(var_names = c("cat", "dog", "fish"),
                  var_types = "ZNp",
                  elic_types = "134",
                  experts = 6,
                  verbose = FALSE)
  y <- round_1
  colnames(y) <- letters[1:9]
  z <- cont_add_data(x, data_source = y, round = 1, verbose = FALSE) |>
    cont_add_data(data_source = round_2, round = 2, verbose = FALSE)
  cols <- c("id", "cat_best", "dog_min", "dog_max", "dog_best",
            "fish_min", "fish_max", "fish_best", "fish_conf")
  expect_identical(colnames(z[["data"]][["round_1"]]), cols)
  expect_identical(colnames(z[["data"]][["round_2"]]), cols)
  # Column id should have values with 7 characters
  expect_identical(nchar(z[["data"]][["round_1"]][["id"]]),
                   rep(7L, nrow(z[["data"]][["round_1"]])))
  expect_identical(nchar(z[["data"]][["round_2"]][["id"]]),
                   rep(7L, nrow(z[["data"]][["round_2"]])))
  # Id order should be the same in Round 1 and Round 2
  expect_identical(z[["data"]][["round_1"]][["id"]],
                   z[["data"]][["round_2"]][["id"]])
  # Print object
  expect_snapshot(z)
})

# Test get_col_names()----
test_that("Generates correct column names", {
  expect_identical(get_col_names(c("var1", "var2", "var3"),
                                 c("1p", "3p", "4p")),
                   c("id",
                     "var1_best",
                     "var2_min", "var2_max", "var2_best",
                     "var3_min", "var3_max", "var3_best", "var3_conf"))
})

# Test get_labels()----
test_that("Generates correct labels", {
  ## 1 Variable----
  # 1 point elicitation
  expect_identical(get_labels(n = 1,
                              elic_types = "1p"),
                   "best")
  # 3 point elicitation
  expect_identical(get_labels(n = 1,
                              elic_types = "3p"),
                   c("min", "max", "best"))
  # 4 point elicitation
  expect_identical(get_labels(n = 1,
                              elic_types = "4p"),
                   c("min", "max", "best", "conf"))

  ## 2 Variables----
  # Same elicitation types
  expect_identical(get_labels(n = 2,
                              elic_types = c("3p", "3p")),
                   c("min", "max", "best", "min", "max", "best"))
  # Same elicitation types recycling `elic_type`
  expect_identical(get_labels(n = 2,
                              elic_types = "3p"),
                   c("min", "max", "best", "min", "max", "best"))
  # Different elicitation types
  expect_identical(get_labels(n = 2,
                              elic_types = c("1p", "3p")),
                   c("best", "min", "max", "best"))
  # Different elicitation types recycling `elic_type`
  expect_identical(get_labels(n = 2,
                              elic_types = "3p"),
                   c("min", "max", "best", "min", "max", "best"))
})

# Test stand_names()----
test_that("Names are standardised", {
  # Capital letters are changed to lower case
  expect_identical(stand_names(c("JaneDoe", "JohnSmith")),
                   c("janedoe", "johnsmith"))
  # White spaces are removed
  expect_identical(stand_names(c("Jane Doe", "John J Smith")),
                   c("janedoe", "johnjsmith"))
  # Punctuation is removed
  expect_identical(stand_names(c("J. Doe", "J, J_Smith")),
                   c("jdoe", "jjsmith"))
})

# Test hash_names()----
test_that("Names are converted to short sha1 hashes", {
  # The function is vectorised and returns strings with 7 characters
  x <- hash_names(c("Jane Doe", "John Smith"))
  expect_length(x, 2)
  expect_identical(nchar(x), c(7L, 7L))
})

# Test clean_gs_data()----
test_that("Data are cleaned", {
  # Column with timestamps are removed
  x <- data.frame(a = rep(Sys.time(), 3),
                  b = letters[1:3],
                  c = c("0.9", "0,8", "0.7"),
                  stringsAsFactors = FALSE) |>
    clean_gs_data()
  expect_length(x, 2)
  expect_named(x, c("b", "c"))
  # First column is not converted to double (it should contain the names)
  expect_type(x[["b"]], "character")
  expect_type(x[["c"]], "double")

  # Columns containing lists are converted to a numeric vector
  x <- data.frame(a = letters[1:5],
                  b = 1:5) |>
    dplyr::mutate(b = as.list(b)) |>
    clean_gs_data()
  expect_type(x[["a"]], "character")
  expect_identical(x[["b"]], as.numeric(1:5))
  expect_vector(x[["b"]], ptype = double(), size = 5)

  # In column containing mixed decimal separators, commas are replaced with
  # periods and then characters are converted to numeric
  x <- data.frame(a = letters[1:3],
                  b = c("0.9", "0,8", "0.7"),
                  stringsAsFactors = FALSE) |>
    clean_gs_data()
  expect_type(x[["a"]], "character")
  expect_identical(x[["b"]], c(0.9, 0.8, 0.7))
  expect_vector(x[["b"]], ptype = double(), size = 3)
})

# Test min_max_best()----
test_that("Values are ordered", {
  expect_identical(min_max_best(c(0.9, 0.7, 0.5)), c(0.5, 0.9, 0.7))
})

# Test is_not_min_max_best()----
test_that("Output is correct", {
  expect_true(is_not_min_max_best(c(0.9, 0.7, 0.5)))
  expect_false(is_not_min_max_best(c(0.5, 0.9, 0.7)))
})

test_that("Round harmonisation preserves missing estimates", {
  obj <- cont_start(var_names = c("var1", "var2", "var3"),
                    var_types = "ZNp",
                    elic_types = "134",
                    experts = 6,
                    verbose = FALSE)
  y <- round_1[-1, ]
  z <- round_2
  z[1, 3:5] <- NA

  # an expert is absent in round 1.
  # an expert skips a variable in round 2.
  expect_snapshot(out <- cont_add_data(obj,
                                       y,
                                       round = 1,
                                       anonymise = FALSE,
                                       verbose = FALSE))

  expect_snapshot(out <- cont_add_data(out,
                                       z,
                                       round = 2,
                                       anonymise = FALSE,
                                       verbose = FALSE))

  data2 <- cont_get_data(out, round = 2)
  data1 <- cont_get_data(out, round = 1)
  expected_y <- z[!z[["name"]] %in% y[["name"]], ]
  expected_y[, 2:9] <- NA
  expected_y <- rbind(y, expected_y)
  names(expected_y)[1] <- "id"
  expected_z <- z
  names(expected_z)[1] <- "id"
  expected_z <- expected_z[match(expected_y[["id"]], expected_z[["id"]]), ]

  expect_identical(data1, expected_y)
  expect_identical(data2, expected_z)

  # an expert is absent in round 1.
  # another expert is absent in round 1.
  # an expert skips a variable in round 2 for an id present in round 1.

  y <- round_1[-1, ]
  z <- round_2
  z[round_2[["name"]] %in% y[["name"]], ][1, 3:5] <- NA
  idy <- which(z[["name"]] %in% z[["name"]][round_2[["name"]] %in% y[["name"]]])
  z <- z[-idy[2], ]

  expect_snapshot(out <- cont_add_data(obj,
                                       y,
                                       round = 1,
                                       anonymise = FALSE,
                                       verbose = FALSE))

  expect_snapshot(out <- cont_add_data(out,
                                       z,
                                       round = 2,
                                       anonymise = FALSE,
                                       verbose = FALSE))

  data2 <- cont_get_data(out, round = 2)
  data1 <- cont_get_data(out, round = 1)
  expected_y <- z[!z[["name"]] %in% y[["name"]], ]
  expected_y[, 2:9] <- NA
  expected_y <- rbind(y, expected_y)
  names(expected_y)[1] <- "id"
  expected_z <- y[!y[["name"]] %in% z[["name"]], ]
  expected_z[, 2:9] <- NA
  expected_z <- rbind(z, expected_z)
  names(expected_z)[1] <- "id"
  expected_z <- expected_z[match(expected_y[["id"]], expected_z[["id"]]), ]

  expect_identical(data1, expected_y)
  expect_identical(data2, expected_z)
})

test_that("All experts absent from Round 2 receive missing estimates", {
  obj <- cont_start(var_names = c("var1", "var2", "var3"),
                    var_types = "ZNp",
                    elic_types = "134",
                    experts = 6,
                    verbose = FALSE)

  # 1 expert missing
  y <- round_1[-1, ]
  expect_snapshot(out <- cont_add_data(obj,
                                       y,
                                       round = 1,
                                       anonymise = FALSE,
                                       verbose = FALSE))

  # 2 experts missing but not the same one as in round_1
  z <- round_2
  z[round_2[["name"]] %in% y[["name"]], ][1, 3:5] <- NA
  idy <- which(z[["name"]] %in% z[["name"]][round_2[["name"]] %in% y[["name"]]])
  z <- z[-idy[2:3], ]

  expect_snapshot(out <- cont_add_data(out,
                                       z,
                                       round = 2,
                                       anonymise = FALSE,
                                       verbose = FALSE))

  data2 <- cont_get_data(out, round = 2)
  data1 <- cont_get_data(out, round = 1)
  expected_y <- z[!z[["name"]] %in% y[["name"]], ]
  expected_y[, 2:9] <- NA
  expected_y <- rbind(y, expected_y)
  names(expected_y)[1] <- "id"
  expected_z <- y[!y[["name"]] %in% z[["name"]], ]
  expected_z[, 2:9] <- NA
  expected_z <- rbind(z, expected_z)
  names(expected_z)[1] <- "id"
  expected_z <- expected_z[match(expected_y[["id"]], expected_z[["id"]]), ]

  expect_identical(data1, expected_y)
  expect_identical(data2, expected_z)
})

test_that("Anonymisation across continuous rounds", {
  x <- cont_start(var_names = c("var1", "var2", "var3"),
                  var_types = "ZNp",
                  elic_types = "134",
                  experts = 6,
                  verbose = FALSE)
  x <- cont_add_data(x, round_1, round = 1, anonymise = FALSE, verbose = FALSE)
  expect_false(attr(x[["data"]], "anonymise"))
  expect_snapshot(cont_add_data(x, round_2, round = 2), error = TRUE)
  out <- cont_add_data(x, round_2, round = 2, anonymise = FALSE,
                       verbose = FALSE)
  expect_false(attr(out[["data"]], "anonymise"))
  expect_snapshot(cont_add_data(out, round_2, round = 2, anonymise = FALSE),
                  error = TRUE)
  y <- round_2
  y$var1_best[1] <- 12
  out <- cont_add_data(out, y, round = 2, anonymise = FALSE,
                       overwrite = TRUE, verbose = FALSE)
  expect_identical(cont_get_data(out, round = 1), cont_get_data(x, round = 1))
  second <- cont_get_data(out, round = 2)
  expect_identical(as.double(second$var1_best[second$id == y$name[1]]), 12)
})
