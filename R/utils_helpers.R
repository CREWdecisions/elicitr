#' check_anonymise_round
#'
#' `check_anonymise_round()` is used to check that anonymised is used for both
#'  rounds
#'
#' @param x object containing data from Round 1.
#' @param anonymise whether to anonymise the data for round 2.
#' @param type whether it is categorical or continuous data.
#'
#' @return An error if anonymise is not the same for both rounds
#' @noRd
#'
#' @author Maude Vernet
check_anonymise_round <- function(x, anonymise, type) {
  anonymise_attr <- attr(x, "anonymise", exact = TRUE)
  if (anonymise_attr != anonymise) {
    fn <- as.list(sys.call(-2))[[1]]
    fn1 <- paste0(type, "_add_data")
    cli::cli_abort(c("Rounds loaded previously with \\
                      {.code anonymise = {anonymise_attr}}. Use the same \\
                      setting for this round.",
                      "x" = "Reload the data for using {.fn elicitr::{fn1}} \\
                      with  {.code anonymise = {anonymise_attr}}.",
                     "i" = "See {.fn elicitr::{fn}}"),
                   call = rlang::caller_env(n = 2))
  }
}
#' Omogenise datasets
#'
#' `omogenise_datasets()` is used to omogenise the data in Round 1 and Round 2.
#'
#' @param x object containing data from Round 1.
#' @param data tibble containing data from the new round.
#'
#' @return A list with two elements, one containing the omogenised data for
#' Round 1, and the other containing the omogenised data for Round 2.
#' @noRd
#'
#' @author Sergio Vignali and Maude Vernet
omogenise_datasets <- function(x, data, topic = NULL, round) {

  experts <- x[["experts"]]

    round_data <- ifelse(round == 1, "round_1", "round_2")
    other_data <- ifelse(round == 2, "round_1", "round_2")

  if (!is.null(topic)) {
    # make a one row per expert df like for cont data.
    # Save the full response tables. Match one row per expert below.
    rounds <- x[["data"]][[topic]]
    rounds[[round_data]] <- data
    x[["data"]] <- lapply(rounds, function(responses) {
      ids <- unique(responses$id[!is.na(responses$id)])
      tibble::tibble(id = ids, submitted_id = ids)
    })
    if (nrow(x[["data"]][[other_data]]) < experts) {
      x[["data"]][[other_data]] <- add_nas_rows(x[["data"]][[other_data]],
                                                experts)
    }
    data <- x[["data"]][[round_data]]
  }

  type <- ifelse(is.null(topic), "cont", "cat")

  add_function <- paste0(type, "_add_data")
  start_function <- paste0(type, "_start")

  nrow_other_data <- nrow(x[["data"]][[other_data]])
  nrow_round_data <- nrow(data)
  n_diff <- nrow_other_data - nrow_round_data
  all_ids <- union(x[["data"]][[other_data]][["id"]], data[["id"]])

  other_data_has_nas <- anyNA(x[["data"]][[other_data]][["id"]])


  aligned <- if (other_data_has_nas) {
    other_data_ids <- x[["data"]][[other_data]][["id"]]
    round_data_ids <- data[["id"]]
    r1_diff_ids <- setdiff(round_data_ids, other_data_ids)
    r2_diff_ids <- setdiff(other_data_ids, round_data_ids) |>
      stats::na.omit()
    round_data_has_nas <- length(data[["id"]]) < x[["experts"]]

    # Check if all non NA id in other_data are also in round_data
    if (all(stats::na.omit(other_data_ids) %in% round_data_ids)) {

      data_all <- dplyr::rows_upsert(x[["data"]][[other_data]], data,
                                     by = "id")
      data <- data_all[rowSums(is.na(data_all)) != ncol(data_all), ]

      r1_na_idx <- which(is.na(other_data_ids))
      selection <- r1_na_idx[seq_along(r1_diff_ids)]
      x[["data"]][[other_data]][["id"]][selection] <- r1_diff_ids

      if (round_data_has_nas) {
        data <- add_nas_rows(data,
                             x[["experts"]])
      }

      n <- length(r1_diff_ids)
      if (is.null(topic) || n > 0L) {
        cli::cli_alert_info("The dataset in {.val Round {round_data}} has \\
                             {.val {n}} {.cls id} not present in \\
                             {.val Round {other_data}}. \\
                             Th{?is/ese} {.cls id} ha{?s/ve} been added to \\
                             {.val Round {other_data}} with {.val {NA}} \\
                             values.")
      }

      list(other_data = x[["data"]][[other_data]],
           round_data = data)
    } else {
      r1_na_idx <- which(is.na(other_data_ids))
      n <- length(r1_diff_ids)
      r1_nas <- sum(is.na(other_data_ids))

      if (r1_nas >= length(r1_diff_ids)) {
        data_all <- dplyr::rows_upsert(x[["data"]][[other_data]], data,
                                       by = "id")
        data <- data_all[rowSums(is.na(data_all)) != ncol(data_all), ]

        selection <- r1_na_idx[seq_along(r1_diff_ids)]
        x[["data"]][[other_data]][["id"]][selection] <- r1_diff_ids
        r2_na_idx <- which(is.na(round_data_ids))
        data[data[["id"]] %in% r2_diff_ids, -1] <- NA
        data <- add_nas_rows(data,
                             x[["experts"]])

        warn <- "The dataset in {.val Round {round_data}} has {.val {n}} \\
                 {.cls id} not present in {.val Round {other_data}}. \\
                 Th{?is/ese} {.cls id} ha{?s/ve} been added to \\
                 {.val Round {other_data}} with {.val NA} values but \\
                 could be typo{?s} in the raw data."
        info <- "Check raw data and if you want to update the dataset in \\
                 {.val Round {round_data}} use {.fn elicitr::{add_function}} \\
                 with {.code overwrite = TRUE}."
        if (!is.null(topic)) info <- "Check the expert IDs in the raw data."
        if (is.null(topic) || n > 0) {
          cli::cli_warn(c(warn, "i" = info))
        }

        list(other_data = x[["data"]][[other_data]],
             round_data = data)
      } else {
        total_experts <- length(other_data_ids) - r1_nas + n
        text <- "Impossible to combine {.val Round {other_data}} and \\
                 {.val Round {round_data}} datasets:"
        error <- "{.val Round {round_data}} has {.val {n}} {.cls id} not \\
                  present in {.val Round {other_data}}."
        error2 <- "This brings the total number of expert to \\
                   {.val {total_experts}} while {.arg experts} was set to \\
                   {.val {experts}} in {.fn elicitr::{type}_start}."
        info <- "Check raw data. Either modify the metadata using \\
                 {.fn elicitr::{type}_start} with {.arg experts} = \\
                 {.val {total_experts}} and reupload the data for both rounds,"
        info2 <- "or modify the dataset manually and upload it again with \\
                  {.fn elicitr::{type}_add_data}."
        cli::cli_abort(c(text,
                         "x" = error,
                         " " = error2,
                         "i" = info,
                         "y" = info2),
                       call = rlang::caller_env())
      }
    }
  } else {
    # No NAs in other_data and round_data has one row for each expert
    n <- length(all_ids) - nrow_other_data

    # All id of round_data are also in other_data ==> reorder data in round_data
    if (n == 0) {

      mis_in_round_data <- setdiff(x[["data"]][[other_data]][["id"]],
                                   data[["id"]])

      data <- dplyr::rows_upsert(x[["data"]][[other_data]], data,
                                 by = "id")

      # round_data could have less entries than experts ==> Fill with NAs
      if (length(mis_in_round_data) > 0) {
        data[data[["id"]] %in% mis_in_round_data, -1] <- NA
      }

      list(other_data = x[["data"]][[other_data]],
           round_data = data)

    } else if (n == 1) {
      # Same number of rows in other_data and round_data but one id different =>
      # Consider it as a typo and replace it with the one from other_data. Also
      # raise a warning.
      mis_in_other_data <- setdiff(data[["id"]],
                                   x[["data"]][[other_data]][["id"]])
      mis_in_round_data <- setdiff(x[["data"]][[other_data]][["id"]],
                                   data[["id"]])

      # round_data could have less entries than experts ==> Impossible match,
      # raise an error
      if (length(mis_in_round_data) > 0 && n_diff > 0) {

        fn <- as.list(sys.call(-1))[[1]]

        missing <- setdiff(data[["id"]], x[["data"]][[other_data]][["id"]])
        text <- "Automatic match between the dataset in \\
                 {.val Round {other_data}} and {.val Round {round_data}} is \\
                 not possible:"
        error <- "{.val Round {round_data}} has {.val {1}} {.cls id} not \\
                  present in {.val Round {other_data}} and {.val {n_diff}} \\
                  entries with NAs."
        error2 <- "The {.cls id} not present in {.val Round {other_data}} \\
                   {?is/are} {.val {missing}}."
        cli::cli_abort(c(text,
                         "x" = error,
                         " " = error2,
                         "i" = "Check raw data. See {.fn elicitr::{fn}} for \\
                                more information."),
                       call = rlang::caller_env())
      }

      data[data[["id"]] == mis_in_other_data, "id"] <- mis_in_round_data
      data <- dplyr::rows_upsert(x[["data"]][[other_data]], data,
                                 by = "id")

      warn <- "Dataset for {.val Round {round_data}} has {.val {1}} {.cls id} \\
               not present in {.val Round {other_data}}. This is considered a \\
               typo by expert {.val {mis_in_round_data}} in \\
               {.val Round {round_data}} and the {.cls id} has been replaced."

      info <- "Check raw data and if you want to update the dataset in \\
               {.val Round {round_data}} use {.fn elicitr::{type}_add_data} \\
               with {.code overwrite = TRUE}."
      if (!is.null(topic)) info <- "Check the expert IDs in the raw data."
      cli::cli_warn(c("!" = warn,
                      "i" = info))

      list(other_data = x[["data"]][[other_data]],
           round_data = data)
    } else {
      fn <- as.list(sys.call(-1))[[1]]
      # More than 1 id present in round_data is not in other_data ==> Raise an error
      missing <- setdiff(data[["id"]], x[["data"]][[other_data]][["id"]])
      text <- "Automatic match between the dataset in \\
               {.val Round {other_data}} and {.val Round {round_data}} is not \\
               possible:"
      error <- "{.val Round {round_data}} has {.val {n}} {.cls id} not \\
                present in {.val Round {other_data}}."
      error2 <- "The {.cls id} not present in {.val Round {other_data}} are \\
                {.val {missing}}."
      cli::cli_abort(c(text,
                       "x" = error,
                       " " = error2,
                       "i" = "Check raw data. See {.fn elicitr::{fn}} for \\
                                more information."),
                     call = rlang::caller_env())
    }
  }

  names(aligned) <- c(other_data, round_data)
  aligned <- aligned[c("round_1", "round_2")]

  if (is.null(topic)) {
    rounds <- aligned
  } else {

    # Expand matched expert IDs using each round's own options and categories.
    for (i in seq_along(rounds)) {
      roster <- aligned[[i]]
      panel <- roster$id[!is.na(roster$id)]
      submitted <- !is.na(roster$submitted_id)
      responses <- rounds[[i]]
      pos <- match(responses$id, roster$submitted_id[submitted])
      responses$id <- roster$id[submitted][pos]
      layout <- unique(responses[c("option", "category")])
      keys <- dplyr::cross_join(tibble::tibble(id = panel), layout)
      rounds[[i]] <- dplyr::left_join(keys,
                                      responses,
                                      by = c("id", "option", "category"))
    }
  }
  rounds
}
