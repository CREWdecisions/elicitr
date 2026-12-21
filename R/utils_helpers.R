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
omogenise_datasets <- function(x, data, round, topic = NULL) {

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

  aligned <- align_experts(other_data, x, data, topic, round)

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

#' Check if rescaling needed and if NA present
#'
#' @param data the data to be checked.
#' @param idx the indices of the experts.
#' @param var_type the variable type
#'
#' @returns a logical indicating if rescaling is needed.
#' @noRd
#'
#' @author Maude Vernet
check_resc_na <- function(data, idx, var_type = var_type) {
  if (anyNA(data)) {
    has_na <- which(rowSums(is.na(data)) > 0)
    idx <- setdiff(idx, has_na)
  }

  needs_resc <- FALSE
  if (var_type == "p") {
    needs_resc <- any(data[["min"]][idx] < 0) || any(data[["max"]][idx] > 1)
  } else if (var_type %in% c("N", "s")) {
    needs_resc <- any(data[["min"]][idx] < 0)
  } else if (var_type %in% c("z", "r")) {
    needs_resc <- any(data[["max"]][idx] >= 0)
  }

  needs_resc
}

#' Restrain and constrain data
#'
#' @param data the data to be checked.
#' @param idx the indices of the experts.
#' @param verbose logical, if TRUE it prints informative messages.
#' @param var_type the variable type
#' @param elic_type character string with the elicitation type.
#' @param scale_conf numeric, the scale factor for the confidence interval.
#' @param var character string with the variable name.
#'
#' @returns a logical indicating if rescaling is needed.
#' @noRd
#'
#' @author Maude Vernet
constrain_rescale_data <- function(data,
                                   idx,
                                   verbose,
                                   elic_type,
                                   scale_conf,
                                   var,
                                   var_type = var_type) {
  if (elic_type == "4p") {
    # Rescale min and max
    data <- rescale_data(data, scale_conf)

    needs_resc <- check_resc_na(data = data, idx = idx, var_type = var_type)

    if (var_type == "p" && needs_resc) {

      data[["min"]] <- pmax(0, pmin(1, data[["min"]]))
      data[["max"]] <- pmax(0, pmin(1, data[["max"]]))

      if (verbose) {
        fn <- as.list(sys.call(-1))[[1]]

        warn <- "Some probability estimates that were rescaled using \\
               {.arg scale_conf} had to be constrained between {.val {0}} \\
               and {.val {1}} because rescaling made them bypass these bounds."
        cli::cli_warn(c("!" = warn,
                        " " = "See the {.field scale_conf} section in the \\
                             help page for {.fn elicitr::{fn}} for more \\
                             information."))
      }
    }

    if (var_type %in% c("N", "s") && needs_resc) {
      data[["min"]] <- pmax(0, data[["min"]])

      if (verbose) {
        fn <- as.list(sys.call(-1))[[1]]

        warn <- "Some positive estimates that were rescaled using \\
               {.arg scale_conf} had to be constrained to a minimum value of \\
               {.val {0}} because rescaling made them have a negative minimum."
        cli::cli_warn(c("!" = warn,
                        " " = "See the {.field scale_conf} section in the \\
                             help page for {.fn elicitr::{fn}} for more \\
                             information."))
      }
    }

    if (var_type %in% c("z", "r") && needs_resc) {
      data[["max"]] <- pmin(0, data[["max"]])

      if (verbose) {
        fn <- as.list(sys.call(-1))[[1]]

        warn <- "Some positive estimates that were rescaled using \\
               {.arg scale_conf} had to be constrained to a maximum value of \\
               {.val {0}} because rescaling made them have a positive maximum."
        cli::cli_warn(c("!" = warn,
                        " " = "See the {.field scale_conf} section in the \\
                             help page for {.fn elicitr::{fn}} for more \\
                             information."))
      }
    }

    if (verbose) {
      cli::cli_alert_success("Rescaled min and max based on confidence \\
                              estimates for variable {.val {var}}.")
    }
  }

  data
}

#' Align the experts.
#'
#' @param other_data object containing the data of the round to compare
#' @param x object containing data from Round 1.
#' @param data tibble containing data from the new round.
#' @param topic character, the topic for cat variables.
#' @param round character, which round is being uploaded.
#'
#' @return A list with two elements, one containing the omogenised data for
#' Round 1, and the other containing the omogenised data for Round 2.
#' @noRd
#'
#' @author Sergio Vignali and Maude Vernet
align_experts <- function(other_data, x, data, topic, round) {

  experts <- x[["experts"]]

  ####start here
  type <- ifelse(is.null(topic), "cont", "cat")

  add_function <- paste0(type, "_add_data")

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
        cli::cli_alert_info("The dataset in {.val Round {round}} has \\
                             {.val {n}} {.cls id} not present in \\
                             {.val Round {3 - round}}. \\
                             {.cls id} added to {.val Round {3 - round}} with \\
                             {.val {NA}} values.")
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
        data[data[["id"]] %in% r2_diff_ids, -1] <- NA
        data <- add_nas_rows(data,
                             x[["experts"]])

        warn <- "The dataset in {.val Round {round}} has {.val {n}} \\
                 {.cls id} not present in {.val Round {3 - round}}. \\
                 {.cls id} added to {.val Round {3 - round}} with {.val NA} \\
                 values but could be typo{?s} in the raw data."
        info <- "Check raw data and if you want to update the dataset in \\
                 {.val Round {round}} use {.fn elicitr::{add_function}} \\
                 with {.code overwrite = TRUE}."
        if (is.null(topic) || n > 0) {
          cli::cli_warn(c(warn,
                          "i" = info))
        }

        list(other_data = x[["data"]][[other_data]],
             round_data = data)
      } else {
        total_experts <- length(other_data_ids) - r1_nas + n
        text <- "Impossible to combine {.val Round {3 - round}} and \\
                 {.val Round {round}} datasets:"
        error <- "{.val Round {round}} has {.val {n}} {.cls id} not \\
                  present in {.val Round {3 - round}}."
        error2 <- "This brings the total number of expert to \\
                   {.val {total_experts}} while {.arg experts} was set to \\
                   {.val {experts}} in {.fn elicitr::{type}_start}."
        info <- "Check raw data. Either modify the metadata using \\
                 {.fn elicitr::{type}_start} with {.arg experts} = \\
                 {.val {total_experts}} and reupload the data for both \\
                 rounds, or modify the dataset manually and upload it again \\
                 with {.fn elicitr::{type}_add_data}."
        cli::cli_abort(c(text,
                         "x" = error,
                         " " = error2,
                         "i" = info),
                       call = rlang::caller_env(n = 2))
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

        fn <- as.list(sys.call(-2))[[1]]

        missing <- setdiff(data[["id"]], x[["data"]][[other_data]][["id"]])
        text <- "Automatic match between the dataset in \\
                 {.val Round {3 - round}} and {.val Round {round}} is \\
                 not possible:"
        error <- "{.val Round {round}} has {.val {1}} {.cls id} not \\
                  present in {.val Round {3 - round}} and {.val {n_diff}} \\
                  entries with NAs."
        error2 <- "The {.cls id} not present in {.val Round {3 - round}} \\
                   {?is/are} {.val {missing}}."
        cli::cli_abort(c(text,
                         "x" = error,
                         " " = error2,
                         "i" = "Check raw data. See {.fn elicitr::{fn}} for \\
                                more information."),
                       call = rlang::caller_env(n = 2))
      }

      data[data[["id"]] == mis_in_other_data, "id"] <- mis_in_round_data
      data <- dplyr::rows_upsert(x[["data"]][[other_data]], data,
                                 by = "id")

      warn <- "Dataset for {.val Round {round}} has {.val {1}} {.cls id} \\
               not present in {.val Round {3 - round}}. This is considered a \\
               typo by expert {.val {mis_in_round_data}} in \\
               {.val Round {round}} and the {.cls id} has been replaced."

      info <- "Check raw data and if you want to update the dataset in \\
               {.val Round {round}} use {.fn elicitr::{type}_add_data} \\
               with {.code overwrite = TRUE}."
      if (!is.null(topic)) info <- "Check the expert IDs in the raw data."
      cli::cli_warn(c("!" = warn,
                      "i" = info))

      list(other_data = x[["data"]][[other_data]],
           round_data = data)
    } else {
      fn <- as.list(sys.call(-2))[[1]]
      # More than 1 id present in round_data is not in other_data
      missing <- setdiff(data[["id"]], x[["data"]][[other_data]][["id"]])
      text <- "Automatic match between the dataset in \\
               {.val Round {3 - round}} and {.val Round {round}} is not \\
               possible:"
      error <- "{.val Round {round}} has {.val {n}} {.cls id} not \\
                present in {.val Round {3 - round}}."
      error2 <- "The {.cls id} not present in {.val Round {3 - round}} are \\
                {.val {missing}}."
      cli::cli_abort(c(text,
                       "x" = error,
                       " " = error2,
                       "i" = "Check raw data. See {.fn elicitr::{fn}} for \\
                                more information."),
                     call = rlang::caller_env(n = 2))
    }
  }

  aligned
}
