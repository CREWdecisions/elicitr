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
  type <- ifelse(is.null(topic), "cont", "cat")

  other <- x[["data"]][[other_data]]
  other_ids <- other[["id"]]
  round_ids <- data[["id"]]

  # Identify experts missing from either round
  new_ids <- setdiff(round_ids, other_ids)
  missing_ids <- setdiff(other_ids, round_ids) |>
    stats::na.omit()

  na_idx <- which(is.na(other_ids))
  n <- length(new_ids)
  n_diff <- nrow(other) - nrow(data)

  # Placeholder rows available in the other round
  if (length(na_idx) > 0) {

    # More experts than expected across both rounds
    if (n > length(na_idx)) {

      total_experts <- length(other_ids) - length(na_idx) + n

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

    # Inform the user when new experts are added
    if (is.null(topic) || n > 0) {

      if (length(missing_ids) == 0) {

        cli::cli_alert_info("The dataset in {.val Round {round}} has \\
                             {.val {n}} {.cls id} not present in \\
                             {.val Round {3 - round}}. \\
                             {.cls id} added to {.val Round {3 - round}} with \\
                             {.val {NA}} values.")

      } else {

        warn <- "The dataset in {.val Round {round}} has {.val {n}} \\
                 {.cls id} not present in {.val Round {3 - round}}. \\
                 {.cls id} added to {.val Round {3 - round}} with {.val NA} \\
                 values but could be typo{?s} in the raw data."
        info <- "Check raw data and if you want to update the dataset in \\
                 {.val Round {round}} use {.fn elicitr::{type}_add_data} \\
                 with {.code overwrite = TRUE}."

        cli::cli_warn(c(warn,
                        "i" = info))
      }
    }

  } else if (n > 0) {

    # No placeholder rows available and automatic matching is impossible
    if (n > 1 || n_diff > 0) {

      fn <- as.list(sys.call(-2))[[1]]

      text <- "Automatic match between the dataset in \\
               {.val Round {3 - round}} and {.val Round {round}} is not \\
               possible:"

      if (n == 1) {

        error <- "{.val Round {round}} has {.val {1}} {.cls id} not \\
                  present in {.val Round {3 - round}} and {.val {n_diff}} \\
                  entries with NAs."
        error2 <- "The {.cls id} not present in {.val Round {3 - round}} \\
                   {?is/are} {.val {new_ids}}."

      } else {

        error <- "{.val Round {round}} has {.val {n}} {.cls id} not \\
                  present in {.val Round {3 - round}}."
        error2 <- "The {.cls id} not present in {.val Round {3 - round}} are \\
                   {.val {new_ids}}."
      }

      cli::cli_abort(c(text,
                       "x" = error,
                       " " = error2,
                       "i" = "Check raw data. See {.fn elicitr::{fn}} for \\
                              more information."),
                     call = rlang::caller_env(n = 2))
    }

    # One different ID and the same number of experts in both rounds
    # Assume a typo and replace the ID
    data[data[["id"]] == new_ids, "id"] <- missing_ids

    warn <- "Dataset for {.val Round {round}} has {.val {1}} {.cls id} \\
             not present in {.val Round {3 - round}}. This is considered a \\
             typo by expert {.val {missing_ids}} in \\
             {.val Round {round}} and the {.cls id} has been replaced."

    info <- "Check raw data and if you want to update the dataset in \\
             {.val Round {round}} use {.fn elicitr::{type}_add_data} \\
             with {.code overwrite = TRUE}."

    if (!is.null(topic)) info <- "Check the expert IDs in the raw data."

    cli::cli_warn(c("!" = warn,
                    "i" = info))

    # The missing ID has now been matched
    missing_ids <- NULL
  }

  # Align both datasets
  data <- dplyr::rows_upsert(other, data, by = "id")

  if (length(na_idx) > 0) {

    # Remove empty placeholder rows
    data <- data[rowSums(is.na(data)) != ncol(data), ]

    # Add new expert IDs to the other round
    selection <- na_idx[seq_along(new_ids)]
    other[["id"]][selection] <- new_ids

    # Add remaining placeholder rows
    if (nrow(data) < experts) {
      data <- add_nas_rows(data, experts)
    }
  }

  # Replace estimates of experts absent from the incoming round with NAs
  if (length(missing_ids) > 0) {
    data[data[["id"]] %in% missing_ids, -1] <- NA
  }

  aligned <- list(other_data = other,
                  round_data = data)

  aligned
}
