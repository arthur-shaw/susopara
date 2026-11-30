#' Find paradata files
#' 
#' Return path(s) of paradata files found target path.
#' 
#' @param dir Character. Directory to scan for paradata files
#' @param file_pattern Character. Default value is SuSo's default file name.
#' @param recurse Boolean. Default value assumes that `dir` is parent diectory
#' that contains child directories that contain the paradata.
#' 
#' @return Character vector of paths to paradata file(s).
#' 
#' @importFrom fs dir_ls
#' @importFrom cli cli_abort
#' 
#' @export
find_paradata <- function(
    dir,
    file_pattern = "paradata\\.tab",
    recurse = TRUE
) {

    # scan for paradata files
    paradata_file_paths <- fs::dir_ls(
        path = dir,
        type = "file",
        regexp = file_pattern,
        recurse = recurse
    )

    # return either paths or an error if no files found
    if (length(paradata_file_paths) == 0) {
        cli::cli_abort(
            message = c(
                "No paradata files found",
                "*" = "Check that {.var path} is correct.",
                "*" = "Check whether {.var recurse} scans child directories."
            )
        )
    } else {
        return(paradata_file_paths)
    }

}

#' Read pardata file(s) from disk
#' 
#' Reads paradata file(s) using a fast method
#' 
#' @param file Character vector. One or more full path to paradata file(s).
#' 
#' @return Data table
#' 
#' @importFrom data.table fread
#' @importFrom purrr map
#' @importFrom tidytable bind_rows
#' 
#' @export 
read_paradata <- function(file) {

    # check that file exists
    # if not, fail with error

    # ingest paradata into a list of data.tables
    para_dt_list <- purrr::map(
        .x = file,
        .f = ~ data.table::fread(
            input = .x, 
            encoding = "UTF-8"
        )
    )

    # consolidate list of data.tables into a single data.table
    para_dt <- tidytable::bind_rows(para_dt_list)

    return(para_dt)

}

#' Parse paradata file
#' 
#' Transforms paradata into a more usable format by splitting the `parameters` into its constituent pieces: `variable`, `value`, and `row`
#' 
#' @param dt Data table or data frame
#' 
#' @return Data table of paradata with new columns that expand `parameters`:
#' `variable`, `value`, `row`. `gps_source`, and `gps_mode`.
#' 
#' @import data.table
#' @importFrom lubridate ymd_hms
#' 
#' @export 
parse_paradata <- function(dt) {

    # avoid R CMD check warning by binding variable name to NULL
    parameters <- time <- timestamp <- timestamp_utc <- event <- value <- NULL

    # check that is data.table
    # if not, convert to data.table and issue message to that effect
    if (!data.table::is.data.table(dt)) {
        dt <- data.table::as.data.table(dt)
    }

    # split the `parameters` column into its constituent pieces, where field:
    # values are separated by `||`
    # names are those in the vector below

    # step 0: specify the field names in their order
    # these will be used below to name columns created by splitting `parameters`
    # the columns need to be first created and then named because the number
    # of columns will vary depending on the SuSo version used for export
    # and the present of GPS questions
    part_names <- c(
        # core fields
        "variable", "value", "row",
        # GPS provider fields added in SuSo 26.09,
        # present for GPS questions only
        # and may be absent if files does not contain GPS
        "gps_source", "gps_mode"
    )

    # step 1: split `parameters` by `||`
    # setting `||` as a fixed literal delimiter rather than a regex pattern
    # returning a list of column vectors
    parts <- data.table::tstrsplit(
        dt[["parameters"]],
        split = "||",
        fixed = TRUE
    )

    # step 2: count the number of parts split from `parameters`
    # that is, the number of vectors in the list `parts`
    # this may be the 3 core fields or 5 total fields
    # depending on th paradata version and content
    n_parts <- length(parts)

    # step 3: inserting `parts` derived from `parameters` as new named, columns
    # LHS: an expr yielding the the names of the fields present in `parameters`
    # as the first N names from `part_names`
    # RHS: value of the `parts` list of vectors split from `parameters`
    dt[, (part_names[seq_len(n_parts)]) := parts]

    # step 4: creating columns of NA values for any fields not present,
    # thereby ensuring that returned data always have the same columns
    for (col in setdiff(part_names, names(dt))) {
        dt[, (col) := NA_character_]
    }

    # correctly recognize 2nd part of param in AnswerRemoved events as row index
    # set row as value; set value as NA
    dt[event == "AnswerRemoved" & !is.na(value), row := value]
    dt[event == "AnswerRemoved", value := NA]

    # convert timestamp into time
    # note: accommodate different names for the event timestamp column
    col_names <- names(dt)
    # older file schema, prior to 21.09 (?)
    if ("timestamp" %in% col_names) {
        dt <- dt[, time := lubridate::ymd_hms(as.character(timestamp))]
    # current file schema
    } else if ("timestamp_utc" %in% col_names) {
        dt <- dt[, time := lubridate::ymd_hms(as.character(timestamp_utc))]
    }

    return(dt)

}

#' Calculate time between active paradata events
#' 
#' Computes duration as the difference between the timestamps of active events. To do so, this subsets to active events, computes durations, and handles some edge cases.
#' 
#' Determines active event durations by:
#' 
#' - Filtering out passive and non-interview events
#' - Computing difference between active events
#' 
#' Passive events include:
#' 
#' - Events of the following types in `event`: c("ApproveByHeadquarter", "ApproveBySupervisor", "ClosedBySupervisor", "KeyAssigned", "OpenedBySupervisor", "QuestionDeclaredInvalid", "QuestionDeclaredValid", "ReceivedByInterviewer", "ReceivedBySupervisor", "RejectedByHeadquarter", "RejectedBySupervisor", "SupervisorAssigned", "TranslationSwitched", "UnapproveByHeadquarters", "VariableDisabled", "VariableSet")
#' - Pauses in the interview--that is, time between `Pause` and `Resume` events
#' - End and resumption of the interview--that is between events and `Restarted` or between `Restarted` and an event
#' 
#' All other events are considered active
#' 
#' @param dt Data table of the form produced by `parse_paradata`.
#' 
#' @return Data table of active events with two new columns: `elapsed_sec` and `elapsed_min`
#' 
#' @importFrom assertthat assert_that
#' @importFrom glue glue glue_collapse
#' @import data.table
#' 
#' @export 
calc_time_btw_active_events <- function(dt) {

    # avoid R CMD check warning by binding variable name to NULL
    role <- event <- elapsed_sec <- time <- interview__id <- elapsed_min <- NULL

    # check inputs
    # `df` has expected columns
    columns_expected_old <- c("interview__id", "order", "event", "responsible", "role", "timestamp", "offset", "parameters", "variable", "value", "row", "time")
    columns_expected_new <- c("interview__id", "order", "event", "responsible", "role", "timestamp_utc", "tz_offset", "parameters", "variable", "value", "row", "time")
    columns_found <- names(dt)
    assertthat::assert_that(
        (
            all(columns_expected_old %in% columns_found) |
            all(columns_expected_new %in% columns_found)
        ),
        msg = glue::glue(
            "The paradata is missing some expected columns\n",
            "Columns expected:\n", 
            "- For files from SuSo 21.09 and earlier", glue::glue_collapse(columns_expected_old, sep = ", "), "\n", 
            "- For files after SuSo 21.09", glue::glue_collapse(columns_expected_new, sep = ", "), "\n", 
            "Columns found: ", glue::glue_collapse(columns_found, sep = ", ") 
        ) 
    )

    # check that is data.table
    # if not, convert to data.table and issue message to that effect
    if (!is.data.table(dt)) {
        dt <- as.data.table(dt)
    }

    # determine how the actor's role is stored
    # so that filtering can be done correctly below
    how_role_stored <- data.table::fcase(
        "1" %in% dt$role, 1,
        "Interviewer" %in% dt$role, 2
    )

    # compile the types of events to exclude
    excluded_events <- c(
        "ApproveByHeadquarter",
        "ApproveBySupervisor",
        "ClosedBySupervisor",
        "KeyAssigned",
        "OpenedBySupervisor",
        "QuestionDeclaredInvalid",
        "QuestionDeclaredValid",
        "ReceivedByInterviewer",
        "ReceivedBySupervisor",
        "RejectedByHeadquarter",
        "RejectedBySupervisor",
        "SupervisorAssigned",
        "TranslationSwitched",
        "UnapproveByHeadquarters",	
        "VariableDisabled",
        "VariableSet"
    )

    # limit to actions by the interview or an unknown actor
    if (how_role_stored == 1) {
        dt <- dt[role %in% c(0, 1),]
    } else if (how_role_stored == 2) {
        dt <- dt[role == "Interviewer",]
    }

    # remove non-interview events
    dt <- dt[!event %in% excluded_events,]
    
    # compute elapsed time between each event as difftime expressed in seconds
    dt <- dt[, elapsed_sec := time - data.table::shift(time, type = "lag"), by = interview__id]

    # write durations to 0 for time intervals that aren't of meaningful time spans
    dt <- dt[
        # between pause and resume
        (event == "Resumed" & data.table::shift(event, type = "lag") == "Paused"), elapsed_sec := 0, by = interview__id][
        # time between event and resumed (i, e., when "Paused" event missing)
        event == "Resumed", elapsed_sec := 0, by = interview__id][
        # time between pause and next event (i.e., when "Resumed" event missing)
        data.table::shift(event, type = "lag") == "Paused", elapsed_sec := 0, by = interview__id][
        # time between an event and pause (i.e., assume time between last active event and pause is not active)
        event == "Paused", elapsed_sec := 0, by = interview__id][
        # remove time between event and Restarted or between restarting and event
        (event == "Restarted" | data.table::shift(event, type = "lag") == "Restarted"), elapsed_sec := 0, by = interview__id]

    # convert elaped time to numeric and compute time in minutes
    dt <- dt[, 
        elapsed_sec := as.numeric(elapsed_sec)][,
        elapsed_min := elapsed_sec/60]

    return(dt)

}

#' Summarize answer changes
#'
#' Produces a data frame that summarizes both the frequency and details of answer changes.
#' An answer change may involve one, many, or a combination of the following interviewer actions: answer changed, answer removed.
#' The summary reduces the answer change events for a question into a formatted string of the following format:
#' `(order) (+/-) value`, where `order` is the event order number in the paradata,
#' `(+/-)` indicates an addition/change (`(+)`) or a deletion (`(-)`),
#' and `value` shows answer value(s) due to that event.
#' The summary will consist of several such event blocks separated by a semi-colon (i.e., `;`).
#'
#' @param df Data frame that is Survey Solutions' paradata
#'
#' @return Data frame.
#'
#' @importFrom dplyr `%>%` filter group_by ungroup summarize n_distinct mutate
#' @importFrom rlang .data
#' @importFrom stringr str_detect
#' @importFrom tidyr separate
#' @importFrom glue glue glue_collapse
#'
#' @export
summarize_answer_changes <- function(df) {

    # check inputs
    # find expected column names

    summary <- df %>%
        # limit answers being set and variables recorded
        dplyr::filter(
            .data$event == "AnswerSet" &
            stringr::str_detect(.data$parameters, "^.+(?=\\|\\|)")
        ) %>%
        # split `parameters` into its constituent parts: variable, value, and address
        tidyr::separate(
            col = .data$parameters,
            into = c("variable", "value", "address"),
            sep = "\\|\\|"
        ) %>%
        # count events per variable-address
        dplyr::group_by(.data$interview__id, .data$variable, .data$address) %>%
        dplyr::summarise(
            n_events = dplyr::n_distinct(.data$value),
            values = glue::glue_collapse(
                glue::glue("({order}) (+) {value}"),
                sep = "; "
            )
        ) %>%
        dplyr::ungroup() %>%
        # compute changes as number of events minus one (i.e., initial answer recording)
        dplyr::mutate(n_changes = .data$n_events - 1) %>%
        # retain cases with more than 1 change
        dplyr::filter(.data$n_changes >= 1)

    return(summary)

}

#' Count the number of answer changes per interview
#'
#' @param df Data frame that is Survey Solutions' paradata
#'
#' @return Data frame.
#'
#' @importFrom dplyr `%>%` filter mutate group_by ungroup summarise across
#' @importFrom rlang .data
#' @importFrom stringr str_detect
#' @importFrom tidyr separate
#'
#' @export
count_answer_changes <- function(df) {

    counts <- df %>%
        # limit answers being set and variables recorded
        dplyr::filter(
            .data$event == "AnswerSet" & .data$role == "Interviewer" &
            stringr::str_detect(.data$parameters, "^.+(?=\\|\\|)")
        ) %>%
        # split `parameters` into its constituent parts: variable, value, and address
        tidyr::separate(
            col = .data$parameters,
            into = c("variable", "value", "address"),
            sep = "\\|\\|"
        ) %>%
        # flag and exclude list and multi-select questions
        dplyr::mutate(
            is_list = stringr::str_detect(.data$value, "^.+\\|"),
            is_multiselect = stringr::str_detect(.data$value, "^[0-9]+\\.*0*, [0-9]+\\.*0*")
        ) %>%
        dplyr::filter(.data$is_list == FALSE & .data$is_multiselect == FALSE) %>%
        # count answer set events per interview-variable-address
        dplyr::group_by(.data$interview__id, .data$variable, .data$address) %>%
        dplyr::summarise(
            n_answers_changed = dplyr::n()
        ) %>%
        dplyr::ungroup() %>%
        # compute answers changed as n_events - 1 and question answered as 1 per group
        dplyr::mutate(
            n_answers_changed = .data$n_answers_changed - 1,
            n_questions_answered = 1
        ) %>%
        # sum these variables by interview
        dplyr::group_by(.data$interview__id) %>%
        dplyr::summarize(dplyr::across(
            .cols = dplyr::matches("^n_"),
            .fns = ~ sum(.x, na.rm = TRUE)
        )) %>%
        dplyr::ungroup()

    return(counts)

}
