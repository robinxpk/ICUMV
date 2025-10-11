add_to_be_removed = function(df_to_add, df_base, cause, comment = NULL, id_colname = "combined_id", filter_correct = TRUE){
    # Function used to add the combined_id of patient that are supposed to be removed onto the removed_patient data.frame
    # Inputs: 
    # df_to_add: rows to be removed from the original data frame. That means, just use dplyr::filter() statements as input to this function
    # df _base: is the current data.frame containing all rows of ppl that ought to be removed
    return(
        rbind(
            df_base,
            df_to_add |> 
                dplyr::select(all_of(id_colname)) |> 
                dplyr::mutate(
                    cause = cause,
                    comment = comment,
                    filter_correct = filter_correct
                )
        )
    )
}

rename_cols = function(df, rename_list){
    # Rename the columns of the data frame `df` using the rename_list. 
    # rename_list is expected to have the shape:
    # rename_list = list(
    #     "old_name" = "new_name",
    #     ...
    # )
    names(df)[names(df) %in% names(rename_list)] <- rename_list[names(df)[names(df) %in% names(rename_list)]]
    return(df)
}


add_orig_prefix = function(df, excluded_cols){
    # We decided to use an orig_ prefix on the (most of the) initial variables. 
    # This allows us to distinguish variables created by us from the already existing ones. 
    # However, some variables do not require this prefix (like year or id). 
    df |> 
        dplyr::rename_with(
            ~ paste0("orig_", .), # Function applied to each column
            .cols = setdiff(names(df), excluded_cols) # Subselection of the columns NOT contained in excluded_cols
        ) 
}

describe_variables = function(df, df_name = "df_name", output_file = "test.csv"){
    info <- tibble::tibble(
        df_name = df_name,
        variable = names(df),
        encoding = sapply(df, function(x) class(x)[1]),
        label = sapply(
            df, 
            function(x){
                lbl = attr(x, "label") |> unname() |> unlist()
                if (is.null(lbl)) "" else lbl
            }
        )
    )
    write.csv2(info, file = output_file)
}

encode_cols = function(df, encoding_triplets){
    "
    Function to deal with the variable encoding of data sets.
    Inputs: 
        - df: Input data frame which variables will be applied
        - encoding_triplets: Triplet containing the information of which variable / column, the target encoding and - if neccessary - a lookup list to translate the variable values
    "
    for (triplet in encoding_triplets){
        # Extract the vector of variable values of interest
        entries = df[, triplet$col] |> unlist()

        # Check if lookup_list is non-NA. If it is not, then use it to replace the current values with the new ones
        if (!is.null(triplet$lookup_list)) entries = lookup_entries(entries, triplet$lookup_list)

        # If the target encoding is factor, enforce it 
        if (triplet$type == "factor") entries = factor(entries, levels = c(unique(entries), triplet$default))

        # If target encoding is logical (boolean), enforce it 
        else if (triplet$type == "logical") entries = as.logical(entries)

        # Replace all NAs with the specified default value
        if (any(is.na(entries)) & !is.null(triplet$default)){
            message(paste0(triplet$col), " has ", length(entries[is.na(entries)]), " NAs which will be replaced by '", triplet$default, "'.")
            entries[is.na(entries)] = triplet$default
        }

        df[, triplet$col] = entries
    }

    return(df)
}

lookup_entries = function(entries, lookup_list){
    sapply(
        lookup_list[as.character(entries)], 
        function(x) if (!is.null(x)) x else NA
    ) |> unlist() |> unname()
}


remove_timp_stamps_from_date_cols = function(
    df, 
    date_col_identifier = "_date",
    debug = TRUE
){
    debug_compare_columns = function(df, df_init){
        # Compare all non-touched columns are still identical
        has_untouched_identical = all.equal(
            current = df |> dplyr::select(!contains(date_col_identifier)), 
            target = df_init |> dplyr::select(!contains(date_col_identifier))
        )
        assertthat::assert_that(has_untouched_identical)

        # Check if touched columns are identical in terms of their date
        has_touched_identical = all.equal(
            current = df |> dplyr::select(contains(date_col_identifier)), 
            target = df_init |> 
                dplyr::select(contains(date_col_identifier)) |> 
                dplyr::mutate(
                    across(
                        contains(date_col_identifier), 
                        ~ as.Date(.x, format = "%Y-%M-%D")
                    )
                ),
            check.attributes = FALSE # Use to not have all.equal compare attributes. These differ because different code used to identify the date
        )
        assertthat::assert_that(has_touched_identical)
    }
    # Accepts full data frame and uses the date_col_identifier to remove all time stamps from those columns
    if (debug) df_init = df

    # 1) Identify date columns
    date_cols = df |> dplyr::select(contains(date_col_identifier)) |> names()
    # # 2) Convert to Date class
    df[, date_cols] = df|> 
        dplyr::select(date_cols) |> 
        dplyr::mutate(dplyr::across(
            .cols = dplyr::everything(),
            .fns = ~ as.Date(lubridate::date(.x))
        )) 
    
    # Check if function worked properly
    if (debug) debug_compare_columns(df, df_init)

    return(df)
}



print_removed_patient_infomessage = function(
    removed_patient,
    write_log_file = TRUE,
    data_dir = "consulting05-2025-mv/data/",
    log_file_name = "log_removed_patient.log",
    log_file_encoding = "UTF-8"
){
    msg = paste0(
        "\n--- INFO on removed patients ---\n",
        "In total, ", removed_patient |> dplyr::summarise(.by = combined_id) |> nrow(), " subjects have been removed.\n",
        "\nConsider the following table for reasons why subjects have been removed.\n",
        "NOTE: One patient may occure multiple times for different reasons\n"
    )
    write_log(msg = msg, open = "w", target_dir = data_dir, log_file_name = log_file_name, log_file_encoding  = log_file_encoding)

    # Info on all removed patients by reason 
    msg_df = removed_patient |> 
        dplyr::summarise(
            .by = c(cause, comment),
            n = dplyr::n()
        ) |> 
        dplyr::arrange(cause, desc(n)) |> 
        dplyr::select(cause, n, comment)
    write_log(
        target_dir = data_dir, log_file_name = log_file_name, log_file_encoding  = log_file_encoding,
        msg = knitr::kable(msg_df, format = "simple")
    )

    # Check if there are any duplicates in removed patients
    msg_df = removed_patient |> dplyr::summarise(.by = combined_id, count = dplyr::n()) |> dplyr::filter(count > 1) 
    write_log(
        target_dir = data_dir, log_file_name = log_file_name, log_file_encoding =  log_file_encoding,
        msg = paste0("\nThere are ", nrow(msg_df), " patients that have multiple reasons to be removed.\n")
    )

    msg_df = msg_df |> dplyr::summarise(.by = count, n = dplyr::n()) |> dplyr::rename(number_of_reasons = count, subjects = n)
    write_log(
        target_dir = data_dir, log_file_name = log_file_name, log_file_encoding  = log_file_encoding,
        msg = knitr::kable(msg_df, format = "simple")
    )
}

write_log = function(msg, target_dir, log_file_name, log_file_encoding, open = "a"){
    withr::with_connection(list(con = file(paste0(target_dir, log_file_name), open = open, encoding = log_file_encoding)), {
      writeLines(as.character(msg), con)
    }) 
}

