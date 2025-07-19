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

    for (triplet in encoding_triplets){
        entries = df[, triplet$col] |> unlist()

        if (!is.null(triplet$lookup_list)) entries = lookup_entries(entries, triplet$lookup_list)

        if (triplet$type == "factor") df[, triplet$col] = as.factor(entries)
        else if (triplet$type == "logical") df[, triplet$col]  = as.logical(entries)
    }

    return(df)
}

lookup_entries = function(entries, lookup_list){
    sapply(
        lookup_list[as.character(entries)], 
        function(x) if (!is.null(x)) x else NA
    ) |> unlist() |> unname()
}
