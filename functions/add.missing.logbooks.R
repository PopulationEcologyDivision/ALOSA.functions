#meant to be used by marfis_error_cleanerv2.R
#can change key_cols to be more detailed for for specific missing dates etc. e.g., could be
#FV_DATE_FISHED as well. Kept to licence id and year for whole missing logs.


add.missing.logbooks <- function(year,
                                 catch = get("catch", .GlobalEnv),
                                 missing.entries = get("missing.entries", .GlobalEnv)) {
  
  # Standardize key fields
  catch$LICENCE_ID <- as.character(catch$LICENCE_ID)
  catch$YEAR <- as.character(catch$YEAR)
  
  missing.entries$LICENCE_ID <- as.character(missing.entries$LICENCE_ID)
  missing.entries$YEAR <- as.character(missing.entries$YEAR)
  
  # Restrict to requested year
  missing_year <- missing.entries[
    missing.entries$YEAR == as.character(year),
  ]
  
  # Create licence-year keys
  catch_keys <- unique(
    paste(catch$LICENCE_ID, catch$YEAR, sep = "_")
  )
  
  missing_keys <- paste(
    missing_year$LICENCE_ID,
    missing_year$YEAR,
    sep = "_"
  )
  
  # Find rows whose licence-year combination
  # does not exist in catch
  rows_to_add <- missing_year[
    !(missing_keys %in% catch_keys),
  ]
  
  # Append rows
  catch <- rbind(catch, rows_to_add)
  
  # Summary
  cat("Year:", year, "\n")
  cat("Rows added:", nrow(rows_to_add), "\n")
  cat("Updated catch size:", nrow(catch), "\n")
  
  return(catch)
}