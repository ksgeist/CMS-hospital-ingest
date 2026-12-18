## 3. Readmissions outcome table ---------------------------------------------

## The CMS readmissions dataset uses measure codes such as PN and AMI for outcomes
## This function allows the user to select which outcome(s) they want to compare
cleanReadmissions <- function(data,
                              condition = NULL,
                              measure_codeColumn = NULL, 
                              numericsCols = c("number_of_discharges", 
                                               "number_of_readmissions",
                                               "predicted_readmission_rate",
                                               "expected_readmission_rate",
                                               "excess_readmission_ratio"),
                              keepAllConditions = TRUE) {
  
  # --- Arguments ------------------------------ #
  ## data:               dataset to process
  ## condition:          readmissions condition(s); options include:
  ##                     PN, COPD, KNEE, HF, CABG, AMI; combinations can be given as vector
  ## numericsCols:       columns that may need to be converted from character after
  ##                     removal of suppression values
  ## keepAllConditions:  retains all conditions
  # -------------------------------------------- #
  
  ## Warn the user that they have chosen more than one condition
  if(length(condition) > 1) {
    warning("You have selected more than one condition. Do you wish to proceed?\n")
  } else {
    cat("\nProcessing readmissions data for", condition, "...\n")
  }
  
  ## Call cleanCMS on the readmissions dataset
  dat <- cleanCMS(data)
  
  ## Set the required columns
  required <- c("facility_id", "measure_name")
  ## Drop everything else
  missing_required <- setdiff(required, names(dat))
  ## Error handling; if we somehow are missing what's required, warn the user
  if (length(missing_required)) {
    stop("Readmissions data is missing required column(s): ",
         paste(missing_required, collapse = ", "),
         ". Available columns: ", paste(names(dat), collapse = ", "))
  }
  
  ## Some CMS vintages encode the condition as a short code in measure_name
  ## others may expose a separate measure code; allow explicit override:
  codeColumn <- measure_codeColumn
  if (is.null(codeColumn) || !codeColumn %in% names(dat)) codeColumn <- "measure_name"
  
  dat <- dat %>%
    mutate(
      across(all_of("facility_id"), as.character),
      .cmsMeasureValue = as.character(.data[[codeColumn]]),
      ## Older/current CMS exports may encode the condition as PN/AMI directly
      ## or inside a label such as READM-30-PN-HRRP
      .cmsConditionCode = str_to_upper(
        str_match(.cmsMeasureValue, "(?:READM-30-)?(PN|AMI|HF|COPD|CABG|HIP-KNEE)(?:-HRRP)?")[, 2]
      )
    ) %>%
    mutate(
      .cmsConditionCode = coalesce(
        .cmsConditionCode,
        str_to_upper(str_trim(.cmsMeasureValue))
      )
    )
  
  ## If the user doesn't want to keep all the conditions, then filter
  if (!keepAllConditions && !is.null(condition)) {
    conditions <- str_to_upper(condition)
    
    dat <- dat %>%
      filter(.cmsConditionCode %in% conditions)
  }
  
  ## Also run the numeric parser function on the numeric columns
  dat <- parseCMSnumeric(dat, numericsCols)
  
  ## Retain the condition code as a clear, stable label for downstream use
  dat <- dat %>%
    select(-.cmsMeasureValue) %>%
    rename(condition_code = .cmsConditionCode)
  
  return(dat)
}