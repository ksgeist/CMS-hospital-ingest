## -------------------------------------------------------------------------- ##
## Author:     K.S. Geist
## Date:       13 October 2026
## Purpose:    Source module to clean and join either a list (cmsData) or CSV 
##             files from a current CMS Provider Data API download
## TO RUN:
## source(file = "cleanJoinCMS.R")

## DEVELOPER NOTES:
# Includes a switch to indicate if the user wants to load the files or use cmsData
# Keeps snake_case column names
# No imputation for suppressed CMS counts
# Keeps outcome selection explicit (e.g., PN for pneumonia, AMI for heart attack)
# Pivots configured long-format measure tables (not all are long form)
# Keeps predictor selection, encoding, modeling, and spatial analysis downstream
# Output is a single dataframe ready for downstream work
## -------------------------------------------------------------------------- ##

# SETUP ----------------------------------------------------------------------
# Install pacman if it's missing:
if (!requireNamespace("pacman", quietly = TRUE)) { install.packages("pacman") }

## Load the packages needed
pacman::p_load(tidyverse,
               janitor,
               jsonlite,
               purrr,
               httr2
)

## Allow slower requests more time
options(timeout = 300)

# GLOBAL ENVIROMENT ---------------------------------------------------------

## Set the patterns for missing and suppressed values; allows easier changes if
## CMS ever changes these in the future
cmsMissings <- c(
  "", "N/A", "NA", "NULL", ".", "Not Available", "Not Applicable",
  "Not Available.", "Not Available", "NULL", "Not Reported"
)
cmsSuppressionPattern <- regex(
  "too few to report|number of cases too small|small numbers",
  ignore_case = TRUE
)

## Also set the informational and geographic fields found in every CMS dataset
geoFields <- c("facility_name", "address", "citytown",
               "state", "zip_code", "countyparish", "telephone_number")

## `cols2drop` is for identifiers/metadata that should not become model features.
## It is applied only when those columns exist.
cols2drop <- c("start_date", 
               "end_date",
               "measure_id",
               "condition"
              # "lower_estimate", 
              # "higher_estimate"
)

## Columns to protect from dropping, regardless of whether they have zero variance
## or excessive missingness (but should be flagged to the user)
protectedColumns <- c("facility_id", 
                      "measure_name", 
                      "compared_to_national", 
                      "score", 
                      "footnote", 
                      "footnote_suppressed",
                      "compared_to_national_suppressed",
                      "score_suppressed",
                      "number_of_discharges",
                      "excess_readmission_ratio",
                      "predicted_readmission_rate",
                      "expected_readmission_rate",
                      "number_of_readmissions",
                      "number_of_patients",
                      "number_of_patients_returned")

## Set the filepath for where the CSV files live
filepath <- file.path(getwd(), "rawHospitalCMS_files")

# HELPER FUNCTIONS -----------------------------------------------------------

## 1. Get the Footnotes as a Lookup Table ------------------------------------
## We can also get the current lookup table for footnote values from
## https://data.cms.gov/provider-data/dataset/y9us-9xdf, which we have to get
## from API again

## Get the footnote lookup table:
getFootnoteLU <- function(offset = 0L, 
                          limit = 1000L,
                          writeCSV = F) {

  id <- "y9us-9xdf"
  baseURL <- paste0(
    "https://data.cms.gov/provider-data/api/1/datastore/query/",
    id,
    "/0"
  )  
  
  pageURL <- paste0(baseURL,
    "?offset=", as.integer(offset),
    "&limit=", as.integer(limit)
  )

  ## Use fromJSON() URL connection; make sure to increase the timeout if needed
  ## in global env, but this is so small it should be fine

  page <- jsonlite::fromJSON(pageURL, simplifyVector = TRUE)

  if (is.null(page$results)) {
    stop(
      "CMS response did not contain a `results` field. Top-level fields: ",
      paste(names(page), collapse = ", "),
      ". Check the dataset ID and API response schema."
    )
  }

  ## Optional local copies for user reference
  if(writeCSV) {
    readr::write_csv(page, file = paste0(filepath, "footnote-lookup-table.csv"))
  }
  
return(tibble::as_tibble(page$results))
}

suppressionFootnoteValues <- getFootnoteLU() %>% 
  filter(str_detect(footnote_text, cmsSuppressionPattern)) %>%
  pull(footnote) %>%
  as.character() %>%
  unique()

## 2. Load CMS data & do basic prep for full cleaning ------------------------
loadCMS <- function(cmsInherit = NULL,
                    cmsDir = file.path(getwd(), "rawHospitalCMS_files"),
                    quietly = FALSE) {
  
  # --- Arguments ------------------------------ #
  ## cmsInherit:  LIST item inherited directly from retrieveCMShospitalAPI.R
  ## cmsDir:      Directory containing downloaded CMS CSV files
  ## quietly:     Logical that suppresses routine status messages
  # -------------------------------------------- #
  
  ## ERROR HANDLING
  if(is.null(cmsInherit) && is.null(cmsDir)) {
    stop("You must supply either `cmsInherit` or `cmsDir`.")
  }
    
  ## Inheritance takes precedence --------------------------------------------
  if (!is.null(cmsInherit)) {      ## ERROR HANDLING: Validate the supplied data
      if (!is.list(cmsInherit) || length(cmsInherit) == 0L ||
          !all(map_lgl(cmsInherit, is.data.frame))) {
        stop("`cmsInherit` was empty or not a list. It must be a non-empty list of dataframes.")
      }
      ## If valid, will use inherited cmsData
      if(!quietly) {
        message("Inheriting cmsData from the previous script...")
      }
    
      ## And use the inherited:
      cmsData <- cmsInherit
        
   } else { ## But if cmsInherit is null, read the existing CSV files
        ## ERROR HANDLING: Validate
        if (!dir.exists(cmsDir)) {
          stop("CMS data directory not found: ", cmsDir)
        }

        ## Initialize list:
        cmsData <- list()
        
        ## Grab just the hospital-level files:
        files <- list.files(path = filepath, pattern = ".csv")
        ## Turn them into a dataframe for easier filtering
        files <- data.frame(file = files) %>% 
          ## Then filter out non-dataset files that could be in the directory
          filter(file != "cms-retrieval-manifest.csv", file != "full-CMS-catalog.csv")
        
        ## ERROR HANDLING: if the .csv files are missing then throw an exception and exit
        if (!length(files)) {
          stop("No CMS CSV files found in: ", filepath)
        }
        
        ## Iterate over the hospital-level files and read each one, naming 
        ## dynamically & storing the object in the global environment
        for(f in 1:nrow(files)) {
          ## If not quietly, announce:
          if(!quietly){
            message("Reading in file ", files$file[f], "...")
          }
          
            ## Read in the data and fix any missing value types
            ## First grab the header names
            headers <- names(suppressWarnings( ## warning suppressed because we don't need alerts here
              read_csv(
                paste0(filepath, "/", files$file[f]),
                n_max = 0,  ## only grab the headers
                show_col_types = FALSE
              )))
            
            ## Identify all footnote columns
            footnoteCols <- headers[str_detect(headers, "footnote$")]
            
            ## Build the column specifications around the footnote columns (number of which vary by dataset)
            colSpecs <- set_names(
              rep(list(col_character()), length(footnoteCols)),
              footnoteCols
            )
            
            ## Read in the data
            dat <- read_csv(
              paste0(filepath, "/", files$file[f]),
              show_col_types = FALSE,
              ## HOT FIX of the "N/A" characters that were problematic
              na = cmsMissings,
              ## HOT FIX if there's a footnote column, it's character type
              col_types = do.call(    ## Just on columns that are footnote columns
                cols,
                c(list(.default = col_guess()), colSpecs)
              ))
            
            ## ERROR HANDLING: Capture any parsing issues before proceeding further
            parseIssues <- problems(dat)
            ## If there were problems:
            if (nrow(parseIssues) > 0) {
              message("Parsing issues in ", files$file[f], ": ", nrow(parseIssues), 
                      " issue(s).")
              ## Then display the issues:
              print(parseIssues %>%
                      count(col, expected, actual, sort = TRUE)
              )
            }
            
            ## Standardize the dataset names:
            ## Strip off the -hospital.csv from the end of each file name
            filename <- gsub("-hospital\\.csv$|.csv$", "", files$file[f])
            ## Replace the hyphens with _
            filename <- gsub("-", "_", filename)
            
        ## Build a list of the tables:
        cmsData[[filename]] <- dat
      }
    } 
  
  ## COMMON PREPARATION -------------------------------------------------------
    ## Ensure footnote columns are character
    cmsData <- map(cmsData, ~ .x %>%
                     mutate(across(matches("footnote$"), as.character)))
  
    ## Normalize missing-value tokens in character columns
    cmsData <- map(cmsData, ~ .x %>%
                    mutate(across(where(is.character), ~ {
                      missingValues <- str_to_lower(cmsMissings)
                       if_else(!is.na(.x) & str_to_lower(str_trim(.x)) %in% missingValues,
                          NA_character_, .x) } )))
    
    ## Drop the cols2drop
    # cmsData <- cmsData %>% select(-any_of(cols2drop))
    cmsData <- map(cmsData, ~ .x %>% select(-any_of(cols2drop)))
    
    ## Further standardize the names of the datasets in the list (so they are 
    ## the same whichever ingestion path used)
    names(cmsData) <- names(cmsData) %>%
      standardizeTitle() %>%
      str_replace_all("\\s+", "_")
    
    ## If any table other than "hospital_general_information" table, remove the
    ## geo fields:
    cmsData <- imap(cmsData, function(dat, df) { ## using index map so it applies to
      ## both each element in the list as well as the position of the list (for surgical replacement)
      dat <- dat %>%
        select(-any_of(cols2drop))
      
      ## For any of the dataframes in the list except hosp gen info
      if (df != "hospital_general_information") {
        dat <- dat %>%
          select(-any_of(geoFields))
      }
      
      dat ## return at that index position for surgical replacement
    })
          
  return(cmsData)
}

## Test
# loadCMS(cmsInherit = NULL, quietly = F)

## 3. Minimally clean datsets for missing and suppressed values -------------- 
## Normalize known missing-value tokens while preserving suppression as a
## separate indicator column. Suppressed source values become NA, but the
## *_suppressed flag retains the fact that CMS suppressed the value in case it 
## is needed in downstream analyses for the user

### 3a. Main cleaning function -----------------------------------------------
cleanCMS <- function(data,
                     id = "facility_id",
                     addSuppressionFlags = TRUE,
                     suppressionFootnotes = suppressionFootnoteValues) {
  
  # --- Arguments ------------------------------ #
  ## data:                 dataset to process
  ## id:                   facility identifier (allows for flexible naming)
  ## addSuppressionFlags:  indicates whether new columns should be made to indicate
  ##                       whether the data were suppressed and that's why it's 
  ##                       missing; necessary for missing analyses
  ## suppressionFootnotes: flags from footnotes to indicate that data were suppressed
  # -------------------------------------------- #
  
  ## Error handling; stop if it's not a dataframe
  stopifnot(is.data.frame(data))
  
  dat <- data
  headers <- names(dat)
  
    ## Known issue - convert any date columns to date format
    dat <- dat %>% 
      ## HOT FIX to convert date columns based on month/day/year
      mutate(across(contains("date"), ~ mdy(.)),
      ## and make any footnote columns into character type
             across(contains("footnote"), ~ as.character(.))
      )
  
    ## Identify footnote columns
    footnoteCols <- names(dat)[
      str_detect(names(dat), "footnote$")
    ]
  
  ## Use vapply to ensure that grab which character columns are indeed character
  ## type; this will help us find the ones that have suppressed values because
  ## otherwise numeric columns will show up as character type at this stage
  charCols <- names(dat)[vapply(dat, is.character, logical(1))] 
  ## BUT NOT FACILITY ID OR OTHER IDENTIFYING INFO
  charCols <- setdiff(charCols, c(id, geoFields, "measure_id", "measure_name"))

  ## Store value-based suppression indicators before changing values; using lapply()
  ## loops over all the columns in charCols and looks for whether there is any
  ## of the suppression patterns in cmsSuppressionPattern; returns logical
  valueSuppression <- set_names(
    lapply(charCols, function(c) {
      x <- dat[[c]]
      ## excludes values that are already missing + checks for a matches to suppression patterns
      !is.na(x) & str_detect(x, cmsSuppressionPattern)
    }),
    charCols
  )

  ## Initialize/update flags for values that explicitly contain suppression phrases
  if (addSuppressionFlags) {   ## Only if user indicates it
    ## For each of the character columns:
    for (c in charCols) {
        ## New name of the flagged column
        flagName <- paste0(c, "_suppressed")
        ## Identify if it's a suppressed column
        dat[[flagName]]  <- valueSuppression[[c]]
    }
  }

  ## Now check whether it's a footnote labeled suppression value:
  for (f in footnoteCols) {
        footnoteValue <- as.character(dat[[f]])
        ## Create logical vector indicating which rows have a footnote code in suppressionFootnotes
        footnoteSuppressed <- (
          !is.na(footnoteValue) &
            footnoteValue %in% suppressionFootnotes
        )
  
     ## If the footnote column is paired with a value column,
     ## e.g. number_of_discharges_footnote, flag that value column but "footnote"
     ## stays "footnote"
     valueName <- str_remove(f, "_footnote$")
      
     ## if the value name isn't the same as the footnote and it's an existing column:  
      if (valueName != f && valueName %in% names(dat)) {
        ## add the "_suppressed" at the end of the column so it doesn't overwrite
        flagName <- paste0(valueName, "_suppressed")

        ## if flag creation is enabled, this checks whether the corresponding
        ## flag already exists; if not, initializes to FALSE
          if (addSuppressionFlags) {
            if (!flagName %in% names(dat)) {
                dat[[flagName]] <- FALSE
            }
            ## Combines the existing flag with the new footnote-based flag to
            ## allow a value to be flagged by its text, its footnote, or both
            dat[[flagName]] <- (
              coalesce(as.logical(dat[[flagName]]), FALSE) |
                footnoteSuppressed
            )
          }

          ## A suppression footnote means the paired value is not usable
          ## as an observed value; so replaces it as NA
          dat[[valueName]][footnoteSuppressed] <- NA

          ## -------------- ##
          ## This is the alternative path for the group footnote columns,
          ## like in hospital_general_information:
          } else if (str_detect(f, "_group_footnote$")) {
            
            ## Group-level footnote has no directly matching value column.
            ## Example: te_group_footnote -> te_group_suppressed
            groupName <- str_remove(f, "_footnote$")
            flagName <- paste0(groupName, "_suppressed")
            
            ## Create or update a group-level suppression flag
            if (addSuppressionFlags) {
              if (!flagName %in% names(dat)) {
                dat[[flagName]] <- FALSE
              }
              
              dat[[flagName]] <- (
                coalesce(as.logical(dat[[flagName]]), FALSE) |
                  footnoteSuppressed
              )
            }
            
          ## -------------- ##
          ## This is the alternative path when the column is named simply footnote:
          } else  if (f == "footnote") {
       
           ## Split multi-code footnotes such as "1,29" into individual codes
           footnoteCodes <- str_split(
             as.character(dat[[f]]),
             "\\s*,\\s*"
           )
           
           ## Check whether ANY code in each row is a suppression code and return
           ## logical if it is
           footnoteSuppressed <- vapply(
             footnoteCodes,
             function(codes) {
               any(str_trim(codes) %in% as.character(suppressionFootnotes))
             },
             logical(1)
           )
       
           ## Rows with a missing footnote are not suppressed by this rule
           footnoteSuppressed[is.na(dat[[f]])] <- FALSE
           
           ## Create or update the generic footnote suppression flag
           if (addSuppressionFlags) {
             
             flagName <- "footnote_suppressed"
             
             if (!flagName %in% names(dat)) {
               dat[[flagName]] <- FALSE
             }
             
             dat[[flagName]] <- (
               coalesce(as.logical(dat[[flagName]]), FALSE) |
                 footnoteSuppressed
             )
           }
         }
   }     
  
   ## ----- end for loop ----- ##
  
    ## Normalize ordinary missing values and suppression phrases
    ## Do this after creating the suppression flags
    ## important because the df may now contain new columns or modified values
    charCols <- names(dat)[
      vapply(dat, is.character, logical(1))
    ]
    
    ## Loop over the columns and identify ordinary missing value placeholders, 
    ## including whitespace and the list of missing values. also converts any
    ## characters to lower case
    for (t in charCols) {
      x <- dat[[t]]
        
      isMissing <- (
        !is.na(x) &   ## avoids treating already missing values as ordinary text placeholders
          str_to_lower(str_trim(x)) %in%
          str_to_lower(cmsMissings)
      )
      
      ## The earlier work detected flags but did not actually replace those values 
      isSuppressed <- (
        !is.na(x) &
          str_detect(x, cmsSuppressionPattern)
      )
      ## But also ensure that placeholders and suppression phrases do not remain
      ## in the character columns as if they were valid observations...
      x[isMissing | isSuppressed] <- NA_character_
        dat[[t]] <- x
    }
    
    ## Convert logical columns to integer (TRUE = 1, FALSE = 0)
    logicalCols <- names(dat)[vapply(dat, is.logical, logical(1))]
    
    dat <- dat %>%
      mutate(across(all_of(logicalCols), as.integer))
    
    return(dat)
}

### 3b. Remove high missingness & low variance --------------------------------
## Screen columns for excessive missingness and zero variance 
removeHiMissingness_LoVariance <- function(data,
                                           id = "facility_id",
                                           maxMissing = 0.30,
                                           dropZeroVariance = TRUE) {
  
  # --- Arguments ------------------------------ #
  ## data:                 dataset to process
  ## id:                   facility identifier (allows for flexible naming)
  ## maxMissing:           % of missingness ceiling in any given field
  ## dropZeroVariance:     drop fields with zero variance as they are not informative
  # -------------------------------------------- #
  
  ## Error handling; stop if it's not a dataframe
  stopifnot(is.data.frame(data))
  
  ## Protect structural columns needed for subsequent processing
  protectedCols <- c(id, protectedColumns)
    
  ## Calculate proportion missing for each column
  missingProp <- map_dbl(
      data,
      ~ mean(is.na(.x))
  )
    
  ## Identify columns exceeding the missingness threshold
  highMissing <- names(missingProp)[missingProp > maxMissing]
    
  ## Identify columns with zero variance; among values not missing, if the same
  ## value is observed repeatedly; identify that as a column to drop
  zeroVariance <- names(data)[
      map_lgl(
        data, ~ {
          observed <- .x[!is.na(.x)]
          length(unique(observed)) <= 1L
        })]
    
  ## Only drop zero-variance columns if requested (future toggle state)
  if (!dropZeroVariance) {  zeroVariance <- character(0) }
    
  ## Combine columns flagged for removal
  flaggedCols <- union(highMissing, zeroVariance)
    
  ## But never remove protected columns
  dropCols <- setdiff(flaggedCols, protectedCols)
    
  ## Create screening report
  screeningReport <- tibble(
      column = flaggedCols,
      missing_prop = unname(missingProp[flaggedCols]),
      high_missing = flaggedCols %in% highMissing,
      zero_variance = flaggedCols %in% zeroVariance,
      protected = flaggedCols %in% protectedCols,
      dropped = flaggedCols %in% dropCols
    ) %>%
      mutate(
        reason = case_when(
          high_missing & zero_variance ~ "Excessive missingness and zero variance",
          high_missing ~ "Excessive missingness",
          zero_variance ~ "Zero variance",
          TRUE ~ NA_character_
        )
      )
    
    ## Remove flagged columns (as long as some exist to drop)
    if (length(dropCols)) {
      data <- data %>%
        select(-all_of(dropCols))
    }
    
    ## Return cleaned data and screening information
    return(list(data = data,
                screening = list(
                  dataset = names(data),
                  max_missing = maxMissing,
                  report = screeningReport,
                  dropped = dropCols
                )
    ))
}

## 3c. Convert fields that look like numbers to numbers-----------------------
## Convert numeric-like character columns without coercing identifiers or
## categorical fields
## This helper is intentionally opt-in and column-specific
parseCMSnumeric <- function(data, 
                            columns) {
  
  # --- Arguments ------------------------------ #
  ## data:     dataset to process
  ## columns:  vector of columns that meet the criteria for processing
  # -------------------------------------------- #
  
  ## Error handling if it's not a data frame
  stopifnot(is.data.frame(data))
  ## Error handling in the event no numeric columns are passed
  missing_cols <- setdiff(columns, names(data))
  if (length(missing_cols)) {
    warning("Numeric columns not found and skipped: ",
            paste(missing_cols, collapse = ", "), call. = FALSE)
  }

  ## Otherwise, grab the columns specified
  cols <- intersect(columns, names(data))
  ## Leverage readr's parse_number to fix 'em
  data %>%
    mutate(across(all_of(cols), ~ readr::parse_number(as.character(.x))))
}

## 4. Readmissions outcome prep ----------------------------------------------

## The CMS readmissions dataset uses measure codes such as PN and AMI for outcomes
## This function allows the user to select which outcome(s) they want to compare
cleanReadmissions <- function(data,
                              id = "facility_id",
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
  ## id:                 facility identifier (allows for flexible naming)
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
  required <- c(id, "measure_name")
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
      across(all_of(id), as.character),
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

## 5. Handle long-format tables ----------------------------------------------
### 5a. Identify long-format tables ------------------------------------------

## A function that performs an explicit classification step before pivotMeasures(), 
## rather than relying on pivotMeasures() to discover whether a dataset is suitable.

## In general, CMS gives us a very simple first-pass rule: any dataset containing 
## `measure_name` field is a candidate for long-format measure pivoting.

## Advice: Use the function `idLongTable()` to classify datasets, but do not 
## automatically assume every such dataset should be pivoted. Make sure to inspect
## your data and configure `measureRules` to determine which measures to retain 
## and whether the table is intended to be pivoted.

idLongTables <- function(dataList, 
                         measureColumn = "measure_name") {
  
  # --- Arguments ------------------------------ #
  ## dataList:         dataset LIST to process
  ## measureColumn: the name of the measure column (from CMS) 
  # -------------------------------------------- #
  
  stopifnot(is.list(dataList))
  
  ## Map the field names of the datasets and collect the names of the datasets
  ## that contain measure_name
  names(dataList)[
    map_lgl(
      dataList,
      ~ is.data.frame(.x) &&
        measureColumn %in% names(.x))]
}


### 5b. Expose measures in long-format tables to user -------------------------

## This function is a discovery function, meaning that it's intended to expose /
## allow the user to "discover" what's in the long-format tables to facilitate
## decision-making

getAvailableMeasures <- function(dataList = cmsData,
                                 selectedDatasets = names(dataList)) {
  
  # --- Arguments ------------------------------ #
  ## dataList:         dataset LIST to process
  ## selectedDatasets: the datasets in the list
  # -------------------------------------------- #
  
  ## ERROR HANDLING: Validate inputs
  if (!is.list(dataList)) {
    stop("Datasets must be provided as a named list of data frames.")
  }
  ## As well as ensure that the names of the datasets are provided
  if (is.null(names(dataList)) || any(names(dataList) == "")) {
    stop("Elements in datasets list are missing names. Please correct this. Exiting...")
  }
  ## Lastly, ensure that whatever datasets are selected (if user provided) they are present:
  if (!all(selectedDatasets %in% names(dataList))) {
    stop("One or more selected datasets were not found in the dataList.")
  }
  
  ## Restrict to just the selected datasets; which could be everything 
  selected <- dataList[selectedDatasets]
  
  ## Identify long-format tables
  longTables <- idLongTables(selected)
  is.vector(longTables)
  
  ## Present the selected tables that are actually long form tables
  selectedLong <- selected[longTables]
  
  ## Extract available measures for exposure to user
  availableMeasures <- map(
    selectedLong,
    ~ .x %>%
      pull(all_of("measure_name")) %>%
      # as.character() %>%
      na.omit() %>%
      unique() %>%
      sort()
  )
  
  return(availableMeasures)
}

### 5c. Pivot a configured long-format measure table -------------------------

# `measures` is a character vector of exact measure labels to keep. Pass NULL
# to keep all measures. `id` and `measureColumn` are expected in snake_case.

pivotMeasures <- function(data = NULL,
                          measures = NULL,
                          id = "facility_id",
                          measureColumn = "measure_name",
                          namePrefix = NULL) {

  # --- Arguments ------------------------------ #
  ## data:          dataset to process
  ## measures:      [optional] character vector of exact measure labels to keep
  ## id:            the facility identifier (allows for flexible naming)
  ## measureColumn: the name of the measure column (from CMS) 
  ## namePrefix:       
  # -------------------------------------------- #
  
  ## Set the facility id as the keys
  keys <- c(id, measureColumn)
  ## ERROR HANDLING: stop if for any reason the table is missing required columns
  missing_keys <- setdiff(keys, names(data))
  if (length(missing_keys)) {
    stop("Long-format table is missing required column(s): ",
         paste(missing_keys, collapse = ", "),
         ". Available columns: ", paste(names(data), collapse = ", "))
  }
  
  ## As long as measures are provided, filter to them
  if (!is.null(measures)) {
    data <- data %>% filter(.data[[measureColumn]] %in% measures)
  } else {      ## ERROR HANDLING:
    message("Measures were not provided. All will be used, but note that this can create a computational burden. If it freezes, you will want to choose fewer measures.")
  }

  ## ERROR HANDLING: If empty tibble is returned, warn the user.
  if (nrow(data) == 0L) {
    warning("No rows remain after filtering measures. Returning an ID-only tibble.")
    return(tibble(!!id := character()))
  }

  ## Prevent accidental many-to-many duplication from silently changing the
  ## row count. Duplicate measure rows are retained as list-columns only when
  ## the caller explicitly supplies a values function
  valueColumns <- setdiff(names(data), keys)
  
    ## ERROR HANDLING: Stop the pipeline if no value columns remain after pivot
    if (!length(valueColumns)) {
      stop("No value columns remain to pivot after removing IDs and measure label.")
    }

  ## Prefix measure names when helpful, but default to the original measure text
  if (!is.null(namePrefix)) {
    data <- data %>%
      mutate("{measureColumn}" := paste0(namePrefix, .data[[measureColumn]]))
  }

  ## Collect any duplicate records:
  dups <- data %>%
    count(across(all_of(keys)), name = ".n") %>%
    filter(.n > 1L)

  ## ERROR HANDLING: Warn the user that duplicate records have been created
  if (nrow(dups) > 0L) {
    warning(
      nrow(dups),
      " Facility/measure key combination(s) have duplicate rows. ",
      "Review these before modeling; pivot_wider will list-pack values."
    )
  }

  data <- data %>%
    pivot_wider(
      names_from = "measure_name",
      values_from = all_of(valueColumns),
      names_sep = "_"
    )
  
  return(data)
}

### 5d. Expose fields after pivoting ------------------------------------------

## Similar to getAvailableMeasures, this function exposes all fields for each 
## table in the dataset list object for user selection.

getAvailableFields <- function(dataList,
                               selectedDatasets = names(dataList),
                               id = "facility_id") {
  
  # --- Arguments ------------------------------ #
  ## dataList:         dataset LIST to process
  ## selectedDatasets: the datasets in the list
  ## id:            the facility identifier (allows for flexible naming)
  # -------------------------------------------- #
  
  ## ERROR HANDLING: Validate inputs
  if (!is.list(dataList)) {
    stop("Datasets must be provided as a named list of data frames.")
  }
  if (is.null(names(dataList)) || any(names(dataList) == "")) {
    stop("Elements in datasets list are missing names.")
  }
  
  ## Further, ensure selected datasets exist:
  missingDatasets <- setdiff(selectedDatasets, names(dataList))
  ## And return which onces are missing
  if (length(missingDatasets)) {
    stop(
      "Selected datasets were not found: ",
      paste(missingDatasets, collapse = ", ")
    )
  }
  
  ## Restrict to selected datasets
  selected <- dataList[selectedDatasets]
  
  ## Expose available fields for each dataset
  availableFields <- map(
    selected,
    ~ {
      if (!is.data.frame(.x)) {   ## Stop if it isn't a dataframe
        stop("All selected datasets must be data frames.")
      }
      
      ## Exclude facility ID & geoFields because they are retained automatically
      setdiff(names(.x), c(id, geoFields))
    }
  )
  
  return(availableFields)
}

## 5. Join hospital-level tables ---------------------------------------------

# `measureRules` is a named list. Each name identifies a dataset in `datasets`;
# each value is a character vector of exact measure labels to retain. Use NULL
# for a dataset that is already wide or should be joined without pivoting.
#
# Example:
# measureRules <- list(
#   healthcare_associated_infections = "MRSA Bacteremia",
#   outpatient_imaging_efficiency = "Abdomen CT Use of Contrast Material",
#   complications_and_deaths = c("Death rate for heart attack patients", ...)
# )
#
# The base table should have one row per facility. The function reports
# duplicate facility IDs and checks join coverage after each table is joined.
joinDatasets <- function(dataList,
                         hospitalInfo = "hospital_general_information",
                         id = "facility_id",
                         measureRules = list(),
                         readmissions = NULL,
                         condition = NULL,
                         readmissions_measureColumn = "measure_name",
                         quietly = FALSE,
                         requireUniqBase = TRUE) {
  
  # --- Arguments ------------------------------ #
  ## dataList:        dataset to process
  ## hospitalInfo:    name of the dataset that contains the hospital info, usually "hospital_general_information"
  ## id:              facility identifier (allows for flexible naming)
  ## measureRules:    optional list of measures   
  ## readmissions:  
  # -------------------------------------------- #

  hospitalInfo <- dataList[[hospitalInfo]]
  
  ## ERROR HANDLING
  stopifnot(is.list(dataList), is.data.frame(hospitalInfo))

  ## Create a base table from the hospital information table
  base <- cleanCMS(hospitalInfo) %>%
    mutate(across(all_of(id), as.character))

  if (!id %in% names(base)) {
    stop("hospitalInfo does not contain join key '", id, "'.")
  }

  base_dups <- base %>% count(.data[[id]]) %>% filter(n > 1L)
  if (nrow(base_dups) > 0L) {
    msg <- paste0("hospitalInfo has ", nrow(base_dups),
                  " duplicated facility ID(s).")
    if (requireUniqBase) stop(msg, " Make the base one row per facility first.")
    warning(msg, call. = FALSE)
  }

  # Standardize and validate dataset names against the configuration.
  if (length(measureRules) && is.null(names(measureRules))) {
    stop("measureRules must be a *named* list keyed by dataset name.")
  }

  for (datName in names(dataList4)) {
    dat <- dataList[[datName]]
    if (!is.data.frame(dat)) next
    dat <- cleanCMS(dat)

    if (!id %in% names(dat)) {
      if (!quietly) message("Skipping ", datName, ": no ", id, " column.")
      next
    }

    # The base table is already in the join. Don't rejoin it as a predictor table.
    if (identical(datName, "hospital_general_information")) next

    measureRule <- measureRules[[datName]]
    is_long_measure_table <- "measure_name" %in% names(dat) &&
      !is.null(measureRule)

    if (is_long_measure_table) {
      wide <- pivotMeasures(
        dat,
        measures = measureRule,
        id = id,
        measureColumn = "measure_name"
      )
    } else if ("measure_name" %in% names(dat) &&
               is.null(measureRule)) {
      if (!quietly) {
        message("Skipping ", datName,
                ": has measure_name but no measureRules entry.")
      }
      next
    } else {
      # Already-wide table: keep it wide, but remove repeated hospital metadata.
      wide <- dat %>%
        select(-any_of(c(
          "facility_name", "address", "city_town", "state", "zip_code",
          "county_parish", "telephone_number"
        ))) %>%
        mutate(across(all_of(id), as.character))
    }

    # Join key diagnostics.
    wide_dups <- wide %>% count(.data[[id]]) %>% filter(n > 1L)
    if (nrow(wide_dups) > 0L) {
      stop("Dataset '", datName, "' has ", nrow(wide_dups),
           " rows per duplicated facility ID after pivoting. Resolve dups ",
           "before joining; otherwise the join may multiply hospital rows.")
    }

    newCols <- setdiff(names(wide), id)
    overlap <- intersect(newCols, names(base))
    if (length(overlap)) {
      # Make overlaps explicit rather than silently generating .x/.y columns.
      names(wide)[match(overlap, names(wide))] <-
        paste0(overlap, "__", janitor::make_clean_names(datName))
    }

    n_before <- nrow(base)
    baseID <- unique(base[[id]])
    incomingID <- unique(wide[[id]])

    base <- full_join(base, wide, by = id)

    if (!quietly) {
      message(
        "Joined ", datName, ": ",
        nrow(wide), " rows; ",
        sum(incomingID %in% baseID), " facility IDs overlapped; ",
        sum(!incomingID %in% baseID), " new facility IDs; ",
        n_before, " -> ", nrow(base), " rows."
      )
    }
  }

  if (!is.null(readmissions)) {
    if (is.null(condition)) {
      stop("Supply `condition` (e.g., 'PN' or 'AMI') when joining readmissions.")
    }

    readm <- cleanReadmissions(
      readmissions,
      condition = condition,
      id = id,
      measureColumn = readmissions_measureColumn
    )

    # Remove source metadata that dups hospitalInfo fields.
    readm <- readm %>%
      select(-any_of(c(
        "facility_name", "address", "city_town", "state", "zip_code",
        "county_parish", "telephone_number", "footnote", "start_date",
        "end_date"
      )))

    if (nrow(readm) == 0L) {
      warning("No readmissions rows found for condition '", condition, "'.")
    }

    readm_dups <- readm %>% count(.data[[id]]) %>% filter(n > 1L)
    if (nrow(readm_dups) > 0L) {
      stop("Readmissions data has multiple rows per facility for condition '",
           condition, "'. Inspect measure coding and aggregation before joining.")
    }

    overlap <- intersect(setdiff(names(readm), id), names(base))
    if (length(overlap)) {
      names(readm)[match(overlap, names(readm))] <-
        paste0(overlap, "__readmissions")
    }

    base <- full_join(base, readm, by = id)
    base <- base %>% mutate(condition = condition)

    if (!quietly) {
      message("Joined readmissions outcome for condition ", condition,
              "; final rows: ", nrow(base), ".")
    }
  }

  base %>% distinct()
}


## 6. First-pass configuration -----------------------------------------------

# These labels are carried forward from Demo 1 / reRunDemoData.R. CMS may revise
# wording in current releases; check exact current labels with:
#   sort(unique(cmsData$complications_and_deaths$measure_name))
# Update labels here rather than changing the joining functions.

demo1_measureRules <- list(
  healthcare_associated_infections = c("MRSA Bacteremia"),
  outpatient_imaging_efficiency = c("Abdomen CT Use of Contrast Material"),
  complications_and_deaths = c(
    "Death rate for heart attack patients",
    "Perioperative pulmonary embolism or deep vein thrombosis rate",
    "CMS Medicare PSI 90: Patient safety and adverse events composite",
    "Postoperative respiratory failure rate"
  ),
  timely_and_effective_care = c(
    "Healthcare workers given influenza vaccination",
    "Percentage of healthcare personnel who completed COVID-19 primary vaccination series",
    "Average (median) time patients spent in the emergency department before leaving from the visit A lower number of minutes is better",
    "Left before being seen",
    "Venous Thromboembolism Prophylaxis",
    "Intensive Care Unit Venous Thromboembolism Prophylaxis",
    "Emergency department volume"
  ),
  unplanned_hospital_visits = c("Hospital return days for heart attack patients"),
  patient_survey_hcahps = c(
    "Nurse communication", "Doctor communication", "Staff responsiveness",
    "Communication about medicines", "Discharge information", "Care transition",
    "Cleanliness", "Quietness", "Overall hospital rating", "Recommend hospital"
  )
)

## Now set the configuration for the Shiny toggle -----------------------------
demo1_config <- list(
  ## Datasets to include
  datasets = c(
    "hospital_general_information",
    names(demo1_measureRules)
  ),
  
  ## Measures to retain in long-format datasets
  measures = demo1_measureRules,
  
  ## Fields to retain after pivoting
  ## Intentionally empty until Demo 1 fields are reconciled
  fields = list()
)



# WRAPPER ---------------------------------------------------------------------
# tidyNjoin <- function(importCSV = NULL,
#                       cmsDataInherit = NULL,
#                       quietly = FALSE) {
  
  # --- Arguments ------------------------------ #
  ## importCSV:      logical as to whether to import CSV files or not
  ## cmsDataInherit: logical as to whether to use LIST item inherited directly 
  ##                 from retrieveCMShospitalAPI.R
  ## quietly:        logical as to whether to run quietly (no output)
  # -------------------------------------------- #
  
  ## ERROR HANDLING:
  # if(is.null(importCSV) || is.null(cmsDataInherit)) {
  #   stop("You must supply both CMS load arguments, `importCSV` and `cmsDataInherit`.")
  # } 
  
#   quietly <- F
# 
#   ## Load data or inherit cmsData ---------------------------------------------
#   cmsData <- loadCMS(importCSV = T, 
#                       cmsDataInherit = F, 
#                       quietly = F)
# 
#   ## Assign to global environment
#   # assign("cmsData", cmsData, envir = .GlobalEnv)
#   
#   
#   ## Call cmsClean on the data -----------------------------------------------
#   ## Now call cmsClean, which also does the footnote tidying and corrections:
#   cmsClean <- map(cmsData, cleanCMS)
# 
#   if (!quietly) {
#     message(
#       "Cleaned ", length(cmsClean), " CMS datasets."
#     )
#   }
#   
#   ## Expose available measures to user for selection -------------------------
#   availableMeasures <- getAvailableMeasures(dataList = cmsClean)
#   ## Assign to global environment
#   # assign("availableMeasures", availableMeasures, envir = .GlobalEnv)
#   
#   ## Retain desired columns --------------------------------------------------
#   # dat <-  cleanCMS(data) %>% 
#   #   select(-any_of(cols2drop)) %>%
#   #   ## Ensure that facility id is always character
#   #   mutate(
#   #     across(all_of(id), as.character),
#   #     ## And same for the measure columns
#   #     across(all_of(measureColumn), as.character)
#   #   )
#   # 
#   
# 
#   ## Pivot the long-format tables --------------------------------------------
#   
#   ## Identify the long-format candidates
#   longCandidates <- idLongTables(cmsClean)
#   ## Ideally - we'd need a way to override this and add to this list from UI
#   
#   ## Now loop through each of these (1) pivot the long-form tables then (2)
#   ## surgically replace them in the cmsClean dataset list
#   for(d in seq_along(longCandidates)) {
#     if(!quietly) {
#       print(paste0("Pivoting table:  ", longCandidates[d], "..."))
#     }
#       ## Then run pivoting function
#       new <- pivotMeasures(data = cmsClean[[longCandidates[d]]])
#       ## Surgical replacement:
#       cmsClean[[longCandidates[d]]] <- new
#   }
# 
# 
#   ## Drop high missingness/low variance columns ------------------------------
#   cmsCleanMore <- map(cmsClean, 
#                       removeHiMissingness_LoVariance,maxMissing = 0.6)
# 
#   ## Separate cleaned datasets from screening reports
#   cmsClean <- map(cmsCleanMore, "data")
#   cmsScreening <- map(cmsCleanMore, "screening")
#   
#   ## Expose available fields to user for selection ---------------------------
#   availableFields <- getAvailableFields(dataList = cmsClean)
# 
#   # return(cmsClean)
# # }
# 
# # cmsClean <- tidyNjoin(importCSV = T, cmsDataInherit = F, quietly = F)
# 
# cmsCleanMore$data


# source("cleanJoinCMS.R")

# measures = c(
#   "Death rate for pneumonia patients",
#   "Perioperative pulmonary embolism or deep vein thrombosis rate", 
#   "Diagnostic ability of hospital",
#   "CMS Medicare PSI 90: Patient safety and adverse events composite", 
#   "General hospital safety",
#   "Complications_and_Deaths", 
#   "Postoperative respiratory failure rate", 
#   "General ability for respiratory diagnostics")

