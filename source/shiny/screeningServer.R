## -------------------------------------------------------------------------- ##
## Purpose: Server logic for CMS variable screening and selection
## -------------------------------------------------------------------------- ##

screeningServer <- function(id, cmsData) {
  
  moduleServer(id, function(input, output, session) {
    
    ## extract namespace
    ns <- session$ns
    
    ## Store screening and selection results
    cmsScreenedData <- reactiveVal(NULL)
    screeningResults <- reactiveVal(NULL)
    availableFields <- reactiveVal(NULL)
    cmsSelectedData <- reactiveVal(NULL)
    
    ## Run missingness and zero-variance screening ---------------------------
    
    observeEvent(input$screen, {
      
      tryCatch({
        
        ## Retrieve pivoted datasets
        dataList <- cmsData()
        
        ## Make sure the pivoted datasets exist, if not have the user back up
        if (is.null(dataList) || length(dataList) == 0) {
          stop("No pivoted datasets are available. Complete the pivoting step first.")
        }
        
        ## Keep only wide-format data frames; if any long-format ("measure_name") still exist, they 
        ## need to be excluded
        eligibleDatasets <- names(dataList)[
          map_lgl(dataList,
            ~ is.data.frame(.x) &&
              !"measure_name" %in% names(.x))
        ]
        
        if (length(eligibleDatasets) == 0) {
          stop("No eligible wide-format datasets were found.")
        }
        
        ## Screen each eligible dataset
        screening <- map(dataList[eligibleDatasets],
          ~ removeHiMissingness_LoVariance(
            data = .x,
            maxMissing = input$maxMissing, ## takes the slider input
            dropZeroVariance = TRUE
          )
        )
        
        ## Extract screened datasets
        screenedData <- map(screening, "data")
        
        ## Combine screening reports into a dataframe for display
        reports <- map2_dfr(screening, names(screening),
          ~ .x$screening$report %>%
            mutate(Dataset = .y, .before = 1)
        )
        
        ## Identify available fields for selection with external getAvailableFields()
        fields <- getAvailableFields(dataList = screenedData)
        
        ## Store results as reactives 
        cmsScreenedData(screenedData)
        screeningResults(reports)
        availableFields(fields)
        cmsSelectedData(NULL)
        
        ## Alerts to the user:
        showNotification("Variable screening completed.",
          type = "message")
    #   }, error = function(e) {
    #     ## ERROR HANDLING
    #     showNotification(
    #       paste("Screening failed:", conditionMessage(e)),
    #       type = "error",
    #       duration = NULL
    #     )
    #   })
    # }, ignoreInit = TRUE) ## wait for the click!
      }, error = function(e) {
        
        errorCall <- conditionCall(e)
        
        showNotification(
          paste0(
            "Screening failed: ", conditionMessage(e),
            "\nFunction: ",
            if (is.null(errorCall)) "Unknown" else deparse(errorCall)
          ),
          type = "error",
          duration = NULL
        )
        
      })
      }, ignoreInit = TRUE) ## wait for the click!
      
        
    
    ## Display screening results ---------------------------------------------
    ## These are the screening results, which shows what's flagged for removal
    output$screeningResults <- renderTable({
      results <- screeningResults()
      req(!is.null(results))
      ## If it's empty, let the user know nothing was flagged
      if (nrow(results) == 0) {
        return(data.frame(Result = "No variables were flagged for removal."))
      }
      ## Otherwise, present the results as a %
      results %>%
        mutate(missing_prop = scales::percent(missing_prop, accuracy = 0.1)) %>%
        select(Dataset, column, missing_prop, reason, protected, dropped
        ) %>% 
        rename(Column = column, 
               `Missing %` = missing_prop, 
               Reason = reason, 
               Protected = protected, 
               Dropped = dropped)
    })
    
    
    ## Dynamically display available variables ------------------------------
    output$availableFieldsUI <- renderUI({
      ## The available fields after screening
      fields <- availableFields()
      ## Alert user that the area will autopopulate as soon as the rest finishes
      if (is.null(fields)) {
        return(
          helpText("This will become visible after variable screening completes.")
        ) }
      
      ## Format the area dynamically
      tagList(
        
        lapply(names(fields), function(dataset) {
          
          tagList(
            
            h5(str_to_upper(str_replace_all(dataset, "_", " "))),
            
            ## Create a checkbox area
            checkboxGroupInput(
              inputId = ns(paste0("fields_", dataset)),
              label = "Select variables:",
              choices = fields[[dataset]],
              selected = NULL
            ),
            
            tags$hr()
          )
        })
      )
    })
    
    ## Save selected variables -----------------------------------------------
    
    observeEvent(input$selectFields, {
      
      tryCatch({
        
        screenedData <- cmsScreenedData()
        fields <- availableFields()
        
        if (is.null(screenedData) || is.null(fields)) {
          stop("Run variable screening before selecting variables.")
        }
        
        ## Collect selected fields for each dataset
        selectedFields <- map(
          names(fields),
          ~ input[[paste0("fields_", .x)]]
        )
        
        names(selectedFields) <- names(fields)
        
        ## Keep only datasets with at least one selected field
        selectedFields <- keep(
          selectedFields,
          ~ !is.null(.x) && length(.x) > 0
        )
        
        if (length(selectedFields) == 0) {
          stop("Select at least one variable before continuing.")
        }
        
        ## Retain facility ID, protected geographic fields, protected columns, and selections
        selectedData <- imap(selectedFields,
          ~ screenedData[[.y]] %>%
            select(any_of(c("facility_id", geoFields, protectedColumns, .x )))
        )
        
        ## Set the selections
        cmsSelectedData(selectedData)
        
        ## Display to the user
        showNotification("Variable selections saved.", type = "message")
      }, error = function(e) {
        ## ERROR HANDLING
        showNotification(
          paste("Variable selection failed:", conditionMessage(e)),
          type = "error",
          duration = NULL
        )
      })
    }, ignoreInit = TRUE)
    
    
    ## Summarize saved selections --------------------------------------------
    
    output$selectionSummary <- renderPrint({
      ## Return what was selected
      selected <- cmsSelectedData()
      
      req(!is.null(selected))
      
      cat("Datasets retained:", length(selected), "\n\n")
      
      ## Quickly walk through each dataset and report the summary:
      walk2(selected, names(selected),
        ~ cat(.y, ": ",
          ncol(.x), " columns; ",
          nrow(.x), " rows\n",
          sep = ""
        )
      )
    })
    
    ## Export selected datasets -----------------------------------------------
    ## ADDING FOR NOW; DELETE ONCE WE GET TO JOINING. INTERIM DATA DUMP FOR POC
    exportSummary <- reactiveVal(NULL)
    
    observeEvent(input$exportData, {
      tryCatch({
        
        selected <- cmsSelectedData()
        ## ERROR HANDLING
        if (is.null(selected) || length(selected) == 0) {
          stop("Save your variable selections before exporting.")
        }
        
        ## Create output directory if needed
        odir <- file.path("..", "..", "data", "processed")
        if (!dir.exists(odir)) {
          dir.create(odir, recursive = TRUE)
        }
        
        ## Export each dataset separately (because they haven't been joined yet)
        walk2(selected, names(selected),
          function(dat, datasetName) {
            
            ## Make a filesystem-safe filename
            filename <- str_replace_all(datasetName, "[^A-Za-z0-9_-]", "_")
            
            ## Export CSV
            write.csv(dat, file = file.path(odir, paste0(filename, ".csv")),
              row.names = FALSE,
              na = ""
            )
          }
        )
        
        ## Summarize exported files
        exportedFiles <- list.files(odir, full.names = FALSE)
        
        exportSummary(
          paste0(
            "Export completed successfully.\n\n",
            "Datasets exported: ", length(selected), "\n",
            "Output directory: ", normalizePath(odir), "\n\n",
            "Files:\n",
            paste(exportedFiles, collapse = "\n")
          ) )
        
        ## Success/failure alerts:
        showNotification(
          "Processed datasets exported successfully.",
          type = "message"
        )
      }, error = function(e) {
        ## Need one for the visual display to the user:
        exportSummary(
          paste("Export failed:", conditionMessage(e))
        )
        ## And then this is the popup:
        showNotification(
          paste("Export failed:", conditionMessage(e)),
          type = "error",
          duration = NULL
        )
      })
    })
    ## Finally show the thing:
    output$exportSummary <- renderText({
      exportSummary()
    })
    
    ## Return reactive results to the main app -------------------------------
    return(list(
      screenedData = reactive(cmsScreenedData()),
      screeningResults = reactive(screeningResults()),
      availableFields = reactive(availableFields()),
      selectedData = reactive(cmsSelectedData())
    ))
    
  })
}