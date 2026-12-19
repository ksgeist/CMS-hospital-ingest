## -------------------------------------------------------------------------- ##
## Author:     K.S. Geist
## Date:       18 December 2026
## Purpose:    Server (backend) script for the data cleaning & pivoting module
## TO RUN:
#### REQUIRES `App.R`: shinyApp(ui = ui, server = server)
##
## DEVELOPER NOTES:
###### FOR CLEANING:
#### Allows users to choose between datasets retrieved in the current session
#    and previously downloaded CMS CSV files
#### Provides a folder browser for locating existing CSV files
#### Loads and prepares the selected data using loadCMS()
#### Applies cleanCMS() and identifies available measures
#### Cleaning only runs when the user clicks the cleaning button
#### Notably but implicitly: does not clear previously loaded data when cleaning
#    attempt fails. That way, a failed attempt does not discard the last 
#    successful result.

###### FOR PIVOTING:
#### Takes the available measures after cleaning and exposes them dynamically to
#    the user for selection; creates a list for each dataset
#### After selection, pivots the long-format tables (these are auto-detected)
#### Creates a dynamic table to visually display the results of pivoting to the
#    user

## -------------------------------------------------------------------------- ##

dataCleaningServer <- function(id, retrievedData = NULL, datadir) {
  
  moduleServer(id, function(input, output, session) {
    
    ## namespace extraction
    ns <- session$ns
    

    ## REACTIVE VALUES
    ## Store the loaded and cleaned datasets
    cmsDataToClean <- reactiveVal(NULL)
    cmsCleanedData <- reactiveVal(NULL)
    availableMeasures <- reactiveVal(NULL)
    cmsPivotedData <- reactiveVal(NULL)
    pivotSummary <- reactiveVal(NULL)
    
# CLEANING ------------------------------------------------------------------
    
    ## FOLDER BROWSER -------------------------------------------------------
    ## Need to redeclare the directory roots for the paths to work correctly 
    roots <- c(
      home = normalizePath(path.expand("~")),
      data = normalizePath(dirname(datadir), mustWork = TRUE)
    )
    
    ## Use the shinyFiles package to be able to browse to & choose a directory
    shinyFiles::shinyDirChoose(
      input,
      "browseDirectory",
      roots = roots,
      session = session
    )
    
    ## TESTING THE FILE BROWSER...
    # observeEvent(input$browseDirectory, {
    #   print(str(input$browseDirectory))
    # }, ignoreInit = TRUE)
    
    ## The actual observation event for what path the user selects
    observeEvent(input$browseDirectory, {
      
      selectedDir <- shinyFiles::parseDirPath(
        roots,
        input$browseDirectory
      )
      ## If a valid directory is selected by the user, grab it & update the path
      if (length(selectedDir) == 1 && dir.exists(selectedDir)) {
        ## Updates the current string with what the user picks from file browse
        updateTextInput(session, "dataDirectory", value = selectedDir)
      }
    })
    
    ## CHECK AVAILABLE INHERITED DATA ----------------------------------------
    
    ## Now, assuming that most users will actually use session data, have to ensure
    ## it exists (and it should take precedence):
    
    inheritedDataAvailable <- reactive({
      ## If it's missing
      if (is.null(retrievedData)) {
        return(FALSE)
      }
      ## Otherwise, grab its reaactive object
      inherited <- if (is.reactive(retrievedData)) {
        retrievedData()
      } else {
        retrievedData
      }
      
      ## And return it as long as it isn't null, empty, or not a list
      !is.null(inherited) && is.list(inherited) && length(inherited) > 0
    })
    
    ## VALIDATE CSV FILES ----------------------------------------------------
    
    ## Okay, so originally I wasn't going to bother with this, but it would
    ## make a huge point of failure if I didn't
    
    ## ERROR HANDLING: 
    validateCMSFiles <- function(directory) {
      
      ## Make sure that the directory isn't null, empty (nzchar), or doesn't exist
      if (is.null(directory) || !nzchar(directory) || !dir.exists(directory)) {
        stop("Please select a valid data directory.")
      }
      
      ## If it's valid, I need it to expose the CSV files to the function loadCMS()
      csvFiles <- list.files(
        directory,
        pattern = "\\.csv$",
        full.names = FALSE
      )
      
      ## Ignore supporting files generated during retrieval
      csvFiles <- setdiff(csvFiles, 
                         c("cms-retrieval-manifest.csv", "full-CMS-catalog.csv"))
      
      ## And also ensure that there are actually CSV files needed in the folder
      if (!length(csvFiles)) {
        stop("No CMS dataset CSV files were found in the selected folder.")
      }
      
      ## Reproduce the filename convention used by rawCMS()
      expectedFiles <- cmsDatasetNames %>%
        str_to_lower() %>%
        str_replace_all("[^a-z0-9]+", "-") %>%
        str_replace_all("^_|_$", "") %>%
        paste0(".csv")
      
      ## But then I also need to add in the 2 mandatory files or it won't 
      ## recognize them!
      expectedFiles <- c(expectedFiles, 
                         "hospital-general-information.csv", 
                         "hospital-readmissions-reduction-program.csv")
      
      unexpectedFiles <- setdiff(csvFiles, expectedFiles)
      
      if (length(unexpectedFiles)) {
        stop(
          "The selected folder contains CSV files that are not recognized ",
          "as CMS datasets generated by this tool:\n",
          paste(unexpectedFiles, collapse = "\n"),
          "\n\nPlease select a folder containing CMS datasets retrieved ",
          "using this tool."
        )
      }
      
      ## Makes the list temporarily invisible [keeps it from printing]
      invisible(csvFiles)
    }
    
    ## LOAD DATA ------------------------------------------------------------
    
    ## Now we finally get to the real stuff. 
    observeEvent(input$clean, {
      
      tryCatch({
        
        ## Determine the selected data source
        if (input$dataSource == "retrieved") {
          
          ## Retrieve the data inherited from the retrieval module
          if (is.null(retrievedData)) {
            stop("No retrieval data are available in this session.")
          }
          
          ## Separate from the validation above; which is why it feels redundant
          inherited <- if (is.reactive(retrievedData)) {
            retrievedData()
          } else { retrievedData }
          
          ## ERROR HANDLING - in the rare event someone thinks that they have cmsData in their session
          if (is.null(inherited) || !is.list(inherited) || length(inherited) == 0) {
            stop(
              "No datasets have been retrieved in this session. ",
              "Run the API again or select existing CSV files."
            ) }
          
          ## Load and then apply common preparation to INHERITED data
          loadedData <- loadCMS(cmsInherit = inherited, cmsDir = NULL, quietly = TRUE)
          
        } else if (input$dataSource == "csv") {
          
          ## Validate the selected directory and its contents
          selectedDir <- input$dataDirectory
          ## Separate validation function
              validateCMSFiles(selectedDir)
          
          ## Load and prepare the CSV files
          loadedData <- loadCMS(cmsInherit = NULL, cmsDir = selectedDir, quietly = TRUE)
        } else {
          ## Final stop gap
          stop("Please select a valid data source.")
        }
        
        ## DO MINIMAL CLEANING -----------------------------------------------
        ## Apply the CMS cleaning function to each dataset
        cleanedData <- map(loadedData, cleanCMS)
        
        
        ## EXPOSE AVAILABLE MEASURES TO USER ---------------------------------
        ## Identify available measures in the cleaned datasets for downstream use
        measures <- getAvailableMeasures(dataList = cleanedData)
        
        ## Store results only after the complete process succeeds
        cmsDataToClean(loadedData)
        cmsCleanedData(cleanedData)
        availableMeasures(measures)
        
        ## Display message to user:
        showNotification(
          paste(
            length(cleanedData),
            "datasets successfully loaded and cleaned."
          ),
          type = "message",
          duration = NULL,  ## no ending; otherwise set it in seconds
          closeButton = TRUE
        )
        ## Otherwise throw an error:
        }, error = function(e) {
          showNotification(
            paste("Data cleaning failed:", conditionMessage(e)),
            type = "error",
            duration = NULL,
            closeButton = TRUE
          )
        })
      
      }, ignoreInit = TRUE)
      ## ignoreInit = TRUE needed here so shiny skips initial startup execution 
      ## and waits until the trigger value actually changes for the first time

# SELECT MEASURES & PIVOT LONG-FORMAT TABLES ---------------------------------
    ## DYNAMIC MEASURE SELECTORS ---------------------------------------------
    ## One of the current key features is the ability to then allow users to choose
    ## both the measures and the fields
    
    ## Solicit output from users from the available measures:
    output$availableMeasuresUI <- renderUI({
      measures <- availableMeasures()
      ## ERROR HANDLING:
      if (is.null(measures)) {
        return(helpText("Load and clean datasets to see available measures."))
      }
      
      if (length(measures) == 0) {
        return(helpText(
          "No long-format datasets containing `measure_name` were found. No need to pivot any tables. Proceed to the next step."
        ))
      }
      
      ## Now, here is the first place we can give a demo option
      useDemo <- isTRUE(input$useDemo1)
      
      ## Create the list of the measures from Demo1 I came up with
      tagList(
        
        lapply(names(measures), function(dataset) {
          
          ## Get Demo 1 selections for this dataset (demo1_config() external list)
          demoMeasures <- if (useDemo && exists("demo1_config", inherits = TRUE)) {
            demo1_config$measures[[dataset]]
          } else { NULL}
          
          ## Only select Demo 1 measures that actually exist in the datasets available
          selectedMeasures <- intersect(demoMeasures, measures[[dataset]])
          
          tagList(
            ## Each dataset will get its own heading
            h5(str_to_upper(str_replace_all(dataset, "_", " "))),
               
            ## And then it's own selection area
            selectizeInput(
              inputId = ns(paste0("measure_", dataset)),
              label = "Available measures:",
              choices = measures[[dataset]],
              selected = selectedMeasures,
              multiple = TRUE,
              options = list(
                plugins = list("remove_button"),
                placeholder = "Select one or more measures"
              )
            )
          )
        })
      )
    })
    
    ## PIVOT SELECTED MEASURES -----------------------------------------------
    
    ## Once we know what the measures are (or the default is all measures), then 
    ## long format tables can be pivoted
    
    observeEvent(input$pivot, {
      removeNotification("pivot-status")
      
      tryCatch({
        ## Set the datasets
        cleanedData <- cmsCleanedData()
        measures <- availableMeasures()
        
        ## Again, make sure the data were cleaned first and people aren't jumping
        ## the line
        if (is.null(cleanedData) || is.null(measures)) {
          stop("Load and clean the datasets before selecting measures.")
        }
        
        ## Collect user selections for each eligible dataset
        ## Collect only measures explicitly selected by the user
        selectedMeasures <- map(
          names(measures),
          function(dataset) {
            input[[paste0("measure_", dataset)]]
          }
        )
        
        ## Map back to the true measure names for human readability though
        names(selectedMeasures) <- names(measures)        
        
        ## Remove datasets where no measures were selected
        selectedMeasures <- keep(
          selectedMeasures,
          ~ !is.null(.x) && length(.x) > 0
        )
        
        ## Make sure at least one measure was selected
        if (length(selectedMeasures) == 0) {
          stop("Please select at least one measure before pivoting.")
        }
        
        ## Pivot only datasets with selected measures
        pivotedData <- cleanedData
        
        ## Exclude readmissions; processed separately
        datasetsToPivot <- setdiff(names(selectedMeasures),
          "hospital_readmissions_reduction_program")
        
        ## Pivot all of the datasets (because the default is, if no user selection
        ## then all measures are taken as selected measures)
        ## Pivot selected measures
        for (dataset in datasetsToPivot) {
          
          ## call the external pivotMeasures() function
          pivotedData[[dataset]] <- pivotMeasures(
            data = cleanedData[[dataset]],
            measures = selectedMeasures[[dataset]],
            id = "facility_id",
            measureColumn = "measure_name"
          )
        }
        
        ## Create a summary of the pivot results to display ------------------
        summary <- map_dfr(
          datasetsToPivot,
          function(dataset) {
            ## Just basic dimensions
            tibble(
              Dataset = dataset,
              `Measures Selected` = length(selectedMeasures[[dataset]]),
              Rows = nrow(pivotedData[[dataset]]),
              Columns = ncol(pivotedData[[dataset]])
            ) }
        )
        
        ## Store reactive results only after all pivots succeed
        cmsPivotedData(pivotedData)
        pivotSummary(summary)  
        
        showNotification(
          paste(
            "Successfully pivoted selected measures in", length(selectedMeasures),
            "dataset(s)."
          ),
          id = "pivot-status",
          type = "message",
          duration = NULL,
          closeButton = TRUE
        )
      }, error = function(e) {
        ## ERROR HANDLING
        showNotification(
          paste("Pivoting failed:", conditionMessage(e)),
          id = "pivot-status",
          type = "error",
          duration = NULL,
          closeButton = TRUE
        )
      })
    }, ignoreInit = TRUE) ## wait for the button clikc...
    
    
    ## DISPLAY PIVOT RESULTS -------------------------------------------------
    ## Create a visual result of what was pivoted to display to the user
    
    output$pivotResultsUI <- renderUI({
      
      summary <- pivotSummary()
      
      ## Show a status message while the pivoting runs
      if (is.null(summary)) {
        return(helpText("Pivot results will appear here after pivoting completes."))
      }
      
      tableOutput(ns("pivotResults"))
    })
    
    ## Produce the actual table
    output$pivotResults <- renderTable({
      summary <- pivotSummary()
      ## Return a blank table if blank
      if (is.null(summary)) {
        return(NULL)
      }
      ## Replace the _ in the dataset names
      summary %>%
        mutate(
          Dataset = str_to_upper(str_replace_all(Dataset, "_", " "))
        )
      
    })

    ## LAST STEP: RETURN REACTIVE VALUES FOR DOWNSTREAM MODULES --------------
    return(list(
      cmsData = reactive(cmsDataToClean()),
      cmsClean = reactive(cmsCleanedData()),
      availableMeasures = reactive(availableMeasures()),
      cmsPivoted = reactive(cmsPivotedData()),
      pivotSummary = reactive(pivotSummary()),
      inheritedDataAvailable = inheritedDataAvailable
    ))
    
  })
  
}