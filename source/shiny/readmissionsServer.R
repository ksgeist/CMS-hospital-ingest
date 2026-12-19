## -------------------------------------------------------------------------- ##
## Author:     K.S. Geist
## Date:       18 December 2026
## Purpose:    Server (backend) script for the readmissions (outcome) prep module
## TO RUN:
#### REQUIRES `App.R`: shinyApp(ui = ui, server = server)

## DEVELOPER NOTES:
#### Passes selections from a conditions dropdown to `cleanReadmissions()` in 
#    tidyNjoin.R
#### Creates a summary table with details passed from the main function to display
#    to user
#### Provides error handling for missing prior steps or not selecting at least
#    one condition

## -------------------------------------------------------------------------- ##

readmissionsServer <- function(id, cmsData) {
  
  moduleServer(id, function(input, output, session) {
    
    ## namespace extraction
    ns <- session$ns
    
    ## REACTIVE VALUES 
    readmissionsData <- reactiveVal(NULL)
    readmissionsSummary <- reactiveVal(NULL)
    
    ## PROCESS READMISSIONS ------------------------------------------------
    
    observeEvent(input$process, {
      ## Remove notification if rerun it
      removeNotification("readmissions-status")
      
      tryCatch({
        
        ## Get the raw CMS datasets we already have in the session
        datasets <- if (is.reactive(cmsData)) {
          cmsData()
        } else { cmsData }
        
        ## Validate that data have been loaded & cleaned prior to execution
        if (is.null(datasets) || !is.list(datasets)) {
          stop("Load and clean the CMS datasets before processing readmissions.")
        }
        
        ## Extract just readmissions dataset (which was ignored during the prior step)
        rawReadmissions <- datasets[["hospital_readmissions_reduction_program"]]
        ## If null/missing, then throw an exception
        if (is.null(rawReadmissions)) {
          stop("The hospital readmissions dataset was not found.")
        }
        
        ## Validate condition selection
        conditions <- input$conditions
        ## Ensure at least 1 condition is selected
        if (is.null(conditions) || length(conditions) == 0) {
          stop("Please select at least one readmissions condition.")
        }
        
        ## Run the cleanReadmissions() function
        cleanedReadmissions <- cleanReadmissions(
          data = rawReadmissions,
          condition = conditions,
          keepAllConditions = FALSE
        )
        
        ## Summarize the results
        summary <- tibble(
          Conditions = n_distinct(cleanedReadmissions$condition_code),
          Rows = nrow(cleanedReadmissions),
          Columns = ncol(cleanedReadmissions)
        )
        
        ## Store successful results
        readmissionsData(cleanedReadmissions)
        readmissionsSummary(summary)
        
        ## Final message:
        showNotification(
          "Readmissions data successfully processed.",
          id = "readmissions-status",
          type = "message",
          duration = NULL,
          closeButton = TRUE
        )
        
      }, error = function(e) {
        ## ERROR MESSAGE:
        showNotification(
          paste("Readmissions processing failed:", conditionMessage(e)),
          id = "readmissions-status",
          type = "error",
          duration = NULL,
          closeButton = TRUE
        )
      })
    }, ignoreInit = TRUE) ## wait to execute until click
    
    
    ## DISPLAY SUMMARY -------------------------------------------------------
    
    output$resultsUI <- renderUI({
      summary <- readmissionsSummary()
      ## If it's empty, hold off on displaying anything but the help message
      if (is.null(summary)) {
        return(helpText(
          "Processing results will appear here after the readmissions data are processed."
        ))
      }
      ## Otherwise, show it!
      tableOutput(ns("results"))
    })
    
    output$results <- renderTable({
      readmissionsSummary()
    })
    
    ## RETURN DATA ---------------------------------------------------------
    return(list(
      readmissions = reactive(readmissionsData()),
      summary = reactive(readmissionsSummary())
    ))
    
  })
}
