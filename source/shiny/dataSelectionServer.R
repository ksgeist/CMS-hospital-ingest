## -------------------------------------------------------------------------- ##
## Author:     K.S. Geist
## Date:       17 December 2026
## Purpose:    Backend server script for the data selection module
## TO RUN:
#### REQUIRES `App.R`: shinyApp(ui = ui, server = server)

## DEVELOPER NOTES:
#### Takes as input user selection of CMS datasets from a predefined set available
#    in `retrieveCMShospitalAPI.R` as object `cmsDatasetNames`
#### Calls rawCMS() with those choices, which is the function wrapper from 
#    `retrieveCMShospitalAPI.R`. This is the API caller. 
#### Returns a reactive dataset, `cmsData`, usable downstream
#### Provides user with the option to download a .Rdata file for other use 

## -------------------------------------------------------------------------- ##

dataSelectionServer <- function(id, datadir) {
  
  moduleServer(id, function(input, output, session) {
    
    #### Have to set the reactive values first
    ## Store the retrieved CMS datasets
    cmsData <- reactiveVal(NULL)
    
    ## Populate the selector from the supported CMS dataset names (but select none)
    updateSelectizeInput(
      session = session,
      inputId = "datasets",
      choices = cmsDatasetNames,
      selected = character(0),
      server = TRUE
    )
    
    ## Enable retrieval only when at least one dataset is selected
    # observe({
    #   shinyjs::toggleState(
    #     id = "retrieve",
    #     condition = length(input$datasets) > 0
    #     )
    # })
    
    ## Retrieve selected datasets when the 'retrieve data' button is clicked
    observeEvent(input$retrieve, {
    
      ## This was when I was forcing someone to choose 1 dataset; dropped that
    #   ## Server-side validation (to make sure at least one dataset is chosen!)
    #   req(length(input$datasets) > 0)
    #   
    #   ## Capture selection for rawCMS()
    #   selected <- input$datasets
    
      ## Now allow the user to select nothing and it will still run
      selected <- if (is.null(input$datasets)) {
        character(0)
      } else {
        input$datasets
      }
      
      ## With proper error handling:
      tryCatch({
        
        ## Progress message in Shiny
        withProgress(
          message = "Retrieving CMS datasets",
          detail = "Connecting to the CMS Provider Hospital Data Catalog...",
          value = 0,
          {
            
            ## The actual call of rawCMS(), which passes the datasetNames captured
            ## through the UI, automatically runs it quietly, and captures the user
            ## selection for whether to save as .Rdata as well
            cmsData_loaded <- rawCMS(
              datasetNames = selected,
              odir = datadir,
              quietly = FALSE,
              saveRdata = isTRUE(input$saveRdata),
              ## Progress bar stats from rawCMS()
              progress = function(completed, total, detail) {
                setProgress(
                  value = completed / total,
                  detail = detail
                )}
              )
            
            ## Store the retrieved data for downstream modules
            cmsData(cmsData_loaded)
            
            ## Continue to update progress...
            incProgress(1)
          }
        )
        
        ## Upon completion, tell the user:
        showNotification(
          paste(
            "Successfully retrieved",
            length(cmsData_loaded),
            "dataset(s)."
          ),
          type = "message"
        )
        
      }, error = function(e) {
        
        showNotification(
          paste("CMS retrieval failed:", conditionMessage(e)), ". If errors continue, please use the standalone R module instead.",
          type = "error",
          duration = NULL
        )
        
      })
      
    }, ignoreInit = TRUE)
    
    ## Return data and selections to the parent app
    return(list(
      cmsData = reactive(cmsData()),
      selectedDatasets = reactive(input$datasets)
    ))
    
  })
}