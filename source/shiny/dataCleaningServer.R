
dataCleaningServer <- function(id, retrievedData = NULL) {
  
  moduleServer(id, function(input, output, session) {
    
    #### Have to set the reactive values first
      ## Store the datasets selected for cleaning
      cmsDataToClean <- reactiveVal(NULL)
      
      ## Identify uploaded CMS datasets
      uploadedDatasets <- reactive({
        req(input$files)
        ## Allows the user to specify files
        fileNames <- tools::file_path_sans_ext(input$files$name)
        
        ## ERROR HANDLING: Match uploaded filenames to supported CMS datasets
        # matchedDatasets <- intersect(fileNames, cmsDatasetNames)
        ## Return the ones that match
        # matchedDatasets
        
        fileNames
      })
      
        ## Update the dataset selector when files are uploaded
        observeEvent(uploadedDatasets(), {
          
          updateSelectizeInput(
            session = session,
            inputId = "datasets",
            choices = uploadedDatasets(),
            selected = uploadedDatasets(),
            server = TRUE
          )
          
        })
        
        ## Populate the selector from previously retrieved data
        observeEvent(input$dataSource, {
          
          if (identical(input$dataSource, "retrieved")) {
            
            req(!is.null(retrievedData))
            
            availableDatasets <- names(retrievedData())
            
            updateSelectizeInput(
              session = session,
              inputId = "datasets",
              choices = availableDatasets,
              selected = availableDatasets,
              server = TRUE
            )
            
          }
          
        }, ignoreInit = TRUE)
        
        ## Load selected data only when the button is clicked
        observeEvent(input$clean, {
          
          selected <- input$datasets
          
          req(length(selected) > 0)
          
          if (identical(input$dataSource, "csv")) {
            
            req(input$files)
            
            selectedFiles <- input$files |>
              filter(tools::file_path_sans_ext(name) %in% selected)
            
            ## Read the selected CSV files
            cmsData_loaded <- selectedFiles |>
              mutate(
                dataset = tools::file_path_sans_ext(name)
              ) |>
              select(dataset, datapath) |>
              split(.$dataset) |>
              map(\(x) readr::read_csv(x$datapath[[1]], show_col_types = FALSE)) |>
              set_names(selected)
            
          } else {
            
            req(!is.null(retrievedData))
            
            cmsData_loaded <- retrievedData()[selected]
            
          }
          
          ## Store the selected data for the next cleaning step
          cmsDataToClean(cmsData_loaded)
          
          showNotification(
            paste(
              "Successfully loaded",
              length(cmsData_loaded),
              "dataset(s) for cleaning."
            ),
            type = "message"
          )
          
        }, ignoreInit = TRUE)
        
        ## Return data to the parent app
        return(list(
          cmsDataToClean = reactive(cmsDataToClean()),
          selectedDatasets = reactive(input$datasets)
        ))
        
      })
    }