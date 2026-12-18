# 
# dataSelectionServer <- function(id, demo1, loadTrigger) {
#   
#   moduleServer(id, function(input, output, session) {
#     
#     # Store the raw CMS datasets
#     cmsData <- reactiveVal(NULL)
#     
#     # Store the currently selected datasets
#     selectedDatasets <- reactive({
#       input$datasets
#     })
#     
#     # Load CMS data when requested
#     observeEvent(loadTrigger(), {
#       
#       req(loadTrigger())
#       
#       selected <- input$datasets
#       
#       cmsData_loaded <- rawCMS(
#         datasetNames = selected,
#         quietly = FALSE
#       )
#       
#       cmsData(cmsData_loaded)
#       
#       updateSelectizeInput(
#         session = session,
#         inputId = "datasets",
#         choices = names(cmsData_loaded),
#         selected = character(0),
#         server = TRUE
#       )
#       
#     })
#     
#     # Apply Demo 1 configuration
#     observeEvent(demo1(), {
#       
#       req(!is.null(cmsData()))
#       
#       if (isTRUE(demo1())) {
#         
#         demoDatasets <- intersect(
#           demo1_config$datasets,
#           names(cmsData())
#         )
#         
#         updateSelectizeInput(
#           session,
#           "datasets",
#           selected = demoDatasets
#         )
#         
#       } else {
#         
#         updateSelectizeInput(
#           session,
#           "datasets",
#           selected = character(0)
#         )
#         
#       }
#       
#     }, ignoreInit = TRUE)
#     
#     # Return data and selections to the parent app
#     return(list(
#       cmsData = reactive(cmsData()),
#       selectedDatasets = selectedDatasets
#     ))
#     
#   })
# }


dataSelectionServer <- function(id, demo1) {
  
  moduleServer(id, function(input, output, session) {
    
    # Populate available datasets immediately; select none
    updateSelectizeInput(
      session = session,
      inputId = "datasets",
      choices = cmsDatasetNames,
      selected = character(0),
      server = TRUE
    )
    
    # Store the user's dataset selections
    selectedDatasets <- reactive({
      input$datasets
    })
    
    # Return selections to the parent app
    return(list(
      selectedDatasets = selectedDatasets
    ))
    
  })
}
