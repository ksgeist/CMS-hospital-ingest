dataCleaningUI <- function(id) {
  
  ns <- NS(id)
  
  tagList(
    
    h4("Clean and Prepare Data"),
    
    helpText(
      "Upload previously downloaded CMS CSV files, or use datasets ",
      "retrieved earlier in this session. Cleaning only runs when requested."
    ),
    
    radioButtons(
      inputId = ns("dataSource"),
      label = "Data source:",
      choices = c(
        "Use datasets retrieved in this session" = "retrieved",
        "Upload existing CSV files" = "csv"
      ),
      selected = "retrieved"
    ),
    
    textInput(
      inputId = ns("dataDirectory"),
      label = "CMS data directory:",
      value = getwd(),
      placeholder = "Enter the directory containing CMS CSV files"
    ),
    
    actionButton(
      inputId = ns("browseDirectory"),
      label = "Browse...",
      icon = icon("folder-open")
    ),
    
    ## Select which datasets to prepare
    selectizeInput(
      inputId = ns("datasets"),
      label = "Datasets to clean:",
      choices = NULL,
      selected = NULL,
      multiple = TRUE,
      options = list(
        plugins = list("remove_button"),
        placeholder = "Select datasets to clean"
      )
    ),
    
    ## Explicitly trigger loading and cleaning
    actionButton(
      inputId = ns("clean"),
      label = "Load Data for Cleaning",
      icon = icon("broom"),
      class = "btn-primary"
    )
    
  )
}