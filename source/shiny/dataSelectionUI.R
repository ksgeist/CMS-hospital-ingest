
dataSelectionUI <- function(id) {
  
  ns <- NS(id)
  
  tagList(
    
    h4("Select Datasets"),
    
    selectizeInput(
      inputId = ns("datasets"),
      label = "CMS datasets to include",
      choices = NULL,
      selected = NULL,
      multiple = TRUE,
      options = list(
        plugins = list("remove_button"),
        placeholder = "Select CMS datasets"
      )
    )
    
    
  )
}
