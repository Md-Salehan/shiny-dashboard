
ftmLog_tab <- function(){
    tabItem(
        tabName = "ftmLog",
        #DATE SELECTION
        box(
            title = NULL, 
            width = 12,  
            collapsible = FALSE, 
            maximizable = FALSE,
            uiOutput("module_ftmLog_badge"),
            div(
                style = "display: inline-block; width: 100%;",
                pickerInput(
                    inputId = "module_ftmLog_autocomplete",
                    label = "Search and select Module",
                    choices = NULL, # Initially no choices, populated dynamically
                    multiple = FALSE,
                    options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE)
                )
            ),
            uiOutput("app_ftmLog_badge"),
            div(
                style = "display: inline-block; width: 100%;",
                pickerInput(
                    inputId = "app_ftmLog_autocomplete",
                    label = "Search and select App Name",
                    choices = NULL, # Initially no choices, populated dynamically
                    multiple = FALSE,
                    options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE)
                )
            ),
            # From Date Input
            div(
                style = "display: inline-block; width: 39.5%;",
                dateInput("ftmLog_from_date", "From:", value = Sys.Date() - 150)),
            # To Date Input
            div(
                style = "display: inline-block; width: 39.5%;",
                dateInput("ftmLog_to_date", "To:", value = Sys.Date())),
            div(
                style = "display: inline-block; width: 20%; margin-bottom:-5px",
                actionButton("ftmLog_fetch_data", "Fetch Data", width="100%", status = "danger")
                )
      ),

      fluidRow(
        tabBox(
          title = "TABLE",
          width = 12,
          type = "tabs",
          status = "olive",
          solidHeader = TRUE,
          tabPanel(
            "Log",
            tags$script(HTML("
          $(document).on('click', 'button.action-btn-ftmlog', function() {
            var row_id = $(this).data('row-id');
            Shiny.setInputValue('ftmLog_button_click', row_id, {priority: 'event'});
          });
        ")),
            DTOutput("ftmLog_table"),
            downloadButton("ftmLog_table_dwnld", "Download")
          )
        ),## Tab box end----

        box(
            title = NULL, 
            width = 12,  
            status = "lightblue",
            collapsible = FALSE, 
            maximizable = FALSE,
            uiOutput("ftmLogDtl_badge"),
            
            div(
                style = "display: inline-block; width: 100%;",
                pickerInput(
                    inputId = "app_ftmLog_autocomplete",
                    label = "Search and select App Name",
                    choices = NULL, # Initially no choices, populated dynamically
                    multiple = FALSE,
                    options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE)
                )
            ),
            div(
                style = "display: inline-block; width: 39.5%;",
                textInput(
                  inputId = "ftmLog_input",
                  label = "This is a disabled input:",
                  value = ""  # Leave blank initially
                ),
            div(
                style = "display: inline-block; width: 39.5%;",
                dateInput("ftmLog_to_date", "To:", value = Sys.Date())),
            div(
                style = "display: inline-block; width: 20%; margin-bottom:-5px",
                actionButton("ftmLog_fetch_data", "Fetch Data", width="100%", status = "danger")
                )
      ),

        

        tabBox(
          title = "TABLE",
          width = 6,
          type = "tabs",
          status = "olive",
          solidHeader = TRUE,
          
          
          tabPanel(
            "Log",
            DTOutput("ftmLogDtl_table"),
            downloadButton("ftmLogDtl_table_dwnld", "Download")
          )
        )## Tab box end----
      )
    )
    )
}