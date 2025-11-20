
ftmDetailsViewLog_tab <- function(){
    tabItem(
        tabName = "ftmDetailsViewLog",
        #DATE SELECTION
        box(
            title = NULL, 
            width = 12,  
            collapsible = FALSE, 
            maximizable = FALSE,
            uiOutput("user_ftmDetailsViewLog_badge"),
            div(
                style = "display: inline-block; width: 100%;",
                pickerInput(
                    inputId = "user_ftmDetailsViewLog_autocomplete",
                    label = "Search and select Module",
                    choices = NULL, # Initially no choices, populated dynamically
                    multiple = FALSE,
                    options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE)
                )
            ),
            # From Date Input
            div(
                style = "display: inline-block; width: 39.5%;",
                dateInput("ftmDetailsViewLog_from_date", "From:", value = Sys.Date() - 150)),
            # To Date Input
            div(
                style = "display: inline-block; width: 39.5%;",
                dateInput("ftmDetailsViewLog_to_date", "To:", value = Sys.Date())),
            div(
                style = "display: inline-block; width: 20%; margin-bottom:-5px",
                actionButton("ftmDetailsViewLog_fetch_data", "Fetch Data", width="100%", status = "danger")
                )
                
        )

        # tabBox(
        #   title = "TABLE",
        #   width = 12,
        #   type = "tabs",
        #   status = "olive",
        #   solidHeader = TRUE,
          
          
        #   tabPanel(
        #     "Last Login Date & Time",
        #     DTOutput("ftmDetailsViewLog_table"),
        #     downloadButton("ftmDetailsViewLog_table_dwnld", "Download")
        #   )
        # )## Tab box end----
    )
}