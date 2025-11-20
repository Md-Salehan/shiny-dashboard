mobAppSpecific_tab <- function(){
    tabItem(
    tabName = "mobAppSpecific_tab",
    #DATE SELECTION
    box(
      title = "Select Date and User", 
      width = 12, 
      collapsible = FALSE, 
      maximizable = FALSE,
      # From Date Input
      uiOutput("mobAppUserDtlCall_spTab_badge"),
      div(
          style = "display: inline-block; width: 100%;",
          pickerInput(
            inputId = "mobAppSp_autocomplete",
            label = "Search and select user",
            choices = NULL, # Initially no choices, populated dynamically
            multiple = FALSE,
            options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE)
          )
      ),
      div(
        style = "display: inline-block; width: 100%;",
        div(
          style = "display: inline-block; width: 39.5%;",
          dateInput("mobAppSp_from_date", "From:", value = Sys.Date() - 250)
        ),
        # To Date Input
        div(
          style = "display: inline-block; width: 39.5%;",
          dateInput("mobAppSp_to_date", "To:", value = Sys.Date())
        ),
        div(
          style = "display: inline-block; width: 20%; margin-bottom:-5px",
          actionButton("mobAppSp_fetch_data", "Fetch Data", width="100%", status = "danger")
        )
      )
    ),

    fluidRow(
      sortable(
        width = 6,
        box(
          title = "Force Logout", 
          width = 12, 
          status = "olive",
          collapsible = TRUE, 
          maximizable = TRUE,
          plotlyOutput("plot_pie_frcLgOut")
        )
      ),
      sortable(
        width = 6,
        ## Tab box ----
        tabBox(
          title = "TABLE",
          width = 12,
          type = "tabs",
          status = "olive",
          solidHeader = TRUE,
          
          
          tabPanel(
            "Last Login Date & Time",
            DTOutput("mobLogUserSp_table"),
            downloadButton("mobLogSpUser_dwnld", "Download")
          )
        )## Tab box end----
      ),
      sortable(
        width = 6,
        ## Tab box ----
        tabBox(
          title = "TABLE",
          width = 12,
          type = "tabs",
          status = "olive",
          solidHeader = TRUE,
          
          
          tabPanel(
            "Last API Access Date & Time",
            DTOutput("mobLastApiSp_table"),
            downloadButton("mobLastApiSp_dwnld", "Download")
          )
        )## Tab box end----
      ),

      sortable(
        width = 12,
        box(
          title = "Logins", 
          width = 12, 
          status = "olive",
          collapsible = TRUE, 
          maximizable = TRUE,
          pickerInput(
            "MobSp_timePeriod",
            "Select Time Period:",
            choices = list(
              "Daily" = "Daily",
              "Monthly" = "Monthly",
              "Yearly" = "Yearly"
            ),
            selected = "Monthly",
            multiple = FALSE,
            options = pickerOptions(liveSearch = FALSE, actionsBox = FALSE)
          ),
          plotlyOutput("plot_bar_mobSpLogin")
        )
      ),

    #   sortable(
    #     width = 12,
    #     box(
    #       title = "Active Period", 
    #       width = 12, 
    #       status = "olive",
    #       collapsible = TRUE, 
    #       maximizable = TRUE,
    #       # pickerInput(
    #       #   "intSp_ActTimePeriod",
    #       #   "Select Time Period:",
    #       #   choices = list(
    #       #     "Daily" = "Daily",
    #       #     "Monthly" = "Monthly",
    #       #     "Yearly" = "Yearly"
    #       #   ),
    #       #   selected = "Monthly",
    #       #   multiple = FALSE,
    #       #   options = pickerOptions(liveSearch = FALSE, actionsBox = FALSE)
    #       # ),

    #       plotlyOutput("plot_line_mobActLogPeriod")
    #     )
    # )
    )
  )
}