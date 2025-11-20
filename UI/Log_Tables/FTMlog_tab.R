ftmLog_tab <- function() {
  tabItem(
    tabName = "ftmLog",
    # DATE SELECTION
    box(
      title = "Select Date",
      width = 12,
      collapsible = FALSE,
      maximizable = FALSE,
      # From Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("ftmLog_from_date", "From:", value = Sys.Date() - 150)
      ),
      # To Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("ftmLog_to_date", "To:", value = Sys.Date())
      ),
      div(
        style = "display: inline-block; width: 20%; margin-bottom:-5px",
        actionButton("ftmLog_fetch_data", "Fetch Data", width = "100%", status = "danger")
      )
    ),

    ## Info boxes start ----
    fluidRow(
      column(
        width = 4,
        infoBoxOutput("totalNoOfMessage", width = 12)
      ),
      column(
        width = 4,
        infoBoxOutput("totalNoOfSuccessMessage", width = 12)
      ),
      column(
        width = 4,
        infoBoxOutput("totalNoOfFailMessage", width = 12)
      ),
    ),
    ## Info boxes end ----
    # pie chart Start --
    fluidRow(
      sortable(
        width = 12,
        box(
          title = "Message Send Count ( Within Selected Choice )",
          width = 12,
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          pickerInput(
            "FTM_MsgData_mod_app_form",
            "Select a Choice:",
            choices = list(
              "Module" = "Module",
              "Form" = "Form",
              "App" = "App",
              "User" = "User"
              # "Send Type" = "Send Type"
            ),
            selected = "Form",
            multiple = FALSE,
            options = pickerOptions(liveSearch = FALSE, actionsBox = FALSE)
          ),
          plotlyOutput("plot_bar_FTM_ModAppForm")
        )
      ),
    
      # sortable(
      #   width = 6,
      #   box(
      #     title = "Form Wise Message Status",
      #     width = 12,
      #     status = "olive",
      #     collapsible = TRUE,
      #     maximizable = TRUE,
      #     plotlyOutput("plot_bar_per_msgtypstatus")
      #   )
      # ),

      # new update
      # sortable(
      #   width = 6,
      #   box(
      #     title = "Message Type Status by Category",
      #     width = 12,
      #     status = "olive",
      #     collapsible = TRUE,
      #     maximizable = TRUE,

      #     # Dropdown to choose grouping
      #     selectInput(
      #       inputId = "FTM_MsgTypeData_mod_app_form",
      #       label = "Select a Choice:",
      #       choices = c(
      #         "Module" = "Module",
      #         "Form"   = "Form",
      #         "App"    = "App",
      #         "User"   = "User"
      #       ),
      #       selected = "Module"
      #     ),

      #     # Pie chart output
      #     plotlyOutput("plot_bar_per_msgtypstatus", height = "350px")
      #   )
      # ),


      sortable(
        width = 12,
        box(
          title = "Message Type Status by Category",
          width = 12,
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,

          # First dropdown: choose grouping
          selectInput(
            inputId = "FTM_MsgTypeData_mod_app_form",
            label = "Group Data By:",
            choices = c(
              "Module" = "Module",
              "Form"   = "Form",
              "App"    = "App",
              "User"   = "User"
            ),
            selected = "Form"
          ),

          # Second dropdown: will be updated dynamically
          uiOutput("FTM_Category_selector"),
          plotlyOutput("plot_bar_per_msgtypstatus", height = "400px")
        )
      ),
        sortable(
        width = 6,
        box(
          title = "Type Wise Send Message",
          width = 12,
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          plotlyOutput("plot_bar_per_msgtyp")
        )
      ),
      sortable(
        width = 6,
        box(
          title = "Hour Wise Send Message",
          width = 12,
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          plotlyOutput("plot_bar_per_daytime")
        )
      ),
      sortable(
        width = 12,
        box(
          title = "Message Per Form ( Within Selected Date )",
          width = 12,
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          pickerInput(
            "FTM_MsgData_timePeriod",
            "Select Time Period:",
            choices = list(
              "Daily" = "Daily",
              "Weekly" = "Weekly",
              "Monthly" = "Monthly"
            ),
            selected = "Monthly",
            multiple = FALSE,
            options = pickerOptions(liveSearch = FALSE, actionsBox = FALSE)
          ),
          plotlyOutput("plot_bar_FTM_ModRegPerTyp")
        )
      ),
    ),
    # pie chart end ---

    tabBox(
      title = "TABLE",
      width = 12,
      type = "tabs",
      status = "olive",
      solidHeader = TRUE,
      tabPanel(
        "List Of FTM Log",
        tags$script(HTML("
          $(document).on('click', 'button.action-btn-ftmlog', function() {
            var row_id = $(this).data('row-id');
            Shiny.setInputValue('ftmLog_button_click', row_id, {priority: 'event'});
          });
        ")),
        DTOutput("ftmLog_table"),
        downloadButton("ftmLog_table_dwnld", "Download")
      )
    ),
    ## Tab box end----


    # uiOutput("ftmLogDtl_badge"),
    # tabBox(
    #   title = "TABLE",
    #   width = 6,
    #   type = "tabs",
    #   status = "olive",
    #   solidHeader = TRUE,
    #   tabPanel(
    #     "Log",
    #     DTOutput("ftmLogDtl_table"),
    #     downloadButton("ftmLogDtl_table_dwnld", "Download")
    #   )
    # ) ## Tab box end----
  )
}
