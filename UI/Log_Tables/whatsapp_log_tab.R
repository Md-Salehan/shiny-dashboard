whatsappLog_tab <- function() {
  tabItem(
    tabName = "whatsappLog",
    # DATE SELECTION
    box(
      title = NULL,
      width = 12,
      collapsible = FALSE,
      maximizable = FALSE,
      # uiOutput("module_whatsappLog_badge"),
      # div(
      #     style = "display: inline-block; width: 100%;",
      #     pickerInput(
      #         inputId = "module_whatsappLog_autocomplete",
      #         label = "Search and select Module",
      #         choices = NULL, # Initially no choices, populated dynamically
      #         multiple = FALSE,
      #         options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE)
      #     )
      # ),
      # uiOutput("app_whatsappLog_badge"),
      # div(
      #     style = "display: inline-block; width: 100%;",
      #     pickerInput(
      #         inputId = "app_whatsappLog_autocomplete",
      #         label = "Search and select App Name",
      #         choices = NULL, # Initially no choices, populated dynamically
      #         multiple = FALSE,
      #         options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE)
      #     )
      # ),
      # From Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("whatsappLog_from_date", "From:", value = Sys.Date() - 150)
      ),
      # To Date Input
      div(
        style = "display: inline-block; width: 39.5%;",
        dateInput("whatsappLog_to_date", "To:", value = Sys.Date())
      ),
      div(
        style = "display: inline-block; width: 20%; margin-bottom:-5px",
        actionButton("whatsappLog_fetch_data", "Fetch Data", width = "100%", status = "danger")
      )
    ),
    fluidRow(
      sortable(
        width = 12,
        box(
          title = "Whatsapp Message ( Within Selected Choice )",
          width = 12,
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          pickerInput(
            "Whatsapp_msg_mod_app_form",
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
          plotlyOutput("plot_bar_WhatsApp")
        )
      ),
      sortable(
        width = 6,
        box(
          title = "File Type Wise File Upload",
          width = 12,
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          plotlyOutput("plot_bar_per_file_typ")
        )
      ),
      sortable(
        width = 6,
        box(
          title = "Form and App Wise File Upload",
          width = 12,
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          plotlyOutput("plot_pie_per_module")
        )
      )
    ),
    # New Box for Top 10 Senders
    fluidRow(
      sortable(
        width = 12,
        box(
          title = "Formwise Top 10 Senders",
          width = 12,
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          plotlyOutput("top_senders_plot")
        )
      ),
      sortable(
        width = 12,
        box(
          title = "Formwise Top 10 Receivers",
          width = 12,
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          plotlyOutput("plot_bar_top_receivers")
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
            "whatapp_MsgData_timePeriod",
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
          plotlyOutput("plot_bar_transaction_daywise")
        )
      )
    ),
    tabBox(
      title = "TABLE",
      width = 12,
      type = "tabs",
      status = "olive",
      solidHeader = TRUE,
      tabPanel(
        "Last Login Date & Time",
        DTOutput("whatsappLog_table"),
        downloadButton("whatsappLog_table_dwnld", "Download")
      )
    ) ## Tab box end----
  )
}
