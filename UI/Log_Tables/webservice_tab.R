webserviceLog_tab <- function() {
    tabItem(
        tabName = "webserviceLog",
        # DATE SELECTION
        box(
            title = NULL,
            width = 12,
            collapsible = FALSE,
            maximizable = FALSE,
            # From Date Input
            div(
                style = "display: inline-block; width: 39.5%;",
                dateInput("webserviceLog_from_date", "From:", value = Sys.Date() - 150)
            ),
            # To Date Input
            div(
                style = "display: inline-block; width: 39.5%;",
                dateInput("webserviceLog_to_date", "To:", value = Sys.Date())
            ),
            div(
                style = "display: inline-block; width: 20%; margin-bottom:-5px",
                actionButton("webserviceLog_fetch_data", "Fetch Data", width = "100%", status = "danger")
            )
            # uiOutput("user_webserviceLog_badge")
            # div(
            #     style = "display: inline-block; width: 100%;",
            #     pickerInput(
            #         inputId = "user_webserviceLog_autocomplete",
            #         label = "Search and select Module",
            #         choices = NULL, # Initially no choices, populated dynamically
            #         multiple = FALSE,
            #         options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE)
            #     )
            # )
        ),

        # ---- UI: Web Service Userwise Plot ----

        fluidRow(
            sortable(
                width = 12,
                box(
                    title = "Total Web Service Calls (Userwise)",
                    width = 12,
                    status = "olive",
                    collapsible = TRUE,
                    maximizable = TRUE,
                    plotlyOutput("plot_ws_userwise")
                )
            ),
            column(
                width = 6,
                box(
                    title = "Appwise Count",
                    width = 12,
                    status = "olive",
                    collapsible = TRUE,
                    maximizable = TRUE,
                    plotlyOutput("plot_ws_appwise")
                )
            ),
              sortable(
        width = 12,
        box(
          title = "Web Service Per App ( Within Selected Date )",
          width = 12,
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          pickerInput(
            "WS_MsgData_timePeriod",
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
          plotlyOutput("plot_bar_WS_ModRegPerTyp")
        )
      ),
        ),
        tabBox(
            title = "TABLE",
            width = 12,
            type = "tabs",
            status = "olive",
            solidHeader = TRUE,
            tabPanel(
                "Last Login Date & Time",
                DTOutput("webserviceLog_table"),
                downloadButton("webserviceLog_table_dwnld", "Download")
            )
        ) ## Tab box end----
    )
}
