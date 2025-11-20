email_OTP_log_view_tab <- function() {
    tabItem(
        tabName = "email_OTP_log",
        # DATE SELECTION
        box(
            title = NULL,
            width = 12,
            collapsible = FALSE,
            maximizable = FALSE,
            # uiOutput("module_email_OTP_log_badge"),
            # div(
            #     style = "display: inline-block; width: 100%;",
            #     pickerInput(
            #         inputId = "module_email_OTP_log_autocomplete",
            #         label = "Search and select Module",
            #         choices = NULL, # Initially no choices, populated dynamically
            #         multiple = FALSE,
            #         options = pickerOptions(liveSearch = TRUE, actionsBox = TRUE)
            #     )
            # ),
            # From Date Input
            div(
                style = "display: inline-block; width: 39.5%;",
                dateInput("email_OTP_log_from_date", "From:", value = Sys.Date() - 150)
            ),
            # To Date Input
            div(
                style = "display: inline-block; width: 39.5%;",
                dateInput("email_OTP_log_to_date", "To:", value = Sys.Date())
            ),
            div(
                style = "display: inline-block; width: 20%; margin-bottom:-5px",
                actionButton("email_OTP_log_fetch_data", "Fetch Data", width = "100%", status = "danger")
            )
        ),


        ## Info boxes ----
        fluidRow(
            column(
                width = 4,
                infoBoxOutput("totalNumEmailOtp", width = 12)
            ),
            column(
                width = 4,
                infoBoxOutput("totalValidEmailOtp", width = 12)
            ),
            column(
                width = 4,
                infoBoxOutput("totalunValidEmailOtp", width = 12)
            )
        ),
        fluidRow(
            sortable(
                width = 12,
                box(
                    title = "Number of OTPs by Type",
                    width = 12,
                    status = "olive",
                    collapsible = TRUE,
                    maximizable = TRUE,
                    plotlyOutput("plot_numOfEmailOtpByType")
                )
            ),
              sortable(
        width = 6,
        box(
          title = "SMS used by Form and App",
          width = 12,  
          status = "olive",
          collapsible = TRUE,
          maximizable = TRUE,
          
          plotlyOutput("plot_pie_emailOtpByFormAndApp")
          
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
            "Email_OtpData_timePeriod",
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
          plotlyOutput("plot_bar_emailotp_daywise")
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
                    DTOutput("email_OTP_log_table"),
                    downloadButton("email_OTP_log_table_dwnld", "Download")
                )
            ) ## Tab box end----
        )
    )
}
