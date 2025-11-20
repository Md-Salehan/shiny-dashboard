
emailOTP_log_view_server <- function(input, output,session, bearer_token,SERVER_URL, plot_colour){
    
  selected_modId <- reactiveVal("")

  dummyReactVal <- reactiveVal()
  dummyFunc <- function(){}

  module_badgeText <- "Fetching data, please wait..."
  module_badgeState <- reactiveVal(list(visible = TRUE, text = module_badgeText, exist=TRUE))
  moduleData <- reactiveVal(tibble())

  # Render the badge dynamically based on state
  output$module_email_OTP_log_badge <- renderUI({
    state <- module_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })
        # Observe API call
  observe({ 
    module_badgeState(list(visible = TRUE, text = module_badgeText, exist= TRUE))

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    req(token)  # Ensure token is not NULL

    api_body <- list(
        apiId = "SUA01012"
    )
    api_url <- paste0(server_url, "/SUF00174/Lov/getAllModMst")
    # Perform the async call
    handleApiCall(api_body, api_url, moduleData, token, module_badgeState, session, dummyFunc)
  })


  observe({
    data <- moduleData()
    # Ensure data is not null and contains the modNm column
    if (!is.null(data) && "modNm" %in% names(data)) {
        # Get distinct modNm values
        choices <- unique(data$modNm)
    } else {
        # Fallback to an empty list of choices
        choices <- character()
    }
    
    # Update the pickerInput with distinct modNm values
    updatePickerInput(
        session,
        inputId = "module_email_OTP_log_autocomplete",
        choices = choices
    )
  })

    # Update selected_modId when modNm is selected
  observeEvent(input$module_email_OTP_log_autocomplete, {
    data <- moduleData()
    
    if (!is.null(data)) {
      selected_row <- data[data$modNm == input$module_email_OTP_log_autocomplete, ]
      
      if (nrow(selected_row) > 0) {
        selected_modId(selected_row$modId[1])  # Use [1] in case of duplicates
      } else {
        selected_modId("")
      }
    }
  })





  email_OTP_logData <- reactiveVal(tibble())
  email_OTP_logStats <- reactiveVal(list())
  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")

    # Observe changes in the input and update reactiveVal
  observeEvent(input$email_OTP_log_from_date, {
    fd(input$email_OTP_log_from_date)
  })
  observeEvent(input$email_OTP_log_to_date, {
    td(input$email_OTP_log_to_date)
  })

 # Observe the fetch_data button click and make API call
#   observeEvent(input$email_OTP_log_fetch_data, {

#     # Disable the button and update text to "Fetching"
#     shinyjs::disable("email_OTP_log_fetch_data")
#     updateActionButton(session, "email_OTP_log_fetch_data", label = "Fetching...")

#     # Store reactive values in local variables outside the async block
#     token <- isolate(bearer_token())
#     from_date <- fd()
#     to_date <- td()
#     modId <- if (is.null(selected_modId()) || selected_modId() == "") "" else selected_modId()

#     # Convert dates to ISO 8601 format
#     from_date_iso <- format(as.POSIXct(from_date), "%Y-%m-%d")
#     to_date_iso <- format(as.POSIXct(to_date), "%Y-%m-%d")
      
#     # Prepare API body
#     api_body <- list(
#       apiId = "SUA01009",
#       criteria = list(
#         frDt = from_date_iso,
#         toDt = to_date_iso,
#         modId = modId
#       )
#     )
    
#     api_url <- paste0(SERVER_URL, "/SUF00174/getEmailLogView")

#     onEndCall <- function(){
#       # Re-enable the button and reset the text within the main session context
#       session$onFlushed(function() {
#         shinyjs::enable("email_OTP_log_fetch_data")
#         updateActionButton(session, "email_OTP_log_fetch_data", label = "Fetch Data")
#       })
#     }
#     # Perform the async call
#     handleApiCall2(api_body, api_url, function(obj,api_body) {
      
#       # Also set stats if available
#       if (!is.null(obj$content$qryRsltSet)) {
#         stats <- list(
#           totalOtpSend = obj$content$qryRsltSet$totalOtpSend,
#           totalOtpValidByUser = obj$content$qryRsltSet$totalOtpValidByUser,
#           totalOtpNotValidate = obj$content$qryRsltSet$totalOtpNotValidate
#         )
#         tbl <- as_tibble(obj$content$qryRsltSet$dtl)
#         tbl <- if (length(tbl) == 0) {
#             tibble(
#               message = "No data Found",
#               success = FALSE,
#               !!!as.list(api_body$criteria)
#             )
#           } else {
#             tbl <- mutate(tbl, success = TRUE)
    
#           }
         
#         email_OTP_logData(tbl)
#         email_OTP_logStats(stats)
#       }
# }, token, dummyReactVal, session, onEndCall)
#   })


 observeEvent(input$email_OTP_log_fetch_data, {
    # Disable the button and update text to "Fetching"
    shinyjs::disable("email_OTP_log_fetch_data")
    updateActionButton(session, "email_OTP_log_fetch_data", label = "Fetching...")

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    from_date <- fd()
    to_date <- td()
    # appId <- selected_appId()
    # modId <- selected_modId()
    modId <- if (is.null(selected_modId()) || selected_modId() == "") "" else selected_modId()

    # Convert dates to ISO 8601 format
    from_date_iso <- format(as.POSIXct(from_date), "%Y-%m-%d")
    to_date_iso <- format(as.POSIXct(to_date), "%Y-%m-%d")

    # Prepare API body
    api_body <- list(
      apiId = "SUA01009",
      criteria = list(
        frDt = from_date_iso,
        toDt = to_date_iso,
        modId = modId
      )
    )
    
    api_url <- paste0(server_url, "/SUF00174/getEmailLogView")

    onEndCall <- function() {
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("email_OTP_log_fetch_data")
        updateActionButton(session, "email_OTP_log_fetch_data", label = "Fetch Data")
      })
    }
    # Perform the async call
    handleApiCall(api_body, api_url, email_OTP_logData, token, dummyReactVal, session, onEndCall)
  })

  #INFOBOX
  # output$email_OTP_log_ttl_OTP_send <- renderInfoBox({
  #   req(email_OTP_logData())
    
  #   # Check if 'emailOtpLogNo' column exists
  #   otp_count <- if ("emailOtpLogNo" %in% names(email_OTP_logData())) {
  #     length(email_OTP_logData()$emailOtpLogNo)
  #   } else {
  #     0  # Default to 0 if column is missing
  #   }
    
  #   infoBox(
  #     value = otp_count,
  #     title = "Total OTP Send",
  #     icon = icon("bars", class = "fas fa-bars"),
  #     color = "primary"
  #   )
  # })

  # Render infoBox for total OTPs
  output$totalNumEmailOtp <- renderInfoBox({
    req(email_OTP_logData())
    
    # Check if 'otp' column exists
   email_otp_count <- if ("otp" %in% names(email_OTP_logData())) {
      length(email_OTP_logData()$otp)
    } else {
      0  # Default to 0 if column is missing
    }
    
    infoBox(
      value = email_otp_count,
      title = "Total Num OTP",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })
  
  # Render infoBox for valid OTPs
  output$totalValidEmailOtp <- renderInfoBox({
    req(email_OTP_logData())
    
    # Check if 'validateOtp' column exists and filter it if present
    valid_email_otp_count <- if ("validateOtp" %in% names(email_OTP_logData())) {
      length((email_OTP_logData() %>% filter(validateOtp != 0))$validateOtp)
    } else {
      0  # Default to 0 if column is missing
    }
    
    infoBox(
      value = valid_email_otp_count,
      title = "Total Num Valid OTP",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })
  
  # Render infoBox for invalid OTPs
  output$totalunValidEmailOtp <- renderInfoBox({
    req(email_OTP_logData())
    
    # Calculate invalid OTP count only if 'otp' and 'validateOtp' columns are present
    if ("otp" %in% names(email_OTP_logData()) && "validateOtp" %in% names(email_OTP_logData())) {
      invalid_email_otp_count <- length(email_OTP_logData()$otp) - length((email_OTP_logData() %>% filter(validateOtp != 0))$validateOtp)
    } else {
      invalid_email_otp_count <- 0  # Default to 0 if columns are missing
    }
    
    infoBox(
      value = invalid_email_otp_count,
      title = "Total Num Invalid OTP",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })

 #Bar-Graph
  output$plot_numOfEmailOtpByType <- renderPlotly({
    
    if(length(email_OTP_logData()))
      email_OTP_logData() %>% 
      group_by(otpTypNm) %>% 
      summarise(Quantity = n_distinct(otp)) %>% 
      arrange(Quantity) %>% 
      plot_ly(
        x = ~otpTypNm,
        y = ~Quantity,
        type = "bar",
        marker = list(color = plot_colour),
        orientation = "v"
      ) %>% 
      layout(
        xaxis = list(title = "Type"),
        yaxis = list(title = "Number of OTP") 
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })

 # Total OTP per Form
  output$plot_pie_emailOtpByFormAndApp <- renderPlotly({
    if(length(email_OTP_logData())){
      # Data wrangling
      #replacing formId with appId if formId is NA
      data <- email_OTP_logData() %>%
        mutate(formId = ifelse(is.na(formId), appId, formId)) %>%
        mutate(formId = ifelse(is.na(formId), "TESTING", formId))
      #removing row if formId is NA
      data <- data %>% filter(formId != "")
      
      data %>% 
        group_by(formId) %>%
        summarise(
          count = n_distinct(otp), 
          FORM_NAME = first(otpTypNm),
          .groups = 'drop') %>%  # Drop extra grouping
        arrange(desc(count)) %>% 
        mutate(formId = factor(formId, levels = rev(.$formId))) %>% 
        plot_ly(
          labels = ~formId,   # Correctly map the labels
          values = ~count, # Map the values to be used in the pie chart
          type = "pie",
          text = ~FORM_NAME,   # Additional text for tooltip
          hoverinfo = 'label+value+text',  # Include formId, count, and FORM_NAME in tooltip
          textinfo = 'none' 
        ) %>% 
        layout(
          xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
          yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE)
        ) %>%
        plotly::config(displayModeBar = FALSE)
    }
    
  })

  output$plot_bar_emailotp_daywise <- renderPlotly({
    if (length(email_OTP_logData())) {
      # Generate a sequence of time periods based on the selected time period
      email_time_period_seq <- switch(input$Email_OtpData_timePeriod,
        "Monthly" = seq(floor_date(fd(), "month"), td(), by = "month"),
        "Weekly" = seq(floor_date(fd(), "week"), td(), by = "week"),

        # "Yearly" = seq(floor_date(fd(), "year"), td(), by = "year"),
        NULL # For "Daily", no predefined sequence
      )
      print(email_time_period_seq)

      # Prepare and aggregate the data
      aggregated_data <- email_OTP_logData() %>%
        mutate(logDt = as.POSIXct(logDt, format = "%Y-%m-%d", tz = "UTC")) %>%
        mutate(
          Email_time_period = case_when(
            input$Email_OtpData_timePeriod == "Daily" ~ logDt,
            input$Email_OtpData_timePeriod == "Monthly" ~ floor_date(logDt, "month"),
            input$Email_OtpData_timePeriod == "Weekly" ~ floor_date(logDt, "week")
          )
        ) %>%
        group_by(Email_time_period, emailOtpLogNo) %>%
        summarise(count = n(), .groups = "drop", formNm = first(formNm)) %>%
        mutate(display_time_period = Email_time_period)
output$plot_bar_emailotp_daywise <- renderPlotly({
  if (length(email_OTP_logData())) {
    # Generate a sequence of time periods based on the selected time period
    email_time_period_seq <- switch(input$Email_OtpData_timePeriod,
      "Monthly" = seq(floor_date(fd(), "month"), td(), by = "month"),
      "Weekly" = seq(floor_date(fd(), "week"), td(), by = "week"),
      NULL # For "Daily", no predefined sequence
    )

    # Prepare and aggregate the data
    aggregated_data <- email_OTP_logData() %>%
      mutate(logDt = as.POSIXct(logDt, format = "%Y-%m-%d", tz = "UTC")) %>%
      mutate(
        Email_time_period = case_when(
          input$Email_OtpData_timePeriod == "Daily" ~ logDt,
          input$Email_OtpData_timePeriod == "Monthly" ~ floor_date(logDt, "month"),
          input$Email_OtpData_timePeriod == "Weekly" ~ floor_date(logDt, "week")
        )
      ) %>%
      group_by(Email_time_period, emailOtpLogNo) %>%
      summarise(count = n(), .groups = "drop", formNm = first(formNm)) %>%
      mutate(display_time_period = Email_time_period) %>%
      filter(!is.na(formNm) & formNm != "")  # <-- Filter out empty formNm

    # Ensure all time periods are represented, filling missing ones with count = 0
    complete_data <- if (input$Email_OtpData_timePeriod != "Daily") {
      exp <- expand.grid(
        Email_time_period = email_time_period_seq,
        formNm = unique(aggregated_data$formNm),
        stringsAsFactors = FALSE
      )

      exp %>%
        left_join(aggregated_data, by = c("Email_time_period", "formNm")) %>%
        mutate(count = ifelse(is.na(count), 0, count)) %>%
        mutate(display_time_period = Email_time_period) %>%
        filter(!is.na(formNm) & formNm != "")  # <-- Filter again after join
    } else {
      aggregated_data
    }

    complete_data <- if (input$Email_OtpData_timePeriod == "Monthly") {
      complete_data %>%
        mutate(
          display_time_period = format(Email_time_period, "%b %Y"),
          display_time_period = factor(display_time_period, levels = unique(format(Email_time_period, "%b %Y")))
        )
    } else {
      complete_data
    }

    bar_data <- if (input$Email_OtpData_timePeriod == "Yearly") {
      complete_data %>%
        mutate(
          display_time_period = case_when(
            input$Email_OtpData_timePeriod == "Yearly" ~ format(as.POSIXct(Email_time_period, tz = "UTC"), "%Y"),
            TRUE ~ as.character(Email_time_period)
          )
        )
    } else {
      complete_data
    }

    # Generate the plot
    plot_ly(
      bar_data,
      x = ~display_time_period,
      y = ~count,
      color = ~formNm,
      type = "bar",
      orientation = "v"
    ) %>%
      layout(
        xaxis = list(title = "Dates"),
        yaxis = list(title = "Form Count"),
        barmode = "stack"
      ) %>%
      plotly::config(displayModeBar = TRUE)
  }
})
      print(aggregated_data)
      # Ensure all time periods are represented, filling missing ones with count = 0
      complete_data <- if (input$Email_OtpData_timePeriod != "Daily") {
        exp <- expand.grid(
          Email_time_period = email_time_period_seq,
          formNm = unique(aggregated_data$formNm),
          stringsAsFactors = FALSE
        )

        exp %>%
          left_join(aggregated_data, by = c("Email_time_period", "formNm")) %>%
          mutate(count = ifelse(is.na(count), 0, count)) %>%
          mutate(display_time_period = Email_time_period)
      } else {
        aggregated_data
      }



      complete_data <- if (input$Email_OtpData_timePeriod == "Monthly") {
        complete_data %>%
          mutate(
            display_time_period = format(Email_time_period, "%b %Y"),
            display_time_period = factor(display_time_period, levels = unique(format(Email_time_period, "%b %Y")))
          )
      } else {
        complete_data
      }


      print(complete_data)
      # Fix display_time_period calculation with explicit handling of time zones
      bar_data <- if (input$Email_OtpData_timePeriod == "Yearly") {
        complete_data %>%
          mutate(
            display_time_period = case_when(
              input$Email_OtpData_timePeriod == "Yearly" ~ format(as.POSIXct(Email_time_period, tz = "UTC"), "%Y"),
              TRUE ~ as.character(Email_time_period) # For other cases, keep the original Email_time_period
            )
          )
      } else {
        complete_data
      }

      # Generate the plot
      plot_ly(
        bar_data,
        x = ~display_time_period, # Use the formatted display_time_period for the x-axis
        y = ~count, # Number of OTPs per time period
        color = ~formNm, # Color based on formId
        type = "bar", # Use bar type for bar chart
        orientation = "v"
      ) %>%
        layout(
          xaxis = list(title = "Dates"),
          yaxis = list(title = "Form Count"),
          barmode = "stack" # Optional: 'stack' if you want stacked bars, remove for grouped bars
        ) %>%
        plotly::config(displayModeBar = TRUE)
    }
  })
output$email_OTP_log_table <- renderDT({
    req(email_OTP_logData())
    if (length(email_OTP_logData())) {
      datatable(email_OTP_logData(),
        selection = "single",
        options = list(
          scrollX = TRUE,
          pageLength = 5, # Default number of rows
          lengthMenu = c(5, 10, 25, 50) # Options for number of rows to display
        )
      )
    }
  })

  # Download handler for exporting data as CSV
  output$email_OTP_log_table_dwnld <- downloadHandler(
    filename = function() {
      paste("Excel_Log_Download_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(email_OTP_logData(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )


}