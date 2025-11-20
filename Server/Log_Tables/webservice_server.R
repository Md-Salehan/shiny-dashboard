webserviceLog_Server <- function(input, output, session, bearer_token, SERVER_URL, plot_colour) {
  selected_userId <- reactiveVal("")

  dummyReactVal <- reactiveVal()
  dummyFunc <- function() {}

  user_badgeText <- "Fetching data, please wait..."
  user_badgeState <- reactiveVal(list(visible = TRUE, text = user_badgeText, exist = TRUE))
  userData <- reactiveVal(tibble())

  # Render the badge dynamically based on state
  output$user_webserviceLog_badge <- renderUI({
    state <- user_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })
  # Observe API call
  # observe({
  #   user_badgeState(list(visible = TRUE, text = user_badgeText, exist= TRUE))

  #   # Store reactive values in local variables outside the async block
  #   token <- isolate(bearer_token())
  #   req(token)  # Ensure token is not NULL

  #   api_body <- list(
  #       apiId = "SUA01014"
  #   )
  #   api_url <- paste0(SERVER_URL, "/SUF00174/Lov/getAllUser")
  #   # Perform the async call
  #   handleApiCall(api_body, api_url, userData, token, user_badgeState, session, dummyFunc)
  # })


  #   observe({
  #     data <- userData()
  #     # Ensure data is not null and contains the userNm column
  #     if (!is.null(data) && "userNm" %in% names(data)) {
  #         # Get distinct userNm values
  #         choices <- c("",unique(data$userNm))
  #     } else {
  #         # Fallback to an empty list of choices
  #         choices <- character()
  #     }

  #     # Update the pickerInput with distinct userNm values
  #     updatePickerInput(
  #         session,
  #         inputId = "user_webserviceLog_autocomplete",
  #         choices = choices
  #     )
  #   })

  #     # Update selected_userId when userNm is selected
  # observeEvent(input$user_webserviceLog_autocomplete, {
  #   data <- userData()

  #   if (!is.null(data)) {
  #     selected_row <- data[data$userNm == input$user_webserviceLog_autocomplete, ]

  #     if (nrow(selected_row) > 0) {
  #       selected_userId(selected_row$userId[1])  # Use [1] in case of duplicates
  #     } else {
  #       selected_userId("")
  #     }
  #   }
  # })




  webserviceLogData <- reactiveVal(tibble())
  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")

  # Observe changes in the input and update reactiveVal
  observeEvent(input$webserviceLog_from_date, {
    fd(input$webserviceLog_from_date)
  })
  observeEvent(input$webserviceLog_to_date, {
    td(input$webserviceLog_to_date)
  })

  # Observe the fetch_data button click and make API call
  observeEvent(input$webserviceLog_fetch_data, {
    # Disable the button and update text to "Fetching"
    shinyjs::disable("webserviceLog_fetch_data")
    updateActionButton(session, "webserviceLog_fetch_data", label = "Fetching...")

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    from_date <- fd()
    to_date <- td()
    userId <- selected_userId()

    # Convert dates to ISO 8601 format
    from_date_iso <- format(as.POSIXct(from_date), "%Y-%m-%d")
    to_date_iso <- format(as.POSIXct(to_date), "%Y-%m-%d")
    userId <- if (is.null(selected_userId()) || selected_userId() == "") "" else selected_userId()


    # Prepare API body
    api_body <- list(
      apiId = "SUA01008",
      criteria = list(
        frDt = from_date_iso,
        toDt = to_date_iso,
        userId = userId
      )
    )

    api_url <- paste0(server_url, "/SUF00174/getWebserviceLogView")

    onEndCall <- function() {
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("webserviceLog_fetch_data")
        updateActionButton(session, "webserviceLog_fetch_data", label = "Fetch Data")
      })
    }
    # Perform the async call
    handleApiCall(api_body, api_url, webserviceLogData, token, dummyReactVal, session, onEndCall)
  })


  # ---- Plot: Web Service Count (Userwise) ----
  output$plot_ws_userwise <- renderPlotly({
    data <- webserviceLogData()

    if (!is.null(data) && nrow(data) > 0) {
      df <- data %>%
        group_by(userNm, wsDesc) %>%
        summarise(total_calls = n(), .groups = "drop") %>%
        arrange(desc(total_calls))

      plot_ly(
        df,
        x = ~userNm,
        y = ~total_calls,
        color = ~wsDesc,
        type = "bar",
        text = ~ paste(
          "User:", userNm,
          "<br>WS:", wsDesc,
          "<br>Count:", total_calls
        ),
        hoverinfo = "text",
        textinfo = "none",
        textposition = "none"  # ensures text is only shown on hover
      ) %>%
        layout(
          title = "Total Web Service Calls (Userwise)",
          xaxis = list(title = "User"),
          yaxis = list(title = "Total Calls"),
          barmode = "stack"
        )
    }
  })

  # ---- Pie Chart: Appwise Count ----
  output$plot_ws_appwise <- renderPlotly({
    data <- webserviceLogData()

    if (!is.null(data) && nrow(data) > 0) {
      df <- data %>%
        group_by(appNm) %>%
        summarise(total_calls = n(), .groups = "drop") %>%
        arrange(desc(total_calls))

      plot_ly(
        df,
        labels = ~appNm,
        values = ~total_calls,
        type = "pie",
        textinfo = "label+percent",
        hoverinfo = "label+value+percent"
      ) %>%
        layout(title = "Web Service Calls (Appwise)")
    }
  })

  output$plot_bar_WS_ModRegPerTyp <- renderPlotly({
    if (length(webserviceLogData())) {
      # Generate a sequence of time periods based on the selected time period
      ws_time_period_seq <- switch(input$WS_MsgData_timePeriod,
        "Monthly" = seq(floor_date(fd(), "month"), td(), by = "month"),
        "Weekly" = seq(floor_date(fd(), "week"), td(), by = "week"),

        # "Yearly" = seq(floor_date(fd(), "year"), td(), by = "year"),
        NULL # For "Daily", no predefined sequence
      )
      print(ws_time_period_seq)

      # Prepare and aggregate the data
      aggregated_data <- webserviceLogData() %>%
        mutate(runDt = as.POSIXct(runDt, format = "%Y-%m-%d", tz = "UTC")) %>%
        mutate(
          ws_time_period = case_when(
            input$WS_MsgData_timePeriod == "Daily" ~ runDt,
            input$WS_MsgData_timePeriod == "Monthly" ~ floor_date(runDt, "month"),
            input$WS_MsgData_timePeriod == "Weekly" ~ floor_date(runDt, "week")
          )
        ) %>%
        group_by(ws_time_period, appId) %>%
        summarise(count = n(), .groups = "drop", appNm = first(appNm)) %>%
        mutate(display_time_period = ws_time_period)

      print(aggregated_data)
      # Ensure all time periods are represented, filling missing ones with count = 0
      complete_data <- if (input$WS_MsgData_timePeriod != "Daily") {
        exp <- expand.grid(
          ws_time_period = ws_time_period_seq,
          appNm = unique(aggregated_data$appNm),
          stringsAsFactors = FALSE
        )

        exp %>%
          left_join(aggregated_data, by = c("ws_time_period", "appNm")) %>%
          mutate(count = ifelse(is.na(count), 0, count)) %>%
          mutate(display_time_period = ws_time_period)
      } else {
        aggregated_data
      }



      complete_data <- if (input$WS_MsgData_timePeriod == "Monthly") {
        complete_data %>%
          mutate(
            display_time_period = format(ws_time_period, "%b %Y"),
            display_time_period = factor(display_time_period, levels = unique(format(ws_time_period, "%b %Y")))
          )
      } else {
        complete_data
      }


      print(complete_data)
      # Fix display_time_period calculation with explicit handling of time zones
      bar_data <- if (input$WS_MsgData_timePeriod == "Yearly") {
        complete_data %>%
          mutate(
            display_time_period = case_when(
              input$WS_MsgData_timePeriod == "Yearly" ~ format(as.POSIXct(ws_time_period, tz = "UTC"), "%Y"),
              TRUE ~ as.character(ws_time_period) # For other cases, keep the original ws_time_period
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
        color = ~appNm, # Color based on appId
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

  # Data table rendering
  output$webserviceLog_table <- renderDT({
    if (length(webserviceLogData())) {
      datatable(webserviceLogData(),
        selection = "single",
        options = list(
          scrollX = TRUE,
          pageLength = 5, # Default number of rows
          lengthMenu = c(5, 10, 25, 50) # Options for number of rows to display
        )
      ) %>%
        formatDate("loginDt", method = "toLocaleDateString", params = list("en-GB"))
    }
  })

  # Download handler for exporting data as CSV
  output$webserviceLog_table_dwnld <- downloadHandler(
    filename = function() {
      paste("Excel_Log_Download_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(webserviceLogData(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )

  # filteredWebserviceLogData <- reactive({
  # req(webserviceLogData())

  #   # Use dplyr to select and rename columns
  #   webserviceLogData() %>%
  #     select(
  #       "Log No." = appSqnsNo,
  #       "Log Date" = loginDt,
  #       "Log Time" = loginTm,
  #       "User" = userNm,
  #       "Webservice Description" = wsDesc,
  #       "Query" = qryId,
  #       "Run Date" = runDt,
  #       "Run Time" = runTm,
  #       "Total Record" = wsDwnRcdCnt
  #     )
  # })

  # output$webserviceLog_table <- renderDT({
  #   data <- filteredWebserviceLogData()
  #   req(data)

  #   if(length(data))
  #     datatable(data,
  #               selection = "single",
  #               options = list(
  #                 scrollX = TRUE,
  #                 pageLength = 5,  # Default number of rows
  #                 lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
  #               ))
  # })
}
