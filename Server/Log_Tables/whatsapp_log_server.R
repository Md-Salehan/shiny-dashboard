whatsAppLog_Server <- function(input, output, session, bearer_token, SERVER_URL, plot_colour) {
  selected_modId <- reactiveVal("")
  selected_appId <- reactiveVal("")

  dummyReactVal <- reactiveVal()
  dummyFunc <- function() {}

  module_badgeText <- "Fetching data, please wait..."
  module_badgeState <- reactiveVal(list(visible = TRUE, text = module_badgeText, exist = TRUE))
  moduleData <- reactiveVal(tibble())

  # Render the badge dynamically based on state
  output$module_whatsappLog_badge <- renderUI({
    state <- module_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })
  # Observe API call
  observe({
    module_badgeState(list(visible = TRUE, text = module_badgeText, exist = TRUE))

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    req(token) # Ensure token is not NULL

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
      inputId = "module_whatsappLog_autocomplete",
      choices = choices,
      selected = ""
    )
  })

  # Update selected_modId when modNm is selected
  observeEvent(input$module_whatsappLog_autocomplete, {
    data <- moduleData()

    if (!is.null(data)) {
      selected_row <- data[data$modNm == input$module_whatsappLog_autocomplete, ]

      if (nrow(selected_row) > 0) {
        selected_modId(selected_row$modId[1]) # Use [1] in case of duplicates
      } else {
        selected_modId("")
      }
    }
  })


  app_badgeText <- "Fetching data, please wait..."
  app_badgeState <- reactiveVal(list(visible = TRUE, text = app_badgeText, exist = TRUE))
  appData <- reactiveVal(tibble())

  # Render the badge dynamically based on state
  output$app_whatsappLog_badge <- renderUI({
    state <- app_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })
  # Observe API call
  observe({
    app_badgeState(list(visible = TRUE, text = app_badgeText, exist = TRUE))

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    req(token) # Ensure token is not NULL

    api_body <- list(
      apiId = "SUA01013"
    )
    api_url <- paste0(server_url, "/SUF00174/Lov/getAllAppInfo")
    # Perform the async call
    handleApiCall(api_body, api_url, appData, token, app_badgeState, session, dummyFunc)
  })


  # observe({
  #     data <- appData()
  #     # Ensure data is not null and contains the appDesc column
  #     if (!is.null(data) && "appDesc" %in% names(data)) {
  #         # Get distinct appDesc values and add empty string at the top
  #         choices <- c("", unique(data$appDesc))
  #     } else {
  #         # Fallback to an empty list of choices with empty string
  #         choices <- c("")
  #     }

  #     # Update the pickerInput with distinct appDesc values
  #     updatePickerInput(
  #         session,
  #         inputId = "app_whatsappLog_autocomplete",
  #         choices = choices
  #     )
  # })

  #   # Update selected_appId when appDesc is selected
  # observeEvent(input$app_whatsappLog_autocomplete, {
  #   data <- appData()

  #   if (!is.null(data)) {
  #     selected_row <- data[data$appDesc == input$app_whatsappLog_autocomplete, ]

  #     if (nrow(selected_row) > 0) {
  #       selected_appId(selected_row$appid[1])  # Use [1] in case of duplicates
  #     } else {
  #       selected_appId("")
  #     }
  #   }
  # })

  # change done by ibrahim
  observe({
    data <- appData()
    if (!is.null(data) && "appDesc" %in% names(data)) {
      choices <- c("", unique(data$appDesc))
    } else {
      choices <- c("")
    }

    updatePickerInput(
      session,
      inputId = "app_whatsappLog_autocomplete",
      choices = choices
    )
  })

  # Update selected_appId when appDesc is selected
  observeEvent(input$app_whatsappLog_autocomplete, {
    data <- appData()

    if (!is.null(data) && "appDesc" %in% names(data)) {
      if (input$app_whatsappLog_autocomplete %in% data$appDesc) {
        selected_row <- subset(data, appDesc == input$app_whatsappLog_autocomplete)

        if (nrow(selected_row) > 0) {
          selected_appId(selected_row$appid[1])
        } else {
          selected_appId("")
        }
      } else {
        selected_appId("")
      }
    } else {
      selected_appId("")
    }
  })



  whatsappLogData <- reactiveVal(tibble())
  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")

  # Observe changes in the input and update reactiveVal
  observeEvent(input$whatsappLog_from_date, {
    fd(input$whatsappLog_from_date)
  })
  observeEvent(input$whatsappLog_to_date, {
    td(input$whatsappLog_to_date)
  })

  # Observe the fetch_data button click and make API call
  observeEvent(input$whatsappLog_fetch_data, {
    # Disable the button and update text to "Fetching"
    shinyjs::disable("whatsappLog_fetch_data")
    updateActionButton(session, "whatsappLog_fetch_data", label = "Fetching...")

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    from_date <- fd()
    to_date <- td()
    # appId <- selected_appId()
    # modId <- selected_modId()
    appId <- if (is.null(selected_appId()) || selected_appId() == "") "" else selected_appId()
    modId <- if (is.null(selected_modId()) || selected_modId() == "") "" else selected_modId()

    # Convert dates to ISO 8601 format
    from_date_iso <- format(as.POSIXct(from_date), "%Y-%m-%d")
    to_date_iso <- format(as.POSIXct(to_date), "%Y-%m-%d")

    # Prepare API body
    api_body <- list(
      apiId = "SUA01007",
      criteria = list(
        frDt = from_date_iso,
        toDt = to_date_iso,
        appId = appId,
        modId = modId
      )
    )
    print(api_body)
    api_url <- paste0(server_url, "/SUF00174/getWhatsAppLogView")

    onEndCall <- function() {
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("whatsappLog_fetch_data")
        updateActionButton(session, "whatsappLog_fetch_data", label = "Fetch Data")
      })
    }
    # Perform the async call
    handleApiCall(api_body, api_url, whatsappLogData, token, dummyReactVal, session, onEndCall)
  })


  # output$plot_bar_WhatsApp <- renderPlotly({
  #   if (length(whatsappLogData())) {
  #     # Map picker choice to column name
  #     category_col <- switch(input$Whatsapp_msg_mod_app_form,
  #       "Module" = "modNm",
  #       "Form"   = "formNm",
  #       "App"    = "appNm",
  #       "User"   = "userNm"
  #     )

  #     data <- whatsappLogData()

  #     # Safety check
  #     if (!category_col %in% names(data) || !"fileTypTxt" %in% names(data)) {
  #       return(plotly_empty(type = "bar", mode = "markers") %>%
  #                layout(title = paste("Required columns not found in data")))
  #     }

  # data <- data %>%
  #   filter(!is.na(.data[[category_col]]) & .data[[category_col]] != "")

  #     # Aggregate counts grouped by choice + fileTypTxt
  #     aggregated_data <- data %>%
  #       group_by(category = .data[[category_col]], sendType = fileTypTxt) %>%
  #       summarise(count = n_distinct(whappLogNo), .groups = "drop")

  #     print(aggregated_data) # Debug

  #     # Plot stacked bars by fileTypTxt
  #     plot_ly(
  #       aggregated_data,
  #       x = ~category,
  #       y = ~count,
  #       color = ~sendType,  # stacked color = send type
  #       type = "bar",
  #       orientation = "v"
  #     ) %>%
  #       layout(
  #         xaxis = list(title = input$Whatsapp_msg_mod_app_form),
  #         yaxis = list(title = "Message Count"),
  #         barmode = "stack"
  #       ) %>%
  #       plotly::config(displayModeBar = TRUE)
  #   }
  # })

  output$plot_bar_WhatsApp <- renderPlotly({
    if (length(whatsappLogData())) {
      # Map picker choice to column name
      category_col <- switch(input$Whatsapp_msg_mod_app_form,
        "Module" = "modNm",
        "Form"   = "formNm",
        "App"    = "appNm",
        "User"   = "userNm"
      )

      data <- whatsappLogData()

      # Safety check
      if (!category_col %in% names(data)) {
        return(plotly_empty(type = "bar", mode = "markers") %>%
          layout(title = paste("Required column", category_col, "not found in data")))
      }

      # Create "sendTypeTxt" → with vs without attachment
      # data <- data %>%
      #   mutate(
      #     sendTypeTxt = ifelse(!is.na(fileNm) && trimws(fileNm) != "" && filePath != "/null",
      #                          "With Attachment", "Without Attachment")
      #   ) %>%
      #   filter(!is.na(.data[[category_col]]) & .data[[category_col]] != "")


      data <- data %>%
        mutate(
          sendTypeTxt = ifelse(
            !is.na(fileNm) & trimws(fileNm) != "" & !is.na(filePath) & filePath != "/null" & filePath != "null",
            "With Attachment",
            "Without Attachment"
          )
        ) %>%
        filter(!is.na(.data[[category_col]]) & .data[[category_col]] != "")

      # Aggregate counts grouped by chosen category + sendTypeTxt
      aggregated_data <- data %>%
        group_by(category = .data[[category_col]], sendTypeTxt) %>%
        summarise(count = n_distinct(whappLogNo), .groups = "drop")

      print(aggregated_data) # Debug

      # Plot stacked bars (with vs without attachment)
      plot_ly(
        aggregated_data,
        x = ~category,
        y = ~count,
        color = ~sendTypeTxt,
        type = "bar",
        orientation = "v"
      ) %>%
        layout(
          xaxis = list(title = input$Whatsapp_msg_mod_app_form),
          yaxis = list(title = "Message Count"),
          barmode = "stack"
        ) %>%
        plotly::config(displayModeBar = TRUE)
    }
  })

  # type wise file upload
  output$plot_bar_per_file_typ <- renderPlotly({
    if (length(whatsappLogData())) {
      whatsappLogData() %>%
        group_by(fileTypTxt) %>%
        summarise(Quantity = n_distinct(fileId), fileTypTxt = first(fileTypTxt)) %>%
        arrange(Quantity) %>%
        mutate(fileTypTxt = ifelse(fileTypTxt == "", "NA", fileTypTxt)) %>%
        plot_ly(
          x = ~fileTypTxt,
          y = ~Quantity,
          type = "bar",
          marker = list(color = plot_colour),
          orientation = "v"
        ) %>%
        layout(
          xaxis = list(title = "Type"),
          yaxis = list(title = "Count")
        ) %>%
        plotly::config(displayModeBar = FALSE)
    }
  })

  # pie chart
  output$plot_pie_per_module <- renderPlotly({
    # Data wrangling
    # replacing formId with appId if formId is NA
    if (length(whatsappLogData())) {
      whatsappLogData() %>%
        group_by(formId) %>%
        summarise(
          count = n_distinct(fileId),
          Mod_Name = first(formNm),
          .groups = "drop"
        ) %>% # Drop extra grouping
        arrange(desc(count)) %>%
        mutate(formId = factor(formId, levels = rev(.$formId))) %>%
        plot_ly(
          labels = ~Mod_Name, # Correctly map the labels
          values = ~count, # Map the values to be used in the pie chart
          type = "pie",
          text = ~formId, # Additional text for tooltip
          hoverinfo = "label+value+text", # Include formId, count, and FORM_NAME in tooltip
          textinfo = "none"
        ) %>%
        layout(
          xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
          yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE)
        ) %>%
        plotly::config(displayModeBar = FALSE)
    }
  })


  # Compute top 10 senders

  top_senders <- reactive({
  whatsappLogData() %>%
    group_by(formNm, fromMobNo) %>%
    summarise(total_msgs = n(), .groups = "drop") %>%
    arrange(desc(total_msgs)) %>%
    slice_head(n = 10)
})

# Render plot
output$top_senders_plot <- renderPlotly({
  req(top_senders())   # ensure it has data
  
  plot_ly(
    data = top_senders(),
    x = ~reorder(fromMobNo, total_msgs),
    y = ~total_msgs,
    type = "bar",
    color = ~formNm,
    text = ~paste("Form:", formNm,
                  "<br>Receiver:", fromMobNo,
                  "<br>Messages:", total_msgs),
    hoverinfo = "text",
    textposition = "none" 
  ) %>%
    layout(
      title = "Top 10 Sender (Formwise)",
      xaxis = list(title = "Sender", tickangle = -45),
      yaxis = list(title = "Message Count"),
      barmode = "group"
    )
})
  # top_senders <- reactive({
  #   whatsappLogData() %>%
  #     group_by(formNm, fromMobNo) %>%
  #     summarise(total_msgs = n(), .groups = "drop") %>%
  #     arrange(desc(total_msgs)) %>%
  #     slice_head(n = 10)
  # })

  # Table
  # output$top_senders_table <- DT::renderDT({
  #   top_senders()
  # })

  # Plot
  # output$top_senders_plot <- renderPlotly({
  #   plot_ly(
  #     top_senders(),
  #     x = ~ reorder(fromMobNo, total_msgs),
  #     y = ~total_msgs,
  #     type = "bar",
  #     orientation = "v",
  #     marker = list(color = "steelblue")
  #   ) %>%
  #     layout(
  #       title = paste("Top 10 Senders in", unique(top_senders()$formNm)),
  #       xaxis = list(title = "User ID"),
  #       yaxis = list(title = "Total Messages")
  #     )
  # })

# Formwise Top 10 Receivers
top_receivers <- reactive({
  whatsappLogData() %>%
    group_by(formNm, toMobNo) %>%
    summarise(total_msgs = n(), .groups = "drop") %>%
    arrange(desc(total_msgs)) %>%
    slice_head(n = 10)
})

# Render plot
output$plot_bar_top_receivers <- renderPlotly({
  req(top_receivers())   # ensure it has data
  
  plot_ly(
    data = top_receivers(),
    x = ~reorder(toMobNo, total_msgs),
    y = ~total_msgs,
    type = "bar",
    color = ~formNm,
    text = ~paste("Form:", formNm,
                  "<br>Receiver:", toMobNo,
                  "<br>Messages:", total_msgs),
    hoverinfo = "text",
    textposition = "none" 
  ) %>%
    layout(
      title = "Top 10 Receivers (Formwise)",
      xaxis = list(title = "Receiver", tickangle = -45),
      yaxis = list(title = "Message Count"),
      barmode = "group"
    )
})

output$plot_bar_transaction_daywise <- renderPlotly({
    if (length(whatsappLogData())) {
      # Generate a sequence of time periods based on the selected time period
      whatsapp_time_period_seq <- switch(input$whatapp_MsgData_timePeriod,
        "Monthly" = seq(floor_date(fd(), "month"), td(), by = "month"),
        "Weekly" = seq(floor_date(fd(), "week"), td(), by = "week"),

        # "Yearly" = seq(floor_date(fd(), "year"), td(), by = "year"),
        NULL # For "Daily", no predefined sequence
      )
      print(whatsapp_time_period_seq)

      # Prepare and aggregate the data
      aggregated_data <- whatsappLogData() %>%
        mutate(logDt = as.POSIXct(logDt, format = "%Y-%m-%d", tz = "UTC")) %>%
        mutate(
          whatsapp_time_period = case_when(
            input$whatapp_MsgData_timePeriod == "Daily" ~ logDt,
            input$whatapp_MsgData_timePeriod == "Monthly" ~ floor_date(logDt, "month"),
            input$whatapp_MsgData_timePeriod == "Weekly" ~ floor_date(logDt, "week")
          )
        ) %>%
        group_by(whatsapp_time_period, whappLogNo) %>%
        summarise(count = n(), .groups = "drop", formNm = first(formNm)) %>%
        mutate(display_time_period = whatsapp_time_period)

      print(aggregated_data)
      # Ensure all time periods are represented, filling missing ones with count = 0
      complete_data <- if (input$whatapp_MsgData_timePeriod != "Daily") {
        exp <- expand.grid(
          whatsapp_time_period = whatsapp_time_period_seq,
          formNm = unique(aggregated_data$formNm),
          stringsAsFactors = FALSE
        )

        exp %>%
          left_join(aggregated_data, by = c("whatsapp_time_period", "formNm")) %>%
          mutate(count = ifelse(is.na(count), 0, count)) %>%
          mutate(display_time_period = whatsapp_time_period)
      } else {
        aggregated_data
      }



      complete_data <- if (input$whatapp_MsgData_timePeriod == "Monthly") {
        complete_data %>%
          mutate(
            display_time_period = format(whatsapp_time_period, "%b %Y"),
            display_time_period = factor(display_time_period, levels = unique(format(whatsapp_time_period, "%b %Y")))
          )
      } else {
        complete_data
      }


      print(complete_data)
      # Fix display_time_period calculation with explicit handling of time zones
      bar_data <- if (input$whatapp_MsgData_timePeriod == "Yearly") {
        complete_data %>%
          mutate(
            display_time_period = case_when(
              input$whatapp_MsgData_timePeriod == "Yearly" ~ format(as.POSIXct(whatsapp_time_period, tz = "UTC"), "%Y"),
              TRUE ~ as.character(whatsapp_time_period) # For other cases, keep the original whatsapp_time_period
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

  output$whatsappLog_table <- renderDT({
    req(whatsappLogData())



    if (length(whatsappLogData())) {
      datatable(whatsappLogData(),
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
  output$whatsappLog_table_dwnld <- downloadHandler(
    filename = function() {
      paste("Excel_Log_Download_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(whatsappLogData(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )
}
