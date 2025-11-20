ftmLog_Server <- function(input, output, session, bearer_token, SERVER_URL, plot_colour) {
  selected_modId <- reactiveVal("")
  selected_appId <- reactiveVal("")

  dummyReactVal <- reactiveVal()
  dummyFunc <- function() {}

  module_badgeText <- "Fetching data, please wait..."
  module_badgeState <- reactiveVal(list(visible = TRUE, text = module_badgeText, exist = TRUE))
  # moduleData <- reactiveVal(tibble())

  # Render the badge dynamically based on state
  output$module_ftmLog_badge <- renderUI({
    state <- module_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })
  # Observe API call
  # observe({
  #   module_badgeState(list(visible = TRUE, text = module_badgeText, exist= TRUE))

  #   # Store reactive values in local variables outside the async block
  #   token <- isolate(bearer_token())
  #   req(token)  # Ensure token is not NULL

  #   api_body <- list(
  #       apiId = "SUA01012"
  #   )
  #   api_url <- paste0(SERVER_URL, "/SUF00174/Lov/getAllModMst")
  #   # Perform the async call
  #   handleApiCall(api_body, api_url, moduleData, token, module_badgeState, session, dummyFunc)
  # })


  # observe({
  #   data <- moduleData()
  #   # Ensure data is not null and contains the formNm column
  #   if (!is.null(data) && "formNm" %in% names(data)) {
  #       # Get distinct formNm values
  #       choices <- unique(data$formNm)
  #   } else {
  #       # Fallback to an empty list of choices
  #       choices <- character()
  #   }

  #   # Update the pickerInput with distinct formNm values
  #   updatePickerInput(
  #       session,
  #       inputId = "module_ftmLog_autocomplete",
  #       choices = choices
  #   )
  # })

  # Update selected_modId when formNm is selected
  # observeEvent(input$module_ftmLog_autocomplete, {
  #   data <- moduleData()

  #   if (!is.null(data)) {
  #     selected_row <- data[data$formNm == input$module_ftmLog_autocomplete, ]

  #     if (nrow(selected_row) > 0) {
  #       selected_modId(selected_row$modId[1])  # Use [1] in case of duplicates
  #     } else {
  #       selected_modId("")
  #     }
  #   }
  # })


  app_badgeText <- "Fetching data, please wait..."
  app_badgeState <- reactiveVal(list(visible = TRUE, text = app_badgeText, exist = TRUE))
  appData <- reactiveVal(tibble())

  # Render the badge dynamically based on state
  output$app_ftmLog_badge <- renderUI({
    state <- app_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })


  ftmLogData <- reactiveVal(tibble())
  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")

  # Observe changes in the input and update reactiveVal
  observeEvent(input$ftmLog_from_date, {
    fd(input$ftmLog_from_date)
  })
  observeEvent(input$ftmLog_to_date, {
    td(input$ftmLog_to_date)
  })

  # Observe the fetch_data button click and make API call
  observeEvent(input$ftmLog_fetch_data, {
    # Disable the button and update text to "Fetching"
    shinyjs::disable("ftmLog_fetch_data")
    updateActionButton(session, "ftmLog_fetch_data", label = "Fetching...")

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    from_date <- fd()
    to_date <- td()
    # appDesc <- selected_appId()
    # modId <- selected_modId()

    # Convert dates to ISO 8601 format
    from_date_iso <- format(as.POSIXct(from_date), "%Y-%m-%d")
    to_date_iso <- format(as.POSIXct(to_date), "%Y-%m-%d")

    # Prepare API body
    api_body <- list(
      apiId = "SUA01019",
      criteria = list(
        frDt = from_date_iso,
        toDt = to_date_iso
      )
    )
    print(api_body)
    api_url <- paste0(server_url, "/SUF00174/getFtmHeaderDtlLogView")

    onEndCall <- function() {
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("ftmLog_fetch_data")
        updateActionButton(session, "ftmLog_fetch_data", label = "Fetch Data")
      })
    }
    # Perform the async call
    handleApiCall(api_body, api_url, ftmLogData, token, dummyReactVal, session, onEndCall)
  })



  # Render infoBox for total message
  output$totalNoOfMessage <- renderInfoBox({
    data <- ftmLogData()
    otp_count <- if (!is.null(data) && "ftmOutboxNo" %in% names(data)) {
      length(unique(data$ftmOutboxNo))
    } else {
      0
    }
    infoBox(
      value = otp_count,
      title = "Total Message",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })

  output$totalNoOfSuccessMessage <- renderInfoBox({
    data <- ftmLogData()
    otp_count <- if (!is.null(data) && "msgSendFlg" %in% names(data)) {
      length(unique(data$msgSendFlg))
    } else {
      0
    }
    infoBox(
      value = otp_count,
      title = "Total SuccessFully Send Message",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })

  output$totalNoOfFailMessage <- renderInfoBox({
    data <- ftmLogData()
    otp_count <- if (!is.null(data) && "msgSendFailFlg" %in% names(data)) {
      length(unique(data$msgSendFailFlg))
    } else {
      0
    }
    infoBox(
      value = otp_count,
      title = "Total Fail Message",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })

  # output$totalNoOfModule <- renderInfoBox({
  #   data <- ftmLogData()
  #   otp_count <- 0
  #   if (!is.null(data) && all(c("modId", "ftmOutboxNo") %in% names(data))) {
  #     # Group by modId and count unique ftmOutboxNo per module, then sum
  #     otp_count <- data %>%
  #       group_by(modId) %>%
  #       summarise(msg_count = n_distinct(ftmOutboxNo), .groups = "drop") %>%
  #       summarise(total = sum(msg_count)) %>%
  #       pull(total)
  #     if (length(otp_count) == 0) otp_count <- 0
  #   }
  #   infoBox(
  #     value = otp_count,
  #     title = "Total Message By Module",
  #     icon = icon("bars", class = "fas fa-bars"),
  #     color = "primary"
  #   )
  # })
  # output$totalNoOfApp <- renderInfoBox({
  #   data <- ftmLogData()
  #   otp_count <- if (!is.null(data) && "appDesc" %in% names(data)) {
  #     length(unique(data$appDesc))
  #   } else {
  #     0
  #   }
  #   infoBox(
  #     value = otp_count,
  #     title = "Total Messabe By App",
  #     icon = icon("bars", class = "fas fa-bars"),
  #     color = "primary"
  #   )
  # })

  # output$totalNoOfForm <- renderInfoBox({
  #   data <- ftmLogData()
  #   otp_count <- if (!is.null(data) && "formId" %in% names(data)) {
  #     length(unique(data$formId))
  #   } else {
  #     0
  #   }
  #   infoBox(
  #     value = otp_count,
  #     title = "Total Messabe By Form",
  #     icon = icon("bars", class = "fas fa-bars"),
  #     color = "primary"
  #   )
  # })


  # output$plot_bar_FTM_ModAppForm <- renderPlotly({
  #   if (length(ftmLogData())) {
  #     # Map the picker choice to the actual column in your data
  #     category_col <- switch(input$FTM_MsgData_mod_app_form,
  #       "Module" = "modNm",
  #       "Form" = "formNm",
  #       "App" = "appDesc",
  #       "User" = "userNm"
  #       # "Send Type" = "ftmSendTyp"
  #     )

  #     # Aggregate: count distinct messages per chosen category
  #     aggregated_data <- ftmLogData() %>%
  #       group_by(category = .data[[category_col]]) %>%
  #       summarise(count = n_distinct(ftmOutboxNo), .groups = "drop")

  #     print(aggregated_data) # debug check

  #     # Plot
  #     plot_ly(
  #       aggregated_data,
  #       x = ~category,
  #       y = ~count,
  #       color = ~category,
  #       type = "bar",
  #       orientation = "v"
  #     ) %>%
  #       layout(
  #         xaxis = list(title = input$FTM_MsgData_mod_app_form),
  #         yaxis = list(title = "Message Count"),
  #         barmode = "stack"
  #       ) %>%
  #       plotly::config(displayModeBar = TRUE)
  #   }
  # })

# output$plot_bar_FTM_ModAppForm <- renderPlotly({
#   if (length(ftmLogData())) {
#     # Map picker choice to column name
#     category_col <- switch(input$FTM_MsgData_mod_app_form,
#       "Module" = "modNm",
#       "Form" = "formNm",
#       "App" = "appDesc",
#       "User" = "userNm"
#     )

#     data <- ftmLogData()

#     # Safety check: column must exist
#     if (!category_col %in% names(data)) {
#       return(plotly_empty(type = "bar", mode = "markers") %>%
#                layout(title = paste("Column", category_col, "not found in data")))
#     }

#     # Aggregate counts
#     aggregated_data <- data %>%
#       group_by(category = .data[[category_col]]) %>%
#       summarise(count = n_distinct(ftmOutboxNo), .groups = "drop")

#     print(aggregated_data) # Debug output

#     # Plot
#     plot_ly(
#       aggregated_data,
#       x = ~category,
#       y = ~count,
#       color = ~category,
#       type = "bar",
#       orientation = "v"
#     ) %>%
#       layout(
#         xaxis = list(title = input$FTM_MsgData_mod_app_form),
#         yaxis = list(title = "Message Count"),
#         barmode = "stack"
#       ) %>%
#       plotly::config(displayModeBar = TRUE)
#   }
# })
output$plot_bar_FTM_ModAppForm <- renderPlotly({
  if (length(ftmLogData())) {
    # Map picker choice to column name
    category_col <- switch(input$FTM_MsgData_mod_app_form,
      "Module" = "modNm",
      "Form"   = "formNm",
      "App"    = "appDesc",
      "User"   = "userNm"
    )

    data <- ftmLogData()

    # Safety check
    if (!category_col %in% names(data) || !"ftmSendTyp" %in% names(data)) {
      return(plotly_empty(type = "bar", mode = "markers") %>%
               layout(title = paste("Required columns not found in data")))
    }

data <- data %>%
  filter(!is.na(.data[[category_col]]) & .data[[category_col]] != "")

    # Aggregate counts grouped by choice + ftmSendTyp
    aggregated_data <- data %>%
      group_by(category = .data[[category_col]], sendType = ftmSendTyp) %>%
      summarise(count = n_distinct(ftmOutboxNo), .groups = "drop")

    print(aggregated_data) # Debug

    # Plot stacked bars by ftmSendTyp
    plot_ly(
      aggregated_data,
      x = ~category,
      y = ~count,
      color = ~sendType,  # stacked color = send type
      type = "bar",
      orientation = "v"
    ) %>%
      layout(
        xaxis = list(title = input$FTM_MsgData_mod_app_form),
        yaxis = list(title = "Message Count"),
        barmode = "stack"
      ) %>%
      plotly::config(displayModeBar = TRUE)
  }
})


  # Bar Graph---
  # Number of message by type
  output$plot_bar_per_msgtyp <- renderPlotly({
    if (length(ftmLogData())) {
      ftmLogData() %>%
        group_by(ftmSendTyp) %>%
        summarise(Quantity = n_distinct(ftmOutboxNo), ftmSendTyp = first(ftmSendTyp)) %>%
        arrange(Quantity) %>%
        mutate(ftmSendTyp = ifelse(ftmSendTyp == "", "NA", ftmSendTyp)) %>%
        plot_ly(
          x = ~ftmSendTyp,
          y = ~Quantity,
          type = "bar",
          marker = list(color = plot_colour),
          orientation = "v"
        ) %>%
        layout(
          xaxis = list(title = "Message Type"),
          yaxis = list(title = "Count")
        ) %>%
        plotly::config(displayModeBar = FALSE)
    }
  })

  # pie chart for form wise message---
  # output$plot_bar_per_msgtypstatus <- renderPlotly({
  #   # Data wrangling
  #   # replacing formId with appDesc if formId is NA
  #   if (length(ftmLogData())) {
  #     ftmLogData() %>%
  #       group_by(ftmTyp) %>%
  #       summarise(
  #         count = n_distinct(ftmOutboxNo),
  #         Ftm_Type = first(ftmTyp),
  #         .groups = "drop"
  #       ) %>% # Drop extra grouping
  #       arrange(desc(count)) %>%
  #       mutate(ftmTyp = factor(ftmTyp, levels = rev(.$ftmTyp))) %>%
  #       plot_ly(
  #         labels = ~Ftm_Type, # Correctly map the labels
  #         values = ~count, # Map the values to be used in the pie chart
  #         type = "pie",
  #         text = ~ftmTyp, # Additional text for tooltip
  #         hoverinfo = "label+value+text", # Include formId, count, and FORM_NAME in tooltip
  #         textinfo = "none"
  #       ) %>%
  #       layout(
  #         xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
  #         yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE)
  #       ) %>%
  #       plotly::config(displayModeBar = FALSE)
  #   }
  # })
# -------->Message Type Status by Category <-------

#   output$plot_bar_per_msgtypstatus <- renderPlotly({
#   if (length(ftmLogData())) {
#     # Map user choice to column name
#     category_col <- switch(input$FTM_MsgTypeData_mod_app_form,
#       "Module" = "modNm",
#       "Form"   = "formNm",
#       "App"    = "appDesc",
#       "User"   = "userNm"
#     )

#     data <- ftmLogData()

#     # Safety check
#     if (!category_col %in% names(data) || !"ftmTyp" %in% names(data)) {
#       return(plotly_empty(type = "pie") %>%
#                layout(title = "Required columns not found in data"))
#     }

#     # Aggregate counts by selected category + ftmTyp
#     aggregated_data <- data %>%
#       group_by(category = .data[[category_col]], ftmTyp) %>%
#       summarise(count = n_distinct(ftmOutboxNo), .groups = "drop")

#     # Pick one category (first one for now, or you can add input to let user pick)
#     selected_category <- aggregated_data$category[1]
#     filtered_data <- aggregated_data %>%
#       filter(category == selected_category)

#     # Pie chart with category name + type in hover
#     plot_ly(
#       filtered_data,
#       labels = ~ftmTyp,
#       values = ~count,
#       type = "pie",
#       text = ~paste(category, "-", ftmTyp),  # show category name + type
#       hoverinfo = "text+value+percent",      # hover = category + type + count + %
#       textinfo = "label+percent"             # inside pie: type + percent
#     ) %>%
#       layout(
#         showlegend = TRUE,
#         title = paste(input$FTM_MsgTypeData_mod_app_form, "-", selected_category)
#       ) %>%
#       plotly::config(displayModeBar = FALSE)
#   }
# })


# Update the second dropdown dynamically based on grouping
output$FTM_Category_selector <- renderUI({
  req(ftmLogData())
  
  category_col <- switch(input$FTM_MsgTypeData_mod_app_form,
    "Module" = "modNm",
    "Form"   = "formNm",
    "App"    = "appDesc",
    "User"   = "userNm"
  )
  
  categories <- unique(na.omit(ftmLogData()[[category_col]]))
  
  selectInput(
    inputId = "FTM_SelectedCategory",
    label = paste("Select", input$FTM_MsgTypeData_mod_app_form, ":"),
    choices = categories,
    selected = categories[1]
  )
})

# Render the pie chart
output$plot_bar_per_msgtypstatus <- renderPlotly({
  req(ftmLogData(), input$FTM_SelectedCategory)
  
  category_col <- switch(input$FTM_MsgTypeData_mod_app_form,
    "Module" = "modNm",
    "Form"   = "formNm",
    "App"    = "appDesc",
    "User"   = "userNm"
  )

  data <- ftmLogData()

  aggregated_data <- data %>%
    group_by(category = .data[[category_col]], ftmTyp) %>%
    summarise(count = n_distinct(ftmOutboxNo), .groups = "drop")

  # Filter for selected category
  filtered_data <- aggregated_data %>%
    filter(category == input$FTM_SelectedCategory)

  # Pie chart
  plot_ly(
    filtered_data,
    labels = ~ftmTyp,
    values = ~count,
    type = "pie",
    text = ~paste(category, "-", ftmTyp),
    hoverinfo = "text+value+percent",
    textinfo = "label+percent"
  ) %>%
    layout(
      showlegend = TRUE,
      title = paste(input$FTM_MsgTypeData_mod_app_form, "-", input$FTM_SelectedCategory)
    ) %>%
    plotly::config(displayModeBar = FALSE)
})



#   output$plot_bar_per_msgtypstatus <- renderPlotly({
#   if (length(ftmLogData())) {
#     # Map user choice to column name
#     category_col <- switch(input$FTM_MsgTypeData_mod_app_form,
#       "Module" = "modNm",
#       "Form"   = "formNm",
#       "App"    = "appDesc",
#       "User"   = "userNm"
#     )

#     data <- ftmLogData()

#     # Safety check
#     if (!category_col %in% names(data) || !"ftmTyp" %in% names(data)) {
#       return(plotly_empty(type = "pie") %>%
#                layout(title = "Required columns not found in data"))
#     }

#     # Aggregate counts by selected category + ftmTyp
#     aggregated_data <- data %>%
#       group_by(category = .data[[category_col]], ftmTyp) %>%
#       summarise(count = n_distinct(ftmOutboxNo), .groups = "drop")

#     # If you want one pie per category, filter to a selected one
#     # (example: pick first category for now)
#     selected_category <- aggregated_data$category[1]
#     filtered_data <- aggregated_data %>%
#       filter(category == selected_category)

#     # Pie chart: ftmTyp breakdown
#     plot_ly(
#       filtered_data,
#       labels = ~ftmTyp,
#       values = ~count,
#       type = "pie",
#       hoverinfo = "label+value+percent",
#       textinfo = "label+percent"
#     ) %>%
#       layout(
#         showlegend = TRUE,
#         title = paste(input$FTM_MsgTypeData_mod_app_form, "-", selected_category)
        
#       ) %>%
#       plotly::config(displayModeBar = FALSE)
#   }
# })

  # Pie Chart End---

  # Time-of-Day Histogram from ftmTm
  output$plot_bar_per_daytime <- renderPlotly({
    if (length(ftmLogData())) {
      ftmLogData() %>%
        mutate(
          # Extract hour from time field
          hour = lubridate::hour(lubridate::hm(ftmTm))
        ) %>%
        group_by(hour) %>%
        summarise(Quantity = n_distinct(ftmOutboxNo), .groups = "drop") %>%
        arrange(hour) %>%
        plot_ly(
          x = ~hour,
          y = ~Quantity,
          type = "bar",
          marker = list(color = plot_colour)
        ) %>%
        layout(
          xaxis = list(
            title = "Hour of Day",
            dtick = 1
          ),
          yaxis = list(title = "Message Count")
        ) %>%
        plotly::config(displayModeBar = FALSE)
    }
  })


  output$plot_bar_FTM_ModRegPerTyp <- renderPlotly({
    if (length(ftmLogData())) {
      # Generate a sequence of time periods based on the selected time period
      ftm_time_period_seq <- switch(input$FTM_MsgData_timePeriod,
        "Monthly" = seq(floor_date(fd(), "month"), td(), by = "month"),
        "Weekly" = seq(floor_date(fd(), "week"), td(), by = "week"),

        # "Yearly" = seq(floor_date(fd(), "year"), td(), by = "year"),
        NULL # For "Daily", no predefined sequence
      )
      print(ftm_time_period_seq)

      # Prepare and aggregate the data
      aggregated_data <- ftmLogData() %>%
        mutate(ftmDt = as.POSIXct(ftmDt, format = "%Y-%m-%d", tz = "UTC")) %>%
        mutate(
          ftm_time_period = case_when(
            input$FTM_MsgData_timePeriod == "Daily" ~ ftmDt,
            input$FTM_MsgData_timePeriod == "Monthly" ~ floor_date(ftmDt, "month"),
            input$FTM_MsgData_timePeriod == "Weekly" ~ floor_date(ftmDt, "week")
          )
        ) %>%
        group_by(ftm_time_period, formId) %>%
        summarise(count = n(), .groups = "drop", formNm = first(formNm)) %>%
        mutate(display_time_period = ftm_time_period)

      print(aggregated_data)
      # Ensure all time periods are represented, filling missing ones with count = 0
      complete_data <- if (input$FTM_MsgData_timePeriod != "Daily") {
        exp <- expand.grid(
          ftm_time_period = ftm_time_period_seq,
          formNm = unique(aggregated_data$formNm),
          stringsAsFactors = FALSE
        )

        exp %>%
          left_join(aggregated_data, by = c("ftm_time_period", "formNm")) %>%
          mutate(count = ifelse(is.na(count), 0, count)) %>%
          mutate(display_time_period = ftm_time_period)
      } else {
        aggregated_data
      }



      complete_data <- if (input$FTM_MsgData_timePeriod == "Monthly") {
        complete_data %>%
          mutate(
            display_time_period = format(ftm_time_period, "%b %Y"),
            display_time_period = factor(display_time_period, levels = unique(format(ftm_time_period, "%b %Y")))
          )
      } else {
        complete_data
      }


      print(complete_data)
      # Fix display_time_period calculation with explicit handling of time zones
      bar_data <- if (input$FTM_MsgData_timePeriod == "Yearly") {
        complete_data %>%
          mutate(
            display_time_period = case_when(
              input$FTM_MsgData_timePeriod == "Yearly" ~ format(as.POSIXct(ftm_time_period, tz = "UTC"), "%Y"),
              TRUE ~ as.character(ftm_time_period) # For other cases, keep the original ftm_time_period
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

  # Data table rendering
  output$ftmLog_table <- renderDT({
    if (length(ftmLogData())) {
      datatable(ftmLogData(),
        selection = "single",
        options = list(
          scrollX = TRUE,
          pageLength = 5, # Default number of rows
          lengthMenu = c(5, 10, 25, 50) # Options for number of rows to display
        )
      ) %>%
        formatDate("ftmDt", method = "toLocaleDateString", params = list("en-GB"))
    }
  })

  # Download handler for exporting data as CSV
  output$ftmLog_table_dwnld <- downloadHandler(
    filename = function() {
      paste("Excel_Log_Download_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(ftmLogData(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )

  selectedRow <- reactiveVal(NULL)

  # Capture the button click event
  observeEvent(input$ftmLog_button_click, {
    req(ftmLogData())

    data <- ftmLogData() %>%
      mutate(ID = row_number())

    row_id <- as.numeric(input$ftmLog_button_click) # Extract row ID from input
    selectedRow(data %>% filter(ID == row_id) %>% pull(ftmOutboxNo)) # Update the reactiveVal
  })

  ftmLogDtl_badgeText <- "Fetching data, please wait..."
  ftmLogDtl_badgeState <- reactiveVal(list(visible = TRUE, text = ftmLogDtl_badgeText, exist = TRUE))
  ftmLogDtlData <- reactiveVal(tibble())
}
