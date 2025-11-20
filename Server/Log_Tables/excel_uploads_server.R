
excelUploadLog_Server <- function(input, output,session, bearer_token,SERVER_URL, plot_colour){
    
  selected_modId <- reactiveVal("")
  selected_appId <- reactiveVal("")

  dummyReactVal <- reactiveVal()
  dummyFunc <- function(){}

  module_badgeText <- "Fetching data, please wait..."
  module_badgeState <- reactiveVal(list(visible = TRUE, text = module_badgeText, exist=TRUE))
  moduleData <- reactiveVal(tibble())

  # Render the badge dynamically based on state
  output$module_exlLogTab_badge <- renderUI({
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
        inputId = "module_exlLogTab_autocomplete",
        choices = choices
    )
  })

    # Update selected_modId when modNm is selected
observeEvent(input$module_exlLogTab_autocomplete, {
  data <- moduleData()
  
  if (!is.null(data)) {
    selected_row <- data[data$modNm == input$module_exlLogTab_autocomplete, ]
    
    if (nrow(selected_row) > 0) {
      selected_modId(selected_row$modId[1])  # Use [1] in case of duplicates
    } else {
      selected_modId("")
    }
  }
})


  app_badgeText <- "Fetching data, please wait..."
  app_badgeState <- reactiveVal(list(visible = TRUE, text = app_badgeText, exist=TRUE))
  appData <- reactiveVal(tibble())

  # Render the badge dynamically based on state
  output$app_exlLogTab_badge <- renderUI({
    state <- app_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })
        # Observe API call
  observe({ 
    app_badgeState(list(visible = TRUE, text = app_badgeText, exist= TRUE))

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    req(token)  # Ensure token is not NULL

    api_body <- list(
        apiId = "SUA01013"
    )
    api_url <- paste0(server_url, "/SUF00174/Lov/getAllAppInfo")
    # Perform the async call
    handleApiCall(api_body, api_url, appData, token, app_badgeState, session, dummyFunc)
  })


observe({
    data <- appData()
    # Ensure data is not null and contains the appDesc column
    if (!is.null(data) && "appDesc" %in% names(data)) {
        # Get distinct appDesc values and add empty string at the top
        choices <- c("", unique(data$appDesc))
    } else {
        # Fallback to an empty list of choices with empty string
        choices <- c("")
    }
    
    # Update the pickerInput with distinct appDesc values
    updatePickerInput(
        session,
        inputId = "app_exlLogTab_autocomplete",
        choices = choices
    )
})

  # Update selected_appId when appDesc is selected
# observeEvent(input$app_exlLogTab_autocomplete, {
#   data <- appData()
  
#   if (!is.null(data)) {
#     selected_row <- data[data$appDesc == input$app_exlLogTab_autocomplete, ]
    
#     if (nrow(selected_row) > 0) {
#       selected_appId(selected_row$appid[1])  # Use [1] in case of duplicates
#     } else {
#       selected_appId("")
#     }
#   }
# })

# Update selected_appId when appDesc is selected
observeEvent(input$app_exlLogTab_autocomplete, {
  data <- appData()

  if (!is.null(data) && "appDesc" %in% names(data)) {
    # Only filter if the selected value exists in the data
    if (input$app_exlLogTab_autocomplete %in% data$appDesc) {
      selected_row <- subset(data, appDesc == input$app_exlLogTab_autocomplete)

      if (nrow(selected_row) > 0) {
        selected_appId(selected_row$appid[1])  # First match only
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


  exlLogData <- reactiveVal(tibble())

  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")

    # Observe changes in the input and update reactiveVal
  observeEvent(input$exlLog_from_date, {
    fd(input$exlLog_from_date)
  })
  observeEvent(input$exlLog_to_date, {
    td(input$exlLog_to_date)
  })

 # Observe the fetch_data button click and make API call
  observeEvent(input$exlLog_fetch_data, {

    # Disable the button and update text to "Fetching"
    shinyjs::disable("exlLog_fetch_data")
    updateActionButton(session, "exlLog_fetch_data", label = "Fetching...")

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    from_date <- fd()
    to_date <- td()
    appId <- selected_appId()
    modId <- selected_modId()

    # Convert dates to ISO 8601 format
    from_date_iso <- format(as.POSIXct(from_date), "%Y-%m-%d")
    to_date_iso <- format(as.POSIXct(to_date), "%Y-%m-%d")
    appId <- if (is.null(selected_appId()) || selected_appId() == "") "" else selected_appId()
    modId <- if (is.null(selected_modId()) || selected_modId() == "") "" else selected_modId()

    # Prepare API body
    api_body <- list(
      apiId = "SUA01006",
      criteria = list(
        frDt = from_date_iso,
        toDt = to_date_iso,
        appId = appId,
        modId = modId
      )
    )
    
    api_url <- paste0(server_url, "/SUF00174/getExcelUploadLogView")

    print(api_url)
    print(api_body)

    onEndCall <- function(){
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("exlLog_fetch_data")
        updateActionButton(session, "exlLog_fetch_data", label = "Fetch Data")
      })
    }
    # Perform the async call
    handleApiCall(api_body, api_url, exlLogData, token, dummyReactVal, session, onEndCall)
  })

# ---- Pie Chart: Modulewise ----
output$plot_excel_uploads_modulewise_pie <- renderPlotly({
  data <- exlLogData()
  
  if (!is.null(data) && nrow(data) > 0) {
    df <- data %>%
      group_by(modNm) %>%
      summarise(total_uploads = n_distinct(impLogNo), .groups = "drop")
    
    plot_ly(
      df,
      labels = ~modNm,
      values = ~total_uploads,
      type = "pie",
      textinfo = "label+percent",
      hoverinfo = "text",
      text = ~paste("Module:", modNm, "<br>Total Uploads:", total_uploads)
    ) %>%
      layout(title = "Excel Uploads (Modulewise)")
  }
})

# ---- Pie Chart: Userwise ----
output$plot_userwise_imports <- renderPlotly({
  data <- exlLogData()
  
  if (!is.null(data) && nrow(data) > 0) {
    df <- data %>%
      group_by(userNm) %>%
      summarise(total_uploads = n_distinct(impLogNo), .groups = "drop")
    
    plot_ly(
      df,
      labels = ~userNm,
      values = ~total_uploads,
      type = "pie",
      textinfo = "label+percent",
      hoverinfo = "text",
      text = ~paste("User:", userNm, "<br>Total Uploads:", total_uploads)
    ) %>%
      layout(title = "Excel Uploads (Userwise)")
  }
})
# ---- Pie Chart: Appwise ----
output$plot_excel_uploads_appwise_pie <- renderPlotly({
  data <- exlLogData()
  
  if (!is.null(data) && nrow(data) > 0) {
    df <- data %>%
      group_by(appDesc) %>%
      summarise(total_uploads = n_distinct(impLogNo), .groups = "drop")
    
    plot_ly(
      df,
      labels = ~appDesc,
      values = ~total_uploads,
      type = "pie",
      textinfo = "label+percent",
      hoverinfo = "text",
      text = ~paste("App:", appDesc, "<br>Total Uploads:", total_uploads)
    ) %>%
      layout(title = "Excel Uploads (Appwise)")
  }
})

# ---- Pie Chart: Devicewise ----
output$plot_devicewise_imports <- renderPlotly({
  data <- exlLogData()
  
  if (!is.null(data) && nrow(data) > 0) {
    df <- data %>%
      group_by(upldFrFlg) %>%
      summarise(total_uploads = n_distinct(impLogNo), .groups = "drop")
    
    plot_ly(
      df,
      labels = ~upldFrFlg,
      values = ~total_uploads,
      type = "pie",
      textinfo = "label+percent",
      hoverinfo = "text",
      text = ~paste("Device:", upldFrFlg, "<br>Total Uploads:", total_uploads)
    ) %>%
      layout(title = "Excel Uploads (Devicewise)")
  }
})




server <- function(input, output, session) {
  
  # Assume your JSON is loaded into a data.frame called uploadData
  # uploadData <- fromJSON("your_file.json", flatten = TRUE)
  
  # Object Upload Frequency (number of times uploaded per object)
  obj_frequency <- reactive({
    exlLogData %>%
      group_by(impObjId) %>%
      summarise(upload_count = n(), .groups = "drop") %>%
      arrange(desc(upload_count))
  })
  
  # Row Count per Object (sum of imported records)
  obj_rowcount <- reactive({
    exlLogData %>%
      group_by(impObjId) %>%
      summarise(total_rows = sum(totRecImp, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(total_rows))
  })
  
  # ---- Plot 1: Object Upload Frequency ----
  output$plot_obj_frequency <- renderPlotly({
    plot_ly(
      obj_frequency(),
      x = ~reorder(impObjId, upload_count),
      y = ~upload_count,
      type = "bar",
      text = ~paste("Object:", impObjId, "<br>Uploads:", upload_count),
      hoverinfo = "text",
      marker = list(color = 'steelblue')
    ) %>%
      layout(
        title = "Object Upload Frequency",
        xaxis = list(title = "Object Name", tickangle = -45),
        yaxis = list(title = "Number of Uploads")
      )
  })
  
  # ---- Plot 2: Row Count per Object ----
  output$plot_obj_rowcount <- renderPlotly({
    plot_ly(
      obj_rowcount(),
      x = ~reorder(impObjId, total_rows),
      y = ~total_rows,
      type = "bar",
      text = ~paste("Object:", impObjId, "<br>Total Rows Imported:", total_rows),
      hoverinfo = "text",
      marker = list(color = 'darkorange')
    ) %>%
      layout(
        title = "Row Count per Object",
        xaxis = list(title = "Object Name", tickangle = -45),
        yaxis = list(title = "Total Rows Imported")
      )
  })
  
  # ---- Detailed Table ----
  output$table_obj_summary <- renderDT({
    obj_frequency() %>%
      left_join(obj_rowcount(), by = c("impObjId")) %>%
      datatable(options = list(pageLength = 10))
  })
}

# --- Reactive Summary ---
importSummary <- reactive({
  data <- exlLogData()   # <- replace with your dataset reactive
  if (is.null(data) || nrow(data) == 0) return(NULL)
  
  total_imports <- nrow(data)
  total_records <- sum(data$totRecImp, na.rm = TRUE)
  total_errors  <- sum(data$totRecErr, na.rm = TRUE) + sum(data$totErrSync, na.rm = TRUE)
  success_rate  <- ifelse(total_records > 0, 
                          round(((total_records - total_errors) / total_records) * 100, 2), 
                          NA)
  
  list(
    total_imports = total_imports,
    total_records = total_records,
    total_errors  = total_errors,
    success_rate  = success_rate
  )
})

output$vb_total_imports <- renderInfoBox({
  summary <- importSummary()
  infoBox(
    title = "Total Imports",
    value = if (!is.null(summary)) summary$total_imports else 0,
    icon = icon("file-import"),
    color = "primary",
    width = 12
  )
})

output$vb_total_records <- renderInfoBox({
  summary <- importSummary()
  infoBox(
    title = "Total Records",
    value = if (!is.null(summary)) summary$total_records else 0,
    icon = icon("database"),
    color = "primary",
    width = 12
  )
})


output$plot_bar_Emailwise <- renderPlotly({
  data <- exlLogData()
  # Check for empty data and logDt column
  if (is.null(data) || nrow(data) == 0 || !"logDt" %in% names(data)) return(NULL)
  data <- data %>% filter(!is.na(logDt))
  if (nrow(data) == 0) return(NULL)

  data <- data %>%
    mutate(logDt = as.Date(logDt)) %>%
    mutate(
      time_period = case_when(
        input$Email_UploadData_timePeriod == "Daily" ~ logDt,
        input$Email_UploadData_timePeriod == "Weekly" ~ floor_date(logDt, "week"),
        input$Email_UploadData_timePeriod == "Monthly" ~ floor_date(logDt, "month"),
        TRUE ~ logDt
      )
    ) %>%
    group_by(time_period) %>%
    summarise(upload_count = n_distinct(impLogNo), .groups = "drop")

  plot_ly(
    data,
    x = ~time_period,
    y = ~upload_count,
    type = "bar"
  ) %>%
    layout(
      title = "Excel Uploads by Time Period",
      xaxis = list(title = "Time Period"),
      yaxis = list(title = "Upload Count")
    )
})

#  output$plot_bar_Emailwise <- renderPlotly({
#     if (length(exlLogData())) {
#       # Generate a sequence of time periods based on the selected time period
#       ftm_time_period_seq <- switch(input$Email_UploadData_timePeriod,
#         "Monthly" = seq(floor_date(fd(), "month"), td(), by = "month"),
#         "Weekly" = seq(floor_date(fd(), "week"), td(), by = "week"),

#         # "Yearly" = seq(floor_date(fd(), "year"), td(), by = "year"),
#         NULL # For "Daily", no predefined sequence
#       )
#       print(ftm_time_period_seq)

#       # Prepare and aggregate the data
#       aggregated_data <- exlLogData() %>%
#         mutate(logDt = as.POSIXct(logDt, format = "%Y-%m-%d", tz = "UTC")) %>%
#         mutate(
#           email_time_period = case_when(
#             input$Email_UploadData_timePeriod == "Daily" ~ logDt,
#             input$Email_UploadData_timePeriod == "Monthly" ~ floor_date(logDt, "month"),
#             input$Email_UploadData_timePeriod == "Weekly" ~ floor_date(logDt, "week")
#           )
#         ) %>%
#         group_by(email_time_period, impLogNo) %>%
#         summarise(count = n(), .groups = "drop", formNm = first(formNm)) %>%
#         mutate(display_time_period = email_time_period)

#       print(aggregated_data)
#       # Ensure all time periods are represented, filling missing ones with count = 0
#       complete_data <- if (input$Email_UploadData_timePeriod != "Daily") {
#         exp <- expand.grid(
#           email_time_period = ftm_time_period_seq,
#           formNm = unique(aggregated_data$formNm),
#           stringsAsFactors = FALSE
#         )

#         exp %>%
#           left_join(aggregated_data, by = c("email_time_period", "formNm")) %>%
#           mutate(count = ifelse(is.na(count), 0, count)) %>%
#           mutate(display_time_period = email_time_period)
#       } else {
#         aggregated_data
#       }



#       complete_data <- if (input$Email_UploadData_timePeriod == "Monthly") {
#         complete_data %>%
#           mutate(
#             display_time_period = format(email_time_period, "%b %Y"),
#             display_time_period = factor(display_time_period, levels = unique(format(email_time_period, "%b %Y")))
#           )
#       } else {
#         complete_data
#       }


#       print(complete_data)
#       # Fix display_time_period calculation with explicit handling of time zones
#       bar_data <- if (input$Email_UploadData_timePeriod == "Yearly") {
#         complete_data %>%
#           mutate(
#             display_time_period = case_when(
#               input$Email_UploadData_timePeriod == "Yearly" ~ format(as.POSIXct(email_time_period, tz = "UTC"), "%Y"),
#               TRUE ~ as.character(email_time_period) # For other cases, keep the original email_time_period
#             )
#           )
#       } else {
#         complete_data
#       }

#       # Generate the plot
#       plot_ly(
#         bar_data,
#         x = ~display_time_period, # Use the formatted display_time_period for the x-axis
#         # y = ~count, # Number of OTPs per time period
#         # color = ~formNm, # Color based on impLogNo
#         type = "bar", # Use bar type for bar chart
#         orientation = "v"
#       ) %>%
#         layout(
#           xaxis = list(title = "Dates"),
#           # yaxis = list(title = "Form Count"),
#           barmode = "stack" # Optional: 'stack' if you want stacked bars, remove for grouped bars
#         ) %>%
#         plotly::config(displayModeBar = TRUE)
#     }
#   })

output$vb_total_errors <- renderInfoBox({
  summary <- importSummary()
  infoBox(
    title = "Total Errors",
    value = if (!is.null(summary)) summary$total_errors else 0,
    icon = icon("exclamation-triangle"),
    color = "warning",
    width = 12
  )
})

# output$vb_success_rate <- renderValueBox({
#   summary <- importSummary()
#   valueBox(
#     value = if (!is.null(summary) && !is.na(summary$success_rate)) paste0(summary$success_rate, "%") else "N/A",
#     subtitle = "Success Rate",
#     icon = icon("check-circle"),
#     color = "success"
#   )
# })

# ...existing code...

  output$exlLog_table <- renderDT({
    req(exlLogData())
      
    if(length(exlLogData()))
      datatable(exlLogData(), 
                selection = "single",
                options = list(
                  scrollX = TRUE,
                  pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
                )) 
  })
  
  # Download handler for exporting data as CSV
  output$exlLog_table_dwnld <- downloadHandler(
    filename = function() {
      paste("Excel_Log_Download_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(exlLogData(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )




}