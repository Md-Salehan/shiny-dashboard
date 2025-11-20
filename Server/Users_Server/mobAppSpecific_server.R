callApi<-function(api_body, api_url, api_data, token, badgeState=FALSE, session, onCallEnd=FALSE){
  # Perform the async call
    later::later(function() {
      # Ensure token is available
      req(token)


      # Make the POST request with Bearer token
      response <- POST(
        api_url,
        body = toJSON(api_body, auto_unbox = TRUE),
        encode = "json",
        add_headers(Authorization = paste("Bearer", token)), 
        content_type_json()
      )
      
      # Process the response
      if (status_code(response) == 200) {
        data <- content(response, "parsed", simplifyVector = TRUE)
        if (!is.null(data$content$qryRsltSet) & length(data$content$qryRsltSet)) {
          qry_data <- data$content$qryRsltSet
          qry_tibble <- as_tibble(qry_data)
          
          badgeState(list(visible = FALSE, text = "", exist= FALSE))
          api_data(qry_tibble)  # Update reactive value within main reactive context
        } else {
          api_data(tibble())
          badgeState(list(visible = FALSE, text = "0 Record Found", exist= FALSE))

          print("No data found in qryRsltSet")
        }
      } else {
        badgeState(list(visible = FALSE, text = "Failed to fetch data", exist= FALSE))
        api_data(tibble())
      }
      onCallEnd()
    }, 0)  # Set delay to 0 for immediate async execution
}

mobAppSpecific_Server <- function(input, output,session, bearer_token,App_Id, api_url, SERVER_URL, plot_colour){

  mobAppSpLogData <- reactiveVal(tibble())
  totalUsers <- reactiveVal(tibble())


  dummyReactVal <- reactiveVal()
  dummyFunc <- function(){}

  mobAppUserDtlCall_badgeText <- "Fetching data, please wait..."
  mobAppUserDtlCall_badgeState <- reactiveVal(list(visible = TRUE, text = mobAppUserDtlCall_badgeText, exist=TRUE))
  mobAppUserData <- reactiveVal(tibble())

  # Render the badge dynamically based on state
  output$mobAppUserDtlCall_spTab_badge <- renderUI({
    state <- mobAppUserDtlCall_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })

    # Observe API call
  observe({ 
    mobAppUserDtlCall_badgeState(list(visible = TRUE, text = mobAppUserDtlCall_badgeText, exist= TRUE))

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    req(token)  # Ensure token is not NULL

    api_body <- list(
        apiId = "SUA00848",
        criteria = list(
          appId = "",
          mobNo = ""
      )
    )
    api_url <- paste0(server_url , "/SUF00174/getMobAppUserDtl")
    
    # Perform the async call
    callApi(api_body, api_url, mobAppUserData, token, mobAppUserDtlCall_badgeState, session, dummyFunc)
  })

observe({
  data <- mobAppUserData()
  
  # Ensure data is not null and contains the appId column
  if (!is.null(data) && "appId" %in% names(data)) {
    # Get distinct appId values
    choices <- unique(data$appNm)
  } else {
    # Fallback to an empty list of choices
    choices <- character()
  }
  
  # Update the pickerInput with distinct appId values
  updatePickerInput(
    session,
    inputId = "mobAppSp_autocomplete",
    choices = choices
  )
})
  
  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")

    # Observe changes in the input and update reactiveVal
  observeEvent(input$mobAppSp_from_date, {
    fd(input$mobAppSp_from_date)
  })
  observeEvent(input$mobAppSp_to_date, {
    td(input$mobAppSp_to_date)
  })
  
 # Observe the fetch_data button click and make API call
  observeEvent(input$mobAppSp_fetch_data, {

    # Disable the button and update text to "Fetching"
    shinyjs::disable("mobAppSp_fetch_data")
    updateActionButton(session, "mobAppSp_fetch_data", label = "Fetching...")

    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    from_date <- fd()
    to_date <- td()

    # Convert dates to ISO 8601 format
    from_date_iso <- format(as.POSIXct(from_date), "%Y-%m-%d")
    to_date_iso <- format(as.POSIXct(to_date), "%Y-%m-%d")
      
    # Prepare API body
    api_body <- list(
      apiId = "SUA00800",
      criteria = list(
        fmDt = from_date_iso,
        toDt = to_date_iso
      )
    )
    api_url <- paste0(server_url , "/SUF00174/getMobUserLogDtl")
    mobAppSp_autocomplete <- input$mobAppSp_autocomplete

    # Perform the async call
    later::later(function() {

      # Make the POST request with Bearer token
      response <- POST(
        api_url,
        body = toJSON(api_body, auto_unbox = TRUE),
        encode = "json",
        add_headers(Authorization = paste("Bearer", token)), 
        content_type_json()
      )
      
      # Process the response
      if (status_code(response) == 200) {
        data <- content(response, "parsed", simplifyVector = TRUE)
        if (!is.null(data$content$qryRsltSet) & length(data$content$qryRsltSet)) {
          qry_data <- data$content$qryRsltSet
          qry_tibble <- as_tibble(qry_data)
          data <- qry_tibble %>% filter(appNm == mobAppSp_autocomplete)

          mobAppSpLogData(data)  # Update reactive value within main reactive context
        } else {
          mobAppSpLogData(tibble())
          print("No data found in qryRsltSet")
        }
      } else {
        mobAppSpLogData(tibble())
        print("Failed to fetch data")
      }
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("mobAppSp_fetch_data")
        updateActionButton(session, "mobAppSp_fetch_data", label = "Fetch Data")
      })
    }, 0)  # Set delay to 0 for immediate async execution

  }) 

  # Pie Chart
  # EXT Users Loging Type
  output$plot_pie_frcLgOut <- renderPlotly({
    if(length(mobAppSpLogData())){
      
      data <- mobAppSpLogData() 
      data %>% 
        mutate( frcLgOut = ifelse(forceLogoutFlg == "N", "No", "Yes")) %>%
        group_by(forceLogoutFlg) %>%
        summarise(
          count = n(), 
          TYP_NAME = first(frcLgOut),
          .groups = 'drop') %>%  # Drop extra grouping
        arrange(desc(count))%>% 
        plot_ly(
          labels = ~TYP_NAME,   # Correctly map the labels
          values = ~count, # Map the values to be used in the pie chart
          type = "pie",
          text = ~TYP_NAME,   # Additional text for tooltip
          hoverinfo = 'label+value',  # Include formId, count, and FORM_NAME in tooltip
          textinfo = 'none' 
        ) %>% 
        layout(
          xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
          yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE)
        ) %>%
        plotly::config(displayModeBar = FALSE)
    }
    
  })


  # Data table rendering
  mobLogUserSp_tableData <- reactiveVal(tibble())
  output$mobLogUserSp_table <- renderDT({
    req(mobAppSpLogData())

    # Check if 'otp' column exists
    if (length(mobAppSpLogData())) {
      # Arrange the tibble in descending order by date and time
      data_sorted <- mobAppSpLogData() %>%
        mutate(
          loginDt = as.POSIXct(loginDt, format = "%Y-%m-%d %H:%M:%S"),
          datetime_combined = as.POSIXct(paste(loginDt, loginTm), format = "%Y-%m-%d %H:%M")
        ) %>%
        arrange(desc(datetime_combined)) %>%
        select(appLogNo, appId, loginDt, loginTm) # Remove the intermediate column if not needed

        mobLogUserSp_tableData(data_sorted)
    } else {
      mobLogUserSp_tableData(tibble())
    }
      
    if(length(mobLogUserSp_tableData()))
      datatable(mobLogUserSp_tableData(), 
                selection = "single",
                options = list(
                  scrollX = TRUE,
                  pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
                )) 
  })
  
  # Download handler for exporting data as CSV
  output$mobLogSpUser_dwnld <- downloadHandler(
    filename = function() {
      paste("mobLogSpUser_dwnld ", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(mobLogUserSp_tableData(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )


    # Data table rendering
  mobLastApiSp_tableData <- reactiveVal(tibble())
  output$mobLastApiSp_table <- renderDT({
    req(mobAppSpLogData())

    # Check if 'otp' column exists
    if (length(mobAppSpLogData())) {
      # Arrange the tibble in descending order by date and time
      data_sorted <- mobAppSpLogData() %>%
        mutate(
          lstApiAccessDt = as.POSIXct(lstApiAccessDt, format = "%Y-%m-%d %H:%M:%S"),
          datetime_combined = as.POSIXct(paste(lstApiAccessDt, lstApiAccessTm), format = "%Y-%m-%d %H:%M")
        ) %>%
        arrange(desc(datetime_combined)) %>%
        select(appLogNo, appId, lstApiAccessDt, lstApiAccessTm) # Remove the intermediate column if not needed

        mobLastApiSp_tableData(data_sorted)
    } else {
      mobLastApiSp_tableData(tibble())
    }
      
    if(length(mobLastApiSp_tableData()))
      datatable(mobLastApiSp_tableData(), 
                selection = "single",
                options = list(
                  scrollX = TRUE,
                  pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
                )) 
  })
  
  # Download handler for exporting data as CSV
  output$mobLastApiSp_dwnld <- downloadHandler(
    filename = function() {
      paste("mobLogSpUser_dwnld ", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(mobLastApiSp_tableData(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )
  
  output$plot_bar_mobSpLogin <- renderPlotly({
    if(length(mobAppSpLogData())){
      data <- mobAppSpLogData() %>%
        mutate(
          loginDt = as.POSIXct(loginDt, format = "%Y-%m-%d %H:%M:%S"),  # Ensure correct date conversion
        )

      time_period_seq <- switch(
        input$MobSp_timePeriod,
        "Monthly" = seq(floor_date(fd(), "month"), td(), by = "month"),
        "Yearly" = seq(floor_date(fd(), "year"), td(), by = "year"),
        NULL # For "Daily", no predefined sequence
      )
      
      aggregated_data <- data %>%
        mutate(
          time_period = case_when(
            input$MobSp_timePeriod == "Daily" ~ loginDt,
            input$MobSp_timePeriod == "Monthly" ~ floor_date(loginDt, "month"),
            input$MobSp_timePeriod == "Yearly" ~ floor_date(loginDt, "year")
          )
        ) %>%
        group_by(time_period) %>%
        summarize(count = n(), .groups = "drop") %>%
        mutate(display_time_period = time_period)


      # Ensure all time periods are represented, filling missing ones with count = 0
    complete_data <- if(input$MobSp_timePeriod != "Daily"){
      expand.grid(
      time_period = time_period_seq,
      stringsAsFactors = FALSE
    ) %>%
      left_join(aggregated_data, by = c("time_period")) %>%
      mutate(count = ifelse(is.na(count), 0, count)) %>%
      mutate(display_time_period = time_period)
    }else{
      aggregated_data
    }


    
    complete_data <- if(input$MobSp_timePeriod == "Monthly"){
      complete_data %>% 
      mutate(
        display_time_period = format(time_period, "%b %Y"),
        display_time_period = factor(display_time_period, levels = unique(format(time_period, "%b %Y")))
      )
    }else{
      complete_data
    }


    # Fix display_time_period calculation with explicit handling of time zones
    bar_data <- if(input$MobSp_timePeriod == "Yearly"){
      complete_data %>%
      mutate(
        display_time_period = case_when(
          input$MobSp_timePeriod == "Yearly" ~ format(time_period, "%Y"),
          TRUE ~ as.character(time_period)  # For other cases, keep the original time_period
        )
      )
    }else{
      complete_data
    }

      plot_ly(
        bar_data,
        x = ~display_time_period,
        y = ~count,
        type = "bar",
        marker = list(color = plot_colour),
        orientation = "v"
      ) %>%
      layout(
        xaxis = list(title = "Month", tickformat = "%b %Y"), # Format months
        yaxis = list(title = "Number")
      ) %>%
      plotly::config(displayModeBar = FALSE)
    }
  })


  
  output$plot_line_mobActLogPeriod <- renderPlotly({
    if(length(mobAppSpLogData())){
      data <- mobAppSpLogData() %>%
        mutate(
          loginDt = as.POSIXct(loginDt, format = "%Y-%m-%d %H:%M:%S"),  # Ensure correct date conversion
        )

      # Filter and calculate active logging periods
      filtered_logData <- data %>%
        filter(logoutDt != "") %>%
        mutate(
          loginDt = as.POSIXct(loginDt, format = "%Y-%m-%d %H:%M:%S"),
          logoutDt = as.POSIXct(logoutDt, format = "%Y-%m-%d %H:%M:%S"),
          activePeriod = as.numeric(difftime(logoutDt, loginDt, units = "hours"))
        )

      plot_ly(
      data = filtered_logData,
      x = ~loginDt,
      y = ~activePeriod,
      type = 'scatter',
      mode = 'lines+markers',
      line = list(color = 'blue'),
      marker = list(size = 10)
    ) %>%
      layout(
        title = "Active Logging Period",
        xaxis = list(title = "Login Time"),
        yaxis = list(title = "Active Period (hours)")
      )%>% 
      plotly::config(displayModeBar = TRUE)
  
  }})


}