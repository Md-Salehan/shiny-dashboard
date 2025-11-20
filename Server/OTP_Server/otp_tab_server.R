handle_otp_tab_Server <- function(input, output,session, bearer_token,App_Id, api_url,SERVER_URL, plot_colour){
  
  
  
  # Reactive value to store selected aggregation level
  aggregation_level <- reactiveVal("Daily")
  
  # Update the reactive value based on button clicks
  observeEvent(input$btn_daily, {
    aggregation_level("Daily")
  })
  
  observeEvent(input$btn_monthly, {
    aggregation_level("Monthly")
  })
  
  observeEvent(input$btn_yearly, {
    aggregation_level("Yearly")
  })
  
  # Define a reactive value to store API response data as a tibble
  api_data <- reactiveVal(tibble())  # Initialize with an empty tibble
  
  # Define a reactive value to store API response data as a tibble
  api_data <- reactiveVal(tibble())  # Initialize with an empty tibble
  
  
  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")
  
  # Observe changes in the input and update reactiveVal
  observeEvent(input$from_date, {
    fd(input$from_date)
  })
  observeEvent(input$to_date, {
    td(input$to_date)
  })
  
  # Observe the fetch_data button click and make API call
  observeEvent(input$fetch_data, {
    # Disable the button and update text to "Fetching"
    shinyjs::disable("fetch_data")
    updateActionButton(session, "fetch_data", label = "Fetching...")
    
    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    from_date <- fd()
    to_date <- td()
    
    # Perform the async call
    later::later(function() {
      # Ensure token is available
      req(token)
      
      # Convert dates to ISO 8601 format
      from_date_iso <- format(as.POSIXct(from_date), "%Y-%m-%d")
      to_date_iso <- format(as.POSIXct(to_date), "%Y-%m-%d")
      
      # Prepare API body
      api_body <- list(
        apiId = "SUA00769",
        criteria = list(
          fmDt = from_date_iso,
          toDt = to_date_iso
        )
      )
      print(api_url)
      print(api_body)
      
      # Make the POST request with Bearer token
      response <- POST(
        paste0(server_url,"/SUF00174/getDbOtpDtl"),
        body = toJSON(api_body, auto_unbox = TRUE),
        encode = "json",
        add_headers(Authorization = paste("Bearer", token)), 
        content_type_json()
      )
      print(response)
      # Process the response
      if (status_code(response) == 200) {
        data <- content(response, "parsed", simplifyVector = TRUE)
        print(data)
        if (!is.null(data$content$qryRsltSet)) {
          qry_data <- data$content$qryRsltSet
          qry_tibble <- as_tibble(qry_data)
          api_data(qry_tibble)  # Update reactive value within main reactive context
        } else {
          api_data(tibble(message = "No data found in qryRsltSet"))
          print("No data found in qryRsltSet OTP_SERVER")
        }
      } else {
        api_data(tibble(message = "Failed to fetch data"))
        print("Failed to fetch data OTP_SERVER")
      }
      
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("fetch_data")
        updateActionButton(session, "fetch_data", label = "Fetch Data")
      })
    }, 0)  # Set delay to 0 for immediate async execution
  })
  
  
  
  # Render infoBox for total OTPs
  output$totalNumOtp <- renderInfoBox({
    req(api_data())
    
    # Check if 'otp' column exists
    otp_count <- if ("otp" %in% names(api_data())) {
      length(api_data()$otp)
    } else {
      0  # Default to 0 if column is missing
    }
    
    infoBox(
      value = otp_count,
      title = "Total Num OTP",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })
  
  # Render infoBox for valid OTPs
  output$totalValidOtp <- renderInfoBox({
    req(api_data())
    
    # Check if 'validateOtp' column exists and filter it if present
    valid_otp_count <- if ("validateOtp" %in% names(api_data())) {
      length((api_data() %>% filter(validateOtp != 0))$validateOtp)
    } else {
      0  # Default to 0 if column is missing
    }
    
    infoBox(
      value = valid_otp_count,
      title = "Total Num Valid OTP",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })
  
  # Render infoBox for invalid OTPs
  output$totalunValidOtp <- renderInfoBox({
    req(api_data())
    
    # Calculate invalid OTP count only if 'otp' and 'validateOtp' columns are present
    if ("otp" %in% names(api_data()) && "validateOtp" %in% names(api_data())) {
      invalid_otp_count <- length(api_data()$otp) - length((api_data() %>% filter(validateOtp != 0))$validateOtp)
    } else {
      invalid_otp_count <- 0  # Default to 0 if columns are missing
    }
    
    infoBox(
      value = invalid_otp_count,
      title = "Total Num Invalid OTP",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })
  
  
  
  # Data table rendering
  output$OPT_TABLE <- renderDT({
    if(length(api_data()))
      datatable(api_data(), 
                selection = "single",
                options = list(
                  scrollX = TRUE,
                  pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
                )) %>%
      formatDate("logDt", method = "toLocaleDateString", params = list("en-GB"))
  })
  
  #fileId fileNm filePath formId appId
  
  
  # Download handler for exporting data as CSV
  output$otp_download_csv <- downloadHandler(
    filename = function() {
      paste("otp_data_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(api_data(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )
  
  
  
  #Bar-Graph
  output$plot_numOfOtpByType <- renderPlotly({
    
    if(length(api_data()))
      api_data() %>% 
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
  
  
  # Pie Chart
  # Total OTP per Form
  output$plot_pie_otpByFormAndApp <- renderPlotly({
    if(length(api_data())){
      # Data wrangling
      #replacing formId with appId if formId is NA
      data <- api_data() %>%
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
  
  
  # Multi-line Graph
  # otp per day by source
  output$plot_otp_per_day_by_source <- renderPlotly({
    
    if(length(api_data())){
      data <- api_data() %>%
        mutate(
          logDt = as.Date(logDt),  # Ensure correct date conversion
          formId = ifelse(is.na(formId), appId, formId),
          formId = ifelse(is.na(formId), "TESTING", formId)
        ) %>%
        filter(formId != "")

    
      
      
      aggregated_data <- data %>%
        mutate(
          time_period = case_when(
            aggregation_level() == "Daily" ~ logDt,
            aggregation_level() == "Monthly" ~ floor_date(logDt, "month"),
            aggregation_level() == "Yearly" ~ floor_date(logDt, "year")
          )
        ) %>%
        group_by(time_period, formId) %>%
        summarise(count = n_distinct(otp), .groups = 'drop')
      
      plot_ly(
        aggregated_data,
        x = ~time_period,
        y = ~count,
        color = ~formId,  # This allows for multiple lines based on ID
        type = "scatter",
        mode = "lines+markers",  # Show both lines and markers
        line = list(width = 2)    # Line width can be adjusted
      ) %>% 
        layout(
          xaxis = list(title = "Date"),
          yaxis = list(title = "No. of OTPs")
        ) %>%
        plotly::config(displayModeBar = FALSE)
    }
  })
  


  # Bar Graph
  # otp per day by source
  output$plot_bar_otp_per_day_by_source <- renderPlotly({
    if(length(api_data())){
      data <- api_data() %>%
        mutate(
          logDt = as.POSIXct(logDt, format = "%Y-%m-%d", tz = "UTC"),
          formId = ifelse(is.na(formId), appId, formId),
          formId = ifelse(is.na(formId), "NA", formId),
          formNm = ifelse(is.na(formNm), appNm, formNm),
          formNm = ifelse(is.na(formNm), "NA", formNm)
        ) %>%
        filter(formId != "")

      # Generate a sequence of time periods based on the selected time period
      time_period_seq <- switch(
        input$otpBySrc_timePeriod,
        "Monthly" = seq(floor_date(fd(), "month"), td(), by = "month"),
        "Yearly" = seq(floor_date(fd(), "year"), td(), by = "year"),
        NULL # For "Daily", no predefined sequence
      )
      
      aggregated_data <- data %>%
        mutate(
          time_period = case_when(
            aggregation_level() == "Daily" ~ logDt,
            aggregation_level() == "Monthly" ~ floor_date(logDt, "month"),
            aggregation_level() == "Yearly" ~ floor_date(logDt, "year")
          )
        ) %>%
        group_by(time_period, formId) %>%
        summarise(count = n_distinct(otp), .groups = 'drop')

         # Prepare and aggregate the data
    aggregated_data <- data %>%
      mutate(
        time_period = case_when(
          input$otpBySrc_timePeriod == "Daily" ~ logDt,
          input$otpBySrc_timePeriod == "Monthly" ~ floor_date(logDt, "month"),
          input$otpBySrc_timePeriod == "Yearly" ~ floor_date(logDt, "year")
        )
      ) %>%
      group_by(time_period, formId) %>%
      summarise(count = n(), .groups = 'drop', formNm = first(formNm)) %>%
      mutate(display_time_period = time_period)


      # Ensure all time periods are represented, filling missing ones with count = 0
    complete_data <- if(input$otpBySrc_timePeriod != "Daily"){
      expand.grid(
      time_period = time_period_seq,
      formNm = unique(aggregated_data$formNm),
      stringsAsFactors = FALSE
    ) %>%
      left_join(aggregated_data, by = c("time_period", "formNm")) %>%
      mutate(count = ifelse(is.na(count), 0, count)) %>%
      mutate(display_time_period = time_period)
    }else{
      aggregated_data
    }


    
    complete_data <- if(input$otpBySrc_timePeriod == "Monthly"){
      complete_data %>% 
      mutate(
        display_time_period = format(time_period, "%b %Y"),
        display_time_period = factor(display_time_period, levels = unique(format(time_period, "%b %Y")))
      )
    }else{
      complete_data
    }


    # Fix display_time_period calculation with explicit handling of time zones
    bar_data <- if(input$otpBySrc_timePeriod == "Yearly"){
      complete_data %>%
      mutate(
        display_time_period = case_when(
          input$otpBySrc_timePeriod == "Yearly" ~ format(time_period, "%Y"),
          TRUE ~ as.character(time_period)  # For other cases, keep the original time_period
        )
      )
    }else{
      complete_data
    }
      
      plot_ly(
        bar_data,
        x = ~count,   # Use time_period for the x-axis
        y = ~display_time_period,         # Number of OTPs per time period
        color = ~formId,   # Color based on formId
        type = "bar",        # Use bar type for bar chart
        orientation = "h"
      ) %>%
        layout(
          xaxis = list(title = "Date"),
          yaxis = list(title = "No. of OTPs"),
          barmode = 'stack'   # Optional: 'stack' if you want stacked bars, remove for grouped bars
        ) %>%
        plotly::config(displayModeBar = TRUE)
    }
  })
  
  
}