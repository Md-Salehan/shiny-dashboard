handle_mobUsersLog_Server <- function(input, output,session, bearer_token,App_Id, api_url, SERVER_URL, plot_colour, masterTable, pwdchg_masterTable){
  
  api_data <- reactiveVal(tibble())
  totalUsers <- reactiveVal(tibble())
  
  msgVal <- reactiveVal(NULL)
  
  
  
  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")
  
  # Observe changes in the input and update reactiveVal
  observeEvent(input$mobUserLog_from_date, {
    fd(input$mobUserLog_from_date)
  })
  observeEvent(input$mobUserLog_to_date, {
    td(input$mobUserLog_to_date)
  })
  
  
  # Observe the fetch_data button click and make API call
  observeEvent(input$mobUserLog_fetch_data, {
    # Disable the button and update text to "Fetching"
    shinyjs::disable("mobUserLog_fetch_data")
    updateActionButton(session, "mobUserLog_fetch_data", label = "Fetching...")
    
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
        apiId = "SUA00800",
        criteria = list(
          fmDt = from_date_iso,
          toDt = to_date_iso
        )
      )
      print(api_body)
      # Make the POST request with Bearer token
      response <- POST(
        paste0(server_url , "/SUF00174/getMobUserLogDtl"),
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
          
          api_data(qry_tibble)  # Update reactive value within main reactive context
        } else {
          api_data(tibble())
          msgVal("No data found in qryRsltSet")
          print("No data found in qryRsltSet")
        }
      } else {
        api_data(tibble(message = "Failed to fetch data"))
      }
      
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("mobUserLog_fetch_data")
        updateActionButton(session, "mobUserLog_fetch_data", label = "Fetch Data")
      })
    }, 0)  # Set delay to 0 for immediate async execution
  })
  
  
  
  
  
  # Render infoBox for total OTPs
  output$mobUserLog_totalNumRes <- renderInfoBox({
    req(api_data())
    
    # Check if 'otp' column exists
    totalRescount <- if (length(api_data())) {
      length(api_data()$appLogNo)
    } else {
      0  # Default to 0 if column is missing
    }
    
    infoBox(
      value = totalRescount,
      title = "Total Num of Results",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })
  
  # Render INFOBOX
  output$mobUserLog_totalNumUsers <- renderInfoBox({
    req(api_data())
    
    UsersCount <- if ("mobNo" %in% names(api_data())) {
      # Get a list of unique users by userId
      unique_users <- api_data() %>%
        distinct(mobNo, .keep_all = TRUE)
      
      totalUsers(unique_users)
      
      length(unique_users$appLogNo)
      
    } else {
      0  # Default to 0 if column is missing
    }
    
    
    infoBox(
      value = UsersCount,
      title = "Total Num of Users",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })
  
  
  
  
  filtered_mobLog_barData <- reactive({
    req(api_data()) # Ensure `api_data()` is available
    
    # Convert `loginDt` to a Date object
    api_data_cleaned <- if ("loginDt" %in% names(api_data())) {
      api_data() %>%
        mutate(loginDt = as.Date(loginDt, format = "%d-%m-%Y"))
    } else {
      tibble()
    }
    
    
    if(length(api_data_cleaned)){
      # Filter and aggregate data based on the selected time period
      if (input$mobUserLog_timePeriod == "lastDay") {
        api_data_cleaned %>% filter(loginDt >= Sys.Date() - 1) %>%
          group_by(loginDt) %>%
          summarize(count = n(), bar=first(loginDt), .groups = "drop")
        
      } else if (input$mobUserLog_timePeriod == "lastWeek") {
        api_data_cleaned %>% filter(loginDt >= Sys.Date() - 7) %>%
          group_by(loginDt) %>%
          summarize(count = n(), bar=first(loginDt), .groups = "drop")
        
      } else if (input$mobUserLog_timePeriod == "last2Week") {
        api_data_cleaned %>% filter(loginDt >= Sys.Date() - 14) %>%
          group_by(loginDt) %>%
          summarize(count = n(), bar=first(loginDt), .groups = "drop")
        
      } else if (input$mobUserLog_timePeriod == "lastMonth") {
        api_data_cleaned %>% filter(loginDt >= Sys.Date() %m-% months(1)) %>%
          group_by(loginDt) %>%
          summarize(count = n(), bar=first(loginDt), .groups = "drop")
        
      } else if (input$mobUserLog_timePeriod == "thisYear") {
        api_data_cleaned %>%
          filter(lubridate::year(loginDt) == lubridate::year(Sys.Date())) %>%
          mutate(bar = lubridate::floor_date(loginDt, "month")) %>%
          group_by(bar) %>%
          summarize(count = n(), .groups = "drop") # Aggregate by month
      } else {
        tibble()
      }
    }else{
      tibble()
    }
  })
  
  output$plot_bar_appLog <- renderPlotly({
    data <- filtered_mobLog_barData()
    req(data) # Ensure data is available and not NULL
    print(data)
    # Handle different cases for "thisYear" and other time periods
    if (nrow(data) > 0 & "count" %in% names(data)) {
      data %>%
        plot_ly(
          x = ~bar,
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
  
  
  
  
  
  
  
  
  
  
  # Pie Chart
  # EXT Users Loging Type
  output$plot_pie_mobUserAppType <- renderPlotly({
    if(length(api_data())){
      
      data <- api_data() 
      #%>% filter(extUserTypCd != "")
      
      data %>% 
        group_by(appId) %>%
        summarise(
          count = n(), 
          TYP_NAME = first(appNm),
          .groups = 'drop') %>%  # Drop extra grouping
        arrange(desc(count)) %>% 
        mutate(appId = factor(appId, levels = rev(.$appId))) %>% 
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
  output$mobLogUser_table <- renderDT({
    req(api_data())

    # Check if 'otp' column exists
    data <- if (length(api_data())) {
      api_data() %>%
        group_by(mobNo) %>%
        summarise(
          loginCount = n(), 
          userId = first(userId),
          userNm = first(userNm),
          .groups = 'drop')
    } else {
      tibble()
    }
      
    if(length(api_data()))
      datatable(data, 
                selection = "single",
                options = list(
                  scrollX = TRUE,
                  pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
                ))
    
    
  })
  # Download handler for exporting data as CSV
  output$mobLogUser_dwnld <- downloadHandler(
    filename = function() {
      paste("mobLogUser_dwnld", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(api_data(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )
  
  
  
  
  
  
  # Data table rendering
  output$MOB_USER_LOG_ALLDATA_TABLE <- renderDT({
    
    if(length(api_data()))
      datatable(api_data(), 
                selection = "single",
                options = list(
                  scrollX = TRUE,
                  pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
                ))
    
    
  })
  # Download handler for exporting data as CSV
  output$MOB_USER_LOG_ALLDATA_DNLD <- downloadHandler(
    filename = function() {
      paste("MobUserLogData_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(api_data(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )
  
  
  
}