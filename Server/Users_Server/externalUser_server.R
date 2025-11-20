handle_ExternalUsers_Logtab_Server <- function(input, output,session, bearer_token,App_Id, api_url, plot_colour, masterTable,SERVER_URL, pwdchg_masterTable){
  
  api_data <- reactiveVal(tibble())
  totalUsers <- reactiveVal(tibble())
  lvlRefVal <- reactiveVal(tibble())
  dataRefVal <- reactiveVal(tibble())
  msgVal <- reactiveVal(NULL)
  aggregation_level <- reactiveVal("Daily")
  
  
  
  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")
  
  # Observe changes in the input and update reactiveVal
  observeEvent(input$ext_users_from_date, {
    fd(input$ext_users_from_date)
  })
  observeEvent(input$ext_users_to_date, {
    td(input$ext_users_to_date)
  })
  
  
  # Observe the fetch_data button click and make API call
  observeEvent(input$ext_users_fetch_data, {
    # Disable the button and update text to "Fetching"
    shinyjs::disable("ext_users_fetch_data")
    updateActionButton(session, "ext_users_fetch_data", label = "Fetching...")
    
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
        apiId = "SUA00796",
        criteria = list(
          fmDt = from_date_iso,
          toDt = to_date_iso,
          userId = ""
        )
      )
      # Make the POST request with Bearer token
      response <- POST(
        paste0(server_url,"/SUF00174/getExternalAppUserLogDtl"),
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
        shinyjs::enable("ext_users_fetch_data")
        updateActionButton(session, "ext_users_fetch_data", label = "Fetch Data")
      })
    }, 0)  # Set delay to 0 for immediate async execution
  })
  
  

  

  # Render infoBox for total OTPs
  output$ext_totalNumRes <- renderInfoBox({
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
  output$ext_totalNumUsers <- renderInfoBox({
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
  
  # INFOBOX
  output$ext_dataRefValNumUsers <- renderInfoBox({
    req(api_data())
    
    infoBoxCount <- if ("dataLvlRefCd" %in% names(api_data())) {
      # Get a list of unique users by userId
      users_res <- api_data() %>%
        distinct(dataLvlRefCd, .keep_all = TRUE)
      
      dataRefVal(users_res)
      
      length(users_res$appLogNo)
      
    } else {
      0  # Default to 0 if column is missing
    }
    
    
    infoBox(
      value = infoBoxCount,
      title = "Total Num of Login Level Ref:",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })
  
  # INFOBOX
  output$ext_lvlRefValNumUsers <- renderInfoBox({
    req(api_data())
    
    infoBoxCount <- if ("loginLvlRefCd" %in% names(api_data())) {
      # Get a list of unique users by userId
      users_res <- api_data() %>%
        distinct(loginLvlRefCd, .keep_all = TRUE)
      
      lvlRefVal(users_res)
      
      length(users_res$appLogNo)
      
    } else {
      0  # Default to 0 if column is missing
    }
    
    
    infoBox(
      value = infoBoxCount,
      title = "Total Num of Login Level Ref:",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })
  
  
  filtered_extLog_barData <- reactive({
    req(api_data()) # Ensure `api_data()` is available
    
    # Convert `loginDt` to a Date object
    api_data_cleaned <- if ("loginDt" %in% names(api_data())) {
      api_data() %>%
        mutate(loginDt = as.POSIXct(loginDt, format = "%Y-%m-%d %H:%M:%S"))
    } else {
      tibble()
    }
      
    
    if(length(api_data_cleaned)){
      # Filter and aggregate data based on the selected time period
      if (input$extLog_timePeriod == "lastDay") {
        api_data_cleaned %>% filter(loginDt >= Sys.Date() - 1) %>%
          group_by(loginDt) %>%
          summarize(count = n(), bar=first(loginDt), .groups = "drop")
        
      } else if (input$extLog_timePeriod == "lastWeek") {
        api_data_cleaned %>% filter(loginDt >= Sys.Date() - 7) %>%
          group_by(loginDt) %>%
          summarize(count = n(), bar=first(loginDt), .groups = "drop")
        
      } else if (input$extLog_timePeriod == "last2Week") {
        api_data_cleaned %>% filter(loginDt >= Sys.Date() - 14) %>%
          group_by(loginDt) %>%
          summarize(count = n(), bar=first(loginDt), .groups = "drop")
        
      } else if (input$extLog_timePeriod == "lastMonth") {
        api_data_cleaned %>% filter(loginDt >= Sys.Date() %m-% months(1)) %>%
          group_by(loginDt) %>%
          summarize(count = n(), bar=first(loginDt), .groups = "drop")
        
      } else if (input$extLog_timePeriod == "thisYear") {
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
  
  output$plot_bar_login <- renderPlotly({
    data <- filtered_extLog_barData()
    req(data) # Ensure data is available and not NULL
    
    # Handle different cases for "thisYear" and other time periods
    if (input$extLog_timePeriod == "thisYear") {
      # For "thisYear", use aggregated monthly data
      if (nrow(data) > 0) {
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
      } else {
        # Handle empty data for "thisYear"
        
      }
    } else {
      # For other time periods, handle regular login data
      if (nrow(data) > 0) {
        data %>%
          plot_ly(
            x = ~loginDt,
            y = ~count,
            type = "bar",
            marker = list(color = plot_colour),
            orientation = "v"
          ) %>%
          layout(
            xaxis = list(title = "Date"),
            yaxis = list(title = "Number")
          ) %>%
          plotly::config(displayModeBar = FALSE)
      } else {
        # Handle empty data
      }
    }
  })
  
  
  
  #Bar-Graph
  #Login per Type
  output$plot_bar_loginPerType <- renderPlotly({
    
    if(length(api_data()))
      api_data() %>% 
      group_by(userTypCd) %>% 
      summarise(
        count = n(),
        USR_TYP_NAME = first(userTypNm)
        ) %>% 
      arrange(count) %>% 
      plot_ly(
        x = ~USR_TYP_NAME,
        y = ~count,
        type = "bar",
        marker = list(color = plot_colour),
        orientation = "v"
      ) %>% 
      layout(
        xaxis = list(title = "Type"),
        yaxis = list(title = "Number") 
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })
  
 
  
  #Bar-Graph
  #Login per Lvl Ref
  output$plot_bar_loginPerLvlRef <- renderPlotly({
    
    if(length(dataRefVal()))
      dataRefVal() %>% 
      group_by(loginLvlRefCd) %>% 
      summarise(
        count = n(),
        TYP_NAME = first(loginLvlRefNm)
      ) %>% 
      arrange(count) %>% 
      plot_ly(
        x = ~TYP_NAME,
        y = ~count,
        type = "bar",
        marker = list(color = plot_colour),
        orientation = "v"
      ) %>% 
      layout(
        xaxis = list(title = "Login Lvl Ref"),
        yaxis = list(title = "Number") 
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })
  
  #Bar-Graph
  #Login per Data Ref
  output$plot_bar_loginPerDataRef <- renderPlotly({
    
    if(length(dataRefVal()))
      dataRefVal() %>% 
      group_by(dataLvlRefCd) %>% 
      summarise(
        count = n(),
        TYP_NAME = first(dataLvlRefNm)
      ) %>% 
      arrange(count) %>% 
      plot_ly(
        x = ~TYP_NAME,
        y = ~count,
        type = "bar",
        marker = list(color = plot_colour),
        orientation = "v"
      ) %>% 
      layout(
        xaxis = list(title = "Login Data Ref"),
        yaxis = list(title = "Number") 
      ) %>%
      plotly::config(displayModeBar = FALSE)
  })
  
  
  # Pie Chart
  # EXT Users Loging Type
  output$plot_pie_extUsersLogingType <- renderPlotly({
    if(length(api_data())){
      
      data <- api_data() %>% filter(logTyp != "")
      
      data %>% 
        group_by(logTyp) %>%
        summarise(
          count = n(), 
          FORM_NAME = first(logTypTxt),
          .groups = 'drop') %>%  # Drop extra grouping
        arrange(desc(count)) %>% 
        mutate(logTyp = factor(logTyp, levels = rev(.$logTyp))) %>% 
        plot_ly(
          labels = ~FORM_NAME,   # Correctly map the labels
          values = ~count, # Map the values to be used in the pie chart
          type = "pie",
          text = ~FORM_NAME,   # Additional text for tooltip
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
  output$login_ext_user_table <- renderDT({
    
    if(length(totalUsers()))
      datatable(totalUsers(), 
                selection = "single",
                options = list(
                  scrollX = TRUE,
                  pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
   ))
    
    
  })
  # Download handler for exporting data as CSV
  output$login_ext_user_dwnld <- downloadHandler(
    filename = function() {
      paste("login_ext_user_dwnld", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(api_data(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )
  
 
  
  # Data table rendering
  output$EXT_USERS_ALLDATA_TABLE <- renderDT({
    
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
  output$EXT_USERS_ALLDATA_DNLD <- downloadHandler(
    filename = function() {
      paste("InternalUserAllData", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(api_data(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )
  
  
  
}




handle_ExternalUsers_Regtab_Server <- function(input, output,session, bearer_token,App_Id, api_url, SERVER_URL, plot_colour, masterTable, pwdchg_masterTable){
  
  api_data <- reactiveVal(tibble())
  totalUsers <- reactiveVal(tibble())
  lvlRefVal <- reactiveVal(tibble())
  dataRefVal <- reactiveVal(tibble())
  msgVal <- reactiveVal(NULL)

  
  
  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")
  
  # Observe changes in the input and update reactiveVal
  observeEvent(input$ext_usersReg_from_date, {
    fd(input$ext_usersReg_from_date)
  })
  observeEvent(input$ext_usersReg_to_date, {
    td(input$ext_usersReg_to_date)
  })
  
  
  # Observe the fetch_data button click and make API call
  observeEvent(input$ext_usersReg_fetch_data, {
    # Disable the button and update text to "Fetching"
    shinyjs::disable("ext_usersReg_fetch_data")
    updateActionButton(session, "ext_usersReg_fetch_data", label = "Fetching...")
    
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
        apiId = "SUA00802",
        criteria = list(
          fromDt = from_date_iso,
          toDt = to_date_iso
        )
      )
      
      # Make the POST request with Bearer token
      response <- POST(
        paste0(server_url,"/SUF00174/getExtUserRegDtl"),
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
        shinyjs::enable("ext_usersReg_fetch_data")
        updateActionButton(session, "ext_usersReg_fetch_data", label = "Fetch Data")
      })
    }, 0)  # Set delay to 0 for immediate async execution
  })
  
  
  
  
  
  # Render infoBox for total OTPs
  output$ext_usersReg_totalNumRes <- renderInfoBox({
    req(api_data())
    
    # Check if 'otp' column exists
    totalRescount <- if (length(api_data())) {
      length(api_data()$sysRegNo)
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
  output$ext_usersReg_totalNumUsersType <- renderInfoBox({
    req(api_data())
    
    UsersCount <- if ("extUserTypCd" %in% names(api_data())) {
      # Get a list of unique users by userId
      unique_users <- api_data() %>%
        distinct(extUserTypCd, .keep_all = TRUE)
      
      totalUsers(unique_users)
      
      length(unique_users$sysRegNo)
      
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
  
  
  
  
  filtered_extReg_barData <- reactive({
    req(api_data()) # Ensure `api_data()` is available
    
    # Convert `sysRegDt` to a Date object
    api_data_cleaned <- if ("sysRegDt" %in% names(api_data())) {
      api_data() %>%
        mutate(sysRegDt = as.POSIXct(sysRegDt, format = "%Y-%m-%d %H:%M:%S"))
    } else {
      tibble()
    }
    
    
    
    if(length(api_data_cleaned)){
      # Filter and aggregate data based on the selected time period
      if (input$extReg_timePeriod == "lastDay") {
        api_data_cleaned %>% filter(sysRegDt >= Sys.Date() - 1) %>%
          group_by(sysRegDt) %>%
          summarize(count = n(), bar=first(sysRegDt), .groups = "drop")
        
      } else if (input$extReg_timePeriod == "lastWeek") {
        api_data_cleaned %>% filter(sysRegDt >= Sys.Date() - 7) %>%
          group_by(sysRegDt) %>%
          summarize(count = n(), bar=first(sysRegDt), .groups = "drop")
        
      } else if (input$extReg_timePeriod == "last2Week") {
        api_data_cleaned %>% filter(sysRegDt >= Sys.Date() - 14) %>%
          group_by(sysRegDt) %>%
          summarize(count = n(), bar=first(sysRegDt), .groups = "drop")
        
      } else if (input$extReg_timePeriod == "lastMonth") {
        api_data_cleaned %>% filter(sysRegDt >= Sys.Date() %m-% months(1)) %>%
          group_by(sysRegDt) %>%
          summarize(count = n(), bar=first(sysRegDt), .groups = "drop")
        
      } else if (input$extReg_timePeriod == "thisYear") {
        api_data_cleaned %>%
          filter(lubridate::year(sysRegDt) == lubridate::year(Sys.Date())) %>%
          mutate(bar = lubridate::floor_date(sysRegDt, "month")) %>%
          group_by(bar) %>%
          summarize(count = n(), .groups = "drop") # Aggregate by month
      } else {
        tibble()
      }
    }else{
      tibble()
    }
  })
  
  output$plot_bar_extReg <- renderPlotly({
    data <- filtered_extReg_barData()
    req(data) # Ensure data is available and not NULL
    
    # Handle different cases for "thisYear" and other time periods
    if (input$extReg_timePeriod == "thisYear") {
      # For "thisYear", use aggregated monthly data
      if (nrow(data) > 0) {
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
      } else {
        # Handle empty data for "thisYear"
        
      }
    } else {
      # For other time periods, handle regular login data
      if (nrow(data) > 0) {
        data %>%
          plot_ly(
            x = ~bar,
            y = ~count,
            type = "bar",
            marker = list(color = plot_colour),
            orientation = "v"
          ) %>%
          layout(
            xaxis = list(title = "Date"),
            yaxis = list(title = "Number")
          ) %>%
          plotly::config(displayModeBar = FALSE)
      } else {
        # Handle empty data
      }
    }
  })
  
  
  

  
  
  
  
  
  
  # Pie Chart
  # EXT Users Loging Type
  output$plot_pie_extUsersRegType <- renderPlotly({
    if(length(api_data())){
      
      data <- api_data() 
      #%>% filter(extUserTypCd != "")
      
      data %>% 
        group_by(extUserTypCd) %>%
        summarise(
          count = n(), 
          TYP_NAME = first(extUserTypDesc),
          .groups = 'drop') %>%  # Drop extra grouping
        arrange(desc(count)) %>% 
        mutate(extUserTypCd = factor(extUserTypCd, levels = rev(.$extUserTypCd))) %>% 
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
  output$EXT_USERS_REG_ALLDATA_TABLE <- renderDT({
    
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
  output$EXT_USERS_REG_ALLDATA_DNLD <- downloadHandler(
    filename = function() {
      paste("InternalUserAllData", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(api_data(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )
  
  
  
}