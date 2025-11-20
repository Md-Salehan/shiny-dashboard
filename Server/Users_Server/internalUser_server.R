handle_internalUser_tab_Server <- function(input, output,session, bearer_token,App_Id, api_url, SERVER_URL, plot_colour, masterTable, pwdchg_masterTable){
  
  api_data <- reactiveVal(tibble())
  int_AttemptLogData <- reactiveVal(tibble())
  totalLginUsers <- reactiveVal(tibble())
  LginLvlRef <- reactiveVal(tibble())
  LginDataRef <- reactiveVal(tibble())
  msgVal <- reactiveVal(NULL)
  intLogCal_badgeState <- reactiveVal(list(visible = FALSE, text = "Calculating, please wait...", exist=FALSE))

  # Render the badge dynamically based on state
  output$intUsrSummaryCall_badge <- renderUI({
    state <- intLogCal_badgeState()
    if (state$visible & state$exist) {
      dashboardBadge(state$text, color = "danger")
    } else {
      NULL # Render nothing if not visible
    }
  })
  
  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")
  
  # Observe changes in the input and update reactiveVal
  observeEvent(input$int_usersLog_from_date, {
    fd(input$ext_users_from_date)
  })
  observeEvent(input$ext_users_to_date, {
    td(input$int_usersLog_to_date)
  })
  
 
  
  
  # Observe the fetch_data button click and make API call
  observeEvent(input$int_usersLog_fetch_data, {
    
    intLogCal_badgeState(list(visible = TRUE, text = "Calculating, Please Wait", exist= TRUE))
    
    # Disable the button and update text to "Fetching"
    shinyjs::disable("int_usersLog_fetch_data")
    updateActionButton(session, "int_usersLog_fetch_data", label = "Fetching...")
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
        apiId = "SUA00779",
        criteria = list(
          fmDt = from_date_iso,
          toDt = to_date_iso,
          userId = ""
        )
      )
      
      # Make the POST request with Bearer token
      response <- POST(
       paste0(server_url , "/SUF00174/getInternalAppUserLogDtl"),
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
        shinyjs::enable("int_usersLog_fetch_data")
        updateActionButton(session, "int_usersLog_fetch_data", label = "Fetch Data")
      })
    }, 0)  # Set delay to 0 for immediate async execution
  })
  
  
  

  
  
  
  
  
  # Render infoBox for total OTPs
  output$int_usersLog_totalNumRes <- renderInfoBox({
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
  output$int_usersLog_totalNumUsers <- renderInfoBox({
    req(api_data())
    
    UsersCount <- if ("mobNo" %in% names(api_data())) {
      # Get a list of unique users by userId
      unique_users <- api_data() %>%
        filter(!is.na(mobNo)) %>%
        distinct(mobNo, .keep_all = TRUE)
      
      totalLginUsers(unique_users)
      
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
  output$int_lginDataRefNumUsers <- renderInfoBox({
    req(api_data())
    
    infoBoxCount <- if ("dataLvlRefCd" %in% names(api_data())) {
      # Get a list of unique users by userId
      users_res <- api_data() %>%
        distinct(dataLvlRefCd, .keep_all = TRUE)
      
      LginDataRef(users_res)
      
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
  output$int_lginLvlRefNumUsers <- renderInfoBox({
    req(api_data())
    
    infoBoxCount <- if ("loginLvlRefCd" %in% names(api_data())) {
      # Get a list of unique users by userId
      users_res <- api_data() %>%
        distinct(loginLvlRefCd, .keep_all = TRUE)
      
      LginLvlRef(users_res)
      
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
  
  
  filtered_intLog_barData <- reactive({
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
      if (input$intLog_timePeriod == "lastDay") {
        api_data_cleaned %>% filter(loginDt >= Sys.Date() - 1) %>%
          group_by(loginDt) %>%
          summarize(count = n(), bar=first(loginDt), .groups = "drop")
        
      } else if (input$intLog_timePeriod == "lastWeek") {
        api_data_cleaned %>% filter(loginDt >= Sys.Date() - 7) %>%
          group_by(loginDt) %>%
          summarize(count = n(), bar=first(loginDt), .groups = "drop")
        
      } else if (input$intLog_timePeriod == "last2Week") {
        api_data_cleaned %>% filter(loginDt >= Sys.Date() - 14) %>%
          group_by(loginDt) %>%
          summarize(count = n(), bar=first(loginDt), .groups = "drop")
        
      } else if (input$intLog_timePeriod == "lastMonth") {
        api_data_cleaned %>% filter(loginDt >= Sys.Date() %m-% months(1)) %>%
          group_by(loginDt) %>%
          summarize(count = n(), bar=first(loginDt), .groups = "drop")
        
      } else if (input$intLog_timePeriod == "thisYear") {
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
  
  output$plot_bar_int_login <- renderPlotly({
    data <- filtered_intLog_barData()
    req(data) # Ensure data is available and not NULL
    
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
  
  
  
  #Bar-Graph
  #Login per Type
  output$plot_bar_loginPerUserType <- renderPlotly({
    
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
  output$plot_bar_int_loginPerLvlRef <- renderPlotly({
    
    if(length(LginDataRef()))
      LginDataRef() %>% 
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
  output$plot_bar_int_loginPerDataRef <- renderPlotly({
    
    if(length(LginDataRef()))
      LginDataRef() %>% 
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
  output$plot_pie_intUsersLogingType <- renderPlotly({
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
  output$int_usersLog_table <- renderDT({
    
    if(length(totalLginUsers()))
      datatable(totalLginUsers(), 
                selection = "single",
                options = list(
                  scrollX = TRUE,
                  pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
                ))
    
    
  })
  # Download handler for exporting data as CSV
  output$int_usersLog_dwnld <- downloadHandler(
    filename = function() {
      paste("int_usersLog_dwnld", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(api_data(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )
  
  
  userPwdChng <- reactiveVal(tibble())
  # Update pickerInput choices dynamically based on user input
  observe({
   
    updatePickerInput(
      session,
      inputId = "autocomplete_intUser",
      choices = totalLginUsers()$userNm
    )
    
  })
  
  observe({
    req(input$autocomplete_intUser)
    user <- totalLginUsers() %>% filter(userNm == input$autocomplete_intUser)
    userIdVal <- user$userId
   
    # Store reactive values in local variables outside the async block
    token <- isolate(bearer_token())
    server_url <- isolate(SERVER_URL())
    # Perform the async call
    later::later(function() {
      # Ensure token is available
      req(token)
      
     
      
      # Prepare API body
      api_body <- list(
        apiId = "SUA00798",
        criteria = list(
          userId = userIdVal
        )
      )
      # Make the POST request with Bearer token
      response <- POST(
        paste0(server_url , "/SUF00174/getUserPwdchgDtl"),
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
          
          userPwdChng(qry_tibble)  # Update reactive value within main reactive context
        } else {
          userPwdChng(tibble())
          print("No data found in qryRsltSet")
        }
      } else {
        userPwdChng(tibble())
        print("Failed to fetch data")
      }
      
    }, 0)  # Set delay to 0 for immediate async execution
    
  })
  observe({
    req(input$autocomplete_intUser)
    
    int_AttemptLogData(tibble())
    intLogCal_badgeState(list(visible = TRUE, text = "", exist=TRUE))
    
    user <- totalLginUsers() %>% filter(userNm == input$autocomplete_intUser)
    userIdVal <- user$userId
    print(userIdVal)
    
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
        apiId = "SUA00797",
        criteria = list(
          fromDt= from_date_iso,
          toDt= to_date_iso,
          userId = userIdVal
        )
      )
      print("internal Log api body.............")
      print(api_body)
      # Make the POST request with Bearer token
      response <- POST(
        paste0(server_url , "/SUF00174/getDbLoginAttmptLogDtl"),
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
          
          int_AttemptLogData(qry_tibble)  # Update reactive value within main reactive context
        } else {
          int_AttemptLogData(tibble())
          intLogCal_badgeState(list(visible = FALSE, text = "", exist=FALSE))
          
          print("No data found in qryRsltSet")
        }
      } else {
        int_AttemptLogData(tibble())
        intLogCal_badgeState(list(visible = FALSE, text = "", exist=FALSE))
        
        print("Failed to fetch data")
      }
      
    }, 0)  # Set delay to 0 for immediate async execution
    
  })
  
  observe({
    req(int_AttemptLogData())
    if("loginAttmptNo" %in% names(int_AttemptLogData()) & length(int_AttemptLogData()$loginAttmptNo)){
      currentState <- intLogCal_badgeState()
      intLogCal_badgeState(list(visible = FALSE, text = "", exist=currentState$exist))
    }else{
      currentState <- intLogCal_badgeState()
      intLogCal_badgeState(list(visible = TRUE, text = "Calculating, Please wait...", exist=currentState$exist))
    }
    
    
  })
  
  # Table rendering
  #PwdChng
  output$USERS_LAST_PWDCHNG_TABLE <- renderDT({
    
    if(length(userPwdChng()))
      datatable(userPwdChng(), 
                selection = "single",
                options = list(
                  scrollX = TRUE,
                  pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
                ))
    
    
  })
  # Download handler for exporting data as CSV
  output$users_pwdchng_download_csv <- downloadHandler(
    filename = function() {
      paste("userPwdChng_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(api_data(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )
  
  
  # INFOBOX
  output$int_userTotalLogNum <- renderInfoBox({
    req(api_data())
    
    infoBoxCount <- if ("userNm" %in% names(api_data())) {
      # Get a list of unique users by userId
      users_res <- api_data() %>%
        filter(userNm == input$autocomplete_intUser)
      
      length(users_res$appLogNo)
      
    } else {
      0  # Default to 0 if column is missing
    }
    
    
    infoBox(
      value = infoBoxCount,
      title = "No. of Login:",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })
  
  # INFOBOX
  output$int_userTotalLogAttempNum <- renderInfoBox({
    req(int_AttemptLogData())
    
    infoBoxCount <- if (length(int_AttemptLogData())) {

      length(int_AttemptLogData()$loginAttmptNo)
      
    } else {
      0  # Default to 0 if column is missing
    }
    
    
    infoBox(
      value = infoBoxCount,
      title = "No. of Attemps:",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })
  
  
  
  # Data table rendering
  output$INT_USERS_LOG_ALLDATA_TABLE <- renderDT({
    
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
  output$INT_USERS_LOG_ALLDATA_DNLD <- downloadHandler(
    filename = function() {
      paste("InternalUserLogAllData", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(api_data(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )
}