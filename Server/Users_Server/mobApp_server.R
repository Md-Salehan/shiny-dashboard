callApi<-function(api_body, api_url,mobAppData, token, badgeState=FALSE,session, onCallEnd=FALSE){
  # Perform the async call
    later::later(function() {
      # Ensure token is available
      req(token)
        print(api_body)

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
          mobAppData(qry_tibble)  # Update reactive value within main reactive context
        } else {
          mobAppData(tibble())
          badgeState(list(visible = FALSE, text = "0 Record Found", exist= FALSE))

          print("No data found in qryRsltSet")
        }
      } else {
        badgeState(list(visible = FALSE, text = "Failed to fetch data", exist= FALSE))
        mobAppData(tibble())
      }
      onCallEnd()
    }, 0)  # Set delay to 0 for immediate async execution
}

mobApp_Server <- function(input, output,session, bearer_token,App_Id, api_url, SERVER_URL, plot_colour){

  mobAppData <- reactiveVal(tibble())
  totalUsers <- reactiveVal(tibble())

  

  dummyReactVal <- reactiveVal()
  dummyFunc <- function(){}
  
  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")

    # Observe changes in the input and update reactiveVal
  observeEvent(input$mobApp_from_date, {
    fd(input$mobApp_from_date)
  })
  observeEvent(input$mobApp_to_date, {
    td(input$mobApp_to_date)
  })
 # Observe the fetch_data button click and make API call
  observeEvent(input$mobApp_fetch_data, {

    # Disable the button and update text to "Fetching"
    shinyjs::disable("mobApp_fetch_data")
    updateActionButton(session, "mobApp_fetch_data", label = "Fetching...")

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

    onEndCall <- function(){
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("mobApp_fetch_data")
        updateActionButton(session, "mobApp_fetch_data", label = "Fetch Data")
      })
    }
    # Perform the async call
    callApi(api_body, api_url, mobAppData, token, dummyReactVal, session, onEndCall)
  })

    # INFOBOX
  output$MOB_TtlUsrLogNum <- renderInfoBox({
    req(length(mobAppData()))
    
    infoBoxCount <- if ("appLogNo" %in% names(mobAppData())) {

      length(mobAppData()$appLogNo)
    } else {
      0  # Default to 0 if column is missing
    }

    infoBox(
      value = infoBoxCount,
      title = "No. of Time User Login:",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  }) 

    # INFOBOX
  output$MOB_TtlUsrNum <- renderInfoBox({
    req(mobAppData())


    UsersCount <- if ("userId" %in% names(mobAppData())) {
      # Get a list of unique users by userId
      unique_users <- mobAppData() %>%
        distinct(userId, .keep_all = TRUE)
      
      totalUsers(unique_users)
      
      length(unique_users$appLogNo)
      
    } else {
      0  # Default to 0 if column is missing
    } 
    
    
    infoBox(
      value = UsersCount,
      title = "No. of Users",
      icon = icon("bars", class = "fas fa-bars"),
      color = "primary"
    )
  })

  output$plot_bar_mobAppLog <- renderPlotly({
    if(length(mobAppData())){

      # Generate a sequence of time periods based on the selected time period
      time_period_seq <- switch(
        input$mobAppLog_timePeriod,
        "Monthly" = seq(floor_date(fd(), "month"), td(), by = "month"),
        "Yearly" = seq(floor_date(fd(), "year"), td(), by = "year"),
        NULL # For "Daily", no predefined sequence
      )
    

      aggregated_data <- mobAppData() %>%
        mutate(loginDt = as.POSIXct(loginDt, format = "%Y-%m-%d %H:%M:%S")) %>%
        mutate(
          time_period = case_when(
            input$mobAppLog_timePeriod == "Daily" ~ loginDt,
            input$mobAppLog_timePeriod == "Monthly" ~ floor_date(loginDt, "month"),
            input$mobAppLog_timePeriod == "Yearly" ~ floor_date(loginDt, "year")
          )
        ) %>%
        group_by(time_period, appId) %>%
        summarize(count = n(), appNm=first(appNm), .groups = "drop") %>%
        mutate(display_time_period = time_period)


        # Ensure all time periods are represented, filling missing ones with count = 0
    complete_data <- if(input$mobAppLog_timePeriod != "Daily"){
      expand.grid(
      time_period = time_period_seq,
      appNm = unique(aggregated_data$appNm),
      stringsAsFactors = FALSE
    ) %>%
      left_join(aggregated_data, by = c("time_period", "appNm")) %>%
      mutate(count = ifelse(is.na(count), 0, count)) %>%
      mutate(display_time_period = time_period)
    }else{
      aggregated_data
    }


    complete_data <- if(input$mobAppLog_timePeriod == "Monthly"){
      complete_data %>% 
        mutate(
          display_time_period = format(time_period, "%b %Y"),
          display_time_period = factor(display_time_period, levels = unique(format(time_period, "%b %Y")))
        )
    }else{
      complete_data
    }

    
    # Fix display_time_period calculation with explicit handling of time zones
    bar_data <- if(input$mobAppLog_timePeriod == "Yearly"){
      complete_data %>%
      mutate(
        display_time_period = case_when(
          input$mobAppLog_timePeriod == "Yearly" ~ format(time_period, "%Y"),
          TRUE ~ as.character(time_period)  # For other cases, keep the original time_period
        )
      )
    }else{
      complete_data
    }


    if (length(unique(bar_data$appNm)) == 1) {
  dummy_row <- data.frame(
    time_period = min(as.character(bar_data$time_period)),  # Convert to character before finding min
    appNm = " ",                                    # New app name
    appId = "DUMMY",                                        # Dummy app ID
    count = 0,                                              # Count zero to not affect visuals
    display_time_period = min(as.character(bar_data$display_time_period))  # Convert to character
  )

  bar_data <- rbind(bar_data, dummy_row)
}
      plot_ly(
        bar_data,
        x = ~display_time_period,  
        y = ~count,        
        color = ~appNm,  # Coloring by appNm
        type = "bar",     
        orientation = "v",
        showlegend = TRUE # Force legend display
      ) %>%
        layout(
          xaxis = list(title = "Dates"),
          yaxis = list(title = "User Count"),
          barmode = 'stack',
          legend = list(title = list(text = "App Name")) # Adding legend title
        ) %>%
        plotly::config(displayModeBar = FALSE)
    }
  })

  # Data table rendering
  output$mobLogUser_table <- renderDT({
    req(mobAppData())

    # Check if 'otp' column exists
    data <- if (length(mobAppData())) {
      mobAppData() %>%
        group_by(mobNo) %>%
        summarise(
          loginCount = n(), 
          userId = first(userId),
          userNm = first(userNm),
          .groups = 'drop')
    } else {
      tibble()
    }
      
    if(length(mobAppData()))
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
      write.csv(mobAppData(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )


    # Data table rendering
  lastApiAccess <- reactiveVal(tibble())
  output$lastApiAccess_table <- renderDT({
    req(mobAppData())

    # Check if 'otp' column exists
    if (length(mobAppData())) {
      # Arrange the tibble in descending order by date and time
      data_sorted <- mobAppData() %>%
        mutate(
          lstApiAccessDt = as.POSIXct(lstApiAccessDt, format = "%Y-%m-%d %H:%M:%S"),
          datetime_combined = as.POSIXct(paste(lstApiAccessDt, lstApiAccessTm), format = "%Y-%m-%d %H:%M")
        ) %>%
        arrange(desc(datetime_combined)) %>%
        select(-datetime_combined) # Remove the intermediate column if not needed

        lastApiAccess(data_sorted)
    } else {
      lastApiAccess(tibble())
    }
      
    if(length(lastApiAccess()))
      datatable(lastApiAccess(), 
                selection = "single",
                options = list(
                  scrollX = TRUE,
                  pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
                )) 
  })
  
  # Download handler for exporting data as CSV
  output$lastApiAccess_dwnld <- downloadHandler(
    filename = function() {
      paste("lastApiAccess_dwnld_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(lastApiAccess(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )


  # Pie Chart
  # EXT Users Loging Type
  output$plot_pie_mobUserlogAppType <- renderPlotly({
    if(length(mobAppData())){
      
      data <- mobAppData() 

      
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


  mobAppUserDtlCall_badgeText <- "Fetching data, please wait..."
  mobAppUserDtlCall_badgeState <- reactiveVal(list(visible = TRUE, text = mobAppUserDtlCall_badgeText, exist=TRUE))
  mobAppUserData <- reactiveVal(tibble())

  # Render the badge dynamically based on state
  output$mobAppUserDtlCall_badge <- renderUI({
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

  # Pie Chart
  # EXT Users Loging Type
  output$plot_pie_numOfUserPerApp <- renderPlotly({
    if(length(mobAppUserData())){
      
      data <- mobAppUserData() 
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

}