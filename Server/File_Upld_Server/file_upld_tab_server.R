library(shiny)
library(bs4Dash)

handle_file_upld_tab_Server <- function(input, output,session, bearer_token,App_Id, api_url,SERVER_URL, plot_colour, url_preFix){
  
  # Define a reactive value to store API response data as a tibble
  api_data <- reactiveVal(tibble())  # Initialize with an empty tibble
  
  
  fd <- reactiveVal("2024-06-02")
  td <- reactiveVal("2024-10-02")
  
  # Observe changes in the input and update reactiveVal
  observeEvent(input$fl_from_date, {
    fd(input$fl_from_date)
  })
  observeEvent(input$fl_to_date, {
    td(input$fl_to_date)
  })
  
  # Observe the fetch_data button click and make API call
  observeEvent(input$fl_fetch_data, {
    # Disable the button and update text to "Fetching"
    api_data(tibble())
    shinyjs::disable("fl_fetch_data")
    updateActionButton(session, "fl_fetch_data", label = "Fetching...")
    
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
        apiId = "SUA00768",
        criteria = list(
          fmDt = from_date_iso,
          toDt = to_date_iso
        )
      )
      
      # Make the POST request with Bearer token
      response <- POST(
        paste0(server_url , "/SUF00174/getDbFileUpldDtl"),
        body = toJSON(api_body, auto_unbox = TRUE),
        encode = "json",
        add_headers(Authorization = paste("Bearer", token)), 
        content_type_json()
      )
      
      # Process the response
      if (status_code(response) == 200) {
        data <- content(response, "parsed", simplifyVector = TRUE)
        if (!is.null(data$content$qryRsltSet)) {
          qry_data <- data$content$qryRsltSet
          qry_tibble <- as_tibble(qry_data)
          api_data(qry_tibble)  # Update reactive value within main reactive context
        } else {
          print("No data found in qryRsltSet | FILE_SERVER")
        }
      } else {
        print("Failed to fetch data | FILE_SERVER")
      }
      
      # Re-enable the button and reset the text within the main session context
      session$onFlushed(function() {
        shinyjs::enable("fl_fetch_data")
        updateActionButton(session, "fl_fetch_data", label = "Fetch Data")
      })
    }, 0)  # Set delay to 0 for immediate async execution
  })
  
  
  
  
  
  
  
  # Render infoBox for total OTPs
  output$totalNumFlUp <- renderInfoBox({
    req(api_data())
    
    # Check if 'otp' column exists
    file_count <- if ("flUpldLogNo" %in% names(api_data())) {
      length(api_data()$flUpldLogNo)
    } else {
      0  # Default to 0 if column is missing
    }
    
    infoBox(
      value = file_count,
      title = "Total File Upload",
      icon = icon("file-alt", class = "far fa-file-alt"),
      color = "primary"
    )
  })
  
  # Render infoBox for valid OTPs
  output$totalFlSz <- renderInfoBox({
    req(api_data())
    
    # Check if 'otp' column exists
    file_size <- if ("fileSz" %in% names(api_data())) {
      round(
        sum(api_data()$fileSz)/1024, 
        2
      )
    } else {
      0  # Default to 0 if column is missing
    }
    
    infoBox(
      value = file_size,
      title = "Total File Size (GB)",
      #icon = icon("spinner", class = "fa-spin fa-lg"),
      icon = icon("server", class = "fas fa-server"),
      color = "primary"
    )
  })
  

  
  
  
  
  
  # Data table rendering
  output$FL_TABLE <- renderDT({
    req(api_data())
    
    if(length(api_data()))
      datatable(api_data(), 
                options = list(
                  scrollX = TRUE,
                  pageLength = 5,  # Default number of rows
                  lengthMenu = c(5, 10, 25, 50)  # Options for number of rows to display
                )) %>%
      formatDate("logDt", method = "toLocaleDateString", params = list("en-GB"))
  })
  
  # Observe the row click and navigate to the link
  observeEvent(input$FL_TABLE_rows_selected, {
    selected_row <- input$FL_TABLE_rows_selected
    if (length(selected_row) > 0) {
      # Open the URL in a new tab
      filePath <- api_data()$filePath[selected_row]
      fileId <- api_data()$fileId[selected_row]
      extension <- sub(".*\\.", ".", api_data()$fileNm[selected_row])
      url <- paste0(url_preFix(), filePath, fileId, extension )
      # print(url)
      shinyjs::runjs(sprintf("window.open('%s', '_blank')", url))
    }
  })
  
  # Download handler for exporting data as CSV
  output$fl_download_csv <- downloadHandler(
    filename = function() {
      paste("fileUpload_data_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(api_data(), file, row.names = FALSE) # Ensure `data` is a data.frame
    },
    contentType = "text/csv"
  )
  
  
  
  
  # Pie Chart
  # 
  output$plot_pie_per_mod <- renderPlotly({
    # Data wrangling
    #replacing formId with appId if formId is NA
    if(length(api_data())){
      api_data() %>% 
        group_by(modId) %>%
        summarise(
          count = n_distinct(flUpldLogNo), 
          Mod_Name = first(modNm),
          .groups = 'drop') %>%  # Drop extra grouping
        arrange(desc(count)) %>% 
        mutate(modId = factor(modId, levels = rev(.$modId))) %>% 
        plot_ly(
          labels = ~Mod_Name,   # Correctly map the labels
          values = ~count, # Map the values to be used in the pie chart
          type = "pie",
          text = ~modId,   # Additional text for tooltip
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
  
  
  #Bar Graph
  #Number of otp by type
  output$plot_bar_per_typ <- renderPlotly({
    if(length(api_data())){
      
      api_data() %>% 
        group_by(fileTyp) %>% 
        summarise(Quantity = n_distinct(flUpldLogNo), fileTypTxt= first(fileTypTxt)) %>% 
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
  
  # Bar Graph
  # otp per day by source
  output$plot_bar_mod_per_source <- renderPlotly({
    if(length(api_data())){
      data <- api_data() %>%
        mutate(
          formId = ifelse(is.na(formId), appId, formId),
          formId = ifelse(is.na(formId), "TESTING", formId)
        ) %>%
        filter(formId != "")
      
      aggregated_data <- data %>%
        group_by(modId, formId) %>%
        summarise(count = n_distinct(flUpldLogNo), modNm= first(modNm), formNm=(first(formNm)), .groups = 'drop')

      plot_ly(
        aggregated_data,
        x = ~count,   # Use time_period for the x-axis
        y = ~modNm,         # Number of OTPs per time period
        color = ~formNm,   # Color based on formId
        type = "bar",        # Use bar type for bar chart
        orientation = "h"
      ) %>%
        layout(
          xaxis = list(title = "Module"),
          yaxis = list(title = "No. of Uploads"),
          barmode = 'stack'   # Optional: 'stack' if you want stacked bars, remove for grouped bars
        ) %>%
        plotly::config(displayModeBar = FALSE)
    }
    
   
  })
  
  
}