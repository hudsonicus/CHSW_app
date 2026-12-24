server <- function(input, output, session) {
  
 
#  Extract data for the selected tag -------------------------------------------
# ------------------------------------------------------------------------------
  
  run_data <- reactive({
    req(input$id)
    dat <- runs_by_id[[as.character(input$id)]]
    req(!is.null(dat), nrow(dat) > 0)
    
    dat
  })
  
  
  daily_data <- reactive({
    req(input$id)
    dat <- daily_by_id[[as.character(input$id)]]
    req(!is.null(dat), nrow(dat) > 0)
    
    dat
  }) 
  
  sig_data <- reactive({
    req(input$id)
    dat <- sig_by_id[[as.character(input$id)]]
    req(!is.null(dat), nrow(dat) > 0)
    
    dat
  }) 
  
  
#  Update date range for the selected tag --------------------------------------
# ------------------------------------------------------------------------------
  
  observeEvent(daily_data(), {
    
    dat <- daily_data()
    
    min_date <- as.Date(min(dat$date, na.rm = TRUE), origin = "1970-01-01")
    max_date <- as.Date(max(dat$date, na.rm = TRUE), origin = "1970-01-01")
    
    updateDateRangeInput(
      session = session,
      inputId = "date1",
      min = min_date,
      max = max_date,
      start = min_date,
      end = max_date
    )
    
    updateDateRangeInput(
      session = session,
      inputId = "date2",
      min = min_date,
      max = max_date,
      start = min_date,
      end = max_date
    )
    
    updateDateRangeInput(
      session = session,
      inputId = "date3",
      min = min_date,
      max = max_date,
      start = NA,
      end = NA
    )
    
  }, ignoreInit = FALSE)
  
  
# Individual tracking ----------------------------------------------------------
# ------------------------------------------------------------------------------
  
  output$timemap <- renderLeaflet({
    
    dat <- daily_data()
    
      req(nrow(dat) > 0,
      input$id,
      input$date2[1],
      input$date2[2]
    )
    
    
    dat <- dat[
      dat$date >= as.Date(input$date2[1], origin = "1970-01-01") &
        dat$date <= as.Date(input$date2[2], origin = "1970-01-01"),
    ]
    
    dat <- dat[order(dat$last), ]
    
    leaflet(dat) %>%
      addProviderTiles(
        provider = "OpenTopoMap"
      ) %>%
      
      addCircleMarkers(
        lng = ~recvDeployLon,
        lat = ~recvDeployLat,
        radius = 3,
        label = ~paste0(
          recvDeployName,
          "\n",
          date
        ),
        
        labelOptions = labelOptions(
          noHide = FALSE,
          textsize = "15px"
        )
      ) %>%
      
      addPolylines(
        lng = ~recvDeployLon,
        lat = ~recvDeployLat,
        color = "red"
      ) %>%
      
      addScaleBar(
        position = c("bottomleft"),
      ) %>%
      
      addMarkers(data = roostsites, lng = ~Longitude, lat= ~Latitude, icon = custom_icon, popup = ~Municipali)
    
  })
  
  
#  Heatmap data ----------------------------------------------------------------
# ------------------------------------------------------------------------------
  
  heatmap_data <- reactive({
    
    req(
      input$id,
      input$date1[1],
      input$date1[2]
    )
    
    dat <- run_data()
    
    # Filter for the user's selected period
    dat <- dat[
      dat$date >= as.Date(input$date1[1], origin = "1970-01-01") &
        dat$date <= as.Date(input$date1[2], origin = "1970-01-01"),
    ]
    
    req(nrow(dat) > 0)
    
    # Aggregate detections by station and by antenna
    df <- dat %>%
      dplyr::group_by(
        recvDeployName,
        recvDeployID,
        bearing,
        recv_ant,
      ) %>%
      dplyr::summarise(
        #n_hits = sum(n_hits_run, na.rm = TRUE),
        #n_runs = length(unique(runID)),
        tot_time = sum(difftime),
        #ratio_hitnrun = n_hits/n_runs,
        #mean_max_sig = sum(max_sig_run*n_hits_run)/n_hits,
        .groups = "drop"
      )
    

    df <- df %>%
      dplyr::mutate(
        #rank_hits = n_hits/sum(n_hits)*100,
        rank_time = tot_time/sum(tot_time)*100,
        #rank_ratio = scale01(ratio_hitnrun),
        #rank_sig = scale01(mean_max_sig)
      )
    
    # Merge with antenna's detection range polygon
    station_geometry %>%
      dplyr::inner_join(
        df,
        by = c(
          "recvDeployName",
          "recvDeployID",
          "bearing"
        )
      )
    
  }) 
  

# Select heatmap variable ------------------------------------------------------
# ------------------------------------------------------------------------------
  
  #heatmap_values <- reactive({
    
    #dat <- heatmap_data()
    
    #req(input$color)
    
    # switch(
    #   input$color,
    #   
    #   "n_hits"   = dat$rank_hits,
    #   "tot_time"   = dat$rank_time,
    #   #"ratio_hitnrun" = dat$rank_ratio,
    #   #"mean_max_sig" = dat$rank_sig
    # )
    
  #})
  
  
# Heatmap ----------------------------------------------------------------------
#-------------------------------------------------------------------------------
  
  output$heatmap <- renderLeaflet({
    
    dat <- heatmap_data()
    #values1 <- heatmap_values()
    
    req(nrow(dat) > 0)
    
    pal <- leaflet::colorNumeric(
      palette = c("blue", "red"),
      domain = c(0, 100)
    )
    
    #dat$heat_value <- values1
    
    leaflet() %>%
      
      addProviderTiles(
        provider = "OpenTopoMap"
      ) %>%
      
      addPolygons(
        data = dat,
        color = ~pal(rank_time),
        #color = ~pal(heat_value),
        opacity = 1,
        fillOpacity = 0.5,
        weight = 0.5,
        #label = ~paste0(recv_ant, ": ", round(heat_value), "%"),
        label = ~paste0(recv_ant, ": ", round(rank_time), "%"),
        labelOptions = labelOptions(
          noHide = FALSE,
          textsize = "15px"
        )
      ) %>%
      
      addLegend(
        position = "bottomright",
        #title = " ",
        pal = pal,
        values = c(0, 100),
        opacity = 1
      )%>%
      
      addScaleBar(
        position = c("bottomleft"),
      )%>%
      
      addMarkers(data = roostsites, lng = ~Longitude, lat= ~Latitude, icon = custom_icon, popup = ~Municipali)
    
   })
  

#  Timeline --------------------------------------------------------------------
# ------------------------------------------------------------------------------
  
  
  output$timeline <- renderPlotly({

    dat <- run_data()
    req(nrow(dat) > 0)
    
    x_min <- min(dat$mid_time, na.rm = TRUE)
    x_max <- max(dat$mid_time, na.rm = TRUE)
    
    plot_ly(
      data = dat,
      x = ~mid_time,
      y = ~recv_ant,
      type = "scatter",
      mode = "markers",
      hoverinfo = "text",
      text = ~paste0(
        "Receiver: ", recv_ant,
        "<br>Time (hr): ", mid_time
      )
    ) %>%
      
      plotly::layout(
        xaxis = list(
          title = "Date-Time (UTC-4)",
          type = "date",
          tickformat = "%H:%M\n%b %d",
          tickangle = -90,
          tickmode = "auto",
          nticks = 10,
          range = c(x_min, x_max)
        ),
        
        yaxis = list(
          title = "Receiving station and antenna's orientation (°)",
          type = "category"
        ),
        
        dragmode = "zoom",
        hovermode = "closest"
      )
    
  })
  
  #  Signal data ----------------------------------------------------------------
  # ------------------------------------------------------------------------------
  
  id_sig_data <- reactive({
    
    req(input$id,
        input$date3[1],
        input$date3[2]
    )
    
    dat <- sig_data()
    
    validate(valid_dates(dat[
      as.Date(dat$time_EDT) >= as.Date(input$date3[1], origin = "1970-01-01") &
        as.Date(dat$time_EDT) <= as.Date(input$date3[2], origin = "1970-01-01"),
    ]))
    
  dat[
      as.Date(dat$time_EDT) >= as.Date(input$date3[1], origin = "1970-01-01") &
        as.Date(dat$time_EDT) <= as.Date(input$date3[2], origin = "1970-01-01"),
    ]
    
    
  })

  
  # Signal strength ------------------------------------------------------------
  #-------------------------------------------------------------------------------
  
  output$signal <- renderPlotly({
    
    dat <- id_sig_data()
    #dat <- sig_data()
    
    dat <- dat[order(dat$recv_ant, dat$time_EDT), ]
    
    req(nrow(dat) > 0)
    
    x_min <- min(dat$time_EDT, na.rm = TRUE)
    x_max <- max(dat$time_EDT, na.rm = TRUE)
    
    plot_ly(
      data = dat,
      x = ~time_EDT,
      y = ~sig,
      color = ~recv_ant,
      type = "scatter",
      mode = "lines+markers",
      hoverinfo = "text",
      text = ~paste0("Receiver's antenna: ", recv_ant,
        "<br>Time (hr): ", time_EDT
      )
    ) %>%
      #plotly::add_paths()%>%
      #plotly::add_markers()%>%
      
      plotly::layout(
        xaxis = list(
          title = "Time (UTC-4)",
          type = "date",
          tickformat = "%H:%M\n%b %d",
          tickangle = -90,
          tickmode = "auto",
          nticks = 10,
          range = c(x_min, x_max)
        ),
        
        yaxis = list(
          title = "Signal strength",
          type = "linear"
        ),
        
        dragmode = "zoom",
        hovermode = "closest"
      )
    

  })
  
}
