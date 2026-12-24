# user interface

source("prepare_data.R")

ui <- fluidPage(
  
  theme = bs_theme(bg = "#194313", fg = "rgb(202, 239, 193)", 
                                   font_scale = NULL, `enable-shadows` = TRUE, preset = "yeti"),
  
  titlePanel(
    title = tagList(
      h1("Breeding habitat of Chimney Swift in Québec"),
      h2("Shiny application to guide ground telemetry"),
      h5("Bégin-Marchand, C. Environment and Climate Change Canada, 2022. Last update: December 2026.")
      ),
    
    windowTitle = "ECQC - Motus project #195"
    ),
  card(layout_columns(
    col_widths = c(2,8),
    card(shiny::tags$img(src = "MARAsketch-2.jpg", 
                    alt = " test 1",
                    height = "170_px", width = "125_px", style = "margin-right"),
    shiny::tags$small("©William Henry Carr",
    shiny::tags$br("Public domain, via Wikimedia Commons"))),
    card(shiny::tags$h4("Select your swift:"),
             selectInput(inputId = "id", "Motus Tag ID",
                         choices = tags))),
    height="320px"
    
    ),
    card(
      layout_columns(
        card(
          card_header(shiny::tags$h4("Tracking detections within the Motus array")),
          shiny::tags$h6("Select the date range to analyze a specific period."),
          shiny::tags$h6("Click on the chimney icon to view roost site name."),
          dateRangeInput(inputId="date2", 
                           label="Detection date", 
                           min=min(date_ranges[[1]]),
                           max=max(date_ranges[[1]]),
                           start = min(date_ranges[[1]]),
                           end = min(date_ranges[[1]])),
          leafletOutput("timemap", height = 500),
          shiny::tags$h6("Hover the mouse to view Motus station name and last detection date at this station.")),
        card(
          card_header(shiny::tags$h4("Proportion (%) of time spent within each antenna's detection range of the local array")),
          shiny::tags$h6("Select the date range to analyze a specific period."),
          layout_columns(
            dateRangeInput(inputId="date1", 
                           label="Detection date", 
                           min=min(date_ranges[[1]]),
                           max=max(date_ranges[[1]]),
                           start = min(date_ranges[[1]]),
                           end = min(date_ranges[[1]])),
            # radioButtons(inputId = "color",
            #              label = "Select variable",
            #              choices = choices1,
            #              inline = TRUE)
            ),
          leafletOutput("heatmap", height = 500),
          shiny::tags$hr("rank = % Time spent in each antenna's range for the selected period, from blue to red"),
          shiny::tags$br("Estimated antenna's range = ~500 m for omnidirectional, ~ 5 km for Yagi 3-elements and ~ 15 km for Yagi 9-elements"),
          shiny::tags$br("WARNING: Conic buffers have been created to facilitate visualization of detection pattern. 
                         The actual detection range may differ due to landscape features or environmental conditions.")
           )
        ),
      card(
        card_header(shiny::tags$h4("Detections by receiving stations and antenna's orientation (Eastern Dayligth Time / UTC-4)")),
              # radioButtons(inputId = "var", "Select variable",
        #              choices = choices2,
        #              inline = T),
        plotly::plotlyOutput("timeline", height = 700)
        ),
      card(
        card_header(shiny::tags$h4("Signal strength's detection pattern (Eastern Dayligth Time / UTC-4)")),
        dateRangeInput(inputId="date3", 
                       label="Detection date", 
                       min=min(date_ranges[[1]]),
                       max=max(date_ranges[[1]]),
                       start = NA,
                       end = NA
                       ),
        plotly::plotlyOutput("signal", height = 700)
      )
      )
  )

