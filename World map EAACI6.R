# World Pollen Map of Pollen calendars
# App by Jose Oteros at UCO
# Interactive map - EAACI task force
# Project members: Thanos Damialis, María Plaza, Carmen Galán, Stephanie Gilles, Jose Oteros, Ozlem Thanasis
# Interactive map development and administration: Jose Oteros (jose.oteros@uco.es)

updated <- "01-05-2026"

library("dplyr")
library("shinythemes")
library("leaflet")
library("shiny")
library("htmltools")
library("shinycssloaders")
library("shinyjs")
library("DT") 
library(stringr)
library(sf)
library(ggplot2)     
library(tidyr)       
library(googledrive)
library(googlesheets4)
library(cellranger)
library(rlang)
library("rnaturalearthdata")

world_sf <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")


ui <- fluidPage(
  useShinyjs(), 
  titlePanel("POLLEN CALENDARS OF THE WORLD"),
  tags$style(HTML("
    .tabbable > .nav > li > a                  {background-color: lightblue;  color:black}
                  .tabbable > .nav > li > a[data-value='t1'] {background-color: red;   color:white}
                  .tabbable > .nav > li > a[data-value='t2'] {background-color: blue;  color:white}
                  .tabbable > .nav > li > a[data-value='t3'] {background-color: blue; color:white}
                  .tabbable > .nav > li[class=active]    > a {background-color: grey; color:white}
                  ")),
    tabsetPanel(
    type = "pills",
      tabPanel(
      "Pollen Calendar",
      theme = shinytheme("readable"),
      tags$style(type = "text/css", "html, body {width:100%;height:100%}"),
      absolutePanel(
        id = "controls2",
        class = "panel panel-default",
        draggable = TRUE,
        top = 130,
        left = "auto",
        right = 35,
        bottom = "auto",
        width = 330,
        height = "auto",
        style = "opacity: 0.85 ; z-index: 10",
        h3("Filter options"),
        checkboxInput("show_communities2", h4("Hide/Show"), T),
        conditionalPanel(
          "input.show_communities2 == true",
          selectInput(
            "search2",
            "Search station:",
            choices = character(0),
            multiple = FALSE,
            width = "100%",
            selected=NULL
          )
        )
      ),
      
      column(
        12,
        tags$br(),
        leafletOutput("Map2", width = "100%", height = "750px") %>% withSpinner(color="darkblue")
      )
    ),

    tabPanel(
      "Statistics",
      sidebarLayout(
        sidebarPanel(
          selectInput(
            inputId  = "station_select",
            label    = "Station:",
            choices  = character(0),  
            selected = NULL
          ),
          selectInput(
            inputId  = "type_select",
            label    = "Pollen type:",
            choices  = "All",          
            selected = "All"
          ),
          tags$hr(),
          plotOutput("small_annual_boxplot",   height = "180px"),
          tags$hr(),
          plotOutput("small_phenology_boxplot", height = "180px")
        ),
        mainPanel(
          tags$hr(),
          leaflet::leafletOutput(
            "statsMap",
            height = "150px",                
            width  = "100%"
          ),
          tags$hr(),
          DT::dataTableOutput("stats_table"),
          tags$hr(),   
          plotOutput("annual_boxplot", height = "250px"),
          tags$hr(),   
          plotOutput("phenology_plot", height = "300px")
        )
        )
    ),

    tabPanel(
      "Sensitization Map",
      div(
        style = "
    background: linear-gradient(90deg, #fff200, #ffb300);
    color: #000000;
    border: 5px dashed #d50000;
    border-radius: 14px;
    padding: 26px;
    margin: 15px 0 30px 0;
    font-size: 30px;
    font-weight: 900;
    text-align: center;
    line-height: 1.35;
    box-shadow: 0 5px 16px rgba(0,0,0,0.30);
  ",
        HTML(
          "⚠️ Section under construction!<br>
    This section is intended to preview the expected results.
    The sensitization database is currently under revision and will be updated as soon as the research is completed."
        )
      ),
      
      fluidPage(
        
        # FILTRO ARRIBA (minimalista)
        
        fluidRow(
          column(
            3,
            selectInput(
              "taxon_select",
              "Pollen type:",
              choices = NULL
            )
          ),
          
          column(
            9,
            tags$p(
              style = "font-size: 12px; color: grey; margin-top: 25px;",
              
              "These maps show preliminary sensitization data generated within the EAACI Task Force initiative. ",
              "Only studies based on skin prick tests (SPT) with robust sample sizes (n ≥ 100), recent studies (after 2000) and major pollen taxa are included. ",
              "The dataset is currently under continuous development to improve spatial resolution, temporal coverage, and data quality. ",
              "These results are provided exclusively for general informational purposes and must not be used for scientific publications without prior validation. ",
              "For a more detailed understanding of the database please follow the updates of the EAACI Task Force AeroBiology."
            )
          )
        )
        ,
        
        # MAPA GRANDE
        fluidRow(
          column(
            12,
            plotOutput("sens_map", height = "750px")
          )
        ),
        
        tags$br(),
        
        # CAPTION
        fluidRow(
          column(
            12,
            tags$p(
              style = "font-size: 12px; color: grey;"
              
            )
          )
        )
        
      )
    ),

    tabPanel(
      "Contribute",
      theme = shinytheme("readable"),
      sidebarLayout(
        sidebarPanel(
          fileInput("up_png",   "PNG calendar", accept = ".png"),
          textInput( "up_station", "Station / City"),
          numericInput("up_lat",  "Latitude  (-90 …  90)",  value = NA, min = -90,  max =  90, step = 0.0001),
          numericInput("up_lon",  "Longitude (-180 … 180)", value = NA, min = -180, max = 180, step = 0.0001),
          
          textInput("up_email", "Contact e-mail (optional)"),           ## ⇦ NUEVO
          fileInput("up_stats", "Stats CSV from calculate.ps (optional)",
                    accept = c(".csv")),                                ## ⇦ NUEVO
          
          textAreaInput("up_ack", "Acknowledgements / Notes / Relevant information", rows = 2),
          actionButton("submit_cal", "Submit", class = "btn-primary")
        ),
        mainPanel(
          h4("Instructions"),
          p("Upload your PNG pollen calendar, fill in the coordinates of the city ",
            "and press “Submit”.  The new station will appear on the map (blue ",
            "marker) once the upload is completed."),
          fluidPage(
            # Introductory header and paragraph
            tags$h3("How to Contribute New Data"),
            tags$p("Below you will find detailed instructions and recommendations for uploading your pollen calendars and relevant metadata in a consistent format."),
            
            tags$br(),
            
            # 1) Generating your pollen calendar with the external app
            tags$h4("1. Generate Your Pollen Calendar with the AeRobiology Web Tool"),
            tags$p(
              "To easily obtain an annual pollen calendar, you can use the ",
              tags$a(
                href = "https://aerobiologyeaaci.shinyapps.io/pollen_calculator/",
                "AeRobiology Web Tool",
                target = "_blank"
              ),
              " application, which is built on the R package ",
              tags$em("AeRobiology"),
              ". This tool allows you to calculate pollen concentration curves throughout the year quickly and accurately."
            ),
            tags$p(
              "All arguments of the internal function ",
              tags$code("pollen_calendar()"),
              " are fully customizable so you can adjust them to the specific characteristics of your pollen station. However, to ensure consistency in the map’s data, we recommend using the ",
              tags$strong("heatplot"),
              " method by default. This guarantees that all calendar plots will have a uniform appearance and be easily comparable across different stations. Howerver, you are free to upload your own pollen calendar."
            ),
            
            tags$br(),
            
            # 2) Defining your pollen season calculation method
            tags$h4("2. Calculating the statistics"),
            tags$p(
              "The calculation of the statistics are not mandatory, you might decide not to upload those data. If you want to share those data, the pollen season definition (i.e., determining the start, peak, and end dates for each pollen type) should be made by the expert familiar with the local context. In our application, we suggest using the ",
              tags$strong("grains"),
              " method with the default options provided by the ",
              tags$em("AeRobiology"),
              " package. However, you may adjust the parameters (e.g., percentage, smoothing window, clinical) to best fit your station’s specific conditions.",
              tags$strong("The .csv exported from the package AeRobiology pollen_season() function is used by the applicaion, the same format as the AeRobiology Web Tool.")
            ),
            
            tags$br(),
            
            # 3) “Acknowledgements / Notes” field
            tags$h4("3. “Acknowledgements / Notes” Field"),
            tags$p(
              "In the upload form, you will find a text area labeled ",
              tags$strong("Acknowledgements / Notes"),
              ". Please use this field to include any relevant information, such as:",
              tags$ul(
                tags$li("Acknowledgments to individuals or organizations who provided the data."),
                tags$li("Details about the aerobiological sampling method (trap type, sampling frequency, etc.)."),
                tags$li("Any additional metadata you consider important (e.g., station altitude, urban/rural context, surrounding vegetation).")
              )
            ),
            
            tags$br(),
            
            # 4) Publishing and managing your data
            tags$h4("4. Publishing and Managing Your Data"),
            tags$p(
              "Once you upload the CSV file for your station (using the exact station name as listed in the “Calendars” sheet), your data will be published immediately and become publicly visible on the map. Only the application administrator can delete records. If you need to correct or update any information, simply upload a new CSV file with the same station name, and the previous data will be overwritten with the updated version."
            ),
            
            tags$br(),
            
            # 5) Recommended steps for a consistent contribution
            tags$h4("5. Recommended Steps for a Consistent Contribution"),
            tags$ol(
              tags$li(
                "Use the ",
                tags$a(
                  href = "https://aerobiologyeaaci.shinyapps.io/pollen_calculator/",
                  "AeRobiology Web Tool",
                  target = "_blank"
                ),
                " to calculate your pollen calendar, selecting the ",
                tags$strong("heatplot"),
                " method.", tags$strong("But you are free to upload you own personaliced pollen calendar from your location.")
              ),
              tags$li(
                "We recommend the ",
                tags$strong("grains"),
                " method in ",
                tags$em("AeRobiology"),
                ", but you may adjust parameters as needed."
              ),
              tags$li(
                "Export your .CSV using the same aplication."
              ),
              tags$li(
                "Fill in the ",
                tags$strong("Acknowledgements / Notes"),
                " field with any relevant details (data source acknowledgments, sampling metadata, etc.)."
              ),
              tags$li(
                "Upload the CSV in the “Contribute” section. Remember that only the administrator can delete entries. If you need to modify the data, upload a calendar, a CSV and relevant information with the same station name to overwrite the existing record."
              )
            ),
            
            tags$br(),
            
            # 6) Additional help and support
            tags$h4("6. Additional Help"),
            tags$p(
              "If you have any questions or encounter issues while uploading data, please contact our support team by emailing ",
              tags$a(href = "mailto:jose.oteros@uco.es", "jose.oteros@uco.es")
            )
            # — END OF HELP PAGE CONTENT —
          )
        )
      )
    ),

    
    tabPanel(
      "About",
      titlePanel ("About the World Pollen Calendars Map"),
      
      # Descripción general y contribuyentes
      h3("Overview"),
      p("The World Pollen Map is an innovative interactive tool developed as part of the EAACI Task Force initiative. This application visualizes phenological pollen calendars from various global locations, offering insights into pollen distribution patterns."),
      
      h4("Task Force Team"),
      p("The project is spearheaded by a dedicated team of experts in aerobiology, including Thanos Damialis, María Plaza, Carmen Galán, Stefanie Gilles, Celia Antúnes, Roberto Albertini, Ozlem Goksel, Thanasis Charalampopoulos, Janet Davies and Jose Oteros"),
      img(src = "eaaci.png", height = 250),
      tags$br(),
      tags$hr(style = "border-color: lightblue;"),

      h3("Methodology"),
      h4("Pollen Calendar Generation"),
      p(
        "We suggest to use the ",
        tags$em("AeRobiology"),
        " R package (Rojo, Picornell & Oteros, 2019) to compute and visualize pollen calendars.",
        
        "By default, the ",
        tags$code("heatplot"),
        " method is applied. "
      ),
      p(
        "Contributors may adjust all ",
        tags$code("pollen_calendar()"),
        " arguments—such as date range, smoothing window, and threshold values—to match local station conditions, but we recommend retaining the default heatplot settings for map homogeneity."
      ),
      h4("Seasonal Metrics"),
      p(
        "The .csv with key pollen seson statistics as Start, peak, and end dates of each pollen season is optional We suggest to use the ",
        tags$code("AeRobiology::pollen_season()"),
        " function (default: “grains” method with a 5‐grain threshold and 3‐day smoothing). Adjust these parameters if needed."
      ),
      tags$p(
        "To easily obtain those files, you can use the ",
        tags$a(
          href = "https://aerobiologyeaaci.shinyapps.io/pollen_calculator/",
          "AeRobiology Web Tool",
          target = "_blank"
        ),
        " application, which is built on the R package ",
        tags$em("AeRobiology")),
      tags$br(),
      
      h4("Reference"),
      h6("Rojo, J., Picornell, A., & Oteros, J. (2019). AeRobiology: the computational tool for biological data in the air. Methods in Ecology and Evolution, 10(8), 1371–1376."),
      # AeRobiology logo (replace with actual image filename in www/ folder)
      img(src = "aero.jpg", height = 60),
      
      tags$br(),
      img(src = "autoaero.PNG", class = "about-smalllogo", height = 40),
      img(src = "next_generation.jpg", class = "about-smalllogo", height = 40),
      p("AeRobiology Web Tool was partially developed with support from the project ", 
        strong("AUTOAERO (TED2021-130084B-I00)"), ", funded by the Spanish Ministry (MICINN) and the European Union (Next Generation EU)."),

      tags$br(),
      h3("CAUTION — Informational Use Only"),
      p(
        "All calendars, statistics, and geolocations are uploaded directly ",
        "by external contributors and have not undergone a formal scientific ",
        "validation. Data are provided solely for general information; they ",
        "must not be used for clinical, regulatory, or publication purposes ",
        "without independent verification. Submitters are fully responsible ",
        "for the quality and provenance of their uploads. Administrator ",
        "checks may be partial or fail when the contributor is unknown."
      ),
      
      tags$hr(style = "border-color: lightblue;")
      
    )
    
  )
)


server <- function(input, output, session) {
  
  ## --- AUTH con OAuth de usuario (token cacheado) ---
  options(gargle_oauth_cache = ".secrets")
  
  googledrive::drive_auth(
    cache = ".secrets",
    email = "aerobiology.eaaci@gmail.com"
  )
  googlesheets4::gs4_auth(token = googledrive::drive_token())
  
  message("Autenticado como: ",
          tryCatch(googledrive::drive_user()$emailAddress, error = function(e) NA))
  
  # --- IDs (como strings) ---
  folder_id <- "1Fqf72ZSUiiT9nfXTY4_PzjLYDpyiS2VZ"  # tu carpeta destino en Mi unidad
  sheet_id  <- "1rjXsA2EW0HibJOYkPUsh8DN6T9YLGcrQlTNExDZUbeY"
  
  base_calendars <- tryCatch(
    read_sheet(sheet_id, sheet = "calendars") %>% 
      mutate(
        Latitude  = as.numeric(str_replace_all(Latitude,  ",", ".")),
        Longitude = as.numeric(str_replace_all(Longitude, ",",  ".")),
        swap      = abs(Latitude)  > 90 | abs(Longitude) > 180,
        tmp       = ifelse(swap, Latitude, Latitude),   # placeholder
        Latitude  = ifelse(swap, Longitude, Latitude),
        Longitude = ifelse(swap, tmp,       Longitude)
      ) %>% select(-swap, -tmp)
    ,
    error = function(e) data.frame()
  )
  
  
  # =========================
  # DATOS SENSITIZATION
  # =========================
  sens_data <- reactive({
    
    df <- read.csv2("Data/df_clean_final.csv")
    
    df$year <- as.numeric(df$year)
    df$sens_rate <- as.numeric(df$sens_rate)
    
    df
  })
  
  observe({
    
    df <- sens_data()
    
    updateSelectInput(
      session,
      "taxon_select",
      choices = sort(unique(df$reference_taxon)),
      selected = "Poaceae"
    )
  })
  
  sens_summary <- reactive({
    
    df <- sens_data()
    
    df %>%
      filter(reference_taxon == input$taxon_select) %>%
      group_by(country_std) %>%
      summarise(
        value = mean(sens_rate, na.rm = TRUE),
        .groups = "drop"
      )
  })
  
  output$sens_map <- renderPlot({
    
    req(input$taxon_select)
    
    # mapa base SOLO una vez (rápido)
    world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf") %>%
      dplyr::filter(name != "Antarctica")
    
    # datos filtrados
    df <- sens_data() %>%
      dplyr::filter(reference_taxon == input$taxon_select) %>%
      dplyr::group_by(country_std) %>%
      dplyr::summarise(
        value = mean(sens_rate, na.rm = TRUE),
        .groups = "drop"
      )
    
    # join mapa + datos
    map_data <- world %>%
      dplyr::left_join(df, by = c("name" = "country_std"))
    
    # PLOT
    ggplot(map_data) +
      
      geom_sf(aes(fill = value),
              color = "grey40",
              linewidth = 0.1) +
      
      scale_fill_gradient(
        low = "white",
        high = "#7f0000",
        limits = c(0, 1),
        na.value = "grey85",
        name = "Sensitization rate"
      ) +
      
      coord_sf(expand = FALSE, clip = "on", datum = NA)+
    
      theme_void() +
      
      theme(
        aspect.ratio = 0.5,
        legend.position = "right",
        plot.margin = margin(0, 0, 0, 0),
        panel.spacing = unit(0, "lines")
      )
  })
  
  base_stats <- tryCatch(
    googlesheets4::read_sheet(sheet_id, sheet = "stats") %>%
      dplyr::rename(Pollen = type), 
    error = function(e) {
      showNotification(
        paste("❌ No se pudo leer la hoja 'stats':", e$message),
        type = "error", duration = NULL
      )
      data.frame()
    }
  )
  
  
  rv <- reactiveValues(
    calendars = base_calendars,   
    stats     = base_stats       
  )
  


  filtered_cal <- reactive({
    req(rv$calendars)
    
    rv$calendars %>%
      dplyr::mutate(
        FILE_ID = stringr::str_extract(PNG_URL, "(?<=id=)[A-Za-z0-9_-]+"),
        IMG_URL  = paste0("https://lh3.googleusercontent.com/d/", FILE_ID),
        POPUP = purrr::pmap_chr(
          list(Station, IMG_URL, Ack),
          function(sta, url, ack) {
            htmltools::tags$div(
              style = "width:200px; padding:4px; text-align:center;",
              htmltools::tags$strong(sta), htmltools::tags$br(),
              htmltools::tags$img(src = url, style = "width:180px; height:auto;"),
              htmltools::tags$br(),
              if (!is.na(ack) && nzchar(ack)) htmltools::tags$div(
                style = "margin-top:4px; font-size:0.8em; color:#555;",
                ack
              ) else NULL,
              if (!is.na(ack) && nzchar(ack)) htmltools::tags$br() else NULL,
              htmltools::tags$button(
                "Open",
                style   = "margin-top:4px; padding:2px 8px; font-size:0.8em;",
                onclick = sprintf(
                  "Shiny.setInputValue('bigImg','%s',{priority:'event'})",
                  url
                )
              )
            ) |> as.character()
          }
        )
      )
  })
  
  selected_cal <- reactive({
    req(rv$calendars)   # espera a que esté listo
    if (is.null(input$search2) || input$search2 == "") {
      return(NULL)
    }
    dplyr::filter(rv$calendars, Station == input$search2)
  })
  
  observe({
    if (nrow(rv$calendars) == 0) {
      return(NULL)
    }
    
    proxy <- leafletProxy("Map2", session)

    proxy %>%
      clearGroup("stations") %>%
      addCircleMarkers(
        data         = filtered_cal(),
        lng          = ~Longitude,
        lat          = ~Latitude,
        popup        = ~POPUP,
        group        = "stations",
        popupOptions = popupOptions(maxWidth = 220)
      )

    sel <- selected_cal()
    if (is.null(sel)) {

      proxy %>% fitBounds(
        lng1 = min(rv$calendars$Longitude),
        lat1 = min(rv$calendars$Latitude),
        lng2 = max(rv$calendars$Longitude),
        lat2 = max(rv$calendars$Latitude)
      )
    } else {

      proxy %>% setView(
        lng  = sel$Longitude,
        lat  = sel$Latitude,
        zoom = 10
      )
    }
  })
  
  
      
  observe({
    req(nrow(rv$calendars) > 0)
    updateSelectInput(session, "search2",
                      choices  = rv$calendars$Station,
                      selected = "")     
  })
  

  output$Map2 <- renderLeaflet({
    
    base_map <- leaflet() %>%
      addProviderTiles(
        providers$CartoDB.Positron,
        options = providerTileOptions(noWrap = TRUE)
      ) %>%
      setView(lng = -3.70379, lat = 40.41678, zoom = 4)   
    
    

    
    base_map  
  })
  
  filtered_stats <- reactive({
    df <- rv$stats
    
    if (!is.null(input$station_select) && input$station_select != "") {
      df <- df[df$Station == input$station_select, ]
    }

    if (!is.null(input$type_select) &&
        input$type_select != "" &&
        input$type_select != "All") {
      df <- df[df$Pollen == input$type_select, ]
    }
    df
  })
  
  observe({
    req(nrow(rv$stats) > 0)  
    
    stations <- sort(unique(rv$stats$Station))
    
    pollen_types <- sort(unique(rv$stats$Pollen))
    
    updateSelectInput(
      session, "station_select",
      choices  = stations,
      selected = if (isTruthy(input$station_select) &&
                     input$station_select %in% stations)
        input$station_select
      else
        NULL
    )
    
    updateSelectInput(
      session, "type_select",
      choices  = c("All", pollen_types),
      selected = if (isTruthy(input$type_select) &&
                     input$type_select %in% pollen_types)
        input$type_select
      else
        "All"
    )
  })
  
  output$stats_table <- DT::renderDataTable({
    df <- filtered_stats()
    req(nrow(df) > 0)
    
    df <- df %>%
      dplyr::mutate(across(where(is.list),
                           ~ vapply(.x, function(z) paste(unlist(z), collapse = ", "),
                                    character(1))))
    
    DT::datatable(
      df,
      rownames = FALSE,
      filter   = "top",
      options  = list(pageLength = 10, scrollX = TRUE)
    )
  })
  
  output$statsMap <- leaflet::renderLeaflet({
    req(input$station_select, nrow(rv$calendars) > 0)
    
    sel <- rv$calendars %>% 
      filter(stringr::str_squish(tolower(Station)) ==
               stringr::str_squish(tolower(input$station_select)))
    
    if (nrow(sel) != 1 || anyNA(sel$Longitude) || anyNA(sel$Latitude)) {
      return(
        leaflet() %>%
          addProviderTiles(providers$CartoDB.Positron,
                           options = providerTileOptions(noWrap = TRUE)) %>%
          setView(lng = 0, lat = 20, zoom = 2)
      )
    }
    
    leaflet() %>%
      addProviderTiles(providers$CartoDB.Positron,
                       options = providerTileOptions(noWrap = TRUE)) %>%
      setView(lng = sel$Longitude, lat = sel$Latitude, zoom = 7) %>%
      addMarkers(lng = sel$Longitude,
                 lat = sel$Latitude,
                 popup = sel$Station,
                 label = sel$Station)
  })
  
  
  observe({
    req(input$station_select, nrow(rv$calendars) > 0)
    
    sel <- rv$calendars %>% 
      filter(str_squish(tolower(Station)) ==
               str_squish(tolower(input$station_select)))
    
    proxy <- leafletProxy("statsMap", session) %>% clearMarkers()
    
    if (nrow(sel) == 1 &&
        !is.na(sel$Longitude) && !is.na(sel$Latitude)) {
      
      proxy %>% setView(lng = sel$Longitude,
                        lat = sel$Latitude,
                        zoom = 7) %>%         # 1º centramos
        addCircleMarkers(lng   = sel$Longitude,  # 2º dibujamos
                         lat   = sel$Latitude,
                         radius = 6,
                         layerId = "stationPt",  # ← IMPORTANTE
                         fillColor = "red",
                         fillOpacity = 0.9,
                         stroke = FALSE)
    } else {
      showNotification("Coordinates not found for the selected station.",
                       type = "warning", duration = 5)
    }
  })
  
 
  output$annual_boxplot <- renderPlot({
    df <- filtered_stats()
    req(nrow(df) > 0)
    
    df_totals <- df %>%
      dplyr::group_by(seasons) %>%
      dplyr::summarise(
        total = sum(
          dplyr::coalesce(   # tratar posibles NULL como 0
            as.numeric(unlist(sm.ps)),
            0
          ),
          na.rm = TRUE
        )
      ) %>%
      dplyr::ungroup()
    
    # Dibujar un gráfico de barras (bar chart) de esos totales anuales
    ggplot2::ggplot(df_totals, ggplot2::aes(x = seasons, y = total)) +
      ggplot2::geom_col(fill = "steelblue") +
      ggplot2::labs(
        x     = "Season",
        y     = "Seasonal Pollen Integral"
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
        plot.title  = ggplot2::element_text(size = 14, face = "bold")
      )
  })
    
  output$phenology_plot <- renderPlot({
    df <- filtered_stats()
    req(nrow(df) > 0)
    
    df_long <- df %>%
      dplyr::select(seasons, st.jd, pk.jd, en.jd) %>%
      tidyr::pivot_longer(
        cols       = c(st.jd, pk.jd, en.jd),
        names_to   = "phase",
        values_to  = "doy"
      ) %>%
      dplyr::mutate(
        # Renombrar las fases para leyenda más clara
        phase = dplyr::case_when(
          phase == "st.jd" ~ "Start",
          phase == "pk.jd" ~ "Peak",
          phase == "en.jd" ~ "End",
          TRUE             ~ phase
        ),
        seasons = factor(seasons, levels = sort(unique(seasons)))
      )
    
    ggplot2::ggplot(df_long, ggplot2::aes(x = doy, y = seasons, color = phase)) +
      ggplot2::geom_point(size = 2) +
      ggplot2::labs(
        x     = "Day of the Year (DOY)",
        y     = "Season",
        color = "PhenoPhase",
        title = "PhenoPhase: Start, Peak and End"
      ) +
      ggplot2::scale_color_manual(
        values = c("Start" = "steelblue", "Peak" = "firebrick", "End" = "darkgreen")
      ) +
      ggplot2::theme_minimal()
  })
  
  output$small_annual_boxplot <- renderPlot({
    df <- filtered_stats()
    req(nrow(df) > 0)
    
    df_totals <- df %>%
      dplyr::group_by(seasons) %>%
      dplyr::summarise(
        total = sum(
          dplyr::coalesce(
            as.numeric(unlist(sm.ps)),
            0
          ),
          na.rm = TRUE
        )
      ) %>%
      dplyr::ungroup()
    
    # If there’s only one season or no variation, boxplot will display a single line
    ggplot2::ggplot(df_totals, ggplot2::aes(x = seasons, y = total)) +
      ggplot2::geom_boxplot(fill = "steelblue") +
      ggplot2::labs(
        x     = "Season",
        y     = "Total Annual Pollen",
        title = "Annual Sum of Pollen by Season"
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 8),
        plot.title  = ggplot2::element_text(size = 11, face = "bold"),
        axis.title = ggplot2::element_text(size = 9)
      )
  }, height = 180)  # forces the rendered PNG to match the 180px in UI
  
  output$small_phenology_boxplot <- renderPlot({
    df <- filtered_stats()
    req(nrow(df) > 0)
    
    df_long <- df %>%
      dplyr::select(seasons, st.jd, pk.jd, en.jd) %>%
      tidyr::pivot_longer(
        cols      = c(st.jd, pk.jd, en.jd),
        names_to  = "phase",
        values_to = "doy"
      ) %>%
      dplyr::mutate(
        phase = dplyr::case_when(
          phase == "st.jd" ~ "Start",
          phase == "pk.jd" ~ "Peak",
          phase == "en.jd" ~ "End",
          TRUE             ~ phase
        )
      )
    
    df_long$doy <- as.numeric(unlist(df_long$doy))
    
    ggplot2::ggplot(df_long, ggplot2::aes(x = phase, y = doy, color = phase)) +
      ggplot2::geom_boxplot(fill = NA, size = 0.5) +
      ggplot2::scale_color_manual(
        values = c("Start" = "steelblue", "Peak" = "firebrick", "End" = "darkgreen")
      ) +
      ggplot2::labs(
        x     = "Phenological Phase",
        y     = "Day of Year",
        title = "Phenology: Start, Peak & End"
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        axis.text.x = ggplot2::element_text(size = 8),
        plot.title  = ggplot2::element_text(size = 11, face = "bold"),
        axis.title  = ggplot2::element_text(size = 9),
        legend.position = "none"
      )
  }, height = 180) 
  
  

  observeEvent(input$submit_cal, {

    lat <- as.numeric(sub(",", ".", input$up_lat))
    lon <- as.numeric(sub(",", ".", input$up_lon))
    
    validate(
      need(!is.null(input$up_png),                      "Please upload a PNG calendar."),
      need(input$up_station  != "",                     "Station name is required."),
      need(!is.na(lat) && dplyr::between(lat, -90, 90),  "Latitude must be between –90 and 90."),
      need(!is.na(lon) && dplyr::between(lon, -180, 180),"Longitude must be between –180 and 180."),
      need(
        input$up_email == "" || grepl(".+@.+\\..+", input$up_email),
        "E-mail address is not valid."
      )
    )
    
    
    station_name    <- str_trim(input$up_station)
    submitted_email <- str_trim(input$up_email %||% "")   # %||% del paquete rlang
    
    existing <- rv$calendars %>% filter(Station == station_name)
    
    if (nrow(existing) > 0) {          
      existing_email <- str_trim(existing$Email[1] %||% "")
      
      allow_overwrite <- nzchar(existing_email) &&           
        nzchar(submitted_email) &&          
        tolower(existing_email) == tolower(submitted_email)
      
      if (!allow_overwrite) {
        showNotification(
          "A station with this name already exists but the provided e-mail does not match the original. Please upload the information with a different station name. For exceptional modifications contact the administrator.",
          type     = "error",
          duration = NULL
        )
        return(NULL)       # aborta la carga
      }
      
      sheet_cal <- read_sheet(sheet_id, sheet = "calendars") %>% 
        mutate(
          Latitude  = as.numeric(str_replace_all(Latitude,  ",", ".")),
          Longitude = as.numeric(str_replace_all(Longitude, ",",  ".")),
          # — cambio defensivo: si alguien sube latitud fuera del rango, lo invertimos
          swap      = abs(Latitude)  > 90 | abs(Longitude) > 180,
          tmp       = ifelse(swap, Latitude, Latitude),   # placeholder
          Latitude  = ifelse(swap, Longitude, Latitude),
          Longitude = ifelse(swap, tmp,       Longitude)
        ) %>% select(-swap, -tmp)
      
      
      del_rows  <- which(sheet_cal$Station == station_name)
      range_delete(
        ss    = sheet_id,
        sheet = "calendars",
        range = cell_rows(del_rows + 1)   # +1 porque la cabecera ocupa la fila 1
      )
      
      sheet_sta <- tryCatch(
        read_sheet(sheet_id, sheet = "stats"),
        error = function(e) data.frame()
      )
      if (nrow(sheet_sta) > 0) {
        del_stats <- which(sheet_sta$Station == station_name)
        if (length(del_stats) > 0) {
          range_delete(
            ss    = sheet_id,
            sheet = "stats",
            range = cell_rows(del_stats + 1)
          )
        }
      }
      
      rv$calendars <- rv$calendars %>% filter(Station != station_name)
      rv$stats     <- rv$stats     %>% filter(Station != station_name)
    }
    
    withProgress(message = "Uploading and processing data...", value = 0, {

      incProgress(0.1, detail = "Uploading PNG")
      
      up <- tryCatch({
        drive_upload(
          media     = input$up_png$datapath,
          name      = paste0(format(Sys.time(), "%Y%m%d%H%M%S_"), input$up_png$name),
          path      = as_id(folder_id),  # <- usa el ID como ID (no como ruta)
          type      = "image/png",       # <- MIME explícito
          overwrite = FALSE
        )
      }, error = function(e) {
        showNotification(
          paste("❌ Error uploading PNG:", e$message),
          type = "error", duration = NULL
        )
        NULL
      })

      if (is.null(up)) {
        return(NULL)
      }
      drive_share_anyone(up)                      
      png_url <- paste0("https://drive.google.com/uc?export=media&id=", up$id)
      
      incProgress(0.2, detail = "Registering station in Calendars")
      new_cal <- data.frame(
        Station   = input$up_station,
        Latitude  = lat,
        Longitude = lon,
        PNG_URL   = png_url,
        Email     = input$up_email,
        Ack       = input$up_ack,
        timestamp = Sys.time(),
        stringsAsFactors = FALSE
      )
      
      ok_cal <- tryCatch({
        sheet_append(sheet_id, new_cal, sheet = "calendars")
        TRUE
      }, error = function(e) {
        showNotification(
          paste("❌ Error writing to calendars :", e$message),
          type = "error", duration = NULL
        )
        FALSE
      })
      if (!isTRUE(ok_cal)) {
        return(NULL)
      }
      
      rv$calendars <- read_sheet(sheet_id, sheet = "calendars") %>% 
        mutate(
          Latitude  = as.numeric(str_replace_all(Latitude,  ",", ".")),
          Longitude = as.numeric(str_replace_all(Longitude, ",",  ".")),
          # — cambio defensivo: si alguien sube latitud fuera del rango, lo invertimos
          swap      = abs(Latitude)  > 90 | abs(Longitude) > 180,
          tmp       = ifelse(swap, Latitude, Latitude),   # placeholder
          Latitude  = ifelse(swap, Longitude, Latitude),
          Longitude = ifelse(swap, tmp,       Longitude)
        ) %>% select(-swap, -tmp)
      

      if (!is.null(input$up_stats)) {
       
        incProgress(0.3, detail = "Reading statistics CSV file")
        stats_df <- NULL
        
        try({
          tmp <- readr::read_csv(
            file           = input$up_stats$datapath,
            show_col_types = FALSE,
            progress       = FALSE
          )
          if (ncol(tmp) > 1) stats_df <- tmp   
        }, silent = TRUE)
        
        if (is.null(stats_df)) {
          try({
            tmp <- readr::read_csv2(
              file           = input$up_stats$datapath,
              show_col_types = FALSE,
              progress       = FALSE
            )
            if (ncol(tmp) > 1) stats_df <- tmp
          }, silent = TRUE)
        }
        
        if (is.null(stats_df)) {
          showNotification(
            "Invalid CSV file. Please check the format (comma “,” or semicolon “;” separated) and try again.",
            type = "error", duration = NULL
          )
          return(NULL)
        }      

        incProgress(0.4, detail = "Cleaning column names")
        names(stats_df) <- stringr::str_trim(names(stats_df))
        names(stats_df) <- stringr::str_replace(names(stats_df), "^\uFEFF", "")
        
        incProgress(0.5, detail = "Renaming 'type' to 'Pollen'")
        lc_names <- tolower(names(stats_df))
        if ("type" %in% lc_names) {
          idx       <- which(lc_names == "type")[1]
          orig_name <- names(stats_df)[idx]
          stats_df  <- dplyr::rename(stats_df, Pollen = !!rlang::sym(orig_name))
        } else if (!"Pollen" %in% names(stats_df)) {
          showNotification(
            "Error: CSV must contain a 'type' (or 'Type') or a 'Pollen' column.",
            type = "error", duration = NULL
          )
          return(NULL)
        }
        
        incProgress(0.6, detail = "Adding Station to statistics")
        if (!"Station" %in% names(stats_df)) {
          stats_df <- dplyr::mutate(stats_df, Station = input$up_station, .before = 1)
        } else {
          stats_df$Station <- input$up_station
        }
        
        incProgress(0.7, detail = "Uploading statistics")
        ok_stats <- tryCatch({
          sheet_append(sheet_id, stats_df, sheet = "stats")
          TRUE
        }, error = function(e) {
          showNotification(
            paste("❌ Error writing to stats :", e$message),
            type = "error", duration = NULL
          )
          FALSE
        })
        if (!isTRUE(ok_stats)) {
          return(NULL)
        }
        
        incProgress(0.8, detail = "Updating local stats data")
        
        rv$stats <- googlesheets4::read_sheet(sheet_id, sheet = "stats") %>%
          dplyr::rename(Pollen = type) %>%      # si procede
          readr::type_convert()     
        
      }
      
      incProgress(0.9, detail = "Finalizing upload")
    })
    
    showNotification("✅ Upload complete – thank you!", type = "message", duration = 6)
  })
  
  observeEvent(input$bigImg, {
    req(input$bigImg)        
    
    showModal(
      modalDialog(
        title      = "Pollen calendar",
        size       = "l",      # ancho grande
        easyClose  = TRUE,
        footer     = NULL,
        div(style = "text-align:center;",
            img(src = input$bigImg,
                style = "width:100%; height:auto;"))
      )
    )
  })
  observeEvent(input$station_select, {
    cat("\n--- station_select  -------------------------------------\n")
    sel <- rv$calendars %>% 
      dplyr::filter(stringr::str_trim(tolower(Station)) ==
                      stringr::str_trim(tolower(input$station_select)))
    print(sel[, c("Station","Latitude","Longitude")])
  })
  
}


shinyApp(ui, server)