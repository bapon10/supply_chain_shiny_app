# ============================================================
# Supply Chain Risk Dashboard
# R Shiny + bs4Dash equivalent of the Python/Streamlit code
# ============================================================
# Required packages:
install.packages(c("shiny","bs4Dash","readxl","dplyr","plotly","DT","geosphere"))

library(shiny)
library(bs4Dash)
library(readxl)
library(dplyr)
library(plotly)
library(DT)
library(geosphere)

# ── File paths (edit these to match your local paths) ────────────────────────
DATA_DIR       <- "data/"   # folder that holds your three source files
EPA_FILE       <- file.path(DATA_DIR, "epa_emissions.csv")
SEAPORTS_FILE  <- file.path(DATA_DIR, "UPPLY-SEAPORTS.csv")
EXCEL_FILE     <- file.path(DATA_DIR, "Supply chain logisitcs problem.xlsx")

# ── 1. DATA LOADING & PREPARATION ─────────────────────────────────────────────

load_and_prepare <- function() {
  
  # --- Load raw data ---
  epa_df      <- read.csv(EPA_FILE, stringsAsFactors = FALSE)
  seaports_raw <- read.csv(SEAPORTS_FILE, sep = ";", stringsAsFactors = FALSE)
  seaports_df <- seaports_raw[, c(1, 3, 4, 5)]
  colnames(seaports_df) <- c("port_code", "lat", "lon", "country")
  
  sheets <- excel_sheets(EXCEL_FILE)
  sc_data <- lapply(setNames(sheets, sheets), function(s) read_excel(EXCEL_FILE, sheet = s))
  
  # --- Prepare OrderList ---
  orders <- as.data.frame(sc_data[["OrderList"]])
  orders$Order_Date  <- as.Date(orders[["Order Date"]])
  orders$month       <- as.integer(format(orders$Order_Date, "%m"))
  orders$delay_risk  <- as.integer(orders[["Ship Late Day count"]] > 0)
  
  # --- Proxy port-code mapping (PORTXX → actual seaport codes) ---
  generic_ports <- unique(c(orders[["Origin Port"]], orders[["Destination Port"]]))
  proxy_codes   <- head(seaports_df$port_code, length(generic_ports))
  port_map      <- data.frame(generic = generic_ports,
                              actual  = proxy_codes,
                              stringsAsFactors = FALSE)
  
  # --- Merge: origin port coords ---
  merged <- merge(orders, port_map,
                  by.x = "Origin Port", by.y = "generic", all.x = TRUE)
  merged <- merge(merged, seaports_df,
                  by.x = "actual", by.y = "port_code", all.x = TRUE)
  merged <- merged %>%
    rename(origin_lat = lat, origin_lon = lon, origin_country = country) %>%
    select(-actual)
  
  # --- Merge: destination port coords ---
  merged <- merge(merged, port_map,
                  by.x = "Destination Port", by.y = "generic", all.x = TRUE)
  merged <- merge(merged, seaports_df,
                  by.x = "actual", by.y = "port_code", all.x = TRUE)
  merged <- merged %>%
    rename(destination_lat = lat, destination_lon = lon, destination_country = country) %>%
    select(-actual)
  
  # --- Feature engineering ---
  merged$origin_lat      <- suppressWarnings(as.numeric(merged$origin_lat))
  merged$origin_lon      <- suppressWarnings(as.numeric(merged$origin_lon))
  merged$destination_lat <- suppressWarnings(as.numeric(merged$destination_lat))
  merged$destination_lon <- suppressWarnings(as.numeric(merged$destination_lon))
  
  merged$emission_cost <- merged$Weight * 0.15    # trucking factor
  
  # Haversine distance (km)
  merged$distance <- mapply(function(o_lat, o_lon, d_lat, d_lon) {
    if (any(is.na(c(o_lat, o_lon, d_lat, d_lon)))) return(NA_real_)
    distHaversine(c(o_lon, o_lat), c(d_lon, d_lat)) / 1000
  }, merged$origin_lat, merged$origin_lon,
  merged$destination_lat, merged$destination_lon)
  
  # Normalized service level from TPT
  tpt <- as.numeric(merged$TPT)
  tpt_min <- min(tpt, na.rm = TRUE)
  tpt_max <- max(tpt, na.rm = TRUE)
  merged$svc_norm <- if (tpt_max == tpt_min) 1.0 else (tpt_max - tpt) / (tpt_max - tpt_min)
  
  merged$risk_score <- merged$delay_risk * merged$emission_cost * (1 - merged$svc_norm)
  
  merged
}

# Run once at startup (wrap in tryCatch so demo runs even without files)
merged_df <- tryCatch(load_and_prepare(), error = function(e) {
  message("Data files not found – using synthetic demo data. Error: ", e$message)
  set.seed(42)
  n <- 300
  countries <- c("USA", "China", "Germany", "India", "Brazil", "Japan")
  ports <- paste0("PORT", sprintf("%02d", 1:12))
  plants <- paste0("PLANT", sprintf("%02d", 1:5))
  data.frame(
    `Origin Port`      = sample(ports, n, TRUE),
    `Destination Port` = sample(ports, n, TRUE),
    `Plant Code`       = sample(plants, n, TRUE),
    origin_country     = sample(countries, n, TRUE),
    destination_country= sample(countries, n, TRUE),
    origin_lat         = runif(n, -60, 70),
    origin_lon         = runif(n, -150, 150),
    destination_lat    = runif(n, -60, 70),
    destination_lon    = runif(n, -150, 150),
    Weight             = runif(n, 100, 5000),
    emission_cost      = runif(n, 10, 500),
    risk_score         = runif(n, 0, 10),
    delay_risk         = sample(0:1, n, TRUE),
    distance           = runif(n, 100, 15000),
    month              = sample(1:12, n, TRUE),
    stringsAsFactors   = FALSE,
    check.names        = FALSE
  )
})

# ── 2. UI ──────────────────────────────────────────────────────────────────────

ui <- bs4DashPage(
  title = "Supply Chain Risk Dashboard",
  freshTheme = fresh::create_theme(
    fresh::bs4dash_vars(
      navbar_light_color       = "#fff",
      navbar_light_active_color= "#fff"
    )
  ),
  
  # ── Header ──────────────────────────────────────────────────────────────────
  header = bs4DashNavbar(
    title = bs4DashBrand(
      title = "Supply Chain Risk",
      color = "primary",
      image = NULL
    ),
    skin = "dark"
  ),
  
  # ── Sidebar ─────────────────────────────────────────────────────────────────
  sidebar = bs4DashSidebar(
    skin = "dark",
    status = "primary",
    bs4SidebarMenu(
      bs4SidebarMenuItem("Overview",      tabName = "overview",  icon = icon("globe")),
      bs4SidebarMenuItem("Geo Heatmap",   tabName = "heatmap",   icon = icon("map")),
      bs4SidebarMenuItem("Sankey Flow",   tabName = "sankey",    icon = icon("project-diagram")),
      bs4SidebarMenuItem("Network Graph", tabName = "network",   icon = icon("share-alt")),
      bs4SidebarMenuItem("Data Explorer", tabName = "data",      icon = icon("table"))
    ),
    hr(),
    div(style = "padding: 10px;",
        h6("Filters", style = "color:#ccc; margin-bottom:8px;"),
        selectInput("sel_countries", "Countries",
                    choices  = sort(unique(na.omit(merged_df$origin_country))),
                    selected = sort(unique(na.omit(merged_df$origin_country))),
                    multiple = TRUE, selectize = TRUE),
        sliderInput("risk_thresh", "Max Risk Score",
                    min   = 0,
                    max   = ceiling(max(merged_df$risk_score, na.rm = TRUE)),
                    value = ceiling(max(merged_df$risk_score, na.rm = TRUE)),
                    step  = 0.1),
        selectInput("sankey_metric", "Sankey Link Metric",
                    choices = c("Weight" = "total_weight",
                                "Emissions" = "total_emissions"))
    )
  ),
  
  # ── Body ────────────────────────────────────────────────────────────────────
  body = bs4DashBody(
    bs4TabItems(
      
      # ── Overview ──────────────────────────────────────────────────────────
      bs4TabItem(tabName = "overview",
                 fluidRow(
                   bs4ValueBoxOutput("vb_records",    width = 3),
                   bs4ValueBoxOutput("vb_countries",  width = 3),
                   bs4ValueBoxOutput("vb_avg_risk",   width = 3),
                   bs4ValueBoxOutput("vb_delay_pct",  width = 3)
                 ),
                 fluidRow(
                   bs4Card(title = "Risk Score by Country", width = 6, collapsible = TRUE,
                           plotlyOutput("plt_risk_country", height = 320)),
                   bs4Card(title = "Monthly Shipment Volume", width = 6, collapsible = TRUE,
                           plotlyOutput("plt_monthly", height = 320))
                 ),
                 fluidRow(
                   bs4Card(title = "Emission Cost vs Risk Score", width = 12, collapsible = TRUE,
                           plotlyOutput("plt_scatter", height = 300))
                 )
      ),
      
      # ── Geo Heatmap ───────────────────────────────────────────────────────
      bs4TabItem(tabName = "heatmap",
                 bs4Card(title = "Global Port Risk Density", width = 12,
                         collapsible = TRUE, maximizable = TRUE,
                         plotlyOutput("plt_geo", height = 550))
      ),
      
      # ── Sankey ────────────────────────────────────────────────────────────
      bs4TabItem(tabName = "sankey",
                 bs4Card(title = "Supply Chain Flow: Origin → Plant → Destination",
                         width = 12, collapsible = TRUE, maximizable = TRUE,
                         plotlyOutput("plt_sankey", height = 600))
      ),
      
      # ── Network ───────────────────────────────────────────────────────────
      bs4TabItem(tabName = "network",
                 bs4Card(title = "Port-Plant Network (edge = avg risk score)",
                         width = 12, collapsible = TRUE, maximizable = TRUE,
                         plotlyOutput("plt_network", height = 600))
      ),
      
      # ── Data Explorer ─────────────────────────────────────────────────────
      bs4TabItem(tabName = "data",
                 bs4Card(title = "Filtered Data Table", width = 12, collapsible = TRUE,
                         DTOutput("tbl_data"))
      )
    )
  ),
  
  footer = bs4DashFooter(
    left  = "Supply Chain Risk Dashboard",
    right = "Built with R Shiny + bs4Dash"
  )
)

# ── 3. SERVER ──────────────────────────────────────────────────────────────────

server <- function(input, output, session) {
  
  # ── Reactive filtered data ──────────────────────────────────────────────────
  fdf <- reactive({
    req(input$sel_countries, input$risk_thresh)
    merged_df %>%
      filter(origin_country %in% input$sel_countries,
             risk_score <= input$risk_thresh)
  })
  
  # ── Value boxes ─────────────────────────────────────────────────────────────
  output$vb_records <- renderbs4ValueBox({
    bs4ValueBox(nrow(fdf()), "Shipment Records",
                icon = icon("ship"), color = "primary")
  })
  output$vb_countries <- renderbs4ValueBox({
    bs4ValueBox(n_distinct(fdf()$origin_country), "Countries",
                icon = icon("flag"), color = "info")
  })
  output$vb_avg_risk <- renderbs4ValueBox({
    bs4ValueBox(round(mean(fdf()$risk_score, na.rm = TRUE), 2),
                "Avg Risk Score", icon = icon("exclamation-triangle"), color = "warning")
  })
  output$vb_delay_pct <- renderbs4ValueBox({
    pct <- round(100 * mean(fdf()$delay_risk, na.rm = TRUE), 1)
    bs4ValueBox(paste0(pct, "%"), "Delay Rate",
                icon = icon("clock"), color = "danger")
  })
  
  # ── Overview plots ──────────────────────────────────────────────────────────
  output$plt_risk_country <- renderPlotly({
    d <- fdf() %>%
      group_by(origin_country) %>%
      summarise(avg_risk = mean(risk_score, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(avg_risk)) %>% slice_head(n = 15)
    plot_ly(d, x = ~reorder(origin_country, avg_risk), y = ~avg_risk,
            type = "bar", marker = list(color = ~avg_risk, colorscale = "Viridis")) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Avg Risk Score"),
             showlegend = FALSE)
  })
  
  output$plt_monthly <- renderPlotly({
    d <- fdf() %>%
      group_by(month) %>%
      summarise(total_weight = sum(Weight, na.rm = TRUE), .groups = "drop")
    plot_ly(d, x = ~month, y = ~total_weight, type = "scatter", mode = "lines+markers",
            line = list(color = "#007bff", width = 2),
            marker = list(size = 6, color = "#007bff")) %>%
      layout(xaxis = list(title = "Month", tickvals = 1:12,
                          ticktext = month.abb),
             yaxis = list(title = "Total Weight"))
  })
  
  output$plt_scatter <- renderPlotly({
    plot_ly(fdf(), x = ~emission_cost, y = ~risk_score, color = ~origin_country,
            type = "scatter", mode = "markers",
            marker = list(size = 5, opacity = 0.6),
            hovertemplate = "Country: %{text}<br>Emission: %{x:.1f}<br>Risk: %{y:.2f}",
            text = ~origin_country) %>%
      layout(xaxis = list(title = "Emission Cost"),
             yaxis = list(title = "Risk Score"))
  })
  
  # ── Geo Heatmap ─────────────────────────────────────────────────────────────
  output$plt_geo <- renderPlotly({
    port_agg <- bind_rows(
      fdf() %>% group_by(lat = origin_lat, lon = origin_lon,
                         country = origin_country) %>%
        summarise(avg_risk = mean(risk_score, na.rm = TRUE),
                  total_shipments = sum(Weight, na.rm = TRUE), .groups = "drop"),
      fdf() %>% group_by(lat = destination_lat, lon = destination_lon,
                         country = destination_country) %>%
        summarise(avg_risk = mean(risk_score, na.rm = TRUE),
                  total_shipments = sum(Weight, na.rm = TRUE), .groups = "drop")
    ) %>%
      group_by(lat, lon, country) %>%
      summarise(avg_risk = mean(avg_risk, na.rm = TRUE),
                total_shipments = sum(total_shipments, na.rm = TRUE), .groups = "drop") %>%
      filter(!is.na(lat), !is.na(lon))
    
    plot_ly(port_agg,
            lat = ~lat, lon = ~lon,
            type = "scattergeo", mode = "markers",
            marker = list(
              size        = ~pmin(pmax(total_shipments / 500, 5), 40),
              color       = ~avg_risk,
              colorscale  = "Viridis",
              showscale   = TRUE,
              colorbar    = list(title = "Avg Risk Score"),
              opacity     = 0.8,
              line        = list(color = "white", width = 0.5)
            ),
            text = ~paste0("Country: ", country,
                           "<br>Avg Risk: ", round(avg_risk, 2),
                           "<br>Total Shipments: ", round(total_shipments, 0)),
            hoverinfo = "text") %>%
      layout(geo = list(showland = TRUE, landcolor = "#f0f0f0",
                        showocean = TRUE, oceancolor = "#cce5ff",
                        showcountries = TRUE, countrycolor = "#cccccc"),
             title = "Global Port Risk Density")
  })
  
  # ── Sankey Diagram ──────────────────────────────────────────────────────────
  output$plt_sankey <- renderPlotly({
    metric_col <- input$sankey_metric
    
    sk <- fdf() %>%
      group_by(`Origin Port`, `Plant Code`, `Destination Port`) %>%
      summarise(total_weight    = sum(Weight, na.rm = TRUE),
                total_emissions = sum(emission_cost, na.rm = TRUE),
                .groups = "drop")
    
    val <- sk[[metric_col]]
    
    nodes <- unique(c(sk$`Origin Port`, sk$`Plant Code`, sk$`Destination Port`))
    idx   <- setNames(seq_along(nodes) - 1L, nodes)
    
    sources <- c(idx[sk$`Origin Port`],    idx[sk$`Plant Code`])
    targets <- c(idx[sk$`Plant Code`],     idx[sk$`Destination Port`])
    values  <- c(val, val)
    
    node_colors <- ifelse(grepl("PORT",  nodes), "#4e79a7",
                          ifelse(grepl("PLANT", nodes), "#59a14f", "#f28e2b"))
    
    plot_ly(
      type = "sankey", orientation = "h",
      node = list(label = nodes, color = node_colors,
                  pad = 15, thickness = 20,
                  line = list(color = "black", width = 0.5)),
      link = list(source = sources, target = targets, value = values,
                  color = "rgba(100,100,100,0.3)")
    ) %>%
      layout(title = paste("Supply Chain Flow by",
                           ifelse(metric_col == "total_weight", "Weight", "Emissions")),
             font = list(size = 11))
  })
  
  # ── Network Graph ───────────────────────────────────────────────────────────
  output$plt_network <- renderPlotly({
    edges <- bind_rows(
      fdf() %>% group_by(from = `Origin Port`, to = `Plant Code`) %>%
        summarise(avg_risk = mean(risk_score, na.rm = TRUE),
                  total_weight = sum(Weight, na.rm = TRUE), .groups = "drop"),
      fdf() %>% group_by(from = `Plant Code`, to = `Destination Port`) %>%
        summarise(avg_risk = mean(risk_score, na.rm = TRUE),
                  total_weight = sum(Weight, na.rm = TRUE), .groups = "drop")
    )
    
    nodes <- unique(c(edges$from, edges$to))
    n     <- length(nodes)
    set.seed(42)
    # simple circle layout
    angles <- seq(0, 2 * pi, length.out = n + 1)[-(n + 1)]
    pos    <- data.frame(node = nodes,
                         x    = cos(angles),
                         y    = sin(angles),
                         stringsAsFactors = FALSE)
    
    r_min <- min(edges$avg_risk, na.rm = TRUE)
    r_max <- max(edges$avg_risk, na.rm = TRUE)
    edges$norm_risk <- if (r_max == r_min) 0.5 else
      (edges$avg_risk - r_min) / (r_max - r_min)
    
    # Build edge traces
    edge_traces <- lapply(seq_len(nrow(edges)), function(i) {
      p1 <- pos[pos$node == edges$from[i], ]
      p2 <- pos[pos$node == edges$to[i],   ]
      w  <- 0.5 + edges$norm_risk[i] * 4
      list(
        type = "scatter", mode = "lines",
        x = c(p1$x, p2$x, NA), y = c(p1$y, p2$y, NA),
        line = list(width = w,
                    color = grDevices::colorRampPalette(c("#00429d","#96ffea","#ff005e"))(100)[
                      max(1, round(edges$norm_risk[i] * 99 + 1))]),
        hoverinfo = "text",
        text = paste0(edges$from[i], " → ", edges$to[i],
                      "<br>Avg Risk: ", round(edges$avg_risk[i], 2),
                      "<br>Weight: ",   round(edges$total_weight[i], 0)),
        showlegend = FALSE
      )
    })
    
    node_color <- ifelse(grepl("PORT",  pos$node), "#4e79a7",
                         ifelse(grepl("PLANT", pos$node), "#59a14f", "#f28e2b"))
    
    node_trace <- list(
      type = "scatter", mode = "markers+text",
      x = pos$x, y = pos$y, text = pos$node,
      textposition = "top center",
      marker = list(size = 14, color = node_color,
                    line = list(color = "white", width = 1.5)),
      hoverinfo = "text",
      showlegend = FALSE
    )
    
    plotly_build(
      plot_ly() %>%
        add_traces(data = edge_traces) %>%
        add_trace(type = node_trace$type, mode = node_trace$mode,
                  x = node_trace$x, y = node_trace$y,
                  text = node_trace$text, textposition = node_trace$textposition,
                  marker = node_trace$marker, hoverinfo = "text",
                  showlegend = FALSE) %>%
        layout(xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
               yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
               title = "Port-Plant Network Graph")
    )
  })
  
  # ── Data Table ──────────────────────────────────────────────────────────────
  output$tbl_data <- renderDT({
    cols <- c("Origin Port", "Destination Port", "Plant Code",
              "origin_country", "Weight", "emission_cost",
              "risk_score", "delay_risk", "distance", "month")
    cols_avail <- intersect(cols, colnames(fdf()))
    datatable(fdf()[, cols_avail],
              options = list(pageLength = 15, scrollX = TRUE),
              filter  = "top", rownames = FALSE) %>%
      formatRound(columns = intersect(c("emission_cost","risk_score","distance"),
                                      cols_avail), digits = 2)
  })
}

# ── 4. RUN ────────────────────────────────────────────────────────────────────
shinyApp(ui, server)

# ============================================================
# Supply Chain Risk Dashboard
# R Shiny + bs4Dash equivalent of the Python/Streamlit code
# ============================================================
# Required packages:
install.packages(c("shiny","bs4Dash","readxl","dplyr","plotly","DT","geosphere"), type="binary")

library(shiny)
library(bs4Dash)
library(readxl)
library(dplyr)
library(plotly)
library(DT)
library(geosphere)

# ── File paths (edit these to match your local paths) ────────────────────────
DATA_DIR       <- "data/"   # folder that holds your three source files
EPA_FILE       <- file.path(DATA_DIR, "epa_emissions.csv")
SEAPORTS_FILE  <- file.path(DATA_DIR, "UPPLY-SEAPORTS.csv")
EXCEL_FILE     <- file.path(DATA_DIR, "Supply chain logisitcs problem.xlsx")

# ── 1. DATA LOADING & PREPARATION ─────────────────────────────────────────────

load_and_prepare <- function() {
  
  # --- Load raw data ---
  epa_df      <- read.csv(EPA_FILE, stringsAsFactors = FALSE)
  seaports_raw <- read.csv(SEAPORTS_FILE, sep = ";", stringsAsFactors = FALSE)
  seaports_df <- seaports_raw[, c(1, 3, 4, 5)]
  colnames(seaports_df) <- c("port_code", "lat", "lon", "country")
  
  sheets <- excel_sheets(EXCEL_FILE)
  sc_data <- lapply(setNames(sheets, sheets), function(s) read_excel(EXCEL_FILE, sheet = s))
  
  # --- Prepare OrderList ---
  orders <- as.data.frame(sc_data[["OrderList"]])
  orders$Order_Date  <- as.Date(orders[["Order Date"]])
  orders$month       <- as.integer(format(orders$Order_Date, "%m"))
  orders$delay_risk  <- as.integer(orders[["Ship Late Day count"]] > 0)
  
  # --- Proxy port-code mapping (PORTXX → actual seaport codes) ---
  generic_ports <- unique(c(orders[["Origin Port"]], orders[["Destination Port"]]))
  proxy_codes   <- head(seaports_df$port_code, length(generic_ports))
  port_map      <- data.frame(generic = generic_ports,
                              actual  = proxy_codes,
                              stringsAsFactors = FALSE)
  
  # --- Merge: origin port coords ---
  merged <- merge(orders, port_map,
                  by.x = "Origin Port", by.y = "generic", all.x = TRUE)
  merged <- merge(merged, seaports_df,
                  by.x = "actual", by.y = "port_code", all.x = TRUE)
  merged <- merged %>%
    rename(origin_lat = lat, origin_lon = lon, origin_country = country) %>%
    select(-actual)
  
  # --- Merge: destination port coords ---
  merged <- merge(merged, port_map,
                  by.x = "Destination Port", by.y = "generic", all.x = TRUE)
  merged <- merge(merged, seaports_df,
                  by.x = "actual", by.y = "port_code", all.x = TRUE)
  merged <- merged %>%
    rename(destination_lat = lat, destination_lon = lon, destination_country = country) %>%
    select(-actual)
  
  # --- Feature engineering ---
  merged$origin_lat      <- suppressWarnings(as.numeric(merged$origin_lat))
  merged$origin_lon      <- suppressWarnings(as.numeric(merged$origin_lon))
  merged$destination_lat <- suppressWarnings(as.numeric(merged$destination_lat))
  merged$destination_lon <- suppressWarnings(as.numeric(merged$destination_lon))
  
  merged$emission_cost <- merged$Weight * 0.15    # trucking factor
  
  # Haversine distance (km)
  merged$distance <- mapply(function(o_lat, o_lon, d_lat, d_lon) {
    if (any(is.na(c(o_lat, o_lon, d_lat, d_lon)))) return(NA_real_)
    distHaversine(c(o_lon, o_lat), c(d_lon, d_lat)) / 1000
  }, merged$origin_lat, merged$origin_lon,
  merged$destination_lat, merged$destination_lon)
  
  # Normalized service level from TPT
  tpt <- as.numeric(merged$TPT)
  tpt_min <- min(tpt, na.rm = TRUE)
  tpt_max <- max(tpt, na.rm = TRUE)
  merged$svc_norm <- if (tpt_max == tpt_min) 1.0 else (tpt_max - tpt) / (tpt_max - tpt_min)
  
  merged$risk_score <- merged$delay_risk * merged$emission_cost * (1 - merged$svc_norm)
  
  merged
}

# Run once at startup (wrap in tryCatch so demo runs even without files)
merged_df <- tryCatch(load_and_prepare(), error = function(e) {
  message("Data files not found – using synthetic demo data. Error: ", e$message)
  set.seed(42)
  n <- 300
  countries <- c("USA", "China", "Germany", "India", "Brazil", "Japan")
  ports <- paste0("PORT", sprintf("%02d", 1:12))
  plants <- paste0("PLANT", sprintf("%02d", 1:5))
  data.frame(
    `Origin Port`      = sample(ports, n, TRUE),
    `Destination Port` = sample(ports, n, TRUE),
    `Plant Code`       = sample(plants, n, TRUE),
    origin_country     = sample(countries, n, TRUE),
    destination_country= sample(countries, n, TRUE),
    origin_lat         = runif(n, -60, 70),
    origin_lon         = runif(n, -150, 150),
    destination_lat    = runif(n, -60, 70),
    destination_lon    = runif(n, -150, 150),
    Weight             = runif(n, 100, 5000),
    emission_cost      = runif(n, 10, 500),
    risk_score         = runif(n, 0, 10),
    delay_risk         = sample(0:1, n, TRUE),
    distance           = runif(n, 100, 15000),
    month              = sample(1:12, n, TRUE),
    stringsAsFactors   = FALSE,
    check.names        = FALSE
  )
})

# ── 2. UI ──────────────────────────────────────────────────────────────────────

ui <- bs4DashPage(
  title = "Supply Chain Risk Dashboard",
  freshTheme = fresh::create_theme(
    fresh::bs4dash_vars(
      navbar_light_color       = "#fff",
      navbar_light_active_color= "#fff"
    )
  ),
  
  # ── Header ──────────────────────────────────────────────────────────────────
  header = bs4DashNavbar(
    title = bs4DashBrand(
      title = "Supply Chain Risk",
      color = "primary",
      image = NULL
    ),
    skin = "dark"
  ),
  
  # ── Sidebar ─────────────────────────────────────────────────────────────────
  sidebar = bs4DashSidebar(
    skin = "dark",
    status = "primary",
    bs4SidebarMenu(
      bs4SidebarMenuItem("Overview",      tabName = "overview",  icon = icon("globe")),
      bs4SidebarMenuItem("Geo Heatmap",   tabName = "heatmap",   icon = icon("map")),
      bs4SidebarMenuItem("Sankey Flow",   tabName = "sankey",    icon = icon("project-diagram")),
      bs4SidebarMenuItem("Network Graph", tabName = "network",   icon = icon("share-alt")),
      bs4SidebarMenuItem("Data Explorer", tabName = "data",      icon = icon("table"))
    ),
    hr(),
    div(style = "padding: 10px;",
        h6("Filters", style = "color:#ccc; margin-bottom:8px;"),
        selectInput("sel_countries", "Countries",
                    choices  = sort(unique(na.omit(merged_df$origin_country))),
                    selected = sort(unique(na.omit(merged_df$origin_country))),
                    multiple = TRUE, selectize = TRUE),
        sliderInput("risk_thresh", "Max Risk Score",
                    min   = 0,
                    max   = ceiling(max(merged_df$risk_score, na.rm = TRUE)),
                    value = ceiling(max(merged_df$risk_score, na.rm = TRUE)),
                    step  = 0.1),
        selectInput("sankey_metric", "Sankey Link Metric",
                    choices = c("Weight" = "total_weight",
                                "Emissions" = "total_emissions"))
    )
  ),
  
  # ── Body ────────────────────────────────────────────────────────────────────
  body = bs4DashBody(
    bs4TabItems(
      
      # ── Overview ──────────────────────────────────────────────────────────
      bs4TabItem(tabName = "overview",
                 fluidRow(
                   bs4ValueBoxOutput("vb_records",    width = 3),
                   bs4ValueBoxOutput("vb_countries",  width = 3),
                   bs4ValueBoxOutput("vb_avg_risk",   width = 3),
                   bs4ValueBoxOutput("vb_delay_pct",  width = 3)
                 ),
                 fluidRow(
                   bs4Card(title = "Risk Score by Country", width = 6, collapsible = TRUE,
                           plotlyOutput("plt_risk_country", height = 320)),
                   bs4Card(title = "Monthly Shipment Volume", width = 6, collapsible = TRUE,
                           plotlyOutput("plt_monthly", height = 320))
                 ),
                 fluidRow(
                   bs4Card(title = "Emission Cost vs Risk Score", width = 12, collapsible = TRUE,
                           plotlyOutput("plt_scatter", height = 300))
                 )
      ),
      
      # ── Geo Heatmap ───────────────────────────────────────────────────────
      bs4TabItem(tabName = "heatmap",
                 bs4Card(title = "Global Port Risk Density", width = 12,
                         collapsible = TRUE, maximizable = TRUE,
                         plotlyOutput("plt_geo", height = 550))
      ),
      
      # ── Sankey ────────────────────────────────────────────────────────────
      bs4TabItem(tabName = "sankey",
                 bs4Card(title = "Supply Chain Flow: Origin → Plant → Destination",
                         width = 12, collapsible = TRUE, maximizable = TRUE,
                         plotlyOutput("plt_sankey", height = 600))
      ),
      
      # ── Network ───────────────────────────────────────────────────────────
      bs4TabItem(tabName = "network",
                 bs4Card(title = "Port-Plant Network (edge = avg risk score)",
                         width = 12, collapsible = TRUE, maximizable = TRUE,
                         plotlyOutput("plt_network", height = 600))
      ),
      
      # ── Data Explorer ─────────────────────────────────────────────────────
      bs4TabItem(tabName = "data",
                 bs4Card(title = "Filtered Data Table", width = 12, collapsible = TRUE,
                         DTOutput("tbl_data"))
      )
    )
  ),
  
  footer = bs4DashFooter(
    left  = "Supply Chain Risk Dashboard",
    right = "Built with R Shiny + bs4Dash"
  )
)

# ── 3. SERVER ──────────────────────────────────────────────────────────────────

server <- function(input, output, session) {
  
  # ── Reactive filtered data ──────────────────────────────────────────────────
  fdf <- reactive({
    req(input$sel_countries, input$risk_thresh)
    merged_df %>%
      filter(origin_country %in% input$sel_countries,
             risk_score <= input$risk_thresh)
  })
  
  # ── Value boxes ─────────────────────────────────────────────────────────────
  output$vb_records <- renderbs4ValueBox({
    bs4ValueBox(nrow(fdf()), "Shipment Records",
                icon = icon("ship"), color = "primary")
  })
  output$vb_countries <- renderbs4ValueBox({
    bs4ValueBox(n_distinct(fdf()$origin_country), "Countries",
                icon = icon("flag"), color = "info")
  })
  output$vb_avg_risk <- renderbs4ValueBox({
    bs4ValueBox(round(mean(fdf()$risk_score, na.rm = TRUE), 2),
                "Avg Risk Score", icon = icon("exclamation-triangle"), color = "warning")
  })
  output$vb_delay_pct <- renderbs4ValueBox({
    pct <- round(100 * mean(fdf()$delay_risk, na.rm = TRUE), 1)
    bs4ValueBox(paste0(pct, "%"), "Delay Rate",
                icon = icon("clock"), color = "danger")
  })
  
  # ── Overview plots ──────────────────────────────────────────────────────────
  output$plt_risk_country <- renderPlotly({
    d <- fdf() %>%
      group_by(origin_country) %>%
      summarise(avg_risk = mean(risk_score, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(avg_risk)) %>% slice_head(n = 15)
    plot_ly(d, x = ~reorder(origin_country, avg_risk), y = ~avg_risk,
            type = "bar", marker = list(color = ~avg_risk, colorscale = "Viridis")) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Avg Risk Score"),
             showlegend = FALSE)
  })
  
  output$plt_monthly <- renderPlotly({
    d <- fdf() %>%
      group_by(month) %>%
      summarise(total_weight = sum(Weight, na.rm = TRUE), .groups = "drop")
    plot_ly(d, x = ~month, y = ~total_weight, type = "scatter", mode = "lines+markers",
            line = list(color = "#007bff", width = 2),
            marker = list(size = 6, color = "#007bff")) %>%
      layout(xaxis = list(title = "Month", tickvals = 1:12,
                          ticktext = month.abb),
             yaxis = list(title = "Total Weight"))
  })
  
  output$plt_scatter <- renderPlotly({
    plot_ly(fdf(), x = ~emission_cost, y = ~risk_score, color = ~origin_country,
            type = "scatter", mode = "markers",
            marker = list(size = 5, opacity = 0.6),
            hovertemplate = "Country: %{text}<br>Emission: %{x:.1f}<br>Risk: %{y:.2f}",
            text = ~origin_country) %>%
      layout(xaxis = list(title = "Emission Cost"),
             yaxis = list(title = "Risk Score"))
  })
  
  # ── Geo Heatmap ─────────────────────────────────────────────────────────────
  output$plt_geo <- renderPlotly({
    port_agg <- bind_rows(
      fdf() %>% group_by(lat = origin_lat, lon = origin_lon,
                         country = origin_country) %>%
        summarise(avg_risk = mean(risk_score, na.rm = TRUE),
                  total_shipments = sum(Weight, na.rm = TRUE), .groups = "drop"),
      fdf() %>% group_by(lat = destination_lat, lon = destination_lon,
                         country = destination_country) %>%
        summarise(avg_risk = mean(risk_score, na.rm = TRUE),
                  total_shipments = sum(Weight, na.rm = TRUE), .groups = "drop")
    ) %>%
      group_by(lat, lon, country) %>%
      summarise(avg_risk = mean(avg_risk, na.rm = TRUE),
                total_shipments = sum(total_shipments, na.rm = TRUE), .groups = "drop") %>%
      filter(!is.na(lat), !is.na(lon))
    
    plot_ly(port_agg,
            lat = ~lat, lon = ~lon,
            type = "scattergeo", mode = "markers",
            marker = list(
              size        = ~pmin(pmax(total_shipments / 500, 5), 40),
              color       = ~avg_risk,
              colorscale  = "Viridis",
              showscale   = TRUE,
              colorbar    = list(title = "Avg Risk Score"),
              opacity     = 0.8,
              line        = list(color = "white", width = 0.5)
            ),
            text = ~paste0("Country: ", country,
                           "<br>Avg Risk: ", round(avg_risk, 2),
                           "<br>Total Shipments: ", round(total_shipments, 0)),
            hoverinfo = "text") %>%
      layout(geo = list(showland = TRUE, landcolor = "#f0f0f0",
                        showocean = TRUE, oceancolor = "#cce5ff",
                        showcountries = TRUE, countrycolor = "#cccccc"),
             title = "Global Port Risk Density")
  })
  
  # ── Sankey Diagram ──────────────────────────────────────────────────────────
  output$plt_sankey <- renderPlotly({
    metric_col <- input$sankey_metric
    
    sk <- fdf() %>%
      group_by(`Origin Port`, `Plant Code`, `Destination Port`) %>%
      summarise(total_weight    = sum(Weight, na.rm = TRUE),
                total_emissions = sum(emission_cost, na.rm = TRUE),
                .groups = "drop")
    
    val <- sk[[metric_col]]
    
    nodes <- unique(c(sk$`Origin Port`, sk$`Plant Code`, sk$`Destination Port`))
    idx   <- setNames(seq_along(nodes) - 1L, nodes)
    
    sources <- c(idx[sk$`Origin Port`],    idx[sk$`Plant Code`])
    targets <- c(idx[sk$`Plant Code`],     idx[sk$`Destination Port`])
    values  <- c(val, val)
    
    node_colors <- ifelse(grepl("PORT",  nodes), "#4e79a7",
                          ifelse(grepl("PLANT", nodes), "#59a14f", "#f28e2b"))
    
    plot_ly(
      type = "sankey", orientation = "h",
      node = list(label = nodes, color = node_colors,
                  pad = 15, thickness = 20,
                  line = list(color = "black", width = 0.5)),
      link = list(source = sources, target = targets, value = values,
                  color = "rgba(100,100,100,0.3)")
    ) %>%
      layout(title = paste("Supply Chain Flow by",
                           ifelse(metric_col == "total_weight", "Weight", "Emissions")),
             font = list(size = 11))
  })
  
  # ── Network Graph ───────────────────────────────────────────────────────────
  output$plt_network <- renderPlotly({
    edges <- bind_rows(
      fdf() %>% group_by(from = `Origin Port`, to = `Plant Code`) %>%
        summarise(avg_risk = mean(risk_score, na.rm = TRUE),
                  total_weight = sum(Weight, na.rm = TRUE), .groups = "drop"),
      fdf() %>% group_by(from = `Plant Code`, to = `Destination Port`) %>%
        summarise(avg_risk = mean(risk_score, na.rm = TRUE),
                  total_weight = sum(Weight, na.rm = TRUE), .groups = "drop")
    )
    
    nodes <- unique(c(edges$from, edges$to))
    n     <- length(nodes)
    set.seed(42)
    # simple circle layout
    angles <- seq(0, 2 * pi, length.out = n + 1)[-(n + 1)]
    pos    <- data.frame(node = nodes,
                         x    = cos(angles),
                         y    = sin(angles),
                         stringsAsFactors = FALSE)
    
    r_min <- min(edges$avg_risk, na.rm = TRUE)
    r_max <- max(edges$avg_risk, na.rm = TRUE)
    edges$norm_risk <- if (r_max == r_min) 0.5 else
      (edges$avg_risk - r_min) / (r_max - r_min)
    
    # Build edge traces
    edge_traces <- lapply(seq_len(nrow(edges)), function(i) {
      p1 <- pos[pos$node == edges$from[i], ]
      p2 <- pos[pos$node == edges$to[i],   ]
      w  <- 0.5 + edges$norm_risk[i] * 4
      list(
        type = "scatter", mode = "lines",
        x = c(p1$x, p2$x, NA), y = c(p1$y, p2$y, NA),
        line = list(width = w,
                    color = grDevices::colorRampPalette(c("#00429d","#96ffea","#ff005e"))(100)[
                      max(1, round(edges$norm_risk[i] * 99 + 1))]),
        hoverinfo = "text",
        text = paste0(edges$from[i], " → ", edges$to[i],
                      "<br>Avg Risk: ", round(edges$avg_risk[i], 2),
                      "<br>Weight: ",   round(edges$total_weight[i], 0)),
        showlegend = FALSE
      )
    })
    
    node_color <- ifelse(grepl("PORT",  pos$node), "#4e79a7",
                         ifelse(grepl("PLANT", pos$node), "#59a14f", "#f28e2b"))
    
    node_trace <- list(
      type = "scatter", mode = "markers+text",
      x = pos$x, y = pos$y, text = pos$node,
      textposition = "top center",
      marker = list(size = 14, color = node_color,
                    line = list(color = "white", width = 1.5)),
      hoverinfo = "text",
      showlegend = FALSE
    )
    
    plotly_build(
      plot_ly() %>%
        add_traces(data = edge_traces) %>%
        add_trace(type = node_trace$type, mode = node_trace$mode,
                  x = node_trace$x, y = node_trace$y,
                  text = node_trace$text, textposition = node_trace$textposition,
                  marker = node_trace$marker, hoverinfo = "text",
                  showlegend = FALSE) %>%
        layout(xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
               yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
               title = "Port-Plant Network Graph")
    )
  })
  
  # ── Data Table ──────────────────────────────────────────────────────────────
  output$tbl_data <- renderDT({
    cols <- c("Origin Port", "Destination Port", "Plant Code",
              "origin_country", "Weight", "emission_cost",
              "risk_score", "delay_risk", "distance", "month")
    cols_avail <- intersect(cols, colnames(fdf()))
    datatable(fdf()[, cols_avail],
              options = list(pageLength = 15, scrollX = TRUE),
              filter  = "top", rownames = FALSE) %>%
      formatRound(columns = intersect(c("emission_cost","risk_score","distance"),
                                      cols_avail), digits = 2)
  })
}

# ── 4. RUN ────────────────────────────────────────────────────────────────────
shinyApp(ui, server)

# ============================================================
# Supply Chain Risk Dashboard
# R Shiny + bs4Dash equivalent of the Python/Streamlit code
# ============================================================
# Required packages:
install.packages(c("shiny","bs4Dash","readxl","dplyr","plotly","DT","geosphere"), type="binary")

library(shiny)
library(bs4Dash)
library(readxl)
library(dplyr)
library(plotly)
library(DT)
library(geosphere)

# ── File paths (edit these to match your local paths) ────────────────────────
DATA_DIR       <- "data/"   # folder that holds your three source files
EPA_FILE       <- file.path(DATA_DIR, "epa_emissions.csv")
SEAPORTS_FILE  <- file.path(DATA_DIR, "UPPLY-SEAPORTS.csv")
EXCEL_FILE     <- file.path(DATA_DIR, "Supply chain logisitcs problem.xlsx")

# ── 1. DATA LOADING & PREPARATION ─────────────────────────────────────────────

load_and_prepare <- function() {
  
  # --- Load raw data ---
  epa_df      <- read.csv(EPA_FILE, stringsAsFactors = FALSE)
  seaports_raw <- read.csv(SEAPORTS_FILE, sep = ";", stringsAsFactors = FALSE)
  seaports_df <- seaports_raw[, c(1, 3, 4, 5)]
  colnames(seaports_df) <- c("port_code", "lat", "lon", "country")
  
  sheets <- excel_sheets(EXCEL_FILE)
  sc_data <- lapply(setNames(sheets, sheets), function(s) read_excel(EXCEL_FILE, sheet = s))
  
  # --- Prepare OrderList ---
  orders <- as.data.frame(sc_data[["OrderList"]])
  orders$Order_Date  <- as.Date(orders[["Order Date"]])
  orders$month       <- as.integer(format(orders$Order_Date, "%m"))
  orders$delay_risk  <- as.integer(orders[["Ship Late Day count"]] > 0)
  
  # --- Proxy port-code mapping (PORTXX → actual seaport codes) ---
  generic_ports <- unique(c(orders[["Origin Port"]], orders[["Destination Port"]]))
  proxy_codes   <- head(seaports_df$port_code, length(generic_ports))
  port_map      <- data.frame(generic = generic_ports,
                              actual  = proxy_codes,
                              stringsAsFactors = FALSE)
  
  # --- Merge: origin port coords ---
  merged <- merge(orders, port_map,
                  by.x = "Origin Port", by.y = "generic", all.x = TRUE)
  merged <- merge(merged, seaports_df,
                  by.x = "actual", by.y = "port_code", all.x = TRUE)
  merged <- merged %>%
    rename(origin_lat = lat, origin_lon = lon, origin_country = country) %>%
    select(-actual)
  
  # --- Merge: destination port coords ---
  merged <- merge(merged, port_map,
                  by.x = "Destination Port", by.y = "generic", all.x = TRUE)
  merged <- merge(merged, seaports_df,
                  by.x = "actual", by.y = "port_code", all.x = TRUE)
  merged <- merged %>%
    rename(destination_lat = lat, destination_lon = lon, destination_country = country) %>%
    select(-actual)
  
  # --- Feature engineering ---
  merged$origin_lat      <- suppressWarnings(as.numeric(merged$origin_lat))
  merged$origin_lon      <- suppressWarnings(as.numeric(merged$origin_lon))
  merged$destination_lat <- suppressWarnings(as.numeric(merged$destination_lat))
  merged$destination_lon <- suppressWarnings(as.numeric(merged$destination_lon))
  
  merged$emission_cost <- merged$Weight * 0.15    # trucking factor
  
  # Haversine distance (km)
  merged$distance <- mapply(function(o_lat, o_lon, d_lat, d_lon) {
    if (any(is.na(c(o_lat, o_lon, d_lat, d_lon)))) return(NA_real_)
    distHaversine(c(o_lon, o_lat), c(d_lon, d_lat)) / 1000
  }, merged$origin_lat, merged$origin_lon,
  merged$destination_lat, merged$destination_lon)
  
  # Normalized service level from TPT
  tpt <- as.numeric(merged$TPT)
  tpt_min <- min(tpt, na.rm = TRUE)
  tpt_max <- max(tpt, na.rm = TRUE)
  merged$svc_norm <- if (tpt_max == tpt_min) 1.0 else (tpt_max - tpt) / (tpt_max - tpt_min)
  
  merged$risk_score <- merged$delay_risk * merged$emission_cost * (1 - merged$svc_norm)
  
  merged
}

# Run once at startup (wrap in tryCatch so demo runs even without files)
merged_df <- tryCatch(load_and_prepare(), error = function(e) {
  message("Data files not found – using synthetic demo data. Error: ", e$message)
  set.seed(42)
  n <- 300
  countries <- c("USA", "China", "Germany", "India", "Brazil", "Japan")
  ports <- paste0("PORT", sprintf("%02d", 1:12))
  plants <- paste0("PLANT", sprintf("%02d", 1:5))
  data.frame(
    `Origin Port`      = sample(ports, n, TRUE),
    `Destination Port` = sample(ports, n, TRUE),
    `Plant Code`       = sample(plants, n, TRUE),
    origin_country     = sample(countries, n, TRUE),
    destination_country= sample(countries, n, TRUE),
    origin_lat         = runif(n, -60, 70),
    origin_lon         = runif(n, -150, 150),
    destination_lat    = runif(n, -60, 70),
    destination_lon    = runif(n, -150, 150),
    Weight             = runif(n, 100, 5000),
    emission_cost      = runif(n, 10, 500),
    risk_score         = runif(n, 0, 10),
    delay_risk         = sample(0:1, n, TRUE),
    distance           = runif(n, 100, 15000),
    month              = sample(1:12, n, TRUE),
    stringsAsFactors   = FALSE,
    check.names        = FALSE
  )
})

# ── 2. UI ──────────────────────────────────────────────────────────────────────

ui <- bs4DashPage(
  title = "Supply Chain Risk Dashboard",
  freshTheme = fresh::create_theme(
    fresh::bs4dash_vars(
      navbar_light_color       = "#fff",
      navbar_light_active_color= "#fff"
    )
  ),
  
  # ── Header ──────────────────────────────────────────────────────────────────
  header = bs4DashNavbar(
    title = bs4DashBrand(
      title = "Supply Chain Risk",
      color = "primary",
      image = NULL
    ),
    skin = "dark"
  ),
  
  # ── Sidebar ─────────────────────────────────────────────────────────────────
  sidebar = bs4DashSidebar(
    skin = "dark",
    status = "primary",
    bs4SidebarMenu(
      bs4SidebarMenuItem("Overview",      tabName = "overview",  icon = icon("globe")),
      bs4SidebarMenuItem("Geo Heatmap",   tabName = "heatmap",   icon = icon("map")),
      bs4SidebarMenuItem("Sankey Flow",   tabName = "sankey",    icon = icon("project-diagram")),
      bs4SidebarMenuItem("Network Graph", tabName = "network",   icon = icon("share-alt")),
      bs4SidebarMenuItem("Data Explorer", tabName = "data",      icon = icon("table"))
    ),
    hr(),
    div(style = "padding: 10px;",
        h6("Filters", style = "color:#ccc; margin-bottom:8px;"),
        selectInput("sel_countries", "Countries",
                    choices  = sort(unique(na.omit(merged_df$origin_country))),
                    selected = sort(unique(na.omit(merged_df$origin_country))),
                    multiple = TRUE, selectize = TRUE),
        sliderInput("risk_thresh", "Max Risk Score",
                    min   = 0,
                    max   = ceiling(max(merged_df$risk_score, na.rm = TRUE)),
                    value = ceiling(max(merged_df$risk_score, na.rm = TRUE)),
                    step  = 0.1),
        selectInput("sankey_metric", "Sankey Link Metric",
                    choices = c("Weight" = "total_weight",
                                "Emissions" = "total_emissions"))
    )
  ),
  
  # ── Body ────────────────────────────────────────────────────────────────────
  body = bs4DashBody(
    bs4TabItems(
      
      # ── Overview ──────────────────────────────────────────────────────────
      bs4TabItem(tabName = "overview",
                 fluidRow(
                   bs4ValueBoxOutput("vb_records",    width = 3),
                   bs4ValueBoxOutput("vb_countries",  width = 3),
                   bs4ValueBoxOutput("vb_avg_risk",   width = 3),
                   bs4ValueBoxOutput("vb_delay_pct",  width = 3)
                 ),
                 fluidRow(
                   bs4Card(title = "Risk Score by Country", width = 6, collapsible = TRUE,
                           plotlyOutput("plt_risk_country", height = 320)),
                   bs4Card(title = "Monthly Shipment Volume", width = 6, collapsible = TRUE,
                           plotlyOutput("plt_monthly", height = 320))
                 ),
                 fluidRow(
                   bs4Card(title = "Emission Cost vs Risk Score", width = 12, collapsible = TRUE,
                           plotlyOutput("plt_scatter", height = 300))
                 )
      ),
      
      # ── Geo Heatmap ───────────────────────────────────────────────────────
      bs4TabItem(tabName = "heatmap",
                 bs4Card(title = "Global Port Risk Density", width = 12,
                         collapsible = TRUE, maximizable = TRUE,
                         plotlyOutput("plt_geo", height = 550))
      ),
      
      # ── Sankey ────────────────────────────────────────────────────────────
      bs4TabItem(tabName = "sankey",
                 bs4Card(title = "Supply Chain Flow: Origin → Plant → Destination",
                         width = 12, collapsible = TRUE, maximizable = TRUE,
                         plotlyOutput("plt_sankey", height = 600))
      ),
      
      # ── Network ───────────────────────────────────────────────────────────
      bs4TabItem(tabName = "network",
                 bs4Card(title = "Port-Plant Network (edge = avg risk score)",
                         width = 12, collapsible = TRUE, maximizable = TRUE,
                         plotlyOutput("plt_network", height = 600))
      ),
      
      # ── Data Explorer ─────────────────────────────────────────────────────
      bs4TabItem(tabName = "data",
                 bs4Card(title = "Filtered Data Table", width = 12, collapsible = TRUE,
                         DTOutput("tbl_data"))
      )
    )
  ),
  
  footer = bs4DashFooter(
    left  = "Supply Chain Risk Dashboard",
    right = "Built with R Shiny + bs4Dash"
  )
)

# ── 3. SERVER ──────────────────────────────────────────────────────────────────

server <- function(input, output, session) {
  
  # ── Reactive filtered data ──────────────────────────────────────────────────
  fdf <- reactive({
    req(input$sel_countries, input$risk_thresh)
    merged_df %>%
      filter(origin_country %in% input$sel_countries,
             risk_score <= input$risk_thresh)
  })
  
  # ── Value boxes ─────────────────────────────────────────────────────────────
  output$vb_records <- renderbs4ValueBox({
    bs4ValueBox(nrow(fdf()), "Shipment Records",
                icon = icon("ship"), color = "primary")
  })
  output$vb_countries <- renderbs4ValueBox({
    bs4ValueBox(n_distinct(fdf()$origin_country), "Countries",
                icon = icon("flag"), color = "info")
  })
  output$vb_avg_risk <- renderbs4ValueBox({
    bs4ValueBox(round(mean(fdf()$risk_score, na.rm = TRUE), 2),
                "Avg Risk Score", icon = icon("exclamation-triangle"), color = "warning")
  })
  output$vb_delay_pct <- renderbs4ValueBox({
    pct <- round(100 * mean(fdf()$delay_risk, na.rm = TRUE), 1)
    bs4ValueBox(paste0(pct, "%"), "Delay Rate",
                icon = icon("clock"), color = "danger")
  })
  
  # ── Overview plots ──────────────────────────────────────────────────────────
  output$plt_risk_country <- renderPlotly({
    d <- fdf() %>%
      group_by(origin_country) %>%
      summarise(avg_risk = mean(risk_score, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(avg_risk)) %>% slice_head(n = 15)
    plot_ly(d, x = ~reorder(origin_country, avg_risk), y = ~avg_risk,
            type = "bar", marker = list(color = ~avg_risk, colorscale = "Viridis")) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Avg Risk Score"),
             showlegend = FALSE)
  })
  
  output$plt_monthly <- renderPlotly({
    d <- fdf() %>%
      group_by(month) %>%
      summarise(total_weight = sum(Weight, na.rm = TRUE), .groups = "drop")
    plot_ly(d, x = ~month, y = ~total_weight, type = "scatter", mode = "lines+markers",
            line = list(color = "#007bff", width = 2),
            marker = list(size = 6, color = "#007bff")) %>%
      layout(xaxis = list(title = "Month", tickvals = 1:12,
                          ticktext = month.abb),
             yaxis = list(title = "Total Weight"))
  })
  
  output$plt_scatter <- renderPlotly({
    plot_ly(fdf(), x = ~emission_cost, y = ~risk_score, color = ~origin_country,
            type = "scatter", mode = "markers",
            marker = list(size = 5, opacity = 0.6),
            hovertemplate = "Country: %{text}<br>Emission: %{x:.1f}<br>Risk: %{y:.2f}",
            text = ~origin_country) %>%
      layout(xaxis = list(title = "Emission Cost"),
             yaxis = list(title = "Risk Score"))
  })
  
  # ── Geo Heatmap ─────────────────────────────────────────────────────────────
  output$plt_geo <- renderPlotly({
    port_agg <- bind_rows(
      fdf() %>% group_by(lat = origin_lat, lon = origin_lon,
                         country = origin_country) %>%
        summarise(avg_risk = mean(risk_score, na.rm = TRUE),
                  total_shipments = sum(Weight, na.rm = TRUE), .groups = "drop"),
      fdf() %>% group_by(lat = destination_lat, lon = destination_lon,
                         country = destination_country) %>%
        summarise(avg_risk = mean(risk_score, na.rm = TRUE),
                  total_shipments = sum(Weight, na.rm = TRUE), .groups = "drop")
    ) %>%
      group_by(lat, lon, country) %>%
      summarise(avg_risk = mean(avg_risk, na.rm = TRUE),
                total_shipments = sum(total_shipments, na.rm = TRUE), .groups = "drop") %>%
      filter(!is.na(lat), !is.na(lon))
    
    plot_ly(port_agg,
            lat = ~lat, lon = ~lon,
            type = "scattergeo", mode = "markers",
            marker = list(
              size        = ~pmin(pmax(total_shipments / 500, 5), 40),
              color       = ~avg_risk,
              colorscale  = "Viridis",
              showscale   = TRUE,
              colorbar    = list(title = "Avg Risk Score"),
              opacity     = 0.8,
              line        = list(color = "white", width = 0.5)
            ),
            text = ~paste0("Country: ", country,
                           "<br>Avg Risk: ", round(avg_risk, 2),
                           "<br>Total Shipments: ", round(total_shipments, 0)),
            hoverinfo = "text") %>%
      layout(geo = list(showland = TRUE, landcolor = "#f0f0f0",
                        showocean = TRUE, oceancolor = "#cce5ff",
                        showcountries = TRUE, countrycolor = "#cccccc"),
             title = "Global Port Risk Density")
  })
  
  # ── Sankey Diagram ──────────────────────────────────────────────────────────
  output$plt_sankey <- renderPlotly({
    metric_col <- input$sankey_metric
    
    sk <- fdf() %>%
      group_by(`Origin Port`, `Plant Code`, `Destination Port`) %>%
      summarise(total_weight    = sum(Weight, na.rm = TRUE),
                total_emissions = sum(emission_cost, na.rm = TRUE),
                .groups = "drop")
    
    val <- sk[[metric_col]]
    
    nodes <- unique(c(sk$`Origin Port`, sk$`Plant Code`, sk$`Destination Port`))
    idx   <- setNames(seq_along(nodes) - 1L, nodes)
    
    sources <- c(idx[sk$`Origin Port`],    idx[sk$`Plant Code`])
    targets <- c(idx[sk$`Plant Code`],     idx[sk$`Destination Port`])
    values  <- c(val, val)
    
    node_colors <- ifelse(grepl("PORT",  nodes), "#4e79a7",
                          ifelse(grepl("PLANT", nodes), "#59a14f", "#f28e2b"))
    
    plot_ly(
      type = "sankey", orientation = "h",
      node = list(label = nodes, color = node_colors,
                  pad = 15, thickness = 20,
                  line = list(color = "black", width = 0.5)),
      link = list(source = sources, target = targets, value = values,
                  color = "rgba(100,100,100,0.3)")
    ) %>%
      layout(title = paste("Supply Chain Flow by",
                           ifelse(metric_col == "total_weight", "Weight", "Emissions")),
             font = list(size = 11))
  })
  
  # ── Network Graph ───────────────────────────────────────────────────────────
  output$plt_network <- renderPlotly({
    edges <- bind_rows(
      fdf() %>% group_by(from = `Origin Port`, to = `Plant Code`) %>%
        summarise(avg_risk = mean(risk_score, na.rm = TRUE),
                  total_weight = sum(Weight, na.rm = TRUE), .groups = "drop"),
      fdf() %>% group_by(from = `Plant Code`, to = `Destination Port`) %>%
        summarise(avg_risk = mean(risk_score, na.rm = TRUE),
                  total_weight = sum(Weight, na.rm = TRUE), .groups = "drop")
    )
    
    nodes <- unique(c(edges$from, edges$to))
    n     <- length(nodes)
    set.seed(42)
    # simple circle layout
    angles <- seq(0, 2 * pi, length.out = n + 1)[-(n + 1)]
    pos    <- data.frame(node = nodes,
                         x    = cos(angles),
                         y    = sin(angles),
                         stringsAsFactors = FALSE)
    
    r_min <- min(edges$avg_risk, na.rm = TRUE)
    r_max <- max(edges$avg_risk, na.rm = TRUE)
    edges$norm_risk <- if (r_max == r_min) 0.5 else
      (edges$avg_risk - r_min) / (r_max - r_min)
    
    # Build edge traces
    edge_traces <- lapply(seq_len(nrow(edges)), function(i) {
      p1 <- pos[pos$node == edges$from[i], ]
      p2 <- pos[pos$node == edges$to[i],   ]
      w  <- 0.5 + edges$norm_risk[i] * 4
      list(
        type = "scatter", mode = "lines",
        x = c(p1$x, p2$x, NA), y = c(p1$y, p2$y, NA),
        line = list(width = w,
                    color = grDevices::colorRampPalette(c("#00429d","#96ffea","#ff005e"))(100)[
                      max(1, round(edges$norm_risk[i] * 99 + 1))]),
        hoverinfo = "text",
        text = paste0(edges$from[i], " → ", edges$to[i],
                      "<br>Avg Risk: ", round(edges$avg_risk[i], 2),
                      "<br>Weight: ",   round(edges$total_weight[i], 0)),
        showlegend = FALSE
      )
    })
    
    node_color <- ifelse(grepl("PORT",  pos$node), "#4e79a7",
                         ifelse(grepl("PLANT", pos$node), "#59a14f", "#f28e2b"))
    
    node_trace <- list(
      type = "scatter", mode = "markers+text",
      x = pos$x, y = pos$y, text = pos$node,
      textposition = "top center",
      marker = list(size = 14, color = node_color,
                    line = list(color = "white", width = 1.5)),
      hoverinfo = "text",
      showlegend = FALSE
    )
    
    plotly_build(
      plot_ly() %>%
        add_traces(data = edge_traces) %>%
        add_trace(type = node_trace$type, mode = node_trace$mode,
                  x = node_trace$x, y = node_trace$y,
                  text = node_trace$text, textposition = node_trace$textposition,
                  marker = node_trace$marker, hoverinfo = "text",
                  showlegend = FALSE) %>%
        layout(xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
               yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
               title = "Port-Plant Network Graph")
    )
  })
  
  # ── Data Table ──────────────────────────────────────────────────────────────
  output$tbl_data <- renderDT({
    cols <- c("Origin Port", "Destination Port", "Plant Code",
              "origin_country", "Weight", "emission_cost",
              "risk_score", "delay_risk", "distance", "month")
    cols_avail <- intersect(cols, colnames(fdf()))
    datatable(fdf()[, cols_avail],
              options = list(pageLength = 15, scrollX = TRUE),
              filter  = "top", rownames = FALSE) %>%
      formatRound(columns = intersect(c("emission_cost","risk_score","distance"),
                                      cols_avail), digits = 2)
  })
}

# ── 4. RUN ────────────────────────────────────────────────────────────────────
shinyApp(ui, server)
