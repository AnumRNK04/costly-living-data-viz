# app.R
library(shiny)
library(tidyverse)
library(tidycensus)
library(sf)
library(tigris)
library(viridis)
library(DT)
library(plotly)
library(janitor)
library(maps)
library(htmlwidgets)

options(tigris_use_cache = TRUE)

# --- Local CSV caching to reduce load time
local_csv <- "acs_rent_burden_2023.csv"
if (file.exists(local_csv)) {
  rent_data <- read.csv(local_csv, stringsAsFactors = FALSE) %>%
    
    as_tibble()
  using_local_csv <- TRUE
} else {
  using_local_csv <- FALSE
}

# --- Census API key

census_api_key("66865b7e5668c3cab8811b53aab8bbe870af83ac", install = FALSE, overwrite = FALSE)

# --- Fetch ACS data if local CSV not present or looks like GET_ACS wasn't saved
if (!using_local_csv) {
  rent_data <- get_acs(
    geography = "state",
    table = "B25070",
    year = 2023,
    survey = "acs5",
    output = "wide",
    geometry = FALSE
  )
  # Save a local copy (raw GET_ACS wide) for faster reloads next time
  tryCatch({
    write.csv(rent_data, local_csv, row.names = FALSE)
  }, error = function(e) {
    message("Warning: failed to save local CSV cache: ", e$message)
  })
}

# --- If rent_data came from local CSV that is already cleaned, some column names may differ.
# But we will proceed with the same clean-data pipeline used in the Rmd to ensure consistency.
# Clean and prepare data (exactly as the original code)
rent_clean <- rent_data %>%
  rename(
    total_renters = B25070_001E,
    rent_30_34 = B25070_007E,
    rent_35_39 = B25070_008E,
    rent_40_49 = B25070_009E,
    rent_50_plus = B25070_010E
  ) %>%
  mutate(
    cost_burdened = rent_30_34 + rent_35_39 + rent_40_49 + rent_50_plus,
    pct_cost_burdened = round((cost_burdened / total_renters) * 100, 1),
    pct_severely_burdened = round((rent_50_plus / total_renters) * 100, 1)
  ) %>%
  clean_names() %>%
  rename(NAME = name)

rent_clean <- rent_clean %>%
  mutate(
    state = NAME,
    region = case_when(
      NAME %in% c("Maine","New Hampshire","Vermont","Massachusetts","Rhode Island","Connecticut",
                  "New York","New Jersey","Pennsylvania") ~ "Northeast",
      NAME %in% c("Ohio","Indiana","Illinois","Michigan","Wisconsin",
                  "Minnesota","Iowa","Missouri","North Dakota","South Dakota","Nebraska","Kansas") ~ "Midwest",
      NAME %in% c("Delaware","Maryland","District of Columbia","Virginia","West Virginia",
                  "North Carolina","South Carolina","Georgia","Florida","Kentucky","Tennessee","Alabama","Mississippi",
                  "Arkansas","Louisiana","Texas","Oklahoma") ~ "South",
      TRUE ~ "West"
    )
  )

# Save cleaned CSV as well for faster later loads
tryCatch({
  write.csv(rent_clean, "acs_rent_burden_2023_clean.csv", row.names = FALSE)
}, error = function(e) {
  message("Warning: failed to write cleaned CSV: ", e$message)
})

# Prepare region dataset and map geometry (unchanged code)
rent_region <- rent_clean %>%
  mutate(
    tooltip = paste0(
      "<b>", NAME, "</b><br>",
      "Region: ", region, "<br>",
      "Total renters: ", format(total_renters, big.mark = ","), "<br>",
      "% Cost Burdened (>30%): ", pct_cost_burdened, "%<br>",
      "% Severely Burdened (>50%): ", pct_severely_burdened, "%"
    )
  )

us_map <- tigris::states(cb = TRUE) %>% filter(!STUSPS %in% c("AK","HI","PR"))
map_data <- us_map %>% left_join(rent_region, by = c("NAME" = "NAME"))

# ----------------------------
# UI: Tabs grouped by person
# ----------------------------
ui <- fluidPage(
  titlePanel("CostOfLiving_WAxData — Rent Burden (ACS 2023)"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectInput("state_select", "Select state:", choices = sort(rent_clean$NAME), selected = "Washington"),
      selectInput("region_select", "Select region (for region plots):", choices = c("All", unique(rent_clean$region)), selected = "All"),
      selectInput("compare_a", "Compare: State A", choices = sort(rent_clean$NAME), selected = "Washington"),
      selectInput("compare_b", "Compare: State B", choices = sort(rent_clean$NAME), selected = "California"),
      checkboxInput("show_labels", "Show state labels on choropleth", value = TRUE),
      hr(),
      downloadButton("download_csv", "Download cleaned CSV"),
      br(), br(),
      # Generic download group for plots (will be used by server for plotting downloads)
      helpText("Downloads: for interactive plots that are ggplot->ggplotly, use 'Download PNG (static)'."),
      uiOutput("download_buttons_ui")
    ),
    mainPanel(
      width = 9,
      tabsetPanel(type = "tabs",
                  tabPanel("Laila — State-level",
                           fluidRow(column(12, h4("Map (choropleth)"))),
                           fluidRow(column(12, plotlyOutput("map_plot", height = "650px"))),
                           fluidRow(column(12, h4("Scatter: Cost vs Severe")), column(12, plotlyOutput("scatter_cost_severe", height = "520px"))),
                           fluidRow(column(12, h4("Ranking by Severe (>50%)")), column(12, plotlyOutput("ranking_severe", height = "720px")))
                  ),
                  tabPanel("Anum — Regional",
                           fluidRow(column(12, h4("Regional Faceted Map")), column(12, plotlyOutput("regional_map", height = "720px"))),
                           fluidRow(column(12, h4("Regional Averages (bar)")), column(12, plotlyOutput("regional_bar", height = "520px"))),
                           fluidRow(column(12, h4("Regional Scatter (trend)")), column(12, plotlyOutput("regional_scatter", height = "520px")))
                  ),
                  tabPanel("Ankita — Distribution & Boxplots",
                           fluidRow(column(12, h4("Boxplot & Distribution")), column(12, plotlyOutput("box_and_dist", height = "520px"))),
                           fluidRow(column(12, h4("Regional jitter + averages")), column(12, plotlyOutput("p_q7_detail", height = "520px"))),
                           fluidRow(column(12, h4("Overall vs Severe (medians)")), column(12, plotlyOutput("p_q8", height = "520px")))
                  ),
                  tabPanel("Compare States", 
                           fluidRow(column(12, h4("Comparison: two states side-by-side"))),
                           fluidRow(column(6, plotOutput("compare_a_plot", height = "360px")), column(6, plotOutput("compare_b_plot", height = "360px"))),
                           fluidRow(column(12, h5("Comparison data table")), column(12, DTOutput("compare_table")))
                  ),
                  tabPanel("Data Table", DTOutput("data_table", height = "520px"))
      )
    )
  )
)

# ----------------------------
# Server: wrap original plot code inside render* functions (unaltered)
# ----------------------------
server <- function(input, output, session) {
  
  # Download cleaned CSV
  output$download_csv <- downloadHandler(
    filename = function() { "acs_rent_burden_2023_clean.csv" },
    content = function(file) {
      write.csv(rent_clean, file, row.names = FALSE)
    }
  )
  
  # dynamic download buttons for available plots
  output$download_buttons_ui <- renderUI({
    tagList(
      downloadButton("download_map_png", "Download Map PNG (static)"),
      downloadButton("download_scatter_png", "Download Scatter PNG (static)"),
      downloadButton("download_ranking_png", "Download Ranking PNG (static)"),
      downloadButton("download_regional_map_png", "Download Regional Map PNG (static)"),
      downloadButton("download_regional_bar_html", "Download Regional Bar (interactive HTML)"),
      downloadButton("download_regional_scatter_png", "Download Regional Scatter PNG (static)"),
      downloadButton("download_box_and_dist_png", "Download Box & Dist PNG (static)"),
      downloadButton("download_p_q7_detail_png", "Download Jitter+Avg PNG (static)"),
      downloadButton("download_p_q8_png", "Download Overall vs Severe PNG (static)")
    )
  })
  
  # reactive subset by region (or all) used in some plots
  region_filtered <- reactive({
    if (input$region_select == "All") {
      rent_region
    } else {
      rent_region %>% filter(region == input$region_select)
    }
  })
  
  # ---------------- Map (choropleth) - Laila (original code wrapped) ----------------
  output$map_plot <- renderPlotly({
    rent_map <- rent_clean %>%
      mutate(
        tooltip = paste0(
          "State: ", NAME,
          "<br>Total renters: ", total_renters,
          "<br>% Cost Burdened (>30%): ", pct_cost_burdened, "%",
          "<br>% Severely Burdened (>50%): ", pct_severely_burdened, "%"
        )
      )
    
    states_sf <- states(cb = TRUE) %>% filter(!STUSPS %in% c("AK", "HI", "PR"))
    
    map_data_local <- states_sf %>% left_join(rent_map, by = c("NAME" = "NAME"))
    
    p <- ggplot(map_data_local) +
      geom_sf(aes(fill = pct_cost_burdened, text = tooltip),
              color = "white", size = 0.3) +
      { if (input$show_labels) geom_sf_text(aes(label = STUSPS), size = 3, color = "white") else NULL } +
      scale_fill_viridis_c(option = "inferno") +
      coord_sf(xlim = c(-125, -66), ylim = c(24, 50), expand = FALSE) +
      labs(
        title    = "Rent Burden Across U.S. States (2023)",
        subtitle = "Paying More Than 30% of Income on Rent",
        fill     = "% Cost Burdened"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        axis.text  = element_blank(),
        axis.title = element_blank(),
        axis.ticks = element_blank()
      )
    
    ggplotly(p, tooltip = "text")
  })
  
  # Save underlying ggplot for map for PNG downloads
  map_gg <- reactive({
    rent_map <- rent_clean %>%
      mutate(
        tooltip = paste0(
          "State: ", NAME,
          "<br>Total renters: ", total_renters,
          "<br>% Cost Burdened (>30%): ", pct_cost_burdened, "%",
          "<br>% Severely Burdened (>50%): ", pct_severely_burdened, "%"
        )
      )
    states_sf <- states(cb = TRUE) %>% filter(!STUSPS %in% c("AK", "HI", "PR"))
    map_data_local <- states_sf %>% left_join(rent_map, by = c("NAME" = "NAME"))
    p <- ggplot(map_data_local) +
      geom_sf(aes(fill = pct_cost_burdened),
              color = "white", size = 0.3) +
      geom_sf_text(aes(label = STUSPS), size = 3, color = "white") +
      scale_fill_viridis_c(option = "inferno") +
      coord_sf(xlim = c(-125, -66), ylim = c(24, 50), expand = FALSE) +
      labs(
        title    = "Rent Burden Across U.S. States (2023)",
        subtitle = "Paying More Than 30% of Income on Rent",
        fill     = "% Cost Burdened"
      ) +
      theme_minimal(base_size = 14) +
      theme(axis.text  = element_blank(), axis.title = element_blank(), axis.ticks = element_blank())
    p
  })
  
  # ---------- State-level bar (single state) - Laila (original code wrapped) ----------
  output$state_bar <- renderPlot({
    st <- input$state_select
    dat <- rent_clean %>% filter(NAME == st)
    
    # Note: original Rmd used a single-column bar showing pct_cost_burdened; to match original behavior
    # we use almost identical plotting code but also plot severe burden as overlay (kept visually similar).
    ggplot(dat, aes(x = NAME, y = pct_cost_burdened)) +
      geom_col(fill = "steelblue") +
      geom_col(aes(y = pct_severely_burdened), fill = "darkorange", width = 0.4, alpha = 0.9) +
      labs(title = paste0("Rent Burden in ", st),
           subtitle = "% Cost Burdened (>30%) and % Severely Burdened (>50%)",
           x = "", y = "Percent") +
      theme_minimal(base_size = 14)
  })
  
  # Save underlying ggplot for state bar for PNG downloads
  state_bar_gg <- reactive({
    st <- input$state_select
    dat <- rent_clean %>% filter(NAME == st)
    ggplot(dat, aes(x = NAME, y = pct_cost_burdened)) +
      geom_col(fill = "steelblue") +
      geom_col(aes(y = pct_severely_burdened), fill = "darkorange", width = 0.4, alpha = 0.9) +
      labs(title = paste0("Rent Burden in ", st),
           subtitle = "% Cost Burdened (>30%) and % Severely Burdened (>50%)",
           x = "", y = "Percent") +
      theme_minimal(base_size = 14)
  })
  
  # ---------- Scatter: cost vs severe (states) - Laila (original code wrapped) ----------
  output$scatter_cost_severe <- renderPlotly({
    p <- ggplot(rent_clean, aes(x = pct_cost_burdened, y = pct_severely_burdened,
                                text = paste0("<b>", NAME, "</b><br>",
                                              "% Cost Burdened: ", pct_cost_burdened, "%<br>",
                                              "% Severely Burdened: ", pct_severely_burdened, "%")) ) +
      geom_point(aes(color = region), size = 3, alpha = 0.8) +
      geom_smooth(method = "lm", se = FALSE, color = "black") +
      labs(title = "Relationship Between Cost Burden (>30%) and Severe Rent Burden (>50%)",
           x = "% Paying >30% of Income on Rent", y = "% Paying >50% of Income on Rent", color = "Region") +
      theme_minimal(base_size = 13)
    ggplotly(p, tooltip = "text")
  })
  
  scatter_gg <- reactive({
    ggplot(rent_clean, aes(x = pct_cost_burdened, y = pct_severely_burdened)) +
      geom_point(aes(color = region), size = 3, alpha = 0.8) +
      geom_smooth(method = "lm", se = FALSE, color = "black") +
      labs(title = "Relationship Between Cost Burden (>30%) and Severe Rent Burden (>50%)",
           x = "% Paying >30% of Income on Rent", y = "% Paying >50% of Income on Rent", color = "Region") +
      theme_minimal(base_size = 13)
  })
  
  # ---------- Ranking by severe burden (>50%) - Laila (original code wrapped) ----------
  output$ranking_severe <- renderPlotly({
    ordered <- rent_clean %>% arrange(pct_severely_burdened) %>% mutate(NAME = factor(NAME, levels = NAME))
    p <- ggplot(ordered, aes(x = pct_severely_burdened, y = NAME, text = paste0("<b>", NAME, "</b><br>% Severely Burdened: ", pct_severely_burdened, "%"))) +
      geom_col(aes(fill = pct_severely_burdened), width = 0.7) +
      scale_fill_gradient(low = "#C7F9CC", high = "#9B5DE5", name = "% Severely Burdened") +
      labs(title = "Ranking of States by Severe Rent Burden (>50% of Income)", x = "% Severely Burdened", y = "State") +
      theme_minimal(base_size = 12) +
      theme(axis.text.y = element_text(size = 7))
    ggplotly(p, tooltip = "text", height = 720)
  })
  
  ranking_gg <- reactive({
    ordered <- rent_clean %>% arrange(pct_severely_burdened) %>% mutate(NAME = factor(NAME, levels = NAME))
    ggplot(ordered, aes(x = pct_severely_burdened, y = NAME)) +
      geom_col(aes(fill = pct_severely_burdened), width = 0.7) +
      scale_fill_gradient(low = "#C7F9CC", high = "#9B5DE5", name = "% Severely Burdened") +
      labs(title = "Ranking of States by Severe Rent Burden (>50% of Income)", x = "% Severely Burdened", y = "State") +
      theme_minimal(base_size = 12) +
      theme(axis.text.y = element_text(size = 7))
  })
  
  # ---------- Regional faceted map - Anum (original code wrapped) ----------
  output$regional_map <- renderPlotly({
    region_order <- rent_region %>% group_by(region) %>% summarise(avg = mean(pct_cost_burdened)) %>% arrange(desc(avg)) %>% pull(region)
    map_data$region <- factor(map_data$region, levels = region_order)
    
    p <- ggplot(map_data %>%
                  filter(!is.na(region))) +
      geom_sf(aes(fill = pct_cost_burdened, text = tooltip), color = "white", size = 0.3) +
      scale_fill_viridis_c(name = "% Cost Burdened", option = "inferno", limits = c(30, 60)) +
      facet_wrap(~ region, ncol = 2) +
      labs(title = "Rent Burden Across U.S. Regions (2023)", subtitle = "Darker colors = higher percentage of renters paying >30% of income") +
      theme_minimal() +
      theme(axis.text = element_blank(), strip.text = element_text(face = "bold", size = 14), plot.title = element_text(face = "bold", size = 20, hjust = 0.5), plot.subtitle = element_text(size = 14, hjust = 0.5), legend.position = "bottom", legend.key.width = unit(2, "cm"), strip.background = element_rect(fill = "lightgray"))
    ggplotly(p, tooltip = "text", height = 720) %>% layout(margin = list(t = 80))
  })
  
  regional_map_gg <- reactive({
    region_order <- rent_region %>% group_by(region) %>% summarise(avg = mean(pct_cost_burdened)) %>% arrange(desc(avg)) %>% pull(region)
    map_data$region <- factor(map_data$region, levels = region_order)
    p <- ggplot(map_data) +
      geom_sf(aes(fill = pct_cost_burdened), color = "white", size = 0.3) +
      scale_fill_viridis_c(name = "% Cost Burdened", option = "inferno", limits = c(30, 60)) +
      facet_wrap(~ region, ncol = 2) +
      labs(title = "Rent Burden Across U.S. Regions (2023)", subtitle = "Darker colors = higher percentage of renters paying >30% of income") +
      theme_minimal() +
      theme(axis.text = element_blank(), strip.text = element_text(face = "bold", size = 14), plot.title = element_text(face = "bold", size = 20, hjust = 0.5), plot.subtitle = element_text(size = 14, hjust = 0.5), legend.position = "bottom", legend.key.width = unit(2, "cm"), strip.background = element_rect(fill = "lightgray"))
    p
  })
  
  # ---------- Regional averages bar (plotly native) - Anum (updated: NA removed) ----------
  output$regional_bar <- renderPlotly({
    region_stats <- rent_region %>%
      st_drop_geometry() %>%
      filter(!is.na(region)) %>%
      group_by(region) %>%
      summarise(avg_burden = round(mean(pct_cost_burdened, na.rm = TRUE),1),
                min_burden = round(min(pct_cost_burdened, na.rm = TRUE),1),
                max_burden = round(max(pct_cost_burdened, na.rm = TRUE),1),
                states = n()) %>%
      arrange(desc(avg_burden)) %>%
      mutate(bar_tooltip = paste0("<b>", region, "</b><br>Average: ", avg_burden, "%<br>Range: ", min_burden, "% - ", max_burden, "%"))
    
    # Assign explicit color vector using viridis
    region_colors <- viridis::viridis(4)  # 4 regions
    names(region_colors) <- sort(unique(region_stats$region))  # match region names
    
    fig <- plot_ly(
      region_stats,
      x = ~reorder(region, -avg_burden),
      y = ~avg_burden,
      type = "bar",
      text = ~bar_tooltip,
      hoverinfo = "text",
      marker = list(color = region_colors[region_stats$region], line = list(color = "white", width = 1))
    ) %>%
      layout(
        title = list(text = "<b>Average Rent Burden by Region</b>", x = 0.5),
        xaxis = list(title = "Region"),
        yaxis = list(title = "Average % Cost Burdened", range = c(0, 55)),
        showlegend = FALSE
      ) %>%
      add_annotations(
        text = ~paste0(avg_burden, "%"),
        x = ~reorder(region, -avg_burden),
        y = ~avg_burden,
        yshift = 10,
        showarrow = FALSE,
        font = list(size = 12, color = "black")
      )
    
    fig
  })
  
  
  # Download Handler
  output$download_regional_bar_html <- downloadHandler(
    filename = function() { "regional_bar.html" },
    content = function(file) {
      region_stats <- rent_region %>%
        st_drop_geometry() %>%
        filter(!is.na(region)) %>%          # << REMOVE NA REGION
        group_by(region) %>%
        summarise(avg_burden = round(mean(pct_cost_burdened, na.rm = TRUE),1),
                  min_burden = round(min(pct_cost_burdened, na.rm = TRUE),1),
                  max_burden = round(max(pct_cost_burdened, na.rm = TRUE),1),
                  states = n()) %>%
        arrange(desc(avg_burden)) %>%
        mutate(bar_tooltip = paste0("<b>", region, "</b><br>Average: ", avg_burden, "%<br>Range: ", min_burden, "% - ", max_burden, "%"))
      
      fig <- plot_ly(region_stats,
                     x = ~reorder(region, -avg_burden),
                     y = ~avg_burden,
                     type = "bar",
                     text = ~bar_tooltip,
                     hoverinfo = "text") %>%
        layout(title = list(text = "<b>Average Rent Burden by Region</b>", x = 0.5),
               xaxis = list(title = "Region"),
               yaxis = list(title = "Average % Cost Burdened", range = c(0, 55)))
      
      fig <- fig %>% add_annotations(
        text = ~paste0(avg_burden, "%"),
        x = ~reorder(region, -avg_burden),
        y = ~avg_burden,
        yshift = 10,
        showarrow = FALSE
      )
      
      htmlwidgets::saveWidget(as_widget(fig), file)
    }
  )
  
  # ---------- Regional scatter with trend lines - Anum (original code wrapped) ----------
  output$regional_scatter <- renderPlotly({
    scatter_data <- rent_region %>% st_drop_geometry()
    p <- ggplot(scatter_data, aes(
      x = pct_cost_burdened,
      y = pct_severely_burdened,
      color = region,
      text = paste0("<b>", NAME, "</b><br>Region: ", region,
                    "<br>Cost: ", pct_cost_burdened,
                    "%<br>Severe: ", pct_severely_burdened, "%")
    )) +
      geom_point(size = 3, alpha = 0.9) +
      # ❌ removed geom_smooth() 
      scale_color_viridis_d() +
      labs(title = "Regional Analysis: Cost Burden vs Severe Burden",
           x = "% Cost Burdened", y = "% Severely Burdened") +
      theme_minimal(base_size = 13)
    
    ggplotly(p, tooltip = "text") %>% layout(margin = list(t = 80))
  })
  
  regional_scatter_gg <- reactive({
    scatter_data <- rent_region %>% st_drop_geometry()
    ggplot(scatter_data, aes(
      x = pct_cost_burdened,
      y = pct_severely_burdened,
      color = region
    )) +
      geom_point(size = 3, alpha = 0.9) +
      # ❌ removed geom_smooth()
      scale_color_viridis_d() +
      labs(title = "Regional Analysis: Cost Burden vs Severe Burden",
           x = "% Cost Burdened", y = "% Severely Burdened") +
      theme_minimal(base_size = 13)
  })
  
  # ---------- Boxplot and distribution (Ankita) ----------
  output$box_and_dist <- renderPlotly({
    df_nogeo <- rent_region %>% st_drop_geometry()
    
    # Create boxplot with custom tooltip
    p_box <- ggplot(df_nogeo, aes(x = region, y = pct_cost_burdened, fill = region)) +
      geom_boxplot(alpha = 0.8, outlier.alpha = 0.6) +
      scale_fill_viridis_d() +
      labs(title = "Rent Burden by US Census Region", x = "Region", y = "% Cost-Burdened") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "none")
    
    p_boxly <- ggplotly(p_box, tooltip = "y") %>%
      layout(hovermode = "closest")
    
    # Create distribution data
    rent_dist <- rent_clean %>%
      mutate(
        burden_category = case_when(
          pct_cost_burdened < 35 ~ "Low Burden (<35%)",
          pct_cost_burdened < 45 ~ "Moderate Burden (35-45%)",
          pct_cost_burdened < 55 ~ "High Burden (45-55%)",
          TRUE ~ "Very High Burden (>=55%)"
        ),
        burden_category = factor(
          burden_category, 
          levels = c("Low Burden (<35%)", "Moderate Burden (35-45%)", 
                     "High Burden (45-55%)", "Very High Burden (>=55%)")
        )
      ) %>%
      count(burden_category, .drop = FALSE)
    
    # Create bar chart
    p_dist <- plot_ly(
      rent_dist, 
      x = ~burden_category, 
      y = ~n, 
      type = "bar",
      marker = list(color = viridis(4)),
      text = ~paste0(n, " states"),
      hovertemplate = paste0("<b>%{x}</b><br>", "Number of States: %{y}<extra></extra>")
    ) %>%
      layout(
        title = list(text = "<b>Distribution of Rent Burden Categories</b>", x = 0.5),
        xaxis = list(title = "Category", tickangle = -15),
        yaxis = list(title = "Number of States")
      )
    
    # Combine plots
    subplot(
      p_boxly, 
      p_dist, 
      nrows = 2, 
      heights = c(0.6, 0.4), 
      shareX = FALSE, 
      titleY = TRUE,
      margin = 0.05
    ) %>%
      layout(
        title = list(text = "<b>Rent Burden Analysis</b>", x = 0.5, y = 0.98),
        showlegend = FALSE
      )
  })
  
  box_and_dist_gg <- reactive({
    df_nogeo <- rent_region %>% st_drop_geometry()
    
    gg <- ggplot(df_nogeo, aes(x = region, y = pct_cost_burdened, fill = region)) +
      geom_boxplot(alpha = 0.8, outlier.alpha = 0.6) +
      scale_fill_viridis_d() +
      labs(
        title = "Rent Burden by US Census Region",
        subtitle = "Distribution of % of renters paying >30% of income on rent (ACS 2019-2023)",
        x = "Region", 
        y = "% Cost-Burdened"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.title = element_text(face = "bold"),
        legend.position = "none"
      )
    
    gg
  })
  
  # ---------- p_q7_detail (jitter + region averages) - Ankita original code ----------
  output$p_q7_detail <- renderPlotly({
    rent_region_nogeo <- rent_region %>% st_drop_geometry()
    
    region_summary <- rent_region_nogeo %>%
      group_by(region) %>%
      summarize(avg_burden = mean(pct_cost_burdened, na.rm = TRUE), .groups = "drop")
    
    p_q7_detail <- ggplot() +
      geom_jitter(
        data = rent_region_nogeo,
        aes(
          x = region,
          y = pct_cost_burdened,
          color = region,
          text = paste(
            "State:", NAME,
            "\nRegion:", region,
            "\n% Cost-burdened:", pct_cost_burdened
          )
        ),
        width = 0.15, size = 2.5, alpha = 0.9
      ) +
      geom_point(
        data = region_summary,
        aes(
          x = region,
          y = avg_burden,
          text = paste(
            "Region:", region,
            "\nAverage % cost-burdened:", round(avg_burden, 1)
          )
        ),
        size = 5, color = "black"
      ) +
      geom_line(
        data = region_summary,
        aes(x = region, y = avg_burden, group = 1),
        linewidth = 1, color = "black"
      ) +
      labs(
        title = "Rent Burden Across U.S. Regions and States",
        subtitle = "Points show states; black markers show regional averages (ACS 2019–2023)",
        x = "Census Region",
        y = "% of Renters Cost-Burdened (>30%)",
        color = "Region"
      ) +
      scale_color_viridis_d() +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(face = "bold"), axis.text.x = element_text(angle = 15, hjust = 1))
    
    ggplotly(p_q7_detail, tooltip = "text")
  })
  
  p_q7_detail_gg <- reactive({
    rent_region_nogeo <- rent_region %>% st_drop_geometry()
    region_summary <- rent_region_nogeo %>%
      group_by(region) %>%
      summarize(avg_burden = mean(pct_cost_burdened, na.rm = TRUE), .groups = "drop")
    p_q7_detail <- ggplot() +
      geom_jitter(
        data = rent_region_nogeo,
        aes(x = region, y = pct_cost_burdened, color = region),
        width = 0.15, size = 2.5, alpha = 0.9
      ) +
      geom_point(data = region_summary, aes(x = region, y = avg_burden), size = 5, color = "black") +
      geom_line(data = region_summary, aes(x = region, y = avg_burden, group = 1), linewidth = 1, color = "black") +
      labs(title = "Rent Burden Across U.S. Regions and States", subtitle = "Points show states; black markers show regional averages (ACS 2019–2023)", x = "Census Region", y = "% of Renters Cost-Burdened (>30%)") +
      scale_color_viridis_d() +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(face = "bold"), axis.text.x = element_text(angle = 15, hjust = 1))
    p_q7_detail
  })
  
  # ---------- p_q8 (overall vs severe medians) - Ankita original code ----------
  output$p_q8 <- renderPlotly({
    rent_scatter <- rent_region %>% st_drop_geometry()
    
    region_avgs <- rent_scatter %>%
      group_by(region) %>%
      summarize(
        avg_cost_burdened = mean(pct_cost_burdened, na.rm = TRUE),
        avg_severe_burdened = mean(pct_severely_burdened, na.rm = TRUE),
        .groups = "drop"
      )
    
    med_cost <- median(rent_scatter$pct_cost_burdened, na.rm = TRUE)
    med_severe <- median(rent_scatter$pct_severely_burdened, na.rm = TRUE)
    
    p_q8 <- ggplot(
      rent_scatter,
      aes(
        x = pct_cost_burdened,
        y = pct_severely_burdened,
        color = region,
        text = paste(
          "State:", NAME,
          "Region", region,
          "% Cost-burdened (30%+):", pct_cost_burdened,
          "% Severely burdened (50%+):", pct_severely_burdened
        )
      )
    ) +
      geom_point(size = 3, alpha = 0.9) +
      geom_point(data = region_avgs,
                 aes(x = avg_cost_burdened,
                     y = avg_severe_burdened),
                 inherit.aes = FALSE,
                 size = 5,
                 shape = 21,
                 fill = "white",
                 color = "black") +
      geom_vline(xintercept = med_cost, color = "grey50") +
      geom_hline(yintercept = med_severe, color = "grey50") +
      scale_color_viridis_d() +
      labs(
        title = "Overall vs Severe Rent Burden Across States",
        subtitle = "Points = states; black circles = Regional Averages, dashed lines = Overall Medians (ACS 2019-2023)",
        x = "% of renters cost-burdened (>30% of income on rent)",
        y = "% of renters severely burdened (>50% of income on rent)"
      ) +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(face = "bold"))
    
    ggplotly(p_q8, tooltip = "text")
  })
  
  p_q8_gg <- reactive({
    rent_scatter <- rent_region %>% st_drop_geometry()
    region_avgs <- rent_scatter %>%
      group_by(region) %>%
      summarize(
        avg_cost_burdened = mean(pct_cost_burdened, na.rm = TRUE),
        avg_severe_burdened = mean(pct_severely_burdened, na.rm = TRUE),
        .groups = "drop"
      )
    med_cost <- median(rent_scatter$pct_cost_burdened, na.rm = TRUE)
    med_severe <- median(rent_scatter$pct_severely_burdened, na.rm = TRUE)
    
    p_q8 <- ggplot(
      rent_scatter,
      aes(x = pct_cost_burdened, y = pct_severely_burdened, color = region)
    ) +
      geom_point(size = 3, alpha = 0.9) +
      geom_point(data = region_avgs, aes(x = avg_cost_burdened, y = avg_severe_burdened), inherit.aes = FALSE, size = 5, shape = 21, fill = "white", color = "black") +
      geom_vline(xintercept = med_cost, color = "grey50") +
      geom_hline(yintercept = med_severe, color = "grey50") +
      scale_color_viridis_d() +
      labs(title = "Overall vs Severe Rent Burden Across States", subtitle = "Points = states; black circles = Regional Averages, dashed lines = Overall Medians (ACS 2019-2023)", x = "% of renters cost-burdened (>30% of income on rent)", y = "% of renters severely burdened (>50% of income on rent)") +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(face = "bold"))
    p_q8
  })
  
  # ---------- Compare states plots (simple side-by-side using original plot style) ----------
  output$compare_a_plot <- renderPlot({
    st <- input$compare_a
    dat <- rent_clean %>% filter(NAME == st)
    ggplot(dat, aes(x = NAME, y = pct_cost_burdened)) +
      geom_col(fill = "steelblue") +
      geom_col(aes(y = pct_severely_burdened), fill = "darkorange", width = 0.4, alpha = 0.9) +
      labs(title = paste0("Rent Burden in ", st),
           subtitle = "% Cost Burdened (>30%) and % Severely Burdened (>50%)",
           x = "", y = "Percent") +
      theme_minimal(base_size = 14)
  })
  
  output$compare_b_plot <- renderPlot({
    st <- input$compare_b
    dat <- rent_clean %>% filter(NAME == st)
    ggplot(dat, aes(x = NAME, y = pct_cost_burdened)) +
      geom_col(fill = "steelblue") +
      geom_col(aes(y = pct_severely_burdened), fill = "darkorange", width = 0.4, alpha = 0.9) +
      labs(title = paste0("Rent Burden in ", st),
           subtitle = "% Cost Burdened (>30%) and % Severely Burdened (>50%)",
           x = "", y = "Percent") +
      theme_minimal(base_size = 14)
  })
  
  output$compare_table <- renderDT({
    rent_clean %>%
      filter(NAME %in% c(input$compare_a, input$compare_b)) %>%
      select(NAME, total_renters, pct_cost_burdened, pct_severely_burdened) %>%
      datatable(options = list(pageLength = 5))
  })
  
  # ---------- Data table ----------
  output$data_table <- renderDT({
    datatable(rent_clean %>% select(NAME, state, region, total_renters, pct_cost_burdened, pct_severely_burdened),
              options = list(pageLength = 10, scrollX = TRUE))
  })
  
  # -----------------------
  # Download handlers for PNGs (attempt to ggsave the underlying ggplot objects)
  # For plotly-native plots we provide HTML download (see regional_bar above)
  # -----------------------
  
  # Helper: safe save ggplot to png
  safe_save_png <- function(ggobj, file, width = 12, height = 8, units = "in", dpi = 300) {
    tryCatch({
      ggsave(filename = file, plot = ggobj, width = width, height = height, units = units, dpi = dpi)
      TRUE
    }, error = function(e) {
      message("Error saving PNG: ", e$message)
      FALSE
    })
  }
  
  output$download_map_png <- downloadHandler(
    filename = function() { "map_plot.png" },
    content = function(file) {
      gg <- map_gg()
      if (!safe_save_png(gg, file)) {
        stop("Failed to save map PNG. Check server permissions or ggsave availability.")
      }
    }
  )
  
  output$download_scatter_png <- downloadHandler(
    filename = function() { "scatter_cost_severe.png" },
    content = function(file) {
      gg <- scatter_gg()
      if (!safe_save_png(gg, file)) {
        stop("Failed to save scatter PNG.")
      }
    }
  )
  
  output$download_ranking_png <- downloadHandler(
    filename = function() { "ranking_severe.png" },
    content = function(file) {
      gg <- ranking_gg()
      if (!safe_save_png(gg, file, width = 10, height = 14)) {
        stop("Failed to save ranking PNG.")
      }
    }
  )
  
  output$download_regional_map_png <- downloadHandler(
    filename = function() { "regional_map.png" },
    content = function(file) {
      gg <- regional_map_gg()
      if (!safe_save_png(gg, file, width = 12, height = 10)) {
        stop("Failed to save regional map PNG.")
      }
    }
  )
  
  output$download_regional_scatter_png <- downloadHandler(
    filename = function() { "regional_scatter.png" },
    content = function(file) {
      gg <- regional_scatter_gg()
      if (!safe_save_png(gg, file)) {
        stop("Failed to save regional scatter PNG.")
      }
    }
  )
  
  output$download_box_and_dist_png <- downloadHandler(
    filename = function() { "box_and_dist.png" },
    content = function(file) {
      gg <- box_and_dist_gg()
      if (!safe_save_png(gg, file, width = 10, height = 8)) {
        stop("Failed to save box & distribution PNG.")
      }
    }
  )
  
  output$download_p_q7_detail_png <- downloadHandler(
    filename = function() { "p_q7_detail.png" },
    content = function(file) {
      gg <- p_q7_detail_gg()
      if (!safe_save_png(gg, file, width = 10, height = 8)) {
        stop("Failed to save p_q7_detail PNG.")
      }
    }
  )
  
  output$download_p_q8_png <- downloadHandler(
    filename = function() { "p_q8.png" },
    content = function(file) {
      gg <- p_q8_gg()
      if (!safe_save_png(gg, file, width = 10, height = 8)) {
        stop("Failed to save p_q8 PNG.")
      }
    }
  )
  
} # end server

# Run app
shinyApp(ui = ui, server = server)

