## app.R ##
library(tidyverse)
library(httr)
library(jsonlite)
library(ggplot2)
library(billboarder)
library(bslib)
library(shinyWidgets)
library(plotly)
library(ggwordcloud)
library(tm)
library(shinydashboard)
library(tigris)
library(leaflet)
library(tidyquant)
library(bsicons)
library(timevis)
library(htmltools)
library(lubridate)

# get resume
url <- "http://10.0.0.60:8080/api/v2/tables/myxu0k9p8tam1pv/records"
headers <- c({"xc-token" = "Pn5R2wT0ImJax1sR6BaPzIiS-r1yHRB_JQl8gHs0"})

response  <- GET(url, add_headers("xc-token" = "Pn5R2wT0ImJax1sR6BaPzIiS-r1yHRB_JQl8gHs0"))
data <- fromJSON(rawToChar(response$content))

resume_table <- data$list
resume_table <- resume_table %>% separate(`Geo data`,sep=";",c("lat","lng"))
resume_table <- resume_table %>% mutate_at(vars(lat,lng), as.numeric)

timeline_table <- resume_table %>% select(1,4,5,6,7,8)

timeline_table <- data.frame(id = timeline_table$Id,
                             start = timeline_table$`Start Date`,
                             end = timeline_table$`End Date`,
                             #content = timeline_table$Title
                             group = c(1,2,3,4,5,6)
)
timelineGroups <- data.frame(
  id = 1:6,
  content = paste0(
    "<b>",
    resume_table$Title,
    "</b><br>",
    resume_table$Company,
    "<br>",
    resume_table$Location
  )
)

# get stocks
getSymbols("TMO",
           from = "2024-08-01",
           to = today()
)
getSymbols("SPY",
           from = "2024-08-01",
           to = today())
stock_tmo <- data.frame(TMO$TMO.Adjusted) %>%
  rename("TMO" = "TMO.Adjusted") %>% 
  rownames_to_column(var = 'date')
stock_spy <- data.frame(SPY$SPY.Adjusted) %>% 
  rename("SPY" = "SPY.Adjusted") %>%
  rownames_to_column(var = 'date')

# seed
set.seed(43)
## Pull Data
url <- "http://10.0.0.60:8080/api/v2/tables/mha1vqfbanrt2y7/records"
response  <- GET(url, add_headers("xc-token" = "3-epMIsqNqXzGWHbjugpr_MAv9nH4ObLVemshmOE"))
data <- fromJSON(rawToChar(response$content))
jobs_table <- data$list

#Total Number of Applications
job_n <- nrow(jobs_table)

#type table
type_table <- jobs_table %>% group_by(Type = Type) %>% summarize(Count = n())

#by state
by_state = jobs_table %>% group_by(STUSPS = Location) %>% summarize(Applications = n())
state_map <- states(cb=T) %>% filter(STUSPS %in% by_state$STUSPS)
state_map <- merge(state_map,by_state, by = "STUSPS")

#job_val
job_val <- data.frame(values = job_n, categories = jobs_table$Status) %>% 
  group_by(categories) %>% summarize(count = n())

#world Cloud
create_wordcloud <- function(data, num_words = 100, background = "white") {
  
  # If text is provided, convert it to a dataframe of word frequencies
  if (is.character(data)) {
    corpus <- Corpus(VectorSource(data))
    corpus <- tm_map(corpus, tolower)
    corpus <- tm_map(corpus, removePunctuation)
    corpus <- tm_map(corpus, removeNumbers)
    tdm <- as.matrix(TermDocumentMatrix(corpus))
    data <- sort(rowSums(tdm), decreasing = TRUE)
    data <- data.frame(word = names(data), freq = as.numeric(data))
  }
  
  # Make sure a proper num_words is provided
  if (!is.numeric(num_words) || num_words < 3) {
    num_words <- 3
  }
  
  # Grab the top n most common words
  data <- head(data, n = num_words)
  if (nrow(data) == 0) {
    return(NULL)
  }
  return(data)
}
set.seed(43)
cloud_data <- create_wordcloud(jobs_table$Title) %>% 
  mutate(angle = 45 * sample(-2:2, n(), replace = TRUE, prob = c(1, 1, 4, 1, 1))) %>%
  filter(word != "food")


## UI 
ui <- dashboardPage(
  dashboardHeader(title = "Job Search Dashboard"),
  
  ## Sidebar
  dashboardSidebar(
    sidebarMenu(
      menuItem("Dashboard", tabName = "dashboard", icon = icon("dashboard")),
      menuItem("Resume Timeline", tabName = "timeline", icon = icon("timeline")),
      menuItem("Stock v Employment", tabName = "tmo_e", icon = icon("chart-column"))
    )
  ),
  
  ## Tab Content
  dashboardBody(
    tabItems(
      tabItem(tabName = "timeline",
        fluidRow(
          column(
            width = 12,
            card(timevisOutput("r_time")),
            verbatimTextOutput("timeline_text"),
            card(leafletOutput("job_map"))
          )
        )
      ),
      tabItem(tabName = "tmo_e",
        fluidRow(
          column(
            width = 12,
            align = "center",
            card(plotlyOutput("tmo_employ"))
          )
        ),
        br(),
        fluidRow(
          column(
            width = 12,
            align = "center",
            card(plotlyOutput("spy_employ"))
          )
        ),
      ),
      tabItem(tabName = "dashboard",
        layout_columns(
          value_box(
            title = "Total Job Applications",
            value = nrow(jobs_table),
            showcase = bsicons::bs_icon("file-earmark"),
            theme = "primary"
          ),
          value_box(
            title = "Responses Received",
            value = nrow(jobs_table %>% filter(CallBack > 0)),
            showcase = bsicons::bs_icon("telephone"),
            theme = "info"
          ),
          value_box(
            title = "Days of Job Searching",
            value = as.numeric(as.Date(today()) - as.Date("2025-07-29")),
            showcase = bsicons::bs_icon("calendar3"),
            theme = "warning"
          )
        ),
        br(),
        layout_columns(
          card(shinycssloaders::withSpinner(plotlyOutput("plpie"))),
          card(shinycssloaders::withSpinner(plotlyOutput("type_plot")))
        ),
        br(),
        layout_columns(
          card(shinycssloaders::withSpinner(leafletOutput("state_plot"))),
          card(shinycssloaders::withSpinner(plotOutput("cloud")))
        )
      )
    )
  )
)

server <- function(input, output, session) {
  ##observers
  observeEvent(input$r_time_selected, {
    temp_arr <- resume_table %>% filter(Id == input$r_time_selected)
    leafletProxy("job_map", session) %>% 
      setView(lng = temp_arr$lng,
              lat = temp_arr$lat,
              zoom=10)
  })
  ##outputs
  
  output$r_time <- renderTimevis({
    timevis(timeline_table,
            timelineGroups,
            options = list(align = "left")) %>%
      setWindow(
        "2017-09-01",
        today()
      )
  })
  output$plpie <- renderBillboarder({
    plot_ly(
      job_val,
      labels = ~categories,
      values = ~count
    ) %>%
      add_pie(hole = 0.6) %>%
      layout(
        showlegend = F,
        xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
        yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
        title = list(
          text = "Jobs Status",
          x = 0.2,
          y = 0.97,
          xanchor = 'center',
          yanchor =  'top'
        )
      )
  })
  output$job_map <- renderLeaflet({
    leaflet(options = leafletOptions(worldCopyJump = FALSE, continuousWorld=FALSE)) %>%
      addTiles() %>%
      addMarkers(
        data = resume_table,
        label = ~lapply(paste0("<center>",
                               resume_table$Title, "<br>",
                               resume_table$Company,"<br>",
                               resume_table$Location,
                               "</center>"
                               ),
                        htmltools::HTML)
      )
  })
  output$state_plot <- renderLeaflet({
    state_map %>%
      leaflet() %>%
      addTiles() %>%
      addPolygons(
        label = paste(
          state_map$NAME,
          " - ",
          "Applications:",
          state_map$Applications
        ),
        opacity = 1,
        fillOpacity = state_map$Applications / max(state_map$Applications),
        weight = 0
      )
  })
  
  output$type_plot <- renderPlotly({
    plot_ly(
      type_table,
      y = ~Count,
      x = ~Type,
      type = 'bar',
      color = ~Type,
      colors = 'Blues'
      ) %>%
      hide_legend() %>%
      layout(
        plot_bgcolor='rgba(0,0,0,0)',
        title = list(
          text = "Job Type",
          x = 0.5,
          y = 0.97,
          xanchor = 'center',
          yanchor =  'top'
        )
      )
  })
  
  output$spy_employ <- renderPlotly({
    plot_ly(
      stock_spy,
      type = 'scatter',
      mode = 'lines'
      ) %>%
      add_trace(
        x = ~date,
        y = ~SPY,
        name = "SPY",
        fill = 'tozeroy'
      ) %>%
      layout(
        showlegend=F,
        xaxis = list(zerolinecolor = '#ffff',
                     zerolinewidth = 2,
                     gridcolor = 'ffff'),
        yaxis = list(zerolinecolor = '#ffff',
                     zerolinewidth = 2,
                     gridcolor = 'ffff',
                     range = c(200,800)),
        plot_bgcolor='#e5ecf6', width = 900,
        shapes = list(
          list(
            type='rect',
            fillcolor = "green",
            line = list(color = "green"),
            opacity = 0.3,
            x0 = "2024-10-03",
            x1 = "2025-07-29",
            xref = "x",
            y0 = 0,
            y1 = 300,
            yref = "y"
          )
        ),
        annotations = list(
          list(
            x = "2024-10-03",
            y = 300,
            text = "Start",
            xanchor = "center",
            yanchor = "bottom",
            showarrow = FALSE
          ),
          list(
            x = "2025-07-20",
            y = 300,
            text = "End",
            xanchor = "left",
            yanchor = "bottom",
            showarrow = FALSE
          ),
          list(
            x = "2025-03-01",
            y = 300,
            text = "Employment Period (10/3/2024-7/29/2025)",
            xanchor = "center",
            yanchor = "bottom",
            showarrow = FALSE
          )
        ),
        title = list(
          text = "Employment Period & SPY Stock Price",
          x = 0.5,
          y = 0.98,
          xanchor = 'center',
          yanchor =  'top'
        )
      )
  })
  output$tmo_employ <- renderPlotly({
    plot_ly(
      stock_tmo,
      type = 'scatter',
      mode = 'lines',
      line = list(color = 'blue')) %>%
      add_trace(
        x = ~date,
        y = ~TMO,
        name = "TMO",
        fill = 'tozeroy',
        fillcolor = "rgba(0,0,255,0.3)"
      ) %>%
      layout(
        showlegend=F,
        xaxis = list(zerolinecolor = '#ffff',
                     zerolinewidth = 2,
                     gridcolor = 'ffff'),
        yaxis = list(zerolinecolor = '#ffff',
                     zerolinewidth = 2,
                     gridcolor = 'ffff',
                     range = c(200,800)),
        plot_bgcolor='#e5ecf6', width = 900,
        shapes = list(
          list(
            type='rect',
            fillcolor = "green",
            line = list(color = "green"),
            opacity = 0.3,
            x0 = "2024-10-03",
            x1 = "2025-07-29",
            xref = "x",
            y0 = 0,
            y1 = 300,
            yref = "y"
          )
        ),
        annotations = list(
          list(
            x = "2024-10-03",
            y = 300,
            text = "Start",
            xanchor = "center",
            yanchor = "bottom",
            showarrow = FALSE
          ),
          list(
            x = "2025-07-20",
            y = 300,
            text = "End",
            xanchor = "left",
            yanchor = "bottom",
            showarrow = FALSE
          ),
          list(
            x = "2025-03-01",
            y = 300,
            text = "Employment Period (10/3/2024-7/29/2025)",
            xanchor = "center",
            yanchor = "bottom",
            showarrow = FALSE
          )
        ),
        title = list(
          text = "Employment Period & TMO Price",
          x = 0.5,
          y = 0.98,
          xanchor = 'center',
          yanchor =  'top'
        )
      )
  })
  output$cloud <- renderPlot({
    ggplot(cloud_data, 
           aes(
             label = word,
             size = freq,
             color = factor(sample.int(10, nrow(cloud_data), replace = TRUE))
           )
    ) +
      geom_text_wordcloud_area(shape="diamond") +
      scale_size_area(max_size = 40, trans = power_trans(1/.4)) +
      theme_minimal() +
      theme(rect = element_rect(fill = "transparent")) +
      ggtitle("Titles Word Cloud") +
      theme(
        plot.title = element_text(
          size = 18,
          face = "bold",
          family = "Helvetica",
          hjust = 0.5,
          vjust = -5
        )
      )
  })
}

shinyApp(ui, server)
