# Sino Yoga on YouTube: Spikes vs. Staying Power
# Erika Barajas | IBM 6530 W10 Dashboards Assignment, Project 2
# Data: Sino Yoga YouTube Studio export (estimated revenue removed)

library(shiny)
library(bslib)
library(tidyverse)
library(janitor)
library(scales)
library(plotly)
library(zoo)

# ---- Data ----------------------------------------------------------------

# Short English labels for the top 5 videos (original titles are in Chinese)
video_labels <- c(
  "aqDW0UAgGAM" = "Foundation Class 1 (Part 1)",
  "63Nk0DDDLNY" = "Foundation Class 1 (Part 2)",
  "tRyIK6PawTU" = "Foundation Class 6",
  "1Cx6I6jdlU8" = "Annual Gathering: Day 1 Practice",
  "EgI2CLYiZxI" = "May 15 Livestream Replay"
)

# Daily views for the top 5 videos
video_daily <- read_csv("data/chart_data.csv", show_col_types = FALSE) |>
  clean_names() |>
  mutate(
    views = replace_na(views, 0),
    video = unname(video_labels[content])
  ) |>
  arrange(video, date) |>
  group_by(video) |>
  mutate(
    avg7 = rollmeanr(views, k = 7, fill = NA),
    cumulative = cumsum(views)
  ) |>
  ungroup()

# Daily views for the whole channel (no views before the first upload in July 2025)
channel_daily <- read_csv("data/totals.csv", show_col_types = FALSE) |>
  clean_names() |>
  filter(date >= as.Date("2025-07-01")) |>
  arrange(date) |>
  mutate(
    avg7 = rollmeanr(views, k = 7, fill = NA),
    cumulative = cumsum(views)
  )

# One row per video, with content types based on the video title
videos <- read_csv("data/table_data.csv", show_col_types = FALSE) |>
  clean_names() |>
  filter(content != "Total") |>
  mutate(
    publish_date = mdy(video_publish_time),
    duration_min = duration / 60,
    content_type = case_when(
      str_detect(video_title, "基礎課|基础课|Foundation Class") ~ "Foundation Classes",
      str_detect(video_title, "感恩年會|感恩年会") ~ "Annual Gathering",
      str_detect(video_title, "直播|Live") ~ "Livestreams",
      str_detect(video_title, "21天|悅汁|悦汁") ~ "21-Day Detox Program",
      duration <= 180 ~ "Shorts (3 min or less)",
      TRUE ~ "Other"
    )
  )

# Choices used in the inputs
metric_choices <- c(
  "Daily views" = "views",
  "7-day average" = "avg7",
  "Cumulative views" = "cumulative"
)

compare_vars <- c(
  "Views" = "views",
  "Watch time (hours)" = "watch_time_hours",
  "Subscribers gained" = "subscribers",
  "Impressions" = "impressions",
  "Click-through rate (%)" = "impressions_click_through_rate_percent",
  "Length (minutes)" = "duration_min"
)

# Helper: turn an input value back into its readable label
label_for <- function(choices, value) names(choices)[choices == value]

# ---- UI ------------------------------------------------------------------

ui <- fluidPage(
  theme = bs_theme(bootswatch = "cosmo"),
  titlePanel("Sino Yoga on YouTube: Spikes vs. Staying Power"),

  sidebarLayout(
    sidebarPanel(
      width = 3,
      dateRangeInput(
        "dates", "Date range",
        start = min(channel_daily$date), end = max(channel_daily$date),
        min = min(channel_daily$date), max = max(channel_daily$date)
      ),
      radioButtons(
        "metric", "Show views as",
        choices = metric_choices, selected = "cumulative"
      ),
      checkboxGroupInput(
        "videos", "Videos to show (Video Trends tab)",
        choices = unname(video_labels), selected = unname(video_labels)
      ),
      hr(),
      helpText("Data: Sino Yoga YouTube Studio export, July 2025 to July 2026.")
    ),

    mainPanel(
      width = 9,
      tabsetPanel(

        tabPanel(
          "About",
          br(),
          h3("Which videos keep working after launch day?"),
          p(strong("Sino Yoga"), " (Five Elements Meridian Yoga) is a yoga and wellness brand
            led by teacher Yang Qi. Its YouTube channel posts classes, livestreams, and
            wellness programs, mostly in Chinese."),
          p("Some videos get a big burst of views and then fade. Others keep getting watched
            for months. This app lets you explore that difference for the channel's top 5
            videos and for the channel as a whole."),
          h4("What the data shows"),
          tags$ul(
            tags$li(strong("Livestream replay:"), " 99% of its views came in its first week."),
            tags$li(strong("Annual Gathering:"), " 93% of its views came in its first 30 days."),
            tags$li(strong("Foundation Classes:"), " only 21% to 26% of their views came in the
                    first 30 days. They were still earning 500 to 1,100 views each in the last
                    three months of data, almost a year after release.")
          ),
          p(strong("Takeaway:"), " livestreams and events create short spikes, while structured
            classes have staying power and keep bringing new viewers to the channel."),
          h4("How to use this app"),
          tags$ul(
            tags$li(strong("Date range:"), " zoom in on any period, such as the first month
                    after a video's release."),
            tags$li(strong("Show views as:"), " switch between daily views, a 7-day average
                    (smooths out day-to-day noise), and cumulative views (running total)."),
            tags$li(strong("Videos:"), " check or uncheck videos to compare them on the
                    Video Trends tab."),
            tags$li(strong("Compare All Videos:"), " pick any two measures to see how all
                    132 videos relate to each other.")
          )
        ),

        tabPanel(
          "Video Trends",
          br(),
          plotlyOutput("video_plot", height = "450px"),
          br(),
          h4("Selected videos in this date range"),
          tableOutput("video_table")
        ),

        tabPanel(
          "Channel Trend",
          br(),
          uiOutput("channel_summary"),
          plotlyOutput("channel_plot", height = "450px")
        ),

        tabPanel(
          "Compare All Videos",
          br(),
          fluidRow(
            column(4, selectInput("x_var", "X-axis", compare_vars, selected = "impressions")),
            column(4, selectInput("y_var", "Y-axis", compare_vars, selected = "subscribers")),
            column(4, br(), checkboxInput("log_scale", "Use log scale", FALSE))
          ),
          plotlyOutput("compare_plot", height = "450px"),
          helpText("Only videos published within the selected date range are shown.
                   Hover over a point to see the video title.")
        )
      )
    )
  )
)

# ---- Server --------------------------------------------------------------

server <- function(input, output, session) {

  # Top 5 videos, filtered by the selected videos and date range
  video_filtered <- reactive({
    req(input$videos)
    video_daily |>
      filter(video %in% input$videos,
             date >= input$dates[1], date <= input$dates[2])
  })

  # Whole channel, filtered by the date range
  channel_filtered <- reactive({
    channel_daily |>
      filter(date >= input$dates[1], date <= input$dates[2])
  })

  output$video_plot <- renderPlotly({
    df <- video_filtered()
    req(nrow(df) > 0)
    metric_lab <- label_for(metric_choices, input$metric)

    p <- ggplot(df, aes(date, .data[[input$metric]], color = video, group = video,
                        text = paste0(video, "<br>", format(date, "%b %d, %Y"),
                                      "<br>", metric_lab, ": ",
                                      comma(.data[[input$metric]], accuracy = 1)))) +
      geom_line(linewidth = 0.7) +
      scale_y_continuous(labels = comma) +
      labs(x = NULL, y = metric_lab, color = NULL) +
      theme_minimal()

    ggplotly(p, tooltip = "text") |>
      layout(legend = list(orientation = "h", y = -0.2))
  })

  output$video_table <- renderTable({
    df <- video_filtered()
    req(nrow(df) > 0)
    df |>
      group_by(Video = video) |>
      summarize(
        `Views in range` = comma(sum(views)),
        `Busiest day` = format(date[which.max(views)], "%b %d, %Y"),
        `Views on busiest day` = comma(max(views)),
        .groups = "drop"
      ) |>
      arrange(Video)
  })

  output$channel_summary <- renderUI({
    df <- channel_filtered()
    req(nrow(df) > 0)
    tags$p(
      strong("Views in selected range: "), comma(sum(df$views)), " | ",
      strong("Average per day: "), comma(round(mean(df$views))), " | ",
      strong("Busiest day: "), format(df$date[which.max(df$views)], "%b %d, %Y"),
      paste0(" (", comma(max(df$views)), " views)")
    )
  })

  output$channel_plot <- renderPlotly({
    df <- channel_filtered()
    req(nrow(df) > 0)
    metric_lab <- label_for(metric_choices, input$metric)

    p <- ggplot(df, aes(date, .data[[input$metric]], group = 1,
                        text = paste0(format(date, "%b %d, %Y"), "<br>", metric_lab, ": ",
                                      comma(.data[[input$metric]], accuracy = 1)))) +
      geom_line(color = "#2c6e91", linewidth = 0.7) +
      scale_y_continuous(labels = comma) +
      labs(x = NULL, y = metric_lab, title = "Total channel views") +
      theme_minimal()

    ggplotly(p, tooltip = "text")
  })

  output$compare_plot <- renderPlotly({
    df <- videos |>
      filter(publish_date >= input$dates[1], publish_date <= input$dates[2])
    req(nrow(df) > 0)
    x_lab <- label_for(compare_vars, input$x_var)
    y_lab <- label_for(compare_vars, input$y_var)

    p <- ggplot(df, aes(.data[[input$x_var]], .data[[input$y_var]], color = content_type,
                        text = paste0(str_trunc(video_title, 45), "<br>", content_type,
                                      "<br>", x_lab, ": ", comma(.data[[input$x_var]], accuracy = 0.1),
                                      "<br>", y_lab, ": ", comma(.data[[input$y_var]], accuracy = 0.1)))) +
      geom_point(size = 2.5, alpha = 0.8) +
      labs(x = x_lab, y = y_lab, color = "Content type") +
      theme_minimal()

    if (input$log_scale) {
      p <- p + scale_x_log10(labels = comma) + scale_y_log10(labels = comma)
    } else {
      p <- p + scale_x_continuous(labels = comma) + scale_y_continuous(labels = comma)
    }

    ggplotly(p, tooltip = "text")
  })
}

shinyApp(ui, server)
