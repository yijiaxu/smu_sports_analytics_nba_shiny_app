# ---- Libraries ----
library(shiny)
library(plotly)
library(reactable)
library(dplyr)
library(ggplot2)
library(stringr)
library(tidyr)
library(scales)

# ---- Load your saved RDS files ----
top10_all <- readRDS("top10_all.rds")
standings_all <- readRDS("standings_all.rds")
mvp_all <- readRDS("mvp_all.rds")
# Dictionary of team abbreviations -> full names
team_map <- c(
  ATL = "Atlanta Hawks", BOS = "Boston Celtics", BRK = "Brooklyn Nets",
  CHI = "Chicago Bulls", CLE = "Cleveland Cavaliers", DAL = "Dallas Mavericks",
  DEN = "Denver Nuggets", DET = "Detroit Pistons", GSW = "Golden State Warriors",
  HOU = "Houston Rockets", IND = "Indiana Pacers", LAC = "Los Angeles Clippers",
  LAL = "Los Angeles Lakers", MEM = "Memphis Grizzlies", MIA = "Miami Heat",
  MIL = "Milwaukee Bucks", MIN = "Minnesota Timberwolves", NOP = "New Orleans Pelicans",
  NYK = "New York Knicks", OKC = "Oklahoma City Thunder", ORL = "Orlando Magic",
  PHI = "Philadelphia 76ers", PHO = "Phoenix Suns", POR = "Portland Trail Blazers",
  SAC = "Sacramento Kings", SAS = "San Antonio Spurs", TOR = "Toronto Raptors",
  UTA = "Utah Jazz", WAS = "Washington Wizards", CHO = "Charlotte Hornets"
)

# Official NBA primary colors (hex codes)
team_colors <- c(
  "Atlanta Hawks" = "#E03A3E", "Boston Celtics" = "#007A33", "Brooklyn Nets" = "#000000",
  "Chicago Bulls" = "#CE1141", "Cleveland Cavaliers" = "#6F263D", "Dallas Mavericks" = "#00538C",
  "Denver Nuggets" = "#0E2240", "Detroit Pistons" = "#C8102E", "Golden State Warriors" = "#1D428A",
  "Houston Rockets" = "#CE1141", "Indiana Pacers" = "#002D62", "Los Angeles Clippers" = "#C8102E",
  "Los Angeles Lakers" = "#552583", "Memphis Grizzlies" = "#5D76A9", "Miami Heat" = "#98002E",
  "Milwaukee Bucks" = "#00471B", "Minnesota Timberwolves" = "#0C2340", "New Orleans Pelicans" = "#0C2340",
  "New York Knicks" = "#006BB6", "Oklahoma City Thunder" = "#007AC1", "Orlando Magic" = "#0077C0",
  "Philadelphia 76ers" = "#006BB6", "Phoenix Suns" = "#1D1160", "Portland Trail Blazers" = "#E03A3E",
  "Sacramento Kings" = "#5A2D81", "San Antonio Spurs" = "#C4CED4", "Toronto Raptors" = "#CE1141",
  "Utah Jazz" = "#002B5C", "Washington Wizards" = "#002B5C", "Charlotte Hornets" = "#1D1160"
)

# Add full team name
top10_all <- top10_all %>%
  mutate(TeamFull = team_map[Team],
         Team = str_replace_all(Team, "\\*", ""))

# Join with standings and MVP
top10_with_team <- top10_all %>%
  left_join(standings_all, by = c("TeamFull" = "Team", "Season"))

top10_with_mvp <- top10_with_team %>%
  left_join(mvp_all %>% 
              select(Season, player_id, MVP_Pts, MVP_Share, TRB, AST, STL, BLK, WS),
            by = c("Season", "player_id")) %>%
  mutate(TeamColor = team_colors[TeamFull])

# ---- Shiny UI ----
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { background-color: #f5f5f5; }
      .title-panel {
        background-color: #17408B;
        color: white;
        padding: 15px;
        border-radius: 5px;
        margin-bottom: 20px;
      }
    "))
  ),
  
  div(class = "title-panel",
      h2("NBA MVP & Top Scorers Analysis (2015–2025)")),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("season_range", "Select Season Range:",
                  min = 2015, max = 2025, value = c(2023, 2025),
                  sep = "", step = 1),
      selectInput("insight", "Select Insight:", 
                  choices = c("Wins vs MVP Share", 
                              "MVP Share Over Time",
                              "Snubs & Runner-Ups",
                              "MVP Candidates Spider Plot"))
    ),
    
    mainPanel(
      uiOutput("plot_ui")
    )
  )
)

# ---- Shiny Server ----
server <- function(input, output) {
  
  # Reactive dataset based on season range
  season_data <- reactive({
    top10_with_mvp %>% 
      filter(Season >= input$season_range[1],
             Season <= input$season_range[2])
  })
  
  output$plot_ui <- renderUI({
    switch(input$insight,
           "Wins vs MVP Share" = plotlyOutput("scatter_plot"),
           "MVP Share Over Time" = plotlyOutput("line_plot"),
           "Snubs & Runner-Ups" = fluidRow(
             column(12, h3("Snubs Table"),
                    reactableOutput("snubs_table")),
             column(12, h3("Runner-Ups Table"),
                    reactableOutput("runnerups_table"))
           ),
           "MVP Candidates Spider Plot" = plotlyOutput("radar_plot"))
  })
  
  # ---- Scatter Plot ----
  output$scatter_plot <- renderPlotly({
    df <- season_data()
    plot_ly(df,
            x = ~WinPct, y = ~MVP_Share,
            text = ~paste(Player, Season, "<br>PTS:", PTS),
            type = "scatter", mode = "markers+text",
            textposition = "top center",
            textfont = list(size = 12),
            marker = list(size = 12, line = list(color = "white", width = 1),
                          color = ~TeamColor)) %>%
      layout(
        title = paste("Team Winning % vs MVP Share:",
                      paste(input$season_range, collapse = "–")),
        margin = list(l = 70, r = 150, b = 70, t = 70),
        xaxis = list(title = "Winning %"),
        yaxis = list(title = "MVP Share")
      )
  })
  
  # ---- Line Plot ----
  output$line_plot <- renderPlotly({
    validate(
      need(diff(input$season_range) >= 1,
           "Please select at least 2 seasons to show trends over time.")
    )
    df <- season_data()
    plot_ly(df,
            x = ~Season, y = ~MVP_Share,
            color = ~TeamFull, colors = team_colors,
            type = "scatter", mode = "lines+markers",
            text = ~paste(Player, TeamFull, "<br>MVP Share:", MVP_Share)) %>%
      layout(title = "MVP Share Over Time",
             xaxis = list(title = "Season"),
             yaxis = list(title = "MVP Share"))
  })
  
  # ---- Snubs Table ----
output$snubs_table <- renderReactable({
  df <- season_data() %>%
    filter(is.na(MVP_Share) | MVP_Share < 0.05) %>%
    mutate(
      WinPct = round(WinPct, 3),
      SnubReason = case_when(
        PTS > 2000 & (is.na(MVP_Share) | MVP_Share < 0.05) ~ "High scorer but low MVP votes",
        WinPct > 0.650 & (is.na(MVP_Share) | MVP_Share < 0.05) ~ "Strong team but overlooked",
        TRUE ~ "Strong stats but overshadowed"
      ),
      TeamColor = team_colors[TeamFull]  # lookup color
    )

  reactable(
    df %>% select(Season, Player, Team = TeamFull, PTS, WinPct, MVP_Share, SnubReason, TeamColor),
    defaultPageSize = 10,
    bordered = TRUE,
    highlight = TRUE,
    searchable = TRUE,
    rowStyle = JS(
      "function(rowInfo) {
        if (rowInfo) {
          return { color: rowInfo.values.TeamColor };
        }
        return {};
      }"
    ),
    columns = list(
      TeamColor = colDef(show = FALSE),
      Season = colDef(width = 80),
      Player = colDef(minWidth = 150),
      Team = colDef(name = "Team", minWidth = 160),
      PTS = colDef(width = 80),
      WinPct = colDef(width = 100),
      MVP_Share = colDef(width = 120),
      SnubReason = colDef(minWidth = 300)
    )
  )
})

# ---- Runner-Ups Table ----
output$runnerups_table <- renderReactable({
  df <- season_data() %>%
    group_by(Season) %>%
    mutate(MaxShare = max(MVP_Share, na.rm = TRUE)) %>%
    ungroup() %>%
    filter(MVP_Share < MaxShare & MVP_Share > 0.3) %>%
    mutate(
      WinPct = round(WinPct, 3),
      RunnerUpReason = "High MVP Share but lost award",
      TeamColor = team_colors[TeamFull]
    )

  reactable(
    df %>% select(Season, Player, Team = TeamFull, PTS, WinPct, MVP_Share, RunnerUpReason, TeamColor),
    defaultPageSize = 10,
    bordered = TRUE,
    highlight = TRUE,
    searchable = TRUE,
    rowStyle = JS(
      "function(rowInfo) {
        if (rowInfo) {
          return { color: rowInfo.values.TeamColor };
        }
        return {};
      }"
    ),
    columns = list(
      TeamColor = colDef(show = FALSE),
      Season = colDef(width = 80),
      Player = colDef(minWidth = 150),
      Team = colDef(name = "Team", minWidth = 160),
      PTS = colDef(width = 80),
      WinPct = colDef(width = 100),
      MVP_Share = colDef(width = 120),
      RunnerUpReason = colDef(minWidth = 300)
    )
  )
})



  
  # ---- Spider Plot ----
output$radar_plot <- renderPlotly({
  df <- season_data() %>%
    filter(!is.na(MVP_Share)) %>%
    group_by(Season) %>%
    slice_max(order_by = MVP_Share, n = 5) %>%  # Top 5 per season
    ungroup() %>%
    select(Player, TeamFull, TeamColor, Season, PTS, AST, TRB, STL, BLK, WS, WinPct, MVP_Share)
  
  if (nrow(df) == 0) return(NULL)
        
  df_scaled <- df %>%
    mutate(across(c(PTS, AST, TRB, STL, BLK, WS, WinPct, MVP_Share),
                  ~ scales::rescale(., to = c(0, 1), na.rm = TRUE),
                  .names = "{.col}_scaled")) %>%
    pivot_longer(cols = ends_with("_scaled"), names_to = "Metric", values_to = "Value")
  
  # Build separate traces so each player keeps their team color
  plt <- plot_ly(type = 'scatterpolar', mode = 'lines+markers')
  
  for (p in unique(df_scaled$Player)) {
    player_df <- df_scaled %>% filter(Player == p)
    team_color <- unique(player_df$TeamColor)[1]
    
    plt <- plt %>%
      add_trace(
        data = player_df,
        r = ~Value, theta = ~Metric,
        name = p,
        line = list(color = team_color, shape = 'spline'),
        marker = list(color = team_color, size = 6),
        text = ~paste(p, "<br>Team:", TeamFull, "<br>Season:", Season),
        hoverinfo = "text"
      )
  }
  
  plt %>%
    layout(
      polar = list(radialaxis = list(visible = TRUE, range = c(0, 1))),
      showlegend = TRUE,
      title = "MVP Candidates Spider Plot (Top 5 per Season)"
    )
})

}

# ---- Run ----
shinyApp(ui, server)
