library(shiny)
library(ggplot2)    
library(ggpattern)
library(ggrepel)
library(dplyr)    
library(tidyr)
library(readr)

ui <- fluidPage(
  titlePanel("Sports Viewing Dashboard"),   # App title at the top of the page
  sidebarLayout(
    sidebarPanel(
      helpText("Upload your CSV or add games manually below. Mark your favorite teams to highlight them in the chart. Save data to download and reupload later when adding future games."),
      # Upload input — lets the user choose a CSV file from their computer
      fileInput("file", "Upload your viewing CSV file", accept = c(".csv")),
      textInput("custom_filename", "Enter filename (no extension):", ""),
      downloadButton("save_data", "Save Updated Data"),
      h4("Add a New Game"),
      dateInput("new_date", "Date Watched:", value = Sys.Date()),
      selectizeInput("new_league", "League:", choices = NULL, selected=NULL, multiple = FALSE, options = list(create = TRUE)),      
      selectizeInput("new_team1", "Team 1:", choices = NULL, selected = NULL, multiple = FALSE, options = list(create = TRUE)),
      selectizeInput("new_team2", "Team 2:", choices = NULL, selected = NULL, multiple = FALSE, options = list(create = TRUE)),
      div(style = "display: flex; align-items: center;", numericInput("new_time", "Time Watched:", value = 0, min = 0, width = "100px"), span("hours", style = "margin-left: 5px; color: gray; font-style: italic; margin-top: 20px")),
      actionButton("add_game", "Add Game"),  # button to append the new row
      hr(),
      # Dropdown selector for favorite teams (will auto-populate)
      uiOutput("favDropdown")),  # placeholder for dynamic dropdown
      # Button to trigger updates (optional, helps prevent reloading every keystroke)
    # Main area of the app — shows the chart and a summary
    mainPanel(
      plotOutput("pieChart", height = "600px"),  # Where the pie chart will be drawn
      plotOutput("timeChart", height = "500px"),
      conditionalPanel(
        condition = "output.data_ready == true",
      tags$div(style = "text-align:center; margin-top: 15px;", 
          radioButtons("time_granularity", "View By:", choices = c("Day", "Month", "Year", "Day of Week"), selected = "Day", inline = TRUE))),
      plotOutput("teamChart", height = "500px"),
      tags$div(
        style = "display: flex; flex-wrap: wrap; gap: 10px; justify-content: center;",
        conditionalPanel(
          condition = "output.data_ready == true",
        selectizeInput(
          "league_filter",
          "Show Teams From These Leagues:",
          choices = NULL,        # dynamically populated later
          selected = NULL,
          multiple = TRUE,
          options = list(placeholder = 'Select leagues to include...', 
                         plugins = list('remove_button'))
        ))
      ))))
server <- function(input, output, session) {
    games <- reactiveVal(data.frame(
      Date = as.Date(character()),
      League = character(),
      Team.1 = character(),
      Team.2 = character(),
      Time.Watched = numeric(),
      Team.1.Favorite = character(),
      Team.2.Favorite = character(),
      stringsAsFactors = FALSE))
    observe({
      req(games())  # make sure we have a dataset
      league_list <- sort(unique(games()$League))  # extract unique leagues
      updateSelectizeInput(session, "new_league", choices = league_list, server = TRUE, selected=character(0))})
    output$data_ready <- reactive({
      nrow(games()) > 0
    })
    outputOptions(output, "data_ready", suspendWhenHidden = FALSE)
    observeEvent(input$new_league, {
      req(games())  # make sure dataset exists
      df <- games()
      # Filter rows for selected league
      league_df <- df[df$League == input$new_league, ]
      # Get unique teams used in this league
      team_choices <- sort(unique(c(league_df$Team.1, league_df$Team.2)))
      # Update team dropdowns
      updateSelectizeInput(session, "new_team1", choices = team_choices, selected = character(0), server = TRUE)
      updateSelectizeInput(session, "new_team2", choices = team_choices, selected = character(0), server = TRUE)})
  output$save_data <- downloadHandler(filename = function() {
    paste0(input$custom_filename, ".csv")},
    content = function(file) {
    write.csv(games(), file, row.names = FALSE)})
  # This reacts when a user uploads a CSV file
  data <- reactive({
    req(input$file)  # ensures that the file is uploaded before proceeding
    read_csv(input$file$datapath)})  # reads the uploaded CSV into R
  observeEvent(data(), {
    df <- data()
    df$Date <- suppressWarnings(as.Date(df$Date, format="%m/%d/%Y"))
    if (!"Team.1.Favorite" %in% names(df)) df$Team.1.Favorite <- "N"
    if (!"Team.2.Favorite" %in% names(df)) df$Team.2.Favorite <- "N"
    games(df)})
  observe({
    req(games())
    leagues <- sort(unique(games()$League))
    updateSelectizeInput(session, "league_filter", choices = leagues, selected = leagues)
  })
  observeEvent(input$file, {
    req(input$file)
    # Extract just the filename without extension
    base_name <- tools::file_path_sans_ext(input$file$name)
    updateTextInput(session, "custom_filename", value = base_name)})
  #Add new game manually
  observeEvent(input$add_game, { 
    if (is.null(input$new_time) || is.na(input$new_time)||input$new_time <= 0) {
    showNotification("Please enter a valid number of hours greater than 0", type = "error")
    return()
  }
    if (input$new_league == "" || input$new_team1 == "" || input$new_team2 == "") {
      showNotification("Please fill in all team and league fields!", type = "error")
      return()  # Stop execution if validation fails
    }
    req(input$new_league, input$new_team1, input$new_team2, input$new_time)
    current <- games()
    if (!"Team.1.Favorite" %in% names(current)) current$Team.1.Favorite <- "N"
    if (!"Team.2.Favorite" %in% names(current)) current$Team.2.Favorite <- "N"
    # Create a new row
    new_row <- data.frame(
      Date = as.Date(input$new_date),
      League = as.character(input$new_league),
      Team.1 = as.character(input$new_team1),
      Team.2 = as.character(input$new_team2),
      Team.1.Favorite = ifelse(input$new_team1 %in% input$favorites, "Y", "N"),
      Team.2.Favorite = ifelse(input$new_team2 %in% input$favorites, "Y", "N"),
      Time.Watched = as.numeric(input$new_time))
    # Append new game to current dataset
    updated<-(bind_rows(current, new_row))
  games(updated)
  updateSelectizeInput(session, "new_team1", selected = character(0))
  updateSelectizeInput(session, "new_team2", selected = character(0))
  updateNumericInput(session, "new_time", value = 0)})
  # This dynamically updates the team list once a file is uploaded
  output$favDropdown <- renderUI({req(games())
    df <- games()
    # Collect unique team names from both columns (ignore missing values)
    team_list <- sort(unique(na.omit(c(df$Team.1, df$Team.2))))
    preselected <- unique(c(
      df$Team.1[df$Team.1.Favorite == "Y"],
      df$Team.2[df$Team.2.Favorite == "Y"]))
    selected_now <- if (!is.null(input$favorites)) input$favorites else preselected
    # Render a multi-select dropdown
    selectInput("favorites", "Select Your Favorite Teams:",
                choices = team_list,
                selected = selected_now,
                multiple = TRUE)})
  observeEvent(input$favorites, {
    req(games())
    df <- games()
    fav_teams <- input$favorites
    df$Team.1.Favorite <- ifelse(df$Team.1 %in% fav_teams, "Y", "N")
    df$Team.2.Favorite <- ifelse(df$Team.2 %in% fav_teams, "Y", "N")
    df$Team.1.Favorite[df$Team.1 %in% fav_teams] <- "Y"
    df$Team.2.Favorite[df$Team.2 %in% fav_teams] <- "Y"
    df$Team.1.Favorite[!df$Team.1 %in% fav_teams] <- "N"
    df$Team.2.Favorite[!df$Team.2 %in% fav_teams] <- "N"
    games(df)})
  # This section cleans, groups, and prepares data for plotting
  processed <- reactive({
    df <- games()
    req(nrow(df) > 0)  # Stop if no data yet
    fav_teams <- unique(c(
      df$Team.1[df$Team.1.Favorite == "Y"],
      df$Team.2[df$Team.2.Favorite == "Y"]))
    # Create a new column 'fav' that marks rows where either team is a favorite
    df <- df %>%
      mutate(fav = ifelse(Team.1 %in% fav_teams | Team.2 %in% fav_teams, "Y", "N")) %>%
      # Group by League and favorite status, then sum the total watch time
      group_by(League, fav) %>%
      summarise(time = sum(Time.Watched, na.rm = TRUE)) %>%
      ungroup()%>%
      arrange(desc(fav))%>%
      arrange(League)%>%
      mutate(csum = rev(cumsum(rev(time))), pos = time/2 + lead(csum, 1), pos = if_else(is.na(pos), time/2, pos))%>%
      # Add pattern info: only favorites get crosshatching
      mutate(pattern = ifelse(fav == "Y", "crosshatch", "none"),
        pattern_alpha = ifelse(fav == "Y", 1, 0))})
  processed_time <- reactive({
    req(games())
    df <- games()
    if (nrow(df) == 0) return(NULL)
    # Format date-based grouping
    df <- df %>%
      mutate(GroupDate = case_when(
          input$time_granularity == "Day" ~ as.Date(Date),
          input$time_granularity == "Month" ~ as.Date(format(Date, "%Y-%m-01")),
          input$time_granularity == "Year" ~ as.Date(format(Date, "%Y-01-01")),
          TRUE ~ as.Date(NA)),
        Group = case_when(
          input$time_granularity == "Day" ~ format(Date, "%Y-%m-%d"),
          input$time_granularity == "Month" ~ format(Date, "%Y-%m"),
          input$time_granularity == "Year" ~ format(Date, "%Y"),
          input$time_granularity == "Day of Week" ~ weekdays(Date)))
    # Correct weekday order
    if (input$time_granularity == "Day of Week") {
      df$Group <- factor(df$Group, levels = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"), ordered = TRUE)}
    # Summarize by actual date, not text
    summary_df <- df %>%
      group_by(Group, League, GroupDate) %>%
      summarise(TotalTime = sum(Time.Watched, na.rm = TRUE), .groups = "drop")%>%
      arrange(GroupDate)
    summary_df
  })
  processed_team <- reactive({
    req(games())
    df <- games()
    if (nrow(df) == 0) return(NULL)
    if (!is.null(input$league_filter) && length(input$league_filter) > 0) {
      df <- df %>% filter(League %in% input$league_filter)
    }
    df_long <- df %>%
      mutate(unique_match = ifelse(Team.1 == Team.2, TRUE, FALSE)) %>%
      # Combine both Team.1 and Team.2 into one column
      pivot_longer(cols = c("Team.1", "Team.2"), names_to = "TeamRole", values_to = "Team") %>%
      group_by(Date, League, Team, unique_match) %>%
      reframe(Time.Watched = ifelse(unique_match, Time.Watched / 2, Time.Watched), .groups = "drop") %>%
      group_by(Team, League) %>%
      summarise(TotalTime = sum(Time.Watched, na.rm = TRUE)) %>%
      arrange(desc(TotalTime))
    df_long
  })
  # ---- Render the pie chart ----
  output$pieChart <- renderPlot({
    req(processed())  # Wait until processed data is ready
    total_viewing <- processed()  # assign for convenience
    ggplot(total_viewing, aes(x = "", y = time, fill = League, pattern = pattern)) +
      geom_bar_pattern(
        stat = "identity",          # bars represent actual data, not counts
        color = NA,                 # removes black borders between slices
        pattern_fill = "white",     # hatch lines will appear over white background
        pattern_color = NA,         # hatch line color
        pattern_density = 0.1,      # controls how dense the hatch pattern is
        pattern_spacing = 0.05,     # spacing between hatch lines
        pattern_alpha = total_viewing$pattern_alpha) + # hide pattern if not favorite
      coord_polar(theta = "y", direction=-1) +     # converts bar chart to pie chart
      theme_void() +                 # removes axes and grid lines
      guides(pattern = "none", fill = guide_legend(override.aes = list(pattern = "none"))) +
      labs(title = "Time Watched per League (Crosshatched = Favorite Team)", fill = "League") +
      theme(legend.position = "right",plot.title = element_text(hjust = 0.5, face = "bold"))+
      geom_label_repel(aes(y = pos, label = paste0(time, " hrs")), size = 4.5, nudge_x = 0.7, show.legend = FALSE)})
  output$timeChart <- renderPlot({
    req(processed_time())
    df <- processed_time()
    ggplot(df, aes(x = Group, y = TotalTime, fill = League)) +
      geom_col(position = "stack") +
      labs(
        title = paste("Time Watched by", input$time_granularity),
        x = input$time_granularity,
        y = "Total Hours Watched"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title = element_text(face = "bold", hjust = 0.5)
      )
  })
  output$teamChart <- renderPlot({
    req(processed_team())
    df <- processed_team()
    ggplot(df, aes(x = reorder(Team, TotalTime), y = TotalTime, fill = League)) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      labs(
        title = "Total Time Watched by Team",
        x = "Team",
        y = "Hours Watched"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(face = "bold", hjust = 0.5),
        axis.text.y = element_text(size = 10)
      )
  })
}

shinyApp(ui, server)