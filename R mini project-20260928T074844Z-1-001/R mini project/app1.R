# ==============================================================================
# R SHINY USER INTERFACE: GAME BEHAVIOR ANALYSIS & ADDICTION PREVENTION
# ==============================================================================

library(shiny)
library(bslib)
library(ggplot2)
library(corrplot)
library(randomForest)

# ------------------------------------------------------------------------------
# 1. USER INTERFACE (UI)
# ------------------------------------------------------------------------------
ui <- fluidPage(
  theme = bs_theme(bootswatch = "flatly"),
  
  titlePanel("🎮 Game Behavior & Addiction Prevention Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Dataset & Parameters"),
      fileInput("file1", "Upload CSV Dataset", accept = ".csv"),
      helpText("Note: Automatically loads 'online_gaming_behavior_dataset.csv' if present in the working directory."),
      hr(),
      sliderInput("play_threshold", "Addiction Threshold - Play Time (Hrs/Wk):", 
                  min = 5, max = 25, value = 15),
      sliderInput("session_threshold", "Addiction Threshold - Sessions (Per Wk):", 
                  min = 3, max = 20, value = 10),
      hr(),
      actionButton("run_model", "Train Prediction Model", class = "btn-primary w-100")
    ),
    
    mainPanel(
      tabsetPanel(
        # TAB 1: Data Summary & Dataset Preview
        tabPanel("Dataset Overview", 
                 h4("Cleaned Data Summary"),
                 verbatimTextOutput("data_summary"),
                 h4("Dataset Preview (First 6 Rows)"),
                 tableOutput("data_head")),
        
        # TAB 2: Exploratory Data Analysis Plots
        tabPanel("Exploratory Visualizations",
                 br(),
                 plotOutput("dist_plot"),
                 br(),
                 plotOutput("scatter_plot"),
                 br(),
                 plotOutput("corr_plot")),
        
        # TAB 3: Machine Learning Model Performance
        tabPanel("Addiction Model",
                 br(),
                 h4("Random Forest Classifier Results"),
                 verbatimTextOutput("model_results"),
                 br(),
                 plotOutput("imp_plot")),
        
        # TAB 4: Individual Gamer Recommendations
        tabPanel("Gamer Recommendations",
                 br(),
                 h3("💡 Individualized Recommendations"),
                 uiOutput("player_select_ui"),
                 hr(),
                 uiOutput("recommendations_text"))
      )
    )
  )
)

# ------------------------------------------------------------------------------
# 2. SERVER LOGIC
# ------------------------------------------------------------------------------
server <- function(input, output, session) {
  
  # Load Dataset Reactively (Uploaded file or Default file)
  raw_data <- reactive({
    req_file <- input$file1
    if (is.null(req_file)) {
      if (file.exists("online_gaming_behavior_dataset.csv")) {
        read.csv("online_gaming_behavior_dataset.csv")
      } else {
        return(NULL)
      }
    } else {
      read.csv(req_file$datapath)
    }
  })
  
  # Process and Clean Dataset
  clean_df <- reactive({
    df <- raw_data()
    req(df)
    
    # Cleaning: Handle Missing & Duplicates
    df <- na.omit(df)
    df <- unique(df)
    
    # Factor Conversions
    df$Gender <- as.factor(df$Gender)
    df$Location <- as.factor(df$Location)
    df$GameGenre <- as.factor(df$GameGenre)
    df$GameDifficulty <- as.factor(df$GameDifficulty)
    if("EngagementLevel" %in% names(df)) {
      df$EngagementLevel <- factor(df$EngagementLevel, levels = c("Low", "Medium", "High"))
    }
    
    # Feature Engineering: Dynamic Addiction Risk Flag
    df$AddictionRisk <- ifelse(df$PlayTimeHours > input$play_threshold & 
                                 df$SessionsPerWeek > input$session_threshold, 
                               "High Risk", "Low Risk")
    df$AddictionRisk <- as.factor(df$AddictionRisk)
    df
  })
  
  # Output: Data Summary
  output$data_summary <- renderPrint({
    df <- clean_df()
    df$PlayerID <- NULL
    summary(df)
  })
  
  # Output: Table Head
  output$data_head <- renderTable({
    df <- clean_df()
    df$PlayerID <- NULL
    head(df, 6)
  })
  
  # Output: Distribution Plot
  output$dist_plot <- renderPlot({
    ggplot(clean_df(), aes(x = AddictionRisk, fill = AddictionRisk)) +
      geom_bar() +
      scale_fill_manual(values = c("#E74C3C", "#2ECC71")) +
      theme_minimal() +
      labs(title = "Player Count by Gaming Addiction Risk Level", 
           x = "Addiction Risk Status", y = "Player Count")
  })
  
  # Output: Scatter Plot
  output$scatter_plot <- renderPlot({
    ggplot(clean_df(), aes(x = SessionsPerWeek, y = PlayTimeHours, color = AddictionRisk)) +
      geom_point(alpha = 0.4) +
      scale_color_manual(values = c("#E74C3C", "#2ECC71")) +
      theme_minimal() +
      labs(title = "Weekly Play Time vs. Weekly Sessions", 
           x = "Sessions Per Week", y = "Play Time (Hours)")
  })
  
  # Output: Correlation Plot
  output$corr_plot <- renderPlot({
    df <- clean_df()
    df$PlayerID <- NULL
    num_cols <- df[ , sapply(df, is.numeric)]
    cor_matrix <- cor(num_cols)
    corrplot(cor_matrix, method = "color", type = "upper", addCoef.col = "black", number.cex = 0.7)
  })
  
  # Train Machine Learning Model on Button Click
  model_res <- eventReactive(input$run_model, {
    df <- clean_df()
    df$PlayerID <- NULL
    set.seed(123)
    
    # Train/Test Split (80% Train, 20% Test)
    train_indices <- sample(seq_len(nrow(df)), size = 0.8 * nrow(df))
    train_set <- df[train_indices, ]
    test_set  <- df[-train_indices, ]
    
    # Train Random Forest Classifier
    form_vars <- setdiff(names(train_set), c("EngagementLevel", "AddictionRisk"))
    formula_rf <- as.formula(paste("AddictionRisk ~", paste(form_vars, collapse = " + ")))
    
    rf <- randomForest(formula_rf, data = train_set, ntree = 50)
    preds <- predict(rf, test_set)
    cm <- table(Predicted = preds, Actual = test_set$AddictionRisk)
    acc <- sum(diag(cm)) / sum(cm)
    
    list(model = rf, cm = cm, accuracy = acc)
  })
  
  # Output: Model Evaluation Results
  output$model_results <- renderPrint({
    res <- model_res()
    cat("CONFUSION MATRIX:\n")
    print(res$cm)
    cat("\nACCURACY:", round(res$accuracy * 100, 2), "%\n")
  })
  
  # Output: Feature Importance Plot
  output$imp_plot <- renderPlot({
    res <- model_res()
    varImpPlot(res$model, main = "Key Features Driving Gaming Addiction Risk")
  })
  
  # UI Dropdown to select an individual player
  output$player_select_ui <- renderUI({
    df <- clean_df()
    if("PlayerID" %in% names(df)) {
      selectInput("selected_player", "Select Individual Gamer (Player ID):", 
                  choices = df$PlayerID, selected = df$PlayerID[1])
    } else {
      p("PlayerID column not found in dataset. Recommendations are shown for average metrics.")
    }
  })
  
  # Output: Unique Individual Recommendations Based on Selected Gamer's Play Time
  output$recommendations_text <- renderUI({
    df <- clean_df()
    req(input$selected_player)
    
    # Get specific metrics for the selected individual
    player_data <- df[df$PlayerID == input$selected_player, ]
    
    if(nrow(player_data) == 0) return(NULL)
    
    p_time <- player_data$PlayTimeHours[1]
    p_sess <- player_data$SessionsPerWeek[1]
    p_risk <- player_data$AddictionRisk[1]
    daily_avg <- round(p_time / 7, 1)
    
    # LOW PLAYTIME GAMER RECOMMENDATIONS
    if(p_time <= input$play_threshold) {
      HTML(paste0("
        <div style='background-color: #eafaf1; padding: 20px; border-radius: 8px; border-left: 5px solid #27ae60;'>
          <h4 style='color: #27ae60;'><b>👤 Player Profile: ID ", input$selected_player, " (LOW RISK)</b></h4>
          <p><b>Personal Metrics:</b> Play Time = <b>", p_time, " hrs/wk</b> (~", daily_avg, " hrs/day) | Sessions = <b>", p_sess, "/wk</b></p>
          <hr>
          <h5><b>Personalized Recommendations for Player ", input$selected_player, ":</b></h5>
          <ul style='font-size: 15px; line-height: 1.8;'>
            <li><b>Healthy Play Time:</b> Your current play time of <b>", p_time, " hours/week</b> is within the safe limit (<= ", input$play_threshold, " hrs/wk). You are managing your schedule effectively!</li>
            <li><b>Maintain Current Balance:</b> Continue restricting gaming strictly to recreational windows after completing daily responsibilities.</li>
            <li><b>Cap Session Length:</b> Keep your single-session durations under 90 minutes to prevent eye strain and maintain productivity.</li>
            <li><b>Weekly Goal:</b> Prevent gaming time from creeping up toward <b>", input$play_threshold, " hours/week</b> during weekends or breaks.</li>
          </ul>
        </div>
      "))
      
      # HIGH PLAYTIME GAMER RECOMMENDATIONS
    } else {
      excess_hrs <- p_time - input$play_threshold
      daily_reduction <- round(excess_hrs / 7, 1)
      
      HTML(paste0("
        <div style='background-color: #fdf2e9; padding: 20px; border-radius: 8px; border-left: 5px solid #e74c3c;'>
          <h4 style='color: #c0392b;'><b>👤 Player Profile: ID ", input$selected_player, " (HIGH RISK)</b></h4>
          <p><b>Personal Metrics:</b> Play Time = <b>", p_time, " hrs/wk</b> (~", daily_avg, " hrs/day) | Sessions = <b>", p_sess, "/wk</b></p>
          <hr>
          <h5><b>Personalized Recommendations for Player ", input$selected_player, ":</b></h5>
          <ul style='font-size: 15px; line-height: 1.8;'>
            <li><b>Target Reduction:</b> Your play time of <b>", p_time, " hours/week</b> exceeds the threshold of ", input$play_threshold, " hrs/wk by <b>", excess_hrs, " hours</b>. Aim to reduce daily play by ~<b>", daily_reduction, " hours/day</b>.</li>
            <li><b>Cap Weekly Sessions:</b> You currently play <b>", p_sess, " sessions/week</b>. Reduce frequency to a maximum of 1 session per day (7 sessions/week).</li>
            <li><b>Schedule 'Game-Free' Days:</b> Implement at least 2 non-gaming days every week to break continuous behavioral feedback loops.</li>
            <li><b>Enforce Hard Timers:</b> Set physical alarms or software limits to automatically shut off gaming after 60-90 minutes of continuous play.</li>
          </ul>
        </div>
      "))
    }
  })
}

# ------------------------------------------------------------------------------
# 3. RUN APPLICATION
# ------------------------------------------------------------------------------
shinyApp(ui = ui, server = server)