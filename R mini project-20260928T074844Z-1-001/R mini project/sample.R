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
        
        # TAB 4: Gamer Recommendations
        tabPanel("Gamer Recommendations",
                 br(),
                 h3("💡 Data-Driven Recommendations to Prevent Gaming Addiction"),
                 htmlOutput("recommendations_text"))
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
    df$PlayerID <- NULL  # Remove ID column
    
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
    summary(clean_df())
  })
  
  # Output: Table Head
  output$data_head <- renderTable({
    head(clean_df(), 6)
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
    num_cols <- clean_df()[ , sapply(clean_df(), is.numeric)]
    cor_matrix <- cor(num_cols)
    corrplot(cor_matrix, method = "color", type = "upper", addCoef.col = "black", number.cex = 0.7)
  })
  
  # Train Machine Learning Model on Button Click
  model_res <- eventReactive(input$run_model, {
    df <- clean_df()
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
  
  # Output: Gamer Recommendations Based on Play Time
  output$recommendations_text <- renderUI({
    thresh <- input$play_threshold
    daily_hrs <- round(thresh / 7, 1)
    
    HTML(paste0("
      <div style='background-color: #f8f9fa; padding: 20px; border-radius: 8px;'>
        <h4><b>Recommendations for Individuals Based on Weekly Play Time</b></h4>
        <p>Current threshold selected: <b>", thresh, " Hours/Week (~", daily_hrs, " Hours/Day)</b></p>
        <hr>
        <ul style='font-size: 15px; line-height: 1.8;'>
          <li><b>1. Casual/Low Play Time (< 7 Hours/Week):</b> Excellent balance. Limit sessions to under 1.5 hours and continue using gaming solely for relaxation after daily duties.</li>
          <li><b>2. Moderate Play Time (7 to ", thresh, " Hours/Week):</b> Healthy engagement zone (~1–2 hrs/day). Ensure gaming does not replace sleep or physical physical exercise. Set a daily timer to avoid creeping past your limit.</li>
          <li><b>3. High Play Time (> ", thresh, " Hours/Week):</b> Elevated risk zone (~", daily_hrs, "+ hrs/day). Implement 2 mandatory 'game-free' days per week and enforce a hard cutoff of 1 session per day.</li>
          <li><b>4. General Boundary Strategy:</b> Regardless of total play time, enforce a strict rule of taking a mandatory 30-minute off-screen break after every 90 minutes of gameplay to disrupt dopamine feedback loops.</li>
        </ul>
      </div>
    "))
  })
}

# ------------------------------------------------------------------------------
# 3. RUN APPLICATION
# ------------------------------------------------------------------------------
shinyApp(ui = ui, server = server)