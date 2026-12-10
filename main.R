# ============================================================
# GAMEBALANCE
# Gaming Behavior & Addiction Prevention System
# ============================================================
#
# PURPOSE:
# Analyze gaming behavior and provide personalized
# recommendations to help gamers prevent unhealthy
# gaming habits.
#
# TECHNOLOGY:
# R + Shiny + bslib + ggplot2 + dplyr + DT
#
# IMPORTANT:
# This is an educational prevention and awareness tool.
# It does NOT medically diagnose gaming addiction.
# ============================================================


# ============================================================
# 1. INSTALL / LOAD PACKAGES
# ============================================================

packages <- c(
  "shiny",
  "bslib",
  "ggplot2",
  "dplyr",
  "DT"
)

for (p in packages) {
  
  if (!requireNamespace(p, quietly = TRUE)) {
    
    install.packages(
      p,
      repos = "https://cloud.r-project.org"
    )
  }
}

library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)
library(DT)


# ============================================================
# 2. LOAD DATASET
# ============================================================

dataset_file <- "Game_Behavior_Analysis_Dataset.csv"

if (!file.exists(dataset_file)) {
  
  stop(
    paste0(
      "\nERROR: Dataset not found.\n\n",
      "Make sure this file is in the same folder as APP.R:\n\n",
      "Game_Behavior_Analysis_Dataset.csv\n"
    )
  )
}

gaming_data <- read.csv(
  dataset_file,
  stringsAsFactors = FALSE
)

names(gaming_data) <- make.names(
  names(gaming_data),
  unique = TRUE
)


# ============================================================
# 3. FIND DATASET COLUMNS
# ============================================================

find_column <- function(patterns, columns) {
  
  for (pattern in patterns) {
    
    result <- columns[
      grepl(
        pattern,
        columns,
        ignore.case = TRUE
      )
    ]
    
    if (length(result) > 0) {
      return(result[1])
    }
  }
  
  return(NULL)
}


columns <- names(gaming_data)


gaming_hours_col <- find_column(
  c(
    "Daily.Gaming.Hours",
    "Gaming.Hours.Per.Day",
    "Gaming.Hours",
    "Hours.Per.Day",
    "Play.Time",
    "Playtime",
    "Hours.Played"
  ),
  columns
)


game_col <- find_column(
  c(
    "Game.Type",
    "Game.Mode",
    "Game",
    "Genre"
  ),
  columns
)


# ============================================================
# 4. UI
# ============================================================

ui <- page_navbar(
  
  title = div(
    class = "brand",
    span("🎮"),
    span("GameBalance")
  ),
  
  theme = bs_theme(
    version = 5,
    bootswatch = "minty",
    primary = "#4f46e5",
    success = "#16a34a",
    warning = "#f59e0b",
    danger = "#dc2626",
    info = "#0891b2",
    base_font = font_google("Inter"),
    heading_font = font_google("Poppins")
  ),
  
  
  # ==========================================================
  # CUSTOM CSS
  # ==========================================================
  
  header = tags$head(
    
    tags$style(
      HTML(
        
        "
body {
  background: #f5f7fb;
}

.navbar {
  box-shadow: 0 2px 15px rgba(0,0,0,0.08);
}

.brand {
  display: flex;
  gap: 10px;
  align-items: center;
  font-size: 23px;
  font-weight: 800;
}

.hero {
  background: linear-gradient(
    135deg,
    #312e81,
    #4f46e5,
    #7c3aed
  );

  color: white;
  padding: 45px;
  border-radius: 25px;
  margin-bottom: 25px;

  box-shadow:
    0 15px 35px rgba(79,70,229,0.25);
}

.hero h1 {
  font-size: 42px;
  font-weight: 800;
}

.hero p {
  font-size: 18px;
}

.card-box {
  background: white;
  padding: 25px;
  border-radius: 20px;
  margin-bottom: 20px;

  box-shadow:
    0 6px 20px rgba(15,23,42,0.07);
}

.metric {
  background: white;
  border-radius: 18px;
  padding: 22px;

  box-shadow:
    0 5px 18px rgba(15,23,42,0.07);

  min-height: 145px;
}

.metric-icon {
  font-size: 30px;
}

.metric-label {
  color: #64748b;
  font-size: 14px;
  margin-top: 8px;
}

.metric-value {
  font-size: 28px;
  font-weight: 800;
}

.score-box {
  background: white;
  border-radius: 25px;
  padding: 35px;
  text-align: center;

  box-shadow:
    0 8px 30px rgba(15,23,42,0.08);
}

.score-number {
  font-size: 70px;
  font-weight: 900;
}

.recommendation {
  background: #ffffff;
  border-left: 6px solid #4f46e5;
  border-radius: 15px;
  padding: 20px;
  margin-bottom: 15px;

  box-shadow:
    0 4px 15px rgba(15,23,42,0.06);
}

.recommendation h4 {
  font-weight: 800;
}

.green-box {
  background: #ecfdf5;
  border-left: 7px solid #16a34a;
  padding: 22px;
  border-radius: 15px;
  margin-bottom: 15px;
}

.yellow-box {
  background: #fffbeb;
  border-left: 7px solid #f59e0b;
  padding: 22px;
  border-radius: 15px;
  margin-bottom: 15px;
}

.red-box {
  background: #fef2f2;
  border-left: 7px solid #dc2626;
  padding: 22px;
  border-radius: 15px;
  margin-bottom: 15px;
}

.factor {
  background: #f8fafc;
  border-radius: 14px;
  padding: 17px;
  margin-bottom: 12px;
}

.plan {
  background: white;
  padding: 22px;
  border-radius: 17px;
  margin-bottom: 15px;

  box-shadow:
    0 4px 15px rgba(15,23,42,0.06);
}

.badge {
  background: white;
  border-radius: 20px;
  padding: 25px;
  text-align: center;

  box-shadow:
    0 5px 18px rgba(15,23,42,0.07);
}

.badge-icon {
  font-size: 48px;
}

.stop-time {
  font-size: 35px;
  font-weight: 800;
  color: #4f46e5;
}

.warning-text {
  color: #dc2626;
  font-weight: 700;
}

.success-text {
  color: #16a34a;
  font-weight: 700;
}

.disclaimer {
  background: #f1f5f9;
  border-radius: 13px;
  padding: 17px;
  font-size: 13px;
  color: #475569;
}

.section-title {
  font-weight: 800;
  margin-bottom: 20px;
}

.btn {
  border-radius: 10px;
  font-weight: 700;
}
"
      )
    )
  ),
  
  
  # ==========================================================
  # HOME
  # ==========================================================
  
  nav_panel(
    "🏠 Home",
    
    div(
      class = "hero",
      
      h1(
        "Play Smart. Stay Balanced. 🎮"
      ),
      
      p(
        "GameBalance helps gamers recognize unhealthy gaming ",
        "patterns and build healthier gaming habits."
      ),
      
      p(
        strong(
          "Our goal is prevention — not punishment."
        )
      )
    ),
    
    
    fluidRow(
      
      column(
        3,
        
        div(
          class = "metric",
          
          div(
            class = "metric-icon",
            "👥"
          ),
          
          div(
            class = "metric-label",
            "Gamers in Dataset"
          ),
          
          div(
            class = "metric-value",
            nrow(gaming_data)
          )
        )
      ),
      
      
      column(
        3,
        
        div(
          class = "metric",
          
          div(
            class = "metric-icon",
            "📊"
          ),
          
          div(
            class = "metric-label",
            "Dataset Variables"
          ),
          
          div(
            class = "metric-value",
            ncol(gaming_data)
          )
        )
      ),
      
      
      column(
        3,
        
        div(
          class = "metric",
          
          div(
            class = "metric-icon",
            "🛡️"
          ),
          
          div(
            class = "metric-label",
            "Purpose"
          ),
          
          div(
            class = "metric-value",
            "Prevention"
          )
        )
      ),
      
      
      column(
        3,
        
        div(
          class = "metric",
          
          div(
            class = "metric-icon",
            "🤖"
          ),
          
          div(
            class = "metric-label",
            "Coach"
          ),
          
          div(
            class = "metric-value",
            "Personal"
          )
        )
      )
    ),
    
    
    br(),
    
    
    div(
      class = "card-box",
      
      h2(
        class = "section-title",
        "🛡️ How GameBalance Helps"
      ),
      
      fluidRow(
        
        column(
          4,
          
          h4(
            "1️⃣ Analyze"
          ),
          
          p(
            "Understand your gaming time, sleep, exercise, ",
            "responsibilities and gaming patterns."
          )
        ),
        
        column(
          4,
          
          h4(
            "2️⃣ Identify"
          ),
          
          p(
            "Find behaviors that may increase the chance ",
            "of unhealthy gaming habits."
          )
        ),
        
        column(
          4,
          
          h4(
            "3️⃣ Prevent"
          ),
          
          p(
            "Receive practical recommendations designed ",
            "specifically for your situation."
          )
        )
      )
    ),
    
    
    div(
      class = "disclaimer",
      
      strong(
        "Important:"
      ),
      
      " GameBalance is an educational prevention and ",
      "awareness system. It does not diagnose gaming ",
      "addiction or any medical condition."
    )
  ),
  
  
  # ==========================================================
  # ASSESSMENT
  # ==========================================================
  
  nav_panel(
    "🎮 Assessment",
    
    h2(
      class = "section-title",
      "Gaming Behavior Assessment"
    ),
    
    p(
      "Enter your typical behavior. Be honest — the goal is ",
      "to identify habits that you can improve."
    ),
    
    br(),
    
    
    fluidRow(
      
      column(
        
        5,
        
        div(
          class = "card-box",
          
          h3(
            "🎮 Gaming"
          ),
          
          numericInput(
            "daily_hours",
            "Gaming hours per day",
            value = 4,
            min = 0,
            max = 24,
            step = 0.5
          ),
          
          numericInput(
            "sessions_week",
            "Gaming sessions per week",
            value = 7,
            min = 0,
            max = 100
          ),
          
          checkboxInput(
            "late_gaming",
            "I frequently play late at night",
            FALSE
          ),
          
          checkboxInput(
            "difficulty_stop",
            "I sometimes find it difficult to stop playing",
            FALSE
          ),
          
          checkboxInput(
            "skip_responsibilities",
            "I sometimes delay important responsibilities to play",
            FALSE
          ),
          
          hr(),
          
          h3(
            "🌱 Lifestyle"
          ),
          
          numericInput(
            "sleep_hours",
            "Sleep hours per day",
            value = 7,
            min = 0,
            max = 24,
            step = 0.5
          ),
          
          numericInput(
            "exercise_hours",
            "Exercise / physical activity per week",
            value = 4,
            min = 0,
            max = 50,
            step = 0.5
          ),
          
          numericInput(
            "study_hours",
            "Study / work hours per day",
            value = 6,
            min = 0,
            max = 24,
            step = 0.5
          ),
          
          numericInput(
            "social_hours",
            "Offline social / hobby hours per week",
            value = 5,
            min = 0,
            max = 50,
            step = 0.5
          ),
          
          br(),
          
          actionButton(
            "analyze",
            "✨ Analyze My Gaming Behavior",
            class = "btn-primary",
            width = "100%"
          )
        )
      ),
      
      
      column(
        
        7,
        
        div(
          class = "card-box",
          
          h3(
            "📋 Assessment Summary"
          ),
          
          uiOutput(
            "assessment_summary"
          )
        )
      )
    )
  ),
  
  
  # ==========================================================
  # RISK
  # ==========================================================
  
  nav_panel(
    "🧠 Risk Analysis",
    
    h2(
      class = "section-title",
      "Your Gaming Behavior Risk"
    ),
    
    fluidRow(
      
      column(
        
        5,
        
        uiOutput(
          "risk_result"
        )
      ),
      
      column(
        
        7,
        
        div(
          class = "card-box",
          
          h3(
            "🔎 Why did I get this result?"
          ),
          
          uiOutput(
            "risk_explanation"
          )
        )
      )
    ),
    
    
    div(
      class = "card-box",
      
      h3(
        "⚠️ Your Main Risk Factors"
      ),
      
      uiOutput(
        "risk_factors"
      )
    )
  ),
  
  
  # ==========================================================
  # WELLNESS
  # ==========================================================
  
  nav_panel(
    "💯 Wellness",
    
    h2(
      class = "section-title",
      "Gaming Wellness Score"
    ),
    
    fluidRow(
      
      column(
        5,
        
        uiOutput(
          "wellness_card"
        )
      ),
      
      column(
        7,
        
        div(
          class = "card-box",
          
          h3(
            "📊 Your Wellness Areas"
          ),
          
          uiOutput(
            "wellness_breakdown"
          )
        )
      )
    )
  ),
  
  
  # ==========================================================
  # PREVENTION COACH
  # ==========================================================
  
  nav_panel(
    "🤖 Prevention Coach",
    
    div(
      class = "hero",
      
      h2(
        "🤖 GameBalance Prevention Coach"
      ),
      
      p(
        "Your coach gives recommendations based on your ",
        "individual gaming behavior."
      )
    ),
    
    
    div(
      class = "card-box",
      
      h2(
        "🛡️ How to Prevent Gaming Addiction"
      ),
      
      uiOutput(
        "personal_recommendations"
      )
    ),
    
    
    div(
      class = "card-box",
      
      h2(
        "⏱️ Your Gaming Schedule"
      ),
      
      uiOutput(
        "gaming_schedule"
      )
    ),
    
    
    div(
      class = "card-box",
      
      h2(
        "⏸️ Break Planner"
      ),
      
      uiOutput(
        "break_plan"
      )
    )
  ),
  
  
  # ==========================================================
  # 7-DAY PLAN
  # ==========================================================
  
  nav_panel(
    "📅 7-Day Plan",
    
    h2(
      class = "section-title",
      "Your 7-Day Prevention Challenge"
    ),
    
    p(
      "Small changes are easier to maintain than trying to ",
      "change everything in one day."
    ),
    
    br(),
    
    uiOutput(
      "seven_day_plan"
    )
  ),
  
  
  # ==========================================================
  # SIMULATOR
  # ==========================================================
  
  nav_panel(
    "📈 Improvement Simulator",
    
    h2(
      class = "section-title",
      "What If I Reduce My Gaming?"
    ),
    
    div(
      class = "card-box",
      
      p(
        "Use the slider to see how reducing daily gaming ",
        "time could affect your wellness score."
      ),
      
      sliderInput(
        "sim_hours",
        "Future gaming hours per day",
        min = 0,
        max = 12,
        value = 4,
        step = 0.5
      ),
      
      br(),
      
      uiOutput(
        "simulation_result"
      )
    )
  ),
  
  
  # ==========================================================
  # ACHIEVEMENTS
  # ==========================================================
  
  nav_panel(
    "🏆 Achievements",
    
    h2(
      class = "section-title",
      "Healthy Gaming Achievements"
    ),
    
    p(
      "The goal is not to stop gaming. The goal is to control ",
      "gaming instead of allowing gaming to control your routine."
    ),
    
    br(),
    
    uiOutput(
      "achievements"
    )
  ),
  
  
  # ==========================================================
  # ANALYTICS
  # ==========================================================
  
  nav_panel(
    "📊 Analytics",
    
    h2(
      class = "section-title",
      "Gaming Behavior Analytics"
    ),
    
    fluidRow(
      
      column(
        
        6,
        
        div(
          class = "card-box",
          
          h3(
            "🎮 Gaming Hours Distribution"
          ),
          
          plotOutput(
            "gaming_chart",
            height = "350px"
          )
        )
      ),
      
      
      column(
        
        6,
        
        div(
          class = "card-box",
          
          h3(
            "🎯 Game Categories"
          ),
          
          plotOutput(
            "game_chart",
            height = "350px"
          )
        )
      )
    ),
    
    
    div(
      class = "card-box",
      
      h3(
        "📋 Statistical Summary"
      ),
      
      tableOutput(
        "summary"
      )
    )
  ),
  
  
  # ==========================================================
  # DATASET
  # ==========================================================
  
  nav_panel(
    "📋 Dataset",
    
    h2(
      class = "section-title",
      "Gaming Behavior Dataset"
    ),
    
    div(
      class = "card-box",
      
      DTOutput(
        "dataset"
      )
    )
  )
)


# ============================================================
# SERVER
# ============================================================

server <- function(input, output, session) {
  
  
  analyzed <- reactiveVal(FALSE)
  
  
  observeEvent(
    input$analyze,
    {
      analyzed(TRUE)
    }
  )
  
  
  # ==========================================================
  # RISK SCORE
  # ==========================================================
  
  risk_score <- reactive({
    
    req(
      analyzed()
    )
    
    score <- 0
    
    
    # Gaming duration
    
    if (input$daily_hours >= 8) {
      
      score <- score + 5
      
    } else if (input$daily_hours >= 6) {
      
      score <- score + 4
      
    } else if (input$daily_hours >= 4) {
      
      score <- score + 2
      
    } else if (input$daily_hours >= 2) {
      
      score <- score + 1
    }
    
    
    # Sessions
    
    if (input$sessions_week >= 14) {
      
      score <- score + 4
      
    } else if (input$sessions_week >= 10) {
      
      score <- score + 3
      
    } else if (input$sessions_week >= 7) {
      
      score <- score + 1
    }
    
    
    # Sleep
    
    if (input$sleep_hours < 6) {
      
      score <- score + 4
      
    } else if (input$sleep_hours < 7) {
      
      score <- score + 2
    }
    
    
    # Exercise
    
    if (input$exercise_hours < 2) {
      
      score <- score + 3
      
    } else if (input$exercise_hours < 4) {
      
      score <- score + 1
    }
    
    
    # Study/work
    
    if (input$study_hours < 2) {
      
      score <- score + 3
    }
    
    
    # Social activity
    
    if (input$social_hours < 2) {
      
      score <- score + 2
    }
    
    
    # Late gaming
    
    if (input$late_gaming) {
      
      score <- score + 3
    }
    
    
    # Difficulty stopping
    
    if (input$difficulty_stop) {
      
      score <- score + 4
    }
    
    
    # Responsibilities
    
    if (input$skip_responsibilities) {
      
      score <- score + 4
    }
    
    
    score
  })
  
  
  # ==========================================================
  # RISK LEVEL
  # ==========================================================
  
  risk_level <- reactive({
    
    s <- risk_score()
    
    if (s >= 16) {
      
      "HIGH"
      
    } else if (s >= 8) {
      
      "MODERATE"
      
    } else {
      
      "LOW"
    }
  })
  
  
  # ==========================================================
  # WELLNESS SCORE
  # ==========================================================
  
  wellness_score <- reactive({
    
    req(
      analyzed()
    )
    
    s <- 100
    
    
    # Gaming
    
    if (input$daily_hours >= 8) {
      
      s <- s - 25
      
    } else if (input$daily_hours >= 6) {
      
      s <- s - 18
      
    } else if (input$daily_hours >= 4) {
      
      s <- s - 10
      
    } else if (input$daily_hours >= 2) {
      
      s <- s - 5
    }
    
    
    # Sleep
    
    if (input$sleep_hours < 6) {
      
      s <- s - 20
      
    } else if (input$sleep_hours < 7) {
      
      s <- s - 10
      
    } else if (input$sleep_hours >= 7) {
      
      s <- s + 3
    }
    
    
    # Exercise
    
    if (input$exercise_hours < 2) {
      
      s <- s - 15
      
    } else if (input$exercise_hours < 4) {
      
      s <- s - 7
      
    } else {
      
      s <- s + 2
    }
    
    
    # Study
    
    if (input$study_hours < 2) {
      
      s <- s - 10
    }
    
    
    # Social
    
    if (input$social_hours < 2) {
      
      s <- s - 8
    }
    
    
    # Late gaming
    
    if (input$late_gaming) {
      
      s <- s - 10
    }
    
    
    # Difficulty stopping
    
    if (input$difficulty_stop) {
      
      s <- s - 10
    }
    
    
    # Responsibilities
    
    if (input$skip_responsibilities) {
      
      s <- s - 10
    }
    
    
    max(
      0,
      min(
        100,
        round(s)
      )
    )
  })
  
  
  # ==========================================================
  # ASSESSMENT SUMMARY
  # ==========================================================
  
  output$assessment_summary <- renderUI({
    
    req(
      analyzed()
    )
    
    tagList(
      
      div(
        class = "factor",
        
        strong("🎮 Gaming Time"),
        
        br(),
        
        paste(
          input$daily_hours,
          "hours per day"
        )
      ),
      
      div(
        class = "factor",
        
        strong("🎮 Frequency"),
        
        br(),
        
        paste(
          input$sessions_week,
          "sessions per week"
        )
      ),
      
      div(
        class = "factor",
        
        strong("🌙 Sleep"),
        
        br(),
        
        paste(
          input$sleep_hours,
          "hours per day"
        )
      ),
      
      div(
        class = "factor",
        
        strong("🏃 Exercise"),
        
        br(),
        
        paste(
          input$exercise_hours,
          "hours per week"
        )
      ),
      
      div(
        class = "factor",
        
        strong("📚 Study / Work"),
        
        br(),
        
        paste(
          input$study_hours,
          "hours per day"
        )
      ),
      
      div(
        class = "factor",
        
        strong("👨‍👩‍👧 Social / Hobbies"),
        
        br(),
        
        paste(
          input$social_hours,
          "hours per week"
        )
      )
    )
  })
  
  
  # ==========================================================
  # RISK RESULT
  # ==========================================================
  
  output$risk_result <- renderUI({
    
    req(
      analyzed()
    )
    
    level <- risk_level()
    
    score <- risk_score()
    
    
    if (level == "LOW") {
      
      div(
        class = "green-box",
        
        h1(
          "🟢 LOW RISK"
        ),
        
        h3(
          paste(
            "Risk Score:",
            score
          )
        ),
        
        p(
          "Your current responses show relatively balanced ",
          "gaming behavior."
        ),
        
        p(
          strong(
            "Prevention goal:"
          ),
          
          " Maintain your healthy habits."
        )
      )
      
    } else if (level == "MODERATE") {
      
      div(
        class = "yellow-box",
        
        h1(
          "🟡 MODERATE RISK"
        ),
        
        h3(
          paste(
            "Risk Score:",
            score
          )
        ),
        
        p(
          "Some behaviors may develop into unhealthy patterns ",
          "if they continue or increase."
        ),
        
        p(
          strong(
            "Prevention goal:"
          ),
          
          " Make small changes now."
        )
      )
      
    } else {
      
      div(
        class = "red-box",
        
        h1(
          "🔴 HIGH RISK"
        ),
        
        h3(
          paste(
            "Risk Score:",
            score
          )
        ),
        
        p(
          "Several reported behaviors indicate that your ",
          "gaming routine needs stronger attention."
        ),
        
        p(
          strong(
            "Prevention goal:"
          ),
          
          " Create a structured gaming and lifestyle routine."
        )
      )
    }
  })
  
  
  # ==========================================================
  # RISK EXPLANATION
  # ==========================================================
  
  output$risk_explanation <- renderUI({
    
    req(
      analyzed()
    )
    
    messages <- c()
    
    
    if (input$daily_hours >= 6) {
      
      messages <- c(
        messages,
        paste(
          "Your gaming duration is relatively high."
        )
      )
    }
    
    
    if (input$sleep_hours < 7) {
      
      messages <- c(
        messages,
        paste(
          "Your sleep duration is below the target used by this application."
        )
      )
    }
    
    
    if (input$exercise_hours < 2) {
      
      messages <- c(
        messages,
        paste(
          "Your physical activity is relatively low."
        )
      )
    }
    
    
    if (input$late_gaming) {
      
      messages <- c(
        messages,
        paste(
          "You reported frequent late-night gaming."
        )
      )
    }
    
    
    if (input$difficulty_stop) {
      
      messages <- c(
        messages,
        paste(
          "You reported difficulty stopping gaming."
        )
      )
    }
    
    
    if (input$skip_responsibilities) {
      
      messages <- c(
        messages,
        paste(
          "Gaming sometimes interferes with responsibilities."
        )
      )
    }
    
    
    if (input$social_hours < 2) {
      
      messages <- c(
        messages,
        paste(
          "Offline social or hobby time is relatively low."
        )
      )
    }
    
    
    if (length(messages) == 0) {
      
      messages <- c(
        "Your current answers do not show major warning factors."
      )
    }
    
    
    tagList(
      
      lapply(
        
        messages,
        
        function(x) {
          
          div(
            class = "recommendation",
            
            paste(
              "•",
              x
            )
          )
        }
      )
    )
  })
  
  
  # ==========================================================
  # RISK FACTORS
  # ==========================================================
  
  output$risk_factors <- renderUI({
    
    req(
      analyzed()
    )
    
    factors <- c()
    
    
    if (input$daily_hours >= 6) {
      
      factors <- c(
        factors,
        "⏱ High gaming duration"
      )
    }
    
    
    if (input$sleep_hours < 7) {
      
      factors <- c(
        factors,
        "🌙 Insufficient sleep"
      )
    }
    
    
    if (input$exercise_hours < 2) {
      
      factors <- c(
        factors,
        "🏃 Low physical activity"
      )
    }
    
    
    if (input$late_gaming) {
      
      factors <- c(
        factors,
        "🌙 Late-night gaming"
      )
    }
    
    
    if (input$difficulty_stop) {
      
      factors <- c(
        factors,
        "⏹ Difficulty stopping"
      )
    }
    
    
    if (input$skip_responsibilities) {
      
      factors <- c(
        factors,
        "📚 Gaming interfering with responsibilities"
      )
    }
    
    
    if (input$social_hours < 2) {
      
      factors <- c(
        factors,
        "👨‍👩‍👧 Limited offline activities"
      )
    }
    
    
    if (length(factors) == 0) {
      
      return(
        div(
          class = "green-box",
          
          "✅ No major risk factor identified."
        )
      )
    }
    
    
    tagList(
      
      lapply(
        
        factors,
        
        function(x) {
          
          div(
            class = "factor",
            x
          )
        }
      )
    )
  })
  
  
  # ==========================================================
  # WELLNESS CARD
  # ==========================================================
  
  output$wellness_card <- renderUI({
    
    req(
      analyzed()
    )
    
    score <- wellness_score()
    
    
    label <- if (
      
      score >= 80
      
    ) {
      
      "EXCELLENT BALANCE"
      
    } else if (
      
      score >= 60
      
    ) {
      
      "GOOD BALANCE"
      
    } else if (
      
      score >= 40
      
    ) {
      
      "NEEDS ATTENTION"
      
    } else {
      
      "PRIORITY FOR IMPROVEMENT"
    }
    
    
    div(
      class = "score-box",
      
      div(
        "🎯"
      ),
      
      div(
        class = "score-number",
        
        paste0(
          score,
          "/100"
        )
      ),
      
      h3(
        label
      ),
      
      p(
        "Gaming Wellness Score"
      ),
      
      div(
        class = "progress",
        
        div(
          class = "progress-bar bg-success",
          
          style = paste0(
            "width:",
            score,
            "%"
          )
        )
      )
    )
  })
  
  
  # ==========================================================
  # WELLNESS BREAKDOWN
  # ==========================================================
  
  output$wellness_breakdown <- renderUI({
    
    req(
      analyzed()
    )
    
    
    gaming_score <- if (
      
      input$daily_hours <= 3
      
    ) {
      
      100
      
    } else if (
      
      input$daily_hours <= 5
      
    ) {
      
      75
      
    } else if (
      
      input$daily_hours <= 7
      
    ) {
      
      50
      
    } else {
      
      25
    }
    
    
    sleep_score <- min(
      100,
      input$sleep_hours / 8 * 100
    )
    
    
    exercise_score <- min(
      100,
      input$exercise_hours / 5 * 100
    )
    
    
    study_score <- min(
      100,
      input$study_hours / 6 * 100
    )
    
    
    social_score <- min(
      100,
      input$social_hours / 7 * 100
    )
    
    
    values <- list(
      
      list(
        "🎮 Gaming Balance",
        round(gaming_score)
      ),
      
      list(
        "🌙 Sleep",
        round(sleep_score)
      ),
      
      list(
        "🏃 Physical Activity",
        round(exercise_score)
      ),
      
      list(
        "📚 Study / Work",
        round(study_score)
      ),
      
      list(
        "👨‍👩‍👧 Social / Hobbies",
        round(social_score)
      )
    )
    
    
    tagList(
      
      lapply(
        
        values,
        
        function(v) {
          
          div(
            
            class = "factor",
            
            strong(
              v[[1]]
            ),
            
            br(),
            
            div(
              class = "progress",
              
              div(
                class = "progress-bar bg-primary",
                
                style = paste0(
                  "width:",
                  v[[2]],
                  "%"
                )
              )
            ),
            
            small(
              paste0(
                v[[2]],
                "/100"
              )
            )
          )
        }
      )
    )
  })
  
  
  # ==========================================================
  # PERSONALIZED PREVENTION RECOMMENDATIONS
  # ==========================================================
  
  output$personal_recommendations <- renderUI({
    
    req(
      analyzed()
    )
    
    
    recommendations <- list()
    
    
    # --------------------------------------------------------
    # GAMING TIME
    # --------------------------------------------------------
    
    if (input$daily_hours >= 8) {
      
      recommendations <- append(
        recommendations,
        
        list(
          list(
            "🔴 Reduce gaming gradually",
            
            paste0(
              "You reported approximately ",
              input$daily_hours,
              " hours of gaming per day. ",
              "Do not try to change everything overnight. ",
              "Start by reducing your daily gaming target by ",
              "about 1 hour and maintain that target for several ",
              "days before reducing it again."
            )
          )
        )
      )
      
    } else if (input$daily_hours >= 6) {
      
      recommendations <- append(
        recommendations,
        
        list(
          list(
            "🟡 Set a realistic daily limit",
            
            paste0(
              "Your current gaming time is ",
              input$daily_hours,
              " hours/day. ",
              "Choose a specific stopping time and aim to ",
              "reduce gaming gradually rather than making an ",
              "unrealistic sudden change."
            )
          )
        )
      )
      
    } else if (input$daily_hours >= 4) {
      
      recommendations <- append(
        recommendations,
        
        list(
          list(
            "🟡 Keep gaming within a planned window",
            
            paste(
              "Your gaming time is manageable but should be ",
              "planned. Decide your gaming start and stop time ",
              "before opening the game."
            )
          )
        )
      )
      
    } else {
      
      recommendations <- append(
        recommendations,
        
        list(
          list(
            "🟢 Protect your current balance",
            
            paste(
              "Your gaming duration is currently relatively ",
              "controlled. Continue using a planned gaming ",
              "schedule and avoid allowing gaming time to ",
              "gradually increase."
            )
          )
        )
      )
    }
    
    
    # --------------------------------------------------------
    # STOPPING DIFFICULTY
    # --------------------------------------------------------
    
    if (input$difficulty_stop) {
      
      recommendations <- append(
        
        recommendations,
        
        list(
          list(
            "⏹ Use a stopping rule",
            
            paste(
              "You reported difficulty stopping. Before starting ",
              "a session, decide exactly when you will stop. ",
              "Set a timer and avoid starting another match or ",
              "round after the planned stopping point."
            )
          )
        )
      )
    }
    
    
    # --------------------------------------------------------
    # SLEEP
    # --------------------------------------------------------
    
    if (input$sleep_hours < 6) {
      
      recommendations <- append(
        
        recommendations,
        
        list(
          list(
            "🔴 Protect your sleep first",
            
            paste(
              "You reported less than 6 hours of sleep. ",
              "Gaming should not replace sleep. Establish a ",
              "fixed bedtime and create a gaming-free period ",
              "before sleeping."
            )
          )
        )
      )
      
    } else if (input$sleep_hours < 7) {
      
      recommendations <- append(
        
        recommendations,
        
        list(
          list(
            "🟡 Improve your sleep routine",
            
            paste(
              "Your sleep duration could be improved. ",
              "Set a consistent bedtime and stop gaming ",
              "before your planned sleep period."
            )
          )
        )
      )
      
    } else {
      
      recommendations <- append(
        
        recommendations,
        
        list(
          list(
            "🟢 Protect your sleep",
            
            paste(
              "Your reported sleep duration is a positive ",
              "factor. Keep gaming from interfering with it."
            )
          )
        )
      )
    }
    
    
    # --------------------------------------------------------
    # LATE NIGHT
    # --------------------------------------------------------
    
    if (input$late_gaming) {
      
      recommendations <- append(
        
        recommendations,
        
        list(
          list(
            "🌙 Create a gaming-free bedtime zone",
            
            paste(
              "You reported frequent late-night gaming. ",
              "Choose a fixed time when gaming ends each night. ",
              "Use the final part of the evening for relaxing ",
              "activities instead."
            )
          )
        )
      )
    }
    
    
    # --------------------------------------------------------
    # EXERCISE
    # --------------------------------------------------------
    
    if (input$exercise_hours < 2) {
      
      recommendations <- append(
        
        recommendations,
        
        list(
          list(
            "🏃 Replace some gaming time with movement",
            
            paste(
              "Your physical activity is currently low. ",
              "Start with 20–30 minutes of walking, sport or ",
              "exercise on several days of the week."
            )
          )
        )
      )
      
    } else {
      
      recommendations <- append(
        
        recommendations,
        
        list(
          list(
            "🟢 Keep physical activity in your routine",
            
            paste(
              "Continue making physical activity part of ",
              "your week so gaming does not become your only ",
              "recreational activity."
            )
          )
        )
      )
    }
    
    
    # --------------------------------------------------------
    # STUDY / WORK
    # --------------------------------------------------------
    
    if (input$study_hours < 2) {
      
      recommendations <- append(
        
        recommendations,
        
        list(
          list(
            "📚 Responsibilities before gaming",
            
            paste(
              "Set a simple rule: complete your important ",
              "study or work tasks before starting recreational ",
              "gaming."
            )
          )
        )
      )
    } else if (input$skip_responsibilities) {
      
      recommendations <- append(
        
        recommendations,
        
        list(
          list(
            "📚 Stop gaming from replacing responsibilities",
            
            paste(
              "You reported delaying responsibilities to play. ",
              "Create a priority list and finish essential tasks ",
              "before starting your gaming session."
            )
          )
        )
      )
    }
    
    
    # --------------------------------------------------------
    # SOCIAL
    # --------------------------------------------------------
    
    if (input$social_hours < 2) {
      
      recommendations <- append(
        
        recommendations,
        
        list(
          list(
            "👨‍👩‍👧 Increase offline activities",
            
            paste(
              "Try to include time with family, friends, ",
              "sports, hobbies or outdoor activities each week. ",
              "Gaming should be one activity among several."
            )
          )
        )
      )
    }
    
    
    # --------------------------------------------------------
    # BREAKS
    # --------------------------------------------------------
    
    recommendations <- append(
      
      recommendations,
      
      list(
        list(
          "⏸ Follow the break rule",
          
          paste(
            "During longer gaming sessions, pause regularly. ",
            "Stand up, stretch, drink water and look away from ",
            "the screen before continuing."
          )
        )
      )
    )
    
    
    # --------------------------------------------------------
    # EMOTIONAL GAMING
    # --------------------------------------------------------
    
    recommendations <- append(
      
      recommendations,
      
      list(
        list(
          "🧘 Don't make gaming your only coping strategy",
          
          paste(
            "When bored, stressed or frustrated, try another ",
            "activity sometimes: walking, music, exercise, ",
            "talking to someone, hobbies or relaxation."
          )
        )
      )
    )
    
    
    tagList(
      
      lapply(
        
        recommendations,
        
        function(r) {
          
          div(
            
            class = "recommendation",
            
            h4(
              r[[1]]
            ),
            
            p(
              r[[2]]
            )
          )
        }
      )
    )
  })
  
  
  # ==========================================================
  # GAMING SCHEDULE
  # ==========================================================
  
  output$gaming_schedule <- renderUI({
    
    req(
      analyzed()
    )
    
    
    recommended_hours <- if (
      
      input$daily_hours >= 8
      
    ) {
      
      max(
        4,
        input$daily_hours - 1
      )
      
    } else if (
      
      input$daily_hours >= 6
      
    ) {
      
      max(
        4,
        input$daily_hours - 0.5
      )
      
    } else {
      
      input$daily_hours
    }
    
    
    div(
      
      h4(
        "🎯 Suggested initial daily target"
      ),
      
      div(
        class = "stop-time",
        
        paste0(
          round(
            recommended_hours,
            1
          ),
          " hours"
        )
      ),
      
      p(
        "This is a gradual behavioral target, not a medical limit."
      ),
      
      hr(),
      
      h4(
        "🌙 Sleep Protection"
      ),
      
      p(
        "Keep the final hour before your planned bedtime ",
        "gaming-free whenever possible."
      ),
      
      h4(
        "📅 Schedule Rule"
      ),
      
      p(
        "Choose your gaming window before starting. ",
        "Do not allow an unplanned session to extend ",
        "indefinitely."
      )
    )
  })
  
  
  # ==========================================================
  # BREAK PLANNER
  # ==========================================================
  
  output$break_plan <- renderUI({
    
    req(
      analyzed()
    )
    
    
    if (input$daily_hours <= 2) {
      
      message <- paste(
        "For shorter sessions, take a short break between ",
        "gaming sessions and avoid continuous play."
      )
      
    } else if (input$daily_hours <= 4) {
      
      message <- paste(
        "Plan a short break approximately every 60–90 minutes."
      )
      
    } else {
      
      message <- paste(
        "For longer gaming periods, use regular breaks and ",
        "avoid one uninterrupted gaming block."
      )
    }
    
    
    div(
      
      class = "yellow-box",
      
      h4(
        "⏸ Your Break Strategy"
      ),
      
      p(
        message
      ),
      
      tags$ul(
        
        tags$li(
          "Stand up"
        ),
        
        tags$li(
          "Stretch"
        ),
        
        tags$li(
          "Drink water"
        ),
        
        tags$li(
          "Walk for a few minutes"
        ),
        
        tags$li(
          "Look away from the screen"
        )
      )
    )
  })
  
  
  # ==========================================================
  # 7-DAY PLAN
  # ==========================================================
  
  output$seven_day_plan <- renderUI({
    
    req(
      analyzed()
    )
    
    
    plan <- list(
      
      list(
        "DAY 1",
        "🎯 Set your gaming limit",
        "Decide your gaming start and stop time before playing."
      ),
      
      list(
        "DAY 2",
        "⏸ Practice planned breaks",
        "Take regular breaks instead of playing continuously."
      ),
      
      list(
        "DAY 3",
        "🌙 Protect sleep",
        "Finish gaming before your planned sleep period."
      ),
      
      list(
        "DAY 4",
        "🏃 Replace gaming time",
        "Use at least 30 minutes for walking, sport or exercise."
      ),
      
      list(
        "DAY 5",
        "📚 Responsibilities first",
        "Complete important study/work before recreational gaming."
      ),
      
      list(
        "DAY 6",
        "👨‍👩‍👧 Offline activity",
        "Spend time with family, friends or an offline hobby."
      ),
      
      list(
        "DAY 7",
        "📊 Review your week",
        "Check whether your gaming stayed within your planned limits."
      )
    )
    
    
    tagList(
      
      lapply(
        
        plan,
        
        function(x) {
          
          div(
            
            class = "plan",
            
            h3(
              x[[1]]
            ),
            
            h4(
              x[[2]]
            ),
            
            p(
              x[[3]]
            )
          )
        }
      )
    )
  })
  
  
  # ==========================================================
  # IMPROVEMENT SIMULATOR
  # ==========================================================
  
  output$simulation_result <- renderUI({
    
    req(
      analyzed()
    )
    
    
    current <- wellness_score()
    
    
    difference <- input$sim_hours -
      input$daily_hours
    
    
    simulated <- current
    
    
    if (difference < 0) {
      
      simulated <- simulated +
        abs(difference) * 5
      
    } else if (difference > 0) {
      
      simulated <- simulated -
        difference * 5
    }
    
    
    simulated <- round(
      max(
        0,
        min(
          100,
          simulated
        )
      )
    )
    
    
    improvement <- simulated - current
    
    
    if (improvement > 0) {
      
      result <- div(
        
        class = "green-box",
        
        h3(
          paste(
            "Potential Wellness Score:",
            simulated,
            "/100"
          )
        ),
        
        p(
          paste(
            "Potential improvement:",
            paste0(
              "+",
              improvement
            ),
            "points"
          )
        ),
        
        p(
          "Reducing gaming gradually may improve the balance ",
          "between gaming and other parts of your routine."
        )
      )
      
    } else if (improvement < 0) {
      
      result <- div(
        
        class = "red-box",
        
        h3(
          paste(
            "Estimated Score:",
            simulated,
            "/100"
          )
        ),
        
        p(
          paste(
            "Potential change:",
            improvement,
            "points"
          )
        )
      )
      
    } else {
      
      result <- div(
        
        class = "yellow-box",
        
        h3(
          paste(
            "Estimated Score:",
            simulated,
            "/100"
          )
        ),
        
        p(
          "This scenario does not change the estimated score."
        )
      )
    }
    
    
    result
  })
  
  
  # ==========================================================
  # ACHIEVEMENTS
  # ==========================================================
  
  output$achievements <- renderUI({
    
    req(
      analyzed()
    )
    
    
    score <- wellness_score()
    
    
    badges <- list(
      
      list(
        "🎯",
        "Balance Beginner",
        "Completed your first assessment."
      ),
      
      list(
        "⏸️",
        "Break Master",
        "Practice regular gaming breaks."
      ),
      
      list(
        "🌙",
        "Sleep Guardian",
        "Protect sleep from gaming."
      ),
      
      list(
        "🏃",
        "Active Gamer",
        "Keep physical activity in your routine."
      ),
      
      list(
        "📚",
        "Priority Player",
        "Complete responsibilities before gaming."
      ),
      
      list(
        "🌱",
        "Balance Builder",
        "Work toward a healthier gaming routine."
      )
    )
    
    
    if (score >= 80) {
      
      badges[[6]] <- list(
        
        "🏆",
        
        "Digital Wellness Champion",
        
        "Your reported gaming-life balance is strong."
      )
    }
    
    
    fluidRow(
      
      lapply(
        
        badges,
        
        function(b) {
          
          column(
            
            4,
            
            div(
              
              class = "badge",
              
              div(
                class = "badge-icon",
                b[[1]]
              ),
              
              h3(
                b[[2]]
              ),
              
              p(
                b[[3]]
              )
            ),
            
            br()
          )
        }
      )
    )
  })
  
  
  # ==========================================================
  # GAMING DATA CHART
  # ==========================================================
  
  output$gaming_chart <- renderPlot({
    
    if (is.null(gaming_hours_col)) {
      
      plot.new()
      
      text(
        0.5,
        0.5,
        "Gaming hours column was not found."
      )
      
      return()
    }
    
    
    values <- suppressWarnings(
      as.numeric(
        gaming_data[[gaming_hours_col]]
      )
    )
    
    
    values <- values[
      !is.na(values)
    ]
    
    
    if (length(values) == 0) {
      
      plot.new()
      
      text(
        0.5,
        0.5,
        "No numeric gaming-hour values."
      )
      
      return()
    }
    
    
    data_plot <- data.frame(
      Hours = values
    )
    
    
    ggplot(
      data_plot,
      aes(
        x = Hours
      )
    ) +
      
      geom_histogram(
        bins = 15,
        fill = "#4f46e5",
        color = "white"
      ) +
      
      labs(
        x = "Gaming Hours",
        y = "Number of Gamers"
      ) +
      
      theme_minimal()
  })
  
  
  # ==========================================================
  # GAME CATEGORY CHART
  # ==========================================================
  
  output$game_chart <- renderPlot({
    
    if (is.null(game_col)) {
      
      plot.new()
      
      text(
        0.5,
        0.5,
        "Game category column was not found."
      )
      
      return()
    }
    
    
    game_counts <- gaming_data %>%
      
      count(
        .data[[game_col]]
      ) %>%
      
      arrange(
        desc(n)
      )
    
    
    ggplot(
      game_counts,
      
      aes(
        x = reorder(
          .data[[game_col]],
          n
        ),
        y = n
      )
    ) +
      
      geom_col(
        fill = "#16a34a"
      ) +
      
      coord_flip() +
      
      labs(
        x = "Game Category",
        y = "Number of Gamers"
      ) +
      
      theme_minimal()
  })
  
  
  # ==========================================================
  # SUMMARY
  # ==========================================================
  
  output$summary <- renderTable({
    
    numeric_data <- gaming_data[
      sapply(
        gaming_data,
        is.numeric
      )
    ]
    
    
    if (ncol(numeric_data) == 0) {
      
      return(
        data.frame(
          Message = "No numerical columns found."
        )
      )
    }
    
    
    data.frame(
      
      Variable = names(
        numeric_data
      ),
      
      Minimum = sapply(
        numeric_data,
        
        function(x) {
          
          min(
            x,
            na.rm = TRUE
          )
        }
      ),
      
      Mean = sapply(
        numeric_data,
        
        function(x) {
          
          round(
            mean(
              x,
              na.rm = TRUE
            ),
            2
          )
        }
      ),
      
      Median = sapply(
        numeric_data,
        
        function(x) {
          
          median(
            x,
            na.rm = TRUE
          )
        }
      ),
      
      Maximum = sapply(
        numeric_data,
        
        function(x) {
          
          max(
            x,
            na.rm = TRUE
          )
        }
      )
    )
  })
  
  
  # ==========================================================
  # DATASET TABLE
  # ==========================================================
  
  output$dataset <- renderDT({
    
    datatable(
      
      gaming_data,
      
      filter = "top",
      
      options = list(
        
        pageLength = 10,
        
        scrollX = TRUE,
        
        autoWidth = TRUE
      )
    )
  })
}


# ============================================================
# RUN APPLICATION
# ============================================================

shinyApp(
  ui = ui,
  server = server
)