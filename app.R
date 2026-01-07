###############################################################
# Lung Cancer – Simplified Correlation Analysis
# Purpose: Clear academic correlation representation
###############################################################

###############################################################
# 1. Load Packages (pacman)
###############################################################
if (!require(pacman)) install.packages("pacman")

pacman::p_load(
  tidyverse,
  janitor,
  corrplot,
  shiny
)

###############################################################
# 2. Load Data
###############################################################
lung <- read_csv("lungcancer.csv.csv") %>%
  clean_names()

###############################################################
# 3. Select Key Variables (ONLY 3 + outcome)
###############################################################
lung_selected <- lung %>%
  select(
    age,
    smoking,
    chronic_disease,
    lung_cancer
  )

###############################################################
# 4. Filters (2–3 meaningful filters)
###############################################################
lung_filtered <- lung_selected %>%
  filter(age >= 30) %>%                    # adult / higher-risk group
  drop_na() %>%                            # remove missing values
  mutate(
    smoking = ifelse(smoking == 2, 1, 0),
    chronic_disease = ifelse(chronic_disease == 2, 1, 0),
    lung_cancer = ifelse(lung_cancer == "YES", 1, 0)
  )

###############################################################
# 5. Correlation Matrix
###############################################################
cor_matrix <- cor(lung_filtered, use = "complete.obs")

###############################################################
# 6. Correlation Heatmap (Academic Style)
###############################################################
corrplot(
  cor_matrix,
  method = "color",
  type = "upper",
  tl.col = "black",
  tl.cex = 0.9,
  addCoef.col = "black",
  number.cex = 0.8
)

###############################################################
# 7. Simple Supporting Visual (Bar Chart)
###############################################################
ggplot(lung_filtered, aes(x = factor(smoking), fill = factor(lung_cancer))) +
  geom_bar(position = "fill") +
  labs(
    title = "Smoking Status and Lung Cancer",
    x = "Smoking (0 = No, 1 = Yes)",
    y = "Proportion",
    fill = "Lung Cancer"
  ) +
  theme_minimal()

###############################################################
# 8. Shiny App
###############################################################

ui <- fluidPage(
  titlePanel("Lung Cancer Correlation Explorer"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput(
        "ageRange",
        "Select Age Range:",
        min = min(lung_filtered$age),
        max = max(lung_filtered$age),
        value = c(40, 70)
      )
    ),
    
    mainPanel(
      plotOutput("corrPlot"),
      plotOutput("barPlot")
    )
  )
)

server <- function(input, output) {
  
  reactive_data <- reactive({
    lung_filtered %>%
      filter(age >= input$ageRange[1],
             age <= input$ageRange[2])
  })
  
  output$corrPlot <- renderPlot({
    cor_mat <- cor(reactive_data(), use = "complete.obs")
    corrplot(
      cor_mat,
      method = "color",
      type = "upper",
      tl.col = "black",
      addCoef.col = "black"
    )
  })
  
  output$barPlot <- renderPlot({
    ggplot(reactive_data(),
           aes(x = factor(smoking), fill = factor(lung_cancer))) +
      geom_bar(position = "fill") +
      theme_minimal() +
      labs(
        x = "Smoking",
        y = "Proportion",
        fill = "Lung Cancer"
      )
  })
}

shinyApp(ui = ui, server = server)

###############################################################
# End of Script
###############################################################
