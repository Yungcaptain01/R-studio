library(shiny)
library(survival)

model <- readRDS("hypertension_model.rds")

ui <- fluidPage(
  titlePanel("Hypertension Risk Checker"),
  sidebarLayout(
    sidebarPanel(
      numericInput("age", "Age (years)", 40, min = 20, max = 80),
      selectInput("sex", "Sex", c("Male", "Female")),
      numericInput("height", "Height (cm)", 170, min = 120, max = 220),
      numericInput("weight", "Weight (kg)", 70, min = 30, max = 250),
      numericInput("waist", "Waist circumference (cm)", 85, min = 50, max = 180),
      selectInput("smoking", "Smoking status", c("Never", "Former", "Current")),
      selectInput("diabetes", "Diabetes diagnosed?", c("No", "Yes")),
      actionButton("go", "Check my risk", class = "btn-primary")
    ),
    mainPanel(
      uiOutput("result"),
      br(),
      helpText("This tool is for awareness only and is not a medical diagnosis.
                Please have your blood pressure measured by a health professional.")
    )
  )
)

server <- function(input, output) {
  result <- eventReactive(input$go, {
    bmi <- input$weight / (input$height / 100)^2
    newdata <- data.frame(
      age = input$age, sex = input$sex, bmi = bmi, waist = input$waist,
      smoking = input$smoking, diabetes = input$diabetes
    )
    p <- predict(model, newdata, type = "response")
    list(p = p, bmi = bmi)
  })
  
  output$result <- renderUI({
    r <- result()
    level <- if (r$p < 0.25) "LOW" else if (r$p < 0.50) "MODERATE" else "HIGH"
    colour <- c(LOW = "green", MODERATE = "orange", HIGH = "red")[level]
    tagList(
      h3("Estimated probability: ", round(r$p * 100), "%"),
      h2(style = paste0("color:", colour), level, " RISK"),
      p("Your BMI: ", round(r$bmi, 1)),
      if (level != "LOW")
        p("Consider getting your blood pressure checked and discussing lifestyle
           changes (salt, weight, exercise, alcohol, smoking) with a clinician.")
      else
        p("Keep up healthy habits and check your blood pressure regularly.")
    )
  })
}

shinyApp(ui, server)