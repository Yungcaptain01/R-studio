## Loading necessary packages

library(tidyverse)
library(shiny)
library(caret)
library(pROC)
library(nhanesA)
library(rsconnect)


demo <- nhanes("DEMO_J")
bmx  <- nhanes("BMX_J")
bpx  <- nhanes("BPX_J")
bpq  <- nhanes("BPQ_J")
smq  <- nhanes("SMQ_J")
diq  <- nhanes("DIQ_J")

## Merging data

raw <- demo %>% select(SEQN, RIAGENDR, RIDAGEYR) %>%
  inner_join(bmx %>% select(SEQN, BMXBMI, BMXWAIST), by = "SEQN") %>%
  inner_join(bpx %>% select(SEQN, starts_with("BPXSY"), starts_with("BPXDI")), by = "SEQN") %>%
  inner_join(bpq %>% select(SEQN, BPQ050A), by = "SEQN") %>%
  inner_join(smq %>% select(SEQN, SMQ020, SMQ040), by = "SEQN") %>%
  inner_join(diq %>% select(SEQN, DIQ010), by = "SEQN")

## Defining outcome and cleaning the data

df <- raw %>%
  mutate(
    sbp = rowMeans(select(., starts_with("BPXSY")), na.rm = TRUE),
    dbp = rowMeans(select(., starts_with("BPXDI")), na.rm = TRUE),
    on_meds = replace_na(BPQ050A == "Yes", FALSE),
    hypertension = factor(ifelse(sbp >= 130 | dbp >= 80 | on_meds, "Yes", "No"),
                          levels = c("No", "Yes")),
    smoking = case_when(
      SMQ020 == "No" ~ "Never",
      SMQ040 %in% c("Every day", "Some days") ~ "Current",
      SMQ020 == "Yes" ~ "Former"),
    diabetes = ifelse(DIQ010 == "Yes", "Yes", "No")
  ) %>%
  transmute(hypertension, age = RIDAGEYR, sex = as.character(RIAGENDR),
            bmi = BMXBMI, waist = BMXWAIST, smoking, diabetes) %>%
  filter(age >= 20) %>%
  drop_na() %>%
  mutate(across(c(sex, smoking, diabetes), factor))

table(df$hypertension)
str(df)

## Split, train and evaluate 

set.seed(123)
idx   <- createDataPartition(df$hypertension, p = 0.8, list = FALSE)
train <- df[idx, ]
test  <- df[-idx, ]

model <- glm(hypertension ~ age + sex + bmi + waist + smoking + diabetes,
             data = train, family = binomial)
summary(model)

# Evaluate on held-out data
probs <- predict(model, test, type = "response")
roc_obj <- roc(test$hypertension, probs)
auc(roc_obj)                       # aim for roughly 0.80+

pred_class <- factor(ifelse(probs > 0.5, "Yes", "No"), levels = c("No", "Yes"))
confusionMatrix(pred_class, test$hypertension, positive = "Yes")

## Saving the model

model$data <- NULL
saveRDS(model, "hypertension_model.rds")

## Building the shiny app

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

## App deploy

dir.create("hypertension_app")
file.copy("hypertension_future_model.rds", "hypertension_app/")
file.create("hypertension_app/app.R")

rsconnect::setAccountInfo(name='james-odepidan', token='EFC92ACBD085DB20E1A17D070FC4ABB4', secret='1aUNIrwvyuEfPh52RZoz14LvLQJBwhF+uPoumrVw')
rsconnect::deployApp()


