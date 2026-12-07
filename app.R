library(shiny)
library(randomForest)
library(e1071)
library(caret)

# -----------------------------
# Global section: Load models AND scaling parameters
# -----------------------------
# Ensure this file contains model_rf, model_lr, model_svm, AND preProcValues
load("models.RData") 

ui <- fluidPage(
  titlePanel("🏦 Loan Status Prediction System"),
  sidebarLayout(
    sidebarPanel(
      h4("Enter Applicant Details"),
      # Ensure choices match the Factor levels from your training data exactly
      selectInput("Gender", "Gender:", choices = c("Male", "Female")),
      selectInput("Married", "Married:", choices = c("Yes", "No")),
      selectInput("Dependents", "Dependents:", choices = c("0", "1", "2", "3+")),
      selectInput("Education", "Education:", choices = c("Graduate", "Not Graduate")),
      selectInput("Self_Employed", "Self Employed:", choices = c("No", "Yes")), # Order matters to match levels usually
      numericInput("ApplicantIncome", "Applicant Income:", value = 5000, min = 0),
      numericInput("CoapplicantIncome", "Coapplicant Income:", value = 0, min = 0),
      numericInput("LoanAmount", "Loan Amount:", value = 150, min = 0),
      numericInput("Loan_Amount_Term", "Loan Term (months):", value = 360, min = 0),
      selectInput("Credit_History", "Credit History:", choices = c(1, 0)),
      selectInput("Property_Area", "Property Area:", choices = c("Urban", "Rural", "Semiurban")),
      selectInput("Model", "Select Model:", choices = c("Logistic Regression", "Random Forest", "SVM")),
      actionButton("predictBtn", "Predict Loan Status", class = "btn btn-primary")
    ),
    
    mainPanel(
      h3("Prediction Result:"),
      verbatimTextOutput("prediction"),
      hr(),
      h4("Debug Info (Scaled Input):"), # Helpful to see if scaling works
      verbatimTextOutput("debug_scaled")
    )
  )
)

server <- function(input, output) {
  
  observeEvent(input$predictBtn, {
    
    # 1. Create Raw Data Frame
    # Helper to get levels from the model (assuming model_rf is loaded)
    # This automatically matches whatever the model learned
    correct_levels <- model_rf$forest$xlevels
    
    new_data <- data.frame(
      Gender = factor(input$Gender, levels = correct_levels$Gender),
      Married = factor(input$Married, levels = correct_levels$Married),
      Dependents = factor(input$Dependents, levels = correct_levels$Dependents),
      Education = factor(input$Education, levels = correct_levels$Education),
      Self_Employed = factor(input$Self_Employed, levels = correct_levels$Self_Employed),
      ApplicantIncome = as.numeric(input$ApplicantIncome),
      CoapplicantIncome = as.numeric(input$CoapplicantIncome),
      LoanAmount = as.numeric(input$LoanAmount),
      Loan_Amount_Term = as.numeric(input$Loan_Amount_Term),
      Credit_History = as.numeric(input$Credit_History),
      Property_Area = factor(input$Property_Area, levels = correct_levels$Property_Area)
    )
    
    # 2. CRITICAL FIX: Scale the numeric data using the saved preProcValues
    num_cols <- c("ApplicantIncome", "CoapplicantIncome", "LoanAmount", "Loan_Amount_Term")
    
    # Check if preProcValues exists (loaded from RData)
    if(exists("preProcValues")) {
      new_data[num_cols] <- predict(preProcValues, new_data[num_cols])
    } else {
      showNotification("Error: Scaling parameters (preProcValues) not found in RData.", type = "error")
    }
    
    # 3. Prediction based on selected model
    prediction_result <- switch(input$Model,
                                "Logistic Regression" = predict(model_lr, new_data, type = "response"),
                                "Random Forest" = predict(model_rf, new_data, type = "class"),
                                "SVM" = predict(model_svm, new_data)
    )
    
    # 4. Handle Logistic Regression output (Prob -> Class)
    if (input$Model == "Logistic Regression") {
      # Ensure logic matches your Training labels (Check if >0.5 is Accepted or Rejected in your specific model)
      prediction_result <- ifelse(prediction_result > 0.5, "Accepted", "Rejected")
    }
    
    # Output Result
    output$prediction <- renderText({
      paste("Loan Status Prediction:", prediction_result)
    })
    
    # Output Debug Info (Optional: Remove later)
    output$debug_scaled <- renderPrint({
      print(new_data)
    })
  })
}

shinyApp(ui = ui, server = server)