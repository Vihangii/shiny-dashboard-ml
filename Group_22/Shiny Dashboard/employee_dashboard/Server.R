library(shiny)
library(caret)
library(e1071)
library(rpart)
library(ggplot2)



data <- read.csv("Cleaned_Employee_Data_Enc.csv")

target <- "Attrition.left"

dt_model  <- readRDS("models/Decision_Tree_model.rds")
km_model  <- readRDS("models/k-mean model.rds")
log_model <- readRDS("models/Regression Model.rds")
nb_model  <- readRDS("models/naive_bayes_model.rds")

print(class(dt_model))

ui <- fluidPage(
  titlePanel("ML Model Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("model",
                  "Choose Model:",
                  choices = c("Decision Tree",
                              "K-Means",
                              "Logistic Regression",
                              "Naive Bayes")),
      actionButton("predict", "Run Model", class = "btn-success")
    ),
    
    mainPanel(
      verbatimTextOutput("result"),
      plotOutput("accuracyPlot"),
      plotOutput("plot")
    )
  )
)
server <- function(input, output) {
  
  observeEvent(input$predict, {
    
    # Clear previous outputs
    output$result <- renderPrint({})
    output$plot <- renderPlot({})
    output$rocPlot <- renderPlot({})
    
    if (input$model == "Decision Tree") {
      pred <- predict(dt_model, data)
      output$result <- renderPrint(table(pred))
    }
    
    else if (input$model == "K-Means") {
      output$plot <- renderPlot({
        plot(data[,1:2], col = km_model$cluster,
             main = "K-Means Clustering")
      })
    }
    
    else if (input$model == "Logistic Regression") {
      pred <- predict(log_model, data, type = "response")
      output$result <- renderPrint(summary(pred))
    }
    
    else if (input$model == "Naive Bayes") {
      pred <- predict(nb_model, data)
      output$result <- renderPrint(table(pred))
    }
    
    # Accuracy Comparison Bar Chart
    output$accuracyPlot <- renderPlot({
      acc <- c(
        "Decision Tree" = round(mean(predict(dt_model, data) == data[[target]])*100,2),
        "Logistic Regression" = round(mean(ifelse(predict(log_model, data, type="response")>0.5,"Yes","No") == data[[target]])*100,2),
        "Naive Bayes" = round(mean(predict(nb_model, data) == data[[target]])*100,2)
      )
      barplot(acc, col="red", main="Model Accuracy Comparison (%)", ylim=c(0,100))
    })
    
  })
}


shinyApp(ui = ui, server = server)
