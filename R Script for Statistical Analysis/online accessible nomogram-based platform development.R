library(shiny)
library(survival)
library(readxl)

# Load training data and fit Cox model
train_data <- read_excel("E:/PerfusionHabitat/Analysis Final/trainingsetfinal.xlsx")
train_data <- as.data.frame(train_data)

train_data$Status <- as.numeric(train_data$Status)
train_data$Status[train_data$Status != 1] <- 0
train_data$MGMT <- factor(train_data$MGMT, levels = c(0, 1), labels = c("negative", "positive"))
train_data$GTR  <- factor(train_data$GTR,  levels = c(0, 1), labels = c("negative", "positive"))
train_data$Time_days <- as.numeric(train_data$Time) * 30

fit_cox <- coxph(Surv(Time_days, Status) ~ HRS + GTR + MGMT + KPS, data = train_data)

ui <- fluidPage(
  titlePanel("DynNom-Survival Prediction for Glioblastoma Patients"),
  sidebarLayout(
    sidebarPanel(
      sliderInput("HRS", "HRS:", 
                  min = min(train_data$HRS, na.rm = TRUE), 
                  max = max(train_data$HRS, na.rm = TRUE), 
                  value = median(train_data$HRS, na.rm = TRUE), 
                  step = 0.01),
      selectInput("GTR", "GTR:", choices = levels(train_data$GTR)),
      selectInput("MGMT", "MGMT:", choices = levels(train_data$MGMT)),
      sliderInput("KPS", "KPS:", min = 10, max = 100, value = 90, step = 10,
                  ticks = TRUE, animate = FALSE),
      numericInput("time", "Prediction Time (days):", value = 180, step = 30),
      actionButton("predict", "Predict")
    ),
    mainPanel(
      plotOutput("survPlot"),
      tableOutput("predTable")
    )
  )
)

server <- function(input, output) {
  observeEvent(input$predict, {
    new_data <- data.frame(
      HRS = input$HRS,
      GTR = factor(input$GTR, levels = levels(train_data$GTR)),
      MGMT = factor(input$MGMT, levels = levels(train_data$MGMT)),
      KPS = input$KPS
    )
    surv_pred <- survfit(fit_cox, newdata = new_data)
    output$survPlot <- renderPlot({
      plot(surv_pred, conf.int = TRUE, xlab = "Days", ylab = "Survival Probability",
           main = paste("Predicted Survival Curve at", input$time, "days"))
      abline(v = input$time, col = "red", lty = 2)
    })
    output$predTable <- renderTable({
      summ <- summary(surv_pred, times = input$time)
      data.frame(Time = summ$time, Survival_Probability = summ$surv)
    })
  })
}

shinyApp(ui, server)