library(shinydashboard)
library(tidyverse)
library(recipes)
library(mlr3verse)
library(mlr3proba)
library(mlr3extralearners)
library(survival)
library(randomForestSRC)
library(pracma)
library(DT)

newsample_input <- function(xname_ml, xname_ui, traindata){
  xi <- traindata[[xname_ml]]
  if (is.numeric(xi)) {
    column(width = 3,
        numericInput(inputId = xname_ml, 
                     label = xname_ui, 
                     value = median(xi)))
    
  } else {
    column(width = 3,
        selectInput(inputId = xname_ml, 
                    label = xname_ui, 
                    choices = levels(xi),
                    selected = levels(xi)[2]))
    
  }
}

########################################################

set.seed(150)
load("rsf.RData")
#选择3-8列和12-14列
xname_train4gbsg <- colnames(traindata4gbsg)[c(4:8,12:13)]

xname_input4gbsg <- colnames(traindata4gbsg)[c(4:8,12:13)]

interesttimepoints <- c(12 * c(1,2,3,4,5))

########################################################

ui <- dashboardPage(
  
  dashboardHeader(
    title="Random Survival Forest", titleWidth = 300
  ),
  
  dashboardSidebar(
    
    width = 300,
    sidebarMenu(
      menuItem("Model", 
               tabName = "model", 
               icon = icon('location-arrow')),
      menuItem("Prediction", 
               tabName = "prediction", 
               icon = icon('search'))
    )
  ),
  
  dashboardBody(
    tabItems(
##############################################
tabItem(
  tabName = "model",
  fluidPage(
  box(
  title = 'About Model', 
  status = 'success', 
  solidHeader = TRUE, 
  width = 12, 
  height = 200,
  helpText("Random Forest Survival Model for Predicting 1-Year, 3-Year, and 5-Year Overall Survival in Colorectal Signet Ring Cell Carcinoma"),
  hr(),
          )
        )
      ),
##############################################
tabItem(
  tabName = "prediction",
  fluidPage(
  box(
  title = 'Predict new observation', 
  status = 'primary', 
  solidHeader = TRUE, 
  width = 12, 
  height = 150,
  helpText("Please enter the variable data for the sample below and 
           click the Predict button."),
          ),
          box(title = 'X of New sample', 
              status = 'primary', 
              solidHeader = TRUE, 
              width = 12,
              map2(xname_train4gbsg, 
                   xname_input4gbsg, 
                   newsample_input, 
                   traindata = traindata4gbsg)),
          box(
            title = "Predict",
            status = 'primary', 
            solidHeader = TRUE, 
            width = 12,
            actionButton("predict", 
                         "Predict", 
                         class = "btn-warning"),
            
            fluidRow(
              column(
                width = 4,
                span(style = "font-size:25px;", 
                     textOutput("prediction1"))
              ),
              column(
                width = 4,
                span(style = "font-size:25px;", 
                     textOutput("prediction3"))
              ),
              column(
                width = 4,
                span(style = "font-size:25px;",
                     textOutput("prediction5"))
              )
            )
          ),
          box(
            title = "PredictSurvProb",
            status = 'primary', 
            solidHeader = TRUE, 
            width = 12,
            plotOutput("plotsp")
          )
        )
      )
      ##############################################
    )
  )
)

########################################################

server <- function(input, output) {
  
  values <- reactiveValues(samples = data.frame())
  
  observeEvent(input$predict, {
    
    new_sample4gbsg <-
      data.frame(matrix(NA,
                        nrow = 1,
                        ncol = length(xname_train4gbsg)))
    for (i in seq_along(xname_train4gbsg)) {
      valuei4gbsg <- input[[xname_train4gbsg[i]]]
      new_sample4gbsg[1, i] <- valuei4gbsg
    }
    names(new_sample4gbsg) <- xname_train4gbsg
    
    output$newsample4gbsg <- DT::renderDT({
      new_sample4gbsg
    }, options = list(scrollX = TRUE))
    
    traindata4gbsg[nrow(traindata4gbsg),xname_train4gbsg] <- new_sample4gbsg
    new_sample24gbsg <- traindata4gbsg
    lastN4gbsg <- nrow(new_sample24gbsg)
    
###################################
    
    new_sample34gbsg_rsf <- 
      bake(datarecipe_rsf4gbsg, new_data = new_sample24gbsg)
    predtrain_rsf <- 
      learner_rsf4gbsg$predict_newdata(new_sample34gbsg_rsf)
    predprobtrain_rsf <- 
      predtrain_rsf$distr[
        1:nrow(new_sample34gbsg_rsf)
      ]$survival(interesttimepoints) %>%
      t() %>%
      as.data.frame() %>%
      mutate(id = 1,
             model = "rsf")
    prediction4gbsg_rsf <- predprobtrain_rsf[lastN4gbsg,]
    
    output$prediction1 <- renderText({
      paste("1-year survival probability:", 
            round(prediction4gbsg_rsf[[1]], 4))
    })
    output$prediction3 <- renderText({
      paste("3-year survival probability:", 
            round(prediction4gbsg_rsf[[3]], 4))
    })
    output$prediction5 <- renderText({
      paste("5-year survival probability:", 
            round(prediction4gbsg_rsf[[5]], 4))
    })
    output$plotsp <- renderPlot({
      prediction4gbsg_rsf %>%
        pivot_longer(cols = 1:length(interesttimepoints)) %>%
        mutate(name = as.numeric(name)) %>%
        ggplot(aes(x = name, y = value, color = model)) +
        geom_point(size = 2) +
        geom_line(linewidth = 1) +
        scale_y_continuous(limits = c(0, 1)) +
        scale_x_continuous(breaks = interesttimepoints,
                           labels = interesttimepoints) +
        labs(x = "time(months)", y = "survival probability") +
        theme_bw() +
        theme(legend.position = c(0,0),
              legend.justification = c(0,0),
              legend.background = element_blank(),
              legend.key = element_blank(),
              legend.title = element_text(size = 20),
              legend.text = element_text(size = 15))
    })
    
  })

}

########################################################

shinyApp(ui = ui, server = server)
