
library(shiny)
library(tidyverse)
library(ggplot2)
library(lubridate)
library(caret)
library(tidyselect)
library(car)
library(datasets)
library(ggplot2)
library(corrplot)
library(dplyr)
library(packrat)
library(rsconnect)
library(Deriv)
# Get Data and Clean https://www.kaggle.com/datasets/codebynadiia/gdp-per-country-20202025
###setwd('C:/Users/ben/Documents/Carsdata')
data <- read.csv('a.csv')
dat <- data
dat$X2021 <- ifelse(is.na(data$X2021),data$X2020,data$X2021)
dat$X2022 <- ifelse(is.na(data$X2022),data$X2020,data$X2022)
dat$X2023 <- ifelse(is.na(data$X2023),data$X2020,data$X2023)
dat$X2024 <- ifelse(is.na(data$X2024),data$X2020,data$X2024)
dat$X2025 <- ifelse(is.na(data$X2025),data$X2020,data$X2025)

# Define UI for application that draws a histogram
ui <- fluidPage(

    # Application title
    titlePanel("World's GDP Frequency by Year"),

    # Sidebar with a slider input for Year Selector 
    sidebarLayout(
        sidebarPanel(
            sliderInput("bins",
                        "Year Selector:",
                        min = 2020,
                        max = 2025,
                        value = 2022)
        ),

        # Show a plot of the generated distribution
        mainPanel(
           plotOutput("distPlot")
        )
    )
)

# Define server logic required to draw a histogram
server <- function(input, output) {

    output$distPlot <- renderPlot({
        
        x    <- dat[, input$bins-2018]
        #Draw the histogram 
        hist(log(x), breaks = c(0,5,8,10,12,14,16,20),
             col = 'blue', border = 'black',freq = T,
             xlab = 'Log of GDP in 1000s of USD',
             ylab = 'Number Of Countries',
             main = paste('Histogram of Log of GDPs',(input$bins)))
    })
}

# Run the application 
shinyApp(ui = ui, server = server)
