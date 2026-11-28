library(magrittr)
library(dplyr)
library(ggplot2)
library(shiny)

ui <- fluidPage(
  title = "Digoxin Trial Explorer",
  plotOutput("plot"),
  hr(),
  
  fluidRow(
    column(4,
           h4("Digoxin Trial Explorer"),
           sliderInput("sampleSize", "Sample Size",
                       min = 500, max = 6800, value = 3000,
                       step = 200),
           br(),
           checkboxInput("smooth", "Smooth")),
    column(4,
           selectInput("X", "Y", names(DIG)),
           selectInput("X", "Y", names(DIG)),
           selectInput("color", "Color",c("None", names(DIG)))),
    column(4,
           selectInput("facet_row", "Facet Row",
                       c(None=".", names(DIG[sapply(DIG, is.factor)]))),
           selectInput("facet_col", "Facet Column",
                       c(None=".", names(DIG[sapply(DIG, is.factor)]))))
  )

)