library(magrittr)
library(dplyr)
library(ggplot2)
library(shiny)

source("../R/data_analysis.R")
print(getwd())
# read in dig dataset, selecting columns
DIG <- read.csv("DIG.csv")
DIG <- DIG %>% 
  select(ID, TRTMT, AGE, SEX, BMI, KLEVEL, CREAT, DIABP, SYSBP, HYPERTEN, CVD, WHF, DIG, HOSP, HOSPDAYS, DEATH, DEATHDAY)

# setting factors
dig_fact <- c("ID", "TRTMT", "SEX", "HYPERTEN", "CVD", "WHF", "DIG", "HOSP", "DEATH")
for(i in dig_fact){
  DIG[, i] <- as.factor(DIG[, i])
}


ui <- fluidPage(
  title = "Digoxin Trial Explorer",
  plotOutput("plot"),
  hr(),
  
  h3("Treatment Summary"),
  DT::DTOutput("treatmentTable"),
  
  hr(),
  
  h3("Treatment Comparison"),
  
  selectInput(
    "comparisonMetric",
    "Select metric to compare:",
    choices = c(
      "Mean Age",
      "Mean BMI",
      "Mean Systolic BP",
      "Mortality Rate"
    )
  ),
  
  plotOutput("comparisonPlot"),
  
  fluidRow(
    column(4,
           h4("Digoxin Trial Explorer"),
           sliderInput("sampleSize", "Sample Size",
                       min = 500, max = 6800, value = 3000,
                       step = 200),
           br(),
           checkboxInput("smooth", "Smooth")),
    column(4,
           selectInput("x", "X", names(DIG)),
           selectInput("y", "Y", names(DIG)),
           selectInput("color", "Color",c("None", names(DIG)))),
    column(4,
           selectInput("facet_row", "Facet Row",
                       c(None=".", names(DIG[sapply(DIG, is.factor)]))),
           selectInput("facet_col", "Facet Column",
                       c(None=".", names(DIG[sapply(DIG, is.factor)]))))
  )

)

server <- function(input, output) {
  
  # sample size based of slider
  plot.df <- reactive({
    DIG[sample(nrow(DIG), input$sampleSize),]
  })
  
  # plot stuff
  output$plot <- renderPlot({
    
    # to see if x, y are factors or not
    x_class <- "a"
    y_class <- "b"
    
    for(i in dig_fact){
      if(input$x == i){
        x_class <- "factor"
        break
      }
    }
    for(i in dig_fact){
      if(input$y == i){
        y_class <- "factor"
        break
      }
    }
    
    p <- ggplot(plot.df(), aes_string(x=input$x, y=input$y))
    
    # choosing which type of plot
    if(x_class != "factor"){  
      if(y_class != "factor"){ 
        p <- p + geom_point() 
      }
      else{
        p <- p + geom_boxplot() 
      }
    } else {
      if(y_class != "factor"){
        p <- p + geom_boxplot() 
      }
      else{
        p <- p + geom_bar(position = "dodge")
      }
    }
    
    # aesthetic options
    if (input$color != 'None')
      p <- p + aes_string(color=input$color)
    facets <- paste(input$facet_row, '~', input$facet_col)
    if (facets != '. ~ .')
      p <- p + facet_grid(facets)
    if (input$smooth)
      p <- p + geom_smooth()
    
    # output graph
    print(p)
  })

# Treatment summary table
output$treatmentTable <- DT::renderDT({
  
  results <- treatment_summary(plot.df())
  
  DT::datatable(
    results,
    colnames = c(
      "Treatment Group",
      "Patients",
      "Mean Age",
      "Mean BMI",
      "Mean Systolic BP",
      "Deaths",
      "Mortality Rate (%)"
    ),
    options = list(
      pageLength = 5,
      searching = FALSE,
      lengthChange = FALSE,
      info = FALSE
    ),
    rownames = FALSE
  )
  
})

# Treatment comparison plot
output$comparisonPlot <- renderPlot({
  
  results <- treatment_summary(plot.df())
  
  metric_col <- switch(
    input$comparisonMetric,
    "Mean Age" = "mean_age",
    "Mean BMI" = "mean_bmi",
    "Mean Systolic BP" = "mean_sysbp",
    "Mortality Rate" = "mortality_rate"
  )
  
  ggplot(results, aes(x = treatment_group, y = .data[[metric_col]], fill = treatment_group)) +
    geom_col() +
    scale_fill_manual(values = c("Placebo" = "steelblue", "Digoxin" = "orange")) +
    labs(
      x = "Treatment Group",
      y = input$comparisonMetric,
      title = paste(input$comparisonMetric, "by Treatment Group")
    ) +
    theme_minimal()
})
}



shinyApp(ui = ui, server = server)