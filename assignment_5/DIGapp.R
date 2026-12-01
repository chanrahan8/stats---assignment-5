library(magrittr)
library(dplyr)
library(ggplot2)
library(DT)
library(shiny)
library(plotly)

# read in dig dataset, selecting columns
DIG <- read.csv("DIG.csv")
DIG <- DIG %>% 
  select(ID, TRTMT, AGE, SEX, BMI, KLEVEL, CREAT, DIABP, SYSBP, HYPERTEN, CVD, WHF, DIG, HOSP, HOSPDAYS, DEATH, DEATHDAY) %>%
  #adding labels to variables
  mutate( 
    TRTMT = if ("TRTMT" %in% names(.)) factor(TRTMT, levels = c(0,1), labels = c("Placebo", "Treatment")) else TRTMT,
    SEX = if("SEX" %in% names(.)) factor(SEX, levels = c(1 , 2), labels = c("Male", "Female")) else SEX,
    DEATH =if("DEATH" %in% names(.)) factor(DEATH, levels = c(0,1), labels = c("Alive", "Death")) else DEATH,
    across(
      any_of(c("HYPETEN", "CVD", "WHF", "DIG", "HOSP")),
      ~ factor(.x, levels = c(0,1), labels = c("No", "Yes"))
    )
  )

# setting factors
dig_fact <- c("ID", "TRTMT", "SEX", "HYPERTEN", "CVD", "WHF", "DIG", "HOSP", "DEATH")
for(i in dig_fact){
  DIG[, i] <- as.factor(DIG[, i])
}

#column names for facet grip
factor_cols <- names(DIG)[sapply(DIG, is.factor)]

ui <- fluidPage(
  title = "Digoxin Trial Explorer",
  #putting slider and checkboxes to sidepanel
  sidebarLayout(
    sidebarPanel(h4("Digoxin Trial Explorer"),
                 sliderInput("sampleSize", "Sample Size",
                             min = 1000, max = 6800, value = 3000,
                             step = 200),
                 br(),
                 
                 checkboxInput("smooth", "Smooth"),
                 checkboxInput("jitter", "Jitter"),
                 hr(),
                 
                 fluidRow(
                column(6, selectInput("x", "X", names(DIG))),
                column(6,selectInput("y", "Y", names(DIG)))
                 ),
                 selectInput("color", "Color",c("None", names(DIG))),
    
                 #setting facet elements
                 fluidRow(column(6,selectInput("facet_row", "Facet Row",
                         c(None=".", names(DIG[sapply(DIG, is.factor)])))),
                       column(6, selectInput("facet_col", "Facet Column",
                         c(None=".", factor_cols)))),
                 
           ),
  
    mainPanel(plotOutput("plot",
                         click = "plot1_click",
                         brush = brushOpts(id = "plot1_brush")
    ),
              hr(),
              fluidRow(
                column(width = 6,
                       h4("Points near click"),
                       verbatimTextOutput("click_info")
                ),
                column(width = 6,
                       h4("Brushed points"),
                       verbatimTextOutput("brush_info"),
                ),
              #adding table
              DTOutput("table")
    )
  )
)
)

server <- function(input, output) {
  
  # sample size based of slider
  plot.df <- reactive({
    DIG[sample(nrow(DIG), min(input$sampleSize, nrow(DIG))),]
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
        p <- p + geom_col()
  
      }
    }
    
    # aesthetic options
    if (input$color != 'None')
      p <- p + aes_string(fill=input$color)
    facets <- paste(input$facet_row, '~', input$facet_col)
    if (facets != '. ~ .')
      p <- p + facet_grid(facets)
    if (input$smooth)
      p <- p + geom_smooth()
      if (input$jitter)
      p <- p +geom_jitter()
    
    # output graph
    p
  })
  
  # interactive stuff
    output$click_info <- renderPrint({
      nearPoints(DIG, input$plot1_click, addDist = TRUE)
    })
    output$brush_info <- renderPrint({
      brushedPoints(DIG, input$plot1_brush)
    })
 
  
  #table stuff
  output$table <- renderDataTable({
    plot.df()
  })
}

shinyApp(ui = ui, server = server)

