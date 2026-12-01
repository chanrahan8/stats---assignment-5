library(labelled)
library(magrittr)
library(dplyr)
library(ggplot2)
library(DT)
library(shiny)
library(labelled)
library(plotly)
library(shinydashboard)


# read in dig dataset, selecting columns
DIG <- read.csv("DIG.csv")
DIG <- DIG %>% 
  select(ID, TRTMT, AGE, SEX, BMI, KLEVEL, CREAT, DIABP, SYSBP, HYPERTEN, CVD, WHF, DIG, HOSP, HOSPDAYS, DEATH, DEATHDAY) %>%
  #adding labels to variables
  mutate(
    ID = factor(ID),
    TRTMT = factor(TRTMT, levels = c(0, 1), labels = c("Placebo", "Treatment")),
    SEX = factor(case_when(
      is.numeric(SEX) & SEX == 1 ~ "Male",
      is.numeric(SEX) & SEX == 2 ~ "Female",
      TRUE ~ as.character(SEX)
    )),
    DEATH = factor(case_when(
      is.numeric(DEATH) & DEATH == 0 ~ "Alive",
      is.numeric(DEATH) & DEATH == 1 ~ "Death",
      TRUE ~ as.character(DEATH)
    )),
    across(
      c(HYPERTEN, CVD, WHF, DIG, HOSP),
      ~ factor(case_when(
        is.numeric(.x) & .x == 0 ~ "No",
        is.numeric(.x) & .x == 1 ~ "Yes",
        TRUE ~ as.character(.x)
      ))
    )
  )

table(DIG$TRTMT, useNA = "ifany")



# setting factors
dig_fact <- c("ID", "TRTMT", "SEX", "HYPERTEN", "CVD", "WHF", "DIG", "HOSP", "DEATH")
for(i in dig_fact){
  DIG[, i] <- as.factor(DIG[, i])
}
#variable labels
var_labels <- c("Treatment group" = "TRTMT",
                "Age" = "AGE",
                "Sex" = "SEX",
                "Body Mass Index (kg/M*M)" = "BMI",
                "Serum Potassium Level" = "KLEVEL",
                "Serum Creatine (mg/dL)" = "CREAT",
                "Diastolic BP (mmHg)" = "DIABP",
                "Systolic BP (mmHg)" = "SYSBP",
                "Hypertension History" = "HYPERTEN",
                "Cardiovascular Disease" = "CVD",
                "Worsening Heart Failure" = "WHF",
                "Digoxin Toxicity" = "DIG",
                "Any Hospitalization" = "HOSP",
                "Days spent in Hospital" = "HOSPDAYS",
                "Vital status" = "DEATH",
                "Days till last follow-up or death" = "DEATHDAY"
)

#column names for facet grip
factor_cols <- names(DIG)[sapply(DIG, is.factor)]

ui <- dashboardPage(
  dashboardHeader(title = "Digoxin Trial Explorer", 
                  titleWidth = 250),
  #putting slider and checkboxes to sidepanel
  dashboardSidebar(
      sliderInput("sampleSize", "Sample Size", 
                  min = 1000, 
                  max = 6800, 
                  value = 3000, 
                  step = 200),
      checkboxInput("smooth", "Smooth"),
      checkboxInput("jitter", "Jitter"),
      fluidRow(
                column(6, selectInput("x", "X", choices = var_labels)),
                column(6,selectInput("y", "Y", choices = var_labels)
                 ),
                 selectInput("color", "Color",choices = c("None"= "None", var_labels))),
    
                 #setting facet elements
                 fluidRow(column(6,selectInput("facet_row", "Facet Row",
                         c(None=".", names(DIG[sapply(DIG, is.factor)])))),
                       column(6, selectInput("facet_col", "Facet Column",
                         c(None=".", factor_cols)))),
      # sidebar width
      width = 250
                 
           ),
  
    dashboardBody(
      tabBox(width = 12, id = "tabs",
             tabPanel("Plot", 
                      fluidRow(box(width=12, title = "Plot", collapsible = TRUE, status = "warning", solidHeader = TRUE,
                                   plotOutput("plot",
                                              click = "plot1_click",
                                              brush = brushOpts(id = "plot1_brush")),
                                   
                                   ),column(width = 6,
                                            h4("Points near click"),
                                            verbatimTextOutput("click_info")
                                   ),
                               column(width = 6,
                                      h4("Brushed points"),
                                      verbatimTextOutput("brush_info"))
             )),
             tabPanel("Data", 
                      fluidRow(
                        box(width=12, title = "Data", collapsible = TRUE, status = "warning", solidHeader = TRUE,
                            dataTableOutput("table")) 
                      )
                      
             )
      )
))

#matching label to checkboxes
get_lbl <- function(val) {
  if (is.null(val) || length(val) == 0 || val %in% c("None", ".")) {
    return(NULL)
  }
  idx <- match(val, var_labels)
  if (is.na(idx)) {
    return(NULL)
  }
  names(var_labels)[idx]
}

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
      p <- p + aes_string(fill=input$color, colour =input$color)
    facets <- paste(input$facet_row, '~', input$facet_col)
    if (facets != '. ~ .')
      p <- p + facet_grid(facets)
    if (input$smooth)
      p <- p + geom_smooth()
      if (input$jitter)
      p <- p +geom_jitter()
    
    #axes labels
    p <- p + labs(x = get_lbl(input$x),
                  y = get_lbl(input$y),
                  fill = get_lbl(input$color)
    )
    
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

