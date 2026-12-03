
library(shiny)
source("R/data_analysis.R")

analysisUI <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    id = ns("tabs"),
    
    # Table 1
    
    tabPanel("Baseline balance",
             br(),
             fluidRow(
               column(4,
                      selectInput(ns("t1_by"), "Compare groups by",
                                  c("TRTMT", "SEX", "RACE", "FUNCTCLS", "AGEGRP", "EFGRP", "DIABETES"),
                                  selected = "TRTMT"),
                      checkboxGroupInput(ns("t1_vars"), "Variables", an_vars,
                                     selected = c("AGE", "SEX", "RACE", "EJF_PER", "BMI", "SYSBP",
                                                  "CREAT", "FUNCTCLS", "DIABETES", "PREVMI", "ACEINHIB"))
               ),
               column(8,
                      DTOutput(ns("t1_table")),
                      helpText("Continuous: mean (SD), Welch t-test / ANOVA. Categorical: n (%), chi-squared test.")
               )
             )
    ),
    
    # Survival (K meiers curve)
    
    tabPanel("Survival analysis",
             br(),
             sidebarLayout(
               sidebarPanel(width = 3,
                            selectInput(ns("km_ep"), "What event are we tracking?", names(an_endpoints), selected = names(an_endpoints)[1]),
                            selectInput(ns("km_strata"), "Compare groups",
                                        c("None" = "None", "Treatment" = "TRTMT", "Sex" = "SEX", "Race" = "RACE",
                                          "NYHA class" = "FUNCTCLS", "Age group" = "AGEGRP",
                                          "EF group" = "EFGRP", "Diabetes" = "DIABETES"),
                                        selected = "TRTMT"),
                            checkboxInput(ns("km_cum"), "Show % who have had the event so far", TRUE)
                            
                            
               ),
               mainPanel(width = 9,
                         DTOutput(ns("mort_table")),
                         plotOutput(ns("km_plot"), height = "420px"),
                         textOutput(ns("km_caption"))
                         
               )
             ),
             
          # Adverse Events
             
          tabPanel("Adverse events",
                      br(),
                      DTOutput(ns("ae_table")),
                      helpText("Patients with at least one hospitalization for each cause, by arm.","A positive risk difference with a small p-value is evidence that digoxin raises the risk.")
             )
    )
    
   
    
  )
}

dig <- read.csv("DIG.csv")
ui <- fluidPage(titlePanel("Analysis test"), analysisUI("analysis"))
server <- function(input, output, session) analysisServer("analysis", dig)
shinyApp(ui, server)