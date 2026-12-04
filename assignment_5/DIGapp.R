library(labelled)
library(magrittr)
library(dplyr)
library(ggplot2)
library(DT)
library(shiny)
library(labelled)
library(plotly)
library(shinydashboard)
library(broom)
library(stats)
library(graphics)
library(splines)
library(survival)
library(scales)

# data analysis code

an_num_vars <- c("AGE", "EJF_PER", "BMI", "CHESTX", "KLEVEL", "CREAT", "CHFDUR",
                 "HEARTRTE", "SYSBP", "DIABP", "NSYM")

an_bin_vars <- c("PREVMI", "ANGINA", "DIABETES", "HYPERTEN", "DIGUSE", "DIURETK",
                 "DIURET", "KSUPP", "ACEINHIB", "NITRATES", "HYDRAL", "VASOD")

an_cat_vars <- c("TRTMT", "SEX", "RACE", "FUNCTCLS", "CHFETIOL", "EJFMETH",
                 an_bin_vars, "AGEGRP", "EFGRP")


an_endpoints <- list(
  "All-cause death"                       = c("DEATH", "DEATHDAY"),
  "Death or HF hospitalization (primary)" = c("DWHF",  "DWHFDAYS"),
  "Cardiovascular hospitalization"        = c("CVD",   "CVDDAYS"),
  "Worsening HF hospitalization"          = c("WHF",   "WHFDAYS"),
  "Any hospitalization"                   = c("HOSP",  "HOSPDAYS")
)

an_prep <- function(d) {
  if (!is.numeric(d$TRTMT)) return(d)   
  
  d |>
    mutate(
      TRTMT    = factor(TRTMT, levels = 0:1, labels = c("Placebo", "Digoxin")),
      SEX      = factor(SEX,   levels = 1:2, labels = c("Male", "Female")),
      RACE     = factor(RACE,  levels = 1:2, labels = c("White", "Nonwhite")),
      FUNCTCLS = factor(FUNCTCLS, levels = 1:4,
                        labels = c("NYHA I", "NYHA II", "NYHA III", "NYHA IV")),
      CHFETIOL = factor(CHFETIOL),   
      EJFMETH  = factor(EJFMETH),
      
      across(all_of(an_bin_vars), ~ factor(.x, levels = 0:1, labels = c("No", "Yes"))),
      
      AGEGRP = cut(AGE, c(-Inf, 54, 64, 74, Inf),
                   labels = c("<55", "55-64", "65-74", "75+")),
      EFGRP  = cut(EJF_PER, c(-Inf, 24, 34, Inf),
                   labels = c("<25", "25-34", "35+"))
    )
}

# baseline table

make_table1 <- function(df, vars, by = "TRTMT") {
  g <- droplevels(df[[by]])
  lv <- levels(g)
  
  rows <- lapply(vars, function(v) {
    x <- df[[v]]
    if (is.numeric(x)) {
      p <- tryCatch(
        if (length(lv) == 2) t.test(x ~ g)$p.value else summary(aov(x ~ g))[[1]][["Pr(>F)"]][1],
        error = function(e) NA_real_)
      cells <- vapply(lv, function(l) {
        xx <- x[g == l]
        sprintf("%.1f (%.1f)", mean(xx, na.rm = TRUE), sd(xx, na.rm = TRUE))
      }, character(1))
      data.frame(Variable = v, Level = "mean (SD)", t(cells), p = p,
                 check.names = FALSE, row.names = NULL)
    } else {
      x <- droplevels(factor(x))
      tab <- table(x, g)
      p <- tryCatch(suppressWarnings(chisq.test(tab)$p.value), error = function(e) NA_real_)
      out <- do.call(rbind, lapply(levels(x), function(lvl) {
        cells <- vapply(lv, function(l) {
          n <- sum(x == lvl & g == l, na.rm = TRUE)
          sprintf("%d (%.1f%%)", n, 100 * n / sum(g == l & !is.na(x)))
        }, character(1))
        data.frame(Variable = v, Level = lvl, t(cells), p = NA_real_,
                   check.names = FALSE, row.names = NULL)
      }))
      out$p[1] <- p
      out
    }
  })
  res <- do.call(rbind, rows)
  names(res)[3:(2 + length(lv))] <- paste0(lv, " (n=", table(g), ")")
  res$p <- ifelse(is.na(res$p), "", ifelse(res$p < 0.001, "<0.001", sprintf("%.3f", res$p)))
  names(res)[ncol(res)] <- "p-value"
  res
}

# patients who were still alive at the end of follow-up

run_km <- function(df, endpoint, strata = "None", cumulative = FALSE) {
  ev <- endpoint[1]; tv <- endpoint[2]
  df <- df[!is.na(df[[ev]]) & !is.na(df[[tv]]), ]
  if (strata != "None") df <- df[!is.na(df[[strata]]), ]
  
  rhs <- if (strata == "None") "1" else strata
  f   <- as.formula(sprintf("Surv(%s, %s) ~ %s", tv, ev, rhs))
  sf  <- survfit(f, data = df)
  
  p <- NA_real_
  if (strata != "None" && nlevels(droplevels(factor(df[[strata]]))) > 1) {
    sd <- survdiff(f, data = df)
    p  <- 1 - pchisq(sd$chisq, length(sd$n) - 1)
  }
  
  tt <- broom::tidy(sf)
  tt$strata <- if ("strata" %in% names(tt)) sub("^[^=]+=", "", tt$strata) else "All patients"
  tt <- tt[, c("time", "estimate", "conf.low", "conf.high", "strata")]
  start <- data.frame(time = 0, estimate = 1, conf.low = 1, conf.high = 1,
                      strata = unique(tt$strata))
  tt <- bind_rows(start, tt)
  
  if (cumulative) {
    lo <- 1 - tt$conf.high; hi <- 1 - tt$conf.low
    tt$estimate <- 1 - tt$estimate; tt$conf.low <- lo; tt$conf.high <- hi
  }
  list(data = tt, p = p, n = nrow(df), events = sum(df[[ev]] == 1))
}

# mortality summary 

mortality_summary <- function(df) {
  df |>
    group_by(Group = TRTMT) |>
    summarise(
      Patients = n(),
      Deaths = sum(DEATH == 1, na.rm = TRUE),
      `Mortality (%)` = round(100 * Deaths / Patients, 1),
      `Follow-up (person-years)` = round(sum(DEATHDAY, na.rm = TRUE) / 365.25),
      `Deaths per 100 person-years` = round(100 * Deaths / (sum(DEATHDAY, na.rm = TRUE) / 365.25), 1),
      .groups = "drop")
}

an_adverse <- c("Digoxin toxicity hospitalization" = "DIG",
                "Supraventricular arrhythmia"      = "SVA",
                "Ventricular arrhythmia"           = "VENA",
                "Unstable angina"                  = "UANG",
                "Myocardial infarction"            = "MI",
                "Stroke"                           = "STRK",
                "Respiratory infection"            = "RINF",
                "Other non-cardiac"                = "OTH")

# function to find if digoxin causes more harm

run_adverse <- function(df) {
  do.call(rbind, lapply(names(an_adverse), function(nm) {
    tab <- table(df$TRTMT, factor(df[[an_adverse[[nm]]]], levels = 0:1))
    n <- rowSums(tab); e <- tab[, "1"]
    data.frame(Outcome = nm,
               Placebo = sprintf("%d (%.1f%%)", e[1], 100 * e[1] / n[1]),
               Digoxin = sprintf("%d (%.1f%%)", e[2], 100 * e[2] / n[2]),
               `Risk difference (pct. points)` = round(100 * (e[2] / n[2] - e[1] / n[1]), 2),
               `p (Fisher)` = {p <- fisher.test(tab)$p.value; ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))},
               check.names = FALSE, row.names = NULL)
  }))
}

an_vars <- c(an_num_vars, an_cat_vars)

analysisServer <- function(id, dig) {
  moduleServer(id, function(input, output, session) {
    
    raw <- if (is.reactive(dig)) dig else reactive(dig)
    d <- reactive(an_prep(raw()))
    
    # baseline table output
    
    output$t1_table <- renderDT({
      req(input$t1_vars, input$t1_by)
      vars <- setdiff(input$t1_vars, input$t1_by)
      req(length(vars) > 0)
      datatable(make_table1(d(), vars, input$t1_by),
                rownames = FALSE, options = list(pageLength = 25, dom = "tip"))
    })
    
    # Kaplan Meier function for patients aliv after follow-up
    
    km <- reactive({
      req(input$km_ep, input$km_strata)
      run_km(d(), an_endpoints[[input$km_ep]], input$km_strata, isTRUE(input$km_cum))
    })
    
    output$km_plot <- renderPlot({
      k <- km()
      p <- ggplot(k$data, aes(time / 365.25, estimate, colour = strata, fill = strata))
      if (isTRUE(input$km_ci)) p <- p + geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
                                                    alpha = 0.15, colour = NA)
      p + geom_step(linewidth = 1) +
        scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
        labs(x = "Years since randomization",
             y = if (isTRUE(input$km_cum)) "% of patients with the event so far" else "% of patients still event-free",
             title = input$km_ep, colour = NULL, fill = NULL) +
        theme_minimal(base_size = 14) + theme(legend.position = "bottom")
    })
    
    output$km_caption <- renderText({
      k <- km()
      txt <- sprintf("n = %d patients, %d events.", k$n, k$events)
      if (!is.na(k$p)) txt <- paste(txt, sprintf("Log-rank p %s.",
                                                 ifelse(k$p < 0.001, "< 0.001", sprintf("= %.3f", k$p))))
      txt
    })
    
    
    #  mortality table output
    
    output$mort_table <- renderDT({
      datatable(mortality_summary(d()), rownames = FALSE, options = list(dom = "t"))
    })
    
    # output for the adverse events function
    
    output$ae_table <- renderDT({
      datatable(run_adverse(d()), rownames = FALSE, options = list(dom = "t"))
    })
    
    
  })
}

dig <- read.csv("DIG.csv")

analysisUI <- function(id) {
  ns <- NS(id) 
  tabsetPanel(
    id = ns("tabs"),
    
    # Table 1
    
    tabPanel("Variable Comparison Table",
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
             )
    ),
    
    # Adverse Events
    
    tabPanel("Adverse events",
             br(),
             DTOutput(ns("ae_table")),
             helpText("Patients with at least one hospitalization for each cause, by arm.",
                      "A positive risk difference with a small p-value is evidence that digoxin raises the risk.")
    )
    
    
    
  )
}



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
    sidebarMenu(
      id = "tabs",
      menuItem("General Info", tabName = "overview_tab", icon = icon("info-circle"), selected = TRUE),
      menuItem("Variable Interaction Plots", tabName = "plot_tab", icon = icon("chart-bar")),
      menuItem("Filtered Data Table", tabName ="table_tab", icon = icon("table") ),
      menuItem("Survival Analysis", tabName = "analysis_tab", icon = icon("microscope"))
    ),
    hr(),
    conditionalPanel(
      condition = "input.tabs == 'plot_tab'",
      sliderInput("sampleSize", "Sample Size", 
                  min = 1000, 
                  max = 6800, 
                  value = 3000, 
                  step = 200),
      checkboxInput("smooth", "Smooth"),
      checkboxInput("jitter", "Jitter"),
      hr(),
      selectInput("x", "X", choices = var_labels),
      selectInput("y", "Y", choices = var_labels),
      selectInput("color", "Color",choices = c("None"= "None", var_labels)),
      selectInput("facet_row", "Facet Row", c("None"= "None", var_labels)),
      selectInput("facet_col", "Facet Column",c("None"= "None", var_labels)),
      
      
    ),
    conditionalPanel(
      condition = "input.tabs == 'table_tab'",
      selectInput(
        "filter_var", "Filter Variable", choices = c("None" = "None", var_labels),
        selected = "None"
      ),
      uiOutput("dynamic_filter_ui"),
      br(),
      actionButton("reset_var_filter", "Clear Variable Filter")
    ),
    
    # tab for data analysis
    conditionalPanel(
      condition = "input.tabs == 'analysis_tab'"
    ),
    
    # tab for survival curve
    conditionalPanel(
      condition = "input.tabs == 'surv_tab'",
      selectInput(
        "km_ep", "What event are we tracking?",
        choices = names(an_endpoints),
        selected = names(an_endpoints)[1]
      ),
      selectInput(
        "km_strata", "Compare groups",
        choices = c(
          "None" = "None", "Treatment" = "TRTMT", "Sex" = "SEX", "Race" = "RACE",
          "NYHA class" = "FUNCTCLS", "Age group" = "AGEGRP",
          "EF group" = "EFGRP", "Diabetes" = "DIABETES"
        ),
        selected = "TRTMT"
      ),
      checkboxInput("km_cum", "Show % who have had the event so far", TRUE),
      checkboxInput("km_ci", "Show confidence interval", TRUE)
    )
  ),
  
  dashboardBody(
    tabItems(
      tabItem(
        #adding gen info tab
        tabName = "overview_tab",
        fluidRow(
          valueBoxOutput("vbox_total_n", width = 4),
          valueBoxOutput("vbox_trtmt_pct", width = 4),
          valueBoxOutput("vbox_mean_age", width = 4)
        ),
        fluidRow(
          valueBoxOutput("vbox_female_pct", width = 4),
          valueBoxOutput("vbox_tox_pct", width = 4),
          valueBoxOutput("vbox_death_pct", width = 4)
        ),
        fluidRow(
          box(
            title = "General Information",
            width = 12,
            p("The Digoxin Trial Explorer allows to you inspect clinical and demographic variables from the DIG dataset across variable interaction plots and a filterable table."),
            tags$ul(
              tags$li(strong("1. General Information:"), " Summary statistics and an overview of the app."),
              tags$li(strong("2. Variable Interaction Plots:"), " Interactive plots that display interactions between selectable X and Y variables. Options for colour selection, jitter and smooth elements are included."),
              tags$li(strong("3. Filtered Data Table:"), "Table that allows to filter for a chosen variable from sidebar or per-column filters."),
              tags$li(strong("4. Survival Analysis"), " The analysis test compares patient characteristics (such as age, sex, blood pressure and medical history) between the placebo and digoxin groups, with p-values showing whether the groups differ. In a randomized trial, the groups should look similar. 
                      K Meiers shows the percentage of patients who have had an event (such as death or hospitalization for heart failure) as time passes. Curves can be compared between groups, and the log-rank p-value tests whether they differ. 
                      Adverse Effects table tests whether digoxin caused more harm than placebo. It compares how many patients in each group were hospitalized for possible side effects. The difference between groups shows whether any excess is larger than chance.")
              
            )
          )
        )
      ),
      tabItem(
        tabName = "plot_tab",
        fluidRow(
          box(
            title = "Variable Interaction Plot",
            width = 12,
            plotOutput(
              "plot",
              click = "plot1_click",
              brush = brushOpts(id = "plot1_brush")
            )
          )
        ),
        fluidRow(
          box(
            title = "Points near click",
            width = 6,
            verbatimTextOutput("click_info")
          ),
          box(
            title = "Brushed points",
            width = 6,
            verbatimTextOutput("brush_info")
          )
        )
      ),
      
      tabItem(
        tabName = "table_tab",
        fluidRow(
          box(
            title = "Filtered Trial Table",
            width = 12,
            DTOutput("table")
          )
        )
      ),
      
      tabItem(
        tabName = "analysis_tab",
        analysisUI("analysis")
      )
    )
  )
)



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

server <- function(input, output,session) {
  
  #general info value boxes
  output$vbox_total_n <- renderValueBox({
    valueBox(
      value = nrow(DIG),
      subtitle = "Total Participants",
      icon = icon("users"),
      color = "green"
    )
  })
  
  output$vbox_trtmt_pct <- renderValueBox({
    trt_n <- sum(DIG$TRTMT == "Treatment", na.rm = TRUE)
    trt_pct <- round(100 * trt_n / nrow(DIG), 1)
    valueBox(
      value = paste0(trt_pct, "%"),
      subtitle = "Assigned to Treatment",
      icon = icon("pills"),
      color = "yellow"
    )
  })
  
  output$vbox_female_pct <- renderValueBox({
    fem_n <- sum(DIG$SEX == "Female", na.rm = TRUE)
    fem_pct <- round(100 * fem_n / nrow(DIG), 1)
    valueBox(
      value = paste0(fem_pct, "%"),
      subtitle = "Female Participants",
      icon = icon("venus"),
      color = "purple"
    )
  })
  
  output$vbox_mean_age <- renderValueBox({
    avg_age <- round(mean(DIG$AGE, na.rm = TRUE), 1)
    valueBox(
      value = paste(avg_age, "yrs"),
      subtitle = "Mean Age",
      icon = icon("birthday-cake"),
      color = "light-blue"
    )
  })
  
  output$vbox_tox_pct <- renderValueBox({
    tox_n <- sum(DIG$DIG == "Yes", na.rm = TRUE)
    tox_pct <- round(100 * tox_n / nrow(DIG), 1)
    valueBox(
      value = paste0(tox_pct, "%"),
      subtitle = "Digoxin Toxicity",
      icon = icon("exclamation-triangle"),
      color = "orange"
    )
  })
  
  output$vbox_death_pct <- renderValueBox({
    dth_n <- sum(DIG$DEATH == "Death", na.rm = TRUE)
    dth_pct <- round(100 * dth_n / nrow(DIG), 1)
    valueBox(
      value = paste0(dth_pct, "%"),
      subtitle = "Recorded Deaths",
      icon = icon("heartbeat"),
      color = "red"
    )
  })
  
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
    row_f <- if (input$facet_row == "None") "." else input$facet_row
    col_f <- if (input$facet_col == "None") "." else input$facet_col
    if (row_f != "." || col_f != ".") {
      p <- p + facet_grid(paste(row_f, "~", col_f))
    }
    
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
  
  
  
  #filtered table
  observeEvent(input$reset_var_filter, {
    updateSelectInput(session, "filter_var", selected = "None")
  })
  #filter based on data class
  output$dynamic_filter_ui <- renderUI({
    req(input$filter_var)
    if (input$filter_var == "None") {
      return(NULL)
    }
    
    col_vec <- DIG[[input$filter_var]]
    lbl <- get_lbl(input$filter_var)
    
    if (is.factor(col_vec)) {
      lvls <- levels(col_vec)
      selectInput(
        inputId = "dyn_cat_filter",
        label = paste("Filter", lbl),
        choices = lvls,
        selected = lvls,
        multiple = TRUE
      )
    } else {
      rng_min <- floor(min(col_vec, na.rm = TRUE))
      rng_max <- ceiling(max(col_vec, na.rm = TRUE))
      sliderInput(
        inputId = "dyn_num_filter",
        label = paste("Filter", lbl, "Range"),
        min = rng_min,
        max = rng_max,
        value = c(rng_min, rng_max)
      )
    }
  })
  
  #variable filter
  table.df <- reactive({
    df_sub <- plot.df()
    v <- input$filter_var
    
    if (is.null(v) || v == "None") {
      return(df_sub)
    }
    
    col_vec <- df_sub[[v]]
    
    if (is.factor(col_vec)) {
      if (!is.null(input$dyn_cat_filter) && length(input$dyn_cat_filter) > 0) {
        df_sub <- df_sub[col_vec %in% input$dyn_cat_filter, , drop = FALSE]
      }
    } else if (is.numeric(col_vec) && !is.null(input$dyn_num_filter)) {
      keep <- is.na(col_vec) | (col_vec >= input$dyn_num_filter[1] & col_vec <= input$dyn_num_filter[2])
      df_sub <- df_sub[keep, , drop = FALSE]
    }
    
    df_sub
  })
  #tabel output
  output$table <- renderDT({
    datatable(
      table.df(),
      filter = "top",
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })
  
  surv_data <- reactive(an_prep(dig))
  
  km_fit <- reactive({
    req(input$km_ep, input$km_strata)
    run_km(
      surv_data(),
      an_endpoints[[input$km_ep]],
      input$km_strata,
      isTRUE(input$km_cum)
    )
  })
  
  output$km_plot <- renderPlot({
    req(km_fit())
    k <- km_fit()
    p <- ggplot(k$data, aes(time / 365.25, estimate, colour = strata, fill = strata))
    if (isTRUE(input$km_ci)) {
      p <- p + geom_ribbon(
        aes(ymin = conf.low, ymax = conf.high),
        alpha = 0.15, colour = NA
      )
    }
    p +
      geom_step(linewidth = 1) +
      scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
      labs(
        x = "Years since randomization",
        y = if (isTRUE(input$km_cum)) "% of patients with the event so far" else "% of patients still event-free",
        title = input$km_ep, colour = NULL, fill = NULL
      ) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom")
  })
  
  output$km_caption <- renderText({
    k <- km_fit()
    txt <- sprintf("n = %d patients, %d events.", k$n, k$events)
    if (!is.na(k$p)) {
      txt <- paste(
        txt,
        sprintf("Log-rank p %s.", ifelse(k$p < 0.001, "< 0.001", sprintf("= %.3f", k$p)))
      )
    }
    txt
  })
  
  output$mort_table <- renderDT({
    datatable(mortality_summary(surv_data()), rownames = FALSE, options = list(dom = "t"))
  })
  
  analysisServer("analysis", dig)
  
}


shinyApp(ui = ui, server = server)
