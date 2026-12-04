
library(shiny); 
library(dplyr); 
library(ggplot2); 
library(survival)
library(broom); 
library(DT)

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