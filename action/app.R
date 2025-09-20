# app.R - ACO Procurement Helper (UNISFA GHANMED-4)
# Upload CURRENT_STOCK_TAKE.csv and ACO_RECOMMENDATIONS.csv to generate:
#  - PROCUREMENT_ORDER_LIST.csv
#  - PROCUREMENT_ORDER_LIST_BUDGETED.csv
# (NEW) Upload ACO_SENSITIVITY_SUMMARY.csv to get scenario advice + plot

suppressPackageStartupMessages({
  library(shiny)
  library(data.table)
  library(dplyr)
  library(lubridate)
  library(DT)
  library(ggplot2)
  library(ggrepel)
  library(scales)
  library(viridis)
})

options(shiny.maxRequestSize = 50 * 1024^2)  # allow larger CSVs if needed
LEAD_TIME_DAYS <- 210

safe_parse_date <- function(x) {
  x2 <- gsub("[.]", "-", gsub("/", "-", as.character(x)))
  x2 <- trimws(x2)
  idx1 <- grepl("^[A-Za-z]{3,9}[- ]\\d{2,4}$", x2)
  idx2 <- grepl("^\\d{4}[- ]\\d{1,2}$", x2)
  x2[idx1] <- paste0("01-", x2[idx1])
  x2[idx2] <- paste0(x2[idx2], "-01")

  y <- suppressWarnings(as.Date(x2, tryFormats = c(
    "%Y-%m-%d","%d-%m-%Y","%m-%d-%Y",
    "%d-%b-%Y","%b-%d-%Y",
    "%Y/%m/%d","%d/%m/%Y","%m/%d/%Y",
    "%Y%m%d","%d%m%Y","%m%d%Y"
  )))

  suppressWarnings({
    num <- suppressWarnings(as.numeric(x))
    idx <- !is.na(num) & num > 20000 & num < 60000
    if (any(idx)) y[idx] <- as.Date(num[idx], origin = "1899-12-30")
  })
  y
}

make_order_table <- function(reco_dt, stock_dt) {
  today <- Sys.Date()
  ord <- reco_dt %>%
    left_join(stock_dt, by = "Medication_ID") %>%
    mutate(
      On_Hand = coalesce(On_Hand, 0),
      Reorder_Flag = On_Hand <= R_rec,
      DaysToExp = as.numeric(Expiry_Date - today),
      daily_mu  = pmax(1e-8, monthly_mean/30),
      Cap_Expiry = ifelse(!is.na(DaysToExp) & DaysToExp > 0,
                          ceiling(daily_mu * DaysToExp), Q_rec),
      Qty_Proposed = pmax(0, pmin(Q_rec, Cap_Expiry)),
      LineCost = Qty_Proposed * Unit_Price_GHc
    ) %>%
    arrange(factor(ABC_Category, levels = c("A","B","C")),
            desc(VEN_Category == "Vital"), Medication_Name) %>%
    select(Medication_ID, Medication_Name, Unit, ABC_Category, VEN_Category,
           On_Hand, R_rec, Q_rec, Qty_Proposed, Unit_Price_GHc, LineCost)
  ord
}

make_budgeted <- function(order_dt, budget_ghs) {
  if (nrow(order_dt) == 0) return(order_dt)
  x <- order_dt %>% mutate(CumSpend = cumsum(LineCost))
  x %>% mutate(Approved_Qty = ifelse(CumSpend <= budget_ghs, Qty_Proposed, 0))
}

# ---- UI ----
ui <- fluidPage(
  titlePanel("ACO Procurement & Scenario Advisor - UNISFA GHANMED-4"),
  sidebarLayout(
    sidebarPanel(
      width = 4,
      h4("1) Inputs"),
      helpText("Upload ACO outputs & current stock below."),
      fileInput("reco", "ACO_RECOMMENDATIONS.csv", accept = ".csv"),
      fileInput("stock", "CURRENT_STOCK_TAKE.csv", accept = ".csv"),
      downloadButton("dl_template", "Download STOCK template"),
      hr(),
      h4("2) Budget"),
      numericInput("budget", "Monthly Budget (GHS)", value = 500000, min = 0, step = 1000),
      hr(),
      h4("3) Sensitivity file (optional)"),
      fileInput("sens", "ACO_SENSITIVITY_SUMMARY.csv", accept = ".csv"),
      radioButtons("advice_goal", "Advisory goal:",
                   choices = c("Balance (Pareto-ish)" = "balance",
                               "Maximize Service Level" = "service",
                               "Minimize Expiry Value" = "waste",
                               "Minimize Total Spend"  = "budget"),
                   selected = "balance"),
      actionButton("run", "Generate Order Lists")
    ),
    mainPanel(
      width = 8,
      tabsetPanel(
        tabPanel("Overview",
                 br(),
                 p("This tool merges your ACO recommendations with a current stock snapshot to produce ",
                   strong("PROCUREMENT_ORDER_LIST.csv"), " and a budget-shaped ",
                   strong("PROCUREMENT_ORDER_LIST_BUDGETED.csv"), ". It can also advise which ",
                   em("scenario weighting"), " is best based on your sensitivity results."),
                 tags$ul(
                   tags$li("Priority: ABC-A/B first; Vital items emphasized."),
                   tags$li("Expiry-aware capping: caps order size based on remaining shelf-life."),
                   tags$li("Budget shaping: greedily fills lines in priority order until budget is reached.")
                 ),
                 verbatimTextOutput("kpis")
        ),
        tabPanel("Proposed Order",
                 DTOutput("tbl_order"),
                 br(),
                 downloadButton("dl_order", "Download PROCUREMENT_ORDER_LIST.csv")
        ),
        tabPanel("Budgeted Order",
                 DTOutput("tbl_budgeted"),
                 br(),
                 downloadButton("dl_budgeted", "Download PROCUREMENT_ORDER_LIST_BUDGETED.csv")
        ),
        tabPanel("Scenario Advisor",
                 br(),
                 p("Upload ", code("ACO_SENSITIVITY_SUMMARY.csv"), " to get advice on which scenario fits your goal."),
                 uiOutput("advice_text"),
                 br(),
                 plotOutput("sens_plot", height = "420px"),
                 DTOutput("sens_table")
        )
      )
    )
  )
)

# ---- Server ----
server <- function(input, output, session) {
  output$dl_template <- downloadHandler(
    filename = function() "CURRENT_STOCK_TAKE_TEMPLATE.csv",
    content = function(file) {
      tmp <- data.table(
        Medication_ID = character(),
        On_Hand = numeric(),
        Expiry_Date = as.character()
      )
      fwrite(tmp, file)
    }
  )

  reco_dt <- reactive({
    req(input$reco)
    fread(input$reco$datapath)
  })

  stock_dt <- reactive({
    req(input$stock)
    dt <- fread(input$stock$datapath)
    if (!"Medication_ID" %in% names(dt)) stop("CURRENT_STOCK_TAKE is missing 'Medication_ID'.")
    if (!"On_Hand" %in% names(dt)) dt$On_Hand <- 0
    if ("Expiry_Date" %in% names(dt)) {
      dt$Expiry_Date <- safe_parse_date(dt$Expiry_Date)
    } else {
      dt$Expiry_Date <- as.Date(NA)
    }
    dt[, .(Medication_ID, On_Hand, Expiry_Date)]
  })

  ord_tbl <- eventReactive(input$run, {
    r <- reco_dt()
    s <- stock_dt()
    needed <- c("Medication_ID","Medication_Name","Unit","ABC_Category","VEN_Category",
                "Unit_Price_GHc","monthly_mean","monthly_std","R_base","Q_base","R_rec","Q_rec")
    miss <- setdiff(needed, names(r))
    if (length(miss) > 0) {
      stop(paste0("ACO_RECOMMENDATIONS.csv is missing required columns: ",
                  paste(miss, collapse=", ")))
    }
    make_order_table(r, s)
  }, ignoreInit = TRUE)

  budgeted_tbl <- eventReactive(input$run, {
    make_budgeted(ord_tbl(), input$budget)
  }, ignoreInit = TRUE)

  output$tbl_order <- renderDT({
    req(ord_tbl())
    datatable(ord_tbl(), options = list(pageLength = 15, scrollX = TRUE))
  })

  output$tbl_budgeted <- renderDT({
    req(budgeted_tbl())
    datatable(budgeted_tbl(), options = list(pageLength = 15, scrollX = TRUE))
  })

  output$dl_order <- downloadHandler(
    filename = function() "PROCUREMENT_ORDER_LIST.csv",
    content = function(file) {
      req(ord_tbl())
      fwrite(ord_tbl(), file)
    }
  )

  output$dl_budgeted <- downloadHandler(
    filename = function() "PROCUREMENT_ORDER_LIST_BUDGETED.csv",
    content = function(file) {
      req(budgeted_tbl())
      fwrite(budgeted_tbl(), file)
    }
  )

  output$kpis <- renderPrint({
    req(ord_tbl())
    df <- ord_tbl()
    total_lines <- nrow(df)
    total_cost <- sum(df$LineCost, na.rm = TRUE)
    vital_n <- sum(df$VEN_Category == "Vital", na.rm = TRUE)
    cat(paste0("Lines: ", total_lines,
               "\nVital lines: ", vital_n,
               "\nEstimated spend (no budget): ", scales::comma(round(total_cost, 2)), " GHS"))
  })

  # --------- Scenario Advisor ---------
  sens_dt <- reactive({
    req(input$sens)
    s <- fread(input$sens$datapath)
    # Coerce numerics
    for (cc in c("Stockout_Rate","Expiry_Value","Holding_Cost","Purchasing_Cost","Obj_Value")) {
      if (cc %in% names(s)) s[[cc]] <- suppressWarnings(as.numeric(s[[cc]]))
    }
    s
  })

  # Advisory text based on goal
  output$advice_text <- renderUI({
    req(sens_dt())
    s <- sens_dt()

    # Prepare KPIs
    s <- s %>%
      mutate(Service_Level = (1 - Stockout_Rate) * 100)

    # Normalize for balanced score (0=best after reversing costs)
    norm01 <- function(x) {
      mn <- min(x, na.rm=TRUE); mx <- max(x, na.rm=TRUE)
      rng <- mx - mn; if (rng <= 0 || !is.finite(rng)) return(rep(0.5, length(x)))
      (x - mn) / rng
    }

    # Build a simple score per goal
    goal <- input$advice_goal
    rec_row <- NULL

    if (goal == "service") {
      rec_row <- s %>% arrange(desc(Service_Level)) %>% slice(1)
      msg <- paste0("Recommended: ", rec_row$Scenario, " — highest service level (",
                    sprintf("%.2f", rec_row$Service_Level), "%)")
    } else if (goal == "waste") {
      rec_row <- s %>% arrange(Expiry_Value) %>% slice(1)
      msg <- paste0("Recommended: ", rec_row$Scenario, " — lowest expiry value (GHS ",
                    scales::comma(round(rec_row$Expiry_Value, 0)), ")")
    } else if (goal == "budget") {
      # consider total spend as Purchasing + Holding
      s <- s %>% mutate(Total_Spend = coalesce(Purchasing_Cost, 0) + coalesce(Holding_Cost, 0))
      rec_row <- s %>% arrange(Total_Spend) %>% slice(1)
      msg <- paste0("Recommended: ", rec_row$Scenario, " — lowest total spend (GHS ",
                    scales::comma(round(rec_row$Total_Spend, 0)), ")")
    } else {
      # balance: equal-weighted normalized score (service high is good; costs low are good)
      s <- s %>%
        mutate(
          z_service = 1 - norm01(Service_Level),  # reverse so 0=best
          z_expiry  = norm01(Expiry_Value),
          z_hold    = if ("Holding_Cost" %in% names(s)) norm01(Holding_Cost) else 0,
          z_buy     = if ("Purchasing_Cost" %in% names(s)) norm01(Purchasing_Cost) else 0,
          Score     = (z_service + z_expiry + z_hold + z_buy) / 4
        )
      rec_row <- s %>% arrange(Score) %>% slice(1)
      msg <- paste0("Recommended (balanced): ", rec_row$Scenario, " — best overall trade-off.")
    }

    # Return styled HTML
    div(
      h4("Advisor Recommendation"),
      tags$ul(
        tags$li(HTML(msg)),
        tags$li(HTML(paste0("Service Level: <b>", sprintf("%.2f", rec_row$Service_Level),
                            "%</b>; Expiry Value: <b>GHS ", scales::comma(round(rec_row$Expiry_Value, 0)),
                            "</b>"))),
        if ("Holding_Cost" %in% names(s)) tags$li(HTML(paste0("Holding Cost: <b>GHS ",
                             scales::comma(round(rec_row$Holding_Cost, 0)), "</b>"))) else NULL,
        if ("Purchasing_Cost" %in% names(s)) tags$li(HTML(paste0("Purchasing Cost: <b>GHS ",
                             scales::comma(round(rec_row$Purchasing_Cost, 0)), "</b>"))) else NULL
      )
    )
  })

  # Plot sensitivity
  output$sens_plot <- renderPlot({
    req(sens_dt())
    s <- sens_dt() %>%
      mutate(Service_Level = (1 - Stockout_Rate) * 100)

    ggplot(s, aes(x = Service_Level, y = Expiry_Value, color = Scenario)) +
      geom_point(size = 5, alpha = 0.95) +
      geom_text_repel(aes(label = Scenario), size = 4, fontface = "bold",
                      box.padding = 0.4, max.overlaps = Inf, show.legend = FALSE) +
      scale_color_viridis_d(option = "C", begin = 0.1, end = 0.9) +
      scale_x_continuous(labels = function(x) sprintf("%.1f%%", x), limits = c(90, 100)) +
      scale_y_continuous(labels = comma) +
      labs(
        title = "Service Level vs. Expiry Value by Scenario",
        subtitle = "Each point comes from a distinct weight-aware policy (Option A)",
        x = "Service Level (%)",
        y = "Expiry Value (GHS)",
        color = "Scenario"
      ) +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(face = "bold", size = 16),
            legend.position = "bottom")
  }, res = 120)

  # Table of sensitivity (pretty)
  output$sens_table <- renderDT({
    req(sens_dt())
    s <- sens_dt() %>%
      mutate(Service_Level = (1 - Stockout_Rate) * 100) %>%
      mutate(across(c(Expiry_Value,Holding_Cost,Purchasing_Cost), ~round(., 2)),
             Stockout_Rate = round(Stockout_Rate*100, 2))
    datatable(s, options = list(pageLength = 10, scrollX = TRUE))
  })
}

shinyApp(ui, server)
