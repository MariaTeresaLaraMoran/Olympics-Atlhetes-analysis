# =============================================================================
# 05b_survival_app.R: small Shiny app to explore the Kaplan-Meier curves and
# export slide-ready PNGs once the slide template is ready (e.g. a different
# size, grouping or time range).
#
# Run 05_survival_analysis.R first (it saves outputs/survival/km_data.rds), then:
#   shiny::runApp("R/05b_survival_app.R")
# =============================================================================
library(shiny)
library(dplyr)
source(file.path("R", "05_survival_functions.R"))

km_data <- readRDS(file.path("outputs", "survival", "km_data.rds"))

group_choices <- c("None (all athletes)" = "none",
                   "Debut medal"         = "debut_medal",
                   "Sex"                 = "sex",
                   "Debut season"        = "debut_season",
                   "Debut era"           = "debut_era")

ui <- fluidPage(
  titlePanel("Olympic career length: Kaplan-Meier explorer"),
  sidebarLayout(
    sidebarPanel(
      selectInput("group", "Compare by", group_choices, selected = "debut_medal"),
      selectInput("sex", "Athletes", c("Women and men" = "all", "Women" = "F", "Men" = "M")),
      selectInput("sport", "Debut sport", c("All sports", sort(levels(km_data$debut_sport)))),
      sliderInput("x_max", "Years shown", min = 8, max = 40, value = 28, step = 4),
      checkboxInput("ci", "Show 95% confidence band", TRUE),
      checkboxInput("risk", "Show numbers at risk", TRUE),
      textInput("title", "Title", "Olympic career length"),
      hr(),
      numericInput("w", "PNG width (inches)", 10, min = 4, max = 20),
      numericInput("h", "PNG height (inches)", 5.625, min = 3, max = 12),
      downloadButton("download", "Download PNG")
    ),
    mainPanel(
      plotOutput("km", height = "560px"),
      tableOutput("medians")
    )
  )
)

server <- function(input, output, session) {

  # Filtered data
  dat <- reactive({
    d <- km_data
    if (input$sex != "all") d <- filter(d, sex == input$sex)
    if (input$sport != "All sports") d <- filter(d, debut_sport == input$sport)
    if (input$group == "sex") d$sex <- factor(ifelse(d$sex == "F", "Women", "Men"),
                                              levels = c("Women", "Men"))
    d
  })

  fit <- reactive({
    f <- if (input$group == "none") Surv(time, status) ~ 1 else
      as.formula(paste("Surv(time, status) ~", input$group))
    survfit(f, data = dat())
  })

  make_plot <- reactive({
    sub <- paste0(scales::comma(nrow(dat())), " athletes",
                  if (input$sport != "All sports") paste0(", ", input$sport) else "",
                  if (input$sex == "F") ", women" else if (input$sex == "M") ", men" else "")
    cols <- if (input$group == "debut_medal") pal_3[c(1, 3, 2)] else pal_3
    plot_km(fit(), title = input$title, subtitle = sub, x_max = input$x_max,
            show_ci = input$ci, risk_table = input$risk, colors = cols)
  })

  output$km <- renderPlot(make_plot(), res = 96)

  output$medians <- renderTable({
    tab <- summary(fit())$table
    if (is.null(dim(tab))) tab <- t(tab)
    s4 <- summary(fit(), times = c(4, 8), extend = TRUE)
    data.frame(Group = if (nrow(tab) == 1) "All" else sub(".*=", "", rownames(tab)),
               Athletes = tab[, "n.max"], Exits = tab[, "events"],
               `S(4)` = s4$surv[s4$time == 4], `S(8)` = s4$surv[s4$time == 8],
               check.names = FALSE)
  }, digits = 3)

  output$download <- downloadHandler(
    filename = function() paste0("km_", input$group, ".png"),
    content = function(file) {
      ggsave(file, make_plot(), width = input$w, height = input$h, dpi = 200, bg = "white")
    }
  )
}

shinyApp(ui, server)
