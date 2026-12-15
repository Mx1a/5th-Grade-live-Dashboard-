library(shiny)
library(tidyverse)
library(DT)
library(shinythemes)
library(bslib)
# ---- Data ----
scores <- read_csv("diagnostic_scores.csv")

points <- c(facts_A = 40, mult_B = 4, division_C = 3,
            fractions_D = 5, order_ops_E = 2)

skill_labels <- c("Facts (A)" = "facts_A",
                  "Multiplication (B)" = "mult_B",
                  "Long division (C)" = "division_C",
                  "Fractions (D)" = "fractions_D",
                  "Order of operations (E)" = "order_ops_E")

# Same group rule as the Excel Settings sheet
scores <- scores |>
  mutate(missed_bc = (4 - mult_B) + (3 - division_C),
         group = case_when(facts_A < 32     ~ "Facts",
                           missed_bc >= 5   ~ "Most support",
                           missed_bc >= 2   ~ "Steps",
                           TRUE             ~ "Ready"))

scores_long <- scores |>
  pivot_longer(facts_A:order_ops_E, names_to = "part", values_to = "score") |>
  mutate(possible = points[part],
         percent  = score / possible)

# ---- UI ----
ui <- fluidPage(
  theme = bs_theme(version = 5, primary = "#0B7A75"),
  titlePanel("5th Grade Diagnostic Dashboard"),
  sidebarLayout(
    sidebarPanel(
      checkboxGroupInput("group", "Group",
                         choices = c("Most support", "Steps", "Ready"),
                         selected = c("Most support", "Steps", "Ready")),
      checkboxGroupInput("skill", "Skills",
                         choices = skill_labels,
                         selected = skill_labels),
      textOutput("n_students")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("About",
                 h3("About this dashboard"),
                 p("This app shows results from the Grade 5 Monday Diagnostic,",
                   "given on December 14, 2026 to 17 students."),
                 tags$ul(
                   tags$li("Part A: multiplication facts (40 points)"),
                   tags$li("Part B: multi-digit multiplication (4 points)"),
                   tags$li("Part C: long division (3 points)"),
                   tags$li("Part D: fractions (5 points)"),
                   tags$li("Part E: order of operations (2 points)")
                 ),
                 p("Students are shown as S01, S02, ... to protect their privacy."),
                 p("Use the sidebar to choose which groups and skills to show.")
        ),
        tabPanel("Data Download",
                 downloadButton("download_data", "Download CSV"),
                 br(), br(),
                 DTOutput("data_table")
        ),
        tabPanel("Class Overview", p("Coming in Step 4")),
        tabPanel("Student Explorer", p("Coming in Step 5"))
      )
    )
  )
)

# ---- Server ----
server <- function(input, output, session) {
  
  # Students in the checked groups, with only the checked skills
  filtered <- reactive({
    scores |>
      filter(group %in% input$group) |>
      select(student, group, all_of(input$skill))
  })
  
  output$n_students <- renderText({
    paste("Students shown:", nrow(filtered()))
  })
  
  output$data_table <- renderDT({
    datatable(filtered(), rownames = FALSE,
              options = list(pageLength = 20))
  })
  
  output$download_data <- downloadHandler(
    filename = function() paste0("diagnostic_scores_", Sys.Date(), ".csv"),
    content  = function(file) write_csv(filtered(), file)
  )
}

shinyApp(ui, server)