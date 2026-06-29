# Chronic Absenteeism
# California Department of Education

library(shiny)
library(tidyverse)
library(DT)
library(plotly)
library(nanoparquet)
library(pins)
library(glue)
library(bslib)

# Setup Data -----------------------------------
board <- board_folder("data/pins", versioned = FALSE)

# Read the pre-processed pin
ca_absent <- pin_read(board, "ca_attendance_app")

student_groups <- unique(ca_absent$student_group)
counties <- sort(unique(na.omit(ca_absent$county_name)))

# Plotting Helper Function ---------------------
generate_absent_plot <- function(df, title_text, color_legend_title) {
  p <- df |>
    ggplot(aes(x = reporting_year, y = chronic_absenteeism_rate / 100, color = demographic_name)) +
    geom_line(linewidth = 2) +
    suppressWarnings(
      geom_point(aes(
        text = glue(
          "{demographic_name}\n",
          "Chronic Absent Count: {chronic_absenteeism_count}\n",
          "Chronic Absent Rate: {chronic_absenteeism_rate}%\n",
          "Change: {round(absent_rate_diff, 1)}%"
        )
      ), size = 3)
    ) +
    scale_x_continuous(
      breaks = 2017:2025,
      labels = c("2016-17", "2017-18", "2018-19", "2019-20*", "2020-21", "2021-22", "2022-23", "2023-24", "2024-25")
    ) +
    scale_y_continuous(labels = scales::label_percent()) +
    scale_color_brewer(palette = "Set3") +
    labs(
      x = "Year",
      y = "Chronic Absenteeism Rate",
      title = title_text,
      color = color_legend_title,
      caption = "*Absenteeism data was not collected for the 2019-2020 school year."
    ) +
    theme(
      plot.title.position = 'plot',
      plot.title = element_text(hjust = 0.5, size = 16),
      axis.text = element_text(size = 12),
      axis.title = element_text(size = 14),
      legend.title = element_text(size = 14),
      legend.text = element_text(size = 12)
    )

  ggplotly(p, height = 600, tooltip = "text") |>
    layout(
      margin = list(b = 80, t = 50),
      annotations = list(
        x = 1.1, y = -0.15,
        text = "Source: CA Department of Education\n*Data for 2019-2020 not reported due to COVID-19 pandemic.",
        showarrow = FALSE, xref = 'paper', yref = 'paper',
        xanchor = 'right', yanchor = 'auto',
        font = list(size = 13, color = "darkgrey")
      )
    )
}

# Define UI ------------------------------------
ui <- page_navbar(
  id = "nav_tabs",
  title = "Chronic Absenteeism",
  theme = bs_theme(bootswatch = "flatly"),
  fillable = FALSE, # <-- THIS PREVENTS THE OVERLAP
  
  # --- GLOBAL SIDEBAR ---
  sidebar = sidebar(
    tags$img(src = "SCOE_Logo.jpg", style = "max-width: 100%; height: auto; margin-bottom: 20px;"),
    h5("Internal use only.", style = "text-align: center; color: gray; margin-bottom: 20px;"),
    selectInput("county", "Select County", choices = counties, selected = "Solano"),
    conditionalPanel("input.nav_tabs == 'Districts'", selectInput("district", "Select District", choices = NULL)),
    conditionalPanel("input.nav_tabs == 'Schools'", selectInput("school_district", "Select District", choices = NULL), selectInput("school", "Select School", choices = NULL)),
    conditionalPanel("input.nav_tabs == 'Charters'", selectInput("charter", "Select School", choices = NULL)),
    selectInput("student_group", "Select Student Group", choices = student_groups, selected = "Race/Ethnicity"),
    br(), 
    a(href = "https://connect.posit.cloud/solanocoe/content/019bc3fb-1ad6-e92a-8655-3c8646d195d9", "CA Dashboard Overview", target = "_blank")
  ),

  # --- MAIN PANELS (TABS) ---
  nav_panel(title = "County Level", value = "County Level",
    card(plotlyOutput("absent_groups_plot", height = "600px"))
  ),

  nav_panel(title = "Districts", value = "Districts",
    uiOutput("district_title"),
    uiOutput("district_numbers"),
    card(
      plotlyOutput("district_groups_plot", height = "600px")
    ),
    card(
      card_header("Student Reporting Categories with Notable Levels of Absenteeism"),
      DT::dataTableOutput("district_concerns_table")
    )
  ),

  nav_panel(title = "Schools", value = "Schools",
    uiOutput("school_title"),
    uiOutput("school_numbers"),
    card(
      plotlyOutput("school_groups_plot", height = "600px")
    ),
    card(
      card_header("Student Reporting Categories with Notable Levels of Absenteeism"),
      DT::dataTableOutput("school_concerns_table")
    )
  ),

  nav_panel(title = "Charters", value = "Charters",
    uiOutput("charter_title"),
    uiOutput("charter_numbers"),
    card(
      plotlyOutput("charter_groups_plot", height = "600px")
    ),
    card(
      card_header("Student Reporting Categories with Notable Levels of Absenteeism"),
      DT::dataTableOutput("charter_concerns_table")
    )
  )
)

# Define Server --------------------------------
server <- function(input, output, session) {

  dt_options <- list(dom = 't', pageLength = 15)
  dt_colnames <- c("District", "School", "Student Group", "Demographic Name", "Absent Count", "Absent Rate", "YOY Change", "Color")
  concern_colors <- c("1", "2", "Red", "Orange", "red", "orange")

  # --- County ---
  output$absent_groups_plot <- renderPlotly({
    req(input$county)
    ca_absent |>
      filter(
        county_name == input$county,
        student_group == input$student_group,
        charter_school == "All", 
        aggregate_level == "C",
        dass == "All" | is.na(dass)
      ) |>
      generate_absent_plot(
        title_text = glue("Chronic Absenteeism Rate in {input$county} County by\n{input$student_group}"),
        color_legend_title = glue("{input$student_group}\nDemographic Name")
      )
  })

  # --- Districts ---
  observeEvent(input$county, {
    opts <- ca_absent |> 
      filter(county_name == input$county, aggregate_level == "D", charter_school == "No") |> 
      pull(district_name) |> na.omit() |> unique() |> sort()
    updateSelectInput(session, "district", choices = opts, selected = opts[1])
  })

  selected_district <- reactive({
    req(input$county, input$district)
    ca_absent |>
      filter(
        county_name == input$county,
        district_name == input$district,
        charter_school == "No",
        aggregate_level == "D",
        dass == "All" | is.na(dass)
      )
  })

  dist_summary <- reactive({
    selected_district() |>
      filter(reporting_category == "TA", reporting_year == max(reporting_year, na.rm = TRUE)) |>
      slice(1)
  })

  output$district_title <- renderUI({
    req(nrow(dist_summary()) > 0)
    HTML(glue("<div><h2>Chronic Absenteeism in {input$district}</h2></div>"))
  })

  output$district_numbers <- renderUI({
    req(nrow(dist_summary()) > 0)
    d <- dist_summary()
    dir_text <- if (isTRUE(d$absent_rate_diff > 0)) "an increase" else "a decrease"
    HTML(glue(
      "<hr><div><h5>Summary</h5>
       <p>In the {d$academic_year} school year, {input$district} had <b>{d$chronic_absenteeism_count}</b> students chronically absent. 
       This represents a chronic absenteeism rate of <b>{d$chronic_absenteeism_rate}%</b>. 
       This is <b>{dir_text}</b> of <b>{abs(round(d$absent_rate_diff, 1))}%</b> from the previous year.</p></div><hr>"
    ))
  })

  output$district_groups_plot <- renderPlotly({
    req(nrow(selected_district()) > 0)
    selected_district() |>
      filter(student_group == input$student_group) |>
      generate_absent_plot(
        title_text = glue("Chronic Absenteeism Rate in\n{input$district} by {input$student_group}"),
        color_legend_title = glue("{input$student_group}\nDemographic Name")
      )
  })

  # Update for District Concerns Table
  output$district_concerns_table <- DT::renderDataTable({
    selected_district() |>
      filter(reporting_year == max(reporting_year, na.rm = TRUE), as.character(dash_color) %in% concern_colors) |>
      select(district_name, school_name, student_group, demographic_name, chronic_absenteeism_count, chronic_absenteeism_rate, absent_rate_diff, dash_color)
  }, rownames = FALSE, colnames = dt_colnames, options = dt_options)

  # --- Schools ---
  observeEvent(input$county, {
    opts <- ca_absent |> 
      filter(county_name == input$county, aggregate_level == "S", charter_school == "No") |> 
      pull(district_name) |> na.omit() |> unique() |> sort()
    updateSelectInput(session, "school_district", choices = opts, selected = opts[1])
  })

  observeEvent(c(input$county, input$school_district), {
    req(input$school_district)
    opts <- ca_absent |> 
      filter(county_name == input$county, district_name == input$school_district, aggregate_level == "S", charter_school == "No") |> 
      pull(school_name) |> na.omit() |> unique() |> sort()
    updateSelectInput(session, "school", choices = opts, selected = opts[1])
  })

  selected_school <- reactive({
    req(input$county, input$school_district, input$school)
    ca_absent |>
      filter(
        county_name == input$county,
        district_name == input$school_district,
        school_name == input$school, 
        charter_school == "No", 
        aggregate_level == "S"
      )
  })

  sch_summary <- reactive({
    req(nrow(selected_school()) > 0)
    selected_school() |>
      filter(reporting_category == "TA", reporting_year == max(reporting_year, na.rm = TRUE)) |>
      slice(1)
  })

  output$school_title <- renderUI({
    req(nrow(sch_summary()) > 0)
    HTML(glue("<div><h2>Chronic Absenteeism in {input$school}</h2></div>"))
  })

  output$school_numbers <- renderUI({
    req(nrow(sch_summary()) > 0)
    d <- sch_summary()
    dir_text <- if (isTRUE(d$absent_rate_diff > 0)) "an increase" else "a decrease"
    HTML(glue(
      "<hr><div><h5>Summary</h5>
       <p>In the {d$academic_year} school year, {input$school} had <b>{d$chronic_absenteeism_count}</b> students chronically absent. 
       This represents a chronic absenteeism rate of <b>{d$chronic_absenteeism_rate}%</b>. 
       This is <b>{dir_text}</b> of <b>{abs(round(d$absent_rate_diff, 1))}%</b> from the previous year.</p></div><hr>"
    ))
  })

  output$school_groups_plot <- renderPlotly({
    req(nrow(selected_school()) > 0)
    selected_school() |>
      filter(student_group == input$student_group) |>
      generate_absent_plot(
        title_text = glue("Chronic Absenteeism Rate in\n{input$school} by {input$student_group}"),
        color_legend_title = glue("{input$student_group}\nDemographic Name")
      )
  })

  # Update for School Concerns Table
  output$school_concerns_table <- DT::renderDataTable({
    req(nrow(selected_school()) > 0)
    selected_school() |>
      filter(reporting_year == max(reporting_year, na.rm = TRUE), as.character(dash_color) %in% concern_colors) |>
      select(district_name, school_name, student_group, demographic_name, chronic_absenteeism_count, chronic_absenteeism_rate, absent_rate_diff, dash_color)
  }, rownames = FALSE, colnames = dt_colnames, options = dt_options)

  # --- Charters ---
  observeEvent(input$county, {
    opts <- ca_absent |> 
      filter(county_name == input$county, aggregate_level == "S", charter_school == "Yes") |> 
      pull(school_name) |> na.omit() |> unique() |> sort()
    updateSelectInput(session, "charter", choices = opts, selected = opts[1])
  })

  selected_charter <- reactive({
    req(input$county, input$charter)
    ca_absent |> 
      filter(
        county_name == input$county,
        school_name == input$charter, 
        charter_school == "Yes", 
        aggregate_level == "S"
      )
  })

  chart_summary <- reactive({
    req(nrow(selected_charter()) > 0)
    selected_charter() |>
      filter(reporting_category == "TA", reporting_year == max(reporting_year, na.rm = TRUE)) |>
      slice(1)
  })

  output$charter_title <- renderUI({
    req(nrow(chart_summary()) > 0)
    HTML(glue("<div><h2>Chronic Absenteeism in {input$charter}</h2></div>"))
  })

  output$charter_numbers <- renderUI({
    req(nrow(chart_summary()) > 0)
    d <- chart_summary()
    dir_text <- if (isTRUE(d$absent_rate_diff > 0)) "an increase" else "a decrease"
    HTML(glue(
      "<hr><div><h5>Summary</h5>
       <p>In the {d$academic_year} school year, {input$charter} had <b>{d$chronic_absenteeism_count}</b> students chronically absent. 
       This represents a chronic absenteeism rate of <b>{d$chronic_absenteeism_rate}%</b>. 
       This is <b>{dir_text}</b> of <b>{abs(round(d$absent_rate_diff, 1))}%</b> from the previous year.</p></div><hr>"
    ))
  })

  output$charter_groups_plot <- renderPlotly({
    req(nrow(selected_charter()) > 0)
    selected_charter() |>
      filter(student_group == input$student_group) |>
      generate_absent_plot(
        title_text = glue("Chronic Absenteeism Rate in\n{input$charter} by {input$student_group}"),
        color_legend_title = glue("{input$student_group}\nDemographic Name")
      )
  })

 # Update for Charter Concerns Table
  output$charter_concerns_table <- DT::renderDataTable({
    req(nrow(selected_charter()) > 0)
    selected_charter() |>
      filter(reporting_year == max(reporting_year, na.rm = TRUE), as.character(dash_color) %in% concern_colors) |>
      select(district_name, school_name, student_group, demographic_name, chronic_absenteeism_count, chronic_absenteeism_rate, absent_rate_diff, dash_color)
  }, rownames = FALSE, colnames = dt_colnames, options = dt_options)
}

shinyApp(ui = ui, server = server)