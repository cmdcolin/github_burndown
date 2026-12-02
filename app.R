library(shiny)
library(plotly)

source("burndown_utils.R")

readRenviron(".Renviron")

make_plot_tab <- function(id, note = "Note: hover over top of bar for tooltip") {
  tabPanel(
    str_to_title(str_replace_all(id, "_", " ")),
    div(
      if (!is.null(note)) p(note),
      downloadButton(paste0("pdf_", id), label = "Export PDF"),
      downloadButton(paste0("png_", id), label = "Export PNG"),
      plotlyOutput(paste0("plot_", id))
    )
  )
}

ui <- fluidPage(
  titlePanel("Issue burndown charts"),
  a(href = "https://github.com/cmdcolin/shinyburndown", "Source code repo"),
  br(),
  textInput(
    "orgrepo",
    "Enter org/repo e.g. GMOD/bam-js. Note that repos with many issues will take awhile to complete and may exhaust API call limits",
    "GMOD/bam-js"
  ),
  textInput(
    "token",
    "Optional custom token. Please use if submitting large calls jobs. See https://docs.github.com/en/authentication/keeping-your-account-and-data-secure/creating-a-personal-access-token turn on \"repos\" access",
    ""
  ),
  checkboxInput(
    "use_viridis",
    "Use colorblind-friendly viridis palette",
    FALSE
  ),
  checkboxGroupInput(
    "kinds",
    "Show",
    choices = c("Issues" = "Issue", "Pull requests" = "Pull request"),
    selected = c("Issue", "Pull request"),
    inline = TRUE
  ),
  checkboxInput("include_bots", "Include bots (dependabot etc.)", TRUE),
  submitButton(text = "Submit"),
  fluidRow(
    column(
      8,
      tabsetPanel(
        type = "tabs",
        make_plot_tab("months_vs_timespan"),
        make_plot_tab("issues_timeline"),
        make_plot_tab("completion_time", note = NULL),
        make_plot_tab("close_date", note = NULL),
        make_plot_tab("completion_histogram", note = NULL),
        make_plot_tab("open_issues", note = NULL),
        make_plot_tab("closed_per_day", note = NULL),
        make_plot_tab("close_reason", note = NULL),
        make_plot_tab("open_by_age", note = NULL),
        make_plot_tab("opened_vs_closed", note = NULL),
        make_plot_tab("survival", note = NULL),
        make_plot_tab("monthly_flow", note = NULL),
        make_plot_tab("punchcard", note = NULL),
        make_plot_tab("authors", note = NULL),
        tabPanel("Longest open issues", dataTableOutput("table"))
      )
    )
  )
)

server <- function(input, output, session) {
  validated_orgrepo <- reactive({
    validation <- validate_orgrepo(input$orgrepo)
    validate(need(validation$valid, validation$error))
    input$orgrepo
  })

  fetch_data <- reactive({
    orgrepo <- validated_orgrepo()
    token <- if (input$token != "") input$token else NULL
    load_or_fetch_issues(orgrepo, token)
  })

  shown_data <- reactive({
    df <- fetch_data() |>
      with_kind() |>
      filter(kind %in% input$kinds, input$include_bots | !bot)
    validate(need(nrow(df) > 0, "Nothing to show for this selection"))
    df
  })

  iwalk(get_plot_functions(), \(create_fn, name) {
    plot <- reactive(create_fn(shown_data(), use_viridis = input$use_viridis))

    output[[paste0("plot_", name)]] <- renderPlotly(ggplotly(plot(), width = 1000, height = 600))

    walk(c("pdf", "png"), \(fmt) {
      output[[paste0(fmt, "_", name)]] <- downloadHandler(
        filename = \() glue("{name}.{fmt}"),
        content = \(file) ggsave(file, plot = plot(), device = fmt,
                                 width = PLOT_WIDTH, height = PLOT_HEIGHT, scale = PLOT_SCALE)
      )
    })
  })

  output$table <- renderDataTable({
    shown_data() |>
      get_longest_open_issues(100) |>
      mutate(months = round(months, 2))
  })
}

shinyApp(ui = ui, server = server)
