library(shiny)
source("engine/robust_bounds.R", local = TRUE)
source("model.R", local = TRUE)
source("figures.R", local = TRUE)
source("exports.R", local = TRUE)

repo_url <- "https://github.com/cellis212/efc-welfare-bounds"
efc_url <- "https://doi.org/10.1162/qjec.2010.125.3.877"
market_input <- function(id, label, symbol) {
  numericInput(id, tagList(label, tags$span(class = "symbol", symbol)),
               efc_market[[id]], step = "any", width = "100%")
}

figure_link <- function(id, label) {
  # A same-frame navigation lets the browser app serve the attachment through its service worker.
  tags$a(id = id, class = "shiny-download-link export-link disabled", href = "",
         "aria-disabled" = "true", tabindex = "-1", label)
}

ui <- fluidPage(
  title = "Welfare loss bounds | Jaspersen & Ellis",
  tags$head(includeCSS("www/style.css")),
  tags$header(class = "masthead",
    div(class = "masthead-inner", span("Jaspersen & Ellis"),
        tags$a(href = repo_url, target = "_blank", rel = "noopener noreferrer",
               "Source on GitHub", span(" ↗", "aria-hidden" = "true")))),
  tags$main(class = "page",
    div(class = "intro", h1("Welfare loss bounds"),
        p("How much deadweight loss is consistent with the estimated slopes of demand and average cost at a break-even equilibrium?")),
    div(class = "workspace",
      tags$aside(class = "inputs",
        div(class = "section-head", h2("Market inputs"), actionButton("reset", "Reset example", class = "text-button")),
        p(class = "input-note", "Start with the ", tags$a(href = efc_url, target = "_blank",
          rel = "noopener noreferrer", "EFC (2010) example"), " or enter your own estimates."),
        div(class = "input-grid",
          market_input("N", "Market size", "N"), market_input("Qeq", "Equilibrium quantity", "Qₑ"),
          market_input("Peq", "Equilibrium price", "Pₑ"),
          market_input("beta", "Demand slope", "β"), market_input("delta", "Average-cost slope", "δ")),
        div(class = "band-input", numericInput("r", tagList("Gradient band width", span(class = "symbol", "r")),
                                                .2, step = "any", width = "100%"),
            p("At 0.20, both slopes may deviate by up to 20% from their estimated values."),
            uiOutput("band_note")),
        tags$details(tags$summary("Inputs and method"),
          p("Enter market size and equilibrium quantity in the same units. For shares, set market size to 1."),
          p("Use the price where demand equals the observed quantity and average cost equals price. Both slopes are derivatives with respect to that price."),
          p("A band width of zero gives the affine estimate. A positive width allows the slopes to vary over prices."),
          p("The solver searches 10,001 switching prices for each positive band width. A finer grid can widen the interval slightly. You can set the grid size in the downloaded R code."))),
      div(class = "results-column",
        tags$section(class = "summary-panel", "aria-live" = "polite", h2("Deadweight loss"), uiOutput("summary")),
        conditionalPanel(condition = "output.has_bounds === 'valid'",
          tags$section(class = "figure-panel",
            h2(class = "print-title", textOutput("print_title", inline = TRUE)),
            div(class = "section-head figure-head", h2("Figure"),
                selectInput("view", "Figure type", choices = setNames(names(figure_titles), figure_titles),
                            selected = "scenarios", selectize = FALSE, width = "auto")),
            conditionalPanel(condition = "input.view === 'scenarios'",
              div(class = "comparison-frame", plotOutput("comparison", height = "100%"))),
            conditionalPanel(condition = "input.view !== 'scenarios'", plotOutput("chart", height = "36vh")),
            p(class = "caption", textOutput("caption", inline = TRUE)),
            div(class = "export-row",
                tags$button(type = "button", class = "export-link", onclick = "window.print()", "Print figure"),
                figure_link("figure_pdf", "Download PDF"),
                figure_link("figure_code", "Download R code")))))),
    tags$footer(tags$cite("Functional Form Robustness in Akerlovian Selection Markets"),
                span("Johannes G. Jaspersen and Cameron M. Ellis"))))

server <- function(input, output, session) {
  market <- reactive(setNames(lapply(names(efc_market), function(id) input[[id]]), names(efc_market)))
  observeEvent(input$reset, {
    for (id in names(efc_market)) updateNumericInput(session, id, value = efc_market[[id]])
    updateNumericInput(session, "r", value = .2)
  })
  state <- reactive({
    tryCatch(list(fit = estimate_bounds(market(), input$r)),
             error = function(e) list(error = conditionMessage(e)))
  })
  fit <- reactive({ req(state()$fit); state()$fit })
  output$has_bounds <- renderText(if (is.null(state()$fit)) "invalid" else "valid")
  outputOptions(output, "has_bounds", suspendWhenHidden = FALSE)

  output$band_note <- renderUI({
    limit <- tryCatch(admissible_band(market()), error = function(e) NULL)
    if (!is.null(limit)) div(class = "range-note", strong("Supported range"), band_description(limit))
  })
  output$summary <- renderUI({
    s <- state()
    if (!is.null(s$error)) return(div(class = "input-error", strong("Check your inputs"), p(s$error)))
    f <- s$fit
    metric <- function(label, value) div(class = "metric", span(label), strong(format_welfare(value)))
    unit <- if (identical(as.numeric(market()), as.numeric(efc_market))) {
      "USD per eligible employee-year"
    } else {
      "Price × quantity units"
    }
    tagList(p(class = "units", unit, paste0("  ·  r = ", format(f$r, digits = 6))),
            div(class = "metrics",
                metric("Lower bound", f$min$DWL), metric("Affine estimate", f$point), metric("Upper bound", f$max$DWL)))
  })

  series <- reactive(band_sensitivity(fit()))
  plotted_series <- reactive(if (identical(input$view, "sensitivity")) series() else NULL)
  output$print_title <- renderText({
    req(input$view %in% names(figure_titles))
    sprintf("%s (r = %s)", figure_titles[[input$view]], format(fit()$r))
  })
  outputOptions(output, "print_title", suspendWhenHidden = FALSE)
  output$comparison <- renderPlot({
    draw_figure(fit(), "scenarios")
  }, res = 96, execOnResize = TRUE, alt = reactive({
    f <- fit()
    sprintf("Deadweight loss by scenario. Main case (affine estimate) %s. Worst case (upper bound) %s. Best case (lower bound) %s.",
            format_welfare(f$point), format_welfare(f$max$DWL), format_welfare(f$min$DWL))
  }))
  output$chart <- renderPlot({
    req(input$view %in% names(figure_titles), input$view != "scenarios")
    draw_figure(fit(), input$view, plotted_series())
  }, res = 96, execOnResize = TRUE, alt = "Market curves or sensitivity of deadweight-loss bounds for the selected inputs.")
  output$caption <- renderText({
    f <- fit()
    if (input$view == "sensitivity") {
      if (f$r == 0) return("At zero band width, the lower bound, affine estimate, and upper bound coincide.")
      return("Dots show calculated bounds from zero to the selected width. Shading connects the evaluated widths. The dotted line marks the affine estimate.")
    }
    if (f$Qeq == f$N) return("The entire market is covered at the observed equilibrium. Deadweight loss is zero.")
    if (input$view == "scenarios") {
      if (f$r == 0) return("At zero band width, all three scenarios coincide. Each shaded area equals the affine deadweight loss.")
      return("Each panel shades the area between demand and marginal cost from the observed quantity to the efficient quantity. The main case uses affine curves. The worst and best cases give the upper and lower bounds.")
    }
    "The filled dot marks the observed equilibrium and the open dot marks the efficient allocation. The shaded area is deadweight loss."
  })
  output$figure_pdf <- downloadHandler(
    filename = function() paste0("welfare-bounds-", input$view, ".pdf"),
    contentType = "application/pdf",
    content = function(path) write_figure_pdf(path, fit(), input$view, plotted_series()))
  output$figure_code <- downloadHandler(
    filename = function() paste0("welfare-bounds-", input$view, ".R"),
    contentType = "text/plain; charset=utf-8",
    content = function(path) writeLines(enc2utf8(figure_script(fit(), input$view)), path, useBytes = TRUE))
}

shinyApp(ui, server)
