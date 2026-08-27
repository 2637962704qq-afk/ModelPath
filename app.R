library(shiny)

source("model_logic.R", local = TRUE)

choice_label <- function(value) {
  labels <- c(
    descriptive = "Descriptive - What happened?",
    association = "Association - How is X related to Y?",
    prediction = "Prediction - What will Y be for unseen or future data?",
    causal = "Causal - What would happen if X changed?"
  )
  unname(labels[[value]])
}

bullet_list <- function(items) {
  if (length(items) == 0) return(NULL)
  tags$ul(lapply(items, tags$li))
}

ui <- fluidPage(
  tags$head(
    tags$title("ModelPath - Statistical Model Selector"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    includeCSS("www/styles.css")
  ),

  div(
    class = "app-shell",
    tags$header(
      class = "topbar",
      div(class = "brand-mark", "MP"),
      div(
        h1("ModelPath"),
        p("A research-design-first statistical model selector")
      )
    ),

    tags$main(
      class = "workspace",
      tags$section(
        class = "question-panel",
        div(class = "eyebrow", "MODEL SELECTION"),
        h2("Answer four questions before choosing a model."),
        p(class = "intro", "The tool recommends a model family, explains the logic, and flags the checks you must complete before estimation."),

        div(
          class = "question-card",
          div(class = "question-number", "01"),
          div(
            h3("What is the research purpose?"),
            radioButtons(
              "purpose", NULL,
              choices = c(
                "Describe what happened" = "descriptive",
                "Estimate an association" = "association",
                "Predict unseen or future outcomes" = "prediction",
                "Estimate a causal effect" = "causal"
              ),
              selected = "prediction"
            )
          )
        ),

        div(
          class = "question-card",
          div(class = "question-number", "02"),
          div(
            h3("What is the data structure?"),
            selectInput(
              "structure", NULL,
              choices = c(
                "Cross-sectional - many units, one period" = "cross_sectional",
                "Time series - one unit or aggregate, many periods" = "time_series",
                "Multivariate time series - several series over time" = "multivariate_ts",
                "Panel - the same units repeat over time" = "panel",
                "Repeated cross-section - different units each period" = "repeated_cs"
              ),
              selected = "cross_sectional"
            )
          )
        ),

        div(
          class = "question-card",
          div(class = "question-number", "03"),
          div(
            h3("What type of outcome is Y?"),
            selectInput(
              "outcome", NULL,
              choices = c(
                "Continuous - revenue, price, spending" = "continuous",
                "Binary - cancel / not cancel" = "binary",
                "Ordered - satisfaction from 1 to 5" = "ordered",
                "Nominal - plane / train / car" = "nominal",
                "Count - number of orders or visitors" = "count"
              ),
              selected = "continuous"
            )
          )
        ),

        conditionalPanel(
          condition = "input.purpose == 'causal'",
          div(
            class = "question-card accent-card",
            div(class = "question-number", "04"),
            div(
              h3("Which identification design is available?"),
              radioButtons(
                "causal_design", NULL,
                choices = c(
                  "Treatment was randomly assigned" = "randomized",
                  "Treatment and comparison groups exist before and after treatment" = "did",
                  "X is endogenous and a defensible instrument Z exists" = "iv",
                  "None of these designs is currently available" = "none"
                ),
                selected = "none"
              )
            )
          )
        ),

        conditionalPanel(
          condition = "input.purpose != 'causal' && input.structure == 'time_series'",
          div(
            class = "question-card accent-card",
            div(class = "question-number", "04"),
            div(
              h3("Which dynamic relationship matches the question?"),
              radioButtons(
                "dynamics", NULL,
                choices = c(
                  "Contemporaneous association only" = "static",
                  "Use only past values of Y" = "ar",
                  "Use current and past X, but no lagged Y" = "fdl",
                  "Use lagged Y plus current and past X" = "ardl"
                ),
                selected = "ar"
              )
            )
          )
        ),

        conditionalPanel(
          condition = "input.purpose != 'causal' && input.structure == 'panel'",
          div(
            class = "question-card accent-card",
            div(class = "question-number", "04"),
            div(
              h3("Which panel considerations are defensible?"),
              radioButtons(
                "panel_effects", NULL,
                choices = c(
                  "Unit-specific effects may be correlated with X" = "correlated",
                  "Unit-specific effects can reasonably be assumed uncorrelated with X" = "uncorrelated",
                  "Not sure yet - compare pooled, FE, RE, and FD" = "unclear"
                ),
                selected = "unclear"
              ),
              checkboxInput(
                "panel_time_shocks",
                "Common time shocks should be controlled",
                value = FALSE
              )
            )
          )
        ),

        conditionalPanel(
          condition = "input.purpose != 'causal' && input.structure != 'time_series' && input.structure != 'panel'",
          div(
            class = "question-card muted-card",
            div(class = "question-number", "04"),
            div(
              h3("The fourth answer follows from your first three choices."),
              p("Generate the recommendation to see the candidate set and the decision rule.")
            )
          )
        ),

        actionButton("go", "Generate recommendation", class = "primary-action")
      ),

      tags$section(
        class = "result-panel",
        uiOutput("result")
      )
    ),

    tags$section(
      class = "reference-section",
      div(class = "eyebrow", "WORKFLOW LIBRARY"),
      h2("Model families included in this selector"),
      div(
        class = "workflow-grid",
        div(class = "workflow-card", h3("OLS"), p("Continuous cross-sectional outcomes; association or prediction.")),
        div(class = "workflow-card", h3("LPM / Logit / Probit"), p("Binary outcomes with probability-focused interpretation and evaluation.")),
        div(class = "workflow-card", h3("Ordered Logit / CLM"), p("Ordered categories without assuming equal distances between levels.")),
        div(class = "workflow-card", h3("AR / FDL / ARDL / VAR"), p("Continuous time series with different lag and dynamic structures.")),
        div(class = "workflow-card", h3("Pooled / FE / RE / FD"), p("Repeated observations of the same units over time.")),
        div(class = "workflow-card", h3("DID"), p("Treatment-control comparisons before and after treatment.")),
        div(class = "workflow-card", h3("IV / 2SLS"), p("Causal estimation when X is endogenous and a valid instrument exists.")),
        div(class = "workflow-card", h3("Randomized Experiment"), p("Intent-to-treat estimation under random assignment."))
      )
    ),

    tags$footer(
      class = "footer-note",
      p(class = "credit-line", "Concept and methodology by Meng Zhang. Developed with AI-assisted tools."),
      p(class = "copyright-line", "© 2026 Meng Zhang. All rights reserved.")
    )
  )
)

server <- function(input, output, session) {
  current_signature <- reactive({
    panel_effect <- input$panel_effects %||% "unclear"
    list(
      purpose = input$purpose %||% "prediction",
      structure = input$structure %||% "cross_sectional",
      outcome = input$outcome %||% "continuous",
      dynamics = input$dynamics %||% "ar",
      causal_design = input$causal_design %||% "none",
      panel_effect = panel_effect,
      panel_time_shocks = isTRUE(input$panel_time_shocks)
    )
  })

  recommendation <- eventReactive(input$go, {
    signature <- current_signature()
    current_purpose <- signature$purpose
    current_structure <- signature$structure
    current_outcome <- signature$outcome
    current_dynamics <- signature$dynamics
    current_causal_design <- signature$causal_design
    panel_effect <- signature$panel_effect
    panel_strategy <- c(
      if (panel_effect %in% c("correlated", "uncorrelated")) panel_effect,
      if (isTRUE(signature$panel_time_shocks)) "time_shocks"
    )

    rec <- recommend_model(
      purpose = current_purpose,
      structure = current_structure,
      outcome = current_outcome,
      dynamics = current_dynamics,
      causal_design = current_causal_design,
      panel_strategy = panel_strategy
    )
    rec$inputs <- list(
      purpose = current_purpose,
      structure = current_structure,
      outcome = current_outcome
    )
    rec$signature <- signature
    rec
  }, ignoreNULL = TRUE)

  output$result <- renderUI({
    if (is.null(input$go) || input$go == 0) {
      return(div(
        class = "empty-result",
        div(class = "status-dot"),
        div(class = "eyebrow light", "WAITING FOR INPUT"),
        h2("Answer the questions to get a model recommendation."),
        p("Choose the options on the left, then generate a recommendation to see candidate models, checks, and the next workflow.")
      ))
    }

    rec <- recommendation()
    req(rec)

    if (!identical(rec$signature, current_signature())) {
      return(div(
        class = "empty-result stale-result",
        div(class = "status-dot"),
        div(class = "eyebrow light", "INPUTS CHANGED"),
        h2("Generate a new recommendation for the current answers."),
        p("The previous result is hidden so it is not confused with your updated selections.")
      ))
    }

    div(
      class = "result-stack",
      div(
        class = "result-hero",
        div(class = "status-dot"),
        div(
          div(class = "eyebrow light", "RECOMMENDED DIRECTION"),
          h2(rec$primary),
          p(rec$why)
        )
      ),
      div(
        class = "result-summary",
        span(class = "summary-label", "Research purpose"),
        strong(choice_label(rec$inputs$purpose)),
        span(class = "summary-label", "Data structure"),
        strong(structure_label(rec$inputs$structure)),
        span(class = "summary-label", "Outcome"),
        strong(tools::toTitleCase(rec$inputs$outcome))
      ),
      div(
        class = "result-card",
        h3("Candidate models"),
        bullet_list(rec$candidates)
      ),
      div(
        class = "result-card",
        h3("Check before estimation"),
        bullet_list(rec$checks)
      ),
      div(
        class = "result-card",
        h3("How to evaluate the result"),
        bullet_list(rec$evaluation)
      ),
      div(
        class = "workflow-route",
        span("Continue with"),
        strong(rec$workflow)
      ),
      if (!is.null(rec$caution)) div(class = "caution", strong("Important: "), rec$caution)
    )
  })
}

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

shinyApp(ui, server)
