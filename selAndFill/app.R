library(shiny)
library(shinyjs)
library(bslib)
library(glue)
library(dplyr)
library(stringr)

ui <- page_fluid(
  title = "Select and fill-in mechanic.",
  h2("Intervention"),
  radioButtons(
    inputId = "interventionStem",
    label = "Select appropriate beginning",
    choices = c(
      "Clinician reflected client statement",
      "Clinician reflected parent statement",
      "Clinician observed and reflected",
      "Clinician utilized socratic questioning and supportive reflections",
      "Clinician utilized socratic questioning and collaborative dialogue",
      "Clinician engaged client in collaborative dialogue exploring"
    ),
    selected = NULL
  ),
  textInput(
    inputId = 'interventionDetail',
    label = 'Fill in the rest:',
    value = ''
  ),
  h4("Rationale"),
  radioButtons(
    inputId = "rationaleStem",
    label = "Clinician utilized intervention to",
    choices = c(
      "promote",
      "facilitate",
      "address",
      "support"
    ),
    selected = NULL
  ),
  textInput(
    inputId = 'rationaleDetail',
    label = 'Fill in the rest:',
    value = ''
  ),
  h2("Output"),
  uiOutput("sentence")
)

removePeriod <- function(x) sub("\\.$", "", x)

server <- function(input, output, session) {
  output$sentence <- renderText({
    iStem <- input$interventionStem
    iDetail <- removePeriod(input$interventionDetail)
    rStem <- input$rationaleStem
    rDetail <- removePeriod(input$rationaleDetail)

    glue(
      "{iStem} {iDetail}. Clinician utilized intervention to {rStem} {rDetail}."
    )
  })
}

shinyApp(ui, server)
