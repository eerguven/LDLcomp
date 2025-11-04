library(shiny)
library(shinyWidgets)

ui <- fluidPage(
  # UI for the radio group
  radioGroupButtons(
    inputId = "radio_button",
    label = "Select an option:",
    choices = c("Option 1", "Option 2", "Option 3")
  ),
  
  # Button to open the modal
  actionButton("open_modal", "Open Modal"),
  
  # Modal dialog
  tags$div(id = "modal_container"),
  
  # Modal logic
  observeEvent(input$radio_button, {
    showModal(
      modalDialog(
        title = "Modal Dialog",
        "You selected:",
        verbatimTextOutput("selected_option"),
        footer = modalButton("Close")
      ),
      selector = "#modal_container"
    )
  })
)

server <- function(input, output, session) {
  # Reactive value to store the selected option
  selected_option <- reactiveVal()
  
  # Update the selected option when the radio button changes
  observeEvent(input$radio_button, {
    selected_option(input$radio_button)
  })
  
  # Display the selected option in the modal
  output$selected_option <- renderText({
    selected_option()
  })
  
  # Open the modal when the "Open Modal" button is clicked
  observeEvent(input$open_modal, {
    shinyjs::runjs("$('#modal_container').modal('show')")
  })
}

shinyApp(ui, server)
