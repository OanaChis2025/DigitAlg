library(shiny)
library(shinycssloaders)
library(shinyjs)
library(deSolve)
library(ggplot2)
library(plotly)
library(stringr)
library(readxl)
library(gridExtra)
library(svglite)
library(kableExtra)
library(reshape2)
library(dplyr)

library(callr)
library(R.matlab)

###################################
### AUXILIAR FUNCTIONS AND CODE ###
###################################

source("constant_environment_expressions_catalog.R")
source("constant_environment_module.R")
source("changing_environment_expressions_catalog.R")
source("changing_environment_module.R")

######################
### USER INTERFACE ###
######################
ui <- navbarPage(
  title = div(
    "",
    img(
      src = "logo.PNG",
      id = "logo",
      height = "50px",
      style = "position: relative; margin:-15px 0px; padding: 1% 3% 1% 10%;"
    )
  ),
  id = "navbar",
  header = tagList(
    useShinyjs()
  ),
  tabPanel(
    "📊 Constant Environment",
    value = "constant_environment",
    steady_state_varparsUI()
  ),
  
  tabPanel(
    "♻️ Changing Environment",
    value = "changing_environment_ODEs",
    dynamic_simulationUI_ODEs()
  ),
  
  tabPanel(
    "👥️ About us",
    fluidPage(
      fluidRow(
        column(width = 3),
        column(
          width = 6,
          h1("DigitAlg"),
          h2("Authoring"),
          p(
            "DigitAlg has been developed by researchers of the Biosystems and Bioprocess Engineering Group (Bio2Eng) from the IIM-CSIC (Vigo, Spain):"
          ),
          tags$ul(
            tags$li("Oana-Teodora Chis: Web developer."),
            tags$li("Eva Balsa-Canto.")
          ),
          HTML("<p>For any question, please contact with Oana-Teodora Chis (ochis@iim.csic.es).</p>"),
          h2("Requirements"),
          HTML("<p>
          DigitAlg can be freely accessed from
          <a href='https://digitalg.shinyapps.io/DigitAlg/' target='_blank'>
          digitalg.shinyapps.io/DigitAlg</a>.
          No requirements other than internet connection are necessary.
        </p>"),
          h2("Documentation"),
          HTML("
          <p>
          Comprehensive documentation covering both the mathematical modelling approach and application usage can be accessed
          <a href='Seaweed_growth_model.pdf' target='_blank'>📄 here (PDF)</a>.
          </p>
          <p>
          For further guidance, refer to the instructional videos:
          <ul>
          <li>📊 <a href='constant_environment_video.mp4' target='_blank'>Constant Environment Simulation</a></li>
          <li>♻️ <a href='changing_environment_video.mp4' target='_blank'>Changing Environment Simulation</a></li>
          </ul>
        </p>
        ")
        ),
        column(width = 3)
      )
    )
  )
  
)


####################
### SERVER LOGIC ###
####################


server <- function(input, output, session) {

  reset_trigger_vp_ss <- reactiveVal(FALSE)
  reset_trigger_d_ODEs <- reactiveVal(FALSE)
  
  steady_state_varparsServer(input, output, session, reset_trigger = reset_trigger_vp_ss, 
                             num_simulations = reactive(input$num_simulations))
  dynamic_simulationServer_ODEs(input, output, session, reset_trigger = reset_trigger_d_ODEs,
                           num_simulations = reactive(input$num_simulations))
 
  observeEvent(input$navbar, {
    
    if (input$navbar == "📊 Constant Environment") {
      shinyjs::reset("constant_environment")
      reset_trigger_vp_ss(TRUE)
    }
    
    if (input$navbar == "♻️ Changing Environment") {
      shinyjs::reset("changing_environment")
      reset_trigger_d_ODEs(TRUE)
    }
    
  })
}

shinyApp(ui, server)

