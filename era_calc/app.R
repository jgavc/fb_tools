#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#

library(shiny)

baseball_ip_to_decimal <- function(ip) {
  # allow numeric or character input
  ip_chr <- as.character(ip)
  
  # split at decimal
  parts <- strsplit(ip_chr, "\\.")[[1]]
  
  whole_innings <- as.numeric(parts[1])
  outs_part <- ifelse(length(parts) == 1, 0, as.numeric(parts[2]))
  
  # validate outs
  if (is.na(whole_innings) || is.na(outs_part) || !outs_part %in% c(0, 1, 2)) {
    return(NA_real_)
  }
  
  whole_innings + outs_part / 3
}

# Define UI for application that draws a histogram
ui <- fluidPage(

    # Application title
    titlePanel("ERA Calculator"),

    # Sidebar with a slider input for number of bins
    numericInput("era","ERA", value = 3, min = 0),
    textInput("ip","Innings Pitched (Baseball Format)", value = "30.1"),
    numericInput("er_pred","Projected Earned Runs", value = 3, min = 0),
    textInput("ip_pred","Projected Innings Pitched (Baseball Format)", value = "7.1"),
    
    sidebarLayout(
        sidebarPanel(
            sliderInput("bins",
                        "Number of bins:",
                        min = 1,
                        max = 50,
                        value = 30)
        ),

        # Show a plot of the generated distribution
        mainPanel(
           textOutput("era_new")
        )
    )
)

# Define server logic required to draw a histogram
server <- function(input, output) {
  ip_numeric <- reactive(baseball_ip_to_decimal(input$ip))
  ip_pred_numeric <- reactive(baseball_ip_to_decimal(input$ip_pred))
  er_implied <- reactive(ip_numeric()*input$era/9)
  er_new <- reactive(input$er_pred + er_implied())
  ip_new <- reactive(ip_numeric() + ip_pred_numeric())
  output$era_new <- renderPrint(er_new()/ip_new()*9)
  

    output$distPlot <- renderPlot({
        # generate bins based on input$bins from ui.R
        x    <- faithful[, 2]
        bins <- seq(min(x), max(x), length.out = input$bins + 1)

        # draw the histogram with the specified number of bins
        hist(x, breaks = bins, col = 'darkgray', border = 'white',
             xlab = 'Waiting time to next eruption (in mins)',
             main = 'Histogram of waiting times')
    })
}

# Run the application 
shinyApp(ui = ui, server = server)
