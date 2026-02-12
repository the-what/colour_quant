source("colour_quant.R")

library(shiny)
library(bslib)



# UI
#----

ui <- page_sidebar(
  title = "Colour Quantization Tool",
  
  sidebar = sidebar(
    fileInput("image", label = "Image (png)", buttonLabel = "Upload...", accept = "image/png"),
    sliderInput("clusters", label = "Number of Clusters", min = 1, max = 20, value = 3)
  ),
  
  card(
    card_header("Original"),
    plotOutput("orig_img")
  ),
  
  card(
    card_header("Quantized"),
    plotOutput("quant_img")
  )
)



# SERVER 
#----

server <- function(input, output) {

  options(shiny.maxRequestSize = 30*1024^2)
  
  image <- reactive({
    req(input$image)
    readPNG(input$image$datapath)
  })

  output$orig_img <- renderPlot({
    image() %>%
      grid.raster()
  })

  output$quant_img <- renderPlot({
    image() %>%
      longify_image() %>%
      cluster_mean_colours(input$clusters) %>%
      reform_image(dim(image())) %>%
      grid.raster()
  })
}


# APP
#----

shinyApp(ui = ui, server = server)


