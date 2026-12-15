#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)

donnees_jour <- readRDS("donnees_iqa.rds")
donnees_annee <- readRDS("donnees_iqa_annee.rds")

source("fonctions.R")

# Define UI for application that draws a histogram
# ui <- fluidPage(
# 
#     # Application title
#     titlePanel("Old Faithful Geyser Data"),
# 
#     # Sidebar with a slider input for number of bins 
#     sidebarLayout(
#         sidebarPanel(
#             sliderInput("bins",
#                         "Number of bins:",
#                         min = 1,
#                         max = 50,
#                         value = 30)
#         ),
# 
#         # Show a plot of the generated distribution
#         mainPanel(
#            plotOutput("distPlot")
#         )
#     )
# )


ui <- fluidPage(
  
    navset_tab(
      nav_panel("Province", 
                sidebarLayout(
                  sidebarPanel(
                    radio_echelle("province_echelle"),
                    
                    selectInput(
                      "province_indicateur",
                      "Indicateur",
                      choices = NULL
                    )
                    ),
                  mainPanel(
                    textOutput("pro_titre"),
                    plotOutput("pro_plot"))
                )),
      nav_panel("Région administrative", 
                sidebarLayout(
                  sidebarPanel(
                    radio_echelle("RA_echelle"),
                    selectInput(
                      "RA_indicateur",
                      "Indicateur",
                      choices = NULL
                    ),
                    radioButtons( 
                      inputId = "RA_mode", 
                      label = "Mode de visualisation", 
                      choices = list( 
                        "Combiné" = "comb", 
                        "Côte-à-côte" = "facet" 
                      ),
                      inline = TRUE
                    ),
                    selectInput(
                      inputId = "RA_RA",
                      label = "Région(s) administrative(s)",
                      choices = region_labels,
                      selected = 100,
                      multiple = TRUE
                    )
                  ),
                  mainPanel(
                    textOutput("RA_titre"),
                    plotOutput("RA_plot"))
                )),
      nav_panel("Station",
               sidebarLayout(
                 sidebarPanel(
                 radio_echelle("station_echelle"),
                 selectInput(
                   "station_indicateur",
                   "Indicateur",
                   choices = NULL
                 ),
                 selectInput(
                   inputId = "station_station",
                   label = "Station",
                   choices = stations_groupe,
                   multiple = TRUE
                 )
                 ),
                  mainPanel(
                    textOutput("station_titre"),
                    plotOutput("station_plot"))
      ))))

# Define server logic required to draw a histogram
server <- function(input, output, session) {

    # output$distPlot <- renderPlot({
    #     # generate bins based on input$bins from ui.R
    #     x    <- donnees[, 9][[1]]
    #     #bins <- seq(min(x), max(x), length.out = input$bins + 1)
    # 
    #     # draw the histogram with the specified number of bins
    #     hist(x,
    #          #breaks = bins, 
    #          col = 'darkgray', border = 'white',
    #          xlab = 'Waiting time to next eruption (in mins)',
    #          main = 'Histogram of waiting times')
    # })
  
  output$pro_titre <- renderText({ paste(
    nom_titre(input$province_indicateur[[1]]),
    "pour la province de Québec par ",
    input$province_echelle
  ) })
  output$RA_titre <- renderText({ paste(
    nom_titre(input$RA_indicateur[[1]]),
    "des régions adiministrative par ",
    input$RA_echelle
  ) })
  output$station_titre <- renderText({ paste(
    nom_titre(input$station_indicateur[[1]]),
    "pour des stations par ",
    input$station_echelle
  ) })
  
  ## Dropdown reactifs - indicateurs
  observeEvent(input$province_echelle, {
    
    if (input$province_echelle == "an") {
      cities <- 2
      
    } else {
      cities <-1
    }
    
    updateSelectInput(
      session,
      "province_indicateur",
      choices = indicateurs[[cities]],
      selected = indicateurs[[cities]][1]
    )
    
  }, ignoreInit = FALSE)


observeEvent(input$RA_echelle, {
  
  if (input$RA_echelle == "an") {
    cities <- 2
    
  } else {
    cities <-1
  }
  
  updateSelectInput(
    session,
    "RA_indicateur",
    choices = indicateurs[[cities]],
    selected = indicateurs[[cities]][1]
  )
  
}, ignoreInit = FALSE)


observeEvent(input$station_echelle, {
  
  if (input$station_echelle == "an") {
    cities <- 2
    
  } else {
    cities <-1
  }
  
  updateSelectInput(
    session,
    "station_indicateur",
    choices = indicateurs[[cities]],
    selected = indicateurs[[cities]][1]
  )
  
}, ignoreInit = FALSE)

## reactive RA

RA_select <- reactive({
  req(input$RA_RA)
  
  if (100 %in% input$RA_RA) {
    region_labels[-1]
  } else {
    input$RA_RA
  }
})

## reactive donnees province

donnees_pro <- reactive({
  req(input$province_echelle)
  req(input$province_indicateur[[1]])
  
  if(input$province_echelle == "an") {
    donnees_annee|>
      filter(type == "province") |>
      select(annee, input$province_indicateur[[1]])}
  else {
    donnees_jour|>
      filter(type == "province") |>
      select(date, input$province_indicateur[[1]])}
  
})

output$pro_plot <- renderPlot({
  if(input$province_echelle == "an"){
  graph <- donnees_pro()|> ggplot(aes(x=annee, y = get(input$province_indicateur[[1]]))) 
    
    if (names(indicateur_iqa[indicateur_iqa == input$province_indicateur[[1]]]) == "Oui") {
      graph <- graph + annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = 25, 
                                alpha = 0.2, fill = "green")+
        annotate("rect", xmin = -Inf, xmax = Inf, ymin = 25, ymax = 50, 
                 alpha = 0.2, fill = "yellow") +
        annotate("rect", xmin = -Inf, xmax = Inf, ymin = 50, ymax = Inf, 
                 alpha = 0.2, fill = "red")}
    
    
    graph + geom_point()+
      theme_minimal() + 
      ylab( nom_y(input$province_indicateur[[1]])) +
      xlab("Année") 
    }
  else{
    graph <- donnees_pro() |>
      ggplot(aes(x=date,
                 y = get(input$province_indicateur[[1]])))
    if (names(indicateur_iqa[indicateur_iqa == input$province_indicateur[[1]]]) == "Oui") {
      graph <- graph + annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = 25, 
                                alpha = 0.2, fill = "green")+
        annotate("rect", xmin = -Inf, xmax = Inf, ymin = 25, ymax = 50, 
                 alpha = 0.2, fill = "yellow") +
        annotate("rect", xmin = -Inf, xmax = Inf, ymin = 50, ymax = Inf, 
                 alpha = 0.2, fill = "red")}
      
    graph + geom_point() + 
      theme_minimal() +
      ylab( nom_y(input$province_indicateur[[1]])) +
      xlab("Jour")  +
      xlim(c(as.Date("2015-01-01"),as.Date("2025-12-31")))
  }
})


output$RA_plot <- renderPlot({
  
  if(input$RA_echelle == "an") {
    graph <- donnees_annee |>
      filter(type == "region",
             RA %in% RA_select()) |>
      select(RA, annee, input$RA_indicateur[[1]]) |>
      ggplot()
    
    
    if (names(indicateur_iqa[indicateur_iqa == input$RA_indicateur[[1]]]) == "Oui") {
      graph <- graph + annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = 25, 
                                alpha = 0.2, fill = "green")+
        annotate("rect", xmin = -Inf, xmax = Inf, ymin = 25, ymax = 50, 
                 alpha = 0.2, fill = "yellow") +
        annotate("rect", xmin = -Inf, xmax = Inf, ymin = 50, ymax = Inf, 
                 alpha = 0.2, fill = "red")}
    
    
    
      graph <- graph + geom_point(aes(
        x=annee,
        y=get(input$RA_indicateur[[1]])
      )) + 
      theme_minimal()+
      ylab( nom_y(input$RA_indicateur[[1]])) +
      xlab("Année") +
        xlim(c(2015,2025))
  } else {
    graph <- donnees_jour |>
      filter(type == "region",
             RA %in% RA_select()) |>
      select(RA, date, input$RA_indicateur[[1]]) |>
      ggplot()
    
    if (names(indicateur_iqa[indicateur_iqa == input$RA_indicateur[[1]]]) == "Oui") {
      graph <- graph + annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = 25, 
                                alpha = 0.2, fill = "green")+
        annotate("rect", xmin = -Inf, xmax = Inf, ymin = 25, ymax = 50, 
                 alpha = 0.2, fill = "yellow") +
        annotate("rect", xmin = -Inf, xmax = Inf, ymin = 50, ymax = Inf, 
                 alpha = 0.2, fill = "red")}
    
    
      graph <- graph + geom_point(aes(
        x=date,
        y=get(input$RA_indicateur[[1]])
      )) + 
      theme_minimal()  +
      ylab( nom_y(input$RA_indicateur[[1]])) +
      xlab("Jour")  +
        xlim(c(as.Date("2015-01-01"),as.Date("2025-12-31")))
  }
  
  if(input$RA_mode == "facet") {
    graph + facet_wrap(~factor(RA,
                               labels = names(region_labels[-c(1,17)])[region_labels[-c(1,17)] %in% RA_select()] ),
                       ncol=3  )
  } else {
    graph
  }
}) 
  
  output$station_plot <- renderPlot({
    if(input$station_echelle == "an") {
      graph <- donnees_annee |>
        filter(type == "station",
               id_station %in% input$station_station) |>
        select(id_station, annee, input$station_indicateur[[1]]) |>
        ggplot()
      
      if (names(indicateur_iqa[indicateur_iqa == input$station_indicateur[[1]]]) == "Oui") {
        graph <- graph + annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = 25, 
                 alpha = 0.2, fill = "green")+
          annotate("rect", xmin = -Inf, xmax = Inf, ymin = 25, ymax = 50, 
                   alpha = 0.2, fill = "yellow") +
          annotate("rect", xmin = -Inf, xmax = Inf, ymin = 50, ymax = Inf, 
                   alpha = 0.2, fill = "red")}
        
      graph <- graph + geom_point(aes(
          x=annee,
          y=get(input$station_indicateur[[1]])
        )) + 
        theme_minimal() +
        ylab( nom_y(input$station_indicateur[[1]])) +
        xlab("Année")+
        xlim(c(2015,2025)) 
    } else {
      graph <- donnees_jour |>
        filter(type == "station",
               id_station %in% input$station_station) |>
        select(id_station, date, input$station_indicateur[[1]]) |>
        ggplot()
      
      if (names(indicateur_iqa[indicateur_iqa == input$station_indicateur[[1]]]) == "Oui") {
        graph <- graph + annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = 25, 
                                  alpha = 0.2, fill = "green")+
          annotate("rect", xmin = -Inf, xmax = Inf, ymin = 25, ymax = 50, 
                   alpha = 0.2, fill = "yellow") +
          annotate("rect", xmin = -Inf, xmax = Inf, ymin = 50, ymax = Inf, 
                   alpha = 0.2, fill = "red")}
      
        graph <- graph + geom_point(aes(
          x=date,
          y=get(input$station_indicateur[[1]])
        )) + 
        theme_minimal()  +
        ylab( nom_y(input$station_indicateur[[1]])) +
        xlab("Jour")  +
          xlim(c(as.Date("2015-01-01"),as.Date("2025-12-31")))  
    }
    
    graph
  })
  
  
  


}
# Run the application 
shinyApp(ui = ui, server = server)



