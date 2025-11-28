library(shiny)
library(dplyr)
library(ggplot2)
library(DT)
library(plotly)
library(patchwork)
library(shinythemes)


####importation de la base
dfff <- read.csv("C:/Users/hp/Desktop/DATASCIENCE/VUZIALISATION/Projet/shiny/dfff.csv")

dfff$date <- as.POSIXct(dfff$date, format = "%Y-%m-%d", tz = "UTC")
dfff <- as.data.frame(dfff) 

### chargeement des données geographiques
niger_region <- read_sf("C:/Users/hp/Desktop/DATASCIENCE/VUZIALISATION/Projet/shape/Régions_Niger_2018.shp")

#### id pour la jointure
niger_region <- 
  niger_region |> 
  mutate(region_id = row.names(niger_departments))

dfff <- 
  dfff |> 
  mutate(region_id = region)

dfff$region_id <- recode(dfff$region_id,
                         "Agadez" = "1",
                         "Diffa" = "2",
                         "Dosso" = "3",
                         "Maradi" = "4",
                         "Niamey" = "5",
                         "Tahoua" = "6",
                         "Tillaberi" = "7",
                         "Zinder" = "8",
)

###base pour la carte
dpt2 <- inner_join(niger_departments,dfff,by="region_id")

# User Interface
ui <- fluidPage(
  theme = shinytheme("journal"),
  h1("Projet visualisation"),
  h4("Mahamane Galadima Djibo Abdoul Aziz"),
  sidebarLayout(
    # Menu latéral pour les entrées
    sidebarPanel(
      selectInput("maladie", "Choisir une maladie", choices = maladie),
      selectInput("var_num", "Choisir une variable numérique", names(select(dfff, where(is.numeric)))),
      selectInput("var_cat", "Choisir une variable catégorielle", names(select(dfff, where(is.character)))),
      sliderInput("slider1", "Set value", min = 1, max = 24, value = 1),
    ),
    
    # Menu principal pour les sorties
    mainPanel(
      tabsetPanel(
        tabPanel("Data", DTOutput("data")),
        tabPanel("Data_viz", DTOutput("data_viz")),
        tabPanel("Information sur la base", verbatimTextOutput("str")),
        tabPanel("Statistiques", verbatimTextOutput("summary")),
        tabPanel("Graphiques", plotOutput("histo")),
        tabPanel("Évolution", plotOutput("evo")),
        tabPanel("Nuage des points",
                 selectInput("var_1", "Choisir une variable numérique 1", names(select(dfff, where(is.numeric)))),
                 selectInput("var_2", "Choisir une variable numérique 2", names(select(dfff, where(is.numeric)))),
                 plotOutput("scta")),
        tabPanel("Évolution par région", plotOutput("evo_region")),
        tabPanel("Évolution Cas et Décès", 
                 selectInput("cas", "Maladie_cas", names(select(dfff, ends_with("cas")))),
                 selectInput("deces", "Maladie_deces", names(select(dfff, ends_with("deces")))),
                 plotOutput("evo_cd")),
        tabPanel("Carte interactive", plotlyOutput("carte"))
      )
    )
  )
)

# Backend Server
server <- function(input, output) {
  # Réactivité
  filtered_data <- reactive({
    dfff %>%
      filter(periode <= input$slider1)
  })
  
  data_geo <- reactive({
    dfff %>%
      select(contains(input$maladie))
  })
  
  # Bases de données
  output$data <- renderDT({
    filtered_data()
  })
  
  output$data_viz <- renderDT({
    data_geo()
  })
  
  # Info sur la base
  output$str <- renderPrint({
    str(dfff)
  }) 
  
  # Résumé statistiques
  output$summary <- renderPrint({
    summary(dfff)
  }) 
  
  # Histogramme
  output$histo <- renderPlot({
    hist <- ggplot(dfff, aes(x = dfff[, input$var_num] )) +
      geom_histogram(binwidth = 5, fill="skyblue", color="black") +
      labs(title = input$colonne) +
      theme_minimal()
    
    bar <- ggplot(dfff, aes(x = dfff[, input$var_cat], y = dfff[, input$var_num])) +
      geom_bar(stat = "identity", aes(fill = dfff[, input$var_cat])) +
      labs(
        title = "Price by Category",
        x = input$var_cat,
        y = input$var_num
      ) +
      theme_minimal()
    
    pie <- ggplot(dfff, aes(x = " ", y = dfff[, input$var_cat])) +
      geom_bar(stat = "identity", aes(fill = dfff[, input$var_cat])) +
      labs(
        title = "Price by Category"
      ) + 
      coord_polar(theta = "y") +
      theme_void() +
      theme_minimal()
    
    (hist + pie) / bar
  })
  
  # Évolution
  output$evo <- renderPlot({
    ggplot(filtered_data(), aes(x = date, y = filtered_data()[, input$var_num])) +
      geom_smooth(color = "blue") +
      labs(
        title = "Price by Category",
        x = "Semaine",
        y = input$var_num
      ) +
      theme_minimal()
  })
  
  correlation <- reactive(cor( x=dfff[, input$var_1],  y=dfff[, input$var_2], method = "pearson"))
  
  # Nuage des points
  output$scta <- renderPlot({
    ggplot(dfff) + aes(x= dfff[, input$var_1], y= dfff[, input$var_2]) +
      geom_point(aes(color = dfff[, input$var_num])) + 
      scale_color_gradient(low="red", high="yellow") +
      labs(title = paste("La corrélation entre", input$var_2, "et", input$var_2 ,"est ", round(correlation(), 2)))
  }) 
  
  # Graphiques par région
  output$evo_region <- renderPlot({
    a <- ggplot(filtered_data()) +
      aes(x=date, y = filtered_data()[, input$var_num], group=region, color = filtered_data()[, input$var_cat]) +
      geom_smooth() +
      theme_minimal()
    
    b <- ggplot(filtered_data()) +
      aes(x=date, y = filtered_data()[, input$var_num], color = filtered_data()[, input$var_cat]) +
      geom_smooth() +
      facet_wrap(~region, nrow=2) +
      theme_minimal()
    
    a / b
  })
  
  # Cas et Décès
  output$evo_cd <- renderPlot({
    ggplot(filtered_data()) + aes(x=date) +
      geom_smooth(aes(y = filtered_data()[, input$cas], color = "Cas")) +
      geom_smooth(aes(y = filtered_data()[, input$deces], color = "Décès")) +
      labs(x="Date", y = "Taux", color = "Légende") +
      theme_bw()
  }) 
  
  # Carte interactive
  output$carte <- renderPlotly({
    d <- ggplot() + geom_sf(data = dpt2, aes(fill = dfff[, input$var_num])) +
      facet_wrap(~date(), nrow = 1) +
      scale_fill_gradient(low="white", high="brown") + theme_bw()
    
    ggplotly(d)
  })
}

# Lancer l'application
shinyApp(ui = ui, server = server)
