library(shiny)
library(shinybulma)
library(shiny.semantic)
library(dplyr)
library(tidyr)
library(highcharter)
library(bsicons)
library(DT)
library(googlesheets4)
library(shinyjs)
library(zoo)
library(memoise)
library(reactable)
library(officer)
library(htmltools)

gs4_deauth()

komparasi <- read_sheet("https://docs.google.com/spreadsheets/d/18X3TP1XVQdDgGq9j0KIqPV0BZRwgBglOcvuCt70hNcM/edit?usp=sharing")

ui <- fluidPage(

  
  bulmaHero(
    tags$head(
      tags$style(HTML("
        body {
          background-color: #444F3F;
          color: #F7F7F7;
          font-family: 'Helvetica Neue', sans-serif;
          text-align: center;
          height: 100vh;
        }
        h1 {
          font-weight: bold;
          font-size: 2.5em;
        }
        p {
          color: black;
        }
        h3 {
          color: black;
        }
        .display-card {
          display: flex;
          gap: 25px;
          justify-content: center;
          padding: 0 auto !important;
          flex-wrap: wrap;
          width: 100%;
        }
        .feature-card {
          background-color: white;
          color: black;
          border-radius: 30px;
          overflow: hidden;
          width: 100%;
          max-width: 260px;
          flex-shrink: 0;
          box-shadow: 0 4px 15px rgba(0, 0, 0, 0.15);
          flex-direction: column;
          transition: transform 0.3s ease;
        }
        .feature-card:hover {
          transform: translateY(-5px);
          box-shadow: 0 6px 20px rgba(0, 0, 0, 0.2);
        }
        .feature-card img {
          width: 100%;
          height: 180px;
          object-fit: cover;
        }
        .feature-card .content {
          padding: 20px;
          border-radius: 20px;
          flex-grow: 1;
          display: flex;
          flex-direction: column;
          justify-content: space-between;
        }
        .feature-card h3 {
          font-size: 1.5em;
          color: #437057;
          font-weight: 600;
          margin-bottom: 20px;
        }
        .learn-more {
          color: #1a0dab;
          font-weight: bold;
          text-decoration: none;
          align-self: flex-end;
          margin-top: 10px;
        }
        #showModal_milestone, #showModal_activity, #showModal_business, #showModal_material, #showModal_supply, #showModal_peta, #showModal_production {
          background-color: #444F3F;
          color: white;
          border: none;
          border-radius: 20px;
          padding: 10px 20px;
          cursor: pointer;
          transition: background-color 0.3s ease, color 0.3s ease;
        }
        #showModal_milestone:hover, #showModal_activity:hover, #showModal_business:hover, #showModal_material:hover, #showModal_supply:hover, #showModal_peta:hover, #showModal_production:hover {
          background-color: #F7F7F7;
          color: #444F3F;
        }
        .column.is-8 {
          flex: 0 0 66%;
          max-width: 66%;
        }
        .column.is-4 {
          flex: 0 0 34%;
          max-width: 34%;
        }
        .horizontal{
          display: flex;
          justify-content: space-between;
        }
        .reactable {
          background-color: white !important;
        }
      "))
    ),
    br(),
    h1("Biomass General Info"),
    br(),
    br(),
    
    div(class = "display-card",
        
        # Card 1: Milestone Development
        div(class = "feature-card",
            img(src = "https://img2.beritasatu.com/cache/investor/480x310-3/1661822121.png"),
            div(class = "content",
                h3("Milestone"),
                semanticPage(
                  title = "Milestone Development",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_milestone", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_milestone",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Milestone Development"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(uiOutput("milestone1"))), br(),
                          bulmaColumn(class = "column is-12", div(uiOutput("milestone2"))), br(),
                          bulmaColumn(class = "column is-12", div(uiOutput("milestone3")))
                          )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_milestone", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 2: Activity Plan
        div(class = "feature-card",
            img(src = "https://www.alamtri.com/files/news/image/1590/ATA%20Plantation%20&%20Mill.jpg"),
            div(class = "content",
                h3("Activity Plan"),
                semanticPage(
                  title = "Activity Plan",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_activity", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_activity",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Activity Plan"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(uiOutput("activity_plan")))
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_activity", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 3: Business Process
        div(class = "feature-card",
            img(src = "https://media.licdn.com/dms/image/v2/C5603AQFum-lQ67z26g/profile-displayphoto-shrink_200_200/profile-displayphoto-shrink_200_200/0/1560725164953?e=2147483647&v=beta&t=SpLSmyJnFYtRsA6FSmDx4b7w60bUJlemCbHj7ze16lk"),
            div(class = "content",
                h3("Business Process"),
                semanticPage(
                  title = "Business Process",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_business", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_business",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Business Process"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(uiOutput("business_process")))
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_business", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 4: Material Resources
        div(class = "feature-card",
            img(src = "https://www.alamtri.com/files/news/image/808/adaro-service.jpg"),
            div(class = "content",
                h3("Material Resources"),
                semanticPage(
                  title = "Material Resources",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_material", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_material",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Material Resources"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Biomass Resources Potential", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("biomass_resources1")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Land Secure AI", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("biomass_resources2")
                                      )
                          ), br(), 
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Land Secure BC", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("biomass_resources3")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Pelepah Sawit & Karet - Kebun Sawit ATA", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("biomass_resources4")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Planting Wilayah Land Secure AI", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("biomass_resources4")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Pelepah Sawit & Karet - Kebun Sawit ATA", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("biomass_resources5")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Pelepah Sawit & Karet - Kebun Sawit ATA", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("biomass_resources6")
                                      )
                          )
                          
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_material", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 5: Supply & Demand
        div(class = "feature-card",
            img(src = "https://adaroindonesia.com/files/slide/image/12/Tentang-Kami-AAI.jpg"),
            div(class = "content",
                h3("Supply & Demand"),
                semanticPage(
                  title = "Supply & Demand",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_supply", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_supply",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Supply & Demand"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Pemenuhan Demand MSW", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("supply1")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Pemenuhan Demand RLI", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("supply2")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Rencana Panen dan Produksi", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("supply3")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Biomass Resources Potential", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("supply4")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Pemenuhan Demand MSW", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("supply5"), br(),
                                          uiOutput("supply6"), br(),
                                          reactableOutput("supply7")
                                      )
                          )
                          
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_supply", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 6: Peta Lokasi
        div(class = "feature-card",
            img(src = "https://adaroindonesia.com/files/slide/image/8/Adaro%20Andalan%20Indonesia%20AAI%20Website%20Inside%20Header%202024%20-%20Tentang%20Kami.jpg"),
            div(class = "content",
                h3("Peta Lokasi"),
                semanticPage(
                  title = "Peta Lokasi",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_peta", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_peta",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Peta Lokasi"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Penanaman Area Land Secure", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("peta1")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Penanaman Kebun ATA Tanjung", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("peta2")
                                      )
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_peta", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 7: Production Delivery
        div(class = "feature-card",
            img(src = "https://img2.beritasatu.com/cache/investor/480x310-3/1661822121.png"),
            div(class = "content",
                h3("Production Delivery"),
                semanticPage(
                  title = "Production Delivery",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_production", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_production",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Production Delivery"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Estimasi jarak dan Rencana Wood Chip", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("delivery1")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Ilustrasi Produksi", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("delivery2")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Wood Pellet Process", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("delivery3")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Transportasi Plant ke MSW/TPI", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("delivery4")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Milestone Development", style = "color: #000; margin-bottom: 20px;"),
                                          uiOutput("delivery5")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Perbandingan Properties", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("delivery6")
                                      )
                          )
                        ), br(),
                        bulmaColumn(class = "column is-12", 
                                    div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                        h4("Perbandingan Tanaman Biomass", style = "color: #000; margin-bottom: 20px;"),
                                        uiOutput("delivery7")
                                    )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_production", "Close", style = "float: right;")
                    )
                  )
                )
            )
        )
    )
  )
)

server <- function(input, output, session) {

  observeEvent(input$showModal_milestone, {
    shinyjs::runjs("$('#myModal_milestone').modal('show');")
  })
  observeEvent(input$closeModal_milestone, {
    shinyjs::runjs("$('#myModal_milestone').modal('hide');")
  })

  observeEvent(input$showModal_activity, {
    shinyjs::runjs("$('#myModal_activity').modal('show');")
  })
  observeEvent(input$closeModal_activity, {
    shinyjs::runjs("$('#myModal_activity').modal('hide');")
  })

  observeEvent(input$showModal_business, {
    shinyjs::runjs("$('#myModal_business').modal('show');")
  })
  observeEvent(input$closeModal_business, {
    shinyjs::runjs("$('#myModal_business').modal('hide');")
  })

  observeEvent(input$showModal_material, {
    shinyjs::runjs("$('#myModal_material').modal('show');")
  })
  observeEvent(input$closeModal_material, {
    shinyjs::runjs("$('#myModal_material').modal('hide');")
  })

  observeEvent(input$showModal_supply, {
    shinyjs::runjs("$('#myModal_supply').modal('show');")
  })
  observeEvent(input$closeModal_supply, {
    shinyjs::runjs("$('#myModal_supply').modal('hide');")
  })

  observeEvent(input$showModal_peta, {
    shinyjs::runjs("$('#myModal_peta').modal('show');")
  })
  observeEvent(input$closeModal_peta, {
    shinyjs::runjs("$('#myModal_peta').modal('hide');")
  })
  
  observeEvent(input$showModal_production, {
    shinyjs::runjs("$('#myModal_production').modal('show');")
  })
  observeEvent(input$closeModal_production, {
    shinyjs::runjs("$('#myModal_production').modal('hide');")
  })

  output$milestone1 <- renderUI({
    tags$img(
      src = "milestone_dev1.png", 
      alt = "milestone1", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$milestone2 <- renderUI({
    tags$img(
      src = "milestone_dev2.png", 
      alt = "milestone2", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$milestone3 <- renderUI({
    tags$img(
      src = "milestone_dev3.png", 
      alt = "milestone3", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$activity_plan <- renderUI({
    tags$img(
      src = "activity_plan.png", 
      alt = "activity_plan", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$business_process <- renderUI({
    tags$img(
      src = "business_process.png", 
      alt = "business_process", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$biomass_resources1 <- renderUI({
    tags$img(
      src = "biomass_resources1.png", 
      alt = "biomass_resources1", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$biomass_resources2 <- renderUI({
    tags$img(
      src = "biomass_resources2.png", 
      alt = "biomass_resources2", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$biomass_resources3 <- renderUI({
    tags$img(
      src = "biomass_resources3.png", 
      alt = "biomass_resources3", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$biomass_resources4 <- renderUI({
    tags$img(
      src = "biomass_resources4.png", 
      alt = "biomass_resources4", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$biomass_resources5 <- renderUI({
    tags$img(
      src = "biomass_resources5.png", 
      alt = "biomass_resources5", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$biomass_resources6 <- renderUI({
    tags$img(
      src = "biomass_resources6.png", 
      alt = "biomass_resources6", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$supply1 <- renderUI({
    tags$img(
      src = "sd1.png", 
      alt = "sd1", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$supply2 <- renderUI({
    tags$img(
      src = "sd2.png", 
      alt = "sd2", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$supply3 <- renderUI({
    tags$img(
      src = "sd3.png", 
      alt = "sd3", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$supply4 <- renderUI({
    tags$img(
      src = "sd4.png", 
      alt = "sd4", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$supply5 <- renderUI({
    tags$img(
      src = "sd5.png", 
      alt = "sd5", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$supply6 <- renderUI({
    tags$img(
      src = "sd6.png", 
      alt = "sd6", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$supply7 <- renderUI({
    tags$img(
      src = "sd7.png", 
      alt = "sd7", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$peta1 <- renderUI({
    tags$img(
      src = "peta1.png", 
      alt = "peta1", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$peta2 <- renderUI({
    tags$img(
      src = "peta2.png", 
      alt = "peta2", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$delivery1 <- renderUI({
    tags$img(
      src = "delivery1.png", 
      alt = "delivery1", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$delivery2 <- renderUI({
    tags$img(
      src = "delivery2.png", 
      alt = "delivery2", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$delivery3 <- renderUI({
    tags$img(
      src = "delivery3.png", 
      alt = "delivery3", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$delivery4 <- renderUI({
    tags$img(
      src = "delivery4.png", 
      alt = "delivery4", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$delivery5 <- renderUI({
    tags$img(
      src = "delivery5.png", 
      alt = "delivery5", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$delivery7 <- renderUI({
    tags$img(
      src = "delivery7.png", 
      alt = "delivery7", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$delivery6 <- renderReactable({
    reactable(
      komparasi,
      striped = FALSE,
      bordered = FALSE,
      searchable = TRUE,
      highlight = TRUE,
      pagination = FALSE,
      defaultColDef = colDef(
        align = "center",
        style = list(
          background = "white",
          color = "black"
        )
      ),
      columns = list(
        Parameters = colDef(
          headerStyle = list(
            background = "#90C966",
            color = "black",
            fontWeight = "600"
          )
        ),
        Units = colDef(
          headerStyle = list(
            background = "#90C966",
            color = "black",
            fontWeight = "600"
          )
        ),
        Basis = colDef(
          headerStyle = list(
            background = "#90C966",
            color = "black",
            fontWeight = "600"
          )
        ),
        `Standar MSW` = colDef(
          headerStyle = list(
            background = "#90C966",
            color = "black",
            fontWeight = "600"
          )
        ),
        `SNI Premium` = colDef(
          headerStyle = list(
            background = "#90C966",
            color = "black",
            fontWeight = "600"
          )
        ),
        `SNI Standar` = colDef(
          headerStyle = list(
            background = "#90C966",
            color = "black",
            fontWeight = "600"
          )
        ),
        `SNI Utilitas` = colDef(
          headerStyle = list(
            background = "#90C966",
            color = "black",
            fontWeight = "600"
          )
        ),
        Kaliandra = colDef(
          headerStyle = list(
            background = "#FFFF00",
            color = "black",
            fontWeight = "600"
          )
        ),
        `Gamal*` = colDef(
          headerStyle = list(
            background = "#FFFF00",
            color = "black",
            fontWeight = "600"
          )
        ),
        `Akasia*` = colDef(
          headerStyle = list(
            background = "#FFFF00",
            color = "black",
            fontWeight = "600"
          )
        ),
        Karet = colDef(
          headerStyle = list(
            background = "#FFFF00",
            color = "black",
            fontWeight = "600"
          )
        ),
        Sengon = colDef(
          headerStyle = list(
            background = "#FFFF00",
            color = "black",
            fontWeight = "600"
          )
        ),
        `Pelepah Sawit` = colDef(
          headerStyle = list(
            background = "#FFFF00",
            color = "black",
            fontWeight = "600"
          )
        ),
        `Bamboo*` = colDef(
          headerStyle = list(
            background = "#FFFF00",
            color = "black",
            fontWeight = "600"
          )
        ),
        `Sorgum*` = colDef(
          headerStyle = list(
            background = "#FFFF00",
            color = "black",
            fontWeight = "600"
          )
        )
      ),
      theme = reactableTheme(
        tableStyle = list(borderCollapse = "collapse"),
        inputStyle = list(color = "black"),
        paginationStyle = list(color = "black"),
        pageButtonStyle = list(color = "black")
      )
    )
  })
  
}

shinyApp(ui, server)