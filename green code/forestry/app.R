library(shiny)
library(shinybulma)
library(shiny.semantic)
library(dplyr)
library(highcharter)
library(bsicons)
library(DT)
library(googlesheets4)
library(shinyjs)
library(zoo)
library(reactable)

gs4_deauth()
forestry_data <- read_sheet("https://docs.google.com/spreadsheets/d/1_NGu8hnpr4GdeP_-bmFRyxwi3IqjRWfeZXc6ye-sKyQ/edit?usp=sharing")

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
        #showModal_asset_forestry, #showModal_area, #showModal_business_process, #showModal_mitigasi {
          background-color: #444F3F;
          color: white;
          border: none;
          border-radius: 20px;
          padding: 10px 20px;
          cursor: pointer;
          transition: background-color 0.3s ease, color 0.3s ease;
        }
        #showModal_asset_forestry:hover, #showModal_area:hover, #showModal_business_process:hover, #showModal_mitigasi:hover {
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
        }
        .reactable {
          background-color: white !important;
        }
      "))
    ),
    br(),
    h1("Forestry Asset General Info"),
    br(),
    br(),
    
    div(class = "display-card",
        # Card 1: Asset Forestry
        div(class = "feature-card",
            img(src = "https://www.cfr.msstate.edu/img/home/cfr-forestry.jpg"),
            div(class = "content",
                h3("Asset Forestry"),
                semanticPage(
                  title = "asset_forestry",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_asset_forestry", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_asset_forestry",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Asset Forestry"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", 
                                      div(reactableOutput("forestry_content"))
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_asset_forestry", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 2: Area
        div(class = "feature-card",
            img(src = "https://cdn.prod.website-files.com/66b08e9ac816df76ceba1aab/66b08e9ac816df76ceba1e2f_article-....webp"),
            div(class = "content",
                h3("Area"),
                semanticPage(
                  title = "area",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_area", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_area",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Area"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(uiOutput("picture_area"))
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_area", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 3: Project Status
        div(class = "feature-card",
            img(src = "https://www.brightwork.com/wp-content/uploads/people-discuss-about-graphs-and-rates-3184292.jpg"),
            div(class = "content",
                h3("Project Status"),
                semanticPage(
                  title = "business_process",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_business_process", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_business_process",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Project Status"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(uiOutput("picture_business"))
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_business_process", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 4: Mitigasi
        div(class = "feature-card",
            img(src = "https://www.dunia-energi.com/wp-content/uploads/2012/11/Adaro-Oke-web.jpg"),
            div(class = "content",
                h3("Mitigasi"),
                semanticPage(
                  title = "mitigasi",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_mitigasi", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_mitigasi",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Mitigasi"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(uiOutput("mitigasi"))
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_mitigasi", "Close", style = "float: right;")
                    )
                  )
                )
            )
        )
    )
  )
)

server <- function(input, output, session) {
  
  observeEvent(input$showModal_asset_forestry, {
    shinyjs::runjs("$('#myModal_asset_forestry').modal('show');")
  })
  observeEvent(input$closeModal_asset_forestry, {
    shinyjs::runjs("$('#myModal_asset_forestry').modal('hide');")
  })
  
  observeEvent(input$showModal_area, {
    shinyjs::runjs("$('#myModal_area').modal('show');")
  })
  observeEvent(input$closeModal_area, {
    shinyjs::runjs("$('#myModal_area').modal('hide');")
  })
  
  observeEvent(input$showModal_business_process, {
    shinyjs::runjs("$('#myModal_business_process').modal('show');")
  })
  observeEvent(input$closeModal_business_process, {
    shinyjs::runjs("$('#myModal_business_process').modal('hide');")
  })
  
  observeEvent(input$showModal_mitigasi, {
    shinyjs::runjs("$('#myModal_mitigasi').modal('show');")
  })
  observeEvent(input$closeModal_mitigasi, {
    shinyjs::runjs("$('#myModal_mitigasi').modal('hide');")
  })
  
  #card 1
  output$forestry_content <- renderReactable({
    reactable(
      forestry_data,
      striped = FALSE,
      bordered = FALSE,
      highlight = TRUE,
      searchable = TRUE,
      pagination = FALSE,
      defaultExpanded = TRUE,
      defaultColDef = colDef(
        align = "center",
        style = list(
          background = "white",
          color = "black"),
        footer = function(values) {
          ""
        },
        cell = function(value) {
          if (inherits(value, c("POSIXct", "POSIXt", "Date"))) {
            format(value, "%Y-%m-%d")
          } else {
            value
          }
        }
      ),
      columns = list(
        "Luas (Ha)" = colDef(
          align = "center",
          style = list(background = "white", color = "black"),
          footer = function(values) {
            total <- sum(as.numeric(values), na.rm = TRUE)
            format(total, big.mark = ",", scientific = FALSE)
          }
        ),
        "Potensi Carbon (TCO2e/ Tahun)" = colDef(
          align = "center", 
          style = list(background = "white", color = "black"),
          footer = function(values) {
            total <- sum(as.numeric(values), na.rm = TRUE)
            format(total, big.mark = ",", scientific = FALSE)
          }
        )
      ),
      theme = reactableTheme(
        headerStyle = list(
          background = "#3C7D22",    
          color = "white",
          fontWeight = "600",
          textAlign = "center",
          "padding-top" = "8px",
          "padding-bottom" = "8px"
        ),
        footerStyle = list(
          background = "#f5f5f5",
          color = "#333",
          fontWeight = "bold",
          textAlign = "center",
          borderTop = "1px solid #000000"
        ),
        tableStyle = list(borderCollapse = "collapse"),
        inputStyle = list(color = "black")
      )
    )
  })
  
  # Card 2
  output$picture_area <- renderUI({
    tags$img(
      src = "unit_forestry.png", 
      alt = "unit_forestry", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  # Card 3
  output$picture_business <- renderUI({
    tags$img(
      src = "carbon_trade.png", 
      alt = "carbon_trade", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  # Card 4
  output$mitigasi <- renderUI({
    tags$img(
      src = "mitigasi.png", 
      alt = "mitigasi", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
}

shinyApp(ui, server)