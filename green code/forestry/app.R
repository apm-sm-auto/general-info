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
forestry_data <- read_sheet("https://docs.google.com/spreadsheets/d/1_NGu8hnpr4GdeP_-bmFRyxwi3IqjRWfeZXc6ye-sKyQ/edit?usp=sharing", sheet = "Asset")

ui <- fluidPage(
  
  bulmaHero(
    tags$head(
      tags$style(HTML("
        body {
          background: linear-gradient(135deg, #3A4436 0%, #444F3F 50%, #4F5B48 100%);
          color: #F7F7F7;
          font-family: 'Helvetica Neue', sans-serif;
          text-align: center;
          min-height: 100vh;
        }

        @keyframes fadeInUp {
          from {
            opacity: 0;
            transform: translateY(30px);
          }
          to {
            opacity: 1;
            transform: translateY(0);
          }
        }

        @keyframes fadeInDown {
          from { opacity: 0; transform: translateY(-20px); }
          to { opacity: 1; transform: translateY(0); }
        }

        h1 {
          font-weight: bold;
          font-size: 2.5em;
          animation: fadeInDown 0.8s ease-out;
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
          box-shadow: 0 8px 25px rgba(0, 0, 0, 0.2);
          flex-direction: column;
          transition: transform 0.35s cubic-bezier(0.34, 1.56, 0.64, 1), box-shadow 0.35s ease;
          animation: fadeInUp 0.6s ease-out backwards;
        }
        .display-card .feature-card:nth-child(1) { animation-delay: 0.05s; }
        .display-card .feature-card:nth-child(2) { animation-delay: 0.2s; }
        .display-card .feature-card:nth-child(3) { animation-delay: 0.35s; }
        .display-card .feature-card:nth-child(4) { animation-delay: 0.5s; }
        .feature-card:hover {
          transform: translateY(-10px) scale(1.02);
          box-shadow: 0 14px 30px rgba(0, 0, 0, 0.3);
        }
        .feature-card img {
          width: 100%;
          height: 180px;
          object-fit: cover;
          transition: transform 0.5s ease;
        }
        .feature-card:hover img {
          transform: scale(1.08);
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
          position: relative;
          overflow: hidden;
          background-color: #444F3F;
          color: white;
          border: none;
          border-radius: 20px;
          padding: 10px 20px;
          cursor: pointer;
          transition: background-color 0.3s ease, color 0.3s ease, transform 0.2s ease;
        }
        #showModal_asset_forestry::before, #showModal_area::before,
        #showModal_business_process::before, #showModal_mitigasi::before {
          content: '';
          position: absolute;
          top: 0; left: -75%;
          width: 50%; height: 100%;
          background: linear-gradient(120deg, transparent, rgba(255,255,255,0.4), transparent);
          transform: skewX(-20deg);
          transition: left 0.5s ease;
        }
        #showModal_asset_forestry:hover, #showModal_area:hover,
        #showModal_business_process:hover, #showModal_mitigasi:hover {
          background-color: #F7F7F7;
          color: #444F3F;
          transform: translateY(-2px);
        }
        #showModal_asset_forestry:hover::before, #showModal_area:hover::before,
        #showModal_business_process:hover::before, #showModal_mitigasi:hover::before {
          left: 130%;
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
        .ui.modal {
          animation: modalPopIn 0.35s ease-out;
        }
        .actions {
          display: flex;
          justify-content: flex-end;
          padding: 15px 20px !important;
        }
        .actions .ui.button {
          background-color: #444F3F !important;
          color: white !important;
          border: none;
          border-radius: 20px;
          padding: 10px 30px;
          min-width: 120px;
          text-align: center;
          cursor: pointer;
          transition: background-color 0.3s ease, color 0.3s ease, transform 0.2s ease;
        }
        .actions .ui.button:hover {
          background-color: #F7F7F7 !important;
          color: #444F3F !important;
          transform: translateY(-2px);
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
            img(src = "https://images.ctfassets.net/citn2sn5tdjr/6W0JQlTbFenCQJifoXbjM4/9e65ebf2f7cc5bbd828733d2be21c5f7/Inline-SupplyChain-ForestOperations-tabs-_carousel-1262x708.webp?f=center&w=640&q=95&fm=webp"),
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
                      div(class = "ui button", id = "closeModal_asset_forestry", "Close")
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
                      div(class = "ui button", id = "closeModal_area", "Close")
                    )
                  )
                )
            )
        ),
        
        # Card 3: Project Status
        div(class = "feature-card",
            img(src = "https://lh3.googleusercontent.com/d/1CcI2cfPJ878b2EtLiWfzTziN_BtE46in"),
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
                      div(class = "ui button", id = "closeModal_business_process", "Close")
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
                      div(class = "ui button", id = "closeModal_mitigasi", "Close")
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
    shinyjs::runjs("$('#myModal_asset_forestry').modal({transition: 'scale', duration: 300}).modal('show');")
  })
  observeEvent(input$closeModal_asset_forestry, {
    shinyjs::runjs("$('#myModal_asset_forestry').modal('hide');")
  })
  
  observeEvent(input$showModal_area, {
    shinyjs::runjs("$('#myModal_area').modal({transition: 'scale', duration: 300}).modal('show');")
  })
  observeEvent(input$closeModal_area, {
    shinyjs::runjs("$('#myModal_area').modal('hide');")
  })
  
  observeEvent(input$showModal_business_process, {
    shinyjs::runjs("$('#myModal_business_process').modal({transition: 'scale', duration: 300}).modal('show');")
  })
  observeEvent(input$closeModal_business_process, {
    shinyjs::runjs("$('#myModal_business_process').modal('hide');")
  })
  
  observeEvent(input$showModal_mitigasi, {
    shinyjs::runjs("$('#myModal_mitigasi').modal({transition: 'scale', duration: 300}).modal('show');")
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
      src = "https://lh3.googleusercontent.com/d/1uF_e09FupBxh2wzLVo8Zz4_bD8Jj4wDQ", 
      alt = "unit_forestry", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  # Card 3
  output$picture_business <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1bWPrXlYxtyZ3d9AnpfflkyAoqK8NvN_A", 
      alt = "carbon_trade", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  # Card 4
  output$mitigasi <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1xjnY2Ck7XmGxxBzLpCRIjp7pSTnxCifN", 
      alt = "mitigasi", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
}

shinyApp(ui, server)
