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

asset_list <- read_sheet("https://docs.google.com/spreadsheets/d/1hGe2oU5oKtJNVkTs_oRl3Xb7ZXTknN-gCTN-e8rVglw/edit?usp=sharing")

image_data <- data.frame(
  asset_name = c("Jembatan POP / Paringin Overpass", "Jembatan POP / Paringin Overpass",
                 "Jembatan Tabalong", "Jembatan Tabalong", "Jembatan Tabalong", "Jembatan Tabalong",
                 "Fasilitas Intermediate Stockpile KM72 (ISP 72)",
                 "Workshop Fuel Transporter KM 38", "Workshop Fuel Transporter KM 38",
                 "Kantor Induksi", "Kantor Induksi",
                 "Container AWP", "Container AWP", "Container AWP", "Container AWP",
                 "Office MBP Mantuil", "Office MBP Mantuil", "Office MBP Mantuil", "Office MBP Mantuil",
                 "Office ATW Bandung", "Office ATW Bandung", "Office ATW Bandung", "Office ATW Bandung",
                 "Pos Shelter dan Container ATS1"),
  image_file = c("pop1.jpg", "pop2.jpg",
                 "tabalong1.jpg", "tabalong2.jpg", "tabalong3.jpg", "tabalong4.jpg",
                 "isp72.jpg",
                 "km38_1.jpg", "km38_2.jpg",
                 "induksi1.jpg", "induksi2.jpg",
                 "awp1.jpg", "awp2.jpg", "awp3.jpg", "awp4.jpg",
                 "mantuil1.jpg", "mantuil2.jpg", "mantuil3.png", "mantuil4.png",
                 "atw1.jpg", "atw2.jpg", "atw3.jpg", "atw4.jpg",
                 "")
)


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
        #showModal_list_aset, #showModal_image_aset{
          background-color: #444F3F;
          color: white;
          border: none;
          border-radius: 20px;
          padding: 10px 20px;
          cursor: pointer;
          transition: background-color 0.3s ease, color 0.3s ease;
        }
        #showModal_list_aset:hover, #showModal_image_aset:hover {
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
        .image-gallery {
          display: grid;
          grid-template-columns: repeat(auto-fit, minmax(300px, 1fr));
          gap: 20px;
          padding: 20px;
        }
        .image-item {
          background: white;
          border-radius: 10px;
          overflow: hidden;
          box-shadow: 0 4px 8px rgba(0,0,0,0.1);
          transition: transform 0.3s ease;
        }
        .image-item:hover {
          transform: scale(1.02);
        }
        .image-item img {
          width: 100%;
          height: auto;
          object-fit: cover;
        }
      "))
    ),
    br(),
    h1("General Information"),
    br(),
    br(),
    
    div(class = "display-card",
        # Card 1: List Aset
        div(class = "feature-card",
            img(src = "https://images.bloombergtechnoz.com/data/2023/02/image-20230201133417.jpg"),
            div(class = "content",
                h3("List Aset"),
                semanticPage(
                  title = "list_aset",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_list_aset", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_list_aset",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "List Aset"),
                    div(class = "content",
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(class = "box", reactableOutput("list_aset")))
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_list_aset", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 2: image aset
        div(class = "feature-card",
            img(src = "tabalong1.jpg"),
            div(class = "content",
                h3("Gambar Aset"),
                semanticPage(
                  title = "image_aset",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_image_aset", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_image_aset",
                    style = "min-width: 90%; margin-left: auto !important; margin-right: auto !important; top: 5% !important;",
                    div(class = "header", "Gambar Aset"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12",
                                      tags$style(HTML("
                                        #asset_filter {
                                          color: black;
                                        }
                                      ")),
                                      selectInput("asset_filter", label = NULL,
                                                  choices = c("Jembatan POP / Paringin Overpass",
                                                              "Jembatan Tabalong", 
                                                              "Fasilitas Intermediate Stockpile KM72 (ISP 72)",
                                                              "Workshop Fuel Transporter KM 38",
                                                              "Kantor Induksi",
                                                              "Container AWP",
                                                              "Office MBP Mantuil",
                                                              "Office ATW Bandung",
                                                              "Pos Shelter dan Container ATS1"),
                                                  width = "100%")
                          )
                        ),
                        br(),
                        conditionalPanel(
                          condition = "input.asset_filter != ''",
                          bulmaColumns(
                            bulmaColumn(class = "column is-12",
                                        uiOutput("image_gallery")
                            )
                          )
                        ),
                        conditionalPanel(
                          condition = "input.asset_filter == ''",
                          div(style = "text-align: center; padding: 50px; background: #f8f9fa; border-radius: 10px;",
                              h3("Pilih asset untuk melihat gambar", style = "color: #7f8c8d;"))
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_image_aset", "Close", style = "float: right;")
                    )
                  )
                )
            )
        )
        
    )
  )
)

server <- function(input, output, session) {
  
  observeEvent(input$showModal_list_aset, {
    shinyjs::runjs("$('#myModal_list_aset').modal('show');")
  })
  observeEvent(input$closeModal_list_aset, {
    shinyjs::runjs("$('#myModal_list_aset').modal('hide');")
  })
  
  observeEvent(input$showModal_image_aset, {
    shinyjs::runjs("$('#myModal_image_aset').modal('show');")
  })
  observeEvent(input$closeModal_image_aset, {
    shinyjs::runjs("$('#myModal_image_aset').modal('hide');")
  })
  
  output$list_aset <- renderReactable({
    reactable(
      asset_list,
      striped = FALSE,
      bordered = FALSE,
      searchable = FALSE,
      highlight = TRUE,
      pagination = TRUE,
      defaultColDef = colDef(
        align = "center",
        style = list(
          background = "white",
          color = "black"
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
        tableStyle = list(borderCollapse = "collapse"),
        inputStyle = list(color = "black"),
        paginationStyle = list(color = "black"),
        pageButtonStyle = list(color = "black")
      )
    )
  })
  
  output$image_gallery <- renderUI({
    req(input$asset_filter)
    
    images <- filter(image_data, asset_name == input$asset_filter)
    
    if (nrow(images) == 0) {
      return(div(style = "text-align: center; padding: 50px;", 
                 h3("Tidak ada gambar tersedia", style = "color: #7f8c8d;")))
    }
    
    image_items <- lapply(1:nrow(images), function(i) {
      div(class = "image-item",
          img(src = images$image_file[i])
      )
    })
    
    div(class = "image-gallery", image_items)
  })
  
}

shinyApp(ui, server)