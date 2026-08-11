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
library(memoise)
library(reactable)
library(officer)
library(htmltools)

gs4_deauth()

SHEET_URL <- "https://docs.google.com/spreadsheets/d/1kQCuGbRuChqsHzYqAKStk5B-Z_vwB7oOrbBEy3M3fCw/edit?usp=sharing"

load_layout_data <- memoise(function() read_sheet(SHEET_URL, sheet = "layout"))
load_klasifikasi_1_data <- memoise(function() read_sheet(SHEET_URL, sheet = "klasifikasi 1"))
load_klasifikasi_2_data <- memoise(function() read_sheet(SHEET_URL, sheet = "klasifikasi 2"))
load_feeding_data <- memoise(function() read_sheet(SHEET_URL, sheet = "feeding"))
load_luas_kandang_data <- memoise(function() read_sheet(SHEET_URL, sheet = "luas kandang"))
load_standard_manure_data <- memoise(function() read_sheet(SHEET_URL, sheet = "standard manure"))
load_vaksin_data <- memoise(function() read_sheet(SHEET_URL, sheet = "vaksin"))
load_pastura_data <- memoise(function() read_sheet(SHEET_URL, sheet = "pastura - lokasi"))
load_kapasitas_pop_data <- memoise(function() read_sheet(SHEET_URL, sheet = "kapasitas produksi POP"))
load_komposisi_pop_data <- memoise(function() read_sheet(SHEET_URL, sheet = "komposisi POP"))
load_izin_pop_data <- memoise(function() read_sheet(SHEET_URL, sheet = "izin edar POP"))
load_perbandingan_pop_data <- memoise(function() read_sheet(SHEET_URL, sheet = "pupuk kandang vs POP"))
load_manfaat_pop_data <- memoise(function() read_sheet(SHEET_URL, sheet = "manfaat POP"))
load_kapasitas_poc_data <- memoise(function() read_sheet(SHEET_URL, sheet = "kapasitas POC"))
load_komposisi_poc_data <- memoise(function() read_sheet(SHEET_URL, sheet = "komposisi POC"))
load_izin_poc_data <- memoise(function() read_sheet(SHEET_URL, sheet = "izin edar POC"))
load_manfaat_poc_data <- memoise(function() read_sheet(SHEET_URL, sheet = "manfaat POC"))
load_kapasitas_produksi_data <- memoise(function() read_sheet(SHEET_URL, sheet = "mh_kapasitas produksi"))
load_komposisi_material_data <- memoise(function() read_sheet(SHEET_URL, sheet = "mh_komposisi material"))
load_after_nursery_data <- memoise(function() read_sheet(SHEET_URL, sheet = "nursery_after"))
load_komposisi_media_data <- memoise(function() read_sheet(SHEET_URL, sheet = "nursery_komposisi"))
load_penyiraman_data <- memoise(function() read_sheet(SHEET_URL, sheet = "nursery_penyiraman"))
load_pemupukan_data <- memoise(function() read_sheet(SHEET_URL, sheet = "nursery_pemupukan"))
load_asset_data <- memoise(function() read_sheet(SHEET_URL, sheet = "Asset"))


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
        #showModal_layout, #showModal_cattle, #showModal_pop, #showModal_poc, #showModal_material, #showModal_nursery, #showModal_asset {
          background-color: #444F3F;
          color: white;
          border: none;
          border-radius: 20px;
          padding: 10px 20px;
          cursor: pointer;
          transition: background-color 0.3s ease, color 0.3s ease;
        }
        #showModal_layout:hover, #showModal_cattle:hover, #showModal_pop:hover, #showModal_poc:hover, #showModal_poc:hover, #showModal_nursery:hover, #showModal_asset:hover {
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
        .table-note {
          text-align: center;
          padding: 12px 10px 0 10px;
          color: #333;
          font-style: italic;
          font-size: 0.95em;
        }
      "))
    ),
    br(),
    h1("AML Agri Dashboard"),
    br(),
    br(),
    
    div(class = "display-card",
        # Card 1: layout
        div(class = "feature-card",
            img(src = "layout.png"),
            div(class = "content",
                h3("Layout"),
                semanticPage(
                  title = "Layout",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_layout", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_layout",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Layout"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(uiOutput("layout"))), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Layout", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("layout_table")
                                      )
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_layout", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 2: cattle farming
        div(class = "feature-card",
            img(src = "https://encrypted-tbn0.gstatic.com/images?q=tbn:ANd9GcQSRY7_ifdomFokBNtf8qhBCD_t-LPMXtrzodmQWyiP0fKFst6H9OUZM0oZYWyz094dKBc&usqp=CAU"),
            div(class = "content",
                h3("Cattle Farming"),
                semanticPage(
                  title = "Cattle Farming",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_cattle", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_cattle",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Cattle Farming"),
                    
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Klasifikasi Populasi", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("klasifikasi_1")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Klasifikasi Sapi", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("klasifikasi_2")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Feeding", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("feeding")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Luas Kandang", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("luas_kandang")
                                      )
                          ),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Standard Manure", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("standard_manure")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Vaksin", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("vaksin")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Pastura Pakan", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("pastura")
                                      )
                          )
                          
                        )
                    ),
                    
                    
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_cattle", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 3: Fertilizer (POP)
        div(class = "feature-card",
            img(src = "https://isroi.com/wp-content/uploads/2009/07/pelet04.jpg?w=400"),
            div(class = "content",
                h3("Fertilizer (POP)"),
                semanticPage(
                  title = "Fertilizer (POP)",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_pop", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_pop",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Fertilizer (POP)"),
                    
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Kapasitas Produksi POP", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("kapasitas_pop")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Komposisi Pupuk POP", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("komposisi_pop")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Izin Edar POP", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("izin_pop")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Manfaat POP", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("manfaat_pop")
                                      )
                          )
                          
                          
                          
                        )
                    ),
                    
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_pop", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 4: Fertilizer (POC)
        div(class = "feature-card",
            img(src = "https://diperpa.badungkab.go.id/storage/olds/diperpa/Pupuk-Organik-Cair-POC-Sebagai-Alternatif-Pupuk-Buat-Petani_502271.jpg"),
            div(class = "content",
                h3("Fertilizer (POC)"),
                semanticPage(
                  title = "Fertilizer (POC)",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_poc", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_poc",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Fertilizer (POC)"),
                    
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Kapasitas Produksi POC", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("kapasitas_poc")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Komposisi Pupuk POC", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("komposisi_poc")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Izin Edar POC", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("izin_poc")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("perbandingan POC dengan Pupuk Kandang", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("perbandingan_poc")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Manfaat POC", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("manfaat_poc")
                                      )
                          )
                          
                          
                          
                        )
                    ),
                    
                    
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_poc", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 5: Material Hydroseeding
        div(class = "feature-card",
            img(src = "https://www.antaresenergi.com/wp-content/uploads/2019/11/supplier-hydroseeding-1080x675.jpg"),
            div(class = "content",
                h3("Material Hydroseeding"),
                semanticPage(
                  title = "Material Hydroseeding",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_material", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_material",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Material Hydroseeding"),
                    
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Kapasitas Produksi", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("kapasitas_produksi")
                                      )
                          ),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Komposisi Material Hydroseeding", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("komposisi_material")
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
        
        # Card 6: Nursery
        div(class = "feature-card",
            img(src = "https://images.bisnis.com/photos/2017/10/16/118076/nhadaro161017-1.jpeg"),
            div(class = "content",
                h3("Nursery"),
                semanticPage(
                  title = "Nursery",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_nursery", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_nursery",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Asset Management"),
                    
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(uiOutput("proses_nursery"))), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("After Nursery", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("after_nursery")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Komposisi Media", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("komposisi_media"),
                                          uiOutput("komposisi_media_note")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Penyiraman", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("penyiraman")
                                      )
                          ), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Pemupukan", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("pemupukan"),
                                          uiOutput("pemupukan_note")
                                      )
                          )
                          
                          
                        )
                    ),
                    
                    
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_nursery", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 7: Asset
        div(class = "feature-card",
            img(src = "https://storage.googleapis.com/storage-ajaib-prd-platform-wp-artifact/2022/08/Adaro-Energy-IDX-ADRO-800x445-1.jpeg"),
            div(class = "content",
                h3("Asset"),
                semanticPage(
                  title = "Asset",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_asset", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_asset",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Asset Management"),
                    
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Asset", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("asset")
                                      )
                          )
                          
                        )
                    ),
                    
                    
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_asset", "Close", style = "float: right;")
                    )
                  )
                )
            )
        )
        
        
        
        
        
        
    )
  )
)

server <- function(input, output, session) {
  
  create_reactable <- function(data) {
    reactable(
      data,
      striped = FALSE,
      bordered = FALSE,
      searchable = FALSE,
      highlight = TRUE,
      pagination = FALSE,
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
  }
  
  create_reactable_footer <- function(data, footer_row_index = NULL) {
    
    if (!is.null(footer_row_index) && footer_row_index <= nrow(data)) {
      footer_data <- data[footer_row_index, ]
      display_data <- data[-footer_row_index, ]
      
      cols <- list()
      for (col_name in names(data)) {
        cols[[col_name]] <- colDef(
          align = "center",
          style = list(background = "white", color = "black"),
          footer = as.character(footer_data[[col_name]])
        )
      }
      
    } else {
      display_data <- data
      cols <- colDef(
        align = "center",
        style = list(background = "white", color = "black")
      )
    }
    
    reactable(
      display_data,
      striped = FALSE,
      bordered = FALSE,
      searchable = FALSE,
      highlight = TRUE,
      pagination = FALSE,
      defaultColDef = if(is.null(footer_row_index)) cols else NULL,
      columns = if(!is.null(footer_row_index)) cols else NULL,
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
          background = "#f3f2f4",    
          color = "black",
          fontWeight = "bold",
          textAlign = "center",
          "padding-top" = "4px",
          "padding-bottom" = "4px"
        ),
        tableStyle = list(borderCollapse = "collapse"),
        inputStyle = list(color = "black"),
        paginationStyle = list(color = "black"),
        pageButtonStyle = list(color = "black")
      )
    )
  }
  
  
  observeEvent(input$showModal_layout, {
    shinyjs::runjs("$('#myModal_layout').modal('show');")
  })
  observeEvent(input$closeModal_layout, {
    shinyjs::runjs("$('#myModal_layout').modal('hide');")
  })
  
  observeEvent(input$showModal_cattle, {
    shinyjs::runjs("$('#myModal_cattle').modal('show');")
  })
  observeEvent(input$closeModal_cattle, {
    shinyjs::runjs("$('#myModal_cattle').modal('hide');")
  })
  
  observeEvent(input$showModal_pop, {
    shinyjs::runjs("$('#myModal_pop').modal('show');")
  })
  observeEvent(input$closeModal_pop, {
    shinyjs::runjs("$('#myModal_pop').modal('hide');")
  })
  
  observeEvent(input$showModal_poc, {
    shinyjs::runjs("$('#myModal_poc').modal('show');")
  })
  observeEvent(input$closeModal_poc, {
    shinyjs::runjs("$('#myModal_poc').modal('hide');")
  })
  
  observeEvent(input$showModal_material, {
    shinyjs::runjs("$('#myModal_material').modal('show');")
  })
  observeEvent(input$closeModal_material, {
    shinyjs::runjs("$('#myModal_material').modal('hide');")
  })
  
  observeEvent(input$showModal_nursery, {
    shinyjs::runjs("$('#myModal_nursery').modal('show');")
  })
  observeEvent(input$closeModal_nursery, {
    shinyjs::runjs("$('#myModal_nursery').modal('hide');")
  })
  
  observeEvent(input$showModal_asset, {
    shinyjs::runjs("$('#myModal_asset').modal('show');")
  })
  observeEvent(input$closeModal_asset, {
    shinyjs::runjs("$('#myModal_asset').modal('hide');")
  })
  
  # Card 1: Layout
  output$layout <- renderUI({
    tags$img(
      src = "layout.png", 
      alt = "layout", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$layout_table <- renderReactable({
    req(input$showModal_layout)
    data <- load_layout_data()
    create_reactable(data)
  })
  
  # Card 2: Cattle Farming
  output$klasifikasi_1 <- renderReactable({
    req(input$showModal_cattle)
    data <- load_klasifikasi_1_data()
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$klasifikasi_2 <- renderReactable({
    req(input$showModal_cattle)
    data <- load_klasifikasi_2_data()
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$feeding <- renderReactable({
    req(input$showModal_cattle)
    data <- load_feeding_data()
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$luas_kandang <- renderReactable({
    req(input$showModal_cattle)
    data <- load_luas_kandang_data()
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$standard_manure <- renderReactable({
    req(input$showModal_cattle)
    data <- load_standard_manure_data()
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$vaksin <- renderReactable({
    req(input$showModal_cattle)
    data <- load_vaksin_data()
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$pastura <- renderReactable({
    req(input$showModal_cattle)
    data <- load_pastura_data()
    create_reactable(data)
  })
  
  # Card 3: POP Fertilizer
  output$kapasitas_pop <- renderReactable({
    req(input$showModal_pop)
    data <- load_kapasitas_pop_data()
    create_reactable(data)
  })
  
  output$komposisi_pop <- renderReactable({
    req(input$showModal_pop)
    data <- load_komposisi_pop_data()
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$izin_pop <- renderReactable({
    req(input$showModal_pop)
    data <- load_izin_pop_data()
    create_reactable(data)
  })
  
  output$perbandingan_pop <- renderReactable({
    req(input$showModal_pop)
    data <- load_perbandingan_pop_data()
    create_reactable(data)
  })
  
  output$manfaat_pop <- renderReactable({
    req(input$showModal_pop)
    data <- load_manfaat_pop_data()
    create_reactable(data)
  })
  
  # Card 4: POC Fertilizer
  output$kapasitas_poc <- renderReactable({
    req(input$showModal_poc)
    data <- load_kapasitas_poc_data()
    create_reactable(data)
  })
  
  output$komposisi_poc <- renderReactable({
    req(input$showModal_poc)
    data <- load_komposisi_poc_data()
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$izin_poc <- renderReactable({
    req(input$showModal_poc)
    data <- load_izin_poc_data()
    create_reactable(data)
  })
  
  output$manfaat_poc <- renderReactable({
    req(input$showModal_poc)
    data <- load_manfaat_poc_data()
    create_reactable(data)
  })
  
  output$perbandingan_poc <- renderReactable({
    req(input$showModal_poc)
    data <- load_perbandingan_pop_data()
    create_reactable(data)
  })
  
  # Card 5: Material Hydroseeding
  output$kapasitas_produksi <- renderReactable({
    req(input$showModal_material)
    data <- load_kapasitas_produksi_data()
    create_reactable
    
  })
  
  output$komposisi_material <- renderReactable({
    req(input$showModal_material)
    data <- load_komposisi_material_data()
    create_reactable(data)
  })
  
  # Card 6: Nursery
  output$proses_nursery <- renderUI({
    tags$img(
      src = "proses_nursery.jpg", 
      alt = "nursery", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$after_nursery <- renderReactable({
    req(input$showModal_nursery)
    data <- load_after_nursery_data()
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  # ---- Komposisi Media: last row is a merged, centered note, not a data row ----
  output$komposisi_media <- renderReactable({
    req(input$showModal_nursery)
    data <- load_komposisi_media_data()
    
    # Drop the last row from the table itself; it's rendered separately below
    # as a full-width centered note (see output$komposisi_media_note).
    main_data <- data[-nrow(data), , drop = FALSE]
    create_reactable(main_data)
  })
  
  output$komposisi_media_note <- renderUI({
    req(input$showModal_nursery)
    data <- load_komposisi_media_data()
    
    note_row <- data[nrow(data), , drop = FALSE]
    # Collect whichever cell(s) in the last row actually have text, in case
    # the note is stored in a specific column (e.g. "Bahan") while the rest
    # of that row is blank/NA in the sheet.
    vals <- unlist(lapply(note_row, function(x) {
      x <- as.character(x)
      if (is.na(x) || trimws(x) == "") NULL else trimws(x)
    }))
    note_text <- paste(vals, collapse = " ")
    
    if (nchar(note_text) == 0) return(NULL)
    
    div(class = "table-note", note_text)
  })
  
  output$penyiraman <- renderReactable({
    req(input$showModal_nursery)
    data <- load_penyiraman_data()
    create_reactable(data)
  })
  
  # ---- Pemupukan: last row is a merged, centered note, not a data row ----
  output$pemupukan <- renderReactable({
    req(input$showModal_nursery)
    data <- load_pemupukan_data()
    
    main_data <- data[-nrow(data), , drop = FALSE]
    create_reactable(main_data)
  })
  
  output$pemupukan_note <- renderUI({
    req(input$showModal_nursery)
    data <- load_pemupukan_data()
    
    note_row <- data[nrow(data), , drop = FALSE]
    vals <- unlist(lapply(note_row, function(x) {
      x <- as.character(x)
      if (is.na(x) || trimws(x) == "") NULL else trimws(x)
    }))
    note_text <- paste(vals, collapse = " ")
    
    if (nchar(note_text) == 0) return(NULL)
    
    div(class = "table-note", note_text)
  })
  
  # Card 7: Asset
  
  output$asset <- renderReactable ({
    reactable(
      load_asset_data,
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
  
}

shinyApp(ui, server)