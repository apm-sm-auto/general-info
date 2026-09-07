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
library(officer)
library(htmltools)

gs4_deauth()

SHEET_URL <- "https://docs.google.com/spreadsheets/d/1kQCuGbRuChqsHzYqAKStk5B-Z_vwB7oOrbBEy3M3fCw/edit?usp=sharing"

layout_data <- read_sheet(SHEET_URL, sheet = "layout")
klasifikasi_1_data <- read_sheet(SHEET_URL, sheet = "klasifikasi 1")
klasifikasi_2_data <- read_sheet(SHEET_URL, sheet = "klasifikasi 2")
feeding_data <- read_sheet(SHEET_URL, sheet = "feeding")
luas_kandang_data <- read_sheet(SHEET_URL, sheet = "luas kandang")
standard_manure_data <- read_sheet(SHEET_URL, sheet = "standard manure")
vaksin_data <- read_sheet(SHEET_URL, sheet = "vaksin")
pastura_data <- read_sheet(SHEET_URL, sheet = "pastura - lokasi")
kapasitas_pop_data <- read_sheet(SHEET_URL, sheet = "kapasitas produksi POP")
komposisi_pop_data <- read_sheet(SHEET_URL, sheet = "komposisi POP")
izin_pop_data <- read_sheet(SHEET_URL, sheet = "izin edar POP")
perbandingan_pop_data <- read_sheet(SHEET_URL, sheet = "pupuk kandang vs POP")
manfaat_pop_data <- read_sheet(SHEET_URL, sheet = "manfaat POP")
kapasitas_poc_data <- read_sheet(SHEET_URL, sheet = "kapasitas POC")
komposisi_poc_data <- read_sheet(SHEET_URL, sheet = "komposisi POC")
izin_poc_data <- read_sheet(SHEET_URL, sheet = "izin edar POC")
manfaat_poc_data <- read_sheet(SHEET_URL, sheet = "manfaat POC")
kapasitas_produksi_data <- read_sheet(SHEET_URL, sheet = "mh_kapasitas produksi")
komposisi_material_data <- read_sheet(SHEET_URL, sheet = "mh_komposisi material")
after_nursery_data <- read_sheet(SHEET_URL, sheet = "nursery_after")
komposisi_media_data <- read_sheet(SHEET_URL, sheet = "nursery_komposisi")
penyiraman_data <- read_sheet(SHEET_URL, sheet = "nursery_penyiraman")
pemupukan_data <- read_sheet(SHEET_URL, sheet = "nursery_pemupukan")
asset_data <- read_sheet(SHEET_URL, sheet = "Asset")

# Keterangan tanggal update per card (sheet name: "keterangan").
# Expected columns: "Kartu" (key: layout, cattle, pop, poc, material, nursery, asset)
# and "Tanggal Update" (free text, e.g. "20/08/2026").
keterangan_data <- read_sheet(SHEET_URL, sheet = "keterangan")

# Acquisition Date comes back from googlesheets4 as a full ISO timestamp
# (e.g. "2017-08-30T00:00:00Z"). Reformat to dd/mm/yyyy to match the
# "Tgl. IMB" column's display style.
asset_data <- asset_data %>%
  mutate(`Acquisition Date` = format(
    as.Date(substr(as.character(`Acquisition Date`), 1, 10)),
    "%d/%m/%Y"
  ))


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
        .update-date {
          display: inline-block;
          font-size: 0.7em;
          font-weight: 600;
          color: #2e6b1f;
          background-color: #e6f4ea;
          border: 1px solid #b7dfb0;
          border-radius: 12px;
          padding: 3px 12px;
          margin-top: -10px;
          margin-bottom: 15px;
        }
        .learn-more {
          color: #1a0dab;
          font-weight: bold;
          text-decoration: none;
          align-self: flex-end;
          margin-top: 10px;
        }
        #showModal_layout, #showModal_cattle, #showModal_pop, #showModal_poc,
        #showModal_material, #showModal_nursery, #showModal_asset {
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
        #showModal_layout::before, #showModal_cattle::before, #showModal_pop::before,
        #showModal_poc::before, #showModal_material::before, #showModal_nursery::before,
        #showModal_asset::before {
          content: '';
          position: absolute;
          top: 0; left: -75%;
          width: 50%; height: 100%;
          background: linear-gradient(120deg, transparent, rgba(255,255,255,0.4), transparent);
          transform: skewX(-20deg);
          transition: left 0.5s ease;
        }
        #showModal_layout:hover, #showModal_cattle:hover, #showModal_pop:hover,
        #showModal_poc:hover, #showModal_material:hover, #showModal_nursery:hover,
        #showModal_asset:hover {
          background-color: #F7F7F7;
          color: #444F3F;
          transform: translateY(-2px);
        }
        #showModal_layout:hover::before, #showModal_cattle:hover::before, #showModal_pop:hover::before,
        #showModal_poc:hover::before, #showModal_material:hover::before, #showModal_nursery:hover::before,
        #showModal_asset:hover::before {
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
    h1("AML Agri Dashboard"),
    br(),
    br(),
    
    div(class = "display-card",
        # Card 1: layout
        div(class = "feature-card",
            img(src = "https://lh3.googleusercontent.com/d/1RnoPFPjseHDYUxEFhLQ_ahedhMjhOrL4"),
            div(class = "content",
                h3("Layout"),
                uiOutput("update_date_layout"),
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
                      div(class = "ui button", id = "closeModal_layout", "Close")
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
                uiOutput("update_date_cattle"),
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
                      div(class = "ui button", id = "closeModal_cattle", "Close")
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
                uiOutput("update_date_pop"),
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
                      div(class = "ui button", id = "closeModal_pop", "Close")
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
                uiOutput("update_date_poc"),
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
                      div(class = "ui button", id = "closeModal_poc", "Close")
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
                uiOutput("update_date_material"),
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
                      div(class = "ui button", id = "closeModal_material", "Close")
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
                uiOutput("update_date_nursery"),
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
                      div(class = "ui button", id = "closeModal_nursery", "Close")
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
                uiOutput("update_date_asset"),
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
                      div(class = "ui button", id = "closeModal_asset", "Close")
                    )
                  )
                )
            )
        )
        
        
        
        
        
        
    )
  )
)

server <- function(input, output, session) {
  
  # ---- Keterangan tanggal update per card ----
  # Looks up the "Tanggal Update" value for a given card key ("layout",
  # "cattle", "pop", "poc", "material", "nursery", "asset") from the
  # "keterangan" sheet. Returns NULL if the key isn't found or is blank,
  # in which case the caller should render nothing.
  get_update_date <- function(card_key) {
    row <- keterangan_data[keterangan_data$Kartu == card_key, ]
    if (nrow(row) == 0) return(NULL)
    
    raw_val <- row$`Tanggal Update`[[1]]  # [[1]] safely unwraps list-column elements
    
    if (is.null(raw_val) || (length(raw_val) == 1 && is.na(raw_val))) return(NULL)
    
    # Convert whatever type comes back into a proper date string
    if (inherits(raw_val, "POSIXct") || inherits(raw_val, "Date")) {
      date_str <- format(as.Date(raw_val), "%d/%m/%Y")
    } else if (is.numeric(raw_val)) {
      # Epoch seconds (googlesheets4 sometimes returns this when the column
      # is a list-column of datetimes)
      date_str <- format(as.Date(as.POSIXct(raw_val, origin = "1970-01-01", tz = "UTC")), "%d/%m/%Y")
    } else {
      date_str <- trimws(as.character(raw_val))
    }
    
    if (nchar(date_str) == 0) return(NULL)
    date_str
  }
  
  render_update_date <- function(card_key) {
    date_str <- get_update_date(card_key)
    if (is.null(date_str)) return(NULL)
    div(class = "update-date", paste("Last Updated:", date_str))
  }
  
  output$update_date_layout <- renderUI({ render_update_date("layout") })
  output$update_date_cattle <- renderUI({ render_update_date("cattle") })
  output$update_date_pop <- renderUI({ render_update_date("pop") })
  output$update_date_poc <- renderUI({ render_update_date("poc") })
  output$update_date_material <- renderUI({ render_update_date("material") })
  output$update_date_nursery <- renderUI({ render_update_date("nursery") })
  output$update_date_asset <- renderUI({ render_update_date("asset") })
  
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
  
  
  # ---- Merged-look reactable ----
  # reactable has no native rowspan/merge-cell support. The standard
  # workaround: for the given merge_cols, blank out a cell's value whenever
  # it's identical to the value directly above it (comparing against the
  # *original* data, not the sorted/filtered view, so this only looks right
  # with sorting/filtering disabled — which matches our tables here).
  create_reactable_merged <- function(data, merge_cols) {
    col_defs <- list()
    for (col in merge_cols) {
      col_defs[[col]] <- colDef(
        align = "center",
        style = list(background = "white", color = "black"),
        cell = function(value, index) {
          is_blank <- function(x) is.na(x) || (is.character(x) && trimws(x) == "")
          # Blank/NA cells (the rest of a merged range in the source sheet)
          # always render as empty, regardless of what's above them.
          if (is_blank(value)) return("")
          # Otherwise, only blank it out if it's a literal repeat of the
          # value directly above (handles merge ranges where every cell
          # actually carries the same value, rather than being blank).
          if (index > 1) {
            prev <- data[[col]][index - 1]
            if (!is_blank(prev) && identical(prev, value)) return("")
          }
          value
        }
      )
    }
    reactable(
      data,
      striped = FALSE,
      bordered = FALSE,
      searchable = FALSE,
      highlight = TRUE,
      pagination = FALSE,
      columns = col_defs,
      defaultColDef = colDef(
        align = "center",
        style = list(background = "white", color = "black")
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
      src = "https://lh3.googleusercontent.com/d/1RnoPFPjseHDYUxEFhLQ_ahedhMjhOrL4", 
      alt = "layout", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$layout_table <- renderReactable({
    req(input$showModal_layout)
    data <- layout_data
    create_reactable(data)
  })
  
  # Card 2: Cattle Farming
  output$klasifikasi_1 <- renderReactable({
    req(input$showModal_cattle)
    data <- klasifikasi_1_data
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$klasifikasi_2 <- renderReactable({
    req(input$showModal_cattle)
    data <- klasifikasi_2_data
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$feeding <- renderReactable({
    req(input$showModal_cattle)
    data <- feeding_data
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$luas_kandang <- renderReactable({
    req(input$showModal_cattle)
    data <- luas_kandang_data
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$standard_manure <- renderReactable({
    req(input$showModal_cattle)
    data <- standard_manure_data
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$vaksin <- renderReactable({
    req(input$showModal_cattle)
    data <- vaksin_data
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$pastura <- renderReactable({
    req(input$showModal_cattle)
    data <- pastura_data
    create_reactable(data)
  })
  
  # Card 3: POP Fertilizer
  output$kapasitas_pop <- renderReactable({
    req(input$showModal_pop)
    data <- kapasitas_pop_data
    create_reactable(data)
  })
  
  output$komposisi_pop <- renderReactable({
    req(input$showModal_pop)
    data <- komposisi_pop_data
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$izin_pop <- renderReactable({
    req(input$showModal_pop)
    data <- izin_pop_data
    create_reactable_merged(data, merge_cols = "Quality Standard")
  })
  
  output$perbandingan_pop <- renderReactable({
    req(input$showModal_pop)
    data <- perbandingan_pop_data
    create_reactable(data)
  })
  
  output$manfaat_pop <- renderReactable({
    req(input$showModal_pop)
    data <- manfaat_pop_data
    create_reactable(data)
  })
  
  # Card 4: POC Fertilizer
  output$kapasitas_poc <- renderReactable({
    req(input$showModal_poc)
    data <- kapasitas_poc_data
    create_reactable(data)
  })
  
  output$komposisi_poc <- renderReactable({
    req(input$showModal_poc)
    data <- komposisi_poc_data
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  output$izin_poc <- renderReactable({
    req(input$showModal_poc)
    data <- izin_poc_data
    create_reactable(data)
  })
  
  output$manfaat_poc <- renderReactable({
    req(input$showModal_poc)
    data <- manfaat_poc_data
    create_reactable(data)
  })
  
  output$perbandingan_poc <- renderReactable({
    req(input$showModal_poc)
    data <- perbandingan_pop_data
    create_reactable(data)
  })
  
  # Card 5: Material Hydroseeding
  output$kapasitas_produksi <- renderReactable({
    req(input$showModal_material)
    data <- kapasitas_produksi_data
    create_reactable(data)
  })
  
  output$komposisi_material <- renderReactable({
    req(input$showModal_material)
    data <- komposisi_material_data
    create_reactable(data)
  })
  
  # Card 6: Nursery
  output$proses_nursery <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1pWL-zqEQllUKEvRVdixJCZQUoCWEv4PZ", 
      alt = "nursery", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$after_nursery <- renderReactable({
    req(input$showModal_nursery)
    data <- after_nursery_data
    last_row <- nrow(data)
    create_reactable_footer(data, footer_row_index = last_row)
  })
  
  # ---- Komposisi Media: last row is a merged, centered note, not a data row ----
  output$komposisi_media <- renderReactable({
    req(input$showModal_nursery)
    data <- komposisi_media_data
    
    # Drop the last row from the table itself; it's rendered separately below
    # as a full-width centered note (see output$komposisi_media_note).
    main_data <- data[-nrow(data), , drop = FALSE]
    create_reactable(main_data)
  })
  
  output$komposisi_media_note <- renderUI({
    req(input$showModal_nursery)
    data <- komposisi_media_data
    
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
    data <- penyiraman_data
    create_reactable(data)
  })
  
  # ---- Pemupukan: last row is a merged, centered note, not a data row ----
  output$pemupukan <- renderReactable({
    req(input$showModal_nursery)
    data <- pemupukan_data
    
    main_data <- data[-nrow(data), , drop = FALSE]
    create_reactable(main_data)
  })
  
  output$pemupukan_note <- renderUI({
    req(input$showModal_nursery)
    data <- pemupukan_data
    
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
      asset_data,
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
