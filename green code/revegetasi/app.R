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

project_revegetasi <- read_sheet("https://docs.google.com/spreadsheets/d/1DWisscu9pNnRNKXvoO5G7SyCgi73Nd7Qo8MN6bI8-qY/edit?usp=sharing", sheet = "List Project RLI Revegetasi")
pemeliharaan_reklamasi <- read_sheet("https://docs.google.com/spreadsheets/d/1DWisscu9pNnRNKXvoO5G7SyCgi73Nd7Qo8MN6bI8-qY/edit?usp=sharing", sheet = "Kegiatan Pemeliharaan Tanaman Area Reklamasi")
parameter_keberhasilan <- read_sheet("https://docs.google.com/spreadsheets/d/1DWisscu9pNnRNKXvoO5G7SyCgi73Nd7Qo8MN6bI8-qY/edit?usp=sharing", sheet = "Parameter Keberhasilan")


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
        #showModal_visi_misi, #showModal_bisnis_proses, #showModal_area, #showModal_project {
          background-color: #444F3F;
          color: white;
          border: none;
          border-radius: 20px;
          padding: 10px 20px;
          cursor: pointer;
          transition: background-color 0.3s ease, color 0.3s ease;
        }
        #showModal_visi_misi:hover, #showModal_bisnis_proses:hover, #showModal_area:hover, #showModal_project:hover {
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
    h1("Revegetasi General Info"),
    br(),
    br(),
    
    div(class = "display-card",
        div(class = "feature-card",
            img(src = "https://encrypted-tbn0.gstatic.com/images?q=tbn:ANd9GcS-6F8vtzs_o26z5jIhAMfGRV2oWguFE5_TLli0wHXA8LeYRGVDf6HnJ51BRcLQKXZ5aG0&usqp=CAU"),
            div(class = "content",
                h3("Visi Misi"),
                semanticPage(
                  title = "visi_misi",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_visi_misi", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_visi_misi",
                    style = "max-width: 60%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Visi Misi"),
                    div(class = "content",
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(class = "box", uiOutput("placeholder_intro"))),
                          br(),
                          bulmaColumn(class = "column is-12", div(class = "box", uiOutput("placeholder_visi"))),
                          br(),
                          bulmaColumn(class = "column is-12", div(class = "box", uiOutput("placeholder_misi")))
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_visi_misi", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        div(class = "feature-card",
            img(src = "https://blue.kumparan.com/image/upload/fl_progressive,fl_lossy,c_fill,f_auto,q_auto:best,w_640/v1536366687/foqozjbquq4qulkmiywg.jpg"),
            div(class = "content",
                h3("Bisnis Proses"),
                semanticPage(
                  title = "bisnis_proses",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_bisnis_proses", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_bisnis_proses",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Bisnis Proses"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(uiOutput("scope_of_work"))),
                          br(),
                          bulmaColumn(
                            bulmaColumn(class = "column is-12", h2("Proses Reklamasi Tambang", style = "color: #000000; margin-bottom: 10px;"),div(class = "box", uiOutput("placeholder_definisi_reklamasi"))),
                            br(),
                            bulmaColumn(class = "column is-12", div(uiOutput("proses_reklamasi"))),
                          ),
                          br(),
                          bulmaColumn(class = "column is-12", h2("Proses Penanaman", style = "color: #000000; margin-bottom: 20px;"), div(uiOutput("proses_penanaman"))),
                          br(),
                          bulmaColumn(h2("Kriteria Keberhasilan", style = "color: #000000; margin-bottom: 20px;"), 
                                      bulmaColumn(class = "horizontal",
                                                  bulmaColumn(div(uiOutput("keberhasilan_1"))),
                                                  bulmaColumn(div(uiOutput("keberhasilan_2")))
                                                  )
                          ),
                          br(),
                          bulmaColumn(h2("Ketentuan", style = "color: #000000; margin-bottom: 20px;"), 
                                      bulmaColumn(class = "horizontal",
                                                  bulmaColumn(div(uiOutput("penanaman_crops"))),
                                                  bulmaColumn(div(uiOutput("penanaman_pohon")))
                                      )
                          )
                          
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_bisnis_proses", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        div(class = "feature-card",
            img(src = "https://img.lovepik.com/bg/20240128/an-aerial-view-of-an-office-building-near-the-woods_3122489_wh860.jpg"),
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
                          bulmaColumn(class = "column is-12", h2("Traffic & Area Parkir Office RLI", style = "color: #000000; margin-bottom: 20px;"), div(uiOutput("area_office"))), br(),
                          bulmaColumn(class = "column is-12", h2("Lokasi Project", style = "color: #000000; margin-bottom: 20px;"), div(uiOutput("lokasi_project"))), br(),
                          bulmaColumn(class = "column is-12", h2("Area Jamrek", style = "color: #000000; margin-bottom: 20px;"), div(uiOutput("area_jamrek"))), br(), br(),
                          bulmaColumn(class = "column is-12", h2("Pos Pelayanan Gawat Darurat (PPGD)", style = "color: #000000; margin-bottom: 20px;"), div(uiOutput("ppgd")))
                          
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
        div(class = "feature-card",
            img(src = "https://encrypted-tbn0.gstatic.com/images?q=tbn:ANd9GcSsa7wX7vLi8bFGvmV0fJxB0VNGdfUcBybN9Q&s"),
            div(class = "content",
                h3("Project"),
                semanticPage(
                  title = "project",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_project", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_project",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Project"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", h2("Project RLI Revegetasi", style = "color: #000000; margin-bottom: 10px;"), div(reactableOutput("table_project_revegetasi"))), br(),
                          bulmaColumn(h2("Kegiatan Pemeliharaan Tanaman Area Reklamasi", style = "color: #000000; margin-bottom: 0px;"), 
                                      bulmaColumn(
                                                  bulmaColumn(div(reactableOutput("table_pemeliharaan_reklamasi"))), br(),
                                                  bulmaColumn(div(uiOutput("aktivitas_pemeliharaan")))
                                      )
                          ), br(), br(),
                          bulmaColumn(h2("Kriteria Keberhasilan Tanaman Area Reklamasi", style = "color: #000000; margin-bottom: 0px;"), 
                                      bulmaColumn(
                                                  bulmaColumn(div(reactableOutput("table_parameter_keberhasilan"))), br(),
                                                  bulmaColumn(div(uiOutput("img_keberhasilan")))
                                      )
                          )
                          
  
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_project", "Close", style = "float: right;")
                    )
                  )
                )
            )
        )
    )
  )
)

server <- function(input, output, session) {

  observeEvent(input$showModal_visi_misi, {
    shinyjs::runjs("$('#myModal_visi_misi').modal('show');")
  })
  observeEvent(input$closeModal_visi_misi, {
    shinyjs::runjs("$('#myModal_visi_misi').modal('hide');")
  })
  observeEvent(input$showModal_bisnis_proses, {
    shinyjs::runjs("$('#myModal_bisnis_proses').modal('show');")
  })
  observeEvent(input$closeModal_bisnis_proses, {
    shinyjs::runjs("$('#myModal_bisnis_proses').modal('hide');")
  })
  observeEvent(input$showModal_area, {
    shinyjs::runjs("$('#myModal_area').modal('show');")
  })
  observeEvent(input$closeModal_area, {
    shinyjs::runjs("$('#myModal_area').modal('hide');")
  })
  observeEvent(input$showModal_project, {
    shinyjs::runjs("$('#myModal_project').modal('show');")
  })
  observeEvent(input$closeModal_project, {
    shinyjs::runjs("$('#myModal_project').modal('hide');")
  })
  
  # Card 1: Visi Misi
  #slide 2
  output$placeholder_intro <- renderUI({
    HTML("<p>PT Rehabilitasi Lingkungan Indonesia merupakan salah satu bisnis unit di Adaro Land yang mempunyai ijin IUJP Nomor 60/1/IUJP/PMDN/2022, bergerak di bidang jasa kehutanan yang mendukung kegiatan reklamasi tambang yang merupakan kewajiban dari Perusahaan pemegang Izin Usaha Pertambangan (IUP). Untuk mewujudkan hal tersebut RLI memiliki visi dan misi sebagai berikut:
</p>")
  })
  
  output$placeholder_visi <- renderUI({
    HTML("<h3>Visi</h3><p>Menjadi perusahaan strategis yang mendorong pertumbuhan dan pengembangan bisnis berkelanjutan Adaro Energy Indonesia Group di bidang jasa reklamasi area pertambangan, serta aktivitas penunjang pertambangan lainnya</p>")
  })
  
  output$placeholder_misi <- renderUI({
    HTML("<h3>Misi</h3><p>Memenuhi kewajiban aktivitas reklamasi area pertambangan yang sesuai dengan peraturan perundang-undangan yang berlaku dan memberikan nilai tambah bagi Adaro Energy Indonesia Group.</p>")
  })
  
  #Card 2: Bisnis Proses
  #slide 2
  output$scope_of_work <- renderUI({
    tags$img(
      src = "scope_of_work.png", 
      alt = "scope", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #slide 5
  output$placeholder_definisi_reklamasi <- renderUI({
    HTML("<p>Reklamasi adalah kegiatan yang dilakukan sepanjang tahapan usaha pertambangan untuk menata, memulihkan, dan memperbaiki kualitas lingkungan serta ekosistem agar dapat berfungsi kembali sesuai dengan peruntukannya.
</p>")
  })
  
  output$proses_reklamasi <- renderUI({
    tags$img(
      src = "proses_reklamasi.png", 
      alt = "proses_reklamasi", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #slide 7
  output$proses_penanaman <- renderUI({
    tags$img(
      src = "proses_penanaman.png", 
      alt = "proses_penanaman", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #slide 8
  output$keberhasilan_1 <- renderUI({
    tags$img(
      src = "keberhasilan_1.png", 
      alt = "keberhasilan_1", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$keberhasilan_2 <- renderUI({
    tags$img(
      src = "keberhasilan_2.png", 
      alt = "keberhasilan_2", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #slide 9
  output$penanaman_crops <- renderUI({
    tags$img(
      src = "penanaman_crops.png", 
      alt = "penanaman_crops", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$penanaman_pohon <- renderUI({
    tags$img(
      src = "penanaman_pohon.png", 
      alt = "penanaman_pohon", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #Card 3: Area
  #slide 4
  output$area_office <- renderUI({
    tags$img(
      src = "area_office.png", 
      alt = "area_office", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #slide 12
  output$lokasi_project <- renderUI({
    tags$img(
      src = "lokasi_project.png", 
      alt = "lokasi_project", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #slide 13
  output$area_jamrek <- renderUI({
    tags$img(
      src = "area_jamrek.png", 
      alt = "area_jamrek", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #slide 14
  output$ppgd <- renderUI({
    tags$img(
      src = "ppgd.png", 
      alt = "ppgd", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #Card 4: Project
  #slide 6
  output$table_project_revegetasi <- renderReactable({
    reactable(
      project_revegetasi,
      striped = FALSE,
      bordered = FALSE,
      searchable = TRUE,
      highlight = TRUE,
      pagination = TRUE,
      defaultPageSize = 5,  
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
  
  #slide 10
  output$table_pemeliharaan_reklamasi <- renderReactable({
    reactable(
      pemeliharaan_reklamasi,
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
  
  output$aktivitas_pemeliharaan <- renderUI({
    tags$img(
      src = "aktivitas_pemeliharaan.png", 
      alt = "aktivitas_pemeliharaan", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #slide 11
  output$table_parameter_keberhasilan <- renderReactable({
    reactable(
      parameter_keberhasilan,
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
  
  output$img_keberhasilan <- renderUI({
    tags$img(
      src = "img_keberhasilan.png", 
      alt = "img_keberhasilan", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })

  
  
}

shinyApp(ui, server)