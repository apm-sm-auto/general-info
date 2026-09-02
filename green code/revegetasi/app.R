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

SHEET_URL <- "https://docs.google.com/spreadsheets/d/1DWisscu9pNnRNKXvoO5G7SyCgi73Nd7Qo8MN6bI8-qY/edit?usp=sharing"

project_revegetasi <- read_sheet(SHEET_URL, sheet = "List Project RLI Revegetasi")
pemeliharaan_reklamasi_ai <- read_sheet(SHEET_URL, sheet = "Kegiatan Pemeliharaan Tanaman Area Reklamasi AI")
pemeliharaan_reklamasi_bc <- read_sheet(SHEET_URL, sheet = "Kegiatan Pemeliharaan Tanaman Area Reklamasi BC")
parameter_keberhasilan_ai <- read_sheet(SHEET_URL, sheet = "Parameter Keberhasilan AI")
parameter_keberhasilan_bc <- read_sheet(SHEET_URL, sheet = "Parameter Keberhasilan BC")

# Keterangan tanggal update per card (sheet name: "keterangan").
# Expected columns: "Kartu" (key: visimisi, proses, area, project) and
# "Tanggal Update" (free text, e.g. "29/07/2026").
keterangan_data <- read_sheet(SHEET_URL, sheet = "keterangan")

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
        #showModal_visi_misi, #showModal_bisnis_proses, #showModal_area, #showModal_project {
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
        #showModal_visi_misi::before, #showModal_bisnis_proses::before,
        #showModal_area::before, #showModal_project::before {
          content: '';
          position: absolute;
          top: 0; left: -75%;
          width: 50%; height: 100%;
          background: linear-gradient(120deg, transparent, rgba(255,255,255,0.4), transparent);
          transform: skewX(-20deg);
          transition: left 0.5s ease;
        }
        #showModal_visi_misi:hover, #showModal_bisnis_proses:hover, #showModal_area:hover, #showModal_project:hover {
          background-color: #F7F7F7;
          color: #444F3F;
          transform: translateY(-2px);
        }
        #showModal_visi_misi:hover::before, #showModal_bisnis_proses:hover::before,
        #showModal_area:hover::before, #showModal_project:hover::before {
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
    h1("Revegetasi General Info"),
    br(),
    br(),
    
    div(class = "display-card",
        div(class = "feature-card",
            img(src = "https://encrypted-tbn0.gstatic.com/images?q=tbn:ANd9GcS-6F8vtzs_o26z5jIhAMfGRV2oWguFE5_TLli0wHXA8LeYRGVDf6HnJ51BRcLQKXZ5aG0&usqp=CAU"),
            div(class = "content",
                h3("Visi Misi"),
                uiOutput("update_date_visimisi"),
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
                      div(class = "ui button", id = "closeModal_visi_misi", "Close")
                    )
                  )
                )
            )
        ),
        div(class = "feature-card",
            img(src = "https://blue.kumparan.com/image/upload/fl_progressive,fl_lossy,c_fill,f_auto,q_auto:best,w_640/v1536366687/foqozjbquq4qulkmiywg.jpg"),
            div(class = "content",
                h3("Bisnis Proses"),
                uiOutput("update_date_proses"),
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
                            bulmaColumn(class = "column is-12", h2("Proses Reklamasi Tambang", style = "color: #000000; margin-bottom: 10px;"), div(class = "box", uiOutput("placeholder_definisi_reklamasi"))),
                            br(),
                            bulmaColumn(class = "column is-12", div(uiOutput("proses_reklamasi")))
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
                                                  bulmaColumn(div(uiOutput("penanaman_crops_pohon")))
                                      )
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_bisnis_proses", "Close")
                    )
                  )
                )
            )
        ),
        div(class = "feature-card",
            img(src = "https://lh3.googleusercontent.com/d/1C9KYxw20askwwES4oYVZo68lGzpRITsr"),
            div(class = "content",
                h3("Area"),
                uiOutput("update_date_area"),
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
                          bulmaColumn(class = "column is-12", h2("Traffic & Area Parkir Office RLI", style = "color: #000000; margin-bottom: 20px;"), div(uiOutput("area_office"))),
                          br(),
                          bulmaColumn(class = "column is-12", h2("Lokasi Project", style = "color: #000000; margin-bottom: 20px;"), div(uiOutput("lokasi_project1"), br(), uiOutput("lokasi_project2"), h3("2026", style = "text-align: center; margin-top: 10px;"))),
                          br(),
                          bulmaColumn(class = "column is-12", h2("Area Jamrek", style = "color: #000000; margin-bottom: 20px;"), div(uiOutput("area_jamrek"))),
                          br(),
                          bulmaColumn(class = "column is-12", h2("Pos Pelayanan Gawat Darurat (PPGD)", style = "color: #000000; margin-bottom: 20px;"), div(uiOutput("ppgd")))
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
        div(class = "feature-card",
            img(src = "https://encrypted-tbn0.gstatic.com/images?q=tbn:ANd9GcSsa7wX7vLi8bFGvmV0fJxB0VNGdfUcBybN9Q&s"),
            div(class = "content",
                h3("Project"),
                uiOutput("update_date_project"),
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
                          bulmaColumn(class = "column is-12", h2("Project RLI Revegetasi", style = "color: #000000; margin-bottom: 10px;"), div(reactableOutput("table_project_revegetasi"))),
                          br(),
                          bulmaColumn(h2("Kegiatan Pemeliharaan Tanaman Area Reklamasi AI", style = "color: #000000; margin-bottom: 0px;"),
                                      bulmaColumn(
                                        bulmaColumn(div(reactableOutput("table_pemeliharaan_reklamasi_ai"))),
                                        br()
                                      )
                          ),
                          br(),
                          bulmaColumn(h2("Kegiatan Pemeliharaan Tanaman Area Reklamasi BC", style = "color: #000000; margin-bottom: 0px;"),
                                      bulmaColumn(
                                        bulmaColumn(div(reactableOutput("table_pemeliharaan_reklamasi_bc"))),
                                        br(),
                                        bulmaColumn(div(uiOutput("aktivitas_pemeliharaan")))
                                      )
                          ),
                          br(),
                          bulmaColumn(h2("Kriteria Keberhasilan Tanaman Area Reklamasi AI", style = "color: #000000; margin-bottom: 0px;"),
                                      bulmaColumn(
                                        bulmaColumn(div(reactableOutput("table_parameter_keberhasilan_ai"))),
                                        br()
                                      )
                          ),
                          br(),
                          bulmaColumn(h2("Kriteria Keberhasilan Tanaman Area Reklamasi BC", style = "color: #000000; margin-bottom: 0px;"),
                                      bulmaColumn(
                                        bulmaColumn(div(reactableOutput("table_parameter_keberhasilan_bc"))),
                                        br(),
                                        bulmaColumn(div(uiOutput("img_keberhasilan")))
                                      )
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_project", "Close")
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
  # Looks up the "Tanggal Update" value for a given card key ("visimisi",
  # "proses", "area", "project") from the "keterangan" sheet. Returns NULL
  # if the key isn't found or is blank, in which case the caller should
  # render nothing.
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
  
  output$update_date_visimisi <- renderUI({ render_update_date("visimisi") })
  output$update_date_proses   <- renderUI({ render_update_date("proses") })
  output$update_date_area     <- renderUI({ render_update_date("area") })
  output$update_date_project  <- renderUI({ render_update_date("project") })
  
  observeEvent(input$showModal_visi_misi, {
    shinyjs::runjs("$('#myModal_visi_misi').modal({transition: 'scale', duration: 300}).modal('show');")
  })
  observeEvent(input$closeModal_visi_misi, {
    shinyjs::runjs("$('#myModal_visi_misi').modal('hide');")
  })
  observeEvent(input$showModal_bisnis_proses, {
    shinyjs::runjs("$('#myModal_bisnis_proses').modal({transition: 'scale', duration: 300}).modal('show');")
  })
  observeEvent(input$closeModal_bisnis_proses, {
    shinyjs::runjs("$('#myModal_bisnis_proses').modal('hide');")
  })
  observeEvent(input$showModal_area, {
    shinyjs::runjs("$('#myModal_area').modal({transition: 'scale', duration: 300}).modal('show');")
  })
  observeEvent(input$closeModal_area, {
    shinyjs::runjs("$('#myModal_area').modal('hide');")
  })
  observeEvent(input$showModal_project, {
    shinyjs::runjs("$('#myModal_project').modal({transition: 'scale', duration: 300}).modal('show');")
  })
  observeEvent(input$closeModal_project, {
    shinyjs::runjs("$('#myModal_project').modal('hide');")
  })
  
  # Card 1: Visi Misi
  #slide 2
  output$placeholder_intro <- renderUI({
    HTML("<p>PT Rehabilitasi Lingkungan Indonesia merupakan salah satu bisnis unit di Adaro Land yang mempunyai izin IUJP Nomor 60/1/IUJP/PMDN/2022, bergerak di bidang jasa kehutanan yang mendukung kegiatan reklamasi tambang yang merupakan kewajiban dari Perusahaan pemegang Izin Usaha Pertambangan (IUP). Untuk mewujudkan hal tersebut RLI memiliki visi dan misi sebagai berikut:
</p>")
  })
  
  output$placeholder_visi <- renderUI({
    HTML("<h3>Visi</h3><p>Menjadi perusahaan strategis yang mendorong pertumbuhan dan pengembangan bisnis berkelanjutan Adaro Andalan Indonesia Group di bidang jasa reklamasi area pertambangan, serta aktivitas penunjang pertambangan lainnya.</p>")
  })
  
  output$placeholder_misi <- renderUI({
    HTML("<h3>Misi</h3><p>Memenuhi kewajiban aktivitas reklamasi area pertambangan yang sesuai dengan peraturan perundang-undangan yang berlaku dan memberikan nilai tambah bagi Adaro Andalan Indonesia Group.</p>")
  })
  
  #Card 2: Bisnis Proses
  #slide 2
  output$scope_of_work <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1m83-JbW8huzDCmgaW81CHoPwTP9M01UJ",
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
      src = "https://lh3.googleusercontent.com/d/1EfoF5H-yle1ekEak7px0DWu_GCaqgx07",
      alt = "proses_reklamasi",
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #slide 7
  output$proses_penanaman <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1U985YGOHQDdj32wEIuOaBOAfDI7-mF6J",
      alt = "proses_penanaman",
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #slide 8
  output$keberhasilan_1 <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1zO4ZwX8CnDAyca3TzJ179KUlTvID2fml",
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
  output$penanaman_crops_pohon <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1SgHvDG59Fz11VpmEUQq3Blf7FbctUyrg",
      alt = "penanaman_crops_pohon",
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #Card 3: Area
  #slide 4
  output$area_office <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1r0KwyjYklC7xB0cHlUU8Kbybj0uaccxP",
      alt = "area_office",
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #slide 12
  output$lokasi_project1 <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1wsMZr2wUzzyBx02g6udQv0dNZaR2Qrq7",
      alt = "lokasi_project1",
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$lokasi_project2 <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1Z-zEorHsHKRIBRJnglg8-GYF7W3_ZP67",
      alt = "lokasi_project2",
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #slide 13
  output$area_jamrek <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1kFSYDE36SwvcQg7eHaftRAg9Zf9FAZ6Y",
      alt = "area_jamrek",
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #slide 14
  output$ppgd <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1nVx05ce34xJ9enFuCF2xqz-zAiUG8UhU",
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
  output$table_pemeliharaan_reklamasi_ai <- renderReactable({
    reactable(
      pemeliharaan_reklamasi_ai,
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
  
  output$table_pemeliharaan_reklamasi_bc <- renderReactable({
    reactable(
      pemeliharaan_reklamasi_bc,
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
      src = "https://lh3.googleusercontent.com/d/1Io8m2nlbsL2iM33IK9WQ9l5W83sYw-8U",
      alt = "aktivitas_pemeliharaan_ai&bc",
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  #slide 11 - split into AI & BC
  output$table_parameter_keberhasilan_ai <- renderReactable({
    reactable(
      parameter_keberhasilan_ai,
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
  
  output$table_parameter_keberhasilan_bc <- renderReactable({
    reactable(
      parameter_keberhasilan_bc,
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
      src = "https://lh3.googleusercontent.com/d/1_DlFxrVoJmHgQXaOuqAQykNjY9iL6L6V",
      alt = "img_keberhasilan_ai&bc",
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
}

shinyApp(ui, server)
