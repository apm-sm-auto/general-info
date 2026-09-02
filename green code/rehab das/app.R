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

# ---- Data ------------------------------------------------------------------

SHEET_URL <- "https://docs.google.com/spreadsheets/d/1YTP3XM-D7xeP6oSaoFNU5N-4pwObsi3pI87gDPNQxXI/edit?usp=sharing"

project_category_data <- read_sheet(SHEET_URL, sheet = "Kategorisasi_Project")
area_detail_data      <- read_sheet(SHEET_URL, sheet = "Detail Petak")
summary_resources_data <- read_sheet(SHEET_URL, sheet = "Summary Resources")
detail_vendor_data    <- read_sheet(SHEET_URL, sheet = "Detail Vendor")

# Keterangan tanggal update per card (sheet name: "keterangan").
# Expected columns: "Kartu" (key: project, area, summary, vendor) and
# "Tanggal Update" (free text, e.g. "29/07/2026").
keterangan_data <- read_sheet(SHEET_URL, sheet = "keterangan")

# ---- Area Detail: pre-compute totals + category list ------------------------
# TOTAL row must land at the end of each "Kategori Rehab DAS" group. Rows are
# sorted by that column first so they're contiguous, then grouped/summed by
# it (not Blok) so the TOTAL always lands at the bottom of its own category
# instead of mid-group. Done at top-level (not inside server) since the
# resulting category list is also needed to build the UI's filter dropdown.
GROUP_COL <- "Kategori Rehab DAS"

# Only these 5 columns get aggregated into the TOTAL row. Everything else
# (e.g. "Tahun Tanam") is left NA in the TOTAL row instead of being summed,
# since summing a year column produces a meaningless number.
area_num_cols <- c(
  "Luas RKP (Ha)", "Area Terkendala (Ha)", "Luas Efektif (Ha)",
  "Sudah Serah Terima", "Sisa Belum Serah Terima"
)

area_detail_data <- area_detail_data %>%
  mutate(across(all_of(area_num_cols), ~ as.numeric(as.character(.))))

if (!GROUP_COL %in% names(area_detail_data)) {
  warning(sprintf(
    "Column '%s' not found in Detail Petak sheet (columns present: %s). Falling back to grouping by 'Blok'.",
    GROUP_COL, paste(names(area_detail_data), collapse = ", ")
  ))
  GROUP_COL <- "Blok"
}

area_with_totals <- area_detail_data %>%
  arrange(.data[[GROUP_COL]]) %>%
  group_by(.data[[GROUP_COL]]) %>%
  group_modify(~ {
    dat <- .x
    
    # Build the TOTAL row: only area_num_cols get summed, every other
    # column (Tahun Tanam, Kecamatan, Petak, ...) stays NA/blank.
    total_row <- as_tibble(setNames(
      lapply(names(dat), function(nm) {
        if (nm %in% area_num_cols) sum(dat[[nm]], na.rm = TRUE) else NA
      }),
      names(dat)
    ))
    
    total_row[[GROUP_COL]] <- unique(dat[[GROUP_COL]])
    if (GROUP_COL != "Blok") total_row$Blok <- "TOTAL"
    total_row$is_total <- TRUE
    
    bind_rows(dat %>% mutate(is_total = FALSE), total_row)
  }) %>%
  ungroup()

kategori_choices <- sort(unique(area_with_totals[[GROUP_COL]]))

# Modal IDs used throughout the UI and to wire up show/hide observers.
MODAL_IDS <- c("project_category", "area_detail", "summary_resources", "detail_vendor")


# ---- Shared reactable styling -----------------------------------------------

# Standard theme reused by every table in the app.
app_theme <- reactableTheme(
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

# Default per-cell style: white background, black text, centered.
default_cell_def <- colDef(
  align = "center",
  style = list(background = "white", color = "black")
)

# Wraps a plain reactable() call with the shared theme/defaults, so each
# card's server block only needs to specify what's actually different
# about that table (columns, grouping, row styling, etc.).
make_table <- function(data, ..., bordered = FALSE, pagination = FALSE, searchable = TRUE) {
  reactable(
    data,
    striped = FALSE,
    bordered = bordered,
    searchable = searchable,
    highlight = TRUE,
    pagination = pagination,
    defaultColDef = default_cell_def,
    theme = app_theme,
    ...
  )
}

# Style helper for "Summary Resources": category rows (from main_categories)
# are bolded with a light background + bottom border; detail rows are plain
# (with a left indent on the Item column). Avoids repeating this function
# body once per column.
category_row_style <- function(is_category_vec, indent_first_col = FALSE) {
  function(value, index) {
    if (isTRUE(is_category_vec[index])) {
      list(
        color = "black",
        fontWeight = "bold",
        backgroundColor = "#f8f9fa",
        borderBottom = "1px solid #dee2e6"
      )
    } else if (indent_first_col) {
      list(color = "black", paddingLeft = "20px", fontWeight = "normal")
    } else {
      list(color = "black", fontWeight = "normal")
    }
  }
}


# ---- UI ----------------------------------------------------------------------

# One "feature card" (image + title + modal trigger) so each of the four
# cards below is a single declarative call instead of ~25 lines of
# hand-nested divs each. `update_key`, if given, renders a "Last Updated"
# badge under the title, sourced from output$update_date_<update_key>
# (see server -- looked up from the "keterangan" sheet).
feature_card <- function(modal_id, title, img_src, modal_content, update_key = NULL) {
  div(class = "feature-card",
      img(src = img_src),
      div(class = "content",
          h3(title),
          if (!is.null(update_key)) uiOutput(paste0("update_date_", update_key)),
          semanticPage(
            title = modal_id,
            shinyjs::useShinyjs(),
            bulmaActionButton(paste0("showModal_", modal_id), tags$b("More Information"), wrap = FALSE),
            div(
              class = "ui modal",
              id = paste0("myModal_", modal_id),
              style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
              div(class = "header", title),
              div(class = "content", br(), modal_content),
              div(
                class = "actions",
                div(class = "ui button", id = paste0("closeModal_", modal_id), "Close")
              )
            )
          )
      )
  )
}

# A single full-width reactable inside the white "box" wrapper used in every modal.
table_box <- function(output_id) {
  bulmaColumns(
    bulmaColumn(class = "column is-12", div(class = "box", reactableOutput(output_id)))
  )
}

ui <- fluidPage(
  
  bulmaHero(
    tags$head(
      tags$style(HTML("
        html {
          /* Stops Chrome from auto-dark-theming native form controls
             (select/option lists) when the OS is set to a dark theme --
             without this, dropdown list text can render white-on-white
             even though our own CSS says black-on-white. */
          color-scheme: light;
        }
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
        #showModal_project_category, #showModal_area_detail, #showModal_summary_resources, #showModal_detail_vendor {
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
        #showModal_project_category::before, #showModal_area_detail::before,
        #showModal_summary_resources::before, #showModal_detail_vendor::before {
          content: '';
          position: absolute;
          top: 0; left: -75%;
          width: 50%; height: 100%;
          background: linear-gradient(120deg, transparent, rgba(255,255,255,0.4), transparent);
          transform: skewX(-20deg);
          transition: left 0.5s ease;
        }
        #showModal_project_category:hover, #showModal_area_detail:hover,
        #showModal_summary_resources:hover, #showModal_detail_vendor:hover {
          background-color: #F7F7F7;
          color: #444F3F;
          transform: translateY(-2px);
        }
        #showModal_project_category:hover::before, #showModal_area_detail:hover::before,
        #showModal_summary_resources:hover::before, #showModal_detail_vendor:hover::before {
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

        /* Kept from the original Discover More Activities styling: these
           fix real white-on-white text bugs on this app's reactable +
           selectize inputs, so they're preserved rather than dropped. */
        .reactable .rt-td { color: black !important; }
        .selectize-control.single .selectize-input,
        .selectize-control.single .selectize-input input,
        .selectize-dropdown,
        .selectize-dropdown.single,
        .selectize-dropdown-content,
        .selectize-dropdown.single .selectize-dropdown-content,
        select, .form-control {
          color: black !important;
          background-color: white !important;
          color-scheme: light;
        }
        select option {
          color: black !important;
          background-color: white !important;
        }
        /* Broadened: don't require the '.single' class on the dropdown
           wrapper -- some selectize.js versions omit it, which meant this
           rule was silently never matching and the option list rendered
           with no visible text at all. */
        .selectize-dropdown .option,
        .selectize-dropdown .option *,
        .selectize-dropdown-content .option,
        .selectize-dropdown-content .option * {
          color: black !important;
          background-color: white !important;
        }
        .selectize-dropdown .option.active,
        .selectize-dropdown-content .option.active {
          background-color: #f0f0f0 !important;
        }
        .selectize-control.single .selectize-input .item,
        .selectize-control.single .selectize-input .item * {
          color: black !important;
        }

        /* Fomantic-UI dropdown (used for the Area Detail kategori filter,
           via shiny.semantic::dropdown_input) -- forces black-on-white
           regardless of theme, since this widget replaced the native
           <select> that kept rendering with invisible option text. */
        #area_kategori_filter.ui.dropdown,
        #area_kategori_filter.ui.dropdown .text,
        #area_kategori_filter.ui.dropdown .menu,
        #area_kategori_filter.ui.dropdown .menu > .item {
          color: black !important;
          background-color: white !important;
        }
        #area_kategori_filter.ui.dropdown .menu > .item:hover,
        #area_kategori_filter.ui.dropdown .menu > .item.selected {
          background-color: #f0f0f0 !important;
          color: black !important;
        }
      "))
    ),
    br(),
    h1("Rehab DAS General Info"),
    br(),
    br(),
    
    div(class = "display-card",
        feature_card(
          "project_category", "Project Category",
          "https://cdn.antaranews.com/cache/1200x800/2024/01/22/Foto-DAS-Adaro.jpeg",
          table_box("project_category_section1"),
          update_key = "project"
        ),
        feature_card(
          "area_detail", "Area Detail",
          "https://www.technogis.co.id/wp-content/uploads/2024/06/Aplikasi-Peta-Kawasan-Hutan-Memanfaatkan-Teknologi-untuk-Pengelolaan-Hutan.webp",
          bulmaColumns(
            bulmaColumn(class = "column is-12",
                        div(class = "box",
                            div(class = "horizontal",
                                style = "gap: 10px; justify-content: flex-end; margin-bottom: 12px; flex-wrap: wrap;",
                                div(
                                  style = "width: 260px; text-align: left;",
                                  shiny.semantic::dropdown_input(
                                    "area_kategori_filter",
                                    choices = c("All Kategori Rehab DAS", kategori_choices),
                                    choices_value = c("", kategori_choices),
                                    default_text = "All Kategori Rehab DAS",
                                    value = ""
                                  )
                                ),
                                textInput(
                                  "area_search", label = NULL,
                                  placeholder = "Search...", width = "220px"
                                )
                            ),
                            reactableOutput("area_detail_main")
                        )
            )
          ),
          update_key = "area"
        ),
        feature_card(
          "summary_resources", "Summary Resources",
          "https://akcdn.detik.net.id/visual/2015/05/28/dac4cddc-4bc0-433a-9a50-e41ff01c133a_169.jpg?w=1200",
          table_box("summary_resources_section"),
          update_key = "summary"
        ),
        feature_card(
          "detail_vendor", "Detail Vendor",
          "https://assetd.kompas.id/rcs7pX7CGTp5SUfEzPkhAh236XI=/fit-in/1024x855/filters:format(webp):quality(80)/https://asset.kgnewsroom.com/photo/pre/2020/11/08/4ecb30c2-2163-49fc-b16d-755c680be144_JPG.jpg",
          table_box("detail_vendor"),
          update_key = "vendor"
        )
    )
  )
)


# ---- Server ------------------------------------------------------------------

server <- function(input, output, session) {
  
  # ---- Keterangan tanggal update per card ----
  # Looks up the "Tanggal Update" value for a given card key ("project",
  # "area", "summary", "vendor") from the "keterangan" sheet. Returns NULL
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
  
  output$update_date_project <- renderUI({ render_update_date("project") })
  output$update_date_area    <- renderUI({ render_update_date("area") })
  output$update_date_summary <- renderUI({ render_update_date("summary") })
  output$update_date_vendor  <- renderUI({ render_update_date("vendor") })
  
  # Wire up show/hide for every modal in one loop instead of 4 repeated pairs.
  lapply(MODAL_IDS, function(id) {
    observeEvent(input[[paste0("showModal_", id)]], {
      shinyjs::runjs(sprintf("$('#myModal_%s').modal({transition: 'scale', duration: 300}).modal('show');", id))
    })
    observeEvent(input[[paste0("closeModal_", id)]], {
      shinyjs::runjs(sprintf("$('#myModal_%s').modal('hide');", id))
    })
  })
  
  # ---- Card 1: Project Category ----
  # Kategorisasi_Project sheet: Kategori | Wilayah | Lokasi DAS | Pemangku |
  # Jumlah Blok | Luas Total (Ha). Each row is already one Kategori, so this
  # is a plain table -- no grouping/aggregation needed.
  output$project_category_section1 <- renderReactable({
    make_table(
      project_category_data,
      bordered = TRUE,
      columns = list(
        Kategori = colDef(align = "left", style = list(fontWeight = "bold", background = "white", color = "black")),
        Wilayah = colDef(align = "center"),
        `Lokasi DAS` = colDef(align = "left"),
        Pemangku = colDef(align = "left"),
        `Jumlah Blok` = colDef(align = "center"),
        `Luas Total (Ha)` = colDef(align = "center", format = colFormat(digits = 2))
      )
    )
  })
  
  # ---- Card 2: Area Detail ----
  # Kategori dropdown + free-text search live outside the table (in the UI,
  # above reactableOutput) instead of reactable's built-in per-column filter
  # row / search box, so both controls sit inline together. This reactive
  # applies both to the pre-computed area_with_totals (see top-level data
  # prep) and feeds the filtered result straight into the table.
  area_filtered <- reactive({
    dat <- area_with_totals
    
    if (!is.null(input$area_kategori_filter) && nzchar(input$area_kategori_filter)) {
      dat <- dat[dat[[GROUP_COL]] == input$area_kategori_filter, , drop = FALSE]
    }
    
    if (!is.null(input$area_search) && nzchar(trimws(input$area_search))) {
      term <- trimws(input$area_search)
      match_rows <- apply(dat, 1, function(row) any(grepl(term, row, ignore.case = TRUE)))
      dat <- dat[match_rows, , drop = FALSE]
    }
    
    dat
  })
  
  output$area_detail_main <- renderReactable({
    dat <- area_filtered()
    
    make_table(
      dat,
      pagination = TRUE,
      searchable = FALSE,
      rowStyle = function(index) {
        if (isTRUE(dat$is_total[index])) {
          list(
            color = "black",
            backgroundColor = "#f8f9fa",
            borderTop = "1px solid #dee2e6",
            borderBottom = "1px solid #dee2e6",
            fontWeight = "bold"
          )
        } else {
          list()
        }
      },
      columns = list(
        `Luas RKP (Ha)` = colDef(format = colFormat(digits = 2)),
        `Area Terkendala (Ha)` = colDef(format = colFormat(digits = 2)),
        `Luas Efektif (Ha)` = colDef(format = colFormat(digits = 2)),
        `Sudah Serah Terima` = colDef(format = colFormat(digits = 2)),
        `Sisa Belum Serah Terima` = colDef(format = colFormat(digits = 2)),
        User = colDef(show = FALSE),
        is_total = colDef(show = FALSE)
      )
    )
  })
  
  # ---- Card 3: Summary Resources ----
  main_categories <- c("Sewa Rumah", "Tenaga Kerja", "Mobil", "Vendor Pelaksanaan Rehab DAS")
  
  summary_resources_data <- summary_resources_data %>%
    mutate(is_category = Item %in% main_categories)
  
  cat_style <- category_row_style(summary_resources_data$is_category)
  item_style <- category_row_style(summary_resources_data$is_category, indent_first_col = TRUE)
  
  output$summary_resources_section <- renderReactable({
    make_table(
      summary_resources_data,
      columns = list(
        is_category = colDef(show = FALSE),
        Item = colDef(align = "left", style = item_style),
        `Kalsel (AI)` = colDef(style = cat_style),
        `Kalteng (MC)` = colDef(style = cat_style),
        `Menoreh (AI)` = colDef(style = cat_style),
        `Jabar (AI)` = colDef(style = cat_style),
        Keterangan = colDef(align = "left", style = cat_style)
      )
    )
  })
  
  # ---- Card 4: Detail Vendor ----
  output$detail_vendor <- renderReactable({
    make_table(detail_vendor_data, pagination = TRUE)
  })
  
}

shinyApp(ui, server)
