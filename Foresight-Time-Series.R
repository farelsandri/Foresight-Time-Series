library(shiny)
library(shinydashboard)
library(forecast)
library(ggplot2)
library(tseries)
library(DT)
library(readxl) 
library(shinycssloaders)
library(shinyBS)
library(plotly)

# ==============================================================================
# 1. INTERMUKA PENGGUNA (UI)
# ==============================================================================
ui <- dashboardPage(
  skin = "green",
  dashboardHeader(title = "Foresight Dashboard"),
  dashboardSidebar(
    fileInput("file", "Pilih File yang Ingin di Analisis (CSV / Excel)", 
              accept = c(".csv", ".xlsx", ".xls")),
    selectInput("freq_choice", "Frekuensi Data:", 
                choices = c("Bulanan (12)" = 12, "Tahunan (1)" = 1, "Mingguan (52)" = 52)),
    checkboxInput("use_tsclean", "Bersihkan Outlier Otomatis (tsclean)", value = FALSE),
    
    # Dropdown Pemilih Kolom Variabel Dinamis
    uiOutput("select_y_variable"),
    
    hr(),
    sliderInput("train_ratio", "Proporsi Data Training (%):", 
                min = 50, max = 95, value = 80, step = 5),
    hr(),
    checkboxGroupInput("selected_methods", "Metode yang Dievaluasi:",
                       choices = c("SES" = "SES", 
                                   "DES (Holt's)" = "DES", 
                                   "TES (Holt-Winters)" = "TES",
                                   "ARIMA / SARIMA" = "ARIMA"),
                       selected = c("SES", "DES", "TES", "ARIMA")),
    checkboxInput("custom_arima", "Atur Parameter ARIMA Manual", value = FALSE),
    conditionalPanel(
      condition = "input.custom_arima == true",
      fluidRow(style = "margin: 0px 5px;",
               column(4, style = "padding: 2px;", numericInput("arima_p", "p", value = 1, min = 0, max = 5, step = 1)),
               column(4, style = "padding: 2px;", numericInput("arima_d", "d", value = 1, min = 0, max = 2, step = 1)),
               column(4, style = "padding: 2px;", numericInput("arima_q", "q", value = 1, min = 0, max = 5, step = 1))
      )
    ),
    hr(),
    numericInput("fh", "Horizon Peramalan ke Depan:", value = 12, min = 1),
    
    # Tour Guide Button
    actionButton("btn_guide", "Panduan Penggunaan", icon = icon("info-circle"), class = "btn-info", style = "width: 90%; margin: 10px 5%; font-weight: 600;"),
    
    # Tooltips
    bsTooltip("file", "Pilih file CSV atau Excel yang berisi data runtun waktu historis.", placement = "right", trigger = "hover"),
    bsTooltip("freq_choice", "Tentukan frekuensi data runtun waktu (misal: 12 untuk bulanan, 1 untuk tahunan, 52 untuk mingguan).", placement = "right", trigger = "hover"),
    bsTooltip("use_tsclean", "Mendeteksi dan membersihkan outlier secara otomatis menggunakan fungsi tsclean sebelum pemodelan.", placement = "right", trigger = "hover"),
    bsTooltip("train_ratio", "Proporsi data historis (%) yang dialokasikan sebagai data training untuk melatih model.", placement = "right", trigger = "hover"),
    bsTooltip("selected_methods", "Pilih metode peramalan yang ingin dibandingkan tingkat akurasinya.", placement = "right", trigger = "hover"),
    bsTooltip("custom_arima", "Aktifkan untuk mengatur parameter ARIMA (p, d, q) secara manual.", placement = "right", trigger = "hover"),
    bsTooltip("fh", "Horizon peramalan adalah jumlah periode waktu ke depan yang ingin diproyeksikan.", placement = "right", trigger = "hover"),
    bsTooltip("btn_guide", "Klik untuk membuka panduan interaktif langkah penggunaan aplikasi.", placement = "right", trigger = "hover")
  ),
  dashboardBody(
    tags$head(
      tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Plus+Jakarta+Sans:wght@300;400;500;600;700&display=swap"),
      tags$style(HTML("
        /* Custom Font & Global Glass Background */
        body, .wrapper, .content-wrapper, .right-side, .main-sidebar, .left-side {
          font-family: 'Plus Jakarta Sans', sans-serif !important;
          background: linear-gradient(135deg, #0b132b 0%, #1c2541 50%, #3a506b 100%) !important;
          color: #f1f5f9 !important;
        }
        
        /* Glass Header Styles */
        .main-header .logo {
          background: rgba(255, 255, 255, 0.08) !important;
          backdrop-filter: blur(10px) !important;
          -webkit-backdrop-filter: blur(10px) !important;
          border-bottom: 1px solid rgba(255, 255, 255, 0.15) !important;
          border-right: 1px solid rgba(255, 255, 255, 0.15) !important;
          color: #ffffff !important;
          font-weight: 700 !important;
        }
        .main-header .navbar {
          background: rgba(255, 255, 255, 0.05) !important;
          backdrop-filter: blur(10px) !important;
          -webkit-backdrop-filter: blur(10px) !important;
          border-bottom: 1px solid rgba(255, 255, 255, 0.15) !important;
        }
        
        /* Glass Sidebar Styles */
        .main-sidebar {
          background: rgba(255, 255, 255, 0.03) !important;
          backdrop-filter: blur(15px) !important;
          -webkit-backdrop-filter: blur(15px) !important;
          border-right: 1px solid rgba(255, 255, 255, 0.1) !important;
        }
        .sidebar {
          color: #e2e8f0 !important;
        }
        .sidebar-menu > li > a {
          color: #cbd5e1 !important;
        }
        .sidebar-menu > li:hover > a, .sidebar-menu > li.active > a {
          background: rgba(255, 255, 255, 0.1) !important;
          color: #ffffff !important;
        }
        
        /* Liquid Glass Card Boxes */
        .box, .info-box, .nav-tabs-custom {
          background: rgba(255, 255, 255, 0.12) !important;
          backdrop-filter: blur(16px) !important;
          -webkit-backdrop-filter: blur(16px) !important;
          border-radius: 20px !important;
          border: 1px solid rgba(255, 255, 255, 0.2) !important;
          box-shadow: 0 8px 32px 0 rgba(0, 0, 0, 0.25) !important;
          color: #f8fafc !important;
        }
        .box-header {
          border-top-left-radius: 19px !important;
          border-top-right-radius: 19px !important;
          border-bottom: 1px solid rgba(255, 255, 255, 0.15) !important;
          color: #ffffff !important;
        }
        .box-header .box-title {
          color: #ffffff !important;
          font-weight: 600 !important;
          text-shadow: 0 1px 2px rgba(0, 0, 0, 0.4) !important;
        }
        
        /* Tab Box Glassmorphism */
        .nav-tabs-custom {
          border: 1px solid rgba(255, 255, 255, 0.2) !important;
        }
        .nav-tabs-custom > .nav-tabs {
          background: transparent !important;
          border-bottom: 1px solid rgba(255, 255, 255, 0.15) !important;
          border-top-right-radius: 20px;
          border-top-left-radius: 20px;
        }
        .nav-tabs-custom > .nav-tabs > li > a {
          color: #cbd5e1 !important;
          border-radius: 10px 10px 0 0 !important;
        }
        .nav-tabs-custom > .nav-tabs > li > a:hover {
          background: rgba(255, 255, 255, 0.08) !important;
          color: #ffffff !important;
        }
        .nav-tabs-custom > .nav-tabs > li.active > a {
          background: rgba(255, 255, 255, 0.18) !important;
          color: #ffffff !important;
          border-top: none !important;
          border-left: none !important;
          border-right: none !important;
        }
        .nav-tabs-custom > .tab-content {
          background: transparent !important;
          border-bottom-right-radius: 20px;
          border-bottom-left-radius: 20px;
          color: #f8fafc !important;
        }
        
        /* Value Box styling (Glassmorphic) */
        .small-box {
          backdrop-filter: blur(12px) !important;
          -webkit-backdrop-filter: blur(12px) !important;
          border-radius: 20px !important;
          box-shadow: 0 8px 32px 0 rgba(0, 0, 0, 0.2) !important;
          transition: transform 0.2s ease-in-out, box-shadow 0.2s ease-in-out !important;
        }
        .small-box.bg-blue {
          background: rgba(0, 123, 255, 0.2) !important;
          border: 1px solid rgba(0, 123, 255, 0.35) !important;
        }
        .small-box.bg-green {
          background: rgba(40, 167, 69, 0.3) !important;
          border: 1px solid rgba(40, 167, 69, 0.45) !important;
        }
        .small-box.bg-purple {
          background: rgba(111, 66, 193, 0.25) !important;
          border: 1px solid rgba(111, 66, 193, 0.4) !important;
        }
        .small-box.bg-teal {
          background: rgba(32, 201, 151, 0.25) !important;
          border: 1px solid rgba(32, 201, 151, 0.4) !important;
        }
        .small-box.bg-aqua {
          background: rgba(23, 162, 184, 0.25) !important;
          border: 1px solid rgba(23, 162, 184, 0.4) !important;
        }
        .small-box:hover {
          transform: translateY(-5px) !important;
          box-shadow: 0 12px 40px 0 rgba(0, 0, 0, 0.3) !important;
        }
        .small-box .inner h3, .small-box .inner p {
          color: #ffffff !important;
          text-shadow: 0 1px 2px rgba(0, 0, 0, 0.3) !important;
        }
        
        /* Typography & Readability Fix */
        body, .content-wrapper, .wrapper, .box, h1, h2, h3, h4, h5, p, label, .control-label, .box-title, li, span {
          color: #FFFFFF !important;
          text-shadow: 1px 1px 3px rgba(0,0,0,0.5) !important;
        }
        
        /* Form Inputs & Fields (Glassmorphic styling) */
        .form-control, input, select, textarea {
          background: rgba(255, 255, 255, 0.1) !important;
          border: 1px solid rgba(255, 255, 255, 0.25) !important;
          color: #ffffff !important;
          border-radius: 8px !important;
        }
        .form-control:focus, input:focus, select:focus {
          background: rgba(255, 255, 255, 0.15) !important;
          border-color: rgba(255, 255, 255, 0.5) !important;
          box-shadow: 0 0 8px rgba(255, 255, 255, 0.2) !important;
          color: #ffffff !important;
        }
        select option {
          background-color: #1c2541 !important;
          color: #ffffff !important;
        }
        
        /* Selectize Input & Dropdown Styling (Glassmorphic) */
        .selectize-input, .selectize-input.focus, .selectize-input.dropdown-active {
          background: rgba(255, 255, 255, 0.1) !important;
          border: 1px solid rgba(255, 255, 255, 0.25) !important;
          color: #ffffff !important;
          border-radius: 8px !important;
          box-shadow: none !important;
        }
        .selectize-dropdown {
          background: #1c2541 !important;
          border: 1px solid rgba(255, 255, 255, 0.15) !important;
          border-radius: 8px !important;
          z-index: 10000 !important;
          box-shadow: 0 8px 16px rgba(0, 0, 0, 0.3) !important;
        }
        .selectize-dropdown-content .option {
          color: #e2e8f0 !important;
          background: #1c2541 !important;
          padding: 8px 12px !important;
        }
        .selectize-dropdown-content .option:hover, .selectize-dropdown-content .active {
          background: rgba(255, 255, 255, 0.15) !important;
          color: #ffffff !important;
        }
        .selectize-control.single .selectize-input:after {
          border-color: #ffffff transparent transparent transparent !important;
        }
        .selectize-control.single .selectize-input.dropdown-active:after {
          border-color: transparent transparent #ffffff transparent !important;
        }
        
        /* Button Styles (Glassmorphic) */
        .btn {
          background: rgba(255, 255, 255, 0.15) !important;
          border: 1px solid rgba(255, 255, 255, 0.25) !important;
          color: #ffffff !important;
          border-radius: 10px !important;
          transition: all 0.2s !important;
        }
        .btn:hover {
          background: rgba(255, 255, 255, 0.25) !important;
          border-color: rgba(255, 255, 255, 0.4) !important;
          color: #ffffff !important;
        }
        .btn-success {
          background: rgba(40, 167, 69, 0.4) !important;
          border-color: rgba(40, 167, 69, 0.5) !important;
        }
        .btn-success:hover {
          background: rgba(40, 167, 69, 0.6) !important;
        }
        .btn-danger {
          background: rgba(220, 53, 69, 0.4) !important;
          border-color: rgba(220, 53, 69, 0.5) !important;
        }
        .btn-danger:hover {
          background: rgba(220, 53, 69, 0.6) !important;
        }
        .btn-info {
          background: rgba(23, 162, 184, 0.4) !important;
          border-color: rgba(23, 162, 184, 0.5) !important;
        }
        .btn-info:hover {
          background: rgba(23, 162, 184, 0.6) !important;
        }
        .btn-primary {
          background: rgba(0, 123, 255, 0.4) !important;
          border-color: rgba(0, 123, 255, 0.5) !important;
        }
        .btn-primary:hover {
          background: rgba(0, 123, 255, 0.6) !important;
        }
        
        /* Callout & List Group Items */
        .callout.callout-success {
          background: rgba(40, 167, 69, 0.15) !important;
          border: 1px solid rgba(40, 167, 69, 0.3) !important;
          border-left-width: 5px !important;
          color: #ffffff !important;
          border-radius: 8px !important;
        }
        .list-group-item {
          background: rgba(255, 255, 255, 0.05) !important;
          border: 1px solid rgba(255, 255, 255, 0.1) !important;
          color: #ffffff !important;
        }
        
        /* DT Table Readability Fix */
        .dataTables_wrapper, .dataTables_info, table.dataTable {
          color: #000000 !important;
          text-shadow: none !important;
          background: rgba(255,255,255,0.9) !important;
          border-radius: 10px;
          padding: 10px;
        }
        table.dataTable tbody tr {
          background-color: transparent !important;
        }
        table.dataTable tbody tr:hover {
          background-color: rgba(0, 0, 0, 0.05) !important;
        }
        .dataTables_wrapper .dataTables_paginate .paginate_button {
          color: #000000 !important;
        }
        .dataTable td input {
          background: rgba(255, 255, 255, 0.9) !important;
          color: #000000 !important;
          border: 1px solid rgba(0, 0, 0, 0.2) !important;
        }
        .dataTables_wrapper label, .dataTables_wrapper span, .dataTables_wrapper th, .dataTables_wrapper td {
          color: #000000 !important;
          text-shadow: none !important;
        }
        
        /* Alert Card Readability Fix */
        .alert-card, .alert-card h1, .alert-card h2, .alert-card h3, .alert-card h4, .alert-card h5, .alert-card p, .alert-card td, .alert-card span, .alert-card th {
          color: #1e293b !important;
          text-shadow: none !important;
        }
        
        /* Modal Dialog Font Contrast Fix (Dark text on white background) */
        .modal-dialog, .modal-content, .modal-header, .modal-body, .modal-footer,
        .modal-content h1, .modal-content h2, .modal-content h3, .modal-content h4, .modal-content h5, 
        .modal-content p, .modal-content li, .modal-content span, .modal-content td, .modal-content th, .modal-content div, .modal-title {
          color: #0f172a !important;
          text-shadow: none !important;
        }
        
        /* Onboarding Text Contrast Fix (Light/white text on dark background) */
        .onboarding-container, .onboarding-container h3, .onboarding-container h4, .onboarding-container p, .onboarding-container li {
          color: #ffffff !important;
          text-shadow: 1px 1px 3px rgba(0,0,0,0.5) !important;
        }
        .onboarding-subtext {
          color: #cbd5e1 !important;
          text-shadow: 1px 1px 3px rgba(0,0,0,0.5) !important;
        }
        
        /* Box & Tab Overflow Fix for Selectize Dropdowns */
        .box {
          position: relative;
          z-index: 10;
          overflow: visible !important;
        }
        .box-body, .nav-tabs-custom, .tab-content, .tab-pane {
          overflow: visible !important;
        }
        /* Elevate z-index of the box when input dropdown is active */
        .box:focus-within {
          z-index: 50 !important;
        }
      "))
    ),
    uiOutput("main_content_ui")
  )
)

# ==============================================================================
# 2. LOGIKA PEMROSESAN (SERVER)
# ==============================================================================
server <- function(input, output, session) {
  
  v <- reactiveValues(data = NULL, original_backup = NULL, raw_data = NULL)
  
  # DITAMBAHKAN PENGAMAN: Tampilkan panduan secara otomatis saat aplikasi dibuka pertama kali
  showModal(modalDialog(
    title = tags$div(
      style = "display: flex; align-items: center;",
      icon("info-circle", class = "text-info", style = "margin-right: 10px; font-size: 24px;"),
      tags$h3("Panduan Mulai Cepat (Quick Start)", style = "margin: 0; font-weight: 700; color: #2c3e50;")
    ),
    easyClose = TRUE,
    footer = modalButton("Saya Mengerti, Mulai!", icon = icon("check")),
    size = "m",
    HTML("
      <div style='font-size: 15px; line-height: 1.6; color: #2c3e50;'>
        <p>Halo! Selamat datang di <b>Dashboard Peramalan Runtun Waktu</b>. Berikut adalah langkah cepat untuk menganalisis data Anda:</p>
        <hr style='margin: 10px 0;'>
        <ol style='padding-left: 20px;'>
          <li style='margin-bottom: 8px;'><b>1. Unggah File:</b> Klik tombol <i>'Browse...'</i> di sidebar kiri, lalu pilih file CSV atau Excel data Anda.</li>
          <li style='margin-bottom: 8px;'><b>2. Konfigurasi Waktu:</b> Pilih Frekuensi Data (Bulanan, Mingguan, atau Tahunan) di sidebar kiri.</li>
          <li style='margin-bottom: 8px;'><b>3. Edit & Analisis:</b> Data Anda akan dimuat secara otomatis. Anda bisa mengedit sel langsung di tabel atau mencoba simulasi krisis (shock).</li>
          <li style='margin-bottom: 8px;'><b>4. Bandingkan Akurasi:</b> Sistem secara otomatis membandingkan metode (SES, DES, TES, ARIMA) dan merekomendasikan yang terbaik.</li>
          <li style='margin-bottom: 8px;'><b>5. Proyeksi & Diagnostik:</b> Buka tab proyeksi untuk ramalan masa depan dan tab diagnostik untuk melihat kelayakan statistik sisaan.</li>
        </ol>
        <p style='margin-top: 15px; font-size: 13px; color: #666;'>💡 Tips: Klik tombol <b>Panduan Penggunaan</b> di sidebar kiri kapan saja untuk membuka panduan ini kembali.</p>
      </div>
    ")
  ))
  
  # DITAMBAHKAN PENGAMAN: Render UI dinamis (Onboarding Guide jika data kosong, TabBox utama jika terisi)
  output$main_content_ui <- renderUI({
    if (is.null(v$data)) {
      fluidRow(
        box(title = "Selamat Datang di Dashboard Peramalan Runtun Waktu", width = 12, status = "primary", solidHeader = TRUE,
            div(style = "padding: 20px; font-size: 16px; line-height: 1.8;", class = "onboarding-container",
                h3("Panduan Mulai Cepat untuk Pengguna Awam 🚀", style = "font-weight: 700; margin-top: 0; color: #ffffff !important;"),
                p("Dashboard ini dirancang untuk mempermudah Anda menganalisis dan memproyeksikan data runtun waktu (time series) secara otomatis menggunakan metode statistik tingkat lanjut."),
                hr(style = "border-top: 1px solid rgba(255,255,255,0.15);"),
                p(HTML("Klik tombol <b>Browse...</b> di sidebar kiri untuk mengunggah berkas CSV atau Excel data Anda."))
            )
        )
      )
    } else {
      tabBox(width = 12,
             tabPanel("Data Editor & Data Splitting",
                      p("Berkas berhasil dimuat! Setup dasar framework R Shiny telah berhasil berjalan."))
      )
    }
  })
  
  v <- reactiveValues(data = NULL, original_backup = NULL, raw_data = NULL)
  
  # Pipeline Parsing Universal (Otomatis Merapikan Header & Nama Negara ke Kolom Atas)
  observeEvent(input$file, {
    req(input$file) # DITAMBAHKAN PENGAMAN: Pastikan file tidak NULL
    
    tryCatch({
      ext <- tools::file_ext(input$file$name)
      
      if (isTRUE(ext == "csv")) { # DITAMBAHKAN PENGAMAN: Cek kondisi isTRUE
        first_line <- readLines(input$file$datapath, n = 1)
        # DITAMBAHKAN PENGAMAN: Cek kevalidan first_line dan grepl
        sep_char <- if(!is.na(first_line) && length(first_line) > 0 && isTRUE(grepl(";", first_line))) ";" else ","
        raw <- read.csv(input$file$datapath, sep = sep_char, header = FALSE, stringsAsFactors = FALSE)
      } else if (isTRUE(ext %in% c("xlsx", "xls"))) { # DITAMBAHKAN PENGAMAN: Cek kondisi isTRUE
        raw <- as.data.frame(read_excel(input$file$datapath, col_names = FALSE))
      } else {
        showNotification("Format file tidak didukung! Gunakan CSV atau Excel.", type = "error")
        return(NULL)
      }
      
      # DITAMBAHKAN PENGAMAN: Cek dimensi data masukan
      if (is.null(raw) || isTRUE(nrow(raw) == 0) || isTRUE(ncol(raw) == 0)) {
        showNotification("Berkas kosong atau tidak memiliki data.", type = "error")
        return(NULL)
      }
      
      months_indo <- c("Januari", "Februari", "Maret", "April", "Mei", "Juni", 
                       "Juli", "Agustus", "September", "Oktober", "November", "Desember")
      
      # Deteksi letak baris nama bulan
      layout_type <- "vertical"
      horizontal_row_idx <- NULL
      
      for (i in 1:min(10, nrow(raw))) {
        row_vals <- as.character(raw[i, ])
        # DITAMBAHKAN PENGAMAN: Pengecekan %in% dengan na.rm
        if (sum(row_vals %in% months_indo, na.rm = TRUE) > 3) {
          layout_type <- "horizontal"
          horizontal_row_idx <- i
          break
        }
      }
      
      if (isTRUE(layout_type == "horizontal")) { # DITAMBAHKAN PENGAMAN: Cek kondisi isTRUE
        # Logika Parsing Data Horizontal (1 Tahun & Banyak Tahun)
        req(horizontal_row_idx) # DITAMBAHKAN PENGAMAN: Pastikan index horizontal terdeteksi
        month_row <- as.character(raw[horizontal_row_idx, ])
        valid_time_cols <- which(month_row %in% months_indo)
        
        # DITAMBAHKAN PENGAMAN: Validasi keberadaan kolom bulan
        if (length(valid_time_cols) == 0) {
          stop("Tidak menemukan nama bulan Bahasa Indonesia di baris horizontal.")
        }
        
        year_row_idx <- horizontal_row_idx - 1
        year_row <- as.character(raw[year_row_idx, ])
        
        base_year <- "2025"
        for (r in 1:horizontal_row_idx) {
          for (c in 1:ncol(raw)) {
            cell_val <- as.character(raw[r, c])
            if (!is.na(cell_val)) { # DITAMBAHKAN PENGAMAN: Lindungi NA
              cell_clean <- gsub("[^0-9]", "", cell_val)
              if (isTRUE(nchar(cell_clean) == 4)) { base_year <- cell_clean; break }
            }
          }
        }
        
        calculated_years <- rep(base_year, length(year_row))
        current_running_year <- base_year
        for (c_idx in 1:length(year_row)) {
          cell_val <- year_row[c_idx]
          if (!is.na(cell_val)) { # DITAMBAHKAN PENGAMAN: Lindungi NA
            cell_clean <- gsub("[^0-9]", "", cell_val)
            if (isTRUE(nchar(cell_clean) == 4)) { current_running_year <- cell_clean }
          }
          calculated_years[c_idx] <- current_running_year
        }
        
        cat_names <- c()
        for (r_idx in (horizontal_row_idx + 1):nrow(raw)) {
          cat_name <- trimws(as.character(raw[r_idx, 1]))
          # DITAMBAHKAN PENGAMAN: Validasi panjang & NA pada cat_name
          if (!is.na(cat_name) && length(cat_name) > 0 && cat_name != "" && 
              !isTRUE(grepl("TOTAL", toupper(cat_name))) && !isTRUE(grepl("SUMBER", toupper(cat_name)))) {
            cat_names <- c(cat_names, cat_name)
          }
        }
        cat_names <- unique(cat_names)
        
        # DITAMBAHKAN PENGAMAN: Proteksi nama kategori kosong
        if (length(cat_names) == 0) {
          stop("Tidak mendeteksi nama variabel/kelompok pada kolom pertama.")
        }
        
        # Buat dataframe penampung dengan nama kolom
        df_final <- data.frame(matrix(0, nrow = length(valid_time_cols), ncol = (2 + length(cat_names))), check.names = FALSE)
        colnames(df_final) <- c("Tahun", "Bulan", cat_names)
        
        for (i in 1:length(valid_time_cols)) {
          m_idx <- valid_time_cols[i]
          df_final[i, "Tahun"] <- as.character(calculated_years[m_idx])
          df_final[i, "Bulan"] <- as.character(month_row[m_idx])
          
          for (r_idx in (horizontal_row_idx + 1):nrow(raw)) {
            cat_name <- trimws(as.character(raw[r_idx, 1]))
            if (!is.na(cat_name) && isTRUE(cat_name %in% cat_names)) { # DITAMBAHKAN PENGAMAN
              val_raw <- as.character(raw[r_idx, m_idx])
              val_clean <- as.numeric(gsub("[^0-9]", "", val_raw))
              # DITAMBAHKAN PENGAMAN: Sanitasi NA ke angka 0
              if (is.na(val_clean)) val_clean <- 0
              df_final[i, cat_name] <- val_clean
            }
          }
        }
        
        month_order <- match(df_final$Bulan, months_indo)
        df_final <- df_final[order(as.numeric(df_final$Tahun), month_order), ]
        rownames(df_final) <- NULL
        
      } else {
        # Logika Parsing Data Vertikal (Jika user mengunggah file vertikal csv bersih)
        # Cek apakah baris 1 berisi kata "Tahun" atau "Paspor" untuk menentukan baris header riil
        if (any(isTRUE(grepl("Tahun", raw[1,]))) || any(isTRUE(grepl("Bulan", raw[1,]))) || any(isTRUE(grepl("Malaysia", raw[1,])))) { # DITAMBAHKAN PENGAMAN
          header_row <- as.character(raw[1, ])
          df_final <- raw[2:nrow(raw), ]
        } else {
          header_row <- as.character(raw[2, ])
          # DITAMBAHKAN PENGAMAN: Mencegah if logical error di header_row[2]
          is_header_empty <- FALSE
          if (length(header_row) < 2) {
            is_header_empty <- TRUE
          } else if (is.na(header_row[2]) || isTRUE(header_row[2] == "")) {
            is_header_empty <- TRUE
          }
          if (is_header_empty) {
            header_row <- as.character(raw[1, ])
            df_final <- raw[4:nrow(raw), ]
          } else {
            df_final <- raw[4:nrow(raw), ]
          }
        }
        
        # DITAMBAHKAN PENGAMAN: Hindari mismatch colname length
        col_count <- min(length(header_row), ncol(df_final))
        colnames(df_final)[1:col_count] <- header_row[1:col_count]
        colnames(df_final)[1:2] <- c("Tahun", "Bulan")
        
        df_final <- df_final[!is.na(df_final$Bulan) & df_final$Bulan != "", ]
        df_final <- df_final[!is.na(df_final$Tahun) & !isTRUE(grepl("Sumber", df_final$Tahun)), ]
        
        # DITAMBAHKAN PENGAMAN: Cegah loop mundur/mundur teratur jika length < 2
        tahun_vector <- df_final$Tahun
        if (length(tahun_vector) >= 2) {
          for (i in 2:length(tahun_vector)) {
            if (is.na(tahun_vector[i]) || isTRUE(tahun_vector[i] == "") || isTRUE(trimws(tahun_vector[i]) == "")) {
              tahun_vector[i] <- tahun_vector[i-1]
            }
          }
        }
        df_final$Tahun <- tahun_vector
        
        for(c in 3:ncol(df_final)) {
          df_final[, c] <- as.numeric(gsub("[^0-9]", "", as.character(df_final[, c]))) # DITAMBAHKAN PENGAMAN
        }
      }
      
      for(c in 3:ncol(df_final)) {
        # DITAMBAHKAN PENGAMAN: Sanitasi NA ke angka 0 untuk data final
        if(any(is.na(df_final[, c]))) df_final[is.na(df_final[, c]), c] <- 0
      }
      
      v$data <- df_final
      v$original_backup <- df_final
      v$raw_data <- df_final
      
    }, error = function(e) {
      # DITAMBAHKAN PENGAMAN: Tampilkan notifikasi ramah saat parser gagal
      showNotification(
        paste("Struktur data tidak dikenali. Pastikan format tabel sesuai (Tahun, Bulan, Variabel). Detail:", e$message), 
        type = "error",
        duration = 10
      )
      return(NULL)
    })
  })
  
  
  output$select_y_variable <- renderUI({
    req(v$data)
    kolom_tersedia <- colnames(v$data)[3:ncol(v$data)]
    selectInput("selected_y", "Pilih Kelompok / Variabel (Y):", choices = kolom_tersedia)
  })
}

shinyApp(ui, server)
