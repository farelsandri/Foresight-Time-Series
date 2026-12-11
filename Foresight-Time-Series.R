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
                fluidRow(
                  column(4,
                         div(style = "background: rgba(0, 123, 255, 0.15); padding: 20px; border-radius: 12px; border: 1px solid rgba(0, 123, 255, 0.35); height: 260px;",
                             h4("1. Pilih & Unggah Data 📂", style = "font-weight: 600; color: #ffffff !important; margin-top: 0;"),
                             p(HTML("Klik tombol <b>Browse...</b> di sidebar kiri.")),
                             p("Unggah file data Anda (CSV/Excel). Pastikan file memiliki kolom Tahun, Bulan, dan data angka variabel Anda.", style = "font-size: 13px; color: #cbd5e1 !important;", class = "onboarding-subtext")
                         )
                  ),
                  column(4,
                         div(style = "background: rgba(40, 167, 69, 0.15); padding: 20px; border-radius: 12px; border: 1px solid rgba(40, 167, 69, 0.35); height: 260px;",
                             h4("2. Analisis & Simulasi 📊", style = "font-weight: 600; color: #ffffff !important; margin-top: 0;"),
                             p(HTML("Gunakan <b>Data Editor</b> untuk melihat data Anda, mengedit sel, atau menambahkan baris baru secara dinamis.")),
                             p("Anda juga dapat menyimulasikan dampak shock krisis (skenario ekstrim) pada data terbaru.", style = "font-size: 13px; color: #cbd5e1 !important;", class = "onboarding-subtext")
                         )
                  ),
                  column(4,
                         div(style = "background: rgba(23, 162, 184, 0.15); padding: 20px; border-radius: 12px; border: 1px solid rgba(23, 162, 184, 0.35); height: 260px;",
                             h4("3. Lihat Hasil Peramalan 🏆", style = "font-weight: 600; color: #ffffff !important; margin-top: 0;"),
                             p(HTML("Buka tab <b>Komparasi Akurasi</b> untuk melihat metode terbaik dengan galat terkecil.")),
                             p(HTML("Lihat grafik proyeksi masa depan di tab <b>Proyeksi Masa Depan</b> dan uji kelayakan di tab <b>Diagnostik Sisaan</b>."), style = "font-size: 13px; color: #cbd5e1 !important;", class = "onboarding-subtext")
                         )
                  )
                ),
                br(),
                h4("💡 Tips Penting:", style = "font-weight: 700; margin-top: 10px; color: #ffffff !important;"),
                tags$ul(style = "color: #ffffff !important;",
                  tags$li("Frekuensi data bawaan diset ke Bulanan (12). Anda dapat menggantinya ke Mingguan atau Tahunan di sidebar kiri sesuai jenis data Anda."),
                  tags$li("Aktifkan 'Bersihkan Outlier Otomatis' jika data Anda memiliki lonjakan ekstrem yang tidak wajar."),
                  tags$li("Klik tombol 'Panduan Penggunaan' di sidebar kiri kapan saja jika Anda membutuhkan penjelasan lebih detail.")
                )
            )
        )
      )
    } else {
      # Render the main tabBox
      tabBox(width = 12,
             tabPanel("Data Editor & Data Splitting",
                      fluidRow(
                        valueBoxOutput("total_rows_box", width = 4),
                        valueBoxOutput("year_range_box", width = 4),
                        valueBoxOutput("avg_value_box", width = 4)
                      ),
                      br(),
                      fluidRow(
                        box(title = "Preview Data yang di Input (Klik 2x pada sel untuk edit)", width = 7, status = "primary", solidHeader = TRUE, collapsible = TRUE,
                            DTOutput("table_clean"),
                            br(),
                            actionButton("btn_add", "Tambah Baris Baru", icon = icon("plus"), class = "btn-success"),
                            downloadButton("download_data", "Download Data CSV", class = "btn-info"),
                            actionButton("reset_data", "Reset Data ke Awal", icon = icon("refresh"), class = "btn-danger"),
                            actionButton("btn_del", "Hapus Baris Terpilih", icon = icon("trash"), class = "btn-danger"),
                            bsTooltip("download_data", "Unduh tabel data yang saat ini aktif ke format berkas CSV.", placement = "top", trigger = "hover"),
                            bsTooltip("reset_data", "Mengembalikan data ke kondisi awal hasil unggahan pertama kali.", placement = "top", trigger = "hover")),
                        
                        box(title = "Simulasi Shock Analysis (Skenario Krisis/Lonjakan)", width = 5, status = "danger", solidHeader = TRUE, collapsible = TRUE,
                            p("Simulasikan dampak kejadian luar biasa pada data historis terakhir."),
                            numericInput("shock_val", "Besaran Shock (Bisa negatif untuk penurunan):", value = -15000),
                            uiOutput("shock_context"),
                            numericInput("shock_duration", "Durasi Efek Shock (Bulan):", value = 3, min = 1),
                            actionButton("btn_shock", "Terapkan Efek Shock ke Data", icon = icon("bolt"), class = "btn-danger"),
                            actionButton("btn_reset_shock", "Reset ke Data Asli", icon = icon("undo"), class = "btn-default"))
                      ),
                      fluidRow(
                        box(title = "Uji Stasioneritas Data Terkini (ADF Test)", width = 12, status = "warning",
                            radioButtons("plot_diff_choice", "Tampilkan Grafik Stasioneritas:",
                                         choices = c("Data Terkini (d=0)" = 0, "Differencing 1 (d=1)" = 1, "Differencing 2 (d=2)" = 2), inline = TRUE),
                            withSpinner(plotOutput("preview_diff_plot"), type = 8, color = "#3c8dbc"),
                            uiOutput("adf_preview_test"))
                      )),
             
             tabPanel("Dekomposisi Runtun Waktu",
                      fluidRow(
                        box(title = "Pembedahan Komponen (Trend, Musiman, & Acak)", width = 12, status = "primary", solidHeader = TRUE,
                            withSpinner(plotOutput("decomp_plot"), type = 8, color = "#3c8dbc"),
                            p("Grafik di atas memecah data aktual Anda menjadi Tren jangka panjang, Pola Musiman tahunan, dan Sisaan/Acak."))
                      )),
             
             tabPanel("Komparasi Akurasi (Train vs Test Split)",
                      tags$div(style = "padding: 15px 15px 5px 15px;",
                               fluidRow(
                                 uiOutput("kpi_cards")
                               )
                      ),
                      br(),
                      fluidRow(
                        box(title = "Tabel Akurasi Komparatif & Perbandingan Visual (Diuji pada Data Testing)", width = 12, status = "success", solidHeader = TRUE,
                            fluidRow(
                              column(width = 5,
                                     tableOutput("accuracy_table"),
                                     br(),
                                     downloadButton("download_forecast", "Download Angka Hasil Ramalan (CSV)", class = "btn-primary"),
                                     bsTooltip("download_forecast", "Unduh tabel perbandingan data aktual dan proyeksi hasil ramalan model ke format CSV.", placement = "top", trigger = "hover"),
                                     p(tags$i(style = "margin-top: 15px; display: block; font-size: 12px;", "*Catatan: Evaluasi akurasi di bawah ini menggunakan data Testing untuk menghindari bias/overfitting."))
                              ),
                              column(width = 7,
                                     withSpinner(plotlyOutput("accuracy_bar_plot", height = "280px"), type = 8, color = "#3c8dbc")
                              )
                            )
                        )
                      ),
                      fluidRow(
                        box(title = "Rekomendasi & Kesimpulan Metode Terbaik", width = 12, status = "success", solidHeader = TRUE,
                            htmlOutput("kesimpulan_global"))
                      ),
                      fluidRow(
                        box(title = "Grafik Validasi Model (Data Historis vs Hasil Ramalan vs Data Testing)", width = 12, status = "info", solidHeader = TRUE,
                            withSpinner(plotlyOutput("comparison_plot", height = "500px"), type = 8, color = "#3c8dbc"))
                      ),
                      fluidRow(
                        box(title = "Interpretasi Kelayakan Akademik Setiap Metode", width = 12, status = "info", solidHeader = TRUE,
                            htmlOutput("kesimpulan_individual"))
                      ),
                      fluidRow(
                        box(title = "Kriteria Informasi Seleksi Model (AIC / BIC untuk Akademik)", width = 12, status = "primary", solidHeader = TRUE,
                            tableOutput("model_info_table"),
                            p(tags$i(style = "margin-top: 10px; display: block; font-size: 12px;", 
                                     "*Keterangan: AIC (Akaike Information Criterion) dan BIC (Bayesian Information Criterion) digunakan untuk penentuan kelayakan model secara formal. Model dengan nilai AIC/BIC terkecil dinilai paling optimal secara statistik.")))
                      )
             ),
             
             tabPanel("Proyeksi Masa Depan",
                      fluidRow(
                        box(title = "Proyeksi Horizon ke Depan (Menggunakan Seluruh Data)", width = 12, status = "primary", solidHeader = TRUE,
                            withSpinner(plotlyOutput("future_plot", height = "500px"), type = 8, color = "#3c8dbc"),
                            p("Grafik di atas memproyeksikan data ke depan menggunakan seluruh baris data historis yang tersedia (data training + testing disatukan)."),
                            p("Pita transparan di sekitar garis ramalan menunjukkan interval kepercayaan (80% dan 95%) untuk model terbaik, memberikan gambaran ketidakpastian statistik di masa depan.")
                        )
                      ),
                      fluidRow(
                        box(title = "Tabel Angka Hasil Proyeksi Masa Depan (Klik double untuk memantau sel)", width = 12, status = "success", solidHeader = TRUE,
                            DTOutput("future_table"),
                            br(),
                            downloadButton("download_future_csv", "Download Tabel Proyeksi (CSV)", class = "btn-success"),
                            bsTooltip("download_future_csv", "Unduh tabel hasil proyeksi masa depan beserta interval kepercayaan ke format CSV.", placement = "top", trigger = "hover")
                        )
                      ),
                      fluidRow(
                        box(title = "Simulator Target & Perencanaan Pertumbuhan (Goal Seeking & Growth Planner)", width = 12, status = "warning", solidHeader = TRUE, collapsible = TRUE,
                            p("Fitur Premium: Tentukan target pencapaian Anda di masa depan untuk menghitung laju pertumbuhan yang diperlukan secara otomatis, mengevaluasi kelayakannya secara statistik berdasarkan volatilitas historis, dan membandingkannya dengan proyeksi model terbaik."),
                            fluidRow(
                              column(4,
                                     uiOutput("goal_seeking_inputs")
                              ),
                              column(8,
                                     uiOutput("goal_seeking_results")
                              )
                            )
                        )
                      )
             ),
             
             tabPanel("Diagnostik Sisaan (Residuals)",
                      fluidRow(
                        box(title = "Pilih Model untuk Diagnostik", width = 12, status = "warning", solidHeader = TRUE,
                            selectInput("diag_model_choice", "Pilih Model yang Ingin Dianalisis Sisaannya:",
                                        choices = c("SES" = "SES", "DES (Holt's)" = "DES", "TES (Holt-Winters)" = "TES", "ARIMA / SARIMA" = "ARIMA"))
                        )
                      ),
                      fluidRow(
                        box(title = "Grafik Autokorelasi Sisaan (ACF & PACF)", width = 12, status = "primary", solidHeader = TRUE,
                            fluidRow(
                              column(6, withSpinner(plotOutput("acf_plot"), type = 8, color = "#3c8dbc")),
                              column(6, withSpinner(plotOutput("pacf_plot"), type = 8, color = "#3c8dbc"))
                            ),
                            p("ACF (Autocorrelation Function) dan PACF (Partial Autocorrelation Function) membantu mendeteksi apakah masih ada pola informasi yang tertinggal di dalam sisaan (residual). Batas garis biru putus-putus menunjukkan batas signifikansi 5%.")
                        )
                      ),
                      fluidRow(
                        box(title = "Uji Formal Asumsi Independensi (Ljung-Box Test)", width = 12, status = "info", solidHeader = TRUE,
                            uiOutput("ljung_box_result")
                        )
                      )
             )
      )
    }
  })
  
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
        # Cek apakah baris 1 berisi kata "Tahun" atau "Bulan" untuk menentukan baris header riil
        first_row_chars <- as.character(raw[1, ])
        if (any(grepl("Tahun", first_row_chars, ignore.case = TRUE), na.rm = TRUE) ||
            any(grepl("Bulan", first_row_chars, ignore.case = TRUE), na.rm = TRUE)) {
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
  
  # Dropdown Pilihan Variabel secara Dinamis di Sidebar Menu
  output$select_y_variable <- renderUI({
    req(v$data)
    kolom_tersedia <- colnames(v$data)[3:ncol(v$data)]
    selectInput("selected_y", "Pilih Kelompok / Variabel (Y):", choices = kolom_tersedia)
  })
  
  # Value Box: Total Baris Data
  output$total_rows_box <- renderValueBox({
    if (is.null(v$data)) {
      valueBox(
        value = "0",
        subtitle = "Total Baris Data",
        icon = icon("table"),
        color = "blue"
      )
    } else {
      valueBox(
        value = format(nrow(v$data), big.mark = ","),
        subtitle = "Total Baris Data",
        icon = icon("table"),
        color = "blue"
      )
    }
  })
  
  # Value Box: Rentang Tahun (Awal - Akhir)
  output$year_range_box <- renderValueBox({
    if (is.null(v$data)) {
      valueBox(
        value = "-",
        subtitle = "Rentang Tahun (Awal - Akhir)",
        icon = icon("calendar"),
        color = "green"
      )
    } else {
      years <- as.numeric(v$data$Tahun)
      if (length(years) > 0 && !any(is.na(years))) {
        range_str <- paste0(min(years), " - ", max(years))
      } else {
        range_str <- "-"
      }
      valueBox(
        value = range_str,
        subtitle = "Rentang Tahun (Awal - Akhir)",
        icon = icon("calendar"),
        color = "green"
      )
    }
  })
  
  # Value Box: Rata-rata Nilai (dari variabel Y yang dipilih)
  output$avg_value_box <- renderValueBox({
    if (is.null(v$data) || is.null(input$selected_y) || !(input$selected_y %in% colnames(v$data))) {
      valueBox(
        value = "-",
        subtitle = "Rata-rata Nilai (Y Terpilih)",
        icon = icon("chart-line"),
        color = "purple"
      )
    } else {
      val <- mean(v$data[[input$selected_y]], na.rm = TRUE)
      formatted_val <- if (is.na(val)) "-" else format(round(val, 2), big.mark = ",")
      valueBox(
        value = formatted_val,
        subtitle = paste0("Rata-rata Nilai (", input$selected_y, ")"),
        icon = icon("chart-line"),
        color = "purple"
      )
    }
  })
  
  # Tour Guide Modal Dialog
  observeEvent(input$btn_guide, {
    showModal(modalDialog(
      title = tags$div(
        style = "display: flex; align-items: center;",
        icon("info-circle", class = "text-info", style = "margin-right: 10px; font-size: 24px;"),
        tags$h3("Panduan Penggunaan Aplikasi", style = "margin: 0; font-weight: 700; color: #2c3e50;")
      ),
      easyClose = TRUE,
      footer = modalButton("Tutup", icon = icon("times")),
      size = "m",
      HTML("
        <div style='font-size: 15px; line-height: 1.6;'>
          <p>Selamat datang di <b>Dashboard Peramalan Runtun Waktu</b>. Silakan ikuti langkah-langkah berikut untuk menganalisis data Anda:</p>
          <hr style='margin: 10px 0;'>
          <ol style='padding-left: 20px;'>
            <li style='margin-bottom: 12px;'>
              <b>1. Upload Data</b><br>
              Gunakan tombol <i>'Pilih File yang Ingin di Analisis'</i> di sidebar kiri untuk mengunggah berkas Excel (.xlsx/.xls) atau CSV Anda.
            </li>
            <li style='margin-bottom: 12px;'>
              <b>2. Cek Stasioneritas</b><br>
              Lihat hasil <b>Uji ADF (Augmented Dickey-Fuller)</b> di bagian bawah tab pertama untuk mengecek apakah data sudah stasioner (p-value < 0.05). Jika belum, ubah grafik stasioneritas ke d=1 atau d=2.
            </li>
            <li style='margin-bottom: 12px;'>
              <b>3. Simulasi Shock</b><br>
              Simulasikan skenario lonjakan atau krisis pada kotak <i>'Simulasi Shock Analysis'</i> dengan memasukkan besaran shock dan durasinya, lalu klik <i>'Terapkan Efek Shock ke Data'</i>.
            </li>
            <li style='margin-bottom: 12px;'>
              <b>4. Cek Komparasi</b><br>
              Buka tab <i>'Komparasi Akurasi'</i> untuk melihat perbandingan performa model (SES, DES, TES, ARIMA) dan rekomendasi model terbaik berdasarkan nilai MAPE & RMSE terkecil.
            </li>
          </ol>
        </div>
      ")
    ))
  })
  
  # Download clean data as CSV
  output$download_data <- downloadHandler(
    filename = function() {
      paste0("data_clean_", Sys.Date(), ".csv")
    },
    content = function(file) {
      req(v$data)
      write.csv(v$data, file, row.names = FALSE)
    }
  )
  
  # Reset data to original uploaded backup
  observeEvent(input$reset_data, {
    req(v$raw_data)
    v$data <- v$raw_data
    showNotification("Data berhasil direset ke kondisi awal unggahan.", type = "warning")
  })
  
  # Dynamic percentage text context for Shock Analysis
  output$shock_context <- renderUI({
    req(v$data, input$selected_y, input$shock_val)
    mean_val <- mean(v$data[[input$selected_y]], na.rm = TRUE)
    if (is.na(mean_val) || mean_val == 0) {
      return(HTML("<div style='color: #666; font-size: 13px; margin: 5px 0;'>💡 Rata-rata data tidak valid.</div>"))
    }
    
    pct <- (input$shock_val / mean_val) * 100
    
    if (pct < 0) {
      color_style <- "color: #bd2130;" # Red
    } else {
      color_style <- "color: #1e7e34;" # Green
    }
    
    HTML(paste0(
      "<div style='margin-top: 5px; margin-bottom: 10px; font-size: 13px; ", color_style, " font-weight: bold;'>",
      "  💡 Skenario ini akan mengubah nilai variabel sebesar ", round(pct, 2), "% dari rata-rata.",
      "</div>"
    ))
  })
  
  # Event Handling Edit Sel Tabel Manual (DT rownames = FALSE -> col 0-based)
  observeEvent(input$table_clean_cell_edit, {
    req(v$data)
    info <- input$table_clean_cell_edit
    col_idx <- info$col + 1
    if (info$row < 1 || info$row > nrow(v$data) || col_idx < 1 || col_idx > ncol(v$data)) {
      return(NULL)
    }
    if (col_idx >= 3) {
      num_val <- suppressWarnings(as.numeric(info$value))
      if (is.na(num_val)) {
        showNotification("Input harus berupa angka yang valid untuk kolom variabel.", type = "error")
        return(NULL)
      }
      v$data[info$row, col_idx] <- num_val
    } else {
      v$data[info$row, col_idx] <- as.character(info$value)
    }
  })
  
  # Event Handling Tambah Baris Baru
  observeEvent(input$btn_add, {
    req(v$data)
    df_curr <- v$data
    n <- nrow(df_curr)
    tahun_terakhir <- as.numeric(df_curr$Tahun[n])
    bulan_terakhir <- df_curr$Bulan[n]
    bulan_indo <- c("Januari", "Februari", "Maret", "April", "Mei", "Juni", "Juli", "Agustus", "September", "Oktober", "November", "Desember")
    idx <- match(bulan_terakhir, bulan_indo)
    
    if (idx == 12) { bulan_baru <- "Januari"; tahun_baru <- tahun_terakhir + 1 } else { bulan_baru <- bulan_indo[idx + 1]; tahun_baru <- tahun_terakhir }
    
    baris_baru <- df_curr[n, ]
    baris_baru$Tahun <- as.character(tahun_baru)
    baris_baru$Bulan <- bulan_baru
    for(c in 3:ncol(baris_baru)) baris_baru[1, c] <- round(mean(df_curr[, c], na.rm=TRUE), 0)
    
    v$data <- rbind(df_curr, baris_baru)
  })
  
  # Event Handling Hapus Baris
  observeEvent(input$btn_del, {
    req(v$data)
    sel <- input$table_clean_rows_selected
    if (length(sel) > 0) v$data <- v$data[-sel, ]
  })
  
  # Logika Shock Analysis
  observeEvent(input$btn_shock, {
    req(v$data, input$selected_y)
    df_shock <- v$data
    n <- nrow(df_shock)
    durasi <- min(input$shock_duration, n)
    start_idx <- n - durasi + 1
    
    df_shock[start_idx:n, input$selected_y] <- df_shock[start_idx:n, input$selected_y] + input$shock_val
    df_shock[df_shock[, input$selected_y] < 0, input$selected_y] <- 0
    v$data <- df_shock
    showNotification(paste("Simulasi Shock Berhasil Diterapkan ke Variabel", input$selected_y), type = "warning")
  })
  
  observeEvent(input$btn_reset_shock, {
    req(v$original_backup)
    v$data <- v$original_backup
    showNotification("Data berhasil dikembalikan ke format original.", type = "message")
  })
  
  # Konversi Data ke Objek Time Series Penuh
  ts_full <- reactive({
    req(v$data, input$selected_y)
    df <- v$data
    v_freq <- as.numeric(input$freq_choice)
    start_y <- as.numeric(df$Tahun[1])
    bulan_indo <- c("Januari", "Februari", "Maret", "April", "Mei", "Juni", "Juli", "Agustus", "September", "Oktober", "November", "Desember")
    start_m <- match(df$Bulan[1], bulan_indo)
    if(is.na(start_m)) start_m <- 1
    ts(df[[input$selected_y]], start = c(start_y, start_m), frequency = v_freq)
  })
  
  ts_clean_final <- reactive({ req(ts_full()); na.interp(ts_full()) })
  
  # Pembagian Data Menjadi Train vs Test
  ts_train <- reactive({
    req(ts_clean_final())
    total_len <- length(ts_clean_final())
    split_point <- round(total_len * (input$train_ratio / 100))
    res <- subset(ts_clean_final(), end = split_point)
    if (input$use_tsclean) {
      res <- forecast::tsclean(res)
    }
    return(res)
  })
  
  # Pembagian Data Menjadi Testing (tanpa tsclean agar validasi tetap terhadap data aktual)
  ts_test <- reactive({
    req(ts_clean_final())
    total_len <- length(ts_clean_final())
    split_point <- round(total_len * (input$train_ratio / 100))
    subset(ts_clean_final(), start = split_point + 1)
  })
  
  # Render DT Table Editor (DENGAN HEADER RESMI WARNA BIRU YANG BERSIH DI PALING ATAS)
  output$table_clean <- renderDT({
    req(v$data)
    datatable(v$data, 
              editable = 'cell', 
              selection = 'single', 
              rownames = FALSE, # Matikan penomoran baris kiri agar header sinkron sempurna
              options = list(
                pageLength = 8, 
                dom = 'tp', 
                scrollX = TRUE,
                initComplete = JS(
                  "function(settings, json) {",
                  "$(this.api().table().header()).css({'background-color': '#2ca02c', 'color': '#fff', 'font-weight': 'bold'});",
                  "}"
                )
              ))
  })
  
  # Tab Preview: Uji Stasioneritas
  output$preview_diff_plot <- renderPlot({
    req(ts_clean_final())
    d <- as.numeric(input$plot_diff_choice)
    p_data <- if(d == 0) ts_clean_final() else diff(ts_clean_final(), differences = d)
    autoplot(p_data) + theme_minimal() + labs(title = paste("Plot Data Terkini (d =", d, ")"), y = "Nilai")
  })
  
  output$adf_preview_test <- renderUI({
    req(ts_clean_final())
    d <- as.numeric(input$plot_diff_choice)
    p_data <- if(d == 0) ts_clean_final() else diff(ts_clean_final(), differences = d)
    
    # Run ADF test safely
    test_res <- tryCatch({
      tseries::adf.test(p_data)
    }, error = function(e) {
      NULL
    })
    
    if (is.null(test_res)) {
      return(HTML("<div style='color: #d39e00; font-weight: bold; margin-top: 15px;'>Uji ADF tidak dapat dijalankan (Data tidak mencukupi atau konstan).</div>"))
    }
    
    pval <- test_res$p.value
    stat_val <- test_res$statistic
    alternative <- test_res$alternative
    
    if (pval < 0.05) {
      status_html <- "<span style='color: #137333; font-weight: bold; font-size: 15px;'>✅ Data Sudah Stasioner</span>"
      bg_color <- "#e6f4ea"
      border_color <- "#137333"
    } else {
      status_html <- "<span style='color: #c5221f; font-weight: bold; font-size: 15px;'>❌ Data Belum Stasioner</span>"
      bg_color <- "#fce8e6"
      border_color <- "#c5221f"
    }
    
    HTML(paste0(
      "<div style='border: 1px solid ", border_color, "; padding: 15px; border-radius: 8px; background-color: ", bg_color, "; margin-top: 15px;'>",
      "  <h4 style='margin-top: 0; font-weight: 600; color: #333;'>Hasil Uji Augmented Dickey-Fuller (ADF Test):</h4>",
      "  <table style='width: 100%; max-width: 500px; margin-bottom: 10px; border-collapse: collapse;'>",
      "    <tr><td style='padding: 4px 0; color: #5f6368;'>Statistik Dickey-Fuller:</td><td style='font-weight: 500;'>", round(stat_val, 4), "</td></tr>",
      "    <tr><td style='padding: 4px 0; color: #5f6368;'>p-value:</td><td style='font-weight: 500;'>", round(pval, 4), "</td></tr>",
      "    <tr><td style='padding: 4px 0; color: #5f6368;'>Hipotesis Alternatif:</td><td style='font-style: italic;'>", alternative, "</td></tr>",
      "  </table>",
      "  <div style='font-size: 15px; margin-top: 10px;'>Status Stasioneritas: ", status_html, "</div>",
      "  <div style='font-size: 12px; color: #5f6368; margin-top: 8px;'>*Keterangan: p-value < 0.05 menunjukkan bahwa data tidak memiliki unit root (stasioner) pada alpha 5%.</div>",
      "</div>"
    ))
  })
  
  # Logika Render Visualisasi Dekomposisi Data
  output$decomp_plot <- renderPlot({
    req(ts_clean_final())
    if(frequency(ts_clean_final()) <= 1) { stop("Dekomposisi membutuhkan frekuensi data musiman (Frekuensi > 1).") }
    decomp <- stl(ts_clean_final(), s.window = "periodic")
    autoplot(decomp) + theme_minimal() + labs(title = paste("Hasil Dekomposisi STL Variabel:", input$selected_y))
  })
  
  # --- PROSES MODELING ---
  h_test <- reactive({ req(ts_test()); length(ts_test()) })
  
  model_ses   <- reactive({ req(ts_train()); ses(ts_train(), h = h_test()) })
  model_des   <- reactive({ req(ts_train()); holt(ts_train(), h = h_test()) })
  model_tes   <- reactive({ 
    req(ts_train()) 
    tryCatch({ forecast(ets(ts_train(), model = "AAA"), h = h_test()) }, 
             error = function(e) { tryCatch({ forecast(ets(ts_train()), h = h_test()) }, 
                                            error = function(err) { forecast(ses(ts_train()), h = h_test()) }) }) 
  })
  model_arima <- reactive({ 
    req(ts_train())
    if (input$custom_arima) {
      tryCatch({
        fit <- Arima(ts_train(), order = c(input$arima_p, input$arima_d, input$arima_q))
        forecast(fit, h = h_test())
      }, error = function(e) {
        showNotification("Parameter ARIMA manual tidak valid untuk data ini. Menggunakan Auto ARIMA.", type = "warning")
        tryCatch({ forecast(auto.arima(ts_train(), seasonal = TRUE), h = h_test()) }, 
                 error = function(err) { forecast(auto.arima(ts_train(), seasonal = FALSE), h = h_test()) })
      })
    } else {
      tryCatch({ forecast(auto.arima(ts_train(), seasonal = TRUE), h = h_test()) }, 
               error = function(e) { forecast(auto.arima(ts_train(), seasonal = FALSE), h = h_test()) }) 
    }
  })
  
  # --- MATRIKS EVALUASI AKURASI DENGAN PROTEKSI PANJANG VEKTOR ---
  accuracy_summary <- reactive({
    req(model_ses(), model_des(), model_tes(), model_arima(), ts_test(), input$selected_methods)
    
    min_len <- min(length(ts_test()), length(model_ses()$mean))
    ts_test_trimmed <- subset(ts_test(), end = min_len)
    df_list <- list()
    
    if("SES" %in% input$selected_methods) { 
      pred <- subset(model_ses()$mean, end = min_len)
      acc <- accuracy(pred, ts_test_trimmed)[1, c("RMSE", "MAPE")]
      df_list[[length(df_list) + 1]] <- data.frame(Metode = "SES", RMSE = acc["RMSE"], MAPE = acc["MAPE"]) 
    }
    if("DES" %in% input$selected_methods) { 
      pred <- subset(model_des()$mean, end = min_len)
      acc <- accuracy(pred, ts_test_trimmed)[1, c("RMSE", "MAPE")]
      df_list[[length(df_list) + 1]] <- data.frame(Metode = "DES (Holt's Linear)", RMSE = acc["RMSE"], MAPE = acc["MAPE"]) 
    }
    if("TES" %in% input$selected_methods) { 
      pred <- subset(model_tes()$mean, end = min_len)
      acc <- accuracy(pred, ts_test_trimmed)[1, c("RMSE", "MAPE")]
      df_list[[length(df_list) + 1]] <- data.frame(Metode = "TES (Holt-Winters)", RMSE = acc["RMSE"], MAPE = acc["MAPE"]) 
    }
    if("ARIMA" %in% input$selected_methods) { 
      pred <- subset(model_arima()$mean, end = min_len)
      acc <- accuracy(pred, ts_test_trimmed)[1, c("RMSE", "MAPE")]
      df_list[[length(df_list) + 1]] <- data.frame(Metode = "ARIMA / SARIMA", RMSE = acc["RMSE"], MAPE = acc["MAPE"]) 
    }
    
    if(length(df_list) == 0) return(data.frame(Metode = "Tidak ada metode terpilih", RMSE = NA, MAPE = NA))
    do.call(rbind, df_list)
  })
  
  output$accuracy_table <- renderTable({ req(accuracy_summary()); accuracy_summary() }, digits = 4)
  
  # DITAMBAHKAN PENGAMAN: Accuracy bar chart comparison renderer (ModeBar hidden, zoom disabled)
  output$accuracy_bar_plot <- renderPlotly({
    req(accuracy_summary())
    df <- accuracy_summary()
    df_valid <- df[!is.na(df$MAPE), ]
    if (nrow(df_valid) == 0) return(NULL)
    
    # Plot using ggplot
    p <- ggplot(df_valid, aes(x = reorder(Metode, -MAPE), y = MAPE, fill = Metode)) +
      geom_col(width = 0.5, show.legend = FALSE) +
      coord_flip() +
      theme_minimal() +
      labs(x = NULL, y = "MAPE (%)", title = "Perbandingan Nilai MAPE (%)") +
      scale_fill_manual(values = c("SES" = "#ff7f0e", "DES (Holt's Linear)" = "#1f77b4", "TES (Holt-Winters)" = "#2ca02c", "ARIMA / SARIMA" = "#9467bd")) +
      theme(
        panel.background = element_rect(fill = "transparent", color = NA),
        plot.background = element_rect(fill = "transparent", color = NA),
        text = element_text(color = "#ffffff"),
        axis.text = element_text(color = "#ffffff"),
        plot.title = element_text(color = "#ffffff", face = "bold", size = 12),
        panel.grid.major = element_line(color = "rgba(255, 255, 255, 0.1)"),
        panel.grid.minor = element_blank()
      )
    
    # Convert to plotly and apply static configs
    ggplotly(p) %>% 
      layout(
        paper_bgcolor = "rgba(0,0,0,0)", 
        plot_bgcolor = "rgba(0,0,0,0)",
        xaxis = list(color = "#ffffff", fixedrange = TRUE),
        yaxis = list(color = "#ffffff", fixedrange = TRUE)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # DITAMBAHKAN PENGAMAN: Model information criteria table (AIC/BIC selection)
  output$model_info_table <- renderTable({
    req(model_ses(), model_des(), model_tes(), model_arima(), input$selected_methods)
    
    df_list <- list()
    
    if("SES" %in% input$selected_methods && !is.null(model_ses()$model)) {
      m <- model_ses()$model
      df_list[[length(df_list) + 1]] <- data.frame(
        Metode = "SES",
        Struktur = paste0("ETS(", m$components[1], ",", m$components[2], ",", m$components[3], ")"),
        AIC = m$aic,
        BIC = m$bic,
        LogLik = m$loglik
      )
    }
    if("DES" %in% input$selected_methods && !is.null(model_des()$model)) {
      m <- model_des()$model
      df_list[[length(df_list) + 1]] <- data.frame(
        Metode = "DES (Holt's Linear)",
        Struktur = paste0("ETS(", m$components[1], ",", m$components[2], ",", m$components[3], ")"),
        AIC = m$aic,
        BIC = m$bic,
        LogLik = m$loglik
      )
    }
    if("TES" %in% input$selected_methods && !is.null(model_tes()$model)) {
      m <- model_tes()$model
      df_list[[length(df_list) + 1]] <- data.frame(
        Metode = "TES (Holt-Winters)",
        Struktur = paste0("ETS(", m$components[1], ",", m$components[2], ",", m$components[3], ")"),
        AIC = m$aic,
        BIC = m$bic,
        LogLik = m$loglik
      )
    }
    if("ARIMA" %in% input$selected_methods && !is.null(model_arima()$model)) {
      m <- model_arima()$model
      struct_str <- capture.output(print(m))[1]
      struct_str <- gsub("Series: .*", "", struct_str)
      struct_str <- trimws(struct_str)
      if (is.null(struct_str) || struct_str == "") struct_str <- "ARIMA Model"
      
      df_list[[length(df_list) + 1]] <- data.frame(
        Metode = "ARIMA / SARIMA",
        Struktur = struct_str,
        AIC = m$aic,
        BIC = m$bic,
        LogLik = m$loglik
      )
    }
    
    if(length(df_list) == 0) return(NULL)
    do.call(rbind, df_list)
  }, digits = 4)
  
  # Download forecast projections combined table as CSV
  output$download_forecast <- downloadHandler(
    filename = function() {
      paste0("proyeksi_ramalan_", Sys.Date(), ".csv")
    },
    content = function(file) {
      req(v$data, input$selected_y, input$selected_methods)
      
      df_data <- v$data
      split_point <- round(nrow(df_data) * (input$train_ratio / 100))
      test_rows <- df_data[(split_point + 1):nrow(df_data), ]
      
      export_df <- data.frame(
        Tahun = test_rows$Tahun,
        Bulan = test_rows$Bulan,
        Aktual = test_rows[[input$selected_y]],
        stringsAsFactors = FALSE
      )
      
      if ("SES" %in% input$selected_methods && !is.null(model_ses())) {
        export_df$Ramalan_SES <- as.numeric(model_ses()$mean)
      }
      if ("DES" %in% input$selected_methods && !is.null(model_des())) {
        export_df$Ramalan_DES <- as.numeric(model_des()$mean)
      }
      if ("TES" %in% input$selected_methods && !is.null(model_tes())) {
        tryCatch({
          export_df$Ramalan_TES <- as.numeric(model_tes()$mean)
        }, error = function(e) {
          export_df$Ramalan_TES <- NA
        })
      }
      if ("ARIMA" %in% input$selected_methods && !is.null(model_arima())) {
        export_df$Ramalan_ARIMA <- as.numeric(model_arima()$mean)
      }
      
      write.csv(export_df, file, row.names = FALSE)
    }
  )
  
  # --- KESIMPULAN INDIVIDUAL ---
  output$kesimpulan_individual <- renderUI({
    req(input$selected_methods, model_ses(), model_des(), model_tes(), model_arima(), accuracy_summary())
    df <- accuracy_summary(); df_valid <- df[!is.na(df$MAPE), ]
    best_name <- ""; if (nrow(df_valid) > 0) best_name = df_valid$Metode[which.min(df_valid$MAPE)]
    
    html_text <- "<div class='list-group' style='margin-bottom: 0;'>"
    
    if("SES" %in% input$selected_methods) {
      mape <- round(accuracy(model_ses(), ts_test())[2, "MAPE"], 2)
      is_best <- grepl("SES", best_name)
      status <- if(is_best) "<span class='label label-success'><i class='fa fa-check-circle'></i> Sangat Cocok</span>" else "<span class='label label-danger'>Kurang Cocok</span>"
      mape_badge <- paste0("<span class='badge bg-blue'>", mape, "%</span>")
      
      html_text <- paste0(
        html_text,
        "<div class='list-group-item' style='border: none; padding: 12px 15px; margin-bottom: 8px; border-radius: 8px; background-color: #f8f9fa;'>",
        "  <div style='display: flex; justify-content: space-between; align-items: center;'>",
        "    <span><b>SES (Simple Exponential Smoothing):</b> Nilai MAPE Validasi = ", mape_badge, " &nbsp; ", status, "</span>",
        "  </div>",
        "  <small style='color: #666; display: block; margin-top: 4px;'>Model SES berasumsi data tidak memiliki tren maupun pola musiman.</small>",
        "</div>"
      )
    }
    
    if("DES" %in% input$selected_methods) {
      mape <- round(accuracy(model_des(), ts_test())[2, "MAPE"], 2)
      is_best <- grepl("DES", best_name)
      status <- if(is_best) "<span class='label label-success'><i class='fa fa-check-circle'></i> Sangat Cocok</span>" else "<span class='label label-danger'>Kurang Cocok</span>"
      mape_badge <- paste0("<span class='badge bg-blue'>", mape, "%</span>")
      
      html_text <- paste0(
        html_text,
        "<div class='list-group-item' style='border: none; padding: 12px 15px; margin-bottom: 8px; border-radius: 8px; background-color: #f8f9fa;'>",
        "  <div style='display: flex; justify-content: space-between; align-items: center;'>",
        "    <span><b>DES (Holt's Linear Exponential Smoothing):</b> Nilai MAPE Validasi = ", mape_badge, " &nbsp; ", status, "</span>",
        "  </div>",
        "  <small style='color: #666; display: block; margin-top: 4px;'>Model DES menangkap adanya pola tren linier tetapi mengabaikan efek musiman.</small>",
        "</div>"
      )
    }
    
    if("TES" %in% input$selected_methods) {
      mape <- round(accuracy(model_tes(), ts_test())[2, "MAPE"], 2)
      is_best <- grepl("TES", best_name)
      status <- if(is_best) "<span class='label label-success'><i class='fa fa-check-circle'></i> Sangat Cocok</span>" else "<span class='label label-danger'>Kurang Cocok</span>"
      mape_badge <- paste0("<span class='badge bg-blue'>", mape, "%</span>")
      
      html_text <- paste0(
        html_text,
        "<div class='list-group-item' style='border: none; padding: 12px 15px; margin-bottom: 8px; border-radius: 8px; background-color: #f8f9fa;'>",
        "  <div style='display: flex; justify-content: space-between; align-items: center;'>",
        "    <span><b>TES (Holt-Winters Seasonal Smoothing):</b> Nilai MAPE Validasi = ", mape_badge, " &nbsp; ", status, "</span>",
        "  </div>",
        "  <small style='color: #666; display: block; margin-top: 4px;'>Model TES ideal untuk data yang mengandung tren naik/turun sekaligus variasi musiman tahunan.</small>",
        "</div>"
      )
    }
    
    if("ARIMA" %in% input$selected_methods) {
      mape <- round(accuracy(model_arima(), ts_test())[2, "MAPE"], 2)
      is_best <- grepl("ARIMA", best_name)
      status <- if(is_best) "<span class='label label-success'><i class='fa fa-check-circle'></i> Sangat Cocok</span>" else "<span class='label label-danger'>Kurang Cocok</span>"
      mape_badge <- paste0("<span class='badge bg-blue'>", mape, "%</span>")
      
      html_text <- paste0(
        html_text,
        "<div class='list-group-item' style='border: none; padding: 12px 15px; margin-bottom: 8px; border-radius: 8px; background-color: #f8f9fa;'>",
        "  <div style='display: flex; justify-content: space-between; align-items: center;'>",
        "    <span><b>ARIMA / SARIMA:</b> Nilai MAPE Validasi = ", mape_badge, " &nbsp; ", status, "</span>",
        "  </div>",
        "  <small style='color: #666; display: block; margin-top: 4px;'>Model ARIMA/SARIMA membaca struktur autokorelasi data secara statistik untuk peramalan jangka panjang.</small>",
        "</div>"
      )
    }
    
    HTML(paste0(html_text, "</div>"))
  })
  
  # --- KESIMPULAN GLOBAL MULTI-KRITERIA ---
  output$kesimpulan_global <- renderUI({
    req(accuracy_summary(), input$selected_y)
    df <- accuracy_summary()
    df_valid <- df[!is.na(df$MAPE), ]
    
    if(nrow(df_valid) == 0) return(HTML("<p>Pilih metode di sidebar menu.</p>"))
    
    idx_mape <- which.min(df_valid$MAPE); best_mape_name <- df_valid$Metode[idx_mape]; best_mape_val <- df_valid$MAPE[idx_mape]
    idx_rmse <- which.min(df_valid$RMSE); best_rmse_name <- df_valid$Metode[idx_rmse]; best_rmse_val <- df_valid$RMSE[idx_rmse]
    
    kesimpulan_sintesis <- ""
    if (best_mape_name == best_rmse_name) {
      kesimpulan_sintesis <- paste0(
        "Sistem mendeteksi adanya <b>konsensus mutlak</b> di mana metode <b>", best_mape_name, 
        "</b> unggul secara konsisten baik pada metrik persentase galat (MAPE = ", round(best_mape_val, 2), 
        "%) maupun skala galat riil (RMSE = ", round(best_rmse_val, 2), ")."
      )
    } else {
      kesimpulan_sintesis <- paste0(
        "Terjadi <i>trade-off</i> komputasi: Metode <b>", best_mape_name, 
        "</b> terbaik dalam meminimalkan persentase rata-rata (MAPE = ", round(best_mape_val, 2), 
        "%), namun metode <b>", best_rmse_name, 
        "</b> lebih baik dalam meredam galat berskala besar (RMSE = ", round(best_rmse_val, 2), ")."
      )
    }
    
    HTML(paste0(
      "<h4><b>Rekomendasi Keputusan Akhir untuk [", input$selected_y, "] (Multi-Kriteria):</b></h4>",
      "<div class='callout callout-success' style='border-left-color: #2ca02c; background-color: #f0fdf4; border-left-width: 5px; padding: 15px; border-radius: 4px; margin-bottom: 15px;'>",
      "  <p style='margin: 0;'>", kesimpulan_sintesis, "</p>",
      "</div>",
      "<p><b>Cara Validasi Visual pada Grafik di Bawah:</b><br>",
      "1. Perhatikan <b>Garis Proyeksi Model Terbaik</b>. Bandingkan seberapa presisi garis tersebut mengikuti pergerakan naik-turun <b>Garis Oranye (Data Testing)</b>.<br>",
      "2. Model yang baik secara visual harus mampu meniru pola gelombang musiman (amplitudo) data tanpa mengalami perataan (datar) yang ekstrem.</p>"
    ))
  })
  
  # --- PLOT GRAFIK BENCHMARK VALIDASI ---
  output$comparison_plot <- renderPlotly({
    req(ts_train(), ts_test(), input$selected_methods, input$selected_y)
    p <- autoplot(ts_train(), series = "Data Training (Historis Model)", size = 1)
    p <- p + autolayer(ts_test(), series = "Data Testing (Target Validasi)", size = 1)
    
    warna_grafik <- c("Data Training (Historis Model)" = "black", "Data Testing (Target Validasi)" = "orange")
    if("SES" %in% input$selected_methods) { p <- p + autolayer(model_ses()$mean, series = "Ramalan SES", size = 1); warna_grafik <- c(warna_grafik, "Ramalan SES" = "red") }
    if("DES" %in% input$selected_methods) { p <- p + autolayer(model_des()$mean, series = "Ramalan DES", size = 1); warna_grafik <- c(warna_grafik, "Ramalan DES" = "blue") }
    if("TES" %in% input$selected_methods) { p <- p + autolayer(model_tes()$mean, series = "Ramalan TES", size = 1); warna_grafik <- c(warna_grafik, "Ramalan TES" = "green") }
    if("ARIMA" %in% input$selected_methods) { p <- p + autolayer(model_arima()$mean, series = "Ramalan ARIMA/SARIMA", size = 1); warna_grafik <- c(warna_grafik, "Ramalan ARIMA/SARIMA" = "purple") }
    
    p_gg <- p + theme_minimal() + 
      labs(title = paste("Uji Validasi Model pada Variabel:", input$selected_y), x = "Tahun", y = "Nilai", color = "Komponen") + 
      scale_color_manual(values = warna_grafik)
    
    # DITAMBAHKAN PENGAMAN: Disable zoom/pan and hide modebar
    ggplotly(p_gg) %>% 
      layout(
        hovermode = "x unified",
        xaxis = list(fixedrange = TRUE),
        yaxis = list(fixedrange = TRUE)
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # DITAMBAHKAN PENGAMAN: KPI cards renderer
  output$kpi_cards <- renderUI({
    req(accuracy_summary(), input$selected_methods)
    df <- accuracy_summary()
    df_valid <- df[!is.na(df$MAPE), ]
    if (nrow(df_valid) == 0) return(NULL)
    
    best_idx <- which.min(df_valid$MAPE)
    best_metode <- df_valid$Metode[best_idx]
    
    num_cards <- nrow(df_valid)
    col_width <- 12 %/% num_cards
    if (col_width < 3) col_width <- 3
    
    cards <- lapply(1:nrow(df_valid), function(i) {
      metode_name <- df_valid$Metode[i]
      mape_val <- df_valid$MAPE[i]
      rmse_val <- df_valid$RMSE[i]
      
      is_best <- (i == best_idx)
      color_choice <- if (is_best) "green" else "teal"
      icon_choice <- if (is_best) icon("trophy") else icon("chart-bar")
      
      title_box <- metode_name
      if (is_best) {
        title_box <- paste0("🏆 ", title_box)
      }
      
      column(width = col_width,
             valueBox(
               value = paste0(round(mape_val, 2), "%"),
               subtitle = tags$div(
                 tags$strong(title_box),
                 tags$br(),
                 paste0("RMSE: ", format(round(rmse_val, 2), big.mark = ","))
               ),
               icon = icon_choice,
               color = color_choice,
               width = NULL
             )
      )
    })
    
    fluidRow(cards)
  })
  
  # DITAMBAHKAN PENGAMAN: Reactives for full-data modeling (out-of-sample projections)
  model_ses_full <- reactive({
    req(ts_clean_final())
    ses(ts_clean_final(), h = input$fh)
  })
  
  model_des_full <- reactive({
    req(ts_clean_final())
    holt(ts_clean_final(), h = input$fh)
  })
  
  model_tes_full <- reactive({
    req(ts_clean_final())
    tryCatch({
      forecast(ets(ts_clean_final(), model = "AAA"), h = input$fh)
    }, error = function(e) {
      tryCatch({
        forecast(ets(ts_clean_final()), h = input$fh)
      }, error = function(err) {
        forecast(ses(ts_clean_final()), h = input$fh)
      })
    })
  })
  
  model_arima_full <- reactive({
    req(ts_clean_final())
    if (input$custom_arima) {
      tryCatch({
        fit <- Arima(ts_clean_final(), order = c(input$arima_p, input$arima_d, input$arima_q))
        forecast(fit, h = input$fh)
      }, error = function(e) {
        tryCatch({
          forecast(auto.arima(ts_clean_final(), seasonal = TRUE), h = input$fh)
        }, error = function(err) {
          forecast(auto.arima(ts_clean_final(), seasonal = FALSE), h = input$fh)
        })
      })
    } else {
      tryCatch({
        forecast(auto.arima(ts_clean_final(), seasonal = TRUE), h = input$fh)
      }, error = function(e) {
        forecast(auto.arima(ts_clean_final(), seasonal = FALSE), h = input$fh)
      })
    }
  })
  
  best_model_name <- reactive({
    req(accuracy_summary())
    df <- accuracy_summary()
    df_valid <- df[!is.na(df$MAPE), ]
    if (nrow(df_valid) == 0) return(NULL)
    df_valid$Metode[which.min(df_valid$MAPE)]
  })
  
  best_model_type <- reactive({
    req(best_model_name())
    name <- best_model_name()
    if (grepl("SES", name)) return("SES")
    if (grepl("DES", name)) return("DES")
    if (grepl("TES", name)) return("TES")
    if (grepl("ARIMA", name)) return("ARIMA")
    return(NULL)
  })
  
  # DITAMBAHKAN PENGAMAN: Fungsi pembantu manual ribbon untuk ggplotly
  add_forecast_ribbon <- function(p_obj, fc_obj) {
    tryCatch({
      times <- as.numeric(time(fc_obj$mean))
      lower_80 <- as.numeric(fc_obj$lower[, "80%"])
      upper_80 <- as.numeric(fc_obj$upper[, "80%"])
      lower_95 <- as.numeric(fc_obj$lower[, "95%"])
      upper_95 <- as.numeric(fc_obj$upper[, "95%"])
      
      ribbon_df <- data.frame(
        time = times,
        lower_80 = lower_80,
        upper_80 = upper_80,
        lower_95 = lower_95,
        upper_95 = upper_95
      )
      
      p_obj <- p_obj + 
        geom_ribbon(data = ribbon_df, aes(x = time, ymin = lower_95, ymax = upper_95), 
                    fill = "#17a2b8", alpha = 0.15, inherit.aes = FALSE, show.legend = FALSE) +
        geom_ribbon(data = ribbon_df, aes(x = time, ymin = lower_80, ymax = upper_80), 
                    fill = "#17a2b8", alpha = 0.25, inherit.aes = FALSE, show.legend = FALSE)
      return(p_obj)
    }, error = function(e) {
      tryCatch({
        times <- as.numeric(time(fc_obj$mean))
        lower_80 <- as.numeric(fc_obj$lower[, 1])
        upper_80 <- as.numeric(fc_obj$upper[, 1])
        lower_95 <- as.numeric(fc_obj$lower[, 2])
        upper_95 <- as.numeric(fc_obj$upper[, 2])
        
        ribbon_df <- data.frame(
          time = times,
          lower_80 = lower_80,
          upper_80 = upper_80,
          lower_95 = lower_95,
          upper_95 = upper_95
        )
        
        p_obj <- p_obj + 
          geom_ribbon(data = ribbon_df, aes(x = time, ymin = lower_95, ymax = upper_95), 
                      fill = "#17a2b8", alpha = 0.15, inherit.aes = FALSE, show.legend = FALSE) +
          geom_ribbon(data = ribbon_df, aes(x = time, ymin = lower_80, ymax = upper_80), 
                      fill = "#17a2b8", alpha = 0.25, inherit.aes = FALSE, show.legend = FALSE)
        return(p_obj)
      }, error = function(err) {
        return(p_obj)
      })
    })
  }

  # DITAMBAHKAN PENGAMAN: Future prediction plot with shaded confidence bands for the best model
  output$future_plot <- renderPlotly({
    req(ts_clean_final(), input$selected_methods, input$selected_y)
    
    # Base historical plot
    p <- autoplot(ts_clean_final(), series = "Data Historis (Aktual)", size = 1)
    warna_grafik <- c("Data Historis (Aktual)" = "black")
    
    best_type <- tryCatch({ best_model_type() }, error = function(e) NULL)
    
    # Overlay forecasts using forecast mean (simple ts object) to ensure compatibility with ggplotly
    if ("SES" %in% input$selected_methods && !is.null(model_ses_full())) {
      p <- p + autolayer(model_ses_full()$mean, series = "Proyeksi SES", size = 1)
      warna_grafik <- c(warna_grafik, "Proyeksi SES" = "red")
      if (identical(best_type, "SES")) {
        p <- add_forecast_ribbon(p, model_ses_full())
      }
    }
    
    if ("DES" %in% input$selected_methods && !is.null(model_des_full())) {
      p <- p + autolayer(model_des_full()$mean, series = "Proyeksi DES", size = 1)
      warna_grafik <- c(warna_grafik, "Proyeksi DES" = "blue")
      if (identical(best_type, "DES")) {
        p <- add_forecast_ribbon(p, model_des_full())
      }
    }
    
    if ("TES" %in% input$selected_methods && !is.null(model_tes_full())) {
      p <- tryCatch({
        p + autolayer(model_tes_full()$mean, series = "Proyeksi TES", size = 1)
      }, error = function(e) { p })
      warna_grafik <- c(warna_grafik, "Proyeksi TES" = "green")
      if (identical(best_type, "TES")) {
        p <- tryCatch({ add_forecast_ribbon(p, model_tes_full()) }, error = function(e) { p })
      }
    }
    
    if ("ARIMA" %in% input$selected_methods && !is.null(model_arima_full())) {
      p <- p + autolayer(model_arima_full()$mean, series = "Proyeksi ARIMA/SARIMA", size = 1)
      warna_grafik <- c(warna_grafik, "Proyeksi ARIMA/SARIMA" = "purple")
      if (identical(best_type, "ARIMA")) {
        p <- add_forecast_ribbon(p, model_arima_full())
      }
    }
    
    # DITAMBAHKAN PENGAMAN: Draw target path overlay if requested
    p <- tryCatch({
      if (isTRUE(input$show_target_path) && !is.null(input$target_value) && !is.null(input$target_step)) {
        df_hist <- v$data
        y_vals <- df_hist[[input$selected_y]]
        n_hist <- length(y_vals)
        last_val <- y_vals[n_hist]
        
        fc_obj <- NULL
        if ("SES" %in% input$selected_methods && !is.null(model_ses_full())) {
          fc_obj <- model_ses_full()
        } else if ("DES" %in% input$selected_methods && !is.null(model_des_full())) {
          fc_obj <- model_des_full()
        } else if ("TES" %in% input$selected_methods && !is.null(model_tes_full())) {
          fc_obj <- model_tes_full()
        } else if ("ARIMA" %in% input$selected_methods && !is.null(model_arima_full())) {
          fc_obj <- model_arima_full()
        }
        
        if (!is.null(fc_obj)) {
          times_fc <- time(fc_obj$mean)
          times_hist <- time(ts_clean_final())
          
          last_time <- times_hist[length(times_hist)]
          target_time <- times_fc[input$target_step]
          
          target_df <- data.frame(
            time = c(last_time, target_time),
            value = c(last_val, input$target_value)
          )
          
          p <- p + 
            geom_line(data = target_df, aes(x = time, y = value), 
                      color = "#ff9800", linetype = "dashed", size = 1.2, inherit.aes = FALSE) +
            geom_point(data = target_df[2, ], aes(x = time, y = value), 
                       color = "#e65100", size = 4, inherit.aes = FALSE)
        }
      }
      p
    }, error = function(e) {
      p
    })
    
    p_gg <- p + theme_minimal() +
      labs(title = paste("Proyeksi Masa Depan untuk:", input$selected_y), 
           x = "Tahun", y = "Nilai", color = "Model") +
      scale_color_manual(values = warna_grafik)
    
    # DITAMBAHKAN PENGAMAN: Disable zoom/pan and hide modebar
    ggplotly(p_gg) %>% 
      layout(
        hovermode = "x unified",
        xaxis = list(fixedrange = TRUE),
        yaxis = list(fixedrange = TRUE)
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # DITAMBAHKAN PENGAMAN: Future projection table reactive
  future_data_df <- reactive({
    req(input$selected_methods, input$selected_y, input$fh)
    
    # Extract times using first active model
    fc_obj <- NULL
    if ("SES" %in% input$selected_methods && !is.null(model_ses_full())) {
      fc_obj <- model_ses_full()
    } else if ("DES" %in% input$selected_methods && !is.null(model_des_full())) {
      fc_obj <- model_des_full()
    } else if ("TES" %in% input$selected_methods && !is.null(model_tes_full())) {
      fc_obj <- model_tes_full()
    } else if ("ARIMA" %in% input$selected_methods && !is.null(model_arima_full())) {
      fc_obj <- model_arima_full()
    }
    
    req(fc_obj)
    
    times <- time(fc_obj$mean)
    v_freq <- as.numeric(input$freq_choice)
    years <- floor(times)
    
    months_indo <- c("Januari", "Februari", "Maret", "April", "Mei", "Juni", 
                     "Juli", "Agustus", "September", "Oktober", "November", "Desember")
    
    if (v_freq == 12) {
      m_indices <- round((times - years) * 12) + 1
      m_indices[m_indices < 1] <- 1
      m_indices[m_indices > 12] <- 12
      month_names <- months_indo[m_indices]
    } else if (v_freq == 52) {
      w_indices <- round((times - years) * 52) + 1
      month_names <- paste0("Minggu-", w_indices)
    } else {
      month_names <- "-"
    }
    
    df <- data.frame(
      Tahun = as.character(years),
      Bulan = month_names,
      stringsAsFactors = FALSE
    )
    
    if ("SES" %in% input$selected_methods && !is.null(model_ses_full())) {
      df$Proyeksi_SES <- round(as.numeric(model_ses_full()$mean), 2)
    }
    if ("DES" %in% input$selected_methods && !is.null(model_des_full())) {
      df$Proyeksi_DES <- round(as.numeric(model_des_full()$mean), 2)
    }
    if ("TES" %in% input$selected_methods && !is.null(model_tes_full())) {
      tryCatch({
        df$Proyeksi_TES <- round(as.numeric(model_tes_full()$mean), 2)
      }, error = function(e) {
        df$Proyeksi_TES <- NA
      })
    }
    if ("ARIMA" %in% input$selected_methods && !is.null(model_arima_full())) {
      df$Proyeksi_ARIMA <- round(as.numeric(model_arima_full()$mean), 2)
    }
    
    # Add bounds of the best model
    best_type <- tryCatch({ best_model_type() }, error = function(e) NULL)
    if (!is.null(best_type)) {
      best_fc <- NULL
      if (best_type == "SES" && "SES" %in% input$selected_methods) best_fc <- model_ses_full()
      if (best_type == "DES" && "DES" %in% input$selected_methods) best_fc <- model_des_full()
      if (best_type == "TES" && "TES" %in% input$selected_methods) best_fc <- model_tes_full()
      if (best_type == "ARIMA" && "ARIMA" %in% input$selected_methods) best_fc <- model_arima_full()
      
      if (!is.null(best_fc)) {
        tryCatch({
          df$Bawah_80 <- round(as.numeric(best_fc$lower[, "80%"]), 2)
          df$Atas_80 <- round(as.numeric(best_fc$upper[, "80%"]), 2)
          df$Bawah_95 <- round(as.numeric(best_fc$lower[, "95%"]), 2)
          df$Atas_95 <- round(as.numeric(best_fc$upper[, "95%"]), 2)
          
          colnames(df)[colnames(df) == "Bawah_80"] <- paste0("Bawah_80_(", best_type, ")")
          colnames(df)[colnames(df) == "Atas_80"] <- paste0("Atas_80_(", best_type, ")")
          colnames(df)[colnames(df) == "Bawah_95"] <- paste0("Bawah_95_(", best_type, ")")
          colnames(df)[colnames(df) == "Atas_95"] <- paste0("Atas_95_(", best_type, ")")
        }, error = function(e) {
          tryCatch({
            df$Bawah_80 <- round(as.numeric(best_fc$lower[, 1]), 2)
            df$Atas_80 <- round(as.numeric(best_fc$upper[, 1]), 2)
            df$Bawah_95 <- round(as.numeric(best_fc$lower[, 2]), 2)
            df$Atas_95 <- round(as.numeric(best_fc$upper[, 2]), 2)
            
            colnames(df)[colnames(df) == "Bawah_80"] <- paste0("Bawah_80_(", best_type, ")")
            colnames(df)[colnames(df) == "Atas_80"] <- paste0("Atas_80_(", best_type, ")")
            colnames(df)[colnames(df) == "Bawah_95"] <- paste0("Bawah_95_(", best_type, ")")
            colnames(df)[colnames(df) == "Atas_95"] <- paste0("Atas_95_(", best_type, ")")
          }, error = function(err) {})
        })
      }
    }
    
    return(df)
  })
  
  output$future_table <- renderDT({
    req(future_data_df())
    datatable(future_data_df(), 
              rownames = FALSE, 
              options = list(
                pageLength = 12, 
                dom = 'tp', 
                scrollX = TRUE,
                initComplete = JS(
                  "function(settings, json) {",
                  "$(this.api().table().header()).css({'background-color': '#0073b7', 'color': '#fff', 'font-weight': 'bold'});",
                  "}"
                )
              ))
  })
  
  output$download_future_csv <- downloadHandler(
    filename = function() {
      paste0("proyeksi_masa_depan_", Sys.Date(), ".csv")
    },
    content = function(file) {
      req(future_data_df())
      write.csv(future_data_df(), file, row.names = FALSE)
    }
  )
  
  # DITAMBAHKAN PENGAMAN: Residual plots and Ljung-Box test
  output$acf_plot <- renderPlot({
    req(input$diag_model_choice)
    model_choice <- input$diag_model_choice
    res <- NULL
    
    if (model_choice == "SES") {
      req(model_ses())
      res <- model_ses()$residuals
    } else if (model_choice == "DES") {
      req(model_des())
      res <- model_des()$residuals
    } else if (model_choice == "TES") {
      req(model_tes())
      res <- model_tes()$residuals
    } else if (model_choice == "ARIMA") {
      req(model_arima())
      res <- model_arima()$residuals
    }
    
    req(res)
    ggAcf(res) + theme_minimal() + labs(title = paste("ACF Sisaan Model", model_choice))
  })
  
  output$pacf_plot <- renderPlot({
    req(input$diag_model_choice)
    model_choice <- input$diag_model_choice
    res <- NULL
    
    if (model_choice == "SES") {
      req(model_ses())
      res <- model_ses()$residuals
    } else if (model_choice == "DES") {
      req(model_des())
      res <- model_des()$residuals
    } else if (model_choice == "TES") {
      req(model_tes())
      res <- model_tes()$residuals
    } else if (model_choice == "ARIMA") {
      req(model_arima())
      res <- model_arima()$residuals
    }
    
    req(res)
    ggPacf(res) + theme_minimal() + labs(title = paste("PACF Sisaan Model", model_choice))
  })
  
  output$ljung_box_result <- renderUI({
    req(input$diag_model_choice)
    model_choice <- input$diag_model_choice
    res <- NULL
    
    if (model_choice == "SES") {
      req(model_ses())
      res <- model_ses()$residuals
    } else if (model_choice == "DES") {
      req(model_des())
      res <- model_des()$residuals
    } else if (model_choice == "TES") {
      req(model_tes())
      res <- model_tes()$residuals
    } else if (model_choice == "ARIMA") {
      req(model_arima())
      res <- model_arima()$residuals
    }
    
    if (is.null(res)) {
      return(HTML("<div style='color: #d39e00; font-weight: bold;'>Sisaan model tidak tersedia.</div>"))
    }
    
    res <- na.omit(res)
    if (length(res) < 5) {
      return(HTML("<div style='color: #d39e00; font-weight: bold;'>Data sisaan terlalu sedikit untuk uji Ljung-Box.</div>"))
    }
    
    v_freq <- as.numeric(input$freq_choice)
    lag_val <- if (v_freq > 1) 2 * v_freq else 10
    lag_val <- min(lag_val, length(res) - 1)
    
    test_res <- tryCatch({
      Box.test(res, lag = lag_val, type = "Ljung-Box")
    }, error = function(e) {
      NULL
    })
    
    if (is.null(test_res)) {
      return(HTML("<div style='color: #d39e00; font-weight: bold;'>Gagal menjalankan Uji Ljung-Box.</div>"))
    }
    
    pval <- test_res$p.value
    stat_val <- test_res$statistic
    
    if (pval >= 0.05) {
      status_html <- "<span style='color: #137333; font-weight: bold; font-size: 16px;'>✅ Sisaan Bersifat Independen (White Noise)</span>"
      bg_color <- "#e6f4ea"
      border_color <- "#137333"
      conclusion_text <- "Nilai p-value &ge; 0.05 menunjukkan bahwa sisaan model <b>bersifat independen</b> (tidak memiliki autokorelasi yang signifikan). Model telah berhasil menangkap sebagian besar pola informasi dalam data historis, sehingga ramalan dinilai <b>sangat layak dan akurat</b>."
    } else {
      status_html <- "<span style='color: #c5221f; font-weight: bold; font-size: 16px;'>⚠️ Sisaan Mengandung Autokorelasi (Bukan White Noise)</span>"
      bg_color <- "#fce8e6"
      border_color <- "#c5221f"
      conclusion_text <- "Nilai p-value < 0.05 menunjukkan bahwa sisaan model <b>masih memiliki autokorelasi</b> yang signifikan. Terdapat pola informasi terstruktur yang belum tertangkap sepenuhnya oleh model. Disarankan untuk mencoba metode lain (misalnya beralih ke ARIMA dengan lag/order yang disesuaikan) untuk mengoptimalkan hasil."
    }
    
    HTML(paste0(
      "<div class='alert-card' style='border: 1px solid ", border_color, "; padding: 15px; border-radius: 8px; background-color: ", bg_color, "; margin-top: 10px;'>",
      "  <h4 style='margin-top: 0; font-weight: 600; color: #333;'>Hasil Uji Ljung-Box (Lag = ", lag_val, "):</h4>",
      "  <table style='width: 100%; max-width: 500px; margin-bottom: 10px; border-collapse: collapse;'>",
      "    <tr><td style='padding: 4px 0; color: #5f6368;'>Statistik Uji (Chi-Square):</td><td style='font-weight: 500;'>", round(stat_val, 4), "</td></tr>",
      "    <tr><td style='padding: 4px 0; color: #5f6368;'>p-value:</td><td style='font-weight: 500;'>", round(pval, 4), "</td></tr>",
      "  </table>",
      "  <div style='font-size: 15px; margin-top: 10px;'>Kesimpulan Uji: ", status_html, "</div>",
      "  <p style='margin-top: 10px; font-size: 13px; line-height: 1.5; color: #333;'>", conclusion_text, "</p>",
      "</div>"
    ))
  })

  # DITAMBAHKAN PENGAMAN: Goal Seeking Inputs dynamic renderer
  output$goal_seeking_inputs <- renderUI({
    req(v$data, input$selected_y, input$fh)
    df <- v$data
    y_vals <- df[[input$selected_y]]
    last_val <- y_vals[length(y_vals)]
    
    # default target is 15% higher than last value
    default_target <- round(last_val * 1.15, 2)
    
    tagList(
      numericInput("target_value", "Target Nilai Pencapaian:", value = default_target),
      sliderInput("target_step", "Horizon Target (Periode Ke-):", min = 1, max = input$fh, value = input$fh, step = 1),
      checkboxInput("show_target_path", "Tampilkan Target di Grafik Proyeksi", value = TRUE),
      bsTooltip("target_value", "Masukkan nilai target yang ingin Anda capai pada periode waktu tertentu di masa depan.", placement = "top", trigger = "hover"),
      bsTooltip("target_step", "Tentukan periode waktu di masa depan (dari horizon peramalan) untuk mencapai target tersebut.", placement = "top", trigger = "hover")
    )
  })
  
  # DITAMBAHKAN PENGAMAN: Goal Seeking Results & Feasibility Analysis renderer
  output$goal_seeking_results <- renderUI({
    req(v$data, input$selected_y, input$target_value, input$target_step, input$freq_choice)
    
    df <- v$data
    y_vals <- df[[input$selected_y]]
    n_hist <- length(y_vals)
    last_val <- y_vals[n_hist]
    
    target_val <- input$target_value
    h <- input$target_step
    
    if (is.null(last_val) || is.na(last_val) || last_val <= 0 || is.na(target_val) || target_val <= 0) {
      return(HTML("<div style='color: #ffffff;'>Masukkan target nilai yang valid (harus lebih besar dari 0).</div>"))
    }
    
    # Calculate required growth rate per period
    req_growth <- (target_val / last_val)^(1/h) - 1
    req_growth_pct <- req_growth * 100
    
    # Calculate historical growth rates and volatility
    hist_diffs <- diff(y_vals)
    hist_pct_changes <- hist_diffs / y_vals[-n_hist]
    hist_pct_changes <- hist_pct_changes[is.finite(hist_pct_changes)]
    
    avg_hist_growth <- mean(hist_pct_changes, na.rm = TRUE)
    volatility <- sd(hist_pct_changes, na.rm = TRUE)
    if (is.na(volatility) || volatility == 0) volatility <- 0.05
    if (is.na(avg_hist_growth)) avg_hist_growth <- 0
    
    diff_from_avg <- abs(req_growth - avg_hist_growth)
    
    if (diff_from_avg <= volatility) {
      feasibility <- "Sangat Realistis (Sesuai Tren Historis)"
      feasibility_color <- "#28a745"
      feasibility_bg <- "rgba(40, 167, 69, 0.15)"
      feasibility_border <- "rgba(40, 167, 69, 0.45)"
      feasibility_desc <- "Target ini berada di dalam batas variasi normal data historis Anda. Secara statistik, target ini sangat mungkin dicapai tanpa adanya perubahan struktural besar."
    } else if (diff_from_avg <= 2.5 * volatility) {
      feasibility <- "Cukup Menantang (Membutuhkan Pertumbuhan Ekstra)"
      feasibility_color <- "#ffc107"
      feasibility_bg <- "rgba(255, 193, 7, 0.15)"
      feasibility_border <- "rgba(255, 193, 7, 0.45)"
      feasibility_desc <- "Target ini melebihi tren pertumbuhan rata-rata historis tetapi masih dalam batas deviasi wajar. Dibutuhkan upaya promosi atau ekspansi tambahan untuk mencapainya."
    } else {
      feasibility <- "Sangat Ambisius (Skenario Optimis/Ekstrem)"
      feasibility_color <- "#dc3545"
      feasibility_bg <- "rgba(220, 53, 69, 0.15)"
      feasibility_border <- "rgba(220, 53, 69, 0.45)"
      feasibility_desc <- "Target ini membutuhkan laju pertumbuhan yang sangat tinggi di luar kebiasaan data historis. Ini tergolong skenario yang sangat optimis dan mungkin memerlukan lompatan teknologi/kebijakan ekstrem."
    }
    
    best_type <- tryCatch({ best_model_type() }, error = function(e) NULL)
    model_forecast_val <- NA
    if (!is.null(best_type)) {
      best_fc <- NULL
      if (best_type == "SES" && "SES" %in% input$selected_methods) best_fc <- model_ses_full()
      if (best_type == "DES" && "DES" %in% input$selected_methods) best_fc <- model_des_full()
      if (best_type == "TES" && "TES" %in% input$selected_methods) best_fc <- model_tes_full()
      if (best_type == "ARIMA" && "ARIMA" %in% input$selected_methods) best_fc <- model_arima_full()
      
      if (!is.null(best_fc)) {
        model_forecast_val <- as.numeric(best_fc$mean)[h]
      }
    }
    
    v_freq <- as.numeric(input$freq_choice)
    freq_label <- if(v_freq == 12) "Bulan" else if(v_freq == 52) "Minggu" else "Tahun"
    
    forecast_comparison_html <- ""
    if (!is.na(model_forecast_val)) {
      gap <- target_val - model_forecast_val
      gap_pct <- (gap / model_forecast_val) * 100
      
      if (gap > 0) {
        comparison_desc <- paste0(
          "Model terbaik memproyeksikan nilai sebesar <b>", format(round(model_forecast_val, 2), big.mark = ","), "</b>. ",
          "Terdapat gap kekurangan sebesar <span style='color: #dc3545; font-weight: bold;'>", format(round(gap, 2), big.mark = ","), " (", round(gap_pct, 2), "%)</span> dibanding target Anda."
        )
      } else {
        comparison_desc <- paste0(
          "Model terbaik memproyeksikan nilai sebesar <b>", format(round(model_forecast_val, 2), big.mark = ","), "</b>. ",
          "Kabar baik! Proyeksi model <span style='color: #28a745; font-weight: bold;'>melampaui target</span> Anda sebesar ", format(round(abs(gap), 2), big.mark = ","), " (", round(abs(gap_pct), 2), "%)."
        )
      }
      
      forecast_comparison_html <- paste0(
        "<p style='margin-top: 10px; margin-bottom: 5px; font-size: 14px;'><b>Perbandingan dengan Ramalan Model:</b></p>",
        "<div style='font-size: 13px; color: #cbd5e1; line-height: 1.5;'>", comparison_desc, "</div>"
      )
    }
    
    HTML(paste0(
      "<div style='border: 1px solid ", feasibility_border, "; padding: 18px; border-radius: 12px; background-color: ", feasibility_bg, ";'>",
      "  <h4 style='margin-top: 0; font-weight: 700; color: #ffffff;'>Analisis Kelayakan & Perencanaan Target:</h4>",
      "  <table style='width: 100%; margin-bottom: 12px; border-collapse: collapse; color: #ffffff;'>",
      "    <tr><td style='padding: 6px 0; color: #cbd5e1; width: 45%;'>Nilai Awal (Terbaru):</td><td style='font-weight: 600; font-size: 15px;'>", format(round(last_val, 2), big.mark = ","), "</td></tr>",
      "    <tr><td style='padding: 6px 0; color: #cbd5e1;'>Target Nilai (Periode Ke-", h, "):</td><td style='font-weight: 600; font-size: 15px; color: #ffc107;'>", format(round(target_val, 2), big.mark = ","), "</td></tr>",
      "    <tr><td style='padding: 6px 0; color: #cbd5e1;'>Pertumbuhan Diperlukan (per ", freq_label, "):</td><td style='font-weight: 600; font-size: 15px;'>", round(req_growth_pct, 2), "%</td></tr>",
      "    <tr><td style='padding: 6px 0; color: #cbd5e1;'>Historis Rata-rata Pertumbuhan:</td><td style='font-weight: 500;'>", round(avg_hist_growth * 100, 2), "% (Volatilitas: ±", round(volatility * 100, 2), "%)</td></tr>",
      "  </table>",
      "  <div style='font-size: 14px; margin-top: 10px;'><b>Status Kelayakan Target:</b> <span style='color: ", feasibility_color, "; font-weight: bold; font-size: 15px;'>", feasibility, "</span></div>",
      "  <p style='margin-top: 5px; font-size: 13px; line-height: 1.5; color: #cbd5e1; font-style: italic;'>", feasibility_desc, "</p>",
      "  <hr style='border-top: 1px solid rgba(255,255,255,0.15); margin: 12px 0;'>",
      forecast_comparison_html,
      "</div>"
    ))
  })
}

# ==============================================================================
# 3. EKSEKUSI APLIKASI
# ==============================================================================
shinyApp(ui, server)
