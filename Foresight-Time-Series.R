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
# 0. KONFIGURASI GLOBAL & FUNGSI PEMBANTU
# ==============================================================================

MONTHS_ID <- c(
  "Januari", "Februari", "Maret", "April", "Mei", "Juni",
  "Juli", "Agustus", "September", "Oktober", "November", "Desember"
)

# Palet Apple-inspired (Colorblind-Safe & Kontras Tinggi di Latar Putih)
PALETTE_MODELS <- list(
  actual  = "#1D1D1F",
  testing = "#FF9500",
  SES     = "#AF52DE",
  DES     = "#007AFF",
  TES     = "#00875A",
  ARIMA   = "#FF2D55"
)

# Parser angka yang aman untuk format Indonesia (1.234,56), Inggris (1,234.56),
# angka negatif (-123 / (123)), desimal, dan mempertahankan NA
parse_number_id <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  s <- trimws(as.character(x))
  out <- rep(NA_real_, length(s))

  for (i in seq_along(s)) {
    val <- s[i]
    if (is.na(val) || val == "" || val %in% c("-", "NA", "N/A", "null", "NULL")) {
      next
    }

    is_neg <- FALSE
    if (grepl("^\\(.*\\)$", val)) {
      is_neg <- TRUE
      val <- gsub("^\\(|\\)$", "", val)
    }

    val <- gsub("\\s+|Rp|\\$|%", "", val)
    if (startsWith(val, "-")) {
      is_neg <- TRUE
      val <- sub("^-+", "", val)
    } else if (startsWith(val, "+")) {
      val <- sub("^\\++", "", val)
    }

    # Sisakan hanya digit, titik, dan koma
    val <- gsub("[^0-9.,]", "", val)
    if (val == "") next

    has_dot <- grepl("\\.", val)
    has_comma <- grepl(",", val)

    if (has_dot && has_comma) {
      last_dot <- tail(gregexpr("\\.", val)[[1]], 1)
      last_comma <- tail(gregexpr(",", val)[[1]], 1)
      if (last_comma > last_dot) {
        # Format ID: 1.234,56
        val <- gsub("\\.", "", val)
        val <- sub(",", ".", val)
      } else {
        # Format EN: 1,234.56
        val <- gsub(",", "", val)
      }
    } else if (has_comma) {
      # Jika koma diikuti tepat 3 digit dan bukan 0,xxx -> pemisah ribuan
      if (grepl("^\\d{1,3}(,\\d{3})+$", val)) {
        val <- gsub(",", "", val)
      } else {
        val <- gsub(",", ".", val)
      }
    } else if (has_dot) {
      # Jika titik berulang atau pola ribuan ID (mis. 15.000 atau 1.234.567)
      if (grepl("^\\d{1,3}(\\.\\d{3})+$", val)) {
        val <- gsub("\\.", "", val)
      }
    }

    num <- suppressWarnings(as.numeric(val))
    if (!is.na(num)) {
      out[i] <- if (is_neg) -num else num
    }
  }
  out
}

# Tema Apple Clean Light untuk seluruh plot ggplot2 statis (hanya hex valid R)
theme_foresight <- function() {
  theme_minimal(base_family = "sans") +
    theme(
      panel.background  = element_rect(fill = "transparent", color = NA),
      plot.background   = element_rect(fill = "transparent", color = NA),
      strip.background  = element_rect(fill = "#F2F2F7", color = NA),
      strip.text        = element_text(color = "#1D1D1F", face = "bold", size = 10),
      text              = element_text(color = "#1D1D1F"),
      plot.title        = element_text(color = "#1D1D1F", face = "bold", size = 13, margin = margin(b = 8)),
      plot.subtitle     = element_text(color = "#6E6E73", size = 10),
      axis.title        = element_text(color = "#3A3A3C", size = 10),
      axis.text         = element_text(color = "#6E6E73", size = 9),
      panel.grid.major  = element_line(color = "#E5E5EA", linewidth = 0.45),
      panel.grid.minor  = element_blank(),
      legend.background = element_rect(fill = "transparent", color = NA),
      legend.key        = element_rect(fill = "transparent", color = NA),
      legend.text       = element_text(color = "#1D1D1F")
    )
}

# Komponen Callout Terpadu untuk Uji Statistik (ADF & Ljung-Box) - Light Mode
build_result_callout <- function(title, is_ok, status_label, metrics_rows, conclusion_html, footnote = NULL) {
  accent <- if (is_ok) "#1E8E3E" else "#D93025"
  bg_rgba <- if (is_ok) "#EAF9EE" else "#FEF0EF"
  icon_name <- if (is_ok) "check-circle" else "exclamation-triangle"

  rows_html <- paste(vapply(names(metrics_rows), function(k) {
    paste0(
      "<tr>",
      "<td style='padding: 5px 12px 5px 0; color: #6E6E73; font-size: 13px;'>", k, "</td>",
      "<td style='padding: 5px 0; color: #1D1D1F; font-weight: 600; font-size: 13px; font-variant-numeric: tabular-nums;'>", metrics_rows[[k]], "</td>",
      "</tr>"
    )
  }, character(1)), collapse = "")

  foot_html <- if (!is.null(footnote)) {
    paste0("<div style='font-size: 12px; color: #6E6E73; margin-top: 10px;'>", footnote, "</div>")
  } else ""

  HTML(paste0(
    "<div class='result-callout' style='border: 1px solid ", accent, "; border-left: 5px solid ", accent,
    "; padding: 16px 18px; border-radius: 12px; background: ", bg_rgba, "; margin-top: 14px;'>",
    "  <h4 style='margin: 0 0 10px 0; font-weight: 700; color: #1D1D1F; font-size: 15px;'>", title, "</h4>",
    "  <table style='width: 100%; max-width: 480px; border-collapse: collapse; margin-bottom: 10px;'>", rows_html, "</table>",
    "  <div style='display: inline-flex; align-items: center; gap: 8px; padding: 6px 12px; border-radius: 8px; background: #FFFFFF; border: 1px solid ", accent, "; color: ", accent, "; font-weight: 700; font-size: 13px;'>",
    "    <i class='fa fa-", icon_name, "'></i> <span>", status_label, "</span>",
    "  </div>",
    "  <p style='margin: 10px 0 0 0; font-size: 13px; line-height: 1.55; color: #3A3A3C;'>", conclusion_html, "</p>",
    foot_html,
    "</div>"
  ))
}

# Helper Pemodelan Terpusat dengan Pelacakan Fallback
fit_forecast_model <- function(ts_obj, method, h, custom_arima = FALSE, p = 1, d = 1, q = 1) {
  if (is.null(ts_obj) || length(ts_obj) < 3 || is.na(h) || h < 1) {
    return(list(fc = NULL, actual_model = method, fallback_used = FALSE, fallback_reason = NULL, error = "Data atau horizon tidak mencukupi."))
  }

  if (method == "SES") {
    res <- tryCatch({
      fc <- ses(ts_obj, h = h)
      list(fc = fc, actual_model = "SES", fallback_used = FALSE, fallback_reason = NULL, error = NULL)
    }, error = function(e) {
      list(fc = NULL, actual_model = "SES", fallback_used = FALSE, fallback_reason = NULL, error = e$message)
    })
    return(res)
  }

  if (method == "DES") {
    res <- tryCatch({
      fc <- holt(ts_obj, h = h)
      list(fc = fc, actual_model = "DES (Holt's)", fallback_used = FALSE, fallback_reason = NULL, error = NULL)
    }, error = function(e) {
      list(fc = NULL, actual_model = "DES", fallback_used = FALSE, fallback_reason = NULL, error = e$message)
    })
    return(res)
  }

  if (method == "TES") {
    res <- tryCatch({
      fc <- forecast(ets(ts_obj, model = "AAA"), h = h)
      list(fc = fc, actual_model = "TES (Holt-Winters AAA)", fallback_used = FALSE, fallback_reason = NULL, error = NULL)
    }, error = function(e1) {
      tryCatch({
        fit_ets <- ets(ts_obj)
        fc <- forecast(fit_ets, h = h)
        m_code <- paste0("ETS(", paste(fit_ets$components[1:3], collapse = ","), ")")
        list(fc = fc, actual_model = m_code, fallback_used = TRUE,
             fallback_reason = paste("Model AAA tidak cocok, otomatis beralih ke", m_code), error = NULL)
      }, error = function(e2) {
        tryCatch({
          fc <- ses(ts_obj, h = h)
          list(fc = fc, actual_model = "SES (Fallback)", fallback_used = TRUE,
               fallback_reason = "Data/siklus musiman tidak mencukupi untuk TES, beralih ke SES.", error = NULL)
        }, error = function(e3) {
          list(fc = NULL, actual_model = "TES", fallback_used = FALSE, fallback_reason = NULL, error = e3$message)
        })
      })
    })
    return(res)
  }

  if (method == "ARIMA") {
    if (isTRUE(custom_arima)) {
      res <- tryCatch({
        fit <- Arima(ts_obj, order = c(p, d, q))
        fc <- forecast(fit, h = h)
        list(fc = fc, actual_model = paste0("ARIMA(", p, ",", d, ",", q, ")"), fallback_used = FALSE, fallback_reason = NULL, error = NULL)
      }, error = function(e1) {
        tryCatch({
          fit <- auto.arima(ts_obj, seasonal = TRUE)
          fc <- forecast(fit, h = h)
          list(fc = fc, actual_model = "Auto ARIMA/SARIMA (Fallback)", fallback_used = TRUE,
               fallback_reason = paste0("Order manual (", p, ",", d, ",", q, ") gagal konvergen, beralih ke Auto ARIMA."), error = NULL)
        }, error = function(e2) {
          tryCatch({
            fit <- auto.arima(ts_obj, seasonal = FALSE)
            fc <- forecast(fit, h = h)
            list(fc = fc, actual_model = "Auto ARIMA Non-Musiman (Fallback)", fallback_used = TRUE,
                 fallback_reason = "Order manual & SARIMA gagal, beralih ke Auto ARIMA non-musiman.", error = NULL)
          }, error = function(e3) {
            list(fc = NULL, actual_model = "ARIMA", fallback_used = FALSE, fallback_reason = NULL, error = e3$message)
          })
        })
      })
      return(res)
    } else {
      res <- tryCatch({
        fit <- auto.arima(ts_obj, seasonal = TRUE)
        fc <- forecast(fit, h = h)
        list(fc = fc, actual_model = "Auto ARIMA / SARIMA", fallback_used = FALSE, fallback_reason = NULL, error = NULL)
      }, error = function(e1) {
        tryCatch({
          fit <- auto.arima(ts_obj, seasonal = FALSE)
          fc <- forecast(fit, h = h)
          list(fc = fc, actual_model = "Auto ARIMA Non-Musiman (Fallback)", fallback_used = TRUE,
               fallback_reason = "Komponen musiman tidak dapat diestimasi, beralih ke ARIMA non-musiman.", error = NULL)
        }, error = function(e2) {
          list(fc = NULL, actual_model = "ARIMA", fallback_used = FALSE, fallback_reason = NULL, error = e2$message)
        })
      })
      return(res)
    }
  }

  list(fc = NULL, actual_model = method, fallback_used = FALSE, fallback_reason = NULL, error = "Metode tidak dikenali.")
}

# Dataset contoh bawaan (36 bulan, 2023-2025)
create_sample_dataset <- function() {
  data.frame(
    Tahun = as.character(rep(2023:2025, each = 12)),
    Bulan = rep(MONTHS_ID, times = 3),
    Penjualan = c(
      12400, 11850, 13200, 14100, 13900, 15200, 16100, 15800, 14600, 15100, 16400, 18900,
      13500, 12950, 14400, 15300, 15100, 16800, 17900, 17400, 16200, 16900, 18200, 21100,
      14900, 14300, 16000, 17100, 16800, 18600, 19800, 19300, 17900, 18700, 20200, 23400
    ),
    Pengunjung = c(
      3100, 2950, 3400, 3650, 3580, 3920, 4150, 4050, 3780, 3890, 4220, 4850,
      3380, 3210, 3680, 3910, 3850, 4290, 4580, 4460, 4120, 4310, 4670, 5390,
      3750, 3590, 4080, 4360, 4280, 4750, 5060, 4920, 4570, 4780, 5160, 5980
    ),
    stringsAsFactors = FALSE
  )
}

# ==============================================================================
# 1. ANTARMUKA PENGGUNA (UI)
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",
  title = "Foresight Dashboard | Time Series Forecasting",
  dashboardHeader(
    title = tags$span(
      icon("chart-line", style = "margin-right: 8px; color: #56B4E9;"),
      "Foresight",
      tags$span("TS", style = "color: #4F8EF7; font-weight: 800; margin-left: 3px;")
    )
  ),
  dashboardSidebar(
    width = 275,
    tags$div(
      class = "sidebar-section-label",
      icon("database"), " SUMBER DATA"
    ),
    fileInput("file", "Unggah File (CSV / Excel)",
              accept = c(".csv", ".xlsx", ".xls")),
    actionButton("btn_load_sample", "Gunakan Data Contoh",
                 icon = icon("flask"), class = "btn-sample-sidebar"),
    selectInput("freq_choice", "Frekuensi Data:",
                choices = c("Bulanan (12)" = 12, "Tahunan (1)" = 1, "Mingguan (52)" = 52)),
    checkboxInput("use_tsclean", "Bersihkan Outlier Otomatis (tsclean)", value = FALSE),
    uiOutput("select_y_variable"),

    tags$div(class = "sidebar-divider"),
    tags$div(
      class = "sidebar-section-label",
      icon("sliders-h"), " KONFIGURASI MODEL"
    ),
    sliderInput("train_ratio", "Proporsi Data Training (%):",
                min = 50, max = 95, value = 80, step = 5),
    checkboxGroupInput("selected_methods", "Metode yang Dievaluasi:",
                       choices = c("SES" = "SES",
                                   "DES (Holt's)" = "DES",
                                   "TES (Holt-Winters)" = "TES",
                                   "ARIMA / SARIMA" = "ARIMA"),
                       selected = c("SES", "DES", "TES", "ARIMA")),
    checkboxInput("custom_arima", "Atur Parameter ARIMA Manual", value = FALSE),
    conditionalPanel(
      condition = "input.custom_arima == true",
      fluidRow(
        style = "margin: 0px 5px;",
        column(4, style = "padding: 2px;", numericInput("arima_p", "p", value = 1, min = 0, max = 5, step = 1)),
        column(4, style = "padding: 2px;", numericInput("arima_d", "d", value = 1, min = 0, max = 2, step = 1)),
        column(4, style = "padding: 2px;", numericInput("arima_q", "q", value = 1, min = 0, max = 5, step = 1))
      )
    ),

    tags$div(class = "sidebar-divider"),
    tags$div(
      class = "sidebar-section-label",
      icon("forward"), " PROYEKSI"
    ),
    numericInput("fh", "Horizon Peramalan ke Depan:", value = 12, min = 1, max = 120),

    actionButton("btn_guide", "Panduan Penggunaan",
                 icon = icon("question-circle"), class = "btn-guide-sidebar"),

    # Tooltips
    bsTooltip("file", "Unggah file CSV (pemisah koma atau titik-koma) atau Excel (.xlsx/.xls) berisi data runtun waktu historis.", placement = "right", trigger = "hover"),
    bsTooltip("btn_load_sample", "Muat dataset contoh 36 bulan (2023-2025) untuk langsung mencoba seluruh fitur dashboard.", placement = "right", trigger = "hover"),
    bsTooltip("freq_choice", "Tentukan frekuensi musiman data: 12 (bulanan), 1 (tahunan), atau 52 (mingguan).", placement = "right", trigger = "hover"),
    bsTooltip("use_tsclean", "Mendeteksi dan mengganti outlier pada data input pemodelan & proyeksi menggunakan tsclean() sebelum pemodelan.", placement = "right", trigger = "hover"),
    bsTooltip("train_ratio", "Persentase data historis awal yang digunakan untuk melatih model sebelum diuji pada sisa data (testing).", placement = "right", trigger = "hover"),
    bsTooltip("selected_methods", "Pilih metode peramalan yang ingin dibandingkan tingkat akurasinya.", placement = "right", trigger = "hover"),
    bsTooltip("custom_arima", "Aktifkan untuk mengatur parameter ARIMA (p, d, q) secara manual.", placement = "right", trigger = "hover"),
    bsTooltip("fh", "Jumlah periode waktu ke depan yang ingin diproyeksikan (maksimal 5x frekuensi data).", placement = "right", trigger = "hover"),
    bsTooltip("btn_guide", "Buka panduan penggunaan aplikasi.", placement = "right", trigger = "hover")
  ),
  dashboardBody(
    tags$head(
      tags$style(HTML("
        :root {
          --bg-base: #F5F5F7;
          --bg-grad: linear-gradient(180deg, #F5F5F7 0%, #FFFFFF 100%);
          --surface: rgba(255, 255, 255, 0.88);
          --surface-solid: #FFFFFF;
          --border: rgba(0, 0, 0, 0.08);
          --text-main: #1D1D1F;
          --text-muted: #6E6E73;
          --primary: #007AFF;
          --success: #34C759;
          --warning: #FF9500;
          --danger: #FF3B30;
          --radius-lg: 16px;
          --radius-md: 10px;
          --font-sf: -apple-system, BlinkMacSystemFont, 'SF Pro Display', 'SF Pro Text', 'Helvetica Neue', system-ui, sans-serif;
        }

        body, .wrapper, .content-wrapper, .right-side, h1, h2, h3, h4, h5, h6 {
          font-family: var(--font-sf) !important;
          -webkit-font-smoothing: antialiased;
          -moz-osx-font-smoothing: grayscale;
        }
        body, .wrapper, .content-wrapper, .right-side {
          background: var(--bg-grad) !important;
          color: var(--text-main);
        }

        /* Header & Sidebar (Apple Frosted White) */
        .main-header .logo {
          background: rgba(255, 255, 255, 0.86) !important;
          backdrop-filter: blur(20px);
          -webkit-backdrop-filter: blur(20px);
          border-bottom: 1px solid var(--border) !important;
          border-right: 1px solid var(--border) !important;
          color: var(--text-main) !important;
          font-weight: 700;
          letter-spacing: -0.02em;
        }
        .main-header .navbar {
          background: rgba(255, 255, 255, 0.82) !important;
          backdrop-filter: blur(20px);
          -webkit-backdrop-filter: blur(20px);
          border-bottom: 1px solid var(--border) !important;
        }
        .main-header .navbar .sidebar-toggle {
          color: var(--text-main) !important;
        }
        .main-header .navbar .sidebar-toggle:hover {
          background: rgba(0, 0, 0, 0.05) !important;
        }
        .main-sidebar {
          background: rgba(255, 255, 255, 0.88) !important;
          backdrop-filter: blur(20px);
          -webkit-backdrop-filter: blur(20px);
          border-right: 1px solid var(--border) !important;
        }
        .sidebar {
          color: var(--text-main);
          padding-bottom: 24px;
        }
        .sidebar-section-label {
          font-size: 11px;
          font-weight: 700;
          letter-spacing: 0.06em;
          color: var(--text-muted);
          padding: 14px 15px 4px 15px;
          text-transform: uppercase;
        }
        .sidebar-divider {
          border-top: 1px solid var(--border);
          margin: 10px 15px;
        }
        .btn-sample-sidebar {
          width: calc(100% - 30px);
          margin: 0 15px 10px 15px;
          background: rgba(0, 122, 255, 0.1) !important;
          border: 1px solid rgba(0, 122, 255, 0.35) !important;
          color: #007AFF !important;
          font-weight: 600;
        }
        .btn-sample-sidebar:hover {
          background: rgba(0, 122, 255, 0.18) !important;
        }
        .btn-guide-sidebar {
          width: calc(100% - 30px);
          margin: 10px 15px;
          background: #F2F2F7 !important;
          border: 1px solid var(--border) !important;
          color: var(--text-main) !important;
          font-weight: 600;
        }

        /* Apple Clean Cards & Tabs */
        .box, .info-box, .nav-tabs-custom {
          background: var(--surface) !important;
          backdrop-filter: blur(20px);
          -webkit-backdrop-filter: blur(20px);
          border-radius: var(--radius-lg) !important;
          border: 1px solid var(--border) !important;
          box-shadow: 0 4px 24px rgba(0, 0, 0, 0.05) !important;
          color: var(--text-main);
        }
        .box-header {
          border-top-left-radius: var(--radius-lg) !important;
          border-top-right-radius: var(--radius-lg) !important;
          border-bottom: 1px solid var(--border) !important;
          background: rgba(255, 255, 255, 0.6) !important;
          padding: 14px 18px !important;
        }
        .box-header .box-title {
          color: var(--text-main) !important;
          font-weight: 700;
          font-size: 15px;
          letter-spacing: -0.01em;
        }
        .box-body {
          padding: 18px !important;
          color: var(--text-main);
        }

        /* Segmented Apple-style Nav Tabs */
        .nav-tabs-custom > .nav-tabs {
          background: #F2F2F7 !important;
          border-bottom: 1px solid var(--border) !important;
          padding: 8px 12px 8px 12px;
          border-top-left-radius: var(--radius-lg);
          border-top-right-radius: var(--radius-lg);
        }
        .nav-tabs-custom > .nav-tabs > li > a {
          color: var(--text-muted) !important;
          font-weight: 600;
          font-size: 13.5px;
          border-radius: 10px !important;
          border: none !important;
          padding: 8px 15px;
          margin-right: 4px;
          transition: all 0.18s ease;
        }
        .nav-tabs-custom > .nav-tabs > li > a:hover {
          background: rgba(0, 0, 0, 0.04) !important;
          color: var(--text-main) !important;
        }
        .nav-tabs-custom > .nav-tabs > li.active {
          border-top: none !important;
        }
        .nav-tabs-custom > .nav-tabs > li.active > a {
          background: #FFFFFF !important;
          color: #007AFF !important;
          box-shadow: 0 2px 8px rgba(0, 0, 0, 0.08) !important;
        }
        .nav-tabs-custom > .tab-content {
          background: transparent !important;
          padding: 18px !important;
        }

        /* Value Boxes (Apple Widget Style) */
        .small-box {
          background: #FFFFFF !important;
          border-radius: var(--radius-lg) !important;
          box-shadow: 0 4px 20px rgba(0, 0, 0, 0.05) !important;
          transition: transform 0.2s ease, box-shadow 0.2s ease;
          border: 1px solid var(--border);
          color: var(--text-main) !important;
        }
        .small-box:hover {
          transform: translateY(-2px);
          box-shadow: 0 8px 26px rgba(0, 0, 0, 0.08) !important;
        }
        .small-box.bg-blue   { border-left: 5px solid #007AFF !important; }
        .small-box.bg-green  { border-left: 5px solid #34C759 !important; }
        .small-box.bg-purple { border-left: 5px solid #AF52DE !important; }
        .small-box.bg-teal   { border-left: 5px solid #30B0C7 !important; }
        .small-box .inner h3 {
          color: #1D1D1F !important;
          font-weight: 700;
          font-variant-numeric: tabular-nums;
          letter-spacing: -0.02em;
        }
        .small-box .inner p {
          color: #6E6E73 !important;
          font-size: 13px;
          font-weight: 500;
        }
        .small-box .icon {
          color: rgba(0, 0, 0, 0.07) !important;
        }

        /* Form Controls */
        .form-control, .selectize-input, input[type='number'], input[type='text'] {
          background: #FFFFFF !important;
          border: 1px solid #D1D1D6 !important;
          color: var(--text-main) !important;
          border-radius: var(--radius-md) !important;
          box-shadow: none !important;
        }
        .form-control:focus, .selectize-input.focus {
          border-color: var(--primary) !important;
          box-shadow: 0 0 0 3px rgba(0, 122, 255, 0.18) !important;
        }
        .selectize-dropdown {
          background: #FFFFFF !important;
          border: 1px solid #D1D1D6 !important;
          border-radius: var(--radius-md) !important;
          color: var(--text-main) !important;
          box-shadow: 0 8px 24px rgba(0, 0, 0, 0.12) !important;
          z-index: 10000 !important;
        }
        .selectize-dropdown-content .option {
          color: var(--text-main) !important;
          padding: 8px 12px !important;
        }
        .selectize-dropdown-content .option:hover, .selectize-dropdown-content .active {
          background: rgba(0, 122, 255, 0.1) !important;
          color: #007AFF !important;
        }
        .control-label, .checkbox label, .radio label {
          color: var(--text-main);
          font-weight: 500;
        }

        /* Buttons */
        .btn {
          border-radius: var(--radius-md) !important;
          font-weight: 600;
          transition: all 0.18s ease;
        }
        .btn-primary { background: #007AFF !important; border-color: #007AFF !important; color: #FFFFFF !important; }
        .btn-primary:hover { background: #0066D6 !important; }
        .btn-success { background: #28CD41 !important; border-color: #28CD41 !important; color: #FFFFFF !important; }
        .btn-success:hover { background: #22B838 !important; }
        .btn-info    { background: #32ADE6 !important; border-color: #32ADE6 !important; color: #FFFFFF !important; }
        .btn-danger  { background: #FF3B30 !important; border-color: #FF3B30 !important; color: #FFFFFF !important; }
        .btn-default { background: #F2F2F7 !important; border-color: #D1D1D6 !important; color: var(--text-main) !important; }

        /* Standard HTML Tables */
        .box-body table.table {
          color: var(--text-main);
          background: #FFFFFF;
          border: 1px solid var(--border);
          border-radius: var(--radius-md);
          overflow: hidden;
        }
        .box-body table.table th {
          background: #F5F5F7;
          color: var(--text-main);
          border-bottom: 1px solid var(--border) !important;
          font-weight: 700;
        }
        .box-body table.table td {
          border-top: 1px solid var(--border) !important;
          font-variant-numeric: tabular-nums;
        }

        /* DT Table Styling */
        .dataTables_wrapper {
          background: #FFFFFF;
          border: 1px solid var(--border);
          border-radius: 12px;
          padding: 12px;
          color: var(--text-main);
        }
        table.dataTable {
          color: var(--text-main) !important;
          border-collapse: collapse !important;
        }
        table.dataTable tbody tr:hover {
          background-color: rgba(0, 122, 255, 0.06) !important;
        }
        table.dataTable tbody tr.selected {
          background-color: rgba(0, 122, 255, 0.14) !important;
        }
        .dataTables_wrapper .dataTables_info,
        .dataTables_wrapper .dataTables_paginate .paginate_button {
          color: var(--text-muted) !important;
        }
        .dataTable td input {
          background: #FFFFFF !important;
          color: var(--text-main) !important;
          border: 1px solid var(--primary) !important;
          padding: 3px 6px;
        }

        /* Onboarding Cards */
        .onboarding-card {
          background: #FFFFFF;
          border: 1px solid var(--border);
          border-radius: 14px;
          padding: 20px;
          min-height: 205px;
          box-shadow: 0 2px 12px rgba(0, 0, 0, 0.04);
          transition: transform 0.2s ease, box-shadow 0.2s ease;
        }
        .onboarding-card:hover {
          transform: translateY(-3px);
          box-shadow: 0 8px 24px rgba(0, 0, 0, 0.08);
        }
        .onboarding-step-badge {
          display: inline-block;
          padding: 4px 10px;
          border-radius: 999px;
          font-size: 11px;
          font-weight: 700;
          background: rgba(0, 122, 255, 0.12);
          color: #007AFF;
          margin-bottom: 10px;
        }

        /* Modal */
        .modal-content {
          background: #FFFFFF !important;
          border: 1px solid var(--border) !important;
          border-radius: var(--radius-lg) !important;
          color: var(--text-main) !important;
          box-shadow: 0 20px 60px rgba(0, 0, 0, 0.18) !important;
        }
        .modal-header {
          border-bottom: 1px solid var(--border) !important;
        }
        .modal-footer {
          border-top: 1px solid var(--border) !important;
        }

        /* Callout & List Group */
        .callout.callout-success {
          background: #EAF9EE !important;
          border: 1px solid #A7E3B9 !important;
          border-left: 5px solid #1E8E3E !important;
          color: #1D1D1F !important;
          border-radius: 10px !important;
        }
        .list-group-item-dark {
          background: #FFFFFF !important;
          border: 1px solid var(--border) !important;
          color: var(--text-main) !important;
          padding: 14px 16px;
          margin-bottom: 10px;
          border-radius: 12px !important;
          box-shadow: 0 2px 8px rgba(0, 0, 0, 0.03);
        }
        .fallback-badge {
          display: inline-block;
          padding: 2px 8px;
          border-radius: 999px;
          font-size: 11px;
          font-weight: 600;
          background: #FFF4E5;
          border: 1px solid #FF9500;
          color: #B45309;
          margin-left: 6px;
        }

        /* Overflow fix for selectize */
        .box, .box-body, .nav-tabs-custom, .tab-content, .tab-pane {
          overflow: visible !important;
        }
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

  v <- reactiveValues(
    data = NULL,
    original_backup = NULL,
    raw_data = NULL,
    data_source_name = NULL,
    na_count_initial = 0,
    parse_warnings = character(0)
  )

  # Tampilkan panduan sekali saat sesi dimulai
  showModal(modalDialog(
    title = tags$div(
      style = "display: flex; align-items: center; gap: 10px;",
      icon("rocket", style = "color: #007AFF; font-size: 20px;"),
      tags$span("Panduan Mulai Cepat (Quick Start)", style = "font-weight: 700; font-size: 18px;")
    ),
    easyClose = TRUE,
    footer = modalButton("Mulai Eksplorasi", icon = icon("check")),
    size = "m",
    HTML("
      <div style='font-size: 14.5px; line-height: 1.65; color: #3A3A3C;'>
        <p>Selamat datang di <b>Foresight Dashboard</b>. Ikuti alur kerja singkat berikut untuk menganalisis data runtun waktu Anda:</p>
        <ol style='padding-left: 20px; margin-top: 10px;'>
          <li style='margin-bottom: 8px;'><b>Unggah Data / Gunakan Contoh:</b> Unggah file CSV/Excel di sidebar kiri atau klik <i>Gunakan Data Contoh</i> untuk langsung mencoba.</li>
          <li style='margin-bottom: 8px;'><b>Review & Eksplorasi:</b> Periksa kualitas data, uji stasioneritas (ADF Test), dan lihat dekomposisi tren serta musiman.</li>
          <li style='margin-bottom: 8px;'><b>Evaluasi Model:</b> Bandingkan performa SES, DES, TES, dan ARIMA/SARIMA pada data testing (MAPE, RMSE, AIC, BIC).</li>
          <li style='margin-bottom: 8px;'><b>Proyeksi & Perencanaan Target:</b> Lihat ramalan masa depan beserta interval kepercayaan 80%/95% dan simulasi <i>Goal Seeking</i>.</li>
          <li style='margin-bottom: 8px;'><b>Diagnostik Residual:</b> Pastikan sisaan model bebas autokorelasi melalui grafik ACF/PACF dan uji Ljung-Box.</li>
        </ol>
      </div>
    ")
  ))

  # Tombol Muat Data Contoh
  observeEvent(c(input$btn_load_sample, input$btn_load_sample_hero), {
    # Pastikan hanya terpicu saat salah satu tombol diklik (> 0)
    c1 <- if (is.null(input$btn_load_sample)) 0 else input$btn_load_sample
    c2 <- if (is.null(input$btn_load_sample_hero)) 0 else input$btn_load_sample_hero
    req(c1 + c2 > 0)

    df_sample <- create_sample_dataset()
    v$data <- df_sample
    v$original_backup <- df_sample
    v$raw_data <- df_sample
    v$data_source_name <- "Data Contoh Bawaan (2023–2025)"
    v$na_count_initial <- 0
    v$parse_warnings <- character(0)
    updateSelectInput(session, "freq_choice", selected = "12")
    showNotification("Data contoh (36 bulan) berhasil dimuat!", type = "message")
  }, ignoreInit = TRUE)

  # Render UI Utama (Onboarding vs Dashboard Tabs)
  output$main_content_ui <- renderUI({
    if (is.null(v$data)) {
      fluidRow(
        box(
          title = tags$span(icon("compass"), " Selamat Datang di Foresight Time Series Dashboard"),
          width = 12, status = "primary", solidHeader = FALSE,
          div(
            style = "padding: 10px 6px;",
            h3("Platform Analisis & Peramalan Runtun Waktu Interaktif",
               style = "font-weight: 800; margin-top: 0; color: #1D1D1F;"),
            p("Unggah data historis Anda (CSV/Excel) atau muat data contoh untuk membandingkan metode statistik secara otomatis.",
              style = "color: #48484A; font-size: 15px; margin-bottom: 18px;"),
            actionButton("btn_load_sample_hero", "Coba Sekarang dengan Data Contoh",
                         icon = icon("play-circle"), class = "btn-primary",
                         style = "padding: 10px 20px; font-size: 14px; margin-bottom: 22px;"),
            fluidRow(
              column(4,
                     div(class = "onboarding-card",
                         span(class = "onboarding-step-badge", "LANGKAH 1"),
                         h4(icon("file-upload"), " Unggah & Validasi Data", style = "font-weight: 700; color: #1D1D1F;"),
                         p("Mendukung format CSV (koma/titik-koma) dan Excel (.xlsx/.xls) baik layout vertikal maupun tabel horizontal.",
                           style = "color: #48484A; font-size: 13.5px; line-height: 1.6;")
                     )
              ),
              column(4,
                     div(class = "onboarding-card",
                         span(class = "onboarding-step-badge", "LANGKAH 2"),
                         h4(icon("cogs"), " Eksplorasi & Benchmarking", style = "font-weight: 700; color: #1D1D1F;"),
                         p("Uji stasioneritas (ADF), bedah pola tren-musiman (STL), dan bandingkan SES, DES, TES, serta ARIMA/SARIMA.",
                           style = "color: #48484A; font-size: 13.5px; line-height: 1.6;")
                     )
              ),
              column(4,
                     div(class = "onboarding-card",
                         span(class = "onboarding-step-badge", "LANGKAH 3"),
                         h4(icon("chart-area"), " Proyeksi & Diagnostik", style = "font-weight: 700; color: #1D1D1F;"),
                         p("Dapatkan proyeksi masa depan dengan pita kepercayaan 80%/95%, simulasi target, dan uji Ljung-Box.",
                           style = "color: #48484A; font-size: 13.5px; line-height: 1.6;")
                     )
              )
            )
          )
        )
      )
    } else {
      tabBox(
        width = 12,
        tabPanel(
          title = tags$span(icon("table"), " Data & Eksplorasi"),
          uiOutput("data_quality_banner"),
          fluidRow(
            valueBoxOutput("total_rows_box", width = 4),
            valueBoxOutput("year_range_box", width = 4),
            valueBoxOutput("avg_value_box", width = 4)
          ),
          fluidRow(
            box(
              title = "Editor Data (Klik 2x pada sel untuk mengedit)", width = 7,
              status = "primary", collapsible = TRUE,
              DTOutput("table_clean"),
              br(),
              div(
                style = "display: flex; flex-wrap: wrap; gap: 8px;",
                actionButton("btn_add", "Tambah Baris", icon = icon("plus"), class = "btn-success"),
                actionButton("btn_del", "Hapus Terpilih", icon = icon("trash"), class = "btn-danger"),
                actionButton("reset_data", "Reset ke Awal", icon = icon("sync"), class = "btn-default"),
                downloadButton("download_data", "Unduh CSV", class = "btn-info")
              ),
              bsTooltip("download_data", "Unduh tabel data yang saat ini aktif ke berkas CSV.", placement = "top", trigger = "hover"),
              bsTooltip("reset_data", "Mengembalikan data ke kondisi awal unggahan pertama kali.", placement = "top", trigger = "hover")
            ),
            box(
              title = "Simulasi Shock Analysis (Skenario Krisis/Lonjakan)", width = 5,
              status = "danger", collapsible = TRUE,
              p("Simulasikan dampak kejadian luar biasa pada periode historis terakhir.", style = "color: #48484A;"),
              numericInput("shock_val", "Besaran Shock (negatif untuk penurunan):", value = -2000),
              uiOutput("shock_context"),
              numericInput("shock_duration", "Durasi Efek Shock (Periode):", value = 3, min = 1),
              div(
                style = "display: flex; flex-wrap: wrap; gap: 8px; margin-top: 8px;",
                actionButton("btn_shock", "Terapkan Efek Shock", icon = icon("bolt"), class = "btn-danger"),
                actionButton("btn_reset_shock", "Kembalikan Data Asli", icon = icon("undo"), class = "btn-default")
              )
            )
          ),
          fluidRow(
            box(
              title = "Uji Stasioneritas Data Terkini (ADF Test)", width = 12, status = "warning",
              radioButtons("plot_diff_choice", "Tampilkan Grafik Stasioneritas:",
                           choices = c("Data Terkini (d=0)" = 0, "Differencing 1 (d=1)" = 1, "Differencing 2 (d=2)" = 2),
                           inline = TRUE),
              withSpinner(plotOutput("preview_diff_plot", height = "320px"), type = 8, color = "#007AFF"),
              uiOutput("adf_preview_test")
            )
          )
        ),

        tabPanel(
          title = tags$span(icon("layer-group"), " Dekomposisi"),
          fluidRow(
            box(
              title = "Pembedahan Komponen STL (Trend, Musiman, & Sisaan)", width = 12, status = "primary",
              withSpinner(plotOutput("decomp_plot", height = "480px"), type = 8, color = "#007AFF"),
              p("Grafik di atas memecah data aktual menjadi Tren jangka panjang, Pola Musiman periodik, dan komponen Sisaan/Acak.",
                style = "color: #48484A; margin-top: 10px;")
            )
          )
        ),

        tabPanel(
          title = tags$span(icon("balance-scale"), " Evaluasi Model"),
          uiOutput("kpi_cards"),
          br(),
          fluidRow(
            box(
              title = "Tabel Akurasi Komparatif & Grafik MAPE (Data Testing)", width = 12, status = "success",
              fluidRow(
                column(width = 6,
                       tableOutput("accuracy_table"),
                       br(),
                       downloadButton("download_forecast", "Unduh Hasil Validasi (CSV)", class = "btn-primary"),
                       bsTooltip("download_forecast", "Unduh tabel perbandingan data aktual dan ramalan model pada data testing.", placement = "top", trigger = "hover"),
                       p(tags$i("*Evaluasi akurasi dihitung pada data Testing untuk menghindari overfitting.",
                                style = "margin-top: 12px; display: block; font-size: 12px; color: #6E6E73;"))
                ),
                column(width = 6,
                       withSpinner(plotlyOutput("accuracy_bar_plot", height = "290px"), type = 8, color = "#007AFF")
                )
              )
            )
          ),
          fluidRow(
            box(
              title = "Rekomendasi & Kesimpulan Metode Terbaik", width = 12, status = "success",
              htmlOutput("kesimpulan_global")
            )
          ),
          fluidRow(
            box(
              title = "Grafik Validasi Model (Training vs Testing vs Ramalan)", width = 12, status = "info",
              withSpinner(plotlyOutput("comparison_plot", height = "500px"), type = 8, color = "#007AFF")
            )
          ),
          fluidRow(
            box(
              title = "Interpretasi Kelayakan Setiap Metode", width = 12, status = "info",
              htmlOutput("kesimpulan_individual")
            )
          ),
          fluidRow(
            box(
              title = "Kriteria Informasi Seleksi Model (AIC / BIC / Log-Likelihood)", width = 12, status = "primary",
              tableOutput("model_info_table"),
              p(tags$i("*Model dengan nilai AIC dan BIC terkecil dinilai paling optimal secara parsimoni statistik.",
                       style = "margin-top: 8px; display: block; font-size: 12px; color: #6E6E73;"))
            )
          )
        ),

        tabPanel(
          title = tags$span(icon("chart-line"), " Proyeksi & Target"),
          fluidRow(
            box(
              title = "Proyeksi Horizon ke Depan (Seluruh Data Historis)", width = 12, status = "primary",
              withSpinner(plotlyOutput("future_plot", height = "520px"), type = 8, color = "#007AFF"),
              p("Pita transparan di sekitar garis ramalan menunjukkan interval kepercayaan 80% dan 95% untuk model terbaik.",
                style = "color: #48484A; margin-top: 10px;")
            )
          ),
          fluidRow(
            box(
              title = "Tabel Angka Proyeksi Masa Depan", width = 12, status = "success",
              DTOutput("future_table"),
              br(),
              downloadButton("download_future_csv", "Unduh Tabel Proyeksi (CSV)", class = "btn-success"),
              bsTooltip("download_future_csv", "Unduh tabel proyeksi masa depan beserta interval kepercayaan ke format CSV.", placement = "top", trigger = "hover")
            )
          ),
          fluidRow(
            box(
              title = "Simulator Target & Perencanaan Pertumbuhan (Goal Seeking)", width = 12, status = "warning", collapsible = TRUE,
              p("Tentukan target pencapaian di masa depan untuk menghitung laju pertumbuhan yang diperlukan serta probabilitas pencapaiannya berdasarkan model terbaik.",
                style = "color: #48484A;"),
              fluidRow(
                column(4, uiOutput("goal_seeking_inputs")),
                column(8, uiOutput("goal_seeking_results"))
              )
            )
          )
        ),

        tabPanel(
          title = tags$span(icon("stethoscope"), " Diagnostik Residual"),
          fluidRow(
            box(
              title = "Pilih Model untuk Diagnostik Sisaan", width = 12, status = "warning",
              selectInput("diag_model_choice", "Model yang Dianalisis Sisaannya:",
                          choices = c("SES" = "SES", "DES (Holt's)" = "DES", "TES (Holt-Winters)" = "TES", "ARIMA / SARIMA" = "ARIMA"))
            )
          ),
          fluidRow(
            box(
              title = "Grafik Autokorelasi Sisaan (ACF & PACF)", width = 12, status = "primary",
              fluidRow(
                column(6, withSpinner(plotOutput("acf_plot", height = "340px"), type = 8, color = "#007AFF")),
                column(6, withSpinner(plotOutput("pacf_plot", height = "340px"), type = 8, color = "#007AFF"))
              ),
              p("Batas garis biru putus-putus menunjukkan batas signifikansi 5%. Batang yang tetap berada di dalam batas menandakan tidak ada pola autokorelasi tersisa.",
                style = "color: #48484A; margin-top: 10px;")
            )
          ),
          fluidRow(
            box(
              title = "Uji Formal Asumsi Independensi (Ljung-Box Test)", width = 12, status = "info",
              uiOutput("ljung_box_result")
            )
          )
        )
      )
    }
  })

  # ============================================================================
  # PIPELINE PARSING UNIVERSAL (AMAN UNTUK DESIMAL, NEGATIF, DAN NA)
  # ============================================================================
  observeEvent(input$file, {
    req(input$file)

    tryCatch({
      ext <- tolower(tools::file_ext(input$file$name))

      if (ext == "csv") {
        first_line <- readLines(input$file$datapath, n = 1, warn = FALSE)
        sep_char <- if (length(first_line) > 0 && !is.na(first_line) && grepl(";", first_line)) ";" else ","
        raw <- read.csv(input$file$datapath, sep = sep_char, header = FALSE, stringsAsFactors = FALSE)
      } else if (ext %in% c("xlsx", "xls")) {
        raw <- as.data.frame(read_excel(input$file$datapath, col_names = FALSE))
      } else {
        showNotification("Format file tidak didukung! Gunakan CSV atau Excel.", type = "error")
        return(NULL)
      }

      if (is.null(raw) || nrow(raw) == 0 || ncol(raw) < 2) {
        showNotification("Berkas kosong atau jumlah kolom tidak mencukupi.", type = "error")
        return(NULL)
      }

      layout_type <- "vertical"
      horizontal_row_idx <- NULL
      for (i in 1:min(10, nrow(raw))) {
        row_vals <- trimws(as.character(raw[i, ]))
        if (sum(row_vals %in% MONTHS_ID, na.rm = TRUE) > 3) {
          layout_type <- "horizontal"
          horizontal_row_idx <- i
          break
        }
      }

      warnings_list <- character(0)

      if (layout_type == "horizontal") {
        req(horizontal_row_idx)
        month_row <- trimws(as.character(raw[horizontal_row_idx, ]))
        valid_time_cols <- which(month_row %in% MONTHS_ID)

        if (length(valid_time_cols) == 0) {
          stop("Tidak menemukan nama bulan Bahasa Indonesia di baris horizontal.")
        }

        year_row_idx <- max(1, horizontal_row_idx - 1)
        year_row <- as.character(raw[year_row_idx, ])

        base_year <- format(Sys.Date(), "%Y")
        found_year <- FALSE
        for (r in 1:horizontal_row_idx) {
          for (c in 1:ncol(raw)) {
            cell_val <- as.character(raw[r, c])
            if (!is.na(cell_val)) {
              cell_clean <- gsub("[^0-9]", "", cell_val)
              if (nchar(cell_clean) == 4) {
                base_year <- cell_clean
                found_year <- TRUE
                break
              }
            }
          }
          if (found_year) break
        }
        if (!found_year) {
          warnings_list <- c(warnings_list, paste("Tahun tidak ditemukan di header; menggunakan default", base_year))
        }

        calculated_years <- rep(base_year, length(year_row))
        current_running_year <- base_year
        for (c_idx in seq_along(year_row)) {
          cell_val <- year_row[c_idx]
          if (!is.na(cell_val)) {
            cell_clean <- gsub("[^0-9]", "", cell_val)
            if (nchar(cell_clean) == 4) current_running_year <- cell_clean
          }
          calculated_years[c_idx] <- current_running_year
        }

        cat_names <- character(0)
        if (horizontal_row_idx < nrow(raw)) {
          for (r_idx in (horizontal_row_idx + 1):nrow(raw)) {
            cat_name <- trimws(as.character(raw[r_idx, 1]))
            if (!is.na(cat_name) && cat_name != "" &&
                !grepl("TOTAL", toupper(cat_name)) && !grepl("SUMBER", toupper(cat_name))) {
              cat_names <- c(cat_names, cat_name)
            }
          }
        }
        cat_names <- unique(cat_names)
        if (length(cat_names) == 0) {
          stop("Tidak mendeteksi nama variabel/kelompok pada kolom pertama.")
        }

        df_final <- data.frame(matrix(NA_real_, nrow = length(valid_time_cols), ncol = (2 + length(cat_names))), check.names = FALSE)
        colnames(df_final) <- c("Tahun", "Bulan", cat_names)
        df_final$Tahun <- as.character(df_final$Tahun)
        df_final$Bulan <- as.character(df_final$Bulan)

        for (i in seq_along(valid_time_cols)) {
          m_idx <- valid_time_cols[i]
          df_final[i, "Tahun"] <- as.character(calculated_years[m_idx])
          df_final[i, "Bulan"] <- as.character(month_row[m_idx])

          for (r_idx in (horizontal_row_idx + 1):nrow(raw)) {
            cat_name <- trimws(as.character(raw[r_idx, 1]))
            if (!is.na(cat_name) && cat_name %in% cat_names) {
              df_final[i, cat_name] <- parse_number_id(raw[r_idx, m_idx])
            }
          }
        }

        month_order <- match(df_final$Bulan, MONTHS_ID)
        df_final <- df_final[order(as.numeric(df_final$Tahun), month_order), ]
        rownames(df_final) <- NULL
      } else {
        first_row_chars <- as.character(raw[1, ])
        if (any(grepl("Tahun", first_row_chars, ignore.case = TRUE), na.rm = TRUE) ||
            any(grepl("Bulan", first_row_chars, ignore.case = TRUE), na.rm = TRUE)) {
          header_row <- first_row_chars
          df_final <- raw[2:nrow(raw), , drop = FALSE]
        } else {
          header_row <- as.character(raw[2, ])
          is_header_empty <- length(header_row) < 2 || is.na(header_row[2]) || trimws(header_row[2]) == ""
          if (is_header_empty) {
            header_row <- first_row_chars
          }
          start_r <- min(4, nrow(raw))
          df_final <- raw[start_r:nrow(raw), , drop = FALSE]
        }

        col_count <- min(length(header_row), ncol(df_final))
        colnames(df_final)[1:col_count] <- header_row[1:col_count]
        colnames(df_final)[1:2] <- c("Tahun", "Bulan")

        if (ncol(df_final) < 3) {
          stop("File vertikal membutuhkan minimal 3 kolom: Tahun, Bulan, dan 1 kolom variabel angka.")
        }

        df_final <- df_final[!is.na(df_final$Bulan) & trimws(df_final$Bulan) != "", , drop = FALSE]
        df_final <- df_final[!is.na(df_final$Tahun) & !grepl("Sumber", df_final$Tahun, ignore.case = TRUE), , drop = FALSE]

        tahun_vector <- as.character(df_final$Tahun)
        if (length(tahun_vector) >= 2) {
          for (i in 2:length(tahun_vector)) {
            if (is.na(tahun_vector[i]) || trimws(tahun_vector[i]) == "") {
              tahun_vector[i] <- tahun_vector[i - 1]
            }
          }
        }
        df_final$Tahun <- tahun_vector
        df_final$Bulan <- trimws(as.character(df_final$Bulan))

        for (c in 3:ncol(df_final)) {
          df_final[, c] <- parse_number_id(df_final[, c])
        }
        rownames(df_final) <- NULL
      }

      na_total <- sum(is.na(df_final[, 3:ncol(df_final), drop = FALSE]))
      if (na_total > 0) {
        warnings_list <- c(warnings_list, paste(na_total, "sel kosong/NA terdeteksi dan akan diinterpolasi otomatis saat pemodelan."))
      }

      v$data <- df_final
      v$original_backup <- df_final
      v$raw_data <- df_final
      v$data_source_name <- input$file$name
      v$na_count_initial <- na_total
      v$parse_warnings <- warnings_list

      showNotification(paste("Berhasil memuat", nrow(df_final), "baris data dari", input$file$name), type = "message")
    }, error = function(e) {
      showNotification(
        paste("Struktur data tidak dikenali. Pastikan format tabel sesuai (Tahun, Bulan, Variabel). Detail:", e$message),
        type = "error", duration = 10
      )
      return(NULL)
    })
  })

  # Banner Kualitas Data
  output$data_quality_banner <- renderUI({
    req(v$data)
    warn_html <- ""
    if (length(v$parse_warnings) > 0) {
      warn_html <- paste0(
        "<div style='margin-top: 6px; color: #B45309; font-size: 12.5px;'>",
        icon("exclamation-circle"), " ", paste(v$parse_warnings, collapse = " · "),
        "</div>"
      )
    }
    HTML(paste0(
      "<div style='background: rgba(0, 122, 255, 0.08); border: 1px solid #F5F5F7; ",
      "border-radius: 12px; padding: 10px 16px; margin-bottom: 14px; display: flex; flex-direction: column;'>",
      "  <div style='font-size: 13px; color: #3A3A3C;'>",
      "    <i class='fa fa-check-circle' style='color: #1E8E3E;'></i> ",
      "    <b>Sumber Aktif:</b> ", v$data_source_name,
      "    &nbsp;|&nbsp; <b>Observasi:</b> ", nrow(v$data),
      "    &nbsp;|&nbsp; <b>Variabel:</b> ", ncol(v$data) - 2,
      "  </div>",
      warn_html,
      "</div>"
    ))
  })

  # Dropdown Variabel Y
  output$select_y_variable <- renderUI({
    req(v$data)
    kolom_tersedia <- colnames(v$data)[3:ncol(v$data)]
    selectInput("selected_y", "Pilih Variabel (Y):", choices = kolom_tersedia)
  })

  # Value Boxes
  output$total_rows_box <- renderValueBox({
    val <- if (is.null(v$data)) "0" else format(nrow(v$data), big.mark = ",")
    valueBox(value = val, subtitle = "Total Baris Data", icon = icon("table"), color = "blue")
  })

  output$year_range_box <- renderValueBox({
    range_str <- "-"
    if (!is.null(v$data)) {
      years <- suppressWarnings(as.numeric(v$data$Tahun))
      years <- years[!is.na(years)]
      if (length(years) > 0) range_str <- paste0(min(years), " - ", max(years))
    }
    valueBox(value = range_str, subtitle = "Rentang Tahun", icon = icon("calendar"), color = "green")
  })

  output$avg_value_box <- renderValueBox({
    if (is.null(v$data) || is.null(input$selected_y) || !(input$selected_y %in% colnames(v$data))) {
      return(valueBox(value = "-", subtitle = "Rata-rata Nilai (Y)", icon = icon("chart-line"), color = "purple"))
    }
    val <- mean(v$data[[input$selected_y]], na.rm = TRUE)
    formatted_val <- if (is.na(val)) "-" else format(round(val, 2), big.mark = ",")
    valueBox(value = formatted_val, subtitle = paste0("Rata-rata (", input$selected_y, ")"), icon = icon("chart-line"), color = "purple")
  })

  # Tour Guide Modal
  observeEvent(input$btn_guide, {
    showModal(modalDialog(
      title = tags$div(
        style = "display: flex; align-items: center; gap: 10px;",
        icon("info-circle", style = "color: #007AFF; font-size: 20px;"),
        tags$span("Panduan Penggunaan Aplikasi", style = "font-weight: 700; font-size: 18px;")
      ),
      easyClose = TRUE,
      footer = modalButton("Tutup", icon = icon("times")),
      size = "m",
      HTML("
        <div style='font-size: 14.5px; line-height: 1.65; color: #3A3A3C;'>
          <ol style='padding-left: 20px;'>
            <li style='margin-bottom: 10px;'><b>Upload / Muat Data:</b> Unggah berkas Excel/CSV Anda atau klik <i>Gunakan Data Contoh</i> di sidebar kiri.</li>
            <li style='margin-bottom: 10px;'><b>Cek Stasioneritas:</b> Periksa Uji ADF di tab <i>Data &amp; Eksplorasi</i> (p-value &lt; 0.05 menandakan data sudah stasioner).</li>
            <li style='margin-bottom: 10px;'><b>Simulasi Shock:</b> Uji dampak krisis atau lonjakan pada panel <i>Simulasi Shock Analysis</i>.</li>
            <li style='margin-bottom: 10px;'><b>Evaluasi &amp; Proyeksi:</b> Bandingkan akurasi model (SES, DES, TES, ARIMA) di tab <i>Evaluasi Model</i> dan lihat proyeksi di tab <i>Proyeksi &amp; Target</i>.</li>
          </ol>
        </div>
      ")
    ))
  })

  output$download_data <- downloadHandler(
    filename = function() paste0("data_clean_", Sys.Date(), ".csv"),
    content = function(file) {
      req(v$data)
      write.csv(v$data, file, row.names = FALSE)
    }
  )

  observeEvent(input$reset_data, {
    req(v$raw_data)
    v$data <- v$raw_data
    showNotification("Data berhasil direset ke kondisi awal unggahan.", type = "warning")
  })

  output$shock_context <- renderUI({
    req(v$data, input$selected_y, input$shock_val)
    mean_val <- mean(v$data[[input$selected_y]], na.rm = TRUE)
    if (is.na(mean_val) || mean_val == 0) {
      return(HTML("<div style='color: #6E6E73; font-size: 12.5px; margin: 5px 0;'>Rata-rata data tidak valid.</div>"))
    }
    pct <- (input$shock_val / mean_val) * 100
    color_style <- if (pct < 0) "color: #D93025;" else "color: #1E8E3E;"
    HTML(paste0(
      "<div style='margin: 6px 0 10px 0; font-size: 12.5px; ", color_style, " font-weight: 600;'>",
      "Skenario ini mengubah nilai sebesar ", round(pct, 2), "% dari rata-rata historis.",
      "</div>"
    ))
  })

  # Edit Sel Tabel Manual (DT rownames = FALSE -> col 0-based)
  observeEvent(input$table_clean_cell_edit, {
    req(v$data)
    info <- input$table_clean_cell_edit
    col_idx <- info$col + 1
    if (info$row < 1 || info$row > nrow(v$data) || col_idx < 1 || col_idx > ncol(v$data)) return(NULL)

    if (col_idx >= 3) {
      num_val <- parse_number_id(info$value)
      if (is.na(num_val)) {
        showNotification("Input harus berupa angka yang valid untuk kolom variabel.", type = "error")
        return(NULL)
      }
      v$data[info$row, col_idx] <- num_val
    } else {
      v$data[info$row, col_idx] <- as.character(info$value)
    }
  })

  observeEvent(input$btn_add, {
    req(v$data)
    df_curr <- v$data
    n <- nrow(df_curr)
    tahun_terakhir <- suppressWarnings(as.numeric(df_curr$Tahun[n]))
    if (is.na(tahun_terakhir)) tahun_terakhir <- as.numeric(format(Sys.Date(), "%Y"))

    bulan_terakhir <- trimws(as.character(df_curr$Bulan[n]))
    idx <- match(bulan_terakhir, MONTHS_ID)

    if (is.na(idx)) {
      bulan_baru <- MONTHS_ID[1]
      tahun_baru <- tahun_terakhir + 1
    } else if (idx == 12) {
      bulan_baru <- MONTHS_ID[1]
      tahun_baru <- tahun_terakhir + 1
    } else {
      bulan_baru <- MONTHS_ID[idx + 1]
      tahun_baru <- tahun_terakhir
    }

    baris_baru <- df_curr[n, , drop = FALSE]
    baris_baru$Tahun <- as.character(tahun_baru)
    baris_baru$Bulan <- bulan_baru
    for (c in 3:ncol(baris_baru)) {
      baris_baru[1, c] <- round(mean(df_curr[, c], na.rm = TRUE), 2)
    }
    v$data <- rbind(df_curr, baris_baru)
  })

  observeEvent(input$btn_del, {
    req(v$data)
    sel <- input$table_clean_rows_selected
    if (length(sel) > 0 && nrow(v$data) - length(sel) >= 4) {
      v$data <- v$data[-sel, , drop = FALSE]
    } else if (length(sel) > 0) {
      showNotification("Minimal sisakan 4 baris data untuk pemodelan.", type = "warning")
    }
  })

  observeEvent(input$btn_shock, {
    req(v$data, input$selected_y, input$shock_val, input$shock_duration)
    df_shock <- v$data
    n <- nrow(df_shock)
    durasi <- max(1, min(input$shock_duration, n))
    start_idx <- n - durasi + 1

    df_shock[start_idx:n, input$selected_y] <- df_shock[start_idx:n, input$selected_y] + input$shock_val
    df_shock[df_shock[, input$selected_y] < 0, input$selected_y] <- 0
    v$data <- df_shock
    showNotification(paste("Simulasi Shock diterapkan pada", durasi, "periode terakhir variabel", input$selected_y), type = "warning")
  })

  observeEvent(input$btn_reset_shock, {
    req(v$original_backup)
    v$data <- v$original_backup
    showNotification("Data dikembalikan ke kondisi sebelum shock.", type = "message")
  })

  # ============================================================================
  # TIME SERIES & DATA SPLITTING (KONSISTEN UNTUK SEMUA TAHAP)
  # ============================================================================
  ts_full <- reactive({
    req(v$data, input$selected_y, input$freq_choice)
    df <- v$data
    v_freq <- as.numeric(input$freq_choice)
    start_y <- suppressWarnings(as.numeric(df$Tahun[1]))
    if (is.na(start_y)) start_y <- as.numeric(format(Sys.Date(), "%Y"))

    if (v_freq == 1) {
      ts(df[[input$selected_y]], start = start_y, frequency = 1)
    } else {
      start_m <- match(trimws(as.character(df$Bulan[1])), MONTHS_ID)
      if (is.na(start_m)) start_m <- 1
      if (v_freq == 52 && start_m > 52) start_m <- 1
      ts(df[[input$selected_y]], start = c(start_y, start_m), frequency = v_freq)
    }
  })

  # Interpolasi NA untuk data aktual
  ts_clean_final <- reactive({
    req(ts_full())
    na.interp(ts_full())
  })

  # Data input untuk pemodelan, ADF, STL, dan proyeksi penuh (menerapkan tsclean jika aktif)
  ts_model_input <- reactive({
    req(ts_clean_final())
    res <- ts_clean_final()
    if (isTRUE(input$use_tsclean)) {
      res <- forecast::tsclean(res)
    }
    res
  })

  ts_train <- reactive({
    req(ts_model_input(), input$train_ratio)
    total_len <- length(ts_model_input())
    split_point <- max(3, min(total_len - 1, round(total_len * (input$train_ratio / 100))))
    subset(ts_model_input(), end = split_point)
  })

  # Testing selalu terhadap data aktual (tanpa tsclean agar evaluasi jujur)
  ts_test <- reactive({
    req(ts_clean_final(), input$train_ratio)
    total_len <- length(ts_clean_final())
    split_point <- max(3, min(total_len - 1, round(total_len * (input$train_ratio / 100))))
    subset(ts_clean_final(), start = split_point + 1)
  })

  # Render Tabel Data Editor
  output$table_clean <- renderDT({
    req(v$data)
    datatable(
      v$data,
      editable = "cell",
      selection = "single",
      rownames = FALSE,
      options = list(
        pageLength = 8,
        dom = "tp",
        scrollX = TRUE,
        initComplete = JS(
          "function(settings, json) {",
          "$(this.api().table().header()).css({'background-color': '#F5F5F7', 'color': '#1D1D1F', 'font-weight': '700'});",
          "}"
        )
      )
    )
  })

  # ============================================================================
  # UJI STASIONERITAS (ADF) & DEKOMPOSISI
  # ============================================================================
  output$preview_diff_plot <- renderPlot({
    req(ts_model_input())
    d <- as.numeric(input$plot_diff_choice)
    p_data <- if (d == 0) ts_model_input() else diff(ts_model_input(), differences = d)
    autoplot(p_data, colour = "#007AFF", linewidth = 0.9) +
      theme_foresight() +
      labs(title = paste("Plot Data Terkini (d =", d, ")"), x = "Waktu", y = "Nilai")
  }, bg = "transparent")

  output$adf_preview_test <- renderUI({
    req(ts_model_input())
    d <- as.numeric(input$plot_diff_choice)
    p_data <- if (d == 0) ts_model_input() else diff(ts_model_input(), differences = d)

    test_res <- tryCatch(tseries::adf.test(p_data), error = function(e) NULL)
    if (is.null(test_res)) {
      return(build_result_callout(
        title = "Hasil Uji Augmented Dickey-Fuller (ADF Test)",
        is_ok = FALSE,
        status_label = "Uji ADF tidak dapat dijalankan",
        metrics_rows = list("Catatan" = "Data tidak mencukupi atau bernilai konstan"),
        conclusion_html = "Tambahkan lebih banyak observasi atau pastikan data tidak konstan."
      ))
    }

    pval <- test_res$p.value
    is_stat <- pval < 0.05
    build_result_callout(
      title = "Hasil Uji Augmented Dickey-Fuller (ADF Test)",
      is_ok = is_stat,
      status_label = if (is_stat) "Data Sudah Stasioner" else "Data Belum Stasioner",
      metrics_rows = list(
        "Statistik Dickey-Fuller" = round(test_res$statistic, 4),
        "p-value" = round(pval, 4),
        "Hipotesis Alternatif" = test_res$alternative
      ),
      conclusion_html = if (is_stat) {
        "Nilai <b>p-value &lt; 0.05</b> menolak hipotesis nol unit root. Data telah stasioner pada tingkat differencing ini."
      } else {
        "Nilai <b>p-value &ge; 0.05</b> menunjukkan data masih mengandung tren/unit root. Coba pilih <b>Differencing 1 (d=1)</b> atau <b>(d=2)</b>."
      },
      footnote = "*Alpha = 5% (0.05)."
    )
  })

  output$decomp_plot <- renderPlot({
    req(ts_model_input())
    validate(
      need(frequency(ts_model_input()) > 1, "Dekomposisi STL membutuhkan data musiman (Frekuensi > 1, misalnya Bulanan atau Mingguan)."),
      need(length(ts_model_input()) >= 2 * frequency(ts_model_input()),
           paste("Dekomposisi STL membutuhkan minimal 2 siklus penuh (", 2 * frequency(ts_model_input()), "observasi)."))
    )
    decomp <- stl(ts_model_input(), s.window = "periodic")
    autoplot(decomp, colour = "#007AFF") +
      theme_foresight() +
      labs(title = paste("Hasil Dekomposisi STL Variabel:", input$selected_y), x = "Waktu")
  }, bg = "transparent")

  # ============================================================================
  # PEMODELAN TERPUSAT (HOLDOUT & FULL DATA)
  # ============================================================================
  h_test <- reactive({
    req(ts_test())
    length(ts_test())
  })

  holdout_models <- reactive({
    req(ts_train(), h_test(), input$selected_methods)
    methods <- input$selected_methods
    res <- list()
    for (m in methods) {
      res[[m]] <- fit_forecast_model(
        ts_obj = ts_train(),
        method = m,
        h = h_test(),
        custom_arima = input$custom_arima,
        p = input$arima_p,
        d = input$arima_d,
        q = input$arima_q
      )
    }
    res
  })

  valid_fh <- reactive({
    req(input$fh, input$freq_choice)
    max_h <- max(24, 5 * as.numeric(input$freq_choice))
    h <- suppressWarnings(as.integer(input$fh))
    if (is.na(h) || h < 1) h <- 1
    min(h, max_h)
  })

  full_models <- reactive({
    req(ts_model_input(), valid_fh(), input$selected_methods)
    methods <- input$selected_methods
    res <- list()
    for (m in methods) {
      res[[m]] <- fit_forecast_model(
        ts_obj = ts_model_input(),
        method = m,
        h = valid_fh(),
        custom_arima = input$custom_arima,
        p = input$arima_p,
        d = input$arima_d,
        q = input$arima_q
      )
    }
    res
  })

  # ============================================================================
  # EVALUASI AKURASI & KPI
  # ============================================================================
  accuracy_summary <- reactive({
    req(holdout_models(), ts_test(), input$selected_methods)
    mods <- holdout_models()
    label_map <- c(
      "SES" = "SES",
      "DES" = "DES (Holt's Linear)",
      "TES" = "TES (Holt-Winters)",
      "ARIMA" = "ARIMA / SARIMA"
    )

    df_list <- list()
    for (m in names(mods)) {
      item <- mods[[m]]
      if (!is.null(item$fc)) {
        min_len <- min(length(ts_test()), length(item$fc$mean))
        pred <- subset(item$fc$mean, end = min_len)
        act <- subset(ts_test(), end = min_len)
        acc <- tryCatch(accuracy(pred, act)[1, c("RMSE", "MAPE")], error = function(e) c(RMSE = NA, MAPE = NA))
        rmse_v <- if (is.finite(acc["RMSE"])) as.numeric(acc["RMSE"]) else NA_real_
        mape_v <- if (is.finite(acc["MAPE"])) as.numeric(acc["MAPE"]) else NA_real_

        df_list[[length(df_list) + 1]] <- data.frame(
          Key = m,
          Metode = label_map[[m]],
          Model_Aktual = item$actual_model,
          Fallback = item$fallback_used,
          RMSE = rmse_v,
          MAPE = mape_v,
          stringsAsFactors = FALSE
        )
      }
    }

    if (length(df_list) == 0) {
      return(data.frame(Key = character(0), Metode = character(0), Model_Aktual = character(0),
                        Fallback = logical(0), RMSE = numeric(0), MAPE = numeric(0), stringsAsFactors = FALSE))
    }
    do.call(rbind, df_list)
  })

  best_model_row <- reactive({
    req(accuracy_summary())
    df <- accuracy_summary()
    df_valid <- df[is.finite(df$MAPE), ]
    if (nrow(df_valid) == 0) {
      df_valid <- df[is.finite(df$RMSE), ]
      if (nrow(df_valid) == 0) return(NULL)
      return(df_valid[which.min(df_valid$RMSE), , drop = FALSE])
    }
    df_valid[which.min(df_valid$MAPE), , drop = FALSE]
  })

  best_model_type <- reactive({
    row <- best_model_row()
    if (is.null(row)) return(NULL)
    row$Key[1]
  })

  output$accuracy_table <- renderTable({
    df <- accuracy_summary()
    if (nrow(df) == 0) return(data.frame(Status = "Tidak ada metode terpilih atau semua model gagal."))
    out <- df[, c("Metode", "Model_Aktual", "RMSE", "MAPE")]
    colnames(out) <- c("Metode", "Model Aktual", "RMSE", "MAPE (%)")
    out
  }, digits = 4)

  output$accuracy_bar_plot <- renderPlotly({
    df <- accuracy_summary()
    df_valid <- df[is.finite(df$MAPE), ]
    if (nrow(df_valid) == 0) return(NULL)

    col_map <- c(
      "SES" = PALETTE_MODELS$SES,
      "DES (Holt's Linear)" = PALETTE_MODELS$DES,
      "TES (Holt-Winters)" = PALETTE_MODELS$TES,
      "ARIMA / SARIMA" = PALETTE_MODELS$ARIMA
    )

    p <- ggplot(df_valid, aes(x = reorder(Metode, -MAPE), y = MAPE, fill = Metode)) +
      geom_col(width = 0.55, show.legend = FALSE) +
      coord_flip() +
      scale_fill_manual(values = col_map) +
      theme_foresight() +
      labs(x = NULL, y = "MAPE (%)", title = "Perbandingan Nilai MAPE (%)")

    ggplotly(p) %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor  = "rgba(0,0,0,0)",
        xaxis = list(color = "#3A3A3C"),
        yaxis = list(color = "#3A3A3C")
      ) %>%
      config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d"))
  })

  output$model_info_table <- renderTable({
    mods <- holdout_models()
    df_list <- list()
    label_map <- c("SES" = "SES", "DES" = "DES (Holt's Linear)", "TES" = "TES (Holt-Winters)", "ARIMA" = "ARIMA / SARIMA")

    for (m in names(mods)) {
      fc_obj <- mods[[m]]$fc
      if (!is.null(fc_obj) && !is.null(fc_obj$model)) {
        mod <- fc_obj$model
        struct_str <- if (m == "ARIMA") {
          s <- gsub("Series: .*", "", capture.output(print(mod))[1])
          trimws(s)
        } else {
          paste0("ETS(", paste(mod$components[1:3], collapse = ","), ")")
        }
        df_list[[length(df_list) + 1]] <- data.frame(
          Metode = label_map[[m]],
          Struktur = struct_str,
          AIC = if (!is.null(mod$aic)) mod$aic else NA_real_,
          BIC = if (!is.null(mod$bic)) mod$bic else NA_real_,
          LogLik = if (!is.null(mod$loglik)) mod$loglik else NA_real_,
          stringsAsFactors = FALSE
        )
      }
    }
    if (length(df_list) == 0) return(NULL)
    do.call(rbind, df_list)
  }, digits = 4)

  output$download_forecast <- downloadHandler(
    filename = function() paste0("proyeksi_validasi_", Sys.Date(), ".csv"),
    content = function(file) {
      req(v$data, input$selected_y, holdout_models(), ts_test())
      n_test <- length(ts_test())
      n_total <- nrow(v$data)
      test_rows <- v$data[(n_total - n_test + 1):n_total, , drop = FALSE]

      export_df <- data.frame(
        Tahun = test_rows$Tahun,
        Bulan = test_rows$Bulan,
        Aktual = as.numeric(ts_test()),
        stringsAsFactors = FALSE
      )
      mods <- holdout_models()
      for (m in names(mods)) {
        if (!is.null(mods[[m]]$fc)) {
          export_df[[paste0("Ramalan_", m)]] <- round(as.numeric(mods[[m]]$fc$mean)[1:n_test], 4)
        }
      }
      write.csv(export_df, file, row.names = FALSE)
    }
  )

  # KPI Cards Evaluasi Model
  output$kpi_cards <- renderUI({
    df <- accuracy_summary()
    df_valid <- df[is.finite(df$MAPE), ]
    if (nrow(df_valid) == 0) return(NULL)

    best_idx <- which.min(df_valid$MAPE)
    col_width <- max(3, 12 %/% nrow(df_valid))

    cards <- lapply(seq_len(nrow(df_valid)), function(i) {
      is_best <- (i == best_idx)
      badge_fb <- if (isTRUE(df_valid$Fallback[i])) " (Fallback)" else ""
      column(
        width = col_width,
        valueBox(
          value = paste0(round(df_valid$MAPE[i], 2), "%"),
          subtitle = tags$div(
            tags$strong(paste0(if (is_best) "Terbaik: " else "", df_valid$Metode[i], badge_fb)),
            tags$br(),
            paste0("RMSE: ", format(round(df_valid$RMSE[i], 2), big.mark = ","))
          ),
          icon = if (is_best) icon("trophy") else icon("chart-bar"),
          color = if (is_best) "green" else "teal",
          width = NULL
        )
      )
    })
    fluidRow(cards)
  })

  output$kesimpulan_individual <- renderUI({
    df <- accuracy_summary()
    if (nrow(df) == 0) return(NULL)
    mods <- holdout_models()
    best_key <- best_model_type()

    desc_map <- list(
      SES = "Model SES mengasumsikan data stasioner di sekitar level tanpa tren maupun pola musiman.",
      DES = "Model DES (Holt's Linear) menangkap komponen level dan tren linier tanpa pola musiman.",
      TES = "Model TES (Holt-Winters) memodelkan level, tren, dan variasi musiman secara simultan.",
      ARIMA = "Model ARIMA/SARIMA memodelkan autokorelasi, differencing, dan moving average secara statistik."
    )

    items <- lapply(seq_len(nrow(df)), function(i) {
      k <- df$Key[i]
      mape_val <- round(df$MAPE[i], 2)
      is_best <- identical(k, best_key)
      fb_note <- if (isTRUE(df$Fallback[i])) {
        paste0("<span class='fallback-badge'>Fallback: ", df$Model_Aktual[i], "</span>")
      } else ""

      # Pita interpretasi MAPE standar
      tier_badge <- if (!is.finite(mape_val)) {
        "<span class='label label-default'>Tidak Valid</span>"
      } else if (mape_val < 10) {
        "<span class='label label-success'>Sangat Akurat (&lt;10%)</span>"
      } else if (mape_val < 20) {
        "<span class='label label-info'>Baik (10–20%)</span>"
      } else if (mape_val < 50) {
        "<span class='label label-warning'>Cukup (20–50%)</span>"
      } else {
        "<span class='label label-danger'>Lemah (&gt;50%)</span>"
      }

      best_tag <- if (is_best) " <span class='label label-primary'><i class='fa fa-trophy'></i> Peringkat 1</span>" else ""
      fb_reason <- if (isTRUE(df$Fallback[i]) && !is.null(mods[[k]]$fallback_reason)) {
        paste0("<div style='font-size: 12px; color: #B45309; margin-top: 4px;'>", icon("info-circle"), " ", mods[[k]]$fallback_reason, "</div>")
      } else ""

      paste0(
        "<div class='list-group-item-dark'>",
        "  <div style='display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 6px;'>",
        "    <span><b>", df$Metode[i], "</b>", fb_note, "</span>",
        "    <span>MAPE: <span class='badge bg-blue'>", mape_val, "%</span> &nbsp;", tier_badge, best_tag, "</span>",
        "  </div>",
        "  <div style='font-size: 12.5px; color: #6E6E73; margin-top: 6px;'>", desc_map[[k]], "</div>",
        fb_reason,
        "</div>"
      )
    })
    HTML(paste0("<div style='margin-bottom: 0;'>", paste(items, collapse = ""), "</div>"))
  })

  output$kesimpulan_global <- renderUI({
    df <- accuracy_summary()
    df_valid <- df[is.finite(df$MAPE) & is.finite(df$RMSE), ]
    if (nrow(df_valid) == 0) return(HTML("<p style='color: #48484A;'>Pilih minimal satu metode di sidebar.</p>"))

    idx_mape <- which.min(df_valid$MAPE)
    idx_rmse <- which.min(df_valid$RMSE)
    best_mape_name <- df_valid$Metode[idx_mape]
    best_rmse_name <- df_valid$Metode[idx_rmse]

    sintesis <- if (best_mape_name == best_rmse_name) {
      paste0(
        "Terjadi <b>konsensus mutlak</b>: metode <b>", best_mape_name,
        "</b> unggul baik pada persentase galat (MAPE = <b>", round(df_valid$MAPE[idx_mape], 2),
        "%</b>) maupun skala galat riil (RMSE = <b>", format(round(df_valid$RMSE[idx_rmse], 2), big.mark = ","), "</b>)."
      )
    } else {
      paste0(
        "Terdapat <i>trade-off</i> metrik: <b>", best_mape_name,
        "</b> terbaik berdasarkan MAPE (<b>", round(df_valid$MAPE[idx_mape], 2),
        "%</b>), sedangkan <b>", best_rmse_name,
        "</b> terbaik dalam menekan galat besar berdasarkan RMSE (<b>", format(round(df_valid$RMSE[idx_rmse], 2), big.mark = ","), "</b>)."
      )
    }

    HTML(paste0(
      "<h4 style='margin-top: 0; font-weight: 700; color: #1D1D1F;'>Rekomendasi Keputusan Akhir untuk [", input$selected_y, "]</h4>",
      "<div class='callout callout-success' style='padding: 14px 16px; margin-bottom: 12px;'>",
      "  <p style='margin: 0; font-size: 14px;'>", sintesis, "</p>",
      "</div>",
      "<p style='color: #48484A; font-size: 13px; margin-bottom: 0;'>Gunakan zoom &amp; range slider pada grafik validasi di bawah untuk memeriksa seberapa presisi garis proyeksi mengikuti data testing (garis kuning).</p>"
    ))
  })

  output$comparison_plot <- renderPlotly({
    req(ts_train(), ts_test(), holdout_models(), input$selected_y)
    mods <- holdout_models()

    p <- autoplot(ts_train(), series = "Data Training", linewidth = 0.9) +
      autolayer(ts_test(), series = "Data Testing (Aktual)", linewidth = 0.95)

    warna <- c("Data Training" = PALETTE_MODELS$actual, "Data Testing (Aktual)" = PALETTE_MODELS$testing)
    series_labels <- c("SES" = "Ramalan SES", "DES" = "Ramalan DES", "TES" = "Ramalan TES", "ARIMA" = "Ramalan ARIMA")

    for (m in names(mods)) {
      if (!is.null(mods[[m]]$fc)) {
        lbl <- series_labels[[m]]
        p <- p + autolayer(mods[[m]]$fc$mean, series = lbl, linewidth = 0.9)
        warna[[lbl]] <- PALETTE_MODELS[[m]]
      }
    }

    p_gg <- p + theme_foresight() +
      labs(title = paste("Uji Validasi Model pada Variabel:", input$selected_y),
           x = "Waktu", y = "Nilai", color = "Komponen") +
      scale_color_manual(values = warna)

    ggplotly(p_gg) %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor  = "rgba(0,0,0,0)",
        hovermode     = "x unified",
        legend        = list(font = list(color = "#3A3A3C")),
        xaxis         = list(color = "#3A3A3C", rangeslider = list(visible = TRUE)),
        yaxis         = list(color = "#3A3A3C")
      ) %>%
      config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d"))
  })

  # ============================================================================
  # PROYEKSI MASA DEPAN & GOAL SEEKING
  # ============================================================================
  add_forecast_ribbon <- function(p_obj, fc_obj) {
    tryCatch({
      times <- as.numeric(time(fc_obj$mean))
      lower_80 <- as.numeric(fc_obj$lower[, 1])
      upper_80 <- as.numeric(fc_obj$upper[, 1])
      lower_95 <- as.numeric(fc_obj$lower[, 2])
      upper_95 <- as.numeric(fc_obj$upper[, 2])

      ribbon_df <- data.frame(
        time = times, lower_80 = lower_80, upper_80 = upper_80,
        lower_95 = lower_95, upper_95 = upper_95
      )
      p_obj +
        geom_ribbon(data = ribbon_df, aes(x = time, ymin = lower_95, ymax = upper_95),
                    fill = "#007AFF", alpha = 0.14, inherit.aes = FALSE, show.legend = FALSE) +
        geom_ribbon(data = ribbon_df, aes(x = time, ymin = lower_80, ymax = upper_80),
                    fill = "#007AFF", alpha = 0.25, inherit.aes = FALSE, show.legend = FALSE)
    }, error = function(e) p_obj)
  }

  output$future_plot <- renderPlotly({
    req(ts_model_input(), full_models(), input$selected_y)
    mods <- full_models()
    best_type <- best_model_type()

    p <- autoplot(ts_model_input(), series = "Data Historis", linewidth = 0.9)
    warna <- c("Data Historis" = PALETTE_MODELS$actual)
    series_labels <- c("SES" = "Proyeksi SES", "DES" = "Proyeksi DES", "TES" = "Proyeksi TES", "ARIMA" = "Proyeksi ARIMA")

    for (m in names(mods)) {
      if (!is.null(mods[[m]]$fc)) {
        lbl <- series_labels[[m]]
        p <- p + autolayer(mods[[m]]$fc$mean, series = lbl, linewidth = 0.95)
        warna[[lbl]] <- PALETTE_MODELS[[m]]
        if (identical(best_type, m)) {
          p <- add_forecast_ribbon(p, mods[[m]]$fc)
        }
      }
    }

    # Garis Target Overlay mengacu ke model terbaik (konsisten dengan Goal Seeking)
    p <- tryCatch({
      if (isTRUE(input$show_target_path) && !is.null(input$target_value) && !is.null(input$target_step)) {
        ref_fc <- if (!is.null(best_type) && !is.null(mods[[best_type]]$fc)) mods[[best_type]]$fc else mods[[1]]$fc
        if (!is.null(ref_fc) && input$target_step <= length(ref_fc$mean)) {
          times_hist <- as.numeric(time(ts_model_input()))
          times_fc <- as.numeric(time(ref_fc$mean))
          y_hist <- as.numeric(ts_model_input())

          target_df <- data.frame(
            time = c(times_hist[length(times_hist)], times_fc[input$target_step]),
            value = c(y_hist[length(y_hist)], input$target_value)
          )
          p <- p +
            geom_line(data = target_df, aes(x = time, y = value),
                      color = "#F5B83D", linetype = "dashed", linewidth = 1.1, inherit.aes = FALSE) +
            geom_point(data = target_df[2, , drop = FALSE], aes(x = time, y = value),
                       color = "#F5B83D", size = 3.5, inherit.aes = FALSE)
        }
      }
      p
    }, error = function(e) p)

    p_gg <- p + theme_foresight() +
      labs(title = paste("Proyeksi Masa Depan untuk:", input$selected_y),
           x = "Waktu", y = "Nilai", color = "Model") +
      scale_color_manual(values = warna)

    ggplotly(p_gg) %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor  = "rgba(0,0,0,0)",
        hovermode     = "x unified",
        legend        = list(font = list(color = "#3A3A3C")),
        xaxis         = list(color = "#3A3A3C", rangeslider = list(visible = TRUE)),
        yaxis         = list(color = "#3A3A3C")
      ) %>%
      config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d"))
  })

  future_data_df <- reactive({
    req(full_models(), input$freq_choice)
    mods <- full_models()
    valid_mods <- Filter(function(x) !is.null(x$fc), mods)
    req(length(valid_mods) > 0)

    fc_ref <- valid_mods[[1]]$fc
    times <- time(fc_ref$mean)
    v_freq <- as.numeric(input$freq_choice)
    years <- floor(times)

    period_names <- if (v_freq == 12) {
      m_idx <- pmin(12, pmax(1, round((times - years) * 12) + 1))
      MONTHS_ID[m_idx]
    } else if (v_freq == 52) {
      w_idx <- round((times - years) * 52) + 1
      paste0("Minggu-", w_idx)
    } else {
      rep("-", length(times))
    }

    df <- data.frame(Tahun = as.character(years), Periode = period_names, stringsAsFactors = FALSE)
    for (m in names(valid_mods)) {
      df[[paste0("Proyeksi_", m)]] <- round(as.numeric(valid_mods[[m]]$fc$mean), 2)
    }

    best_type <- best_model_type()
    if (!is.null(best_type) && !is.null(valid_mods[[best_type]])) {
      best_fc <- valid_mods[[best_type]]$fc
      tryCatch({
        df[[paste0("Bawah_80_(", best_type, ")")]] <- round(as.numeric(best_fc$lower[, 1]), 2)
        df[[paste0("Atas_80_(", best_type, ")")]]  <- round(as.numeric(best_fc$upper[, 1]), 2)
        df[[paste0("Bawah_95_(", best_type, ")")]] <- round(as.numeric(best_fc$lower[, 2]), 2)
        df[[paste0("Atas_95_(", best_type, ")")]]  <- round(as.numeric(best_fc$upper[, 2]), 2)
      }, error = function(e) {})
    }
    df
  })

  output$future_table <- renderDT({
    req(future_data_df())
    datatable(
      future_data_df(),
      rownames = FALSE,
      options = list(
        pageLength = 12,
        dom = "tp",
        scrollX = TRUE,
        initComplete = JS(
          "function(settings, json) {",
          "$(this.api().table().header()).css({'background-color': '#F5F5F7', 'color': '#1D1D1F', 'font-weight': '700'});",
          "}"
        )
      )
    )
  })

  output$download_future_csv <- downloadHandler(
    filename = function() paste0("proyeksi_masa_depan_", Sys.Date(), ".csv"),
    content = function(file) {
      req(future_data_df())
      write.csv(future_data_df(), file, row.names = FALSE)
    }
  )

  # ============================================================================
  # DIAGNOSTIK RESIDUAL (TERPUSAT)
  # ============================================================================
  diag_residuals <- reactive({
    req(input$diag_model_choice, holdout_models())
    mods <- holdout_models()
    item <- mods[[input$diag_model_choice]]
    if (is.null(item) || is.null(item$fc)) return(NULL)
    item$fc$residuals
  })

  output$acf_plot <- renderPlot({
    res <- diag_residuals()
    validate(need(!is.null(res), "Pilih model yang aktif di sidebar untuk melihat ACF residual."))
    ggAcf(res) + theme_foresight() + labs(title = paste("ACF Sisaan Model", input$diag_model_choice))
  }, bg = "transparent")

  output$pacf_plot <- renderPlot({
    res <- diag_residuals()
    validate(need(!is.null(res), "Pilih model yang aktif di sidebar untuk melihat PACF residual."))
    ggPacf(res) + theme_foresight() + labs(title = paste("PACF Sisaan Model", input$diag_model_choice))
  }, bg = "transparent")

  output$ljung_box_result <- renderUI({
    res <- diag_residuals()
    if (is.null(res)) {
      return(build_result_callout(
        title = "Hasil Uji Ljung-Box",
        is_ok = FALSE,
        status_label = "Sisaan model tidak tersedia",
        metrics_rows = list("Catatan" = "Pastikan model terpilih aktif di sidebar."),
        conclusion_html = "Aktifkan metode terkait pada panel konfigurasi model."
      ))
    }

    res <- na.omit(res)
    if (length(res) < 5) {
      return(HTML("<div style='color: #F5B83D; font-weight: 600;'>Data sisaan terlalu sedikit untuk uji Ljung-Box.</div>"))
    }

    v_freq <- as.numeric(input$freq_choice)
    lag_val <- min(if (v_freq > 1) 2 * v_freq else 10, length(res) - 1)
    test_res <- tryCatch(Box.test(res, lag = lag_val, type = "Ljung-Box"), error = function(e) NULL)
    if (is.null(test_res)) return(NULL)

    pval <- test_res$p.value
    is_wn <- pval >= 0.05

    build_result_callout(
      title = paste0("Hasil Uji Ljung-Box (Lag = ", lag_val, ")"),
      is_ok = is_wn,
      status_label = if (is_wn) "Sisaan Independen (White Noise)" else "Sisaan Mengandung Autokorelasi",
      metrics_rows = list(
        "Statistik Chi-Square" = round(test_res$statistic, 4),
        "p-value" = round(pval, 4)
      ),
      conclusion_html = if (is_wn) {
        "Nilai <b>p-value &ge; 0.05</b> menunjukkan tidak ada autokorelasi signifikan yang tersisa pada residual (memenuhi asumsi white noise; catatan: tetap evaluasi metrik akurasi MAPE/RMSE pada data testing)."
      } else {
        "Nilai <b>p-value &lt; 0.05</b> menunjukkan masih ada pola autokorelasi pada sisaan. Pertimbangkan metode lain atau penyesuaian order ARIMA."
      }
    )
  })

  # ============================================================================
  # GOAL SEEKING & GROWTH PLANNER (TANPA RESET INPUT SAAT EDIT)
  # ============================================================================
  output$goal_seeking_inputs <- renderUI({
    req(v$data, input$selected_y)
    y_vals <- isolate(v$data[[input$selected_y]])
    last_val <- y_vals[length(y_vals)]
    default_target <- if (!is.na(last_val) && last_val > 0) round(last_val * 1.15, 2) else 1000
    max_h <- isolate(valid_fh())

    tagList(
      numericInput("target_value", "Target Nilai Pencapaian:", value = default_target),
      sliderInput("target_step", "Horizon Target (Periode Ke-):", min = 1, max = max_h, value = max_h, step = 1),
      checkboxInput("show_target_path", "Tampilkan Garis Target di Grafik Proyeksi", value = TRUE),
      bsTooltip("target_value", "Masukkan nilai target yang ingin dicapai pada periode tertentu.", placement = "top", trigger = "hover"),
      bsTooltip("target_step", "Periode masa depan tempat target tersebut ingin dicapai.", placement = "top", trigger = "hover")
    )
  })

  observeEvent(valid_fh(), {
    req(input$target_step)
    max_h <- valid_fh()
    new_val <- min(input$target_step, max_h)
    updateSliderInput(session, "target_step", max = max_h, value = new_val)
  })

  output$goal_seeking_results <- renderUI({
    req(v$data, input$selected_y, input$target_value, input$target_step, input$freq_choice)

    y_vals <- v$data[[input$selected_y]]
    n_hist <- length(y_vals)
    last_val <- y_vals[n_hist]
    target_val <- input$target_value
    h <- input$target_step

    if (is.null(last_val) || is.na(last_val) || last_val <= 0 || is.na(target_val) || target_val <= 0) {
      return(HTML("<div style='color: #F5B83D;'>Masukkan target nilai yang valid (lebih besar dari 0).</div>"))
    }

    req_growth_pct <- ((target_val / last_val)^(1 / h) - 1) * 100

    # Probabilitas pencapaian dari distribusi ramalan model terbaik (mean & interval 95%)
    mods <- full_models()
    best_type <- best_model_type()
    best_fc <- if (!is.null(best_type) && !is.null(mods[[best_type]]$fc)) mods[[best_type]]$fc else NULL

    prob_text <- "N/A"
    model_forecast_val <- NA_real_
    feasibility <- "Belum Dapat Dievaluasi"
    feas_color <- "#6E6E73"
    feas_bg <- "rgba(148, 163, 184, 0.12)"
    feas_desc <- "Aktifkan minimal satu model untuk mengevaluasi probabilitas pencapaian target."

    if (!is.null(best_fc) && h <= length(best_fc$mean)) {
      model_forecast_val <- as.numeric(best_fc$mean)[h]
      upper_95 <- as.numeric(best_fc$upper[h, 2])
      sd_h <- abs(upper_95 - model_forecast_val) / 1.96
      prob_achieve <- if (is.finite(sd_h) && sd_h > 0) {
        (1 - pnorm((target_val - model_forecast_val) / sd_h)) * 100
      } else {
        if (model_forecast_val >= target_val) 95 else 5
      }
      prob_text <- paste0(round(prob_achieve, 1), "%")

      if (prob_achieve >= 40) {
        feasibility <- "Sangat Realistis"
        feas_color <- "#1E8E3E"
        feas_bg <- "rgba(46, 194, 126, 0.14)"
        feas_desc <- "Target berada dalam rentang proyeksi wajar model terbaik dengan probabilitas pencapaian tinggi."
      } else if (prob_achieve >= 15) {
        feasibility <- "Cukup Menantang"
        feas_color <- "#F5B83D"
        feas_bg <- "rgba(245, 184, 61, 0.14)"
        feas_desc <- "Target melampaui proyeksi rata-rata model; membutuhkan dorongan atau intervensi tambahan."
      } else {
        feasibility <- "Sangat Ambisius (Ekstrem)"
        feas_color <- "#D93025"
        feas_bg <- "rgba(240, 106, 106, 0.14)"
        feas_desc <- "Target berada jauh di atas batas atas ketidakpastian statistik model; diperlukan perubahan struktural besar."
      }
    }

    v_freq <- as.numeric(input$freq_choice)
    freq_label <- if (v_freq == 12) "Bulan" else if (v_freq == 52) "Minggu" else "Tahun"

    gap_html <- ""
    if (is.finite(model_forecast_val)) {
      gap <- target_val - model_forecast_val
      gap_pct <- (gap / model_forecast_val) * 100
      gap_desc <- if (gap > 0) {
        paste0("Proyeksi model terbaik: <b>", format(round(model_forecast_val, 2), big.mark = ","),
               "</b>. Gap kekurangan: <span style='color: #D93025; font-weight: 700;'>",
               format(round(gap, 2), big.mark = ","), " (", round(gap_pct, 2), "%)</span>.")
      } else {
        paste0("Proyeksi model terbaik: <b>", format(round(model_forecast_val, 2), big.mark = ","),
               "</b>. Proyeksi <span style='color: #1E8E3E; font-weight: 700;'>melampaui target</span> sebesar ",
               format(round(abs(gap), 2), big.mark = ","), " (", round(abs(gap_pct), 2), "%).")
      }
      gap_html <- paste0("<div style='font-size: 13px; color: #3A3A3C; margin-top: 10px;'>", gap_desc, "</div>")
    }

    HTML(paste0(
      "<div style='border: 1px solid ", feas_color, "; padding: 18px; border-radius: 12px; background: ", feas_bg, ";'>",
      "  <h4 style='margin: 0 0 12px 0; font-weight: 700; color: #1D1D1F;'>Analisis Kelayakan &amp; Probabilitas Target</h4>",
      "  <table style='width: 100%; margin-bottom: 10px; border-collapse: collapse;'>",
      "    <tr><td style='padding: 5px 0; color: #6E6E73; width: 48%;'>Nilai Awal (Terbaru):</td><td style='font-weight: 600; color: #1D1D1F; font-variant-numeric: tabular-nums;'>", format(round(last_val, 2), big.mark = ","), "</td></tr>",
      "    <tr><td style='padding: 5px 0; color: #6E6E73;'>Target Nilai (Periode Ke-", h, "):</td><td style='font-weight: 700; color: #F5B83D; font-variant-numeric: tabular-nums;'>", format(round(target_val, 2), big.mark = ","), "</td></tr>",
      "    <tr><td style='padding: 5px 0; color: #6E6E73;'>Pertumbuhan Dibutuhkan (per ", freq_label, "):</td><td style='font-weight: 600; color: #1D1D1F;'>", round(req_growth_pct, 2), "%</td></tr>",
      "    <tr><td style='padding: 5px 0; color: #6E6E73;'>Probabilitas Pencapaian (Distribusi Forecast):</td><td style='font-weight: 700; color: ", feas_color, ";'>", prob_text, "</td></tr>",
      "  </table>",
      "  <div style='font-size: 14px;'><b>Status Kelayakan:</b> <span style='color: ", feas_color, "; font-weight: 700;'>", feasibility, "</span></div>",
      "  <p style='margin: 6px 0 0 0; font-size: 13px; color: #48484A; font-style: italic;'>", feas_desc, "</p>",
      gap_html,
      "</div>"
    ))
  })
}

# ==============================================================================
# 3. EKSEKUSI APLIKASI
# ==============================================================================
shinyApp(ui, server)
