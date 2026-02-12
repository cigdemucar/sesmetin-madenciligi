# -*- coding: utf-8 -*-
options(encoding = "UTF-8")
Sys.setlocale("LC_ALL", "Turkish")

library(shiny)     # Canlı ve etkileşimli web tabanlı arayüz oluşturmak için
library(tuneR)     # Ses dosyalarını (wav) okumak ve ses verisini işlemek için
library(seewave)   # Dalga formu, spektrogram, enerji ve frekans analizleri için
library(ggplot2)   # Ses verilerine ait grafik ve görselleştirmeleri oluşturmak için
library(plotly)    # Canlı, etkileşimli ve animasyonlu grafikler üretmek için
library(av)        # m4a formatındaki ses dosyalarını wav formatına dönüştürmek için

# ========== CANLI SES ANALIZI UI ==========
ui <- fluidPage(
  tags$head(tags$meta(charset = "UTF-8")),
  
  titlePanel(HTML("&#127908; Canl&#305; Ses Analizi - Animasyonlu")),
  
  sidebarLayout(
    sidebarPanel(
      fileInput("audio", HTML("Ses Dosyas&#305; Y&#252;kle"), 
                accept = c(".wav", ".m4a")),
      
      sliderInput("speed", HTML("Oynatma H&#305;z&#305;:"), 
                  min = 0.1, max = 2, value = 1, step = 0.1),
      
      sliderInput("window", "Pencere Boyutu (saniye):", 
                  min = 0.5, max = 5, value = 2, step = 0.5),
      
      actionButton("play", HTML("&#9654; Oynat"), class = "btn-success btn-lg"),
      actionButton("pause", HTML("&#9208; Duraklat"), class = "btn-warning btn-lg"),
      actionButton("stop", HTML("&#9209; Durdur"), class = "btn-danger btn-lg"),
      
      hr(),
      h4(HTML("Canl&#305; &#304;statistikler:")),
      verbatimTextOutput("stats"),
      
      # Progress bar
      hr(),
      uiOutput("progress_ui")
    ),
    
    mainPanel(
      tabsetPanel(id = "tabs",
                  tabPanel("Canli Dalga Formu", 
                           plotlyOutput("live_wave", height = "500px")),
                  
                  tabPanel("Canli Spektrogram", 
                           plotOutput("live_spec", height = "500px")),
                  
                  tabPanel("Frekans Analizi", 
                           plotlyOutput("live_freq", height = "500px")),
                  
                  tabPanel("Enerji Gostergesi",
                           plotlyOutput("live_energy", height = "500px")),
                  
                  tabPanel("3D Animasyon",
                           plotlyOutput("live_3d", height = "600px"))
      )
    )
  )
)

# ========== CANLI SES ANALIZI SERVER ==========
server <- function(input, output, session) {
  
  # Reaktif degerler
  audio_data <- reactiveVal(NULL)
  current_pos <- reactiveVal(1)
  is_playing <- reactiveVal(FALSE)
  
  # Ses dosyasi yukleme
  observeEvent(input$audio, {
    req(input$audio)
    
    ext <- tools::file_ext(input$audio$name)
    tmp_wav <- tempfile(fileext = ".wav")
    
    withProgress(message = 'Ses yukleniyor...', {
      tryCatch({
        if (ext == "m4a") {
          av::av_audio_convert(input$audio$datapath, tmp_wav, format = "wav")
          wave <- readWave(tmp_wav)
        } else {
          wave <- readWave(input$audio$datapath)
        }
        
        audio_data(wave)
        current_pos(1)
        is_playing(FALSE)
        
        showNotification("Ses basariyla yuklendi! Oynat butonuna basin.", 
                         type = "message", duration = 5)
      }, error = function(e) {
        showNotification(paste("Hata:", e$message), type = "error")
      })
    })
  })
  
  # Oynatma kontrolu
  observeEvent(input$play, {
    req(audio_data())
    is_playing(TRUE)
    showNotification("Oynatiliyor...", type = "message", duration = 2)
  })
  
  observeEvent(input$pause, {
    is_playing(FALSE)
    showNotification("Duraklatildi", type = "warning", duration = 2)
  })
  
  observeEvent(input$stop, {
    is_playing(FALSE)
    current_pos(1)
    showNotification("Durduruldu", type = "error", duration = 2)
  })
  
  # Progress bar
  output$progress_ui <- renderUI({
    req(audio_data())
    wave <- audio_data()
    pos <- current_pos()
    progress <- round((pos / length(wave@left)) * 100, 1)
    
    tagList(
      tags$div(style = "margin-top: 10px;",
               tags$strong(paste0("Ilerleme: ", progress, "%")),
               tags$div(class = "progress", style = "margin-top: 5px;",
                        tags$div(class = "progress-bar progress-bar-striped active",
                                 role = "progressbar",
                                 style = paste0("width: ", progress, "%"))
               )
      )
    )
  })
  
  # CANLI GUNCELLEME - Her 100ms
  observe({
    invalidateLater(100, session)
    
    if (is_playing() && !is.null(audio_data())) {
      wave <- audio_data()
      sr <- wave@samp.rate
      
      pos <- current_pos()
      step <- round(sr * 0.1 * input$speed)
      new_pos <- pos + step
      
      if (new_pos >= length(wave@left)) {
        new_pos <- 1
        is_playing(FALSE)
        showNotification("Oynatma tamamlandi!", type = "message")
      }
      
      current_pos(new_pos)
    }
  })
  
  # 1. CANLI DALGA FORMU
  output$live_wave <- renderPlotly({
    req(audio_data())
    
    # Animasyon icin reaktif tetikleyici
    if(is_playing()) invalidateLater(100, session)
    
    wave <- audio_data()
    pos <- current_pos()
    sr <- wave@samp.rate
    window_samples <- round(sr * input$window)
    
    start <- max(1, pos)
    end <- min(length(wave@left), pos + window_samples)
    
    segment <- wave@left[start:end]
    time <- seq(start/sr, end/sr, length.out = length(segment))
    
    plot_ly(x = time, y = segment, 
            type = "scatter", mode = "lines",
            line = list(color = "#3498db", width = 2),
            name = "Ses Dalgasi") %>%
      add_trace(x = rep(pos/sr, 2), y = c(-1, 1),
                type = "scatter", mode = "lines",
                line = list(color = "red", width = 3, dash = "dash"),
                name = "Mevcut Pozisyon") %>%
      layout(
        title = list(text = paste("Canli Dalga Formu -", round(pos/sr, 2), "saniye"),
                     font = list(size = 18)),
        xaxis = list(title = "Zaman (s)"),
        yaxis = list(title = "Genlik", range = c(-1, 1)),
        showlegend = TRUE
      )
  })
  
  # 2. CANLI SPEKTROGRAM
  output$live_spec <- renderPlot({
    req(audio_data())
    
    if(is_playing()) invalidateLater(100, session)
    
    wave <- audio_data()
    pos <- current_pos()
    sr <- wave@samp.rate
    window_samples <- round(sr * input$window)
    
    start <- max(1, pos)
    end <- min(length(wave@left), pos + window_samples)
    segment <- wave@left[start:end]
    
    if (length(segment) > 512) {
      spectro(segment, f = sr, 
              wl = 512, ovlp = 75,
              fastdisp = TRUE, osc = FALSE,
              scale = FALSE, grid = FALSE,
              palette = reverse.heat.colors)
      
      title(main = paste("Canli Spektrogram - Pozisyon:", 
                         round(pos/sr, 2), "saniye"),
            cex.main = 1.5)
    }
  })
  
  # 3. CANLI FREKANS ANALIZI
  output$live_freq <- renderPlotly({
    req(audio_data())
    
    if(is_playing()) invalidateLater(100, session)
    
    wave <- audio_data()
    pos <- current_pos()
    sr <- wave@samp.rate
    window_samples <- round(sr * 0.5)
    
    start <- max(1, pos)
    end <- min(length(wave@left), pos + window_samples)
    segment <- wave@left[start:end]
    
    if (length(segment) > 256) {
      spec <- meanspec(segment, f = sr, plot = FALSE)
      
      plot_ly(x = spec[,1], y = spec[,2], 
              type = "scatter", mode = "lines",
              fill = "tozeroy",
              line = list(color = "#e74c3c", width = 3)) %>%
        layout(
          title = "Canli Frekans Spektrumu",
          xaxis = list(title = "Frekans (kHz)"),
          yaxis = list(title = "Genlik (dB)")
        )
    }
  })
  
  # 4. CANLI ENERJI
  output$live_energy <- renderPlotly({
    req(audio_data())
    
    if(is_playing()) invalidateLater(100, session)
    
    wave <- audio_data()
    pos <- current_pos()
    sr <- wave@samp.rate
    
    history_samples <- round(sr * 3)
    start <- max(1, pos - history_samples)
    end <- pos
    
    segment <- wave@left[start:end]
    
    chunk_size <- round(sr * 0.05)
    n_chunks <- floor(length(segment) / chunk_size)
    
    if (n_chunks > 2) {
      energies <- sapply(1:n_chunks, function(i) {
        idx_start <- (i-1) * chunk_size + 1
        idx_end <- i * chunk_size
        sqrt(mean(segment[idx_start:idx_end]^2))
      })
      
      time <- seq(start/sr, end/sr, length.out = n_chunks)
      
      plot_ly(x = time, y = energies, 
              type = "scatter", mode = "lines+markers",
              line = list(color = "#2ecc71", width = 3),
              marker = list(size = 10, color = "#27ae60")) %>%
        layout(
          title = "Canli Enerji Takibi (Son 3 saniye)",
          xaxis = list(title = "Zaman (s)"),
          yaxis = list(title = "Enerji (RMS)")
        )
    }
  })
  
  # 5. 3D ANIMASYON
  output$live_3d <- renderPlotly({
    req(audio_data())
    
    if(is_playing()) invalidateLater(100, session)
    
    wave <- audio_data()
    pos <- current_pos()
    sr <- wave@samp.rate
    window_samples <- round(sr * input$window)
    
    start <- max(1, pos - window_samples)
    end <- pos
    segment <- wave@left[start:end]
    
    if (length(segment) > 512) {
      spec_result <- spectro(segment, f = sr, plot = FALSE, wl = 256)
      
      nrows <- min(50, nrow(spec_result$amp))
      ncols <- min(100, ncol(spec_result$amp))
      
      plot_ly(z = spec_result$amp[1:nrows, 1:ncols], 
              type = "surface",
              colorscale = "Viridis") %>%
        layout(
          title = "3D Spektrogram",
          scene = list(
            xaxis = list(title = "Zaman"),
            yaxis = list(title = "Frekans"),
            zaxis = list(title = "Genlik"),
            camera = list(eye = list(x = 1.5, y = 1.5, z = 1.5))
          )
        )
    }
  })
  
  # ISTATISTIKLER
  output$stats <- renderText({
    req(audio_data())
    
    if(is_playing()) invalidateLater(100, session)
    
    wave <- audio_data()
    pos <- current_pos()
    sr <- wave@samp.rate
    
    window_samples <- round(sr * 0.5)
    start <- max(1, pos)
    end <- min(length(wave@left), pos + window_samples)
    segment <- wave@left[start:end]
    
    peak <- max(abs(segment))
    rms_val <- sqrt(mean(segment^2))
    zcr_val <- sum(abs(diff(sign(segment)))) / (2 * length(segment))
    
    paste0(
      "Pozisyon: ", round(pos/sr, 2), " / ", round(length(wave@left)/sr, 2), " s\n",
      "Tepe Deger: ", round(peak, 4), "\n",
      "RMS Enerji: ", round(rms_val, 4), "\n",
      "ZCR: ", round(zcr_val, 4), "\n",
      "Durum: ", if(is_playing()) ">> OYNATILIYOR <<" else "|| DURAKLATILDI ||"
    )
  })
}

shinyApp(ui, server)