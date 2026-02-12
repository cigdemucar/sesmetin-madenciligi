library(shiny)
library(tuneR)
library(seewave)
library(ggplot2)
library(plotly)

# ========== CANLI SES ANAL]Z] UI ==========
ui <- fluidPage(
  titlePanel("???? Canl} Ses Analizi - Animasyonlu"),
  
  sidebarLayout(
    sidebarPanel(
      fileInput("audio", "Ses Dosyas} Y|kle", accept = c(".wav", ".m4a")),
      
      sliderInput("speed", "Oynatma H}z}:", 
                  min = 0.1, max = 2, value = 1, step = 0.1),
      
      sliderInput("window", "Pencere Boyutu (saniye):", 
                  min = 0.5, max = 5, value = 2, step = 0.5),
      
      actionButton("play", "?????? Oynat", class = "btn-success"),
      actionButton("pause", "?????? Duraklat", class = "btn-warning"),
      actionButton("stop", "?????? Durdur", class = "btn-danger"),
      
      hr(),
      h4("Canl} ]statistikler:"),
      verbatimTextOutput("stats")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Canl} Dalga Formu", 
                 plotlyOutput("live_wave", height = "400px")),
        
        tabPanel("Canl} Spektrogram", 
                 plotOutput("live_spec", height = "400px")),
        
        tabPanel("Frekans Analizi", 
                 plotlyOutput("live_freq", height = "400px")),
        
        tabPanel("Enerji Gvstergesi",
                 plotlyOutput("live_energy", height = "400px")),
        
        tabPanel("3D Animasyon",
                 plotlyOutput("live_3d", height = "500px"))
      )
    )
  )
)

# ========== CANLI SES ANAL]Z] SERVER ==========
timer <- reactiveTimer(100)

server <- function(input, output, session) {
  
  # Reaktif deperler
  audio_data <- reactiveVal(NULL)
  current_pos <- reactiveVal(0)
  is_playing <- reactiveVal(FALSE)
  
  # Ses dosyas} y|kleme (m4a + wav DESTEKL])
  observeEvent(input$audio, {
    req(input$audio)
    
    ext <- tools::file_ext(input$audio$name)
    tmp_wav <- tempfile(fileext = ".wav")
    
    if (ext == "m4a") {
      av::av_audio_convert(
        input$audio$datapath,
        tmp_wav,
        format = "wav"
      )
      wave <- readWave(tmp_wav)
    } else {
      wave <- readWave(input$audio$datapath)
    }
    
    audio_data(wave)
    current_pos(0)
    is_playing(FALSE)
  })
  
  
  # Oynatma kontrol|
  observeEvent(input$play, {
    is_playing(TRUE)
  })
  
  observeEvent(input$pause, {
    is_playing(FALSE)
  })
  
  observeEvent(input$stop, {
    is_playing(FALSE)
    current_pos(0)
  })
  
  # ??? CANLI G\NCELLEME - Her 100ms'de bir
  observe({
    timer()
    
    if (is_playing() && !is.null(audio_data())) {
      wave <- audio_data()
      sr <- wave@samp.rate
      
      step <- round(sr * 0.1 * input$speed)
      new_pos <- current_pos() + step
      
      if (new_pos >= length(wave@left)) {
        new_pos <- 1
      }
      
      current_pos(new_pos)
    }
  })
  
  
  # 1?????? CANLI DALGA FORMU
  output$live_wave <- renderPlotly({
    timer()
    req(audio_data())
    
    wave <- audio_data()
    pos <- current_pos()
    sr <- wave@samp.rate
    window_samples <- round(sr * input$window)
    
    start <- max(1, pos)
    end <- min(length(wave@left), pos + window_samples)
    
    # Yeterli veri kontrol|
    if(end - start < 10) {
      plot_ly(type = "scatter") %>%
        layout(
          title = "Canl} Dalga Formu (Veri bekleniyor...)",
          xaxis = list(title = "Zaman (s)"),
          yaxis = list(title = "Genlik", range = c(-1, 1))
        )
    } else {
      segment <- wave@left[start:end]
      time <- (start:end) / sr
      
      plot_ly(x = time, y = segment, type = "scatter", mode = "lines",
              line = list(color = "#3498db", width = 2)) %>%
        layout(
          title = "Canl} Dalga Formu",
          xaxis = list(title = "Zaman (s)"),
          yaxis = list(title = "Genlik", range = c(-1, 1)),
          shapes = list(
            list(type = "line",
                 x0 = pos/sr, x1 = pos/sr,
                 y0 = -1, y1 = 1,
                 line = list(color = "red", width = 3, dash = "dash"))
          )
        )
    }
  })
  
  # 2?????? CANLI SPEKTROGRAM
  output$live_spec <- renderPlot({
    timer()
    req(audio_data())
    
    wave <- audio_data()
    pos <- current_pos()
    sr <- wave@samp.rate
    window_samples <- round(sr * input$window)
    
    start <- max(1, pos)
    end <- min(length(wave@left), pos + window_samples)
    
    segment <- wave@left[start:end]
    
    if(length(segment) > 512) {
      tryCatch({
        spectro(segment, f = sr, 
                wl = 512, 
                ovlp = 75,
                fastdisp = TRUE,
                osc = FALSE,
                scale = FALSE,
                grid = FALSE,
                palette = reverse.heat.colors)
        
        title(main = paste("Pozisyon:", round(pos/sr, 2), "saniye"))
      }, error = function(e) {
        plot.new()
        text(0.5, 0.5, "Spektrogram hesaplan}yor...", cex = 1.5)
      })
    } else {
      plot.new()
      text(0.5, 0.5, "Yeterli veri bekleniyor...", cex = 1.5)
    }
  })
  
  # 3?????? CANLI FREKANS ANAL]Z]
  output$live_freq <- renderPlotly({
    timer()
    req(audio_data())
    
    wave <- audio_data()
    pos <- current_pos()
    sr <- wave@samp.rate
    window_samples <- round(sr * 0.5)  # 500ms pencere
    
    start <- max(1, pos)
    end <- min(length(wave@left), pos + window_samples)
    
    segment <- wave@left[start:end]
    
    if(length(segment) > 256) {
      tryCatch({
        spec <- meanspec(segment, f = sr, plot = FALSE)
        
        # Spec'in gegerli oldupundan emin ol
        if(is.matrix(spec) && nrow(spec) > 0) {
          plot_ly(x = spec[,1], y = spec[,2], 
                  type = "scatter", mode = "lines",
                  fill = "tozeroy",
                  line = list(color = "#e74c3c", width = 2)) %>%
            layout(
              title = "Canl} Frekans Spektrumu",
              xaxis = list(title = "Frekans (kHz)"),
              yaxis = list(title = "Genlik (dB)")
            )
        } else {
          plot_ly(type = "scatter") %>%
            layout(
              title = "Canl} Frekans Spektrumu (Hesaplan}yor...)",
              xaxis = list(title = "Frekans (kHz)"),
              yaxis = list(title = "Genlik (dB)")
            )
        }
      }, error = function(e) {
        plot_ly(type = "scatter") %>%
          layout(
            title = "Canl} Frekans Spektrumu (Hata)",
            xaxis = list(title = "Frekans (kHz)"),
            yaxis = list(title = "Genlik (dB)")
          )
      })
    } else {
      plot_ly(type = "scatter") %>%
        layout(
          title = "Canl} Frekans Spektrumu (Veri bekleniyor...)",
          xaxis = list(title = "Frekans (kHz)"),
          yaxis = list(title = "Genlik (dB)")
        )
    }
  })
  
  # 4?????? CANLI ENERJ] GVSTERGES]
  output$live_energy <- renderPlotly({
    timer()
    req(audio_data())
    
    wave <- audio_data()
    pos <- current_pos()
    sr <- wave@samp.rate
    
    # Son 2 saniyenin enerjisi
    history_samples <- round(sr * 2)
    start <- max(1, pos - history_samples)
    end <- min(length(wave@left), pos)
    
    segment <- wave@left[start:end]
    
    # Enerji hesaplama (RMS)
    chunk_size <- round(sr * 0.1)  # 100ms pargalar
    n_chunks <- floor(length(segment) / chunk_size)
    
    # Eper yeterli veri yoksa bo~ grafik dvnd|r
    if(n_chunks < 1 || length(segment) < chunk_size) {
      plot_ly(type = "scatter") %>%
        layout(
          title = "Canl} Enerji Takibi (Veri bekleniyor...)",
          xaxis = list(title = "Zaman (s)"),
          yaxis = list(title = "Enerji (RMS)")
        )
    } else {
      tryCatch({
        energies <- sapply(1:n_chunks, function(i) {
          chunk_start <- (i-1) * chunk_size + 1
          chunk_end <- i * chunk_size
          sqrt(mean(segment[chunk_start:chunk_end]^2))
        })
        
        # Zaman vektvr|n| energies ile ayn} boyutta olu~tur
        time_start <- start / sr
        time_end <- end / sr
        time <- seq(time_start, time_end, length.out = n_chunks)
        
        # Vektvr boyutlar}n} kontrol et
        if(length(time) == length(energies) && length(time) > 0) {
          plot_ly(x = time, y = energies, 
                  type = "scatter", mode = "lines+markers",
                  line = list(color = "#2ecc71", width = 3),
                  marker = list(size = 8)) %>%
            layout(
              title = "Canl} Enerji Takibi",
              xaxis = list(title = "Zaman (s)"),
              yaxis = list(title = "Enerji (RMS)")
            )
        } else {
          plot_ly(type = "scatter") %>%
            layout(
              title = "Canl} Enerji Takibi (Veri uyumsuzlupu)",
              xaxis = list(title = "Zaman (s)"),
              yaxis = list(title = "Enerji (RMS)")
            )
        }
      }, error = function(e) {
        plot_ly(type = "scatter") %>%
          layout(
            title = "Canl} Enerji Takibi (Hata)",
            xaxis = list(title = "Zaman (s)"),
            yaxis = list(title = "Enerji (RMS)")
          )
      })
    }
  })
  
  # 5?????? 3D CANLI AN]MASYON
  output$live_3d <- renderPlotly({
    timer()
    req(audio_data())
    
    wave <- audio_data()
    pos <- current_pos()
    sr <- wave@samp.rate
    window_samples <- round(sr * input$window)
    
    start <- max(1, pos - window_samples)
    end <- min(length(wave@left), pos)
    
    segment <- wave@left[start:end]
    
    if(length(segment) > 512) {
      tryCatch({
        # K}sa-zamanl} spektrogram
        spec_result <- spectro(segment, f = sr, plot = FALSE, wl = 256)
        
        # Spec_result'}n gegerlilipini kontrol et
        if(!is.null(spec_result$amp) && nrow(spec_result$amp) > 50 && ncol(spec_result$amp) > 100) {
          plot_ly(z = ~spec_result$amp[1:50, 1:100], 
                  type = "surface",
                  colorscale = "Viridis") %>%
            layout(
              title = "3D Spektrogram",
              scene = list(
                xaxis = list(title = "Zaman"),
                yaxis = list(title = "Frekans"),
                zaxis = list(title = "Genlik"),
                camera = list(
                  eye = list(x = 1.5, y = 1.5, z = 1.5)
                )
              )
            )
        } else {
          # Daha k|g|k boyutlarla gal}~
          max_row <- min(50, nrow(spec_result$amp))
          max_col <- min(100, ncol(spec_result$amp))
          
          if(max_row > 0 && max_col > 0) {
            plot_ly(z = ~spec_result$amp[1:max_row, 1:max_col], 
                    type = "surface",
                    colorscale = "Viridis") %>%
              layout(
                title = "3D Spektrogram",
                scene = list(
                  xaxis = list(title = "Zaman"),
                  yaxis = list(title = "Frekans"),
                  zaxis = list(title = "Genlik"),
                  camera = list(
                    eye = list(x = 1.5, y = 1.5, z = 1.5)
                  )
                )
              )
          } else {
            plot_ly(type = "surface") %>%
              layout(title = "3D Spektrogram (Veri yetersiz)")
          }
        }
      }, error = function(e) {
        plot_ly(type = "surface") %>%
          layout(title = "3D Spektrogram (Hesaplan}yor...)")
      })
    } else {
      plot_ly(type = "surface") %>%
        layout(title = "3D Spektrogram (Veri bekleniyor...)")
    }
  })
  
  # ???? CANLI ]STAT]ST]KLER
  output$stats <- renderText({
    req(audio_data())
    
    wave <- audio_data()
    pos <- current_pos()
    sr <- wave@samp.rate
    
    window_samples <- round(sr * 0.5)
    start <- max(1, pos)
    end <- min(length(wave@left), pos + window_samples)
    segment <- wave@left[start:end]
    
    # ]statistikler (g|venli hesaplama)
    if(length(segment) > 0) {
      peak <- max(abs(segment))
      rms_val <- sqrt(mean(segment^2))
      zcr_val <- sum(abs(diff(sign(segment)))) / (2 * length(segment))
    } else {
      peak <- 0
      rms_val <- 0
      zcr_val <- 0
    }
    
    paste(
      "Pozisyon:", round(pos/sr, 2), "/ ", round(length(wave@left)/sr, 2), "s\n",
      "Tepe Deper:", round(peak, 3), "\n",
      "RMS Enerji:", round(rms_val, 3), "\n",
      "ZCR:", round(zcr_val, 3), "\n",
      "Durum:", if(is_playing()) "?????? OYNATILIYOR" else "?????? DURAKLATILDI"
    )
  })
}

shinyApp(ui, server)