# -*- coding: utf-8 -*-
options(
  encoding = "UTF-8",
  shiny.usecairo = TRUE
)

Sys.setlocale("LC_ALL", "tr_TR.UTF-8")

library(shiny)
library(shinythemes)
library(tuneR)
library(seewave)
library(av)
library(tidyverse)
library(tidytext)
library(stringi)
library(wordcloud2)
library(RColorBrewer)

# ================= UI =================-
ui <- fluidPage(
  theme = shinytheme("flatly"),
  
  tags$head(
    tags$meta(charset = "UTF-8"),
    tags$style(HTML("
      /* ARKA PLAN VIDEO */
      #bg-video {
        position: fixed;
        right: 0;
        bottom: 0;
        min-width: 100%;
        min-height: 100%;
        width: auto;
        height: auto;
        z-index: -1000;
        object-fit: cover;
        opacity: 0.3;
        filter: blur(3px);
      }
      
      /* Icerik overlay */
      .content-overlay {
        position: relative;
        z-index: 1;
        background: rgba(255, 255, 255, 0.92);
        border-radius: 15px;
        padding: 20px;
        margin: 20px;
        box-shadow: 0 8px 32px rgba(0,0,0,0.1);
        backdrop-filter: blur(10px);
      }
      
      /* Baslik stili */
      .main-title {
        background: linear-gradient(
          135deg,
          #1DB954 0%,
          #1ED760 25%,
          #41a363 55%,
          #013220 100%
        );
        color: white;
        padding: 20px;
        border-radius: 10px;
        text-align: center;
        margin-bottom: 20px;
        box-shadow: 0 4px 15px rgba(0,0,0,0.2);
      }
      
      /* Muzik calar */
      #music_player {
        position: fixed;
        bottom: 20px;
        right: 20px;
        z-index: 9999;
        background: linear-gradient(
          135deg,
          #1DB954 0%,
          #1ED760 50%,
          #013220 100%
        );
        padding: 15px;
        border-radius: 15px;
        box-shadow: 0 8px 32px rgba(0,0,0,0.3);
      }
      
      #music_player audio {
        width: 300px;
        height: 40px;
      }
      
      #music_player label {
        color: white;
        font-weight: bold;
        display: block;
        margin-bottom: 5px;
        font-size: 14px;
      }
      
      /* Sidebar stil */
      .well {
        background: rgba(255, 255, 255, 0.95);
        border-radius: 10px;
        box-shadow: 0 4px 15px rgba(0,0,0,0.1);
      }
      
      /* Tab paneller */
      .tab-content {
        background: rgba(255, 255, 255, 0.95);
        border-radius: 10px;
        padding: 20px;
      }
    "))
  ),
  
  # ARKA PLAN VIDEO
  tags$video(
    id = "bg-video",
    autoplay = "autoplay",
    loop = "loop",
    muted = "muted",
    playsinline = "playsinline",
    tags$source(src = "video.mp4", type = "video/mp4"),
    "Tarayiciniz video desteklemiyor."
  ),
  
  # Icerik
  div(class = "content-overlay",
      div(class = "main-title",
          h1(HTML("&#127911; Ses ve Metin Madenciligi Shiny Uygulamasi"))
      ),
      
      sidebarLayout(
        sidebarPanel(
          fileInput("ses", HTML("&#128266; Ses Dosyasi Yukle (m4a / wav)"),
                    accept = c(".m4a", ".wav")),
          fileInput("metin", HTML("&#128196; Metin Dosyasi Yukle (.txt)"),
                    accept = ".txt"),
          hr(),
          helpText(HTML("&#128204; UTF-8 uyumlu metin dosyasi kullaniniz.")),
          hr(),
          checkboxInput("show_video", HTML("&#127916; Arka Plan Videosunu Goster"),
                        value = TRUE)
        ),
        
        mainPanel(
          tabsetPanel(
            tabPanel("Dalga Formu",
                     plotOutput("oscillo", height = "450px")),
            tabPanel("Spektrogram",
                     plotOutput("spec", height = "450px")),
            tabPanel("Enerji",
                     plotOutput("energy", height = "450px")),
            tabPanel(HTML("Kelime Bulutu &#10084;"),
                     wordcloud2Output("wc", height = "650px")),
            tabPanel(HTML("Kelime Frekansi"),
                     plotOutput("freq", height = "500px")),
            tabPanel(HTML("Duygu Analizi"),
                     plotOutput("duygu", height = "450px"))
          )
        )
      )
  ),
  
  # Muzik calar
  div(id = "music_player",
      tags$label(HTML("&#127925; Arka Plan Muzigi")),
      tags$audio(
        src = "1.wav",
        type = "audio/mpeg",
        controls = "controls",
        loop = "loop",
        preload = "auto"
      )
  ),
  
  # Video kontrolu icin JavaScript
  tags$script(HTML("
    $(document).ready(function() {
      $('#show_video').on('change', function() {
        if(this.checked) {
          $('#bg-video').fadeIn();
        } else {
          $('#bg-video').fadeOut();
        }
      });
    });
  "))
)

# ================= SERVER =================
server <- function(input, output, session) {
  
  # SES
  ses <- reactive({
    req(input$ses)
    ext <- tools::file_ext(input$ses$name)
    tmp <- tempfile(fileext = ".wav")
    
    if (ext == "m4a") {
      av_audio_convert(input$ses$datapath, tmp)
      readWave(tmp)
    } else {
      readWave(input$ses$datapath)
    }
  })
  
  output$oscillo <- renderPlot({
    s <- ses()
    oscillo(s, f = s@samp.rate)
    title("Ses Dalga Formu")
  })
  
  output$spec <- renderPlot({
    s <- mono(ses(), "left")
    x <- s@left
    x <- as.numeric(x)
    x <- x[!is.na(x)]
    x <- x[abs(x) > 1e-6]
    
    validate(need(length(x) > 100, "Spektrogram icin yeterli ses verisi yok"))
    
    x <- x / max(abs(x))
    
    spectro(wave = x, f = s@samp.rate, wl = 512, ovlp = 50,
            osc = FALSE, scale = FALSE, grid = FALSE,
            fastdisp = TRUE, palette = reverse.terrain.colors)
    title(main = "Sevmeyi Denemedin Sarkisi - Spektrogram")
  })
  
  output$energy <- renderPlot({
    s <- mono(ses(), "left")
    
    enerji <- env(
      s@left,
      f = s@samp.rate,
      plot = FALSE
    )
    
    fs <- s@samp.rate
    
    zaman <- seq(
      from = 0,
      to = length(enerji) / fs,
      length.out = length(enerji)
    )
    
    plot(
      zaman,
      enerji,
      type = "l",
      col = "darkred",
      main = "Sevmeyi Denemedin ??? Ses Enerjisi",
      xlab = "Zaman (saniye)",
      ylab = "Enerji"
    )
  })
  
  # METIN
  metin <- reactive({
    req(input$metin)
    
    txt <- tryCatch(
      readLines(input$metin$datapath, encoding = "UTF-8", warn = FALSE),
      error = function(e) readLines(input$metin$datapath, encoding = "CP1254", warn = FALSE)
    )
    
    stopwords_tr <- c("ve","ile","bir","bu","da","de","ki","mi","mu","ne","gibi",
                      "ama","fakat","cok","daha","ben","sana","seni","bana","beni",
                      "olan","oldu","olsun","olmak","kald","uyard","zlar","hi","il","of","bi","ya")
    
    tibble(text = txt) %>%
      dplyr::filter(text != "") %>%
      unnest_tokens(word, text) %>%
      mutate(word = stri_trans_tolower(word, locale = "tr")) %>%
      dplyr::filter(str_length(word) > 2,
                    !word %in% stopwords_tr,
                    !str_detect(word, "^[0-9]+$"))
  })
  
  output$wc <- renderWordcloud2({
    freq <- metin() %>%
      count(word, sort = TRUE) %>%
      dplyr::filter(n > 1) %>%
      slice_max(n, n = 100)
    
    validate(need(nrow(freq) > 0, "Yeterli tekrar eden kelime yok"))
    
    wordcloud2(data = freq,
               size = 0.6,
               shape = "heart",
               color = "random-dark",
               backgroundColor = "white")
  })
  
  output$freq <- renderPlot({
    freq <- metin() %>%
      count(word, sort = TRUE) %>%
      dplyr::filter(n > 1) %>%
      slice_max(n, n = 15)
    
    validate(need(nrow(freq) > 0, "Yeterli tekrar eden kelime yok"))
    
    ggplot(freq, aes(reorder(word, n), n)) +
      geom_col(fill = "#2ecc71") +
      coord_flip() +
      theme_minimal(base_size = 13) +
      labs(
        title = enc2utf8("En S??k Ge??en Kelimeler (n > 1)"),
        x = enc2utf8("Kelime"),
        y = enc2utf8("Frekans")
      )
  })
    
  
  output$duygu <- renderPlot({
    pozitif <- c("asik","ask","sev","sevmeyi","sevgi","hayal","umut","mutlu")
    negatif <- c("gittim","edemedim","gecinmedik","lanet","bitiremedim","yalan",
                 "magdur","kaldim","uyardim","degil")
    
    df <- metin() %>%
      mutate(duygu = case_when(
        word %in% pozitif ~ "Pozitif",
        word %in% negatif ~ "Negatif",
        TRUE ~ "Notr"
      )) %>%
      count(duygu)
    
    ggplot(df, aes(duygu, n, fill = duygu)) +
      geom_col(width = 0.6) +
      theme_minimal() +
      scale_fill_manual(values = c("Pozitif" = "#2ecc71",
                                   "Negatif" = "#e74c3c",
                                   "Notr" = "#95a5a6")) +
      labs(title = "Sarki Sozlerinde Duygu Dagilimi",
           x = "Duygu",
           y = "Kelime Sayisi")
  })
}

shinyApp(ui, server)