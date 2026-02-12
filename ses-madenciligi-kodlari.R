# =========================
# GEREKLÝ PAKETLER
# =========================
library(tuneR)
library(seewave)
library(av)
library(tidyverse)
library(tidytext)
library(stringi)
library(wordcloud)
library(RColorBrewer)
library(igraph)
library(ggraph)

options(encoding = "UTF-8")
Sys.setlocale("LC_ALL", "Turkish")

# =========================
# SES ANALÝZÝ
# =========================

# M4A -> WAV dönüþtürme
m4a_path <- file.choose()

# Ayný klasöre wav olarak kaydet
wav_path <- "converted.wav"

av_audio_convert(m4a_path, wav_path)

# WAV oku
ses <- readWave(wav_path)


# Dalga formu
oscillo(ses, f = ses@samp.rate)
title("Sevmeyi Denemedin – Dalga Formu")

# =========================
# SPEKTROGRAM
# =========================
ses_mono <- mono(ses, which = "left")
x <- ses_mono@left
fs <- ses_mono@samp.rate

spectro(
  x,
  f = fs,
  wl = 1024,
  ovlp = 75,
  osc = FALSE,
  scale = FALSE,
  grid = FALSE,
  fastdisp = TRUE,
  palette = reverse.terrain.colors
)

title("Sevmeyi Denemedin – Spektrogram")

# =========================
# ENERJÝ
# =========================
enerji <- env(ses_mono@left, f = fs, plot = FALSE)

zaman <- seq(
  from = 0,
  to   = length(enerji) / fs,
  length.out = length(enerji)
)

plot(
  zaman,
  enerji,
  type = "l",
  col = "darkred",
  main = "Ses Enerjisi",
  xlab = "Zaman (sn)",
  ylab = "Enerji"
)


