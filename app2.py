import streamlit as st
import numpy as np
import librosa
import librosa.display
import matplotlib.pyplot as plt
import soundfile as sf
import tempfile
import os
from pydub import AudioSegment

st.set_page_config(page_title="Canlı Ses Analizi", layout="wide")

st.title("🎧 Canlı Ses Analizi – Python")
st.write("Dalga Formu • Spektrogram • Enerji • Frekans")

# ===============================
# SES DOSYASI YÜKLEME
# ===============================
uploaded_file = st.file_uploader(
    "🔊 Ses dosyası yükle (wav / mp3 / m4a)",
    type=["wav", "mp3", "m4a"]
)

if uploaded_file is not None:

    # Geçici klasör
    with tempfile.TemporaryDirectory() as tmpdir:
        file_path = os.path.join(tmpdir, uploaded_file.name)

        # Dosyayı kaydet
        with open(file_path, "wb") as f:
            f.write(uploaded_file.read())

        # M4A / MP3 ise WAV'a çevir
        if file_path.lower().endswith((".m4a", ".mp3")):
            audio = AudioSegment.from_file(file_path)
            wav_path = os.path.join(tmpdir, "converted.wav")
            audio.export(wav_path, format="wav")
            y, sr = librosa.load(wav_path, sr=None, mono=True)
        else:
            y, sr = librosa.load(file_path, sr=None, mono=True)

    st.success("Ses başarıyla yüklendi ✅")

    # ===============================
    # DALGA FORMU
    # ===============================
    st.subheader("📈 Dalga Formu")
    fig1, ax1 = plt.subplots(figsize=(10, 3))
    librosa.display.waveshow(y, sr=sr, ax=ax1)
    ax1.set_xlabel("Zaman (sn)")
    ax1.set_ylabel("Genlik")
    st.pyplot(fig1)

    # ===============================
    # SPEKTROGRAM
    # ===============================
    st.subheader("🎼 Spektrogram")
    D = librosa.amplitude_to_db(np.abs(librosa.stft(y)), ref=np.max)

    fig2, ax2 = plt.subplots(figsize=(10, 4))
    img = librosa.display.specshow(
        D,
        sr=sr,
        x_axis="time",
        y_axis="hz",
        cmap="magma",
        ax=ax2
    )
    fig2.colorbar(img, ax=ax2, format="%+2.f dB")
    st.pyplot(fig2)

    # ===============================
    # ENERJİ (RMS)
    # ===============================
    st.subheader("⚡ Enerji (RMS)")
    rms = librosa.feature.rms(y=y)[0]
    times = librosa.frames_to_time(range(len(rms)), sr=sr)

    fig3, ax3 = plt.subplots(figsize=(10, 3))
    ax3.plot(times, rms, color="red")
    ax3.set_xlabel("Zaman (sn)")
    ax3.set_ylabel("Enerji")
    st.pyplot(fig3)

    # ===============================
  