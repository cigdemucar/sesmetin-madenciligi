import streamlit as st
import numpy as np
import librosa
import matplotlib.pyplot as plt
import time

st.set_page_config(page_title="Canlı Ses Analizi", layout="wide")

st.title("🎧 Canlı Ses Analizi – Sesli + Hareketli")
st.write("Şarkıyı dinle + dalga formunun hareketini izle")

uploaded_file = st.file_uploader(
    "🎵 Ses dosyası yükle (wav / mp3)",
    type=["wav", "mp3"]
)

if uploaded_file:
    # SESİ YÜKLE
    y, sr = librosa.load(uploaded_file, sr=None, mono=True)
    duration = librosa.get_duration(y=y, sr=sr)

    st.success("Ses başarıyla yüklendi")

    # 🎧 SESİ ÇAL
    st.audio(uploaded_file, format="audio/wav")

    # SESSION STATE
    if "playing" not in st.session_state:
        st.session_state.playing = False
    if "t" not in st.session_state:
        st.session_state.t = 0.0
    if "last_pause_time" not in st.session_state:
        st.session_state.last_pause_time = 0.0

    col1, col2 = st.columns(2)

    with col1:
        if st.button("▶️ Play"):
            st.session_state.playing = True
        if st.button("⏸️ Pause"):
            st.session_state.playing = False
            st.session_state.last_pause_time = st.session_state.t

    with col2:
        st.write(f"⏱️ Zaman: {round(st.session_state.t, 2)} / {round(duration, 2)} s")

    window = 1.0  # saniyelik pencere
    placeholder = st.empty()

    # 🎞️ CANLI DALGA FORMU – ZAMANA GÖRE
    if st.session_state.playing and st.session_state.t < duration:
        while st.session_state.playing and st.session_state.t < duration:
            start_sample = int(st.session_state.t * sr)
            end_sample = int((st.session_state.t + window) * sr)

            segment = y[start_sample:end_sample]

            # ZAMAN EKSENİ
            times = np.linspace(
                st.session_state.t,
                st.session_state.t + window,
                len(segment)
            )

            fig, ax = plt.subplots(figsize=(10, 3))
            ax.plot(times, segment, color="#1f77b4")

            # 🔴 ŞU AN ÇALAN AN
            ax.axvline(
                x=st.session_state.t,
                color="red",
                linestyle="--",
                linewidth=2,
                label="Çalınan An"
            )

            ax.set_xlim(st.session_state.t, st.session_state.t + window)
            ax.set_ylim(-1, 1)
            ax.set_xlabel("Zaman (saniye)")
            ax.set_ylabel("Genlik")
            ax.set_title("Canlı Dalga Formu (Zamana Göre)")
            ax.legend()

            placeholder.pyplot(fig)
            plt.close(fig)

            st.session_state.t += 0.1
            time.sleep(0.1)

    # 📸 DURDURULDUĞUNDA BAŞTAN DURDURULDUĞU ANA KADAR TÜM DALGALARI GÖSTER
    elif st.session_state.last_pause_time > 0:
        # Baştan durdurulduğu ana kadar olan TÜM segment
        end_sample = int(st.session_state.last_pause_time * sr)
        full_segment = y[0:end_sample]

        # Tüm zaman ekseni
        times = np.linspace(0, st.session_state.last_pause_time, len(full_segment))

        fig, ax = plt.subplots(figsize=(12, 4))
        ax.plot(times, full_segment, color="#1f77b4", linewidth=0.5)

        # 🔴 DURDURULDUĞU AN
        ax.axvline(
            x=st.session_state.last_pause_time,
            color="red",
            linestyle="--",
            linewidth=2,
            label=f"Duraklatılan An ({round(st.session_state.last_pause_time, 2)}s)"
        )

        ax.set_xlim(0, st.session_state.last_pause_time)
        ax.set_ylim(-1, 1)
        ax.set_xlabel("Zaman (saniye)")
        ax.set_ylabel("Genlik")
        ax.set_title(
            f"⏸️ Duraklatıldı - Baştan {round(st.session_state.last_pause_time, 2)} Saniyeye Kadar Tüm Dalga Formu")
        ax.legend()
        ax.grid(True, alpha=0.3)

        placeholder.pyplot(fig)
        plt.close(fig)