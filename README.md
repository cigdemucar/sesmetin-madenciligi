# 🎧 Ses ve Metin Madenciliği Projesi

Bu proje, R ve Python kullanılarak geliştirilmiş kapsamlı bir ses ve metin madenciliği çalışmasıdır.  
Projede hem ses sinyali analizi hem de metin verisi üzerinde doğal dil işleme teknikleri uygulanmıştır.

---

## 🚀 Proje İçeriği

### 🔊 Ses Analizi (R & Python)
- Ses dosyası yükleme ve dönüştürme
- Dalga formu (Waveform) görselleştirme
- Spektrogram oluşturma
- Enerji ve frekans analizi
- Canlı ses analizi (Streamlit uygulaması)

### 📝 Metin Madenciliği (R)
- Metin temizleme ve ön işleme
- Kelime frekans analizi
- N-gram (Bigram & Trigram) analizi
- Duygu (Sentiment) analizi
- Görselleştirme çalışmaları

---

## 🛠 Kullanılan Teknolojiler

**R Paketleri:**
- tuneR
- seewave
- tidytext
- tm
- ggplot2

**Python Kütüphaneleri:**
- streamlit
- librosa
- numpy
- matplotlib

---

## 📂 Proje Yapısı

- `app.py` → Streamlit canlı ses analiz uygulaması  
- `app.R` → R tabanlı analiz scripti  
- `canli-ses-analizi.R` → Ses işleme kodları  
- `ses-madenciliği-kodlari.R` → Metin madenciliği analizleri  
- `SES_MADENCİLİĞİ_RAPOR.pdf` → Proje raporu  

---

## ▶️ Uygulamayı Çalıştırma (Python)

```bash
pip install -r requirements.txt
streamlit run app.py
