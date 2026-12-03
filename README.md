
# MAUP dan Sensitivitas Agregasi Spasial

## Deskripsi Project

Project ini menganalisis sensitivitas hubungan antara kemiskinan dan kejahatan properti terhadap perubahan unit agregasi wilayah di Kota Chicago menggunakan pendekatan Modifiable Areal Unit Problem (MAUP).

Analisis dilakukan dengan membandingkan skala wilayah dan konfigurasi pengelompokan yang berbeda untuk mengetahui pengaruh agregasi terhadap korelasi, autokorelasi spasial, dan klasifikasi wilayah.

## Tujuan Penelitian

- Mengidentifikasi pola spasial kemiskinan dan kejahatan properti.
- Menganalisis pengaruh Scale Effect dan Zoning Effect.
- Mengevaluasi sensitivitas hasil terhadap matriks bobot spasial.
- Mengidentifikasi perubahan kategori wilayah akibat agregasi.
- Menyajikan hasil melalui dashboard interaktif berbasis R Shiny.

## Data Penelitian

Penelitian menggunakan data Chicago ACS 2014 dengan 77 Community Areas sebagai unit analisis dasar.

Variabel penelitian:
- Pov185P: Persentase penduduk dengan pendapatan di bawah 185% ambang kemiskinan.
- PropCrRt: Proporsi kejahatan properti.

Konfigurasi wilayah:
- 77 Community Areas (Mikro).
- 9 Chicago Sides (Makro).
- 9 Zona Random Region Growing.
- 9 Zona SKATER.

## Metode Analisis

- Statistika Deskriptif
- Global Moran's I
- Local Indicators of Spatial Association (LISA)
- Korelasi Pearson dan Spearman
- Scale Effect
- Zoning Effect 1: Random Region Growing
- Zoning Effect 2: SKATER
- Sensitivitas Bobot Spasial (Queen, Rook, dan kNN4)
- Analisis Perubahan Kategori
- Analisis Variasi dan Eta Squared

## Hasil Utama

Hasil penelitian menunjukkan bahwa perubahan skala dan konfigurasi wilayah memengaruhi nilai korelasi, autokorelasi spasial, serta klasifikasi kemiskinan dan kejahatan properti.

Temuan tersebut menunjukkan adanya MAUP sehingga pemilihan unit agregasi perlu diperhatikan dalam analisis dan interpretasi data spasial.

## Dashboard Interaktif

Dashboard dikembangkan menggunakan R Shiny untuk menyajikan hasil analisis melalui peta, grafik, dan tabel interaktif.

[Akses Dashboard MAUP dan Sensitivitas Agregasi](https://anggunvriska-maup-dan-sensitivitas-agregasi.share.connect.posit.cloud/)

## Struktur Repository

- app.R : Syntax dashboard R Shiny.
- Syntax analisis R : Tahapan analisis statistik spasial.
- Dataset : Data penelitian Chicago ACS 2014.
- Shapefile : Data spasial Chicago Community Areas.
- Laporan : Laporan akhir penelitian.

## Software dan Package

- R dan RStudio
- Shiny
- bslib
- sf
- spdep
- dplyr
- ggplot2
- plotly
- leaflet
- DT
- readxl

## Anggota Kelompok

Rovita Dwi Pratiwi, Nurul Syfa Mauludina, Anggun Vriska Damayanti, Griselda Haifa Berwyn Pasya

## Kesimpulan

Hasil analisis spasial bersifat sensitif terhadap pemilihan skala, konfigurasi wilayah, dan matriks bobot spasial. Oleh karena itu, interpretasi hasil perlu mempertimbangkan MAUP.
