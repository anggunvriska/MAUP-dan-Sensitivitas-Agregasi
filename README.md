
# MAUP dan Sensitivitas Agregasi Wilayah Kota Chicago

## Deskripsi Project

Penelitian ini membahas bagaimana perubahan skala dan pengelompokan wilayah dapat memengaruhi hubungan antara kemiskinan dan kejahatan properti di Kota Chicago melalui pendekatan Modifiable Areal Unit Problem (MAUP).

Analisis dilakukan dengan membandingkan beberapa konfigurasi wilayah untuk melihat perubahan korelasi, pola spasial, dan klasifikasi wilayah. Hasil penelitian kemudian disajikan melalui dashboard interaktif agar lebih mudah dipahami dan dieksplorasi.

## Tujuan Penelitian

- Mengidentifikasi pola spasial kemiskinan dan kejahatan properti di Kota Chicago.
- Menganalisis pengaruh perubahan skala dan konfigurasi wilayah melalui Scale Effect dan Zoning Effect.
- Mengetahui sensitivitas hasil analisis terhadap penggunaan bobot spasial yang berbeda.
- Mengidentifikasi perubahan kategori dan variasi wilayah akibat agregasi.
- Menyajikan hasil analisis melalui dashboard interaktif berbasis R Shiny.

## Data Penelitian

Data yang digunakan bersumber dari GeoDa Center dengan 77 Community Areas di Kota Chicago sebagai unit analisis dasar. Penelitian menggunakan indikator tahun 2014 yang dilengkapi dengan data spasial berupa shapefile.

Sumber data dapat diakses melalui:

[GeoDa Center – Chicago Health and Socio-Economics](https://geodacenter.github.io/data-and-lab/comarea_vars/)

### Variabel Penelitian

| Variabel | Keterangan |
|---|---|
| Pov185P | Persentase penduduk dengan pendapatan di bawah 185% ambang kemiskinan. |
| PropCrRt | Rasio jumlah kejahatan properti terhadap jumlah penduduk. |

### Konfigurasi Wilayah

Analisis dilakukan menggunakan empat konfigurasi wilayah:

- 77 Community Areas sebagai unit analisis mikro.
- 9 Chicago Sides sebagai unit analisis makro.
- 9 zona alternatif Random Region Growing.
- 9 zona alternatif SKATER.

## Metode Analisis

- Statistika Deskriptif
- Global Moran's I
- Local Indicators of Spatial Association (LISA)
- Korelasi Pearson dan Spearman
- Scale Effect
- Zoning Effect 1 – Random Region Growing
- Zoning Effect 2 – SKATER
- Sensitivitas Bobot Spasial (Queen, Rook, dan kNN4)
- Analisis Perubahan Kategori
- Analisis Variasi dan Eta Squared

## Hasil Utama

Hasil penelitian menunjukkan bahwa penggunaan unit agregasi yang berbeda dapat menghasilkan arah dan kekuatan korelasi, pola autokorelasi spasial, serta klasifikasi wilayah yang berbeda.

Korelasi Pearson antara kemiskinan dan kejahatan properti yang awalnya positif pada tingkat Community Areas berubah menjadi negatif setelah diagregasi ke Chicago Sides. Selain itu, pada konfigurasi SKATER, sebanyak 70,13% Community Areas mengalami perubahan kategori kejahatan properti dibandingkan dengan Chicago Sides.

Hal ini menunjukkan adanya MAUP dan pentingnya mempertimbangkan pemilihan unit analisis dalam menginterpretasikan karakteristik suatu wilayah.

## Dashboard Interaktif

Dashboard dikembangkan menggunakan R Shiny untuk memudahkan pengguna dalam memahami dan mengeksplorasi hasil penelitian melalui peta, grafik, tabel, serta interpretasi hasil analisis.

Dashboard terdiri atas lima menu utama:

- **Overview:** Gambaran umum penelitian, temuan utama, implikasi, rekomendasi, dan keterbatasan penelitian.
- **Analisis Spasial:** Pemetaan wilayah dan analisis LISA.
- **Analisis MAUP:** Perbandingan Scale Effect dan Zoning Effect.
- **Sensitivitas Agregasi:** Analisis sensitivitas bobot spasial dan variasi wilayah.
- **Data:** Informasi sumber data, variabel, statistik deskriptif, dan data penelitian.

[Akses Dashboard MAUP dan Sensitivitas Agregasi](https://anggunvriska-maup-dan-sensitivitas-agregasi.share.connect.posit.cloud/)

## Dokumentasi Analisis (RPubs)

Tahapan pengolahan data dan analisis statistik spasial didokumentasikan menggunakan RMarkdown dan dipublikasikan melalui RPubs.

Dokumentasi ini melengkapi dashboard dengan menyajikan proses analisis secara lebih terstruktur, mulai dari pengolahan data, pembentukan unit agregasi, pengujian statistik, hingga perbandingan hasil antar-konfigurasi wilayah.

[Akses Dokumentasi Analisis melalui RPubs](https://rpubs.com/Rvitadwi06/spasial)

## Struktur Repository

Repository ini memuat data, kode analisis, dashboard, dan dokumen pendukung penelitian.

| File atau Folder | Keterangan |
|---|---|
| app.R | Kode pengembangan dashboard R Shiny. |
| Syntax R | Kode analisis statistik dan spasial. |
| RMarkdown | Dokumentasi tahapan dan hasil analisis. |
| Data/ | Dataset dan shapefile Chicago Community Areas. |
| Laporan | Dokumen hasil penelitian. |
| README.md | Informasi umum dan panduan project. |

## Cara Menjalankan Dashboard

1. Unduh atau clone repository ini.
2. Buka folder project melalui RStudio.
3. Pastikan seluruh package yang dibutuhkan telah terinstal.
4. Pastikan dataset dan shapefile tersedia sesuai lokasi yang tercantum dalam syntax.
5. Buka file app.R dan klik Run App.

Dashboard dan dokumentasi analisis juga dapat diakses secara langsung melalui link yang telah disediakan tanpa perlu menginstal RStudio.

## Anggota Kelompok

1. Rovita Dwi Pratiwi
2. Nurul Syfa Mauludina
3. Anggun Vriska Damayanti
4. Griselda Haifa Berwyn Pasya
