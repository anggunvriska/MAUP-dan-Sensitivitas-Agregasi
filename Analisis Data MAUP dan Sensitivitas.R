# ============================================================
# ANALISIS SPASIAL CHICAGO: SCALE EFFECT DAN ZONING EFFECT
# Data: Chicago ACS 2014
# Unit mikro : 77 Community Areas
# Unit makro : 9 Chicago Sides
# ============================================================


# ============================================================
# 1. MEMANGGIL PACKAGE
# ============================================================

library(readxl)
library(dplyr)
library(ggplot2)
library(sf)
library(spdep)


# ============================================================
# 2. INPUT DATA
# ============================================================

# Input data Excel
chicago_data <- read_excel("Chicago_ACS2014 (1).xlsx")

# Membaca shapefile
peta_chicago <- st_read("ComArea_ACS14_f.shp")

# Memeriksa struktur data
str(chicago_data)
head(chicago_data)
print(peta_chicago)

# Memeriksa jumlah data dan duplikasi ID
nrow(chicago_data)
nrow(peta_chicago)
sum(duplicated(chicago_data$ComAreaID))
sum(duplicated(peta_chicago$ComAreaID))


# ============================================================
# 3. STATISTIKA DESKRIPTIF
# ============================================================

# Statistik deskriptif variabel Pov185P
deskriptif_pov <- chicago_data %>%
  summarise(
    Jumlah_Area = sum(!is.na(Pov185P)),
    Rata_rata = mean(Pov185P, na.rm = TRUE),
    Median = median(Pov185P, na.rm = TRUE),
    Std_Dev = sd(Pov185P, na.rm = TRUE),
    Min_Val = min(Pov185P, na.rm = TRUE),
    Max_Val = max(Pov185P, na.rm = TRUE),
    Q1 = quantile(Pov185P, 0.25, na.rm = TRUE),
    Q3 = quantile(Pov185P, 0.75, na.rm = TRUE),
    IQR = IQR(Pov185P, na.rm = TRUE)
  )

print(deskriptif_pov)

# Statistik deskriptif variabel PropCrRt
deskriptif_crime <- chicago_data %>%
  summarise(
    Jumlah_Area = sum(!is.na(PropCrRt)),
    Rata_rata = mean(PropCrRt, na.rm = TRUE),
    Median = median(PropCrRt, na.rm = TRUE),
    Std_Dev = sd(PropCrRt, na.rm = TRUE),
    Min_Val = min(PropCrRt, na.rm = TRUE),
    Max_Val = max(PropCrRt, na.rm = TRUE),
    Q1 = quantile(PropCrRt, 0.25, na.rm = TRUE),
    Q3 = quantile(PropCrRt, 0.75, na.rm = TRUE),
    IQR = IQR(PropCrRt, na.rm = TRUE)
  )

print(deskriptif_crime)


# ============================================================
# 4. EKSPLORASI DISTRIBUSI DATA
# ============================================================

# Histogram distribusi Pov185P
ggplot(chicago_data, aes(x = Pov185P)) +
  geom_histogram(bins = 10, fill = "steelblue", color = "white") +
  labs(
    title = "Distribusi Persentase Kemiskinan (Pov185P)",
    x = "Persentase Kemiskinan",
    y = "Frekuensi Community Areas"
  ) +
  theme_minimal()

# Histogram distribusi PropCrRt
ggplot(chicago_data, aes(x = PropCrRt)) +
  geom_histogram(bins = 10, fill = "purple", color = "white") +
  labs(
    title = "Distribusi Proporsi Kejahatan Properti (PropCrRt)",
    x = "Proporsi Kejahatan Properti",
    y = "Frekuensi Community Areas"
  ) +
  theme_minimal()


# ============================================================
# 5. MENGGABUNGKAN DATA EXCEL DAN SHAPEFILE
# ============================================================

# Memastikan ID tidak duplikat
stopifnot(!anyDuplicated(chicago_data$ComAreaID))
stopifnot(!anyDuplicated(peta_chicago$ComAreaID))

# Memeriksa kesesuaian ID kedua data
id_excel <- chicago_data %>% distinct(ComAreaID)
id_peta <- peta_chicago %>%
  st_drop_geometry() %>%
  distinct(ComAreaID)

anti_join(id_excel, id_peta, by = "ComAreaID")
anti_join(id_peta, id_excel, by = "ComAreaID")

# Menggabungkan data Excel dengan peta spasial
# Variabel Pov185P dan PropCrRt diambil dari data Excel
peta_merged <- peta_chicago %>%
  select(-any_of(c("Pov185P", "PropCrRt"))) %>%
  left_join(
    chicago_data %>%
      select(ComAreaID, community, Pov185P, PropCrRt),
    by = "ComAreaID",
    suffix = c("_peta", "_excel")
  )

# Memeriksa hasil penggabungan
nrow(peta_merged)
sum(is.na(peta_merged$Pov185P))
sum(is.na(peta_merged$PropCrRt))
str(peta_merged)

# Memvalidasi kesesuaian variabel rasio dengan data sumber

cek_rasio <- peta_merged %>%
  st_drop_geometry() %>%
  summarise(
    Selisih_Pov = max(
      abs(Pov185P - (Pov185 / PPop14 * 100)),
      na.rm = TRUE
    ),
    
    Selisih_Crime = max(
      abs(PropCrRt - (Property_C / Pop2014)),
      na.rm = TRUE
    )
  )

print(cek_rasio)

# Memastikan data lengkap sebanyak 77 wilayah
stopifnot(nrow(peta_merged) == 77)
stopifnot(!anyNA(peta_merged$Pov185P))
stopifnot(!anyNA(peta_merged$PropCrRt))


# ============================================================
# 6. PETA CHOROPLETH SKALA MIKRO
# ============================================================

# Peta sebaran kemiskinan
ggplot(peta_merged) +
  geom_sf(aes(fill = Pov185P), color = "white", linewidth = 0.2) +
  scale_fill_viridis_c(option = "plasma", name = "Pov185P") +
  theme_minimal() +
  labs(
    title = "Peta Sebaran Kemiskinan",
    subtitle = "77 Chicago Community Areas",
    x = "", y = ""
  )

# Peta sebaran kejahatan properti
ggplot(peta_merged) +
  geom_sf(aes(fill = PropCrRt), color = "white", linewidth = 0.2) +
  scale_fill_viridis_c(option = "plasma", name = "PropCrRt") +
  theme_minimal() +
  labs(
    title = "Peta Sebaran Kejahatan Properti",
    subtitle = "77 Chicago Community Areas",
    x = "", y = ""
  )


# ============================================================
# 7. MATRIKS BOBOT SPASIAL MIKRO: QUEEN CONTIGUITY
# ============================================================

tetangga <- poly2nb(peta_merged, queen = TRUE)

# Memeriksa struktur ketetanggaan
summary(tetangga)
which(card(tetangga) == 0)

# Matriks bobot spasial terstandardisasi baris
bobot_spasial <- nb2listw(tetangga, style = "W")


# ============================================================
# 8. GLOBAL MORAN'S I SKALA MIKRO
# ============================================================

# Global Moran's I kemiskinan
moran_pov <- moran.test(
  peta_merged$Pov185P,
  bobot_spasial
)
print(moran_pov)

# Global Moran's I kejahatan properti
moran_crime <- moran.test(
  peta_merged$PropCrRt,
  bobot_spasial
)
print(moran_crime)


# ============================================================
# 9. LOCAL MORAN'S I (LISA) SKALA MIKRO
# ============================================================

# Fungsi klasifikasi kuadran LISA
# Fungsi klasifikasi kuadran LISA
kuadran_lisa <- function(x, lw, alpha = 0.05) {
  
  hasil_lisa <- localmoran(x, lw)
  
  kolom_p <- grep("^Pr\\(", colnames(hasil_lisa))
  p_value <- hasil_lisa[, kolom_p[1]]
  
  # Koreksi pengujian berganda menggunakan Benjamini-Hochberg
  p_value_adj <- p.adjust(
    p_value,
    method = "BH"
  )
  
  z <- as.numeric(scale(x))
  lag_z <- as.numeric(lag.listw(lw, z))
  
  kategori <- rep("Tidak Signifikan", length(x))
  
  kategori[z > 0 & lag_z > 0 & p_value_adj < alpha] <- "High-High"
  kategori[z < 0 & lag_z < 0 & p_value_adj < alpha] <- "Low-Low"
  kategori[z > 0 & lag_z < 0 & p_value_adj < alpha] <- "High-Low"
  kategori[z < 0 & lag_z > 0 & p_value_adj < alpha] <- "Low-High"
  
  list(
    hasil = hasil_lisa,
    p_value = p_value,
    p_value_adj = p_value_adj,
    kategori = kategori
  )
}
# LISA kemiskinan
lisa_pov <- kuadran_lisa(
  peta_merged$Pov185P,
  bobot_spasial
)


# KLASIFIKASI LISA KEMISKINAN
# Menggunakan P-value mentah (tanpa koreksi BH)

z_pov <- as.numeric(scale(peta_merged$Pov185P))

lag_z_pov <- as.numeric(
  lag.listw(bobot_spasial, z_pov)
)

peta_merged$kuadran_pov_raw <- "Tidak Signifikan"

peta_merged$kuadran_pov_raw[
  z_pov > 0 & lag_z_pov > 0 &
    lisa_pov$p_value < 0.05
] <- "High-High"

peta_merged$kuadran_pov_raw[
  z_pov < 0 & lag_z_pov < 0 &
    lisa_pov$p_value < 0.05
] <- "Low-Low"

peta_merged$kuadran_pov_raw[
  z_pov > 0 & lag_z_pov < 0 &
    lisa_pov$p_value < 0.05
] <- "High-Low"

peta_merged$kuadran_pov_raw[
  z_pov < 0 & lag_z_pov > 0 &
    lisa_pov$p_value < 0.05
] <- "Low-High"

# Mengubah kategori menjadi faktor
peta_merged$kuadran_pov_raw <- factor(
  peta_merged$kuadran_pov_raw,
  levels = c(
    "High-High",
    "Low-Low",
    "High-Low",
    "Low-High",
    "Tidak Signifikan"
  )
)

# Memeriksa jumlah kategori
table(peta_merged$kuadran_pov_raw)


peta_merged$lisa_i <- lisa_pov$hasil[, 1]
peta_merged$lisa_p <- lisa_pov$p_value
peta_merged$lisa_p_adj <- lisa_pov$p_value_adj
peta_merged$kuadran_pov <- factor(
  lisa_pov$kategori,
  levels = c(
    "High-High", "Low-Low", "High-Low",
    "Low-High", "Tidak Signifikan"
  )
)

# Warna kategori LISA
warna_lisa <- c(
  "High-High" = "red",
  "Low-Low" = "blue",
  "High-Low" = "lightpink",
  "Low-High" = "lightblue",
  "Tidak Signifikan" = "lightgray"
)


# Peta Klaster LISA Kemiskinan
# Menggunakan P-value mentah

ggplot(data = peta_merged) +
  geom_sf(
    aes(fill = kuadran_pov_raw),
    color = "white",
    linewidth = 0.2
  ) +
  scale_fill_manual(
    values = c(
      "High-High" = "red",
      "Low-Low" = "blue",
      "High-Low" = "lightpink",
      "Low-High" = "lightblue",
      "Tidak Signifikan" = "lightgray"
    ),
    drop = FALSE
  ) +
  theme_minimal() +
  labs(
    title = "Peta Klaster LISA Kemiskinan",
    subtitle = "77 Chicago Community Areas",
    fill = "Kategori Klaster"
  )

# LISA kejahatan properti
lisa_crime <- kuadran_lisa(
  peta_merged$PropCrRt,
  bobot_spasial
)

# Menyimpan hasil LISA
peta_merged$lisa_crime_i <- lisa_crime$hasil[, 1]
peta_merged$lisa_crime_p <- lisa_crime$p_value
peta_merged$lisa_crime_p_adj <- lisa_crime$p_value_adj

# Standarisasi nilai kejahatan properti
z_crime <- as.numeric(
  scale(peta_merged$PropCrRt)
)

lag_z_crime <- as.numeric(
  lag.listw(bobot_spasial, z_crime)
)

# Klasifikasi menggunakan P-value mentah
peta_merged$kuadran_crime_raw <- "Tidak Signifikan"

peta_merged$kuadran_crime_raw[
  z_crime > 0 & lag_z_crime > 0 &
    lisa_crime$p_value < 0.05
] <- "High-High"

peta_merged$kuadran_crime_raw[
  z_crime < 0 & lag_z_crime < 0 &
    lisa_crime$p_value < 0.05
] <- "Low-Low"

peta_merged$kuadran_crime_raw[
  z_crime > 0 & lag_z_crime < 0 &
    lisa_crime$p_value < 0.05
] <- "High-Low"

peta_merged$kuadran_crime_raw[
  z_crime < 0 & lag_z_crime > 0 &
    lisa_crime$p_value < 0.05
] <- "Low-High"

# Mengubah kategori menjadi faktor
peta_merged$kuadran_crime_raw <- factor(
  peta_merged$kuadran_crime_raw,
  levels = c(
    "High-High", "Low-Low",
    "High-Low", "Low-High",
    "Tidak Signifikan"
  )
)

# Memeriksa jumlah kategori
table(peta_merged$kuadran_crime_raw)

# Peta klaster LISA kejahatan properti
ggplot(peta_merged) +
  geom_sf(
    aes(fill = kuadran_crime_raw),
    color = "white",
    linewidth = 0.2
  ) +
  scale_fill_manual(
    values = warna_lisa,
    drop = FALSE
  ) +
  theme_minimal() +
  labs(
    title = "Peta Klaster LISA Kejahatan Properti",
    subtitle = "Chicago Community Areas",
    fill = "Kategori Klaster"
  )

# ============================================================
# 10. PENGELOMPOKAN SCALE EFFECT: 9 CHICAGO SIDES
# ============================================================
peta_merged <- peta_merged %>%
  mutate(
    Side = case_when(
      
      community_excel %in% c(
        "ROGERS PARK", "WEST RIDGE", "UPTOWN",
        "LINCOLN SQUARE", "FOREST GLEN", "NORTH PARK",
        "ALBANY PARK", "EDISON PARK", "NORWOOD PARK",
        "JEFFERSON PARK", "OHARE", "EDGEWATER"
      ) ~ "Far North Side",
      
      community_excel %in% c(
        "NORTH CENTER", "LAKE VIEW", "LINCOLN PARK",
        "AVONDALE", "LOGAN SQUARE"
      ) ~ "North Side",
      
      community_excel %in% c(
        "PORTAGE PARK", "IRVING PARK", "DUNNING",
        "MONTCLARE", "BELMONT CRAGIN", "HERMOSA"
      ) ~ "Northwest Side",
      
      community_excel %in% c(
        "HUMBOLDT PARK", "WEST TOWN", "AUSTIN",
        "WEST GARFIELD PARK", "EAST GARFIELD PARK",
        "NEAR WEST SIDE", "NORTH LAWNDALE",
        "SOUTH LAWNDALE", "LOWER WEST SIDE"
      ) ~ "West Side",
      
      community_excel %in% c(
        "NEAR NORTH SIDE", "LOOP", "NEAR SOUTH SIDE"
      ) ~ "Central",
      
      community_excel %in% c(
        "ARMOUR SQUARE", "DOUGLAS", "OAKLAND",
        "FULLER PARK", "GRAND BOULEVARD", "KENWOOD",
        "WASHINGTON PARK", "HYDE PARK", "WOODLAWN",
        "SOUTH SHORE", "BRIDGEPORT",
        "GREATER GRAND CROSSING"
      ) ~ "South Side",
      
      community_excel %in% c(
        "GARFIELD RIDGE", "ARCHER HEIGHTS",
        "BRIGHTON PARK", "MCKINLEY PARK",
        "NEW CITY", "WEST ELSDON", "GAGE PARK",
        "CLEARING", "WEST LAWN", "CHICAGO LAWN",
        "WEST ENGLEWOOD", "ENGLEWOOD"
      ) ~ "Southwest Side",
      
      community_excel %in% c(
        "ASHBURN", "AUBURN GRESHAM", "BEVERLY",
        "WASHINGTON HEIGHTS", "MOUNT GREENWOOD",
        "MORGAN PARK"
      ) ~ "Far Southwest Side",
      
      community_excel %in% c(
        "CHATHAM", "AVALON PARK", "SOUTH CHICAGO",
        "BURNSIDE", "CALUMET HEIGHTS", "ROSELAND",
        "PULLMAN", "SOUTH DEERING", "EAST SIDE",
        "WEST PULLMAN", "RIVERDALE", "HEGEWISCH"
      ) ~ "Far Southeast Side",
      
      TRUE ~ NA_character_
    )
  )

# Memeriksa hasil pengelompokan
table(peta_merged$Side)

# Memeriksa jumlah wilayah yang belum terklasifikasi
sum(is.na(peta_merged$Side))

# Memeriksa nama wilayah yang belum masuk kelompok
peta_merged %>%
  st_drop_geometry() %>%
  filter(is.na(Side)) %>%
  select(ComAreaID, community_excel)


# ============================================================
# 11. PETA PENGELOMPOKAN CHICAGO SIDES
# ============================================================

ggplot(peta_merged) +
  geom_sf(aes(fill = Side), color = "white", linewidth = 0.2) +
  scale_fill_brewer(palette = "Set3", name = "Chicago Sides") +
  theme_minimal() +
  labs(
    title = "Peta Pengelompokan Chicago Sides",
    subtitle = "77 Community Areas menjadi 9 Wilayah",
    x = "", y = ""
  )


# ============================================================
# 12. AGREGASI SCALE EFFECT: 77 MENJADI 9 WILAYAH
# ============================================================

# Agregasi Scale Effect: 77 Community Areas menjadi 9 Chicago Sides

peta_maup_side <- peta_merged %>%
  group_by(Side) %>%
  summarise(
    Jumlah_Area = n(),
    
    # Rasio kemiskinan agregat
    Pov185_mean = sum(Pov185, na.rm = TRUE) /
      sum(PPop14, na.rm = TRUE) * 100,
    
    # Proporsi kejahatan properti agregat
    PropCrime_mean = sum(Property_C, na.rm = TRUE) /
      sum(Pop2014, na.rm = TRUE),
    
    geometry = st_union(geometry),
    .groups = "drop"
  )

# Memeriksa hasil agregasi
nrow(peta_maup_side)
peta_maup_side %>% st_drop_geometry()


# ============================================================
# 13. PETA CHOROPLETH SKALA MAKRO
# ============================================================

# Peta agregasi kemiskinan
ggplot(peta_maup_side) +
  geom_sf(aes(fill = Pov185_mean), color = "white", linewidth = 0.5) +
  scale_fill_viridis_c(option = "plasma", name = "Rata-rata Pov185") +
  theme_minimal() +
  labs(
    title = "Peta Agregasi Kemiskinan",
    subtitle = "9 Chicago Sides",
    x = "", y = ""
  )

# Peta agregasi kejahatan properti
ggplot(peta_maup_side) +
  geom_sf(aes(fill = PropCrime_mean), color = "white", linewidth = 0.5) +
  scale_fill_viridis_c(option = "plasma", name = "Rata-rata PropCrRt") +
  theme_minimal() +
  labs(
    title = "Peta Agregasi Kejahatan Properti",
    subtitle = "9 Chicago Sides",
    x = "", y = ""
  )

# Membuat titik label di dalam poligon
label_side <- st_point_on_surface(peta_maup_side)
koordinat_label <- st_coordinates(label_side)
peta_maup_side$lon <- koordinat_label[, 1]
peta_maup_side$lat <- koordinat_label[, 2]

# Peta kemiskinan dengan label Side
ggplot(peta_maup_side) +
  geom_sf(aes(fill = Pov185_mean), color = "white", linewidth = 0.5) +
  geom_text(
    aes(x = lon, y = lat, label = Side),
    color = "black",
    size = 3,
    fontface = "bold",
    check_overlap = TRUE
  ) +
  scale_fill_viridis_c(option = "plasma", name = "Persentase Kemiskinan") +
  theme_minimal() +
  labs(
    title = "Peta Agregasi Kemiskinan Chicago Sides",
    subtitle = "Skala Makro dengan Label Wilayah",
    x = "", y = ""
  )


# ============================================================
# 14. MORAN'S I SKALA MAKRO
# ============================================================

tetangga_side <- poly2nb(
  peta_maup_side,
  queen = TRUE
)

# Memeriksa struktur ketetanggaan
summary(tetangga_side)
which(card(tetangga_side) == 0)

# Matriks bobot spasial makro
bobot_side <- nb2listw(
  tetangga_side,
  style = "W"
)

# Global Moran's I kemiskinan
moran_side_pov <- moran.test(
  peta_maup_side$Pov185_mean,
  bobot_side
)
print(moran_side_pov)

# Global Moran's I kejahatan properti
moran_side_crime <- moran.test(
  peta_maup_side$PropCrime_mean,
  bobot_side
)
print(moran_side_crime)


# ============================================================
# 15. ANALISIS VARIASI MIKRO, WITHIN-GROUP, DAN MAKRO
# ============================================================

dat <- st_drop_geometry(peta_merged)

# (1) Variasi skala mikro: 77 Community Areas
variasi_mikro <- dat %>%
  summarise(
    SD_Pov = sd(Pov185P, na.rm = TRUE),
    CV_Pov = SD_Pov / mean(Pov185P, na.rm = TRUE) * 100,
    Range_Pov = max(Pov185P, na.rm = TRUE) -
      min(Pov185P, na.rm = TRUE),

    SD_Crime = sd(PropCrRt, na.rm = TRUE),
    CV_Crime = SD_Crime / mean(PropCrRt, na.rm = TRUE) * 100,
    Range_Crime = max(PropCrRt, na.rm = TRUE) -
      min(PropCrRt, na.rm = TRUE)
  )
print(variasi_mikro)

# (2) Variasi dalam setiap Side (within-group)
variasi_side <- dat %>%
  group_by(Side) %>%
  summarise(
    n = n(),
    Mean_Pov = mean(Pov185P, na.rm = TRUE),
    SD_Pov = sd(Pov185P, na.rm = TRUE),
    CV_Pov = SD_Pov / Mean_Pov * 100,
    Mean_Crime = mean(PropCrRt, na.rm = TRUE),
    SD_Crime = sd(PropCrRt, na.rm = TRUE),
    CV_Crime = SD_Crime / Mean_Crime * 100,
    .groups = "drop"
  )
print(variasi_side)

# (3) Variasi skala makro: 9 Chicago Sides
variasi_makro <- peta_maup_side %>%
  st_drop_geometry() %>%
  summarise(
    Mean_Pov = mean(Pov185_mean),
    SD_Pov = sd(Pov185_mean),
    CV_Pov = SD_Pov / Mean_Pov * 100,
    Range_Pov = max(Pov185_mean) - min(Pov185_mean),
    Mean_Crime = mean(PropCrime_mean),
    SD_Crime = sd(PropCrime_mean),
    CV_Crime = SD_Crime / Mean_Crime * 100,
    Range_Crime = max(PropCrime_mean) - min(PropCrime_mean)
  )
print(variasi_makro)

# (4) Dekomposisi varians: proporsi variasi antar-Side (eta squared)
ss_pov <- summary(aov(Pov185P ~ Side, data = dat))[[1]]$`Sum Sq`
ss_crime <- summary(aov(PropCrRt ~ Side, data = dat))[[1]]$`Sum Sq`

eta2_pov <- ss_pov[1] / sum(ss_pov)
eta2_crime <- ss_crime[1] / sum(ss_crime)

eta2_pov
eta2_crime

# (5) Boxplot kemiskinan per Side
ggplot(
  dat,
  aes(x = reorder(Side, Pov185P, median), y = Pov185P)
) +
  geom_boxplot(fill = "steelblue") +
  coord_flip() +
  theme_minimal() +
  labs(
    x = "Chicago Side",
    y = "Pov185P",
    title = "Variasi Kemiskinan Antar dan Dalam Side"
  )

# Boxplot kejahatan properti per Side
ggplot(
  dat,
  aes(x = reorder(Side, PropCrRt, median), y = PropCrRt)
) +
  geom_boxplot(fill = "purple") +
  coord_flip() +
  theme_minimal() +
  labs(
    x = "Chicago Side",
    y = "PropCrRt",
    title = "Variasi Kejahatan Properti Antar dan Dalam Side"
  )


# ============================================================
# 16. PERBANDINGAN KORELASI MIKRO DAN MAKRO
# ============================================================

kor_mikro <- cor(
  peta_merged$Pov185P,
  peta_merged$PropCrRt,
  use = "complete.obs"
)

kor_makro <- cor(
  peta_maup_side$Pov185_mean,
  peta_maup_side$PropCrime_mean,
  use = "complete.obs"
)

kor_mikro
kor_makro


# ============================================================
# 17. UJI SENSITIVITAS MATRIKS BOBOT SKALA MIKRO
# ============================================================

# A. Queen Contiguity sudah dibentuk sebagai bobot_spasial

# B. Rook Contiguity
tetangga_rook <- poly2nb(
  peta_merged,
  queen = FALSE
)
summary(tetangga_rook)

bobot_rook <- nb2listw(
  tetangga_rook,
  style = "W"
)

# C. k-Nearest Neighbors (k = 4)
# Menggunakan CRS proyeksi agar perhitungan jarak sesuai
peta_utm <- st_transform(peta_merged, 26916)
titik_knn <- st_point_on_surface(peta_utm)
koordinat_knn <- st_coordinates(titik_knn)

tetangga_knn <- knn2nb(
  knearneigh(koordinat_knn, k = 4),
  sym = TRUE
)
summary(tetangga_knn)

bobot_knn <- nb2listw(
  tetangga_knn,
  style = "W"
)

# Ringkasan struktur tiga matriks bobot
summary(tetangga)
summary(tetangga_rook)
summary(tetangga_knn)


# ============================================================
# 18. SENSITIVITAS GLOBAL MORAN'S I
# ============================================================

daftar_bobot <- list(
  Queen = bobot_spasial,
  Rook = bobot_rook,
  kNN4 = bobot_knn
)

# Moran's I kemiskinan untuk tiga bobot
moran_pov_bobot <- lapply(
  daftar_bobot,
  function(w) moran.test(peta_merged$Pov185P, w)
)

# Moran's I kejahatan untuk tiga bobot
moran_crime_bobot <- lapply(
  daftar_bobot,
  function(w) moran.test(peta_merged$PropCrRt, w)
)

# Tabel perbandingan Moran's I kemiskinan
tabel_moran_pov <- data.frame(
  Bobot = names(daftar_bobot),
  Moran_I = sapply(
    moran_pov_bobot,
    function(x) unname(x$estimate[1])
  ),
  P_value = sapply(
    moran_pov_bobot,
    function(x) x$p.value
  )
)
print(tabel_moran_pov)

# Tabel perbandingan Moran's I kejahatan
tabel_moran_crime <- data.frame(
  Bobot = names(daftar_bobot),
  Moran_I = sapply(
    moran_crime_bobot,
    function(x) unname(x$estimate[1])
  ),
  P_value = sapply(
    moran_crime_bobot,
    function(x) x$p.value
  )
)
print(tabel_moran_crime)


# ============================================================
# 19. SENSITIVITAS LISA TERHADAP MATRIKS BOBOT
# ============================================================

# Jumlah kategori LISA kemiskinan
lisa_pov_bobot <- sapply(
  daftar_bobot,
  function(w) {
    table(
      factor(
        kuadran_lisa(peta_merged$Pov185P, w)$kategori,
        levels = c(
          "High-High", "Low-Low", "High-Low",
          "Low-High", "Tidak Signifikan"
        )
      )
    )
  }
)
print(lisa_pov_bobot)

# Jumlah kategori LISA kejahatan properti
lisa_crime_bobot <- sapply(
  daftar_bobot,
  function(w) {
    table(
      factor(
        kuadran_lisa(peta_merged$PropCrRt, w)$kategori,
        levels = c(
          "High-High", "Low-Low", "High-Low",
          "Low-High", "Tidak Signifikan"
        )
      )
    )
  }
)
print(lisa_crime_bobot)


# ============================================================
# 20. TABEL RINGKASAN SCALE EFFECT
# ============================================================

tabel_perbandingan_scale <- data.frame(
  Komponen = c(
    "Korelasi Pov185P dan PropCrRt",
    "Global Moran's I Kemiskinan",
    "Global Moran's I Kejahatan Properti"
  ),
  Skala_Mikro = c(
    kor_mikro,
    moran_pov$estimate[1],
    moran_crime$estimate[1]
  ),
  Skala_Makro = c(
    kor_makro,
    moran_side_pov$estimate[1],
    moran_side_crime$estimate[1]
  )
)
print(tabel_perbandingan_scale)


# ============================================================
# 21. KLASIFIKASI KUARTIL UNTUK ANALISIS ZONING
# ============================================================

# Batas kuartil ditentukan dari distribusi mikro (77 area)
q_pov <- quantile(
  peta_merged$Pov185P,
  probs = c(0.25, 0.50, 0.75),
  na.rm = TRUE
)

q_crime <- quantile(
  peta_merged$PropCrRt,
  probs = c(0.25, 0.50, 0.75),
  na.rm = TRUE
)

print(q_pov)
print(q_crime)

# Fungsi klasifikasi empat kategori
kategori_kuartil <- function(x, q) {
  cut(
    x,
    breaks = c(-Inf, q, Inf),
    labels = c(
      "Rendah", "Sedang", "Tinggi", "Sangat Tinggi"
    ),
    include.lowest = TRUE,
    ordered_result = TRUE
  )
}

# Klasifikasi skala mikro
peta_merged <- peta_merged %>%
  mutate(
    Kat_Pov_Mikro = kategori_kuartil(Pov185P, q_pov),
    Kat_Crime_Mikro = kategori_kuartil(PropCrRt, q_crime)
  )

# Frekuensi kategori mikro
table(peta_merged$Kat_Pov_Mikro)
table(peta_merged$Kat_Crime_Mikro)

# Warna kategori kuartil
warna_kuartil <- c(
  "Rendah" = "#2166AC",
  "Sedang" = "#92C5DE",
  "Tinggi" = "#F4A582",
  "Sangat Tinggi" = "#B2182B"
)

# Peta klasifikasi kuartil kemiskinan mikro
ggplot(peta_merged) +
  geom_sf(aes(fill = Kat_Pov_Mikro), color = "white", linewidth = 0.2) +
  scale_fill_manual(values = warna_kuartil, drop = FALSE) +
  theme_minimal() +
  labs(
    title = "Klasifikasi Kuartil Kemiskinan",
    subtitle = "77 Chicago Community Areas",
    fill = "Kategori"
  )

# Peta klasifikasi kuartil kejahatan mikro
ggplot(peta_merged) +
  geom_sf(aes(fill = Kat_Crime_Mikro), color = "white", linewidth = 0.2) +
  scale_fill_manual(values = warna_kuartil, drop = FALSE) +
  theme_minimal() +
  labs(
    title = "Klasifikasi Kuartil Kejahatan Properti",
    subtitle = "77 Chicago Community Areas",
    fill = "Kategori"
  )


# ============================================================
# 22. ZONING EFFECT 1: RANDOM REGION GROWING
# ============================================================

# Fungsi pembentukan 9 zona alternatif
buat_zona <- function(nb, k = 9) {
  
  n <- length(nb)
  
  if (n.comp.nb(nb)$nc != 1) {
    stop("Graf ketetanggaan harus terdiri dari satu komponen.")
  }
  
  if (k < 1 || k > n) {
    stop("Jumlah zona tidak valid.")
  }
  
  # Memilih 9 titik awal
  seed <- sample.int(n, k)
  
  zona <- rep(NA_integer_, n)
  zona[seed] <- seq_len(k)
  
  # Mengembangkan zona sampai seluruh wilayah teralokasi
  while (anyNA(zona)) {
    
    kandidat_semua <- which(is.na(zona))
    berhasil <- FALSE
    
    for (i in kandidat_semua[sample.int(length(kandidat_semua))]) {
      
      tetangga_i <- nb[[i]]
      zona_tetangga <- zona[tetangga_i]
      zona_tetangga <- zona_tetangga[!is.na(zona_tetangga)]
      
      if (length(zona_tetangga) > 0) {
        
        zona_pilihan <- zona_tetangga[
          sample.int(length(zona_tetangga), 1)
        ]
        
        zona[i] <- zona_pilihan
        berhasil <- TRUE
      }
    }
    
    if (!berhasil && anyNA(zona)) {
      stop("Pembentukan zona gagal.")
    }
  }
  
  # Validasi jumlah zona
  if (length(unique(zona)) != k) {
    stop("Jumlah zona tidak sesuai.")
  }
  
  return(zona)
}

# Membentuk satu konfigurasi sembilan zona alternatif
set.seed(123)

peta_merged$Zona_Alternatif <- buat_zona(
  tetangga,
  k = 9
)

# Memeriksa hasil
n_distinct(peta_merged$Zona_Alternatif)

table(peta_merged$Zona_Alternatif)

sum(is.na(peta_merged$Zona_Alternatif))

# Validasi pembentukan zona alternatif

# Memastikan jumlah zona tepat 9
stopifnot(
  n_distinct(peta_merged$Zona_Alternatif) == 9
)

# Memastikan tidak ada wilayah yang belum masuk zona
stopifnot(
  !anyNA(peta_merged$Zona_Alternatif)
)

# Memastikan seluruh 77 Community Areas teralokasi
stopifnot(
  sum(table(peta_merged$Zona_Alternatif)) == 77
)

# Memeriksa jumlah anggota setiap zona
print(table(peta_merged$Zona_Alternatif))

# Statistik ukuran zona alternatif

ukuran_zona <- data.frame(
  Zona = names(table(peta_merged$Zona_Alternatif)),
  Jumlah_Area = as.integer(
    table(peta_merged$Zona_Alternatif)
  )
)

print(ukuran_zona)

summary(ukuran_zona$Jumlah_Area)

# Memeriksa hasil pembentukan zona
table(peta_merged$Zona_Alternatif)
sum(is.na(peta_merged$Zona_Alternatif))
n_distinct(peta_merged$Zona_Alternatif)


# ============================================================
# 22B. ZONING EFFECT 2: SKATER (9 ZONA ALTERNATIF)
# ============================================================
# Menggunakan graf Queen yang sama dengan Random Region Growing.
# SKATER menggunakan kemiripan Pov185P dan PropCrRt terstandardisasi.
stopifnot(nrow(peta_merged) == 77, !anyNA(peta_merged$Side),
          n_distinct(peta_merged$Side) == 9)
data_skater <- peta_merged %>%
  st_drop_geometry() %>%
  select(Pov185P, PropCrRt)
data_skater_std <- as.data.frame(scale(data_skater))
stopifnot(all(is.finite(as.matrix(data_skater_std))))
tetangga_skater <- tetangga
stopifnot(length(tetangga_skater) == 77,
          all(card(tetangga_skater) > 0),
          n.comp.nb(tetangga_skater)$nc == 1)
biaya_skater <- spdep::nbcosts(tetangga_skater, data_skater_std)
# Biaya nol perlu positif untuk representasi graf MST.
if (any(unlist(biaya_skater) == 0)) {
  biaya_skater <- lapply(biaya_skater, function(x) x + 1e-10)
}
bobot_skater_mst <- nb2listw(tetangga_skater, glist = biaya_skater, style = "B")
mst_skater <- spdep::mstree(bobot_skater_mst, ini = 1)
stopifnot(nrow(mst_skater) == 76)
hasil_skater <- spdep::skater(edges = mst_skater[, 1:2],
                             data = data_skater_std, ncuts = 8)
peta_merged$Zona_SKATER <- factor(hasil_skater$groups)
stopifnot(length(peta_merged$Zona_SKATER) == 77,
          !anyNA(peta_merged$Zona_SKATER),
          n_distinct(peta_merged$Zona_SKATER) == 9)
# Validasi keterhubungan internal setiap zona.
for (z in levels(peta_merged$Zona_SKATER)) {
  anggota <- which(peta_merged$Zona_SKATER == z)
  dikunjungi <- anggota[1]
  repeat {
    baru <- union(dikunjungi, intersect(anggota, unique(unlist(tetangga_skater[dikunjungi]))))
    if (length(baru) == length(dikunjungi)) break
    dikunjungi <- baru
  }
  stopifnot(length(dikunjungi) == length(anggota))
}
ukuran_zona_skater <- data.frame(
  Zona = names(table(peta_merged$Zona_SKATER)),
  Jumlah_Area = as.integer(table(peta_merged$Zona_SKATER))
)
print(ukuran_zona_skater)
summary(ukuran_zona_skater$Jumlah_Area)

# ============================================================
# 23. PETA KONFIGURASI ZONA ALTERNATIF
# ============================================================

ggplot(peta_merged) +
  geom_sf(
    aes(fill = factor(Zona_Alternatif)),
    color = "white",
    linewidth = 0.2
  ) +
  scale_fill_brewer(palette = "Set3", name = "Zona") +
  theme_minimal() +
  labs(
    title = "Konfigurasi Zonasi Alternatif",
    subtitle = "77 Community Areas menjadi 9 Zona",
    x = "", y = ""
  )


# ============================================================
# 23B. PETA KONFIGURASI ZONA SKATER - SKATER
# ============================================================

print(ggplot(peta_merged) +
  geom_sf(
    aes(fill = factor(Zona_SKATER)),
    color = "white",
    linewidth = 0.2
  ) +
  scale_fill_brewer(palette = "Set3", name = "Zona") +
  theme_minimal() +
  labs(
    title = "Konfigurasi Zonasi SKATER",
    subtitle = "77 Community Areas menjadi 9 Zona",
    x = "", y = ""
  ))


# ============================================================
# 24. AGREGASI ZONA ALTERNATIF
# ============================================================

# Agregasi Zoning Effect: 77 Community Areas menjadi 9 Zona Alternatif

peta_zona_alt <- peta_merged %>%
  group_by(Zona_Alternatif) %>%
  summarise(
    Jumlah_Area = n(),
    
    # Rasio kemiskinan agregat
    Pov185_mean = sum(Pov185, na.rm = TRUE) /
      sum(PPop14, na.rm = TRUE) * 100,
    
    # Proporsi kejahatan properti agregat
    PropCrime_mean = sum(Property_C, na.rm = TRUE) /
      sum(Pop2014, na.rm = TRUE),
    
    geometry = st_union(geometry),
    .groups = "drop"
  )

# Validasi hasil agregasi zona alternatif

stopifnot(nrow(peta_zona_alt) == 9)

stopifnot(
  sum(peta_zona_alt$Jumlah_Area) == 77
)

stopifnot(
  !anyNA(peta_zona_alt$Pov185_mean)
)

stopifnot(
  !anyNA(peta_zona_alt$PropCrime_mean)
)

# Menampilkan hasil agregasi
peta_zona_alt %>%
  st_drop_geometry() %>%
  print()

# Memeriksa hasil agregasi
peta_zona_alt %>% st_drop_geometry()
nrow(peta_zona_alt)


# ============================================================
# 24B. AGREGASI ZONA SKATER - SKATER
# ============================================================

# Agregasi Zoning Effect: 77 Community Areas menjadi 9 Zona SKATER

peta_zona_alt_skater <- peta_merged %>%
  group_by(Zona_SKATER) %>%
  summarise(
    Jumlah_Area = n(),
    
    # Rasio kemiskinan agregat
    Pov185_mean = sum(Pov185, na.rm = TRUE) /
      sum(PPop14, na.rm = TRUE) * 100,
    
    # Proporsi kejahatan properti agregat
    PropCrime_mean = sum(Property_C, na.rm = TRUE) /
      sum(Pop2014, na.rm = TRUE),
    
    geometry = st_union(geometry),
    .groups = "drop"
  )

# Validasi hasil agregasi zona SKATER

stopifnot(nrow(peta_zona_alt_skater) == 9)

stopifnot(
  sum(peta_zona_alt_skater$Jumlah_Area) == 77
)

stopifnot(
  !anyNA(peta_zona_alt_skater$Pov185_mean)
)

stopifnot(
  !anyNA(peta_zona_alt_skater$PropCrime_mean)
)

# Menampilkan hasil agregasi
peta_zona_alt_skater %>%
  st_drop_geometry() %>%
  print()

# Memeriksa hasil agregasi
peta_zona_alt_skater %>% st_drop_geometry()
nrow(peta_zona_alt_skater)


# ============================================================
# 25. PETA CHOROPLETH ZONA ALTERNATIF
# ============================================================

# Peta agregasi kemiskinan zona alternatif
ggplot(peta_zona_alt) +
  geom_sf(aes(fill = Pov185_mean), color = "white", linewidth = 0.5) +
  scale_fill_viridis_c(option = "plasma", name = "Rata-rata Pov185") +
  theme_minimal() +
  labs(
    title = "Agregasi Kemiskinan Zona Alternatif",
    subtitle = "9 Zona Alternatif",
    x = "", y = ""
  )

# Peta agregasi kejahatan zona alternatif
ggplot(peta_zona_alt) +
  geom_sf(aes(fill = PropCrime_mean), color = "white", linewidth = 0.5) +
  scale_fill_viridis_c(option = "plasma", name = "Proporsi Kejahatan Properti") +
  theme_minimal() +
  labs(
    title = "Agregasi Kejahatan Properti Zona Alternatif",
    subtitle = "9 Zona Alternatif",
    x = "", y = ""
  )


# ============================================================
# 25B. PETA CHOROPLETH ZONA SKATER - SKATER
# ============================================================

# Peta agregasi kemiskinan zona SKATER
print(ggplot(peta_zona_alt_skater) +
  geom_sf(aes(fill = Pov185_mean), color = "white", linewidth = 0.5) +
  scale_fill_viridis_c(option = "plasma", name = "Rata-rata Pov185") +
  theme_minimal() +
  labs(
    title = "Agregasi Kemiskinan Zona SKATER",
    subtitle = "9 Zona SKATER",
    x = "", y = ""
  ))

# Peta agregasi kejahatan zona SKATER
print(ggplot(peta_zona_alt_skater) +
  geom_sf(aes(fill = PropCrime_mean), color = "white", linewidth = 0.5) +
  scale_fill_viridis_c(option = "plasma", name = "Proporsi Kejahatan Properti") +
  theme_minimal() +
  labs(
    title = "Agregasi Kejahatan Properti Zona SKATER",
    subtitle = "9 Zona SKATER",
    x = "", y = ""
  ))


# ============================================================
# 26. KLASIFIKASI KUARTIL ZONA ALTERNATIF
# ============================================================

# Batas kuartil tetap menggunakan distribusi mikro
peta_zona_alt <- peta_zona_alt %>%
  mutate(
    Kat_Pov_Alt = kategori_kuartil(Pov185_mean, q_pov),
    Kat_Crime_Alt = kategori_kuartil(PropCrime_mean, q_crime)
  )

# Menampilkan hasil klasifikasi
peta_zona_alt %>%
  st_drop_geometry() %>%
  select(
    Zona_Alternatif,
    Jumlah_Area,
    Pov185_mean,
    Kat_Pov_Alt,
    PropCrime_mean,
    Kat_Crime_Alt
  )

# Peta kategori kemiskinan zona alternatif
ggplot(peta_zona_alt) +
  geom_sf(aes(fill = Kat_Pov_Alt), color = "white", linewidth = 0.5) +
  scale_fill_manual(values = warna_kuartil, drop = FALSE) +
  theme_minimal() +
  labs(
    title = "Kategori Kemiskinan Zona Alternatif",
    fill = "Kategori"
  )

# Peta kategori kejahatan zona alternatif
ggplot(peta_zona_alt) +
  geom_sf(aes(fill = Kat_Crime_Alt), color = "white", linewidth = 0.5) +
  scale_fill_manual(values = warna_kuartil, drop = FALSE) +
  theme_minimal() +
  labs(
    title = "Kategori Kejahatan Properti Zona Alternatif",
    fill = "Kategori"
  )


# ============================================================
# 26B. KLASIFIKASI KUARTIL ZONA SKATER - SKATER
# ============================================================

# Batas kuartil tetap menggunakan distribusi mikro
peta_zona_alt_skater <- peta_zona_alt_skater %>%
  mutate(
    Kat_Pov_Alt = kategori_kuartil(Pov185_mean, q_pov),
    Kat_Crime_Alt = kategori_kuartil(PropCrime_mean, q_crime)
  )

# Menampilkan hasil klasifikasi
peta_zona_alt_skater %>%
  st_drop_geometry() %>%
  select(
    Zona_SKATER,
    Jumlah_Area,
    Pov185_mean,
    Kat_Pov_Alt,
    PropCrime_mean,
    Kat_Crime_Alt
  )

# Peta kategori kemiskinan zona SKATER
print(ggplot(peta_zona_alt_skater) +
  geom_sf(aes(fill = Kat_Pov_Alt), color = "white", linewidth = 0.5) +
  scale_fill_manual(values = warna_kuartil, drop = FALSE) +
  theme_minimal() +
  labs(
    title = "Kategori Kemiskinan Zona SKATER",
    fill = "Kategori"
  ))

# Peta kategori kejahatan zona SKATER
print(ggplot(peta_zona_alt_skater) +
  geom_sf(aes(fill = Kat_Crime_Alt), color = "white", linewidth = 0.5) +
  scale_fill_manual(values = warna_kuartil, drop = FALSE) +
  theme_minimal() +
  labs(
    title = "Kategori Kejahatan Properti Zona SKATER",
    fill = "Kategori"
  ))


# ============================================================
# 27. GLOBAL MORAN'S I ZONA ALTERNATIF
# ============================================================

tetangga_alt <- poly2nb(
  peta_zona_alt,
  queen = TRUE
)

# Memeriksa keterhubungan zona alternatif

stopifnot(
  n.comp.nb(tetangga_alt)$nc == 1
)

stopifnot(
  all(card(tetangga_alt) > 0)
)

summary(tetangga_alt)
which(card(tetangga_alt) == 0)

# Matriks bobot zona alternatif
bobot_alt <- nb2listw(
  tetangga_alt,
  style = "W",
  zero.policy = TRUE
)

# Global Moran's I kemiskinan
moran_alt_pov <- moran.test(
  peta_zona_alt$Pov185_mean,
  bobot_alt,
  zero.policy = TRUE
)
print(moran_alt_pov)

# Global Moran's I kejahatan properti
moran_alt_crime <- moran.test(
  peta_zona_alt$PropCrime_mean,
  bobot_alt,
  zero.policy = TRUE
)
print(moran_alt_crime)


# ============================================================
# 27B. GLOBAL MORAN'S I ZONA SKATER - SKATER
# ============================================================

tetangga_alt_skater <- poly2nb(
  peta_zona_alt_skater,
  queen = TRUE
)

# Memeriksa keterhubungan zona SKATER

stopifnot(
  n.comp.nb(tetangga_alt_skater)$nc == 1
)

stopifnot(
  all(card(tetangga_alt_skater) > 0)
)

summary(tetangga_alt_skater)
which(card(tetangga_alt_skater) == 0)

# Matriks bobot zona SKATER
bobot_alt_skater <- nb2listw(
  tetangga_alt_skater,
  style = "W",
  zero.policy = TRUE
)

# Global Moran's I kemiskinan
moran_alt_pov_skater <- moran.test(
  peta_zona_alt_skater$Pov185_mean,
  bobot_alt_skater,
  zero.policy = TRUE
)
print(moran_alt_pov_skater)

# Global Moran's I kejahatan properti
moran_alt_crime_skater <- moran.test(
  peta_zona_alt_skater$PropCrime_mean,
  bobot_alt_skater,
  zero.policy = TRUE
)
print(moran_alt_crime_skater)


# ============================================================
# 28. KORELASI DAN VARIASI ZONA ALTERNATIF
# ============================================================

# Korelasi agregat zona alternatif
kor_zona_alt <- cor(
  peta_zona_alt$Pov185_mean,
  peta_zona_alt$PropCrime_mean,
  use = "complete.obs"
)
print(kor_zona_alt)

# Variasi antar-zona alternatif
variasi_zona_alt <- peta_zona_alt %>%
  st_drop_geometry() %>%
  summarise(
    Mean_Pov = mean(Pov185_mean),
    SD_Pov = sd(Pov185_mean),
    CV_Pov = SD_Pov / Mean_Pov * 100,
    Mean_Crime = mean(PropCrime_mean),
    SD_Crime = sd(PropCrime_mean),
    CV_Crime = SD_Crime / Mean_Crime * 100
  )
print(variasi_zona_alt)


# ============================================================
# 28B. KORELASI DAN VARIASI ZONA SKATER - SKATER
# ============================================================

# Korelasi agregat zona SKATER
kor_zona_alt_skater <- cor(
  peta_zona_alt_skater$Pov185_mean,
  peta_zona_alt_skater$PropCrime_mean,
  use = "complete.obs"
)
print(kor_zona_alt_skater)

# Variasi antar-zona SKATER
variasi_zona_alt_skater <- peta_zona_alt_skater %>%
  st_drop_geometry() %>%
  summarise(
    Mean_Pov = mean(Pov185_mean),
    SD_Pov = sd(Pov185_mean),
    CV_Pov = SD_Pov / Mean_Pov * 100,
    Mean_Crime = mean(PropCrime_mean),
    SD_Crime = sd(PropCrime_mean),
    CV_Crime = SD_Crime / Mean_Crime * 100
  )
print(variasi_zona_alt_skater)


# ============================================================
# 29. PERBANDINGAN CHICAGO SIDES DAN ZONA ALTERNATIF
# ============================================================

# Nilai agregasi Chicago Sides
nilai_side <- peta_maup_side %>%
  st_drop_geometry() %>%
  select(
    Side,
    Pov_Side = Pov185_mean,
    Crime_Side = PropCrime_mean
  )

# Nilai agregasi zona alternatif
nilai_zona_alt <- peta_zona_alt %>%
  st_drop_geometry() %>%
  select(
    Zona_Alternatif,
    Pov_Alt = Pov185_mean,
    Crime_Alt = PropCrime_mean
  )

# Menggabungkan nilai agregasi ke 77 Community Areas
peta_zoning_effect <- peta_merged %>%
  left_join(nilai_side, by = "Side") %>%
  left_join(nilai_zona_alt, by = "Zona_Alternatif")

# Klasifikasi dan perubahan nilai agregasi
peta_zoning_effect <- peta_zoning_effect %>%
  mutate(
    Kat_Pov_Side = kategori_kuartil(Pov_Side, q_pov),
    Kat_Pov_Alt = kategori_kuartil(Pov_Alt, q_pov),
    Kat_Crime_Side = kategori_kuartil(Crime_Side, q_crime),
    Kat_Crime_Alt = kategori_kuartil(Crime_Alt, q_crime),
    Selisih_Nilai_Pov = Pov_Alt - Pov_Side,
    Selisih_Nilai_Crime = Crime_Alt - Crime_Side
  )

# Memeriksa hasil perbandingan
head(st_drop_geometry(peta_zoning_effect))


# ============================================================
# 29B. PERBANDINGAN CHICAGO SIDES DAN ZONA SKATER - SKATER
# ============================================================

# Nilai agregasi Chicago Sides
nilai_side <- peta_maup_side %>%
  st_drop_geometry() %>%
  select(
    Side,
    Pov_Side = Pov185_mean,
    Crime_Side = PropCrime_mean
  )

# Nilai agregasi zona SKATER
nilai_zona_alt_skater <- peta_zona_alt_skater %>%
  st_drop_geometry() %>%
  select(
    Zona_SKATER,
    Pov_Alt = Pov185_mean,
    Crime_Alt = PropCrime_mean
  )

# Menggabungkan nilai agregasi ke 77 Community Areas
peta_zoning_effect_skater <- peta_merged %>%
  left_join(nilai_side, by = "Side") %>%
  left_join(nilai_zona_alt_skater, by = "Zona_SKATER")

# Klasifikasi dan perubahan nilai agregasi
peta_zoning_effect_skater <- peta_zoning_effect_skater %>%
  mutate(
    Kat_Pov_Side = kategori_kuartil(Pov_Side, q_pov),
    Kat_Pov_Alt = kategori_kuartil(Pov_Alt, q_pov),
    Kat_Crime_Side = kategori_kuartil(Crime_Side, q_crime),
    Kat_Crime_Alt = kategori_kuartil(Crime_Alt, q_crime),
    Selisih_Nilai_Pov = Pov_Alt - Pov_Side,
    Selisih_Nilai_Crime = Crime_Alt - Crime_Side
  )

# Memeriksa hasil perbandingan
head(st_drop_geometry(peta_zoning_effect_skater))


# ============================================================
# 30. PERBANDINGAN TRANSISI KATEGORI
# ============================================================

urutan_kategori <- c(
  "Rendah", "Sedang", "Tinggi", "Sangat Tinggi"
)

# Transisi kategori kemiskinan
transisi_pov <- table(
  Sebelum = factor(
    peta_zoning_effect$Kat_Pov_Side,
    levels = urutan_kategori
  ),
  Sesudah = factor(
    peta_zoning_effect$Kat_Pov_Alt,
    levels = urutan_kategori
  )
)
print(transisi_pov)

# Transisi kategori kejahatan properti
transisi_crime <- table(
  Sebelum = factor(
    peta_zoning_effect$Kat_Crime_Side,
    levels = urutan_kategori
  ),
  Sesudah = factor(
    peta_zoning_effect$Kat_Crime_Alt,
    levels = urutan_kategori
  )
)
print(transisi_crime)


# ============================================================
# 30B. PERBANDINGAN TRANSISI KATEGORI - SKATER
# ============================================================

urutan_kategori <- c(
  "Rendah", "Sedang", "Tinggi", "Sangat Tinggi"
)

# Transisi kategori kemiskinan
transisi_pov_skater <- table(
  Sebelum = factor(
    peta_zoning_effect_skater$Kat_Pov_Side,
    levels = urutan_kategori
  ),
  Sesudah = factor(
    peta_zoning_effect_skater$Kat_Pov_Alt,
    levels = urutan_kategori
  )
)
print(transisi_pov_skater)

# Transisi kategori kejahatan properti
transisi_crime_skater <- table(
  Sebelum = factor(
    peta_zoning_effect_skater$Kat_Crime_Side,
    levels = urutan_kategori
  ),
  Sesudah = factor(
    peta_zoning_effect_skater$Kat_Crime_Alt,
    levels = urutan_kategori
  )
)
print(transisi_crime_skater)


# ============================================================
# 31. ARAH DAN BESAR PERUBAHAN KATEGORI
# ============================================================

peta_zoning_effect <- peta_zoning_effect %>%
  mutate(
    Skor_Pov_Side = match(as.character(Kat_Pov_Side), urutan_kategori),
    Skor_Pov_Alt = match(as.character(Kat_Pov_Alt), urutan_kategori),
    Selisih_Pov = Skor_Pov_Alt - Skor_Pov_Side,

    Arah_Pov = case_when(
      Selisih_Pov == 0 ~ "Tetap",
      Selisih_Pov > 0 ~ "Naik",
      Selisih_Pov < 0 ~ "Turun"
    ),

    Skor_Crime_Side = match(as.character(Kat_Crime_Side), urutan_kategori),
    Skor_Crime_Alt = match(as.character(Kat_Crime_Alt), urutan_kategori),
    Selisih_Crime = Skor_Crime_Alt - Skor_Crime_Side,

    Arah_Crime = case_when(
      Selisih_Crime == 0 ~ "Tetap",
      Selisih_Crime > 0 ~ "Naik",
      Selisih_Crime < 0 ~ "Turun"
    )
  )


# ============================================================
# 31B. ARAH DAN BESAR PERUBAHAN KATEGORI - SKATER
# ============================================================

peta_zoning_effect_skater <- peta_zoning_effect_skater %>%
  mutate(
    Skor_Pov_Side = match(as.character(Kat_Pov_Side), urutan_kategori),
    Skor_Pov_Alt = match(as.character(Kat_Pov_Alt), urutan_kategori),
    Selisih_Pov = Skor_Pov_Alt - Skor_Pov_Side,

    Arah_Pov = case_when(
      Selisih_Pov == 0 ~ "Tetap",
      Selisih_Pov > 0 ~ "Naik",
      Selisih_Pov < 0 ~ "Turun"
    ),

    Skor_Crime_Side = match(as.character(Kat_Crime_Side), urutan_kategori),
    Skor_Crime_Alt = match(as.character(Kat_Crime_Alt), urutan_kategori),
    Selisih_Crime = Skor_Crime_Alt - Skor_Crime_Side,

    Arah_Crime = case_when(
      Selisih_Crime == 0 ~ "Tetap",
      Selisih_Crime > 0 ~ "Naik",
      Selisih_Crime < 0 ~ "Turun"
    )
  )


# ============================================================
# 32. RINGKASAN SENSITIVITAS KATEGORI
# ============================================================

# Ringkasan perubahan kategori kemiskinan
hasil_zoning_pov <- peta_zoning_effect %>%
  st_drop_geometry() %>%
  summarise(
    Total = n(),
    Tetap = sum(Selisih_Pov == 0, na.rm = TRUE),
    Berubah = sum(Selisih_Pov != 0, na.rm = TRUE),
    Naik = sum(Arah_Pov == "Naik", na.rm = TRUE),
    Turun = sum(Arah_Pov == "Turun", na.rm = TRUE),
    Persentase_Tetap = mean(Selisih_Pov == 0, na.rm = TRUE) * 100,
    Persentase_Berubah = mean(Selisih_Pov != 0, na.rm = TRUE) * 100,
    Perubahan_Drastis = sum(abs(Selisih_Pov) >= 2, na.rm = TRUE)
  )
print(hasil_zoning_pov)

# Ringkasan perubahan kategori kejahatan properti
hasil_zoning_crime <- peta_zoning_effect %>%
  st_drop_geometry() %>%
  summarise(
    Total = n(),
    Tetap = sum(Selisih_Crime == 0, na.rm = TRUE),
    Berubah = sum(Selisih_Crime != 0, na.rm = TRUE),
    Naik = sum(Arah_Crime == "Naik", na.rm = TRUE),
    Turun = sum(Arah_Crime == "Turun", na.rm = TRUE),
    Persentase_Tetap = mean(Selisih_Crime == 0, na.rm = TRUE) * 100,
    Persentase_Berubah = mean(Selisih_Crime != 0, na.rm = TRUE) * 100,
    Perubahan_Drastis = sum(abs(Selisih_Crime) >= 2, na.rm = TRUE)
  )
print(hasil_zoning_crime)


# ============================================================
# 32B. RINGKASAN SENSITIVITAS KATEGORI - SKATER
# ============================================================

# Ringkasan perubahan kategori kemiskinan
hasil_zoning_pov_skater <- peta_zoning_effect_skater %>%
  st_drop_geometry() %>%
  summarise(
    Total = n(),
    Tetap = sum(Selisih_Pov == 0, na.rm = TRUE),
    Berubah = sum(Selisih_Pov != 0, na.rm = TRUE),
    Naik = sum(Arah_Pov == "Naik", na.rm = TRUE),
    Turun = sum(Arah_Pov == "Turun", na.rm = TRUE),
    Persentase_Tetap = mean(Selisih_Pov == 0, na.rm = TRUE) * 100,
    Persentase_Berubah = mean(Selisih_Pov != 0, na.rm = TRUE) * 100,
    Perubahan_Drastis = sum(abs(Selisih_Pov) >= 2, na.rm = TRUE)
  )
print(hasil_zoning_pov_skater)

# Ringkasan perubahan kategori kejahatan properti
hasil_zoning_crime_skater <- peta_zoning_effect_skater %>%
  st_drop_geometry() %>%
  summarise(
    Total = n(),
    Tetap = sum(Selisih_Crime == 0, na.rm = TRUE),
    Berubah = sum(Selisih_Crime != 0, na.rm = TRUE),
    Naik = sum(Arah_Crime == "Naik", na.rm = TRUE),
    Turun = sum(Arah_Crime == "Turun", na.rm = TRUE),
    Persentase_Tetap = mean(Selisih_Crime == 0, na.rm = TRUE) * 100,
    Persentase_Berubah = mean(Selisih_Crime != 0, na.rm = TRUE) * 100,
    Perubahan_Drastis = sum(abs(Selisih_Crime) >= 2, na.rm = TRUE)
  )
print(hasil_zoning_crime_skater)


# ============================================================
# 33. DAFTAR WILAYAH YANG BERUBAH KATEGORI
# ============================================================

# Perubahan kategori kemiskinan
perubahan_zoning_pov <- peta_zoning_effect %>%
  st_drop_geometry() %>%
  filter(Selisih_Pov != 0) %>%
  select(
    ComAreaID,
    community_excel,
    Side,
    Zona_Alternatif,
    Kat_Pov_Side,
    Kat_Pov_Alt,
    Arah_Pov,
    Selisih_Pov
  )

print(perubahan_zoning_pov)


# Perubahan kategori kejahatan properti
perubahan_zoning_crime <- peta_zoning_effect %>%
  st_drop_geometry() %>%
  filter(Selisih_Crime != 0) %>%
  select(
    ComAreaID,
    community_excel,
    Side,
    Zona_Alternatif,
    Kat_Crime_Side,
    Kat_Crime_Alt,
    Arah_Crime,
    Selisih_Crime
  )

print(perubahan_zoning_crime)

# ============================================================
# 33B. DAFTAR WILAYAH YANG BERUBAH KATEGORI - SKATER
# ============================================================

# Perubahan kategori kemiskinan
perubahan_zoning_pov_skater <- peta_zoning_effect_skater %>%
  st_drop_geometry() %>%
  filter(Selisih_Pov != 0) %>%
  select(
    ComAreaID,
    community_excel,
    Side,
    Zona_SKATER,
    Kat_Pov_Side,
    Kat_Pov_Alt,
    Arah_Pov,
    Selisih_Pov
  )

print(perubahan_zoning_pov_skater)


# Perubahan kategori kejahatan properti
perubahan_zoning_crime_skater <- peta_zoning_effect_skater %>%
  st_drop_geometry() %>%
  filter(Selisih_Crime != 0) %>%
  select(
    ComAreaID,
    community_excel,
    Side,
    Zona_SKATER,
    Kat_Crime_Side,
    Kat_Crime_Alt,
    Arah_Crime,
    Selisih_Crime
  )

print(perubahan_zoning_crime_skater)

# ============================================================
# 34. PETA PERUBAHAN KATEGORI ZONING EFFECT
# ============================================================

warna_perubahan <- c(
  "Tetap" = "steelblue",
  "Naik" = "darkgreen",
  "Turun" = "red"
)

# Peta perubahan kategori kemiskinan
ggplot(peta_zoning_effect) +
  geom_sf(aes(fill = Arah_Pov), color = "white", linewidth = 0.2) +
  scale_fill_manual(values = warna_perubahan, drop = FALSE) +
  theme_minimal() +
  labs(
    title = "Zoning Effect - Kemiskinan",
    subtitle = "Chicago Sides dibandingkan Zona Alternatif",
    fill = "Arah Perubahan"
  )

# Peta perubahan kategori kejahatan properti
ggplot(peta_zoning_effect) +
  geom_sf(aes(fill = Arah_Crime), color = "white", linewidth = 0.2) +
  scale_fill_manual(values = warna_perubahan, drop = FALSE) +
  theme_minimal() +
  labs(
    title = "Zoning Effect - Kejahatan Properti",
    subtitle = "Chicago Sides dibandingkan Zona Alternatif",
    fill = "Arah Perubahan"
  )


# ============================================================
# 34B. PETA PERUBAHAN KATEGORI ZONING EFFECT - SKATER
# ============================================================

warna_perubahan <- c(
  "Tetap" = "steelblue",
  "Naik" = "darkgreen",
  "Turun" = "red"
)

# Peta perubahan kategori kemiskinan
print(ggplot(peta_zoning_effect_skater) +
  geom_sf(aes(fill = Arah_Pov), color = "white", linewidth = 0.2) +
  scale_fill_manual(values = warna_perubahan, drop = FALSE) +
  theme_minimal() +
  labs(
    title = "Zoning Effect 2 (SKATER) - Kemiskinan",
    subtitle = "Chicago Sides dibandingkan Zona SKATER",
    fill = "Arah Perubahan"
  ))

# Peta perubahan kategori kejahatan properti
print(ggplot(peta_zoning_effect_skater) +
  geom_sf(aes(fill = Arah_Crime), color = "white", linewidth = 0.2) +
  scale_fill_manual(values = warna_perubahan, drop = FALSE) +
  theme_minimal() +
  labs(
    title = "Zoning Effect 2 (SKATER) - Kejahatan Properti",
    subtitle = "Chicago Sides dibandingkan Zona SKATER",
    fill = "Arah Perubahan"
  ))


# ============================================================
# 35. RINGKASAN PERUBAHAN KATEGORI DRASTIS
# ============================================================

ringkasan_dramatis <- peta_zoning_effect %>%
  st_drop_geometry() %>%
  summarise(
    Pov_Turun_Drastis = sum(Selisih_Pov <= -2, na.rm = TRUE),
    Pov_Naik_Drastis = sum(Selisih_Pov >= 2, na.rm = TRUE),
    Crime_Turun_Drastis = sum(Selisih_Crime <= -2, na.rm = TRUE),
    Crime_Naik_Drastis = sum(Selisih_Crime >= 2, na.rm = TRUE)
  )

print(ringkasan_dramatis)


# ============================================================
# 35B. RINGKASAN PERUBAHAN KATEGORI DRASTIS - SKATER
# ============================================================

ringkasan_dramatis_skater <- peta_zoning_effect_skater %>%
  st_drop_geometry() %>%
  summarise(
    Pov_Turun_Drastis = sum(Selisih_Pov <= -2, na.rm = TRUE),
    Pov_Naik_Drastis = sum(Selisih_Pov >= 2, na.rm = TRUE),
    Crime_Turun_Drastis = sum(Selisih_Crime <= -2, na.rm = TRUE),
    Crime_Naik_Drastis = sum(Selisih_Crime >= 2, na.rm = TRUE)
  )

print(ringkasan_dramatis_skater)


# ============================================================
# 36. PERBANDINGAN AKHIR: 1 SCALE EFFECT DAN 2 ZONING EFFECT
# ============================================================
# Chicago Sides adalah baseline untuk kedua zoning effect.
ringkas_skema <- function(peta, nama, mp, mc) {
  data.frame(Skema = nama, Jumlah_Zona = nrow(peta),
    Pearson = cor(peta$Pov185_mean, peta$PropCrime_mean),
    Spearman = cor(peta$Pov185_mean, peta$PropCrime_mean, method = "spearman"),
    Moran_Pov = unname(mp$estimate[1]), Pvalue_Pov = mp$p.value,
    Moran_Crime = unname(mc$estimate[1]), Pvalue_Crime = mc$p.value,
    Mean_Pov = mean(peta$Pov185_mean), SD_Pov = sd(peta$Pov185_mean),
    CV_Pov = sd(peta$Pov185_mean) / mean(peta$Pov185_mean) * 100,
    Mean_Crime = mean(peta$PropCrime_mean), SD_Crime = sd(peta$PropCrime_mean),
    CV_Crime = sd(peta$PropCrime_mean) / mean(peta$PropCrime_mean) * 100)
}
tabel_dua_zoning <- bind_rows(
  ringkas_skema(peta_maup_side, "Chicago Sides", moran_side_pov, moran_side_crime),
  ringkas_skema(peta_zona_alt, "Random Region Growing", moran_alt_pov, moran_alt_crime),
  ringkas_skema(peta_zona_alt_skater, "SKATER", moran_alt_pov_skater, moran_alt_crime_skater))
print(tabel_dua_zoning)
tabel_perubahan_dua_zoning <- bind_rows(
  mutate(hasil_zoning_pov, Metode = "Random Region Growing", Variabel = "Kemiskinan"),
  mutate(hasil_zoning_crime, Metode = "Random Region Growing", Variabel = "Kejahatan properti"),
  mutate(hasil_zoning_pov_skater, Metode = "SKATER", Variabel = "Kemiskinan"),
  mutate(hasil_zoning_crime_skater, Metode = "SKATER", Variabel = "Kejahatan properti")) %>%
  select(Metode, Variabel, everything())
print(tabel_perubahan_dua_zoning)
print(bind_rows(mutate(ringkasan_dramatis, Metode = "Random Region Growing"),
                mutate(ringkasan_dramatis_skater, Metode = "SKATER")))
# Ringkasan tiga perbandingan dengan baseline yang tepat.
stat_mikro_akhir <- ringkas_skema(
  peta_merged %>% mutate(Pov185_mean = Pov185P, PropCrime_mean = PropCrRt),
  "77 Community Areas", moran_pov, moran_crime)
tabel_akhir_maup <- bind_rows(stat_mikro_akhir, tabel_dua_zoning)
print(tabel_akhir_maup)
metrik <- c("Pearson", "Spearman", "Moran_Pov", "Moran_Crime", "SD_Pov", "SD_Crime", "CV_Pov", "CV_Crime")
selisih_skema <- function(a, b, nama) {
  data.frame(Analisis = nama, Statistik = metrik,
    Sebelum = as.numeric(unlist(tabel_akhir_maup[a, metrik])),
    Sesudah = as.numeric(unlist(tabel_akhir_maup[b, metrik]))) %>%
    mutate(Selisih = Sesudah - Sebelum)
}
tabel_selisih_maup <- bind_rows(
  selisih_skema(1, 2, "Scale Effect"),
  selisih_skema(2, 3, "Zoning Effect 1 - Random"),
  selisih_skema(2, 4, "Zoning Effect 2 - SKATER"))
print(tabel_selisih_maup)
stopifnot(sum(transisi_pov) == 77, sum(transisi_crime) == 77,
          sum(transisi_pov_skater) == 77, sum(transisi_crime_skater) == 77)
# Perubahan kategori bukan perubahan kondisi aktual.
# SKATER menggunakan atribut penelitian untuk membentuk zona; interpretasi
# perbedaan harus mempertimbangkan bahwa zona dibentuk dari atribut tersebut.
# ============================================================
# AKHIR ANALISIS: SCALE EFFECT DAN DUA ZONING EFFECT
# ============================================================

# ============================================================
# 37. UJI SENSITIVITAS BOBOT SPASIAL: EMPAT KONFIGURASI
# ============================================================
# Bagian 1-36 dipertahankan. Tidak membentuk ulang zona.
# Queen yang sudah digunakan dipakai kembali, bukan dihitung ulang.
# Rook dan KNN4 tambahan hanya untuk tiga konfigurasi makro.
# KNN simetris, sama dengan pengaturan pada skala mikro.

skema_lengkap <- list(
  Mikro = peta_merged %>% mutate(Pov_Analisis = Pov185P, Crime_Analisis = PropCrRt),
  Chicago_Sides = peta_maup_side %>% mutate(Pov_Analisis = Pov185_mean, Crime_Analisis = PropCrime_mean),
  Random = peta_zona_alt %>% mutate(Pov_Analisis = Pov185_mean, Crime_Analisis = PropCrime_mean),
  SKATER = peta_zona_alt_skater %>% mutate(Pov_Analisis = Pov185_mean, Crime_Analisis = PropCrime_mean)
)

buat_bobot_tambahan <- function(peta, queen_asli) {
  nb_rook_baru <- poly2nb(peta, queen = FALSE)
  # Proyeksi hanya pada salinan untuk menghitung jarak KNN.
  titik <- st_point_on_surface(st_geometry(st_transform(peta, 26916)))
  xy <- st_coordinates(titik)
  nb_knn_baru <- knn2nb(knearneigh(xy, k = 4), sym = TRUE)
  list(Queen = queen_asli,
       Rook = nb2listw(nb_rook_baru, style = "W", zero.policy = TRUE),
       kNN4 = nb2listw(nb_knn_baru, style = "W", zero.policy = TRUE))
}

bobot_lengkap <- list(
  Mikro = daftar_bobot,
  Chicago_Sides = buat_bobot_tambahan(skema_lengkap$Chicago_Sides, bobot_side),
  Random = buat_bobot_tambahan(skema_lengkap$Random, bobot_alt),
  SKATER = buat_bobot_tambahan(skema_lengkap$SKATER, bobot_alt_skater)
)

# Jika suatu bobot tidak dapat diuji (misalnya tanpa hubungan atau
# varians nol), laporkan NA beserta alasannya, bukan hasil buatan.
ringkas_moran_tambahan <- function(x, w) {
  if (sum(card(w$neighbours) > 0) < 4 || !is.finite(sd(x)) || sd(x) == 0) {
    return(data.frame(Moran_I = NA_real_, P_value = NA_real_,
                      Catatan = "Unit bertetangga atau variasi tidak mencukupi"))
  }
  tryCatch({
    m <- moran.test(x, w, zero.policy = TRUE)
    data.frame(Moran_I = unname(m$estimate[1]), P_value = m$p.value,
               Catatan = if (is.finite(m$p.value)) "" else "P-value tidak terdefinisi")
  }, error = function(e) data.frame(Moran_I = NA_real_, P_value = NA_real_,
                                    Catatan = conditionMessage(e)))
}

variabel_lengkap <- c(Kemiskinan = "Pov_Analisis", Kejahatan_Properti = "Crime_Analisis")
hasil_moran_lengkap <- list()
for (s in names(skema_lengkap)) {
  for (b in names(bobot_lengkap[[s]])) {
    w <- bobot_lengkap[[s]][[b]]
    for (v in names(variabel_lengkap)) {
      x <- skema_lengkap[[s]][[variabel_lengkap[[v]]]]
      h <- ringkas_moran_tambahan(x, w)
      hasil_moran_lengkap[[length(hasil_moran_lengkap) + 1L]] <- cbind(
        data.frame(Skema = s, Bobot = b, Variabel = v,
                   Jumlah_Wilayah = length(x), Tanpa_Tetangga = sum(card(w$neighbours) == 0)), h)
    }
  }
}
tabel_moran_lengkap <- bind_rows(hasil_moran_lengkap) %>%
  mutate(Signifikansi = case_when(is.na(P_value) ~ "Tidak dapat diuji",
                                  P_value < 0.05 ~ "Signifikan", TRUE ~ "Tidak signifikan"))
print(tabel_moran_lengkap)
# P-value satu arah (autokorelasi positif), sama dengan analisis asli.
# Selisih antar skema dihitung pada jenis bobot dan variabel yang sama.
selisih_moran_bobot <- function(a, b, nama) {
  x <- tabel_moran_lengkap %>% filter(Skema == a) %>%
    select(Bobot, Variabel, Moran_A = Moran_I, P_A = P_value)
  y <- tabel_moran_lengkap %>% filter(Skema == b) %>%
    select(Bobot, Variabel, Moran_B = Moran_I, P_B = P_value)
  left_join(x, y, by = c("Bobot", "Variabel")) %>%
    mutate(Analisis = nama, Selisih = Moran_B - Moran_A) %>%
    select(Analisis, everything())
}
tabel_selisih_moran_bobot <- bind_rows(
  selisih_moran_bobot("Mikro", "Chicago_Sides", "Scale Effect"),
  selisih_moran_bobot("Chicago_Sides", "Random", "Zoning Effect 1"),
  selisih_moran_bobot("Chicago_Sides", "SKATER", "Zoning Effect 2"))
print(tabel_selisih_moran_bobot)

print(ggplot(tabel_moran_lengkap, aes(x = Skema, y = Moran_I, fill = Bobot)) +
        geom_col(position = "dodge", na.rm = TRUE) + facet_wrap(~Variabel) +
        geom_hline(yintercept = 0, colour = "grey50") + theme_minimal() +
        theme(axis.text.x = element_text(angle = 25, hjust = 1)) +
        labs(title = "Sensitivitas Global Moran's I", x = "Konfigurasi", y = "Moran's I"))

# ============================================================
# 38. LISA EMPAT KONFIGURASI: RAW DAN BENJAMINI-HOCHBERG
# ============================================================
# Hasil awal tidak ditimpa. BH dihitung per skema, bobot, variabel.
# Untuk unit tanpa tetangga atau hasil tidak terdefinisi, kategori
# dipisahkan sebagai Tidak dapat diuji, bukan Tidak Signifikan.
level_lisa_lengkap <- c("High-High", "Low-Low", "High-Low", "Low-High",
                        "Tidak Signifikan", "Tidak dapat diuji")
warna_lisa_lengkap <- c(warna_lisa, "Tidak dapat diuji" = "grey40")

lisa_tambahan <- function(x, w) {
  n <- length(x)
  p <- rep(NA_real_, n)
  I <- rep(NA_real_, n)
  z <- rep(NA_real_, n)
  lag_z <- rep(NA_real_, n)
  catatan <- ""
  if (is.finite(sd(x)) && sd(x) > 0 && sum(card(w$neighbours) > 0) >= 3) {
    m <- tryCatch(localmoran(x, w, zero.policy = TRUE), error = function(e) e)
    if (!inherits(m, "error")) {
      # P-value dua arah dari localmoran, seperti fungsi asli.
      kolom_p <- grep("^Pr\\(", colnames(m))
      if (length(kolom_p) > 0L) {
        p <- m[, kolom_p[1L]]
        I <- m[, 1L]
        z <- as.numeric(scale(x))
        lag_z <- as.numeric(lag.listw(w, z, zero.policy = TRUE))
      } else catatan <- "Kolom p-value tidak ditemukan"
    } else catatan <- conditionMessage(m)
  } else catatan <- "Variasi atau unit bertetangga tidak mencukupi"
  valid <- card(w$neighbours) > 0 & is.finite(p) & is.finite(I) &
    is.finite(z) & is.finite(lag_z)
  p[!valid] <- NA_real_
  I[!valid] <- NA_real_
  p_bh <- rep(NA_real_, n)
  p_bh[valid] <- p.adjust(p[valid], method = "BH")
  klasifikasi <- function(pakai_p) {
    k <- rep("Tidak dapat diuji", n)
    k[valid] <- "Tidak Signifikan"
    signif <- which(valid & !is.na(pakai_p) & pakai_p < 0.05)
    k[signif[z[signif] > 0 & lag_z[signif] > 0]] <- "High-High"
    k[signif[z[signif] < 0 & lag_z[signif] < 0]] <- "Low-Low"
    k[signif[z[signif] > 0 & lag_z[signif] < 0]] <- "High-Low"
    k[signif[z[signif] < 0 & lag_z[signif] > 0]] <- "Low-High"
    factor(k, levels = level_lisa_lengkap)
  }
  data.frame(Local_I = I, P_raw = p, P_BH = p_bh,
             Raw = klasifikasi(p), BH = klasifikasi(p_bh), Catatan = catatan)
}

hasil_lisa_lengkap <- list()
peta_lisa_lengkap <- list()
ringkasan_lisa_lengkap <- list()
for (s in names(skema_lengkap)) {
  for (b in names(bobot_lengkap[[s]])) {
    for (v in names(variabel_lengkap)) {
      peta <- skema_lengkap[[s]]
      h <- lisa_tambahan(peta[[variabel_lengkap[[v]]]], bobot_lengkap[[s]][[b]])
      id_col <- switch(s, Mikro = "ComAreaID", Chicago_Sides = "Side",
                       Random = "Zona_Alternatif", SKATER = "Zona_SKATER")
      kunci <- paste(s, b, v, sep = "_")
      hasil_lisa_lengkap[[kunci]] <- cbind(data.frame(Skema = s, Bobot = b, Variabel = v,
                                                      Wilayah = as.character(peta[[id_col]])), h)
      for (m in c("Raw", "BH")) {
        hitung <- table(h[[m]])
        ringkasan_lisa_lengkap[[length(ringkasan_lisa_lengkap) + 1L]] <-
          data.frame(Skema = s, Bobot = b, Variabel = v, Koreksi = m,
                     Kategori = names(hitung), Jumlah = as.integer(hitung),
                     Persentase = as.integer(hitung) / nrow(peta) * 100)
      }
      # Peta tambahan menggunakan BH secara konsisten. Peta raw lama tetap ada.
      peta$Kategori_LISA_BH <- h$BH
      peta_lisa_lengkap[[kunci]] <- ggplot(peta) +
        geom_sf(aes(fill = Kategori_LISA_BH), color = "white", linewidth = 0.2) +
        scale_fill_manual(values = warna_lisa_lengkap, drop = FALSE) + theme_minimal() +
        labs(title = paste("LISA BH -", v), subtitle = paste(s, "|", b), fill = "Kategori")
      # Peta disimpan sebagai objek; tampilkan jika diperlukan.
    }
  }
}
tabel_lisa_detail <- bind_rows(hasil_lisa_lengkap)
tabel_lisa_lengkap <- bind_rows(ringkasan_lisa_lengkap)
print(tabel_lisa_lengkap)
tabel_lisa_signifikan <- tabel_lisa_lengkap %>%
  group_by(Skema, Bobot, Variabel, Koreksi) %>%
  summarise(Total = sum(Jumlah),
            Signifikan = sum(Jumlah[Kategori %in% level_lisa_lengkap[1:4]]),
            Tidak_Dapat_Diuji = sum(Jumlah[Kategori == "Tidak dapat diuji"]),
            Persen_Signifikan = 100 * Signifikan / Total, .groups = "drop")
print(tabel_lisa_signifikan)
# Bandingkan persentase, bukan hanya jumlah klaster, karena n = 77 vs 9.
# LISA pada sembilan wilayah bersifat eksploratif.

# ============================================================
# 39. TRANSISI KATEGORI SCALE EFFECT (MIKRO KE CHICAGO SIDES)
# ============================================================
# Menggunakan baseline kuartil mikro dan agregat Side yang sudah ada.
peta_scale_tambahan <- peta_merged %>%
  left_join(nilai_side, by = "Side") %>%
  mutate(Kat_Pov_Side = kategori_kuartil(Pov_Side, q_pov),
         Kat_Crime_Side = kategori_kuartil(Crime_Side, q_crime),
         Selisih_Pov = match(as.character(Kat_Pov_Side), urutan_kategori) -
           match(as.character(Kat_Pov_Mikro), urutan_kategori),
         Selisih_Crime = match(as.character(Kat_Crime_Side), urutan_kategori) -
           match(as.character(Kat_Crime_Mikro), urutan_kategori),
         Arah_Pov = case_when(Selisih_Pov == 0 ~ "Tetap", Selisih_Pov > 0 ~ "Naik", Selisih_Pov < 0 ~ "Turun"),
         Arah_Crime = case_when(Selisih_Crime == 0 ~ "Tetap", Selisih_Crime > 0 ~ "Naik", Selisih_Crime < 0 ~ "Turun"))
transisi_scale_pov <- table(Sebelum = factor(peta_scale_tambahan$Kat_Pov_Mikro, levels = urutan_kategori),
                            Sesudah = factor(peta_scale_tambahan$Kat_Pov_Side, levels = urutan_kategori))
transisi_scale_crime <- table(Sebelum = factor(peta_scale_tambahan$Kat_Crime_Mikro, levels = urutan_kategori),
                              Sesudah = factor(peta_scale_tambahan$Kat_Crime_Side, levels = urutan_kategori))
print(transisi_scale_pov)
print(transisi_scale_crime)
stopifnot(sum(transisi_scale_pov) == 77, sum(transisi_scale_crime) == 77)
ringkas_perubahan_scale <- function(x) {
  stopifnot(!anyNA(x))
  data.frame(Total = length(x), Tetap = sum(x == 0), Berubah = sum(x != 0),
             Naik = sum(x > 0), Turun = sum(x < 0),
             Persentase_Tetap = mean(x == 0) * 100,
             Persentase_Berubah = mean(x != 0) * 100,
             Perubahan_Drastis = sum(abs(x) >= 2))
}
hasil_scale_pov <- ringkas_perubahan_scale(peta_scale_tambahan$Selisih_Pov)
hasil_scale_crime <- ringkas_perubahan_scale(peta_scale_tambahan$Selisih_Crime)
print(hasil_scale_pov)
print(hasil_scale_crime)
ringkasan_dramatis_scale <- data.frame(
  Pov_Turun_Drastis = sum(peta_scale_tambahan$Selisih_Pov <= -2),
  Pov_Naik_Drastis = sum(peta_scale_tambahan$Selisih_Pov >= 2),
  Crime_Turun_Drastis = sum(peta_scale_tambahan$Selisih_Crime <= -2),
  Crime_Naik_Drastis = sum(peta_scale_tambahan$Selisih_Crime >= 2))
print(ringkasan_dramatis_scale)
perubahan_scale_pov <- peta_scale_tambahan %>% st_drop_geometry() %>%
  filter(Selisih_Pov != 0) %>% select(ComAreaID, community_excel, Side, Kat_Pov_Mikro, Kat_Pov_Side, Arah_Pov, Selisih_Pov)
perubahan_scale_crime <- peta_scale_tambahan %>% st_drop_geometry() %>%
  filter(Selisih_Crime != 0) %>% select(ComAreaID, community_excel, Side, Kat_Crime_Mikro, Kat_Crime_Side, Arah_Crime, Selisih_Crime)
print(perubahan_scale_pov)
print(perubahan_scale_crime)
print(ggplot(peta_scale_tambahan) + geom_sf(aes(fill = Arah_Pov), color = "white", linewidth = 0.2) +
        scale_fill_manual(values = warna_perubahan, drop = FALSE) + theme_minimal() +
        labs(title = "Scale Effect - Kemiskinan", subtitle = "77 Community Areas vs 9 Chicago Sides", fill = "Arah Perubahan"))
print(ggplot(peta_scale_tambahan) + geom_sf(aes(fill = Arah_Crime), color = "white", linewidth = 0.2) +
        scale_fill_manual(values = warna_perubahan, drop = FALSE) + theme_minimal() +
        labs(title = "Scale Effect - Kejahatan Properti", subtitle = "77 Community Areas vs 9 Chicago Sides", fill = "Arah Perubahan"))
tabel_perubahan_maup_lengkap <- bind_rows(
  mutate(hasil_scale_pov, Metode = "Scale Effect", Variabel = "Kemiskinan"),
  mutate(hasil_scale_crime, Metode = "Scale Effect", Variabel = "Kejahatan properti"),
  tabel_perubahan_dua_zoning) %>% select(Metode, Variabel, everything())
print(tabel_perubahan_maup_lengkap)

# ============================================================
# 40. VARIASI DALAM KELOMPOK KEDUA ZONING
# ============================================================
# SD untuk satu anggota tetap NA; tidak diganti dengan nol.
data_within_lengkap <- peta_merged %>% st_drop_geometry()
within_tambahan <- function(kolom) {
  data_within_lengkap %>% group_by(Zona = .data[[kolom]]) %>%
    summarise(n = n(), Mean_Pov = mean(Pov185P), SD_Pov = sd(Pov185P),
              CV_Pov = if (Mean_Pov == 0) NA_real_ else SD_Pov / Mean_Pov * 100,
              Mean_Crime = mean(PropCrRt), SD_Crime = sd(PropCrRt),
              CV_Crime = if (Mean_Crime == 0) NA_real_ else SD_Crime / Mean_Crime * 100,
              .groups = "drop")
}
variasi_within_random <- within_tambahan("Zona_Alternatif")
variasi_within_skater <- within_tambahan("Zona_SKATER")
print(variasi_within_random)
print(variasi_within_skater)
eta_tambahan <- function(x, kelompok) {
  ss_total <- sum((x - mean(x))^2)
  if (ss_total == 0) return(NA_real_)
  ss_within <- sum((x - ave(x, kelompok, FUN = mean))^2)
  1 - ss_within / ss_total
}
tabel_eta2_lengkap <- data.frame(
  Skema = c("Chicago Sides", "Random Region Growing", "SKATER"),
  Eta2_Pov = c(eta2_pov, eta_tambahan(data_within_lengkap$Pov185P, data_within_lengkap$Zona_Alternatif),
               eta_tambahan(data_within_lengkap$Pov185P, data_within_lengkap$Zona_SKATER)),
  Eta2_Crime = c(eta2_crime, eta_tambahan(data_within_lengkap$PropCrRt, data_within_lengkap$Zona_Alternatif),
                 eta_tambahan(data_within_lengkap$PropCrRt, data_within_lengkap$Zona_SKATER)))
print(tabel_eta2_lengkap)
# Eta squared SKATER merupakan ukuran deskriptif, karena variabel yang
# sama dipakai untuk membentuk zona. Bukan bukti kausal.


# Validasi kelengkapan perbandingan (tidak mengubah hasil awal)
stopifnot(nrow(tabel_moran_lengkap) == 24,
          nrow(tabel_lisa_signifikan) == 48,
          nrow(tabel_perubahan_maup_lengkap) == 6)
# Peta LISA tambahan tersedia dalam peta_lisa_lengkap.
# Contoh: print(peta_lisa_lengkap[["SKATER_Queen_Kemiskinan"]])
# KNN4 lebih padat pada 9 zona; LISA makro bersifat eksploratif.
# Perubahan kategori adalah perubahan representasi, bukan perubahan kondisi aktual.
