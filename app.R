# ============================================================
# DASHBOARD INTERAKTIF ANALISIS SPASIAL CHICAGO
# MAUP: Scale Effect dan Zoning Effect
# Tema warna: pastel tone
# ============================================================

# -------------------------
# 1. PACKAGE
# -------------------------
paket <- c(
  "shiny", "bslib", "htmltools", "sf", "spdep", "readxl", "dplyr",
  "ggplot2", "plotly", "DT", "leaflet", "RColorBrewer", "tidyr"
)

belum <- paket[!vapply(paket, requireNamespace, logical(1), quietly = TRUE)]
if (length(belum) > 0) install.packages(belum)

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(htmltools)
  library(sf)
  library(spdep)
  library(readxl)
  library(dplyr)
  library(ggplot2)
  library(plotly)
  library(DT)
  library(leaflet)
  library(RColorBrewer)
  library(tidyr)
})

# -------------------------
# 2. PATH DATA
# -------------------------
FILE_EXCEL <- "Data/Chicago_ACS2014 (1).xlsx"
FILE_SHP   <- "Data/ComArea_ACS14_f.shp"

if (!file.exists(FILE_EXCEL)) stop("File Excel tidak ditemukan. Periksa FILE_EXCEL.")
if (!file.exists(FILE_SHP)) stop("Shapefile tidak ditemukan. Periksa FILE_SHP.")

# -------------------------
# 3. PALET WARNA PASTEL
# -------------------------
warna <- list(
  bg            = "#F4E279",
  bg2           = "#D2DB98",
  card          = "#FFFFFF",
  card2         = "#F4E279",
  mint          = "#90AD6B",
  mint2         = "#D2DB98",
  blue          = "#A0AEDF",
  peach         = "#F8B8B9",
  beige         = "#F4E279",
  pink          = "#F8B8B9",
  mauve         = "#CCB5D5",
  purple        = "#CCB5D5",
  electric_blue = "#A0AEDF",
  vivid_pink    = "#F8B8B9",
  vivid_teal    = "#90AD6B",
  vivid_coral   = "#F8B8B9",
  vivid_violet  = "#CCB5D5",
  text          = "#173F3B",
  text_soft     = "#90AD6B",
  border        = "#D2DB98"
)

pal_cont <- colorNumeric(
  palette = c(warna$blue, warna$mint, warna$mauve, warna$beige, warna$pink),
  domain = NULL
)

pal_lisa <- c(
  "High-High" = "#D33243",
  "Low-Low" = "#3B9890",
  "High-Low" = "#A9BF53",
  "Low-High" = "#7C428C",
  "Tidak Signifikan" = "#B0D5E8"
)

pal_kuartil <- c(
  "Rendah" = "#B0D5E8",
  "Sedang" = "#A0D8CD",
  "Tinggi" = "#A9BF53",
  "Sangat Tinggi" = "#D33243"
)

# -------------------------
# 4-14. ANALISIS SPASIAL (OUTPUT TERBARU)
# -------------------------
# ANALISIS TERBARU (sesuai OUTPUT ANALISIS SPASIAL CHICAGO(2))
# Tidak membaca cache lama: hasil dihitung dari Excel dan shapefile yang sama.
sf::sf_use_s2(TRUE)
chicago_data <- readxl::read_excel(FILE_EXCEL)
peta_chicago <- sf::st_read(FILE_SHP, quiet = TRUE)
stopifnot(nrow(chicago_data)==77, nrow(peta_chicago)==77,
          !anyDuplicated(chicago_data$ComAreaID), !anyDuplicated(peta_chicago$ComAreaID),
          setequal(chicago_data$ComAreaID,peta_chicago$ComAreaID))
peta_merged <- peta_chicago %>% select(-any_of(c("Pov185P","PropCrRt"))) %>%
  left_join(chicago_data %>% select(ComAreaID,community,Pov185P,PropCrRt),
            by="ComAreaID", suffix=c("_peta","_excel"))
stopifnot(nrow(peta_merged)==77, !anyNA(peta_merged$Pov185P), !anyNA(peta_merged$PropCrRt),
          all(is.finite(peta_merged$Pov185 / peta_merged$PPop14)),
          all(is.finite(peta_merged$Property_C / peta_merged$Pop2014)))
peta_merged$community <- peta_merged$community_excel
# Queen dihitung pada geometri asli, seperti output; bukan geometri tampilan.
tetangga <- spdep::poly2nb(peta_merged, queen=TRUE)
bobot_spasial <- nb2listw(tetangga, style="W")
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


stopifnot(!anyNA(peta_merged$Side), n_distinct(peta_merged$Side)==9)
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


stopifnot(nrow(peta_merged) == 77, !anyNA(peta_merged$Side),
          n_distinct(peta_merged$Side) == 9)
data_skater <- peta_merged %>%
  st_drop_geometry() %>%
  select(Pov185P, PropCrRt)
data_skater_std <- as.data.frame(scale(data_skater))
stopifnot(all(is.finite(as.matrix(data_skater_std))))
tetangga_skater <- tetangga
stopifnot(length(tetangga_skater) == 77,
          all(spdep::card(tetangga_skater) > 0),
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

stopifnot(n_distinct(peta_merged$Zona_Alternatif)==9, !anyNA(peta_merged$Zona_Alternatif))
# Agregasi rasio: jumlah pembilang / jumlah penyebut, bukan mean rasio mikro.
agregasi <- function(kolom) {
  peta_merged %>% group_by(.data[[kolom]]) %>% summarise(
    n_area=n(), Pov185_mean=sum(Pov185,na.rm=TRUE)/sum(PPop14,na.rm=TRUE)*100,
    PropCrime_mean=sum(Property_C,na.rm=TRUE)/sum(Pop2014,na.rm=TRUE),
    geometry=st_union(geometry), .groups="drop")
}
peta_side <- agregasi("Side")
peta_zona <- agregasi("Zona_Alternatif")
peta_skater <- agregasi("Zona_SKATER")
stopifnot(all(vapply(list(peta_side,peta_zona,peta_skater),function(x) nrow(x)==9 && sum(x$n_area)==77,logical(1))))
urutan_kategori <- c("Rendah","Sedang","Tinggi","Sangat Tinggi")
q_pov <- quantile(peta_merged$Pov185P,c(.25,.5,.75))
q_crime <- quantile(peta_merged$PropCrRt,c(.25,.5,.75))
kategori_kuartil <- function(x,q) cut(x,c(-Inf,q,Inf),labels=urutan_kategori,include.lowest=TRUE,ordered_result=TRUE)
label_skema <- c(Mikro="77 Community Areas",Chicago_Sides="Chicago Sides",Random="Random Region Growing",SKATER="SKATER")
kolom_id <- c(Mikro="community",Chicago_Sides="Side",Random="Zona_Alternatif",SKATER="Zona_SKATER")
siapkan <- function(peta,pov,crime,id) {
  peta$Pov_Analisis <- peta[[pov]]; peta$Crime_Analisis <- peta[[crime]]
  peta$Wilayah <- as.character(peta[[id]])
  peta$Kat_Pov <- kategori_kuartil(peta$Pov_Analisis,q_pov)
  peta$Kat_Crime <- kategori_kuartil(peta$Crime_Analisis,q_crime)
  peta
}
skema_lengkap <- list(Mikro=siapkan(peta_merged,"Pov185P","PropCrRt","community"),
                      Chicago_Sides=siapkan(peta_side,"Pov185_mean","PropCrime_mean","Side"),
                      Random=siapkan(peta_zona,"Pov185_mean","PropCrime_mean","Zona_Alternatif"),
                      SKATER=siapkan(peta_skater,"Pov185_mean","PropCrime_mean","Zona_SKATER"))
buat_bobot <- function(peta,queen_asli=NULL) {
  if(is.null(queen_asli)) queen_asli <- nb2listw(poly2nb(peta,queen=TRUE),style="W",zero.policy=TRUE)
  rook <- poly2nb(peta,queen=FALSE)
  titik <- st_point_on_surface(st_geometry(st_transform(peta,26916)))
  knn <- knn2nb(knearneigh(st_coordinates(titik),k=4),sym=TRUE)
  list(Queen=queen_asli,Rook=nb2listw(rook,style="W",zero.policy=TRUE),kNN4=nb2listw(knn,style="W",zero.policy=TRUE))
}
bobot_lengkap <- lapply(skema_lengkap,buat_bobot)
bobot_lengkap$Mikro$Queen <- bobot_spasial
variabel_lengkap <- c(Kemiskinan="Pov_Analisis","Kejahatan Properti"="Crime_Analisis")
level_lisa_lengkap <- c(names(pal_lisa),"Tidak dapat diuji")
pal_lisa <- c(pal_lisa,"Tidak dapat diuji"="#666666")
lisa_tambahan <- function(x, w) {
  n <- length(x)
  p <- rep(NA_real_, n)
  I <- rep(NA_real_, n)
  z <- rep(NA_real_, n)
  lag_z <- rep(NA_real_, n)
  catatan <- ""
  if (is.finite(sd(x)) && sd(x) > 0 && sum(spdep::card(w$neighbours) > 0) >= 3) {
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
  valid <- spdep::card(w$neighbours) > 0 & is.finite(p) & is.finite(I) &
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


ringkas_moran <- function(x,w) {
  if (sum(spdep::card(w$neighbours)>0)<4 || !is.finite(sd(x)) || sd(x)==0) return(data.frame(Moran_I=NA_real_,P_value=NA_real_,Catatan="Unit bertetangga atau variasi tidak mencukupi"))
  tryCatch({m <- moran.test(x,w,zero.policy=TRUE); data.frame(Moran_I=unname(m$estimate[1]),P_value=m$p.value,Catatan=if(is.finite(m$p.value)) "" else "P-value tidak terdefinisi")},
           error=function(e) data.frame(Moran_I=NA_real_,P_value=NA_real_,Catatan=conditionMessage(e)))
}
hasil_lisa <- list(); hasil_moran <- list(); ringkasan_lisa <- list()
for(s in names(skema_lengkap)) for(b in names(bobot_lengkap[[s]])) for(v in names(variabel_lengkap)) {
  d <- skema_lengkap[[s]]; w <- bobot_lengkap[[s]][[b]]; x <- d[[variabel_lengkap[[v]]]]
  k <- paste(s,b,v,sep="|"); h <- lisa_tambahan(x,w); hasil_lisa[[k]] <- h
  hasil_moran[[k]] <- cbind(data.frame(Skema=s,Bobot=b,Variabel=v,Jumlah_Wilayah=length(x),Tanpa_Tetangga=sum(spdep::card(w$neighbours)==0)),ringkas_moran(x,w))
  for(m in c("Raw","BH")) {
    t <- table(h[[m]])
    ringkasan_lisa[[paste(k,m)]] <- data.frame(Skema=s,Bobot=b,Variabel=v,Koreksi=m,Kategori=names(t),Jumlah=as.integer(t),Persentase=100*as.integer(t)/nrow(d))
  }
}
tabel_moran_lengkap <- bind_rows(hasil_moran) %>% mutate(Signifikansi=case_when(is.na(P_value)~"Tidak dapat diuji",P_value<.05~"Signifikan",TRUE~"Tidak signifikan"))
tabel_lisa_lengkap <- bind_rows(ringkasan_lisa)
tabel_lisa_signifikan <- tabel_lisa_lengkap %>% group_by(Skema,Bobot,Variabel,Koreksi) %>% summarise(Total=sum(Jumlah),Signifikan=sum(Jumlah[Kategori %in% level_lisa_lengkap[1:4]]),Tidak_Dapat_Diuji=sum(Jumlah[Kategori=="Tidak dapat diuji"]),Persen_Signifikan=100*Signifikan/Total,.groups="drop")
ringkasan_skala <- bind_rows(lapply(names(skema_lengkap),function(s){
  d<-skema_lengkap[[s]]; x<-d$Pov_Analisis; y<-d$Crime_Analisis
  m<-tabel_moran_lengkap %>% filter(Skema==s,Bobot=="Queen")
  data.frame(Skema=s,Skala=unname(label_skema[s]),Jumlah_Zona=nrow(d),Korelasi=cor(x,y),Spearman=cor(x,y,method="spearman"),Moran_Pov=m$Moran_I[m$Variabel=="Kemiskinan"],P_Pov=m$P_value[m$Variabel=="Kemiskinan"],Moran_Crime=m$Moran_I[m$Variabel=="Kejahatan Properti"],P_Crime=m$P_value[m$Variabel=="Kejahatan Properti"],Mean_Pov=mean(x),SD_Pov=sd(x),CV_Pov=100*sd(x)/mean(x),Range_Pov=diff(range(x)),Mean_Crime=mean(y),SD_Crime=sd(y),CV_Crime=100*sd(y)/mean(y),Range_Crime=diff(range(y)))
}))
# Semua transisi ditelusuri kembali ke 77 Community Areas.
perbandingan <- list(Scale=list(a="Mikro",b="Chicago_Sides",nama="Scale Effect"),Random=list(a="Chicago_Sides",b="Random",nama="Zoning Effect 1 - Random"),SKATER=list(a="Chicago_Sides",b="SKATER",nama="Zoning Effect 2 - SKATER"))
ke_mikro <- function(s,v) {
  d<-skema_lengkap[[s]]
  if(s=="Mikro") return(d[[v]])
  d[[v]][match(as.character(peta_merged[[kolom_id[[s]]]]),d$Wilayah)]
}
perubahan <- list(); ringkasan_perubahan <- list(); transisi <- list(); selisih_stat <- list(); selisih_bobot <- list()
for(n in names(perbandingan)) {
  a<-perbandingan[[n]]$a; b<-perbandingan[[n]]$b
  for(v in names(variabel_lengkap)) {
    q<-if(v=="Kemiskinan") q_pov else q_crime
    x<-ke_mikro(a,variabel_lengkap[[v]]); y<-ke_mikro(b,variabel_lengkap[[v]])
    d<-peta_merged[,c("ComAreaID","community","Side","Zona_Alternatif","Zona_SKATER")]
    d$Nilai_Sebelum<-x; d$Nilai_Sesudah<-y; d$Sebelum<-kategori_kuartil(x,q); d$Sesudah<-kategori_kuartil(y,q)
    d$Selisih<-as.integer(d$Sesudah)-as.integer(d$Sebelum); d$Arah<-ifelse(d$Selisih>0,"Naik",ifelse(d$Selisih<0,"Turun","Tetap"))
    stopifnot(!anyNA(d$Selisih)); k<-paste(n,v,sep="|"); perubahan[[k]]<-d
    transisi[[k]]<-as.data.frame.matrix(table(Sebelum=d$Sebelum,Sesudah=d$Sesudah))
    ringkasan_perubahan[[k]]<-data.frame(Metode=n,Variabel=v,Total=nrow(d),Tetap=sum(d$Selisih==0),Berubah=sum(d$Selisih!=0),Naik=sum(d$Selisih>0),Turun=sum(d$Selisih<0),Persentase_Tetap=mean(d$Selisih==0)*100,Persentase_Berubah=mean(d$Selisih!=0)*100,Perubahan_Drastis=sum(abs(d$Selisih)>=2),Naik_Drastis=sum(d$Selisih>=2),Turun_Drastis=sum(d$Selisih<=-2))
  }
  metrik<-c("Korelasi","Spearman","Moran_Pov","Moran_Crime","SD_Pov","SD_Crime","CV_Pov","CV_Crime")
  aa<-as.numeric(unlist(ringkasan_skala[ringkasan_skala$Skema==a,metrik])); bb<-as.numeric(unlist(ringkasan_skala[ringkasan_skala$Skema==b,metrik])); selisih_stat[[n]]<-data.frame(Analisis=perbandingan[[n]]$nama,Statistik=metrik,Sebelum=aa,Sesudah=bb,Selisih=bb-aa)
  aa<-tabel_moran_lengkap %>% filter(Skema==a) %>% select(Bobot,Variabel,Moran_A=Moran_I,P_A=P_value)
  bb<-tabel_moran_lengkap %>% filter(Skema==b) %>% select(Bobot,Variabel,Moran_B=Moran_I,P_B=P_value)
  selisih_bobot[[n]]<-left_join(aa,bb,by=c("Bobot","Variabel")) %>% mutate(Analisis=perbandingan[[n]]$nama,Selisih=Moran_B-Moran_A)
}
tabel_perubahan <- bind_rows(ringkasan_perubahan)
tabel_selisih <- bind_rows(selisih_stat); tabel_selisih_bobot <- bind_rows(selisih_bobot)
eta <- function(x,g) 1-sum((x-ave(x,g,FUN=mean))^2)/sum((x-mean(x))^2)
within <- list(); eta2 <- list()
for(s in c("Chicago_Sides","Random","SKATER")) {
  g<-peta_merged[[kolom_id[[s]]]]
  within[[s]]<-st_drop_geometry(peta_merged) %>% group_by(Kelompok=.data[[kolom_id[[s]]]]) %>% summarise(n=n(),Mean_Pov=mean(Pov185P),SD_Pov=sd(Pov185P),CV_Pov=100*SD_Pov/Mean_Pov,Mean_Crime=mean(PropCrRt),SD_Crime=sd(PropCrRt),CV_Crime=100*SD_Crime/Mean_Crime,.groups="drop")
  eta2[[s]]<-data.frame(Skema=label_skema[[s]],Eta2_Pov=eta(peta_merged$Pov185P,g),Eta2_Crime=eta(peta_merged$PropCrRt,g))
}
tabel_eta2 <- bind_rows(eta2)
stopifnot(nrow(tabel_moran_lengkap)==24,nrow(tabel_lisa_signifikan)==48,nrow(tabel_perubahan)==6)
# Pembanding dari output dokumen, bukan angka yang dipaksakan ke grafik.
ref <- data.frame(Skema=names(skema_lengkap),Pearson=c(.2372055,-.3073224,.6921157,-.1539499),Spearman=c(.44011094,.03333333,.65,.08333333),Moran_Pov=c(.51628973,.03129473,.23459744,.39803524),Moran_Crime=c(.4228329,.1655797,.3686881,.1451879))
cek_output <- data.frame(Skema=ref$Skema,Selisih_Pearson=ringkasan_skala$Korelasi-ref$Pearson,Selisih_Spearman=ringkasan_skala$Spearman-ref$Spearman,Selisih_Moran_Pov=ringkasan_skala$Moran_Pov-ref$Moran_Pov,Selisih_Moran_Crime=ringkasan_skala$Moran_Crime-ref$Moran_Crime)
cocok <- isTRUE(all(abs(as.matrix(cek_output[,-1]))<1e-5)) && identical(as.integer(tabel_perubahan$Berubah),c(48L,48L,22L,33L,36L,54L)) && identical(as.integer(table(peta_merged$Zona_Alternatif)),c(8L,1L,9L,22L,1L,1L,7L,3L,25L)) && identical(as.integer(table(peta_merged$Zona_SKATER)),c(24L,14L,8L,1L,4L,3L,4L,17L,2L))
# Penyederhanaan hanya untuk tampilan.
sederhana <- function(x) st_transform(st_simplify(st_transform(st_make_valid(x),3435),dTolerance=30,preserveTopology=TRUE),4326)
peta_tampil <- lapply(skema_lengkap,sederhana)
peta_perubahan_tampil <- lapply(perubahan,sederhana)
fmt_num <- function(x,d=4) format(round(x,d),nsmall=d,decimal.mark=".",big.mark=",")
fmt_pct <- function(x,d=2) paste0(fmt_num(x,d),"%")
status_sig <- function(p) ifelse(is.na(p),"Tidak dapat diuji",ifelse(p<.05,"Signifikan","Tidak signifikan"))


# Nama objek lama dipertahankan untuk UI dan server asli.
ringkasan_lengkap <- ringkasan_skala
ringkasan_skala <- ringkasan_lengkap %>%
  select(Skala, Korelasi, Moran_Pov, P_Pov, Moran_Crime, P_Crime, Spearman)
ringkasan_skala$Skala <- c("Mikro (77 Area)", "Makro - Chicago Sides (9)",
                           "Makro - Zona Alternatif (9)", "Makro - SKATER (9)")
kor_mikro <- ringkasan_skala$Korelasi[1]
kor_side <- ringkasan_skala$Korelasi[2]
kor_zona <- ringkasan_skala$Korelasi[3]
kor_skater <- ringkasan_skala$Korelasi[4]
moran_pov_mikro <- moran.test(peta_merged$Pov185P, bobot_spasial)
moran_crime_mikro <- moran.test(peta_merged$PropCrRt, bobot_spasial)

peta_merged$Kat_Pov_Mikro <- skema_lengkap$Mikro$Kat_Pov
peta_merged$Kat_Crime_Mikro <- skema_lengkap$Mikro$Kat_Crime
peta_side$Kat_Pov_Side <- skema_lengkap$Chicago_Sides$Kat_Pov
peta_side$Kat_Crime_Side <- skema_lengkap$Chicago_Sides$Kat_Crime
peta_zona$Kat_Pov_Alt <- skema_lengkap$Random$Kat_Pov
peta_zona$Kat_Crime_Alt <- skema_lengkap$Random$Kat_Crime
peta_skater$Kat_Pov_Alt <- skema_lengkap$SKATER$Kat_Pov
peta_skater$Kat_Crime_Alt <- skema_lengkap$SKATER$Kat_Crime

# Kolom popup peta mikro asli (Queen).
for (v in c("pov", "crime")) {
  nama <- if (v == "pov") "Kemiskinan" else "Kejahatan Properti"
  h <- hasil_lisa[[paste("Mikro", "Queen", nama, sep = "|")]]
  peta_merged[[paste0("lisa_", v, "_i")]] <- h$Local_I
  peta_merged[[paste0("lisa_", v, "_p")]] <- h$P_raw
  peta_merged[[paste0("lisa_", v, "_padj")]] <- h$P_BH
  peta_merged[[paste0("kuadran_", v, "_raw")]] <- h$Raw
  peta_merged[[paste0("kuadran_", v, "_bh")]] <- h$BH
}
peta_merged_map <- sederhana(peta_merged)
peta_side_map <- peta_tampil$Chicago_Sides
peta_zona_map <- peta_tampil$Random
peta_skater_map <- peta_tampil$SKATER

# Format lama tabel perubahan, dipakai kembali untuk kedua zoning.
buat_perubahan_lama <- function(metode) {
  d <- peta_merged
  for (v in c("Pov", "Crime")) {
    nama <- if (v == "Pov") "Kemiskinan" else "Kejahatan Properti"
    h <- perubahan[[paste(metode, nama, sep = "|")]]
    d[[paste0("Kat_", v, "_Side")]] <- h$Sebelum
    d[[paste0("Kat_", v, "_Alt")]] <- h$Sesudah
    d[[paste0("Selisih_", v)]] <- h$Selisih
    d[[paste0("Arah_", v)]] <- h$Arah
  }
  d
}
buat_ringkasan_lama <- function(metode) {
  tabel_perubahan %>% filter(Metode == metode) %>%
    select(Variabel, Tetap, Berubah, Persen_Tetap = Persentase_Tetap,
           Persen_Berubah = Persentase_Berubah)
}
peta_zoning_effect <- buat_perubahan_lama("Random")
peta_zoning_effect_skater <- buat_perubahan_lama("SKATER")
ringkasan_zoning <- buat_ringkasan_lama("Random")
ringkasan_zoning_skater <- buat_ringkasan_lama("SKATER")

# -------------------------
# 15. TEMA DAN CSS
# -------------------------
tema <- bs_theme(version = 5, primary = "#CCB5D5", secondary = "#90AD6B", bg = "#FDF8FA", fg = "#2F3E35", base_font = "Arial, sans-serif")
css_tambahan <- HTML('
:root { --navy:#2F3E35; --muted:#6E8658; --line:#E4DEC8; --teal:#90AD6B; }
body { background:#FDF8FA; color:var(--navy); font-size:14px; }
.container-fluid { padding:24px; }
.app-brand { display:flex; align-items:center; gap:12px; margin-bottom:24px; }
.brand-mark { background:linear-gradient(135deg,#F8B8B9,#CCB5D5); color:#2F3E35; border-radius:14px; padding:12px; font-weight:800; box-shadow:0 4px 12px #CCB5D555; }
.brand-copy { display:grid; gap:2px; } .brand-copy span { color:var(--muted); font-size:12px; }
.nav-pills { background:linear-gradient(180deg,#F7E7EE,#EAE4F7,#EBF3DF); padding:12px; border-radius:18px; gap:6px; align-self:start; border:1px solid #FFFFFFB0; box-shadow:0 6px 18px #CCB5D52E; }
.nav-pills .nav-link { color:#2F3E35; padding:12px; border-radius:12px; font-weight:600; text-align:left; transition:all .2s ease; }
.nav-pills .nav-link.active { background:linear-gradient(110deg,#F8B8B9,#F4E279); color:#2F3E35; box-shadow:0 4px 12px #F8B8B955; } .nav-pills .nav-link:hover { color:#2F3E35; background:#FFFFFFB8; transform:translateX(2px); }
.tab-content, .tab-pane, .card, .card-body { min-width:0; }
.tab-pane > .card, .tab-pane > div { margin-bottom:16px; }
.page-heading { margin:0 0 18px; } .page-heading h2 { font-size:26px; font-weight:750; margin:0 0 5px; } .page-heading p { color:var(--muted); margin:0; }
.card { border:1px solid #FFFFFFC8; border-radius:18px; background:rgba(255,255,255,0.88); box-shadow:0 8px 24px #CCB5D524; overflow:hidden; }
.card-header { background:linear-gradient(90deg,#FDEAED,#F1EBF9,#FBF7D8); border-bottom:1px solid #EFE7F4; padding:15px 18px; font-size:15px; font-weight:700; }
.card-body { padding:16px 18px; }
.overview-grid,.chart-grid,.content-grid,.zoning-kpis,.zoning-map-grid,.overview-main-grid,.map-layout { display:grid; gap:16px; align-items:start; }
.overview-grid-4 { grid-template-columns:repeat(4,minmax(0,1fr)); } .overview-grid-3,.zoning-kpis { grid-template-columns:repeat(3,minmax(0,1fr)); }
.chart-grid,.content-grid-2 { grid-template-columns:repeat(2,minmax(0,1fr)); } .overview-main-grid,.zoning-map-grid { grid-template-columns:minmax(0,1.5fr) minmax(0,1fr); }
.overview-left-stack,.overview-right-stack { display:grid; gap:16px; min-width:0; }
.map-layout { grid-template-columns:minmax(180px,230px) minmax(0,1fr); }
.map-filter-card,.zoning-kpi-card { background:rgba(255,255,255,0.86); border:1px solid #FFFFFFC8; border-radius:18px; padding:18px; box-shadow:0 6px 18px #A0AEDF22; }
.map-filter-card .shiny-input-container { width:100%; } .map-widget-frame { overflow:hidden; border-radius:14px; }
.bslib-value-box { background:rgba(255,255,255,0.9)!important; color:var(--navy)!important; min-height:124px; border:1px solid #FFFFFFC8; border-top:4px solid var(--teal); border-radius:18px; box-shadow:0 6px 18px #CCB5D526; }
.bslib-value-box .value-box-value { font-size:32px!important; font-weight:750; line-height:1.15; font-variant-numeric:tabular-nums; }
.bslib-value-box .value-box-title { font-size:13px!important; color:var(--muted); } .bslib-value-box .value-box-showcase { font-size:12px!important; color:var(--muted); }
.kpi-meta { color:#6E8658; font-size:12px; } .kpi-action { display:block; text-decoration:none!important; color:inherit; } .kpi-action:hover .card { border-color:#F8B8B9; }
.quick-nav-list { display:grid; gap:6px; } .quick-nav-item { display:block; padding:10px 12px; background:#FBF8EB; border-radius:12px; color:var(--navy); text-decoration:none; border:1px solid #EFE8CE; transition:all .18s ease; } .quick-nav-item:hover { background:#FDEAED; transform:translateX(2px); } .quick-arrow { float:right; }
.section-note,.reading-guide,.key-message,.zoning-highlight { line-height:1.65; color:#2F3E35; } .reading-guide,.key-message,.zoning-highlight { background:linear-gradient(120deg,#FDEAED,#FBF7D8); border-left:4px solid #CCB5D5; padding:14px; border-radius:12px; }
.zoning-kpi-title,.zoning-highlight-kicker { color:var(--muted); font-size:12px; font-weight:650; } .zoning-kpi-row { display:grid; gap:5px; margin-top:8px; } .zoning-kpi-percent { font-size:30px; font-weight:750; font-variant-numeric:tabular-nums; } .zoning-kpi-note { font-size:18px; } .zoning-kpi-value { color:var(--muted); font-size:13px; } .zoning-kpi-crime { border-top:4px solid #F8B8B9; } .zoning-kpi-pov { border-top:4px solid #90AD6B; }
.table-toolbar,.lisa-chart-toolbar { display:flex; justify-content:flex-end; margin-bottom:10px; } .lisa-chart-help { color:var(--muted); font-size:12px; }
.dataTables_wrapper { font-size:12px; } table.dataTable thead th { background:#F1EBF9; color:var(--navy); white-space:normal; } table.dataTable tbody td { font-variant-numeric:tabular-nums; } table.dataTable tbody tr:hover { background:#FDEAED!important; }
.form-control,.form-select,.selectize-input,.btn { border-radius:12px; } .leaflet-control { box-shadow:0 4px 14px #CCB5D538; border-radius:12px; } .leaflet-control .legend { font-size:12px; }
.mobile-menu-button { display:none; } .status-badge { display:inline-block; padding:3px 9px; border-radius:999px; background:#FBF7D8; }
@media(max-width:1100px) { .overview-grid-4 { grid-template-columns:repeat(2,minmax(0,1fr)); } .chart-grid,.content-grid-2,.overview-main-grid,.zoning-map-grid { grid-template-columns:1fr; } }
@media(max-width:720px) { .container-fluid { padding:12px; } .map-layout,.overview-grid-3,.zoning-kpis { grid-template-columns:1fr; } .nav-pills { flex-direction:row!important; flex-wrap:wrap; } .page-heading h2 { font-size:21px; } }

/* Editorial layout - dreamy fairy garden */
body { background:#FDF8FA; color:#2F3E35; font-family:Arial,sans-serif; }
.container-fluid { padding:18px 22px; max-width:1800px; margin:auto; }
.editorial-hero { display:flex; gap:24px; justify-content:space-between; align-items:center; padding:28px 32px; border-radius:22px; background:linear-gradient(120deg,#F8B8B9 0%,#CCB5D5 36%,#A0AEDF 68%,#D2DB98 100%); color:#2F3E35; box-shadow:0 12px 28px #CCB5D53D; border:1px solid #FFFFFFC0; margin-bottom:20px; position:relative; overflow:hidden; }
.editorial-hero::after { content:""; position:absolute; right:-30px; bottom:-30px; width:160px; height:160px; border-radius:999px; background:radial-gradient(circle,#F4E279AA 0%,#F4E27900 70%); pointer-events:none; }
.hero-main { flex:1; min-width:0; position:relative; z-index:1; } .hero-tags { display:flex; flex-wrap:wrap; gap:8px; margin-bottom:13px; }
.hero-tags span { border:1px solid #FFFFFFB8; background:#FFFFFF7A; color:#2F3E35; border-radius:30px; padding:5px 13px; font:700 11px monospace; letter-spacing:.6px; }
.editorial-hero h1 { font-size:clamp(20px,2vw,29px); font-weight:750; line-height:1.28; margin:0 0 10px; max-width:1000px; } .editorial-hero p { margin:0; color:#2F3E35; line-height:1.6; }
.hero-aside { background:#FFFFFF75; border:1px solid #FFFFFFB8; border-radius:16px; padding:16px 20px; min-width:220px; display:grid; gap:8px; position:relative; z-index:1; } .hero-aside span { color:#4E663E; font:700 11px monospace; letter-spacing:1px; } .hero-aside strong { font-size:19px; } .hero-aside small { color:#2F3E35; }
.nav-tabs { border-bottom:1px solid #EADDF2; gap:6px; margin-bottom:20px; flex-wrap:wrap; } .nav-tabs .nav-link { color:#4E663E; font-weight:600; border:0; border-bottom:3px solid transparent; border-radius:12px 12px 0 0; padding:12px 17px; transition:all .18s ease; } .nav-tabs .nav-link.active { color:#2F3E35; background:#FDEAED; border-bottom:3px solid #F8B8B9; } .nav-tabs .nav-link:hover { background:#FBF7D8; }
.editorial-section { display:flex; gap:12px; align-items:center; margin:24px 0 15px!important; } .editorial-section > span { background:linear-gradient(120deg,#CCB5D5,#F8B8B9); color:#2F3E35; font:700 11px monospace; letter-spacing:.4px; border-radius:999px; padding:7px 12px; white-space:nowrap; } .editorial-section h3 { margin:0; font-size:17px; font-weight:650; }
.overview-counts { gap:20px; align-items:stretch; } .stage-link { display:flex; min-width:0; color:inherit!important; text-decoration:none!important; }
.stage-card { --accent:#90AD6B; background:rgba(255,255,255,0.9); width:100%; min-height:210px; display:flex; flex-direction:column; gap:10px; padding:19px 20px 16px; border:1px solid #FFFFFFC8; border-top:5px solid var(--accent); border-radius:18px; box-shadow:0 8px 22px #CCB5D524; transition:transform .2s ease,box-shadow .2s ease; }
.stage-link:hover .stage-card { transform:translateY(-4px); box-shadow:0 12px 26px #F8B8B93B; } .stage-card.slate { --accent:#A0AEDF; } .stage-card.brick { --accent:#F8B8B9; } .stage-card.olive { --accent:#CCB5D5; }
.stage-label { color:#4E663E; font:700 12px monospace; letter-spacing:.6px; } .stage-number { color:#2F3E35; font:700 clamp(23px,2vw,32px) monospace; letter-spacing:-.6px; line-height:1.2; font-variant-numeric:tabular-nums; } .stage-card p { margin:0; color:#4D5E52; font-size:13px; line-height:1.6; flex:1; } .stage-footer { background:#FBF7D8; border-top:1px dashed #D2DB98; padding:9px; border-radius:10px; color:#2F3E35; font-size:12px; font-weight:700; } .stage-footer span { float:right; }
.card { border-radius:18px; border-color:#FFFFFFC8; } .card-header { border-bottom:1px solid #EFE7F4; color:#2F3E35; } .overview-main-grid { grid-template-columns:minmax(0,1.45fr) minmax(0,1fr); gap:22px; } .overview-main-grid .card { min-height:390px; } .overview-main-grid .nav-tabs { margin-bottom:12px; } .overview-main-grid .nav-tabs .nav-link { font-size:13px; padding:10px; } .quick-nav-item { background:#F3F8E8; border:1px solid #D2DB98; font-size:13px; } .quick-nav-list { gap:8px; }
.table-toolbar { margin-bottom:12px; } table.dataTable thead th { background:#F1EBF9; color:#2F3E35; font-weight:700; } .dataTables_wrapper { font-size:13px; } .page-heading { border-left:4px solid #F8B8B9; padding-left:12px; margin-top:20px!important; }
@media(max-width:1100px) { .overview-main-grid { grid-template-columns:1fr; } .overview-main-grid .card { min-height:0; } }
@media(max-width:720px) { .editorial-hero { flex-direction:column; align-items:stretch; padding:22px; } .editorial-section { align-items:flex-start; flex-direction:column; gap:7px; } .overview-grid-4 { grid-template-columns:1fr; } .container-fluid { padding:12px; } .nav-tabs .nav-link { padding:9px 10px; font-size:12px; } }

/* Fairy garden enchanted pastel theme */
:root { --navy:#2F3E35; --muted:#6E8658; --line:#E2DEC9; --teal:#90AD6B; --bs-body-bg:#FDF8FA; --bs-body-color:#2F3E35; }
html,body { min-height:100%; background:#FDF8FA; }
body { background:radial-gradient(circle at 12% 10%,#FDE8EC 0%,transparent 36%),radial-gradient(circle at 88% 14%,#ECE7F9 0%,transparent 38%),radial-gradient(circle at 78% 85%,#FBF5CE 0%,transparent 42%),linear-gradient(155deg,#FFF9FB 0%,#F5F2FC 48%,#F2F8E8 100%) fixed; color:var(--navy); font-family:Inter,Arial,sans-serif; font-size:14px; }
body > .container-fluid { background:transparent; padding:24px clamp(16px,2.5vw,40px); }
.editorial-hero { background:linear-gradient(120deg,#F8B8B9 0%,#CCB5D5 38%,#A0AEDF 70%,#D2DB98 100%); border:1px solid #FFFFFFC4; border-radius:22px; padding:30px 32px; box-shadow:0 12px 28px #CCB5D538; margin-bottom:16px; color:#2F3E35; }
.editorial-hero h1 { font-size:clamp(21px,2vw,30px); font-weight:700; letter-spacing:-.45px; color:#2F3E35; }
.editorial-hero p,.hero-aside small { color:#2F3E35; }
.hero-tags span { background:#FFFFFF85; color:#2F3E35; border-color:#FFFFFFC8; font:600 11px Inter,Arial,sans-serif; letter-spacing:1px; border-radius:999px; }
.hero-aside { background:#FFFFFF75; border-color:#FFFFFFC4; border-radius:16px; } .hero-aside span { color:#4E663E; font:600 11px Inter,Arial,sans-serif; letter-spacing:1px; }
#menu_dashboard { background:rgba(255,255,255,0.78); padding:6px 10px; border:1px solid #FFFFFFC8; border-radius:16px; gap:5px; margin-bottom:23px; box-shadow:0 6px 18px #CCB5D522; }
#menu_dashboard .nav-link { border:0; border-bottom:3px solid transparent; border-radius:11px; padding:12px 19px; color:#5A7341; font-weight:600; }
#menu_dashboard .nav-link.active { background:linear-gradient(120deg,#F8B8B9,#FBF4C8); border-bottom-color:#90AD6B; color:#2F3E35; box-shadow:0 3px 10px #F8B8B944; }
#menu_dashboard .nav-link:hover:not(.active) { background:#F3F8E8; color:#2F3E35; }
.editorial-section { margin:25px 0 13px!important; gap:12px; } .editorial-section > span { background:linear-gradient(120deg,#90AD6B,#A0AEDF); border-radius:999px; color:#FFFFFF; font:650 10px Inter,Arial,sans-serif; letter-spacing:1px; } .editorial-section h3 { color:#2F3E35; font-weight:650; font-size:17px; }
.overview-counts { gap:16px; }
.stage-card { --accent:#90AD6B; --tint:#F3F8E8; --shade:#FFFFFFF2; --edge:#D2DB98; background:linear-gradient(155deg,var(--tint),var(--shade)); border:1px solid #FFFFFFC8; border-top:4px solid var(--accent); border-radius:18px; min-height:218px; padding:20px; box-shadow:0 8px 22px #CCB5D520; }
.stage-card.slate { --accent:#A0AEDF; --tint:#EEF1FC; --shade:#FFFFFFF2; --edge:#A0AEDF; }
.stage-card.brick { --accent:#F8B8B9; --tint:#FDEAED; --shade:#FFFFFFF2; --edge:#F8B8B9; }
.stage-card.olive { --accent:#CCB5D5; --tint:#F4EEF9; --shade:#FFFFFFF2; --edge:#CCB5D5; }
.stage-label { color:#4E663E; font:700 11px Inter,Arial,sans-serif; letter-spacing:.7px; }
.stage-number { color:#2F3E35; font:700 clamp(25px,2.2vw,34px) Inter,Arial,sans-serif; font-variant-numeric:tabular-nums; letter-spacing:-1px; }
.stage-card p { color:#4D5E52; font-size:13px; line-height:1.6; }
.stage-footer { background:rgba(255,255,255,0.82); border:1px solid var(--edge); color:#2F3E35; border-radius:10px; padding:9px 10px; margin-top:5px; }
.stage-link:hover .stage-card { transform:translateY(-3px); box-shadow:0 12px 26px #F8B8B936; }
.card { --bs-card-bg:#FFFFFF; --bs-card-cap-bg:#F3F8E8; background:rgba(255,255,255,0.9); border:1px solid #FFFFFFC8; border-radius:18px; box-shadow:0 8px 22px #CCB5D522; }
.card-header { background:linear-gradient(90deg,#FDEAED 0%,#F2ECF9 52%,#FBF6D4 100%); border-bottom:1px solid #EFE7F4; color:#2F3E35; padding:15px 18px; font-weight:650; }
.card-body { background:transparent; }
.overview-main-grid { gap:18px; align-items:stretch; } .overview-main-grid .card { min-height:390px; }
.overview-main-grid .nav-tabs { background:transparent; border-bottom:1px solid #E5DEC9; border-radius:0; padding:0; } .overview-main-grid .nav-tabs .nav-link { border:0; border-bottom:2px solid transparent; border-radius:0; } .overview-main-grid .nav-tabs .nav-link.active { background:transparent; color:#2F3E35; border-bottom-color:#F8B8B9; }
.nav-tabs .nav-link { color:#5A7341; } .nav-tabs .nav-link.active { color:#2F3E35; border-bottom-color:#90AD6B; } .nav-tabs .nav-link:hover { background:#FDEAED; }
.quick-nav-item { background:#F3F8E8; border:1px solid #D2DB98; border-radius:12px; padding:12px; } .quick-nav-item:hover { background:linear-gradient(90deg,#FDEAED,#FBF6D4); color:#2F3E35; }
.bslib-value-box { background:linear-gradient(150deg,#F3F8E8,#FFFFFFF5)!important; border:1px solid #FFFFFFC8; border-top:4px solid #90AD6B; border-radius:18px; box-shadow:0 6px 18px #CCB5D520; } .overview-results > :nth-child(2) { background:linear-gradient(150deg,#EEF1FC,#FFFFFFF5)!important; border-color:#FFFFFFC8; border-top-color:#A0AEDF; } .overview-results > :nth-child(3) { background:linear-gradient(150deg,#FDEAED,#FFFFFFF5)!important; border-color:#FFFFFFC8; border-top-color:#F8B8B9; }
.kpi-meta,.bslib-value-box .value-box-title { color:#5A7341!important; }
.map-filter-card,.zoning-kpi-card { background:rgba(255,255,255,0.88); border:1px solid #FFFFFFC8; border-radius:18px; box-shadow:0 6px 18px #CCB5D520; } .zoning-kpi-crime { background:linear-gradient(150deg,#FDEAED,#FFFFFFF5); border-top:4px solid #F8B8B9; } .zoning-kpi-pov { background:linear-gradient(150deg,#F3F8E8,#FFFFFFF5); border-top:4px solid #90AD6B; }
.reading-guide,.key-message,.zoning-highlight { background:linear-gradient(120deg,#FDEAED,#FBF6D4); border-left:4px solid #CCB5D5; color:#2F3E35; border-radius:12px; }
.form-control,.form-select,.selectize-input,.selectize-dropdown { background:#FFFFFF; border-color:#D2DB98; color:#2F3E35; border-radius:12px; } .btn-default,.btn-secondary { background:#F3F8E8; color:#2F3E35; border-color:#D2DB98; } .btn-primary { background:linear-gradient(120deg,#90AD6B,#A0AEDF); border-color:#90AD6B; color:#FFFFFF; } .btn-primary:hover { background:linear-gradient(120deg,#7F9C5B,#8D9CD1); border-color:#7F9C5B; }
table.dataTable thead th { background:#F1EBF9; color:#2F3E35; border-bottom:1px solid #CCB5D5; } table.dataTable tbody tr { background:#FFFFFF; } table.dataTable tbody tr:nth-child(even) { background:#FAFDF5; } table.dataTable tbody tr:hover { background:#FDEAED!important; }
.page-heading { border-left-color:#F8B8B9; } .stage-link:focus-visible,#menu_dashboard .nav-link:focus-visible,.btn:focus-visible { outline:3px solid #CCB5D5; outline-offset:3px; }
@media(max-width:1100px) { .overview-main-grid .card { min-height:0; } } @media(max-width:720px) { body > .container-fluid { padding:12px; } .editorial-hero { padding:22px; } #menu_dashboard .nav-link { padding:9px 11px; } }
@media(prefers-reduced-motion:reduce) { .stage-card { transition:none; } .stage-link:hover .stage-card { transform:none; } }

/* Final typography and spacing */
:root { --bs-body-font-family: Arial, Helvetica, sans-serif; --bs-body-font-size: 14px; --bs-body-line-height: 1.55; }
body { font-family: Arial, Helvetica, sans-serif; font-size: 14px; line-height: 1.55; }
.card-header { font-size: 15px; font-weight: 700; line-height: 1.4; padding: 13px 17px; }
.card-body { padding: 16px 18px; }
.card-body p { font-size: 14px; line-height: 1.55; margin: 0 0 10px; }
.card-body p:last-child { margin-bottom: 0; }
.card-body > p { flex-shrink: 0; }
.card-body { --bslib-card-body-gap: 10px; }
.page-heading h2 { font-size: 24px; font-weight: 700; line-height: 1.3; }
.page-heading p,.section-note,.reading-guide,.key-message,.zoning-highlight { font-size: 14px; line-height: 1.55; }
.key-message-heading { font-weight: 700; margin-bottom: 5px; }
.nav-link,.form-label,.control-label,.form-control,.form-select,.selectize-input,.selectize-dropdown,.btn { font-family: inherit; font-size: 13px; }
.dataTables_wrapper,.dt-container { font-family: Arial, Helvetica, sans-serif; font-size: 13px; line-height: 1.4; }
table.dataTable thead th,table.dataTable tbody td { padding: 9px 10px; vertical-align: middle; }
table.dataTable thead th { font-size: 12px; font-weight: 700; }
table.dataTable tbody td { font-size: 13px; }
.dataTables_wrapper .dataTables_info,.dataTables_wrapper .dataTables_paginate { font-size: 12px; }
.stage-label,.stage-number,.hero-aside span,.editorial-section > span { font-family: Arial, Helvetica, sans-serif; }
.stage-number,.zoning-kpi-percent { font-variant-numeric: tabular-nums; }
@media(max-width:720px) { .card-body { padding: 13px 14px; } .card-header { padding: 12px 14px; } .page-heading h2 { font-size: 21px; } }

')

page_heading <- function(title, subtitle) div(class = "page-heading", tags$h2(title), tags$p(subtitle))

section_heading <- function(label, title) div(class="editorial-section", span(label), tags$h3(title))
stage_card <- function(id, label, value, description, footer, tone) {
  actionLink(id, label = div(class=paste("stage-card", tone),
                             div(class="stage-label", label), div(class="stage-number", value),
                             tags$p(description), div(class="stage-footer", footer, span(" →"))),
             class="stage-link")
}

# -------------------------
# 16. USER INTERFACE
# -------------------------
catatan <- function(txt) div(class="section-note", tags$b("Interpretasi: "),txt)
kartu <- function(judul,...,note=NULL) bslib::card(bslib::card_header(judul),...,if(!is.null(note)) catatan(note))
tabel_card <- function(id,judul,note) kartu(judul,DTOutput(id),note=note)
plot_card <- function(id,judul,note,h=360) kartu(judul,plotlyOutput(id,height=h),note=note)
pilihan_skema <- setNames(names(label_skema),unname(label_skema))
label_var <- setNames(names(variabel_lengkap),names(variabel_lengkap))
warna_zona <- c("#7C428C","#588333","#B0D5E8","#6E72BB","#F4F28E","#D33243","#A9BF53","#3B9890","#F29BB9")
warna_perubahan <- c(Turun="#3B9890",Tetap="#B0D5E8",Naik="#D33243")
ringkas_ubah <- function(n) tabel_perubahan[tabel_perubahan$Metode==n,]

tambahan_perubahan <- function(n) {
  tagList(
    div(class = if (n == "Scale") "chart-grid" else "",
        plot_card(paste0(n, "_cor"), "Korelasi Pearson dan Spearman",
                  "Pearson mengukur hubungan linear; Spearman mengukur hubungan berdasarkan peringkat."),
        if (n == "Scale") tabel_card(paste0(n, "_summary"), "Ringkasan perubahan kategori",
                                     "Kategori berubah akibat pengelompokan, bukan perubahan kondisi aktual.")),
    div(class = "map-layout",
        div(class = "map-filter-card", selectInput(paste0(n, "_var"), "Variabel perubahan", choices = label_var)),
        kartu("Peta perubahan kategori", leafletOutput(paste0(n, "_change_map"), height = 480),
              note = "Naik dan turun menunjukkan perubahan klasifikasi.")),
    div(class = "content-grid content-grid-2",
        tabel_card(paste0(n, "_trans_pov"), "Transisi kategori kemiskinan", "Baris menunjukkan kategori awal, kolom kategori akhir. Diagonal berarti tetap."),
        tabel_card(paste0(n, "_trans_crime"), "Transisi kategori kejahatan properti", "Baris menunjukkan kategori awal, kolom kategori akhir. Diagonal berarti tetap.")),
    tabel_card(paste0(n, "_delta"), "Selisih statistik MAUP", "Selisih dihitung dari hasil sesudah dikurangi sebelum."),
    if (n == "Scale") div(class = "content-grid content-grid-2",
                          tabel_card("Scale_change_pov", "Wilayah yang berubah - kemiskinan", "Perubahan dua kategori atau lebih termasuk perubahan drastis."),
                          tabel_card("Scale_change_crime", "Wilayah yang berubah - kejahatan properti", "Perubahan ini bukan perubahan kondisi aktual."))
  )
}

# Tambahan dokumentasi rubrik (tidak mengubah perhitungan MAUP).
sumber_data_url <- "https://geodacenter.github.io/data-and-lab/comarea_vars/"
repo_url <- "https://github.com/anggunvriska/MAUP-dan-Sensitivitas-Agregasi"
link_rujukan <- function(url, label) tags$a(label, href = url, target = "_blank", rel = "noopener noreferrer")
ringkas_kualitas <- function(label, nilai) div(class = "zoning-kpi-card", tags$strong(label), div(class = "zoning-kpi-percent", nilai))

ui <- page_fluid(
  theme = tema,
  tags$style(css_tambahan),
  div(class = "editorial-hero",
      div(class = "hero-main",
          div(class = "hero-tags", span("STATISTIKA SPASIAL"), span("CHICAGO"), span("MAUP")),
          tags$h1("Analisis Spasial Kemiskinan dan Kejahatan Properti di Chicago"),
          tags$p("Eksplorasi Modifiable Areal Unit Problem (MAUP) melalui autokorelasi spasial, scale effect, dan zoning effect.")),
      div(class = "hero-aside", span("CAKUPAN ANALISIS"), tags$strong(paste(nrow(peta_merged), "Community Areas")), tags$small(paste(nrow(peta_side), "Chicago Sides •", "2 metode zoning (masing-masing 9 zona)")))
  ),
  navset_tab(
    id = "menu_dashboard",
    nav_panel(
      "Overview",
      bslib::card(
        bslib::card_header("Latar belakang dan tujuan"),
        tags$p(tags$b("Latar belakang: "), "Perbedaan skala dan pengelompokan wilayah dapat menghasilkan temuan statistik yang berbeda meskipun menggunakan data yang sama. Fenomena ini dikenal sebagai Modifiable Areal Unit Problem (MAUP)."),
        tags$p(tags$b("Tujuan: "), "Menganalisis sensitivitas hubungan kemiskinan dan kejahatan properti serta pola spasial terhadap perubahan unit agregasi wilayah di Kota Chicago."),
        tags$p(tags$b("Manfaat: "), "Memberikan pemahaman mengenai pentingnya pemilihan unit analisis yang tepat untuk mendukung perencanaan dan pengambilan keputusan berbasis wilayah.")
      ),
      section_heading("ALUR ANALISIS", "Empat tahap utama membaca hasil analisis spasial"),
      div(class = "overview-grid overview-grid-4 overview-counts",
          stage_card("go_peta", "01 • UNIT ANALISIS", paste(nrow(peta_merged), "Area"),
                     "Community Areas sebagai unit dasar analisis kemiskinan dan kejahatan properti.", "Jelajahi distribusi spasial", "forest"),
          stage_card("go_lisa", "02 • POLA SPASIAL", paste0("I = ", fmt_num(unname(moran_pov_mikro$estimate[1]), 3)),
                     paste0("Moran\'s I kemiskinan pada skala mikro. Kejahatan properti: ", fmt_num(unname(moran_crime_mikro$estimate[1]), 3), "."), "Identifikasi klaster LISA", "slate"),
          stage_card("go_scale", "03 • SCALE EFFECT", paste(nrow(peta_merged), "→", nrow(peta_side)),
                     "Perbandingan hasil statistik dari unit mikro ke agregasi Chicago Sides.", "Bandingkan skala wilayah", "brick"),
          stage_card("go_zoning", "04 • ZONING EFFECT", "2 x 9 Zona",
                     "Evaluasi perubahan hasil akibat konfigurasi batas wilayah alternatif.", "Uji sensitivitas pembagian zona", "olive")
      ),
      section_heading("EKSPLORASI INTERAKTIF", "Pratinjau statistik dan navigasi hasil"),
      div(
        class = "overview-main-grid",
        div(
          class = "overview-left-stack",
          bslib::card(
            bslib::card_header("Pratinjau statistik per variabel"),
            radioButtons(
              "overview_variable", NULL,
              choices = c("Kemiskinan" = "pov", "Kejahatan properti" = "crime"),
              selected = "pov", inline = TRUE
            ),
            plotlyOutput("overview_mini", height = "280px")
            , catatan("Moran's I menunjukkan kemiripan antarwilayah. Perbedaan nilainya menunjukkan sensitivitas terhadap agregasi.")
          )
        ),
        div(
          class = "overview-right-stack",
          bslib::card(
            bslib::card_header("Laboratorium analisis"),
            navset_tab(
              nav_panel("Jelajahi hasil",           div(
                class = "quick-nav-list",
                actionLink("quick_map", label = span("Peta sebaran kemiskinan dan kejahatan properti", span(class="quick-arrow", "→")), class="quick-nav-item"),
                actionLink("quick_lisa", label = span("Klaster LISA: hotspot dan coldspot", span(class="quick-arrow", "→")), class="quick-nav-item"),
                actionLink("quick_scale", label = span("Scale Effect: 77 area vs 9 Chicago Sides", span(class="quick-arrow", "→")), class="quick-nav-item"),
                actionLink("quick_zoning", label = span("Zoning Effect 1: Random Region Growing", span(class="quick-arrow", "→")), class="quick-nav-item"),
                actionLink("quick_corr", label = span("Korelasi kemiskinan dan kejahatan", span(class="quick-arrow", "→")), class="quick-nav-item"),
                actionLink("quick_skater", label = span("Zoning Effect 2: SKATER", span(class="quick-arrow", "→")), class="quick-nav-item"),
                actionLink("quick_sens", label = span("Sensitivitas bobot spasial", span(class="quick-arrow", "→")), class="quick-nav-item"),
                actionLink("quick_change", label = span("Perubahan kategori akibat zoning", span(class="quick-arrow", "→")), class="quick-nav-item")
              )),
              nav_panel("Konsep MAUP", div(class="section-note", tags$h5("Scale effect"), tags$p("Perubahan hasil statistik ketika unit spasial diagregasi ke skala yang berbeda."), tags$h5("Zoning effect"), tags$p("Perubahan hasil statistik akibat konfigurasi batas wilayah pada jumlah unit yang sebanding."))),
              nav_panel("Panduan", div(class="section-note", tags$p("Mulai dari peta distribusi, lanjutkan ke LISA, lalu bandingkan hasil scale effect dan zoning effect."), tags$p("Gunakan filter dan kontrol grafik untuk menjelajahi hasil.")))
            )
          )
        )
      ),
      section_heading("INDIKATOR STATISTIK", "Ringkasan hasil pada skala mikro"),
      div(
        class = "overview-grid overview-grid-3 overview-results",
        value_box(
          title = "Autokorelasi Kemiskinan",
          value = fmt_num(unname(moran_pov_mikro$estimate[1]), 4),
          showcase = NULL,
          div(class = "kpi-meta", paste("Mikro •", status_sig(moran_pov_mikro$p.value)))
        ),
        value_box(
          title = "Autokorelasi Kejahatan",
          value = fmt_num(unname(moran_crime_mikro$estimate[1]), 4),
          showcase = NULL,
          div(class = "kpi-meta", paste("Mikro •", status_sig(moran_crime_mikro$p.value)))
        ),
        value_box(
          title = "Korelasi Mikro",
          value = fmt_num(kor_mikro, 4),
          showcase = NULL,
          div(class = "kpi-meta", paste(nrow(peta_merged), "area"))
        )
      ),
      catatan("Moran's I mikro menunjukkan pengelompokan positif; korelasi Pearson menunjukkan hubungan positif antarindikator."),
      bslib::card(
        bslib::card_header("Pesan utama"),
        uiOutput("narasi_utuh")
      ),
      bslib::card(
        bslib::card_header("Implikasi substantif"),
        tags$p(sprintf("Pada SKATER, %s%% Community Areas mengalami perubahan kategori kejahatan properti dibandingkan Chicago Sides.", formatC(ringkas_ubah("SKATER")$Persentase_Berubah[2], digits = 2, format = "f", decimal.mark = ","))),
        tags$p("Perubahan kategori dan arah korelasi menunjukkan bahwa pemilihan unit agregasi dapat memengaruhi kesimpulan analisis dan penentuan wilayah prioritas.")
      ),
      bslib::card(
        bslib::card_header("Rekomendasi kebijakan"),
        tags$p(tags$b("Unit analisis lokal. "), "Gunakan Community Areas untuk memahami kondisi lokal sebelum menentukan wilayah prioritas."),
        tags$p(tags$b("Perencanaan wilayah. "), "Bandingkan Chicago Sides, Random, dan SKATER agar hasil analisis tidak bergantung pada satu konfigurasi wilayah."),
        tags$p(tags$b("Monitoring. "), "Evaluasi perubahan korelasi, Moran's I, dan kategori wilayah setiap kali terdapat pembaruan data atau batas wilayah.")
      ),
      bslib::card(
        bslib::card_header("Keterbatasan penelitian"),
        tags$p("Data tahun 2014 belum menggambarkan kondisi terkini. Korelasi antarwilayah tidak menunjukkan hubungan sebab-akibat dan tidak dapat digunakan untuk menarik kesimpulan pada tingkat individu (ecological fallacy)."),
        tags$p("Jumlah zona makro yang terbatas menyebabkan hasil LISA bersifat eksploratif. Pembentukan zona Random dan SKATER belum mewakili seluruh kemungkinan konfigurasi wilayah."),
        tags$p("Perubahan kategori mencerminkan perbedaan representasi akibat agregasi, bukan perubahan kondisi aktual wilayah.")
      ),
      bslib::card(
        bslib::card_header("Dokumentasi dan akses project"),
        tags$p("Kode dan dokumentasi: ", link_rujukan(repo_url, "Repository GitHub MAUP dan Sensitivitas Agregasi"))
      )
    ),
    
    nav_panel(
      "Analisis Spasial",
      navset_tab(id = "menu_spasial",
                 nav_panel(
                   "Peta Spasial",
                   page_heading("Peta Spasial", "Jelajahi distribusi variabel pada empat konfigurasi wilayah"),
                   
                   div(
                     class = "map-layout",
                     div(
                       class = "map-filter-card",
                       selectInput(
                         "pilih_peta",
                         "Variabel dan skala",
                         choices = c(
                           "Kemiskinan • 77 area" = "pov_mikro",
                           "Kejahatan properti • 77 area" = "crime_mikro",
                           "Kemiskinan • 9 Chicago Sides" = "pov_side",
                           "Kejahatan properti • 9 Chicago Sides" = "crime_side",
                           "Kemiskinan • 9 zona Random" = "pov_zona",
                           "Kejahatan properti • 9 zona Random" = "crime_zona",
                           "Kemiskinan • 9 zona SKATER" = "pov_skater",
                           "Kejahatan properti • 9 zona SKATER" = "crime_skater"
                         )
                       )
                     ),
                     div(
                       class = "map-main-card",
                       bslib::card(
                         bslib::card_header("Peta interaktif"),
                         div(class = "map-widget-frame", leafletOutput("map_penting", height = "560px", width = "100%"))
                         , catatan("Warna menunjukkan perbedaan nilai indikator antarwilayah.")
                       )
                     )
                   ),
                   br(),
                   bslib::card(
                     bslib::card_header("Penjelasan singkat peta"),
                     uiOutput("narasi_peta")
                   )
                 ),
                 nav_panel(
                   "LISA",
                   page_heading("LISA", "Identifikasi klaster lokal dan signifikansi statistik"),
                   
                   div(
                     class = "map-layout",
                     div(
                       class = "map-filter-card",
                       selectInput("lisa_skema", "Konfigurasi", pilihan_skema),
                       selectInput("lisa_bobot", "Bobot spasial", c("Queen", "Rook", "kNN4")),
                       selectInput(
                         "variabel_lisa",
                         "Variabel analisis",
                         choices = c("Kemiskinan" = "pov", "Kejahatan Properti" = "crime")
                       ),
                       radioButtons(
                         "tipe_sig",
                         "Gunakan signifikansi",
                         choices = c("P-value mentah" = "raw", "Koreksi BH" = "bh"),
                         selected = "raw"
                       )
                     ),
                     div(
                       class = "map-main-card",
                       bslib::card(
                         bslib::card_header("Peta klaster LISA"),
                         div(class = "map-widget-frame", leafletOutput("map_lisa", height = "560px", width = "100%"))
                         , catatan("High-High dan Low-Low adalah klaster nilai serupa; High-Low dan Low-High adalah pencilan spasial.")
                       )
                     )
                   ),
                   br(),
                   div(
                     class = "chart-grid",
                     bslib::card(
                       bslib::card_header("Jumlah kategori LISA"),
                       div(class = "lisa-chart-help", "Klik salah satu batang untuk menyorot kategori tersebut pada peta."),
                       div(class = "lisa-chart-toolbar", actionButton("reset_lisa_filter", "Reset sorotan", class = "btn btn-sm btn-outline-secondary")),
                       plotlyOutput("grafik_lisa", height = 360)
                       , catatan("Batang menunjukkan jumlah wilayah per kategori. Koreksi BH dapat mengurangi klaster signifikan.")
                     ),
                     bslib::card(
                       bslib::card_header("Interpretasi singkat"),
                       uiOutput("narasi_lisa")
                     )
                   ),
                   tabel_card("lisa_detail", "Detail Local Moran's I", "Hasil LISA pada sembilan wilayah bersifat eksploratif.")
                 )
      )
    ),
    
    nav_panel(
      "Analisis MAUP",
      navset_tab(id = "menu_maup",
                 nav_panel(
                   "Scale Effect",
                   page_heading("Scale Effect", "Bandingkan hasil pada skala mikro dan makro"),
                   
                   div(
                     class = "chart-grid",
                     bslib::card(
                       bslib::card_header("Scale Effect • Global Moran's I"),
                       plotlyOutput("plot_moran", height = 420)
                       , catatan(sprintf("Nilai Moran's I (Queen) pada mikro dan Chicago Sides: kemiskinan %.4f menjadi %.4f, kejahatan %.4f menjadi %.4f. Perbedaan ini menunjukkan sensitivitas terhadap skala.", ringkasan_skala$Moran_Pov[1], ringkasan_skala$Moran_Pov[2], ringkasan_skala$Moran_Crime[1], ringkasan_skala$Moran_Crime[2]))
                     ),
                     bslib::card(
                       bslib::card_header("Scale Effect • Korelasi Kemiskinan dan Kejahatan"),
                       plotlyOutput("plot_korelasi", height = 420)
                       , catatan(sprintf("Korelasi Pearson berubah dari %.4f menjadi %.4f setelah agregasi. Arah dan kekuatan hubungan dapat dipengaruhi oleh skala.", kor_mikro, kor_side))
                     )
                   ),
                   br(),
                   div(
                     class = "content-grid content-grid-2",
                     bslib::card(
                       bslib::card_header("Perbandingan mikro dan makro"),
                       div(class = "table-toolbar", downloadButton("unduh_ringkasan_scale", "Unduh CSV", class = "btn-download")),
                       DTOutput("tabel_ringkasan")
                       , catatan("Perbedaan statistik menunjukkan efek perubahan skala. P-value di bawah 0,05 menunjukkan autokorelasi positif signifikan.")
                     ),
                     bslib::card(
                       bslib::card_header("Interpretasi scale effect"),
                       uiOutput("narasi_perbandingan")
                     )
                   ),
                   tambahan_perubahan("Scale")
                 ),
                 nav_panel(
                   "Zoning Effect 1 - Random Region Growing", value = "random",
                   page_heading("Zoning Effect 1", "Chicago Sides vs Random Region Growing"),
                   catatan("Zona dibentuk secara acak dengan mempertimbangkan ketetanggaan wilayah."),
                   
                   div(
                     class = "zoning-kpis",
                     div(
                       class = "zoning-kpi-card zoning-kpi-pov",
                       div(class = "zoning-kpi-title", "Kemiskinan • kategori tetap"),
                       div(class = "zoning-kpi-row",
                           span(class = "zoning-kpi-percent", fmt_pct(ringkasan_zoning$Persen_Tetap[1])),
                           strong(class = "zoning-kpi-value", paste0(ringkasan_zoning$Tetap[1], " area"))
                       )
                     ),
                     div(
                       class = "zoning-kpi-card zoning-kpi-crime",
                       div(class = "zoning-kpi-title", "Kejahatan • kategori tetap"),
                       div(class = "zoning-kpi-row",
                           span(class = "zoning-kpi-percent", fmt_pct(ringkasan_zoning$Persen_Tetap[2])),
                           strong(class = "zoning-kpi-value", paste0(ringkasan_zoning$Tetap[2], " area"))
                       )
                     ),
                     div(
                       class = "zoning-kpi-card zoning-kpi-zone",
                       div(class = "zoning-kpi-title", "Pembagian wilayah"),
                       div(class = "zoning-kpi-row",
                           span(class = "zoning-kpi-percent zoning-kpi-note", "Queen contiguity"),
                           strong(class = "zoning-kpi-value", "9 zona")
                       )
                     )
                   ),
                   catatan("Persentase tetap menunjukkan wilayah yang tidak berubah kategori dibanding Chicago Sides."),
                   div(
                     class = "chart-grid",
                     bslib::card(
                       bslib::card_header("Zoning Effect • Global Moran's I"),
                       plotlyOutput("plot_moran_zoning", height = 410)
                       , catatan("Moran's I kedua indikator meningkat pada Random Region Growing dibanding Chicago Sides.")
                     ),
                     bslib::card(
                       bslib::card_header("Zoning Effect • Korelasi"),
                       plotlyOutput("plot_korelasi_zoning", height = 410)
                       , catatan(sprintf("Korelasi Pearson berubah dari %.4f (Chicago Sides) menjadi %.4f (Random), menunjukkan pengaruh konfigurasi zona.", kor_side, kor_zona))
                     )
                   ),
                   bslib::card(
                     bslib::card_header("Perbandingan statistik Chicago Sides dan zona alternatif"),
                     DTOutput("tabel_zoning_spasial")
                     , catatan("Jumlah zona tetap sembilan, tetapi hasil statistik berubah karena batas wilayah berbeda.")
                   ),
                   div(
                     class = "zoning-map-grid",
                     div(
                       class = "map-main-card",
                       bslib::card(
                         bslib::card_header("Peta zona alternatif"),
                         div(class = "map-widget-frame map-widget-frame-zona", leafletOutput("map_zona", height = "560px", width = "100%"))
                         , catatan("Warna membedakan sembilan zona Random, bukan tingkat indikator.")
                       )
                     ),
                     bslib::card(
                       bslib::card_header("Ringkasan perubahan kategori"),
                       DTOutput("Random_summary")
                       , catatan("Kategori kejahatan lebih banyak berubah dibanding kategori kemiskinan.")
                     )
                   ),
                   br(),
                   div(
                     class = "content-grid content-grid-2",
                     bslib::card(
                       bslib::card_header("Perubahan kategori kemiskinan"),
                       DTOutput("perubahan_pov")
                       , catatan("Naik atau turun menunjukkan perubahan kategori kemiskinan akibat pembagian zona.")
                     ),
                     bslib::card(
                       bslib::card_header("Perubahan kategori kejahatan"),
                       DTOutput("perubahan_crime")
                       , catatan("Perubahan kategori kejahatan bukan perubahan jumlah kejadian dari waktu ke waktu.")
                     )
                   ),
                   br(),
                   bslib::card(
                     bslib::card_header("Makna zoning effect"),
                     uiOutput("narasi_zoning")
                   ),
                   tambahan_perubahan("Random")
                 ),
                 
                 nav_panel(
                   "Zoning Effect 2 - SKATER", value = "skater",
                   page_heading("Zoning Effect 2", "Chicago Sides vs SKATER"),
                   catatan("Zona dibentuk berdasarkan kemiripan kedua indikator dan ketetanggaan wilayah."),
                   
                   div(
                     class = "zoning-kpis",
                     div(
                       class = "zoning-kpi-card zoning-kpi-pov",
                       div(class = "zoning-kpi-title", "Kemiskinan • kategori tetap"),
                       div(class = "zoning-kpi-row",
                           span(class = "zoning-kpi-percent", fmt_pct(ringkasan_zoning_skater$Persen_Tetap[1])),
                           strong(class = "zoning-kpi-value", paste0(ringkasan_zoning_skater$Tetap[1], " area"))
                       )
                     ),
                     div(
                       class = "zoning-kpi-card zoning-kpi-crime",
                       div(class = "zoning-kpi-title", "Kejahatan • kategori tetap"),
                       div(class = "zoning-kpi-row",
                           span(class = "zoning-kpi-percent", fmt_pct(ringkasan_zoning_skater$Persen_Tetap[2])),
                           strong(class = "zoning-kpi-value", paste0(ringkasan_zoning_skater$Tetap[2], " area"))
                       )
                     ),
                     div(
                       class = "zoning-kpi-card zoning-kpi-zone",
                       div(class = "zoning-kpi-title", "Pembagian wilayah"),
                       div(class = "zoning-kpi-row",
                           span(class = "zoning-kpi-percent zoning-kpi-note", "Queen contiguity"),
                           strong(class = "zoning-kpi-value", "9 zona")
                       )
                     )
                   ),
                   catatan("Persentase tetap menunjukkan wilayah yang tidak berubah kategori dibanding Chicago Sides."),
                   div(
                     class = "chart-grid",
                     bslib::card(
                       bslib::card_header("Zoning Effect • Global Moran's I"),
                       plotlyOutput("plot_moran_zoning_skater", height = 410)
                       , catatan("Moran's I kemiskinan meningkat, sedangkan kejahatan menurun dibanding Chicago Sides.")
                     ),
                     bslib::card(
                       bslib::card_header("Zoning Effect • Korelasi"),
                       plotlyOutput("plot_korelasi_zoning_skater", height = 410)
                       , catatan(sprintf("Korelasi Pearson Chicago Sides sebesar %.4f dan SKATER sebesar %.4f. Perbedaan ini menunjukkan pengaruh pembagian zona.", kor_side, kor_skater))
                     )
                   ),
                   bslib::card(
                     bslib::card_header("Perbandingan statistik Chicago Sides dan zona SKATER"),
                     DTOutput("tabel_zoning_spasial_skater")
                     , catatan("Perbedaan statistik pada sembilan zona menunjukkan pengaruh konfigurasi wilayah.")
                   ),
                   div(
                     class = "zoning-map-grid",
                     div(
                       class = "map-main-card",
                       bslib::card(
                         bslib::card_header("Peta zona SKATER"),
                         div(class = "map-widget-frame map-widget-frame-zona", leafletOutput("map_zona_skater", height = "560px", width = "100%"))
                         , catatan("Warna membedakan sembilan zona SKATER yang dibentuk dari kemiripan indikator.")
                       )
                     ),
                     bslib::card(
                       bslib::card_header("Ringkasan perubahan kategori"),
                       DTOutput("SKATER_summary")
                       , catatan("Kategori kejahatan lebih banyak berubah dibanding kategori kemiskinan.")
                     )
                   ),
                   br(),
                   div(
                     class = "content-grid content-grid-2",
                     bslib::card(
                       bslib::card_header("Perubahan kategori kemiskinan"),
                       DTOutput("perubahan_pov_skater")
                       , catatan("Kategori kemiskinan berubah karena pengelompokan SKATER, bukan perubahan kondisi aktual.")
                     ),
                     bslib::card(
                       bslib::card_header("Perubahan kategori kejahatan"),
                       DTOutput("perubahan_crime_skater")
                       , catatan("Kategori kejahatan berubah karena pengelompokan SKATER, bukan perubahan waktu.")
                     )
                   ),
                   br(),
                   bslib::card(
                     bslib::card_header("Makna zoning effect"),
                     uiOutput("narasi_zoning_skater")
                   ),
                   tambahan_perubahan("SKATER"),
                   catatan("SKATER menggunakan kedua indikator dalam pembentukan zona; hasil bersifat deskriptif.")
                 )
      )
    ),
    
    nav_panel(
      "Sensitivitas Agregasi",
      navset_tab(id = "menu_sensitivitas",
                 nav_panel("Sensitivitas Bobot Spasial",page_heading("Sensitivitas Bobot Spasial","Queen, Rook, dan kNN4 pada empat konfigurasi"),
                           selectInput("sens_var","Variabel",label_var),plot_card("sens_plot","Sensitivitas Global Moran's I","Perbedaan nilai Moran's I menunjukkan kepekaan terhadap pilihan bobot spasial."),
                           tabel_card("moran_all","24 pengujian Global Moran's I","P-value di bawah 0,05 menunjukkan autokorelasi positif signifikan."),tabel_card("moran_delta","Selisih Moran's I pada bobot yang sama","Selisih dibandingkan untuk variabel dan bobot yang identik."),
                           plot_card("lisa_sens_plot","Persentase LISA signifikan","Persentase lebih sebanding daripada jumlah klaster pada 77 dan 9 wilayah."),
                           tabel_card("lisa_all","48 ringkasan LISA Raw dan BH","Koreksi BH mengendalikan pengujian berganda dan dapat mengurangi klaster signifikan.")),
                 nav_panel("Analisis Variasi",page_heading("Variasi Antar dan Dalam Kelompok","SD, CV, rentang, dan eta squared"),
                           tabel_card("variasi_all","Variasi empat konfigurasi","SD dan CV menggambarkan variasi indikator antarunit pada setiap konfigurasi."),
                           selectInput("within_skema","Konfigurasi kelompok",pilihan_skema[-1]),selectInput("within_var","Variabel",label_var),
                           plot_card("within_plot","Sebaran indikator dalam kelompok","Boxplot menggambarkan variasi nilai mikro dalam setiap kelompok."),tabel_card("within_table","Variasi dalam kelompok","SD dan CV kelompok satu anggota tidak terdefinisi (NA)."),tabel_card("eta2","Proporsi variasi antarkelompok (eta squared)","Eta squared yang lebih tinggi menunjukkan pemisahan kelompok lebih besar. Hasil SKATER bersifat deskriptif."))
      )
    ),
    
    nav_panel(
      "Data",
      page_heading("Data", "Telusuri data dan hasil agregasi"),
      
      bslib::card(
        bslib::card_header("Sumber dan metadata data"),
        tags$p(tags$b("Dataset: "), "Chicago Health and Socio-Economics, disiapkan Center for Spatial Data Science. Cakupan dataset 2012-2014; indikator penelitian menggunakan tahun 2014."),
        tags$p(tags$b("Sumber indikator: "), "American Community Survey 2014 sebagaimana dicantumkan dalam metadata GeoDa Center."),
        tags$p(tags$b("Pov185P (%): "), "Persentase penduduk dengan pendapatan di bawah 185% ambang kemiskinan, berdasarkan populasi dasar penghitungan kemiskinan."),
        tags$p(tags$b("PropCrRt (rasio): "), "Jumlah kejadian kejahatan properti dibagi jumlah penduduk tahun 2014; bukan persentase penduduk korban kejahatan."),
        tags$p(tags$b("Akses dan ketentuan: "), "Data dapat diunduh dari sumber. Halaman metadata menyatakan data disediakan apa adanya tanpa jaminan; lisensi spesifik tidak tercantum pada halaman tersebut."),
        tags$p(link_rujukan(sumber_data_url, "Buka sumber dan metadata lengkap"))
      ),
      bslib::card(
        bslib::card_header("Kualitas dan pengolahan data"),
        div(class = "overview-grid overview-grid-3",
            ringkas_kualitas("Community Areas", nrow(peta_merged)),
            ringkas_kualitas("Nilai hilang pada kedua indikator", sum(is.na(peta_merged$Pov185P)) + sum(is.na(peta_merged$PropCrRt))),
            ringkas_kualitas("Duplikasi ID (Excel dan peta)", sum(duplicated(chicago_data$ComAreaID)) + sum(duplicated(peta_chicago$ComAreaID)))
        ),
        tags$p("Data Excel dan shapefile digabungkan berdasarkan ComAreaID. Agregasi menggunakan rasio total pembilang dan penyebut.")
      ),
      
      div(
        class = "content-grid content-grid-2",
        bslib::card(
          bslib::card_header("Data mikro: 77 Community Areas"),
          DTOutput("tabel_data_mikro")
          , catatan("Data 77 Community Areas memperlihatkan nilai indikator sebelum agregasi.")
        ),
        bslib::card(
          bslib::card_header("Data makro: 9 Chicago Sides"),
          DTOutput("tabel_data_side")
          , catatan("Data sembilan Chicago Sides menunjukkan rasio indikator setelah agregasi.")
        )
      ),
      br(),
      bslib::card(
        bslib::card_header("Data zoning: 9 zona Random Region Growing"),
        DTOutput("tabel_data_zona")
        , catatan("Rasio indikator pada sembilan zona Random digunakan untuk menilai zoning effect.")
      ),
      tabel_card("data_skater", "Data zoning: 9 zona SKATER", "Zona dibentuk berdasarkan kemiripan indikator dan ketetanggaan."),
      tabel_card("deskriptif", "Statistik deskriptif mikro", "Rata-rata dan median menggambarkan pusat data; SD menunjukkan penyebarannya."),
      div(class = "chart-grid", plot_card("hist_pov", "Distribusi kemiskinan", sprintf("Rata-rata %.2f%% dengan rentang %.2f%% sampai %.2f%%, menunjukkan keragaman kondisi ekonomi antararea.", mean(peta_merged$Pov185P), min(peta_merged$Pov185P), max(peta_merged$Pov185P))), plot_card("hist_crime", "Distribusi kejahatan properti", sprintf("Rata-rata rasio %.4f dan median %.4f. Nilai yang lebih tinggi dapat memengaruhi rata-rata antararea.", mean(peta_merged$PropCrRt), median(peta_merged$PropCrRt))))
    )
  )
)

# -------------------------
# 17. SERVER
# -------------------------
server <- function(input, output, session) {
  dt <- function(d) {
    if(inherits(d,"sf")) d<-st_drop_geometry(d)
    d<-as.data.frame(d)
    out<-DT::datatable(d,rownames=FALSE,options=list(pageLength=10,scrollX=TRUE,autoWidth=TRUE))
    nums<-which(vapply(d,is.numeric,logical(1))); ps<-which(grepl("^P_|P_value|P_raw|P_BH|^P_A$|^P_B$",names(d)))
    other<-setdiff(nums,ps)
    if(length(other)) out<-DT::formatRound(out,columns=other,digits=4)
    if(length(ps)) out<-DT::formatSignif(out,columns=ps,digits=4)
    out
  }
  note_map <- function(d,fill,legend_title,vals=NULL,colors=NULL,popup=NULL,opacity=.95) {
    d<-st_transform(d,4326); bb<-st_bbox(d)
    if(is.null(popup)) popup<-htmltools::htmlEscape(as.character(d$Wilayah))
    p<-leaflet(d,options=leafletOptions(minZoom=9,maxZoom=16)) %>% addTiles() %>% addPolygons(fillColor=fill,fillOpacity=opacity,color="#FFFFFF",weight=1.4,popup=popup,highlightOptions=highlightOptions(color=warna$text,weight=2,bringToFront=TRUE))
    if(!is.null(colors)) p<-addLegend(p,"bottomright",colors=unname(colors),labels=names(colors),title=legend_title)
    p %>% fitBounds(unname(bb["xmin"]),unname(bb["ymin"]),unname(bb["xmax"]),unname(bb["ymax"]))
  }
  gg <- function(p,source=NULL) {
    q<-if(is.null(source)) ggplotly(p) else ggplotly(p,source=source)
    q %>% layout(autosize=TRUE,margin=list(l=60,r=20,t=22,b=75),paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)") %>% config(displayModeBar=TRUE,displaylogo=FALSE,responsive=TRUE,modeBarButtonsToRemove=c("lasso2d","select2d"),toImageButtonOptions=list(format="png",scale=2))
  }
  bar_dua <- function(d,x,y,grup,pal,ylabel) {
    gg(ggplot(d,aes(x=.data[[x]],y=.data[[y]],fill=.data[[grup]]))+geom_hline(yintercept=0,color="#B0D5E8")+geom_col(position="dodge",width=.68,na.rm=TRUE)+scale_fill_manual(values=pal)+theme_minimal(base_size=13)+labs(x=NULL,y=ylabel,fill=NULL)+theme(legend.position="bottom",axis.text.x=element_text(angle=12,hjust=1)))
  }
  
  kategori_lisa_terpilih <- reactiveVal(NULL)
  
  observeEvent(input$reset_lisa_filter, {
    kategori_lisa_terpilih(NULL)
  }, ignoreInit = TRUE)
  
  observeEvent(event_data("plotly_click", source = "lisa_bars"), {
    klik <- event_data("plotly_click", source = "lisa_bars")
    if (!is.null(klik) && "key" %in% names(klik) && length(klik$key) > 0) {
      kategori_lisa_terpilih(as.character(klik$key[[1]]))
    }
  }, ignoreInit = TRUE)
  
  output$unduh_ringkasan_scale <- downloadHandler(
    filename = function() paste0("ringkasan_scale_effect_", Sys.Date(), ".csv"),
    content = function(file) {
      d <- ringkasan_skala %>%
        filter(Skala %in% c("Mikro (77 Area)", "Makro - Chicago Sides (9)")) %>%
        mutate(across(where(is.numeric), ~round(.x, 4)))
      write.csv(d, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  
  # Navigasi dari kartu KPI dan daftar pintasan Overview
  observeEvent(input$go_peta, { bslib::nav_select("menu_dashboard", "Analisis Spasial", session = session); bslib::nav_select("menu_spasial", "Peta Spasial", session = session) })
  observeEvent(input$go_scale, { bslib::nav_select("menu_dashboard", "Analisis MAUP", session = session); bslib::nav_select("menu_maup", "Scale Effect", session = session) })
  observeEvent(input$go_zoning, { bslib::nav_select("menu_dashboard", "Analisis MAUP", session = session); bslib::nav_select("menu_maup", "random", session = session) })
  observeEvent(input$go_lisa, { bslib::nav_select("menu_dashboard", "Analisis Spasial", session = session); bslib::nav_select("menu_spasial", "LISA", session = session) })
  observeEvent(input$quick_map, { bslib::nav_select("menu_dashboard", "Analisis Spasial", session = session); bslib::nav_select("menu_spasial", "Peta Spasial", session = session) })
  observeEvent(input$quick_lisa, { bslib::nav_select("menu_dashboard", "Analisis Spasial", session = session); bslib::nav_select("menu_spasial", "LISA", session = session) })
  observeEvent(input$quick_scale, { bslib::nav_select("menu_dashboard", "Analisis MAUP", session = session); bslib::nav_select("menu_maup", "Scale Effect", session = session) })
  observeEvent(input$quick_zoning, { bslib::nav_select("menu_dashboard", "Analisis MAUP", session = session); bslib::nav_select("menu_maup", "random", session = session) })
  observeEvent(input$quick_corr, { bslib::nav_select("menu_dashboard", "Analisis MAUP", session = session); bslib::nav_select("menu_maup", "Scale Effect", session = session) })
  observeEvent(input$quick_change, { bslib::nav_select("menu_dashboard", "Analisis MAUP", session = session); bslib::nav_select("menu_maup", "random", session = session) })
  
  observeEvent(input$quick_skater, { bslib::nav_select("menu_dashboard", "Analisis MAUP", session = session); bslib::nav_select("menu_maup", "skater", session = session) })
  observeEvent(input$quick_sens, { bslib::nav_select("menu_dashboard", "Sensitivitas Agregasi", session = session); bslib::nav_select("menu_sensitivitas", "Sensitivitas Bobot Spasial", session = session) })
  
  output$overview_mini <- renderPlotly({
    req(input$overview_variable)
    if (input$overview_variable == "pov") {
      nilai <- ringkasan_skala$Moran_Pov
      judul <- "Global Moran's I • Kemiskinan"
    } else {
      nilai <- ringkasan_skala$Moran_Crime
      judul <- "Global Moran's I • Kejahatan Properti"
    }
    d <- data.frame(Skala = ringkasan_skala$Skala, Moran = as.numeric(nilai))
    plot_ly(d, x = ~Skala, y = ~Moran, type = "bar",
            marker = list(color = if (input$overview_variable == "pov") "#0998A3" else "#D14063"),
            text = ~round(Moran, 4), textposition = "outside",
            hovertemplate = "%{x}<br>Moran's I: %{y:.4f}<extra></extra>") %>%
      layout(title = list(text = judul, font = list(size = 13)),
             xaxis = list(title = "", tickangle = -12),
             yaxis = list(title = "Moran's I", zeroline = TRUE),
             margin = list(l = 45, r = 12, t = 38, b = 65),
             paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>%
      config(displayModeBar = TRUE, displaylogo = FALSE, responsive = TRUE, modeBarButtonsToRemove = c("lasso2d", "select2d"), toImageButtonOptions = list(format = "png", scale = 2))
  })
  
  # -------- Overview --------
  output$narasi_utuh <- renderUI({
    HTML(paste0(
      "<div class='key-message'>",
      "<div class='key-message-heading'><span class='key-message-icon'>&#10003;</span> Pesan utama</div>",
      "<div>Hasil analisis menunjukkan bahwa perubahan unit agregasi wilayah dapat memengaruhi korelasi, pola spasial, serta klasifikasi kemiskinan dan kejahatan properti di Kota Chicago.</div>",
      "</div>"
    ))
  })
  
  # -------- Peta penting --------
  output$map_penting <- renderLeaflet({
    req(input$pilih_peta)
    tipe <- input$pilih_peta
    
    if (tipe == "pov_mikro") {
      d <- peta_merged_map
      nilai <- d$Pov185P
      judul <- "Pov185P"
      popup <- paste0(
        "<b>", d$community, "</b><br>",
        "Chicago Side: ", d$Side, "<br>",
        "Pov185P: ", round(d$Pov185P, 2), "<br>",
        "Local Moran's I: ", round(d$lisa_pov_i, 4), "<br>",
        "P-value: ", signif(d$lisa_pov_p, 4), "<br>",
        "Klaster (mentah): ", d$kuadran_pov_raw, "<br>",
        "Klaster (BH): ", d$kuadran_pov_bh
      )
    } else if (tipe == "crime_mikro") {
      d <- peta_merged_map
      nilai <- d$PropCrRt
      judul <- "PropCrRt"
      popup <- paste0(
        "<b>", d$community, "</b><br>",
        "Chicago Side: ", d$Side, "<br>",
        "PropCrRt: ", round(d$PropCrRt, 4), "<br>",
        "Local Moran's I: ", round(d$lisa_crime_i, 4), "<br>",
        "P-value: ", signif(d$lisa_crime_p, 4), "<br>",
        "Klaster (mentah): ", d$kuadran_crime_raw, "<br>",
        "Klaster (BH): ", d$kuadran_crime_bh
      )
    } else if (tipe == "pov_side") {
      d <- peta_side_map
      nilai <- d$Pov185_mean
      judul <- "Pov185_mean"
      popup <- paste0(
        "<b>", d$Side, "</b><br>",
        "Jumlah area: ", d$n_area, "<br>",
        "Rasio agregat Pov185P: ", round(d$Pov185_mean, 2)
      )
    } else if (tipe == "crime_side") {
      d <- peta_side_map
      nilai <- d$PropCrime_mean
      judul <- "PropCrime_mean"
      popup <- paste0(
        "<b>", d$Side, "</b><br>",
        "Jumlah area: ", d$n_area, "<br>",
        "Rasio agregat PropCrRt: ", round(d$PropCrime_mean, 4)
      )
    } else if (tipe == "pov_zona") {
      d <- peta_zona_map
      nilai <- d$Pov185_mean
      judul <- "Pov185_mean"
      popup <- paste0(
        "<b>Zona ", d$Zona_Alternatif, "</b><br>",
        "Jumlah area: ", d$n_area, "<br>",
        "Rasio agregat Pov185P: ", round(d$Pov185_mean, 2)
      )
    } else if (tipe %in% c("pov_skater", "crime_skater")) {
      d <- peta_skater_map
      nilai <- if (tipe == "pov_skater") d$Pov185_mean else d$PropCrime_mean
      judul <- if (tipe == "pov_skater") "Pov185_mean" else "PropCrime_mean"
      popup <- paste0("<b>Zona SKATER ", d$Zona_SKATER, "</b><br>Jumlah area: ", d$n_area,
                      "<br>Nilai agregat: ", round(nilai, 4))
    } else {
      d <- peta_zona_map
      nilai <- d$PropCrime_mean
      judul <- "PropCrime_mean"
      popup <- paste0(
        "<b>Zona ", d$Zona_Alternatif, "</b><br>",
        "Jumlah area: ", d$n_area, "<br>",
        "Rasio agregat PropCrRt: ", round(d$PropCrime_mean, 4)
      )
    }
    
    pal <- colorNumeric(
      palette = if (startsWith(tipe, "pov")) {
        # Kuning fairy terang (rendah) -> hijau taman -> teal/plum pekat (tinggi)
        c("#FBF5C8", "#D2DB98", "#90AD6B", "#3B8EA5", "#3E2C57")
      } else {
        # Cream/pink lembut (rendah) -> pink fairy & lavender -> berry/magenta tua (tinggi)
        c("#FFF1F4", "#F8B8B9", "#CCB5D5", "#D14063", "#731D42")
      },
      domain = if (startsWith(tipe, "pov")) {
        c(peta_merged$Pov185P, peta_side$Pov185_mean, peta_zona$Pov185_mean, peta_skater$Pov185_mean)
      } else {
        c(peta_merged$PropCrRt, peta_side$PropCrime_mean, peta_zona$PropCrime_mean, peta_skater$PropCrime_mean)
      }
    )
    d <- sf::st_transform(d, 4326)
    bbox_peta <- sf::st_bbox(d)
    
    leaflet(d, options = leafletOptions(zoomControl = TRUE, minZoom = 9, maxZoom = 16)) %>%
      addTiles(urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
               attribution = "&copy; OpenStreetMap contributors") %>%
      addPolygons(
        fillColor = ~pal(nilai),
        fillOpacity = 0.96,
        color = "#FFFFFF",
        weight = 1.4,
        label = if (tipe %in% c("pov_mikro", "crime_mikro")) ~community else if (tipe %in% c("pov_side", "crime_side")) ~paste0(Side, " | nilai: ", round(nilai, 4)) else if (tipe %in% c("pov_skater", "crime_skater")) ~paste0("SKATER ", Zona_SKATER, " | nilai: ", round(nilai, 4)) else ~paste0("Zona ", Zona_Alternatif, " | nilai: ", round(nilai, 4)),
        labelOptions = labelOptions(direction = "auto", textsize = "12px", sticky = TRUE),
        popup = popup,
        highlightOptions = highlightOptions(
          color = warna$text,
          weight = 2,
          bringToFront = TRUE
        )
      ) %>%
      addLegend(
        "bottomright",
        pal = pal,
        values = if (startsWith(tipe, "pov")) c(peta_merged$Pov185P, peta_side$Pov185_mean, peta_zona$Pov185_mean, peta_skater$Pov185_mean) else c(peta_merged$PropCrRt, peta_side$PropCrime_mean, peta_zona$PropCrime_mean, peta_skater$PropCrime_mean),
        title = if (startsWith(tipe, "pov")) "Kemiskinan" else "Kejahatan properti"
      ) %>%
      fitBounds(
        lng1 = unname(bbox_peta["xmin"]),
        lat1 = unname(bbox_peta["ymin"]),
        lng2 = unname(bbox_peta["xmax"]),
        lat2 = unname(bbox_peta["ymax"])
      )
  })
  
  output$narasi_peta <- renderUI({
    ket <- switch(
      input$pilih_peta,
      "pov_mikro" = "Sebaran kemiskinan pada 77 Community Areas (kondisi awal / skala mikro).",
      "crime_mikro" = "Sebaran kejahatan properti pada 77 Community Areas (skala mikro).",
      "pov_side" = "Kemiskinan setelah agregasi ke 9 Chicago Sides untuk membaca scale effect.",
      "crime_side" = "Kejahatan properti pada 9 Chicago Sides untuk membaca scale effect.",
      "pov_zona" = "Kemiskinan pada 9 zona alternatif untuk membaca zoning effect.",
      "crime_zona" = "Kejahatan properti pada 9 zona Random Region Growing.",
      "pov_skater" = "Kemiskinan pada 9 zona SKATER.",
      "crime_skater" = "Kejahatan properti pada 9 zona SKATER."
    )
    
    div(
      class = "section-note", ket,
      if (!input$pilih_peta %in% c("pov_mikro", "crime_mikro")) {
        tags$div(style = "margin-top:6px;font-size:.9rem;color:#588333;",
                 "Local Moran's I untuk seluruh konfigurasi tersedia pada menu LISA.")
      }
    )
  })
  
  # -------- LISA --------
  lisa_aktif <- reactive({
    req(input$lisa_skema, input$lisa_bobot, input$variabel_lisa, input$tipe_sig)
    nama <- if (input$variabel_lisa == "pov") "Kemiskinan" else "Kejahatan Properti"
    hasil_lisa[[paste(input$lisa_skema, input$lisa_bobot, nama, sep = "|")]]
  })
  observeEvent(list(input$lisa_skema, input$lisa_bobot, input$variabel_lisa, input$tipe_sig), {
    kategori_lisa_terpilih(NULL)
  }, ignoreInit = TRUE)
  output$map_lisa <- renderLeaflet({
    h <- lisa_aktif()
    d <- peta_tampil[[input$lisa_skema]]
    kategori <- if (input$tipe_sig == "raw") h$Raw else h$BH
    nilai <- if (input$variabel_lisa == "pov") d$Pov_Analisis else d$Crime_Analisis
    popup <- paste0("<b>", htmltools::htmlEscape(d$Wilayah), "</b><br>Nilai: ", round(nilai, 4),
                    "<br>Local Moran's I: ", round(h$Local_I, 4),
                    "<br>P-value: ", signif(h$P_raw, 4), "<br>BH: ", signif(h$P_BH, 4),
                    "<br>Kategori: ", kategori)
    d$community <- d$Wilayah
    d$label_plot <- paste0(d$Wilayah, " | Local Moran's I: ", round(h$Local_I, 4), " | ", kategori)
    kategori_aktif <- kategori_lisa_terpilih()
    d$kategori_plot <- as.character(kategori)
    d$opacity_plot <- if (is.null(kategori_aktif)) {
      rep(0.96, nrow(d))
    } else ifelse(d$kategori_plot == kategori_aktif, 1, 0.14)
    
    pal <- colorFactor(palette = pal_lisa, domain = names(pal_lisa))
    d <- sf::st_transform(d, 4326)
    bbox_lisa <- sf::st_bbox(d)
    
    leaflet(d, options = leafletOptions(zoomControl = TRUE, minZoom = 9, maxZoom = 16)) %>%
      addTiles(urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
               attribution = "&copy; OpenStreetMap contributors") %>%
      addPolygons(
        fillColor = ~pal(kategori_plot),
        fillOpacity = ~opacity_plot,
        color = "#FFFFFF",
        weight = 1.4,
        label = ~label_plot,
        labelOptions = labelOptions(direction = "auto", textsize = "12px", sticky = TRUE),
        popup = popup,
        layerId = ~community,
        highlightOptions = highlightOptions(color = warna$text, weight = 2, bringToFront = TRUE)
      ) %>%
      addLegend(
        "bottomright",
        colors = pal_lisa,
        labels = names(pal_lisa),
        title = "Kategori LISA"
      ) %>%
      fitBounds(
        lng1 = unname(bbox_lisa["xmin"]),
        lat1 = unname(bbox_lisa["ymin"]),
        lng2 = unname(bbox_lisa["xmax"]),
        lat2 = unname(bbox_lisa["ymax"])
      )
  })
  
  output$grafik_lisa <- renderPlotly({
    h <- lisa_aktif()
    t <- table(if (input$tipe_sig == "raw") h$Raw else h$BH)
    d <- data.frame(Kategori = factor(names(t), levels = level_lisa_lengkap), Jumlah = as.integer(t))
    p <- ggplot(d, aes(x = Kategori, y = Jumlah, fill = Kategori, key = Kategori)) +
      geom_col(width = 0.72) +
      scale_fill_manual(values = pal_lisa, drop = FALSE) +
      theme_minimal(base_size = 14) +
      labs(x = "", y = "Jumlah Area") +
      theme(
        legend.position = "none",
        axis.text.x = element_text(angle = 15, hjust = 1, size = 10, face = "bold"),
        axis.title.y = element_text(face = "bold"),
        plot.margin = margin(12, 18, 25, 12)
      )
    
    ggplotly(p, tooltip = c("x", "y"), source = "lisa_bars") %>%
      plotly::event_register("plotly_click") %>%
      layout(autosize = TRUE, margin = list(l = 50, r = 20, b = 80, t = 20),
             clickmode = "event+select") %>%
      config(displayModeBar = TRUE, displaylogo = FALSE, responsive = TRUE, modeBarButtonsToRemove = c("lasso2d", "select2d"), toImageButtonOptions = list(format = "png", scale = 2))
  })
  
  output$narasi_lisa <- renderUI({
    h <- lisa_aktif()
    k <- if (input$tipe_sig == "raw") h$Raw else h$BH
    n <- sum(k %in% level_lisa_lengkap[1:4])
    div(class = "section-note", paste0(n, " dari ", length(k), " wilayah memiliki klaster atau pencilan lokal signifikan."),
        if (input$lisa_skema != "Mikro") tags$p("Hasil makro bersifat eksploratif."))
  })
  output$lisa_detail <- renderDT({
    h <- lisa_aktif()
    dt(cbind(Wilayah = skema_lengkap[[input$lisa_skema]]$Wilayah, h))
  })
  
  # -------- Perbandingan penting --------
  output$plot_moran <- renderPlotly({
    d <- ringkasan_skala %>%
      filter(Skala %in% c("Mikro (77 Area)", "Makro - Chicago Sides (9)")) %>%
      select(Skala, Moran_Pov, Moran_Crime) %>%
      pivot_longer(
        cols = c(Moran_Pov, Moran_Crime),
        names_to = "Variabel",
        values_to = "Moran_I"
      ) %>%
      mutate(
        Variabel = recode(
          Variabel,
          Moran_Pov = "Kemiskinan",
          Moran_Crime = "Kejahatan Properti"
        )
      )
    
    d$Skala <- factor(
      d$Skala,
      levels = c("Mikro (77 Area)", "Makro - Chicago Sides (9)", "Makro - Zona Alternatif (9)"),
      labels = c("Mikro (77 area)", "Chicago Sides (9)", "Zona alternatif (9)")
    )
    
    # Pastikan kategori variabel dan warna selalu tersedia untuk skala manual.
    d$Variabel <- factor(
      d$Variabel,
      levels = c("Kemiskinan", "Kejahatan Properti")
    )
    
    p <- ggplot(d, aes(x = Skala, y = Moran_I, fill = Variabel)) +
      geom_col(position = position_dodge(width = 0.78), width = 0.68,
               na.rm = TRUE) +
      geom_text(aes(label = sprintf("%.3f", Moran_I)), position = position_dodge(width = 0.78), vjust = ifelse(d$Moran_I >= 0, -0.5, 1.4), size = 3.5) +
      scale_y_continuous(expand = expansion(mult = c(0.15, 0.20))) +
      scale_fill_manual(
        name = "Variabel",
        values = c(
          "Kemiskinan" = "#0998A3",
          "Kejahatan Properti" = "#D14063"
        ),
        limits = c("Kemiskinan", "Kejahatan Properti"),
        breaks = c("Kemiskinan", "Kejahatan Properti"),
        drop = FALSE
      ) +
      theme_minimal(base_size = 14) +
      labs(x = "", y = "Global Moran's I") +
      theme(
        axis.text.x = element_text(size = 11, face = "bold", lineheight = 1.05),
        axis.title.y = element_text(face = "bold"),
        legend.title = element_text(face = "bold"),
        plot.margin = margin(12, 18, 18, 12)
      )
    
    ggplotly(p, tooltip = c("x", "y", "fill")) %>%
      layout(
        autosize = TRUE,
        margin = list(l = 58, r = 20, b = 62, t = 20),
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.18)
      ) %>%
      config(displayModeBar = TRUE, displaylogo = FALSE, responsive = TRUE, modeBarButtonsToRemove = c("lasso2d", "select2d"), toImageButtonOptions = list(format = "png", scale = 2))
  })
  
  output$plot_korelasi <- renderPlotly({
    d <- ringkasan_skala %>%
      filter(Skala %in% c("Mikro (77 Area)", "Makro - Chicago Sides (9)")) %>%
      select(Skala, Korelasi)
    
    d$Skala <- factor(
      d$Skala,
      levels = c("Mikro (77 Area)", "Makro - Chicago Sides (9)", "Makro - Zona Alternatif (9)"),
      labels = c("Mikro (77 area)", "Chicago Sides (9)", "Zona alternatif (9)")
    )
    
    p <- ggplot(d, aes(x = Skala, y = Korelasi)) +
      geom_col(fill = "#6E72BB", width = 0.62) +
      geom_text(aes(label = sprintf("%.3f", Korelasi)), vjust = ifelse(d$Korelasi >= 0, -0.5, 1.4), size = 3.8) +
      scale_y_continuous(limits = c(-1, 1), expand = expansion(mult = c(0.08, 0.12))) +
      theme_minimal(base_size = 14) +
      labs(x = "", y = "Korelasi Pov185P vs PropCrRt") +
      theme(
        axis.text.x = element_text(size = 11, face = "bold", lineheight = 1.05),
        axis.title.y = element_text(face = "bold"),
        plot.margin = margin(12, 18, 18, 12)
      )
    
    ggplotly(p, tooltip = c("x", "y")) %>%
      layout(
        autosize = TRUE,
        margin = list(l = 58, r = 20, b = 58, t = 20)
      ) %>%
      config(displayModeBar = TRUE, displaylogo = FALSE, responsive = TRUE, modeBarButtonsToRemove = c("lasso2d", "select2d"), toImageButtonOptions = list(format = "png", scale = 2))
  })
  
  output$tabel_ringkasan <- renderDT({
    datatable(
      ringkasan_skala %>%
        filter(Skala %in% c("Mikro (77 Area)", "Makro - Chicago Sides (9)")),
      options = list(
        pageLength = 5, dom = "t", scrollX = TRUE, autoWidth = TRUE,
        columnDefs = list(list(className = "dt-body-right dt-head-right", targets = 1:5))
      ),
      rownames = FALSE, width = "100%"
    ) %>%
      formatRound(columns = c(2, 3, 5, 7), digits = 4) %>%
      formatSignif(columns = c("P_Pov", "P_Crime"), digits = 4)
  })
  
  output$narasi_perbandingan <- renderUI({
    div(
      class = "section-note",
      tags$b("Inti scale effect:"),
      tags$ul(
        tags$li("Mikro = 77 Community Areas"),
        tags$li("Makro = 9 Chicago Sides"),
        tags$li("Jika Moran's I atau korelasi berubah, hasil peka terhadap perubahan skala.")
      )
    )
  })
  
  # -------- Perbandingan statistik khusus zoning effect --------
  output$plot_moran_zoning <- renderPlotly({
    d <- ringkasan_skala %>%
      filter(Skala %in% c("Makro - Chicago Sides (9)", "Makro - Zona Alternatif (9)")) %>%
      select(Skala, Moran_Pov, Moran_Crime) %>%
      pivot_longer(
        cols = c(Moran_Pov, Moran_Crime),
        names_to = "Variabel",
        values_to = "Moran_I"
      ) %>%
      mutate(
        Variabel = recode(
          Variabel,
          Moran_Pov = "Kemiskinan",
          Moran_Crime = "Kejahatan Properti"
        ),
        Skala = factor(
          Skala,
          levels = c("Makro - Chicago Sides (9)", "Makro - Zona Alternatif (9)"),
          labels = c("Sides (9)", "Zona (9)")
        )
      )
    
    p <- ggplot(d, aes(x = Skala, y = Moran_I, fill = Variabel)) +
      geom_hline(yintercept = 0, color = "#B0D5E8", linewidth = 0.55) +
      geom_col(position = position_dodge(width = 0.72), width = 0.60) +
      geom_text(
        aes(label = sprintf("%.3f", Moran_I)),
        position = position_dodge(width = 0.72),
        vjust = ifelse(d$Moran_I >= 0, -0.55, 1.45),
        size = 4.1,
        fontface = "bold",
        color = "#23483E"
      ) +
      scale_fill_manual(values = c(
        "Kemiskinan" = warna$electric_blue,
        "Kejahatan Properti" = warna$vivid_pink
      )) +
      scale_x_discrete(labels = c("Sides (9)", "Zona (9)")) +
      scale_y_continuous(expand = expansion(mult = c(0.14, 0.22))) +
      theme_minimal(base_size = 14) +
      labs(x = NULL, y = "Global Moran's I", fill = "Variabel") +
      theme(
        text = element_text(family = "sans", color = "#23483E"),
        axis.text.x = element_text(size = 11.5, face = "bold", color = "#23483E",
                                   margin = margin(t = 12)),
        axis.text.y = element_text(size = 11, color = "#588333"),
        axis.title.y = element_text(face = "bold", size = 12, margin = margin(r = 12)),
        legend.title = element_text(face = "bold", size = 11),
        legend.text = element_text(size = 11),
        legend.position = "bottom",
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_line(color = "#EAF4EF", linewidth = 0.55),
        plot.margin = margin(16, 22, 16, 18)
      )
    
    ggplotly(p, tooltip = c("x", "y", "fill")) %>%
      layout(
        autosize = TRUE,
        height = 410,
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        font = list(family = "Inter, Arial, sans-serif", color = "#23483E", size = 13),
        margin = list(l = 78, r = 28, b = 82, t = 24),
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.22)
      ) %>%
      config(displayModeBar = TRUE, displaylogo = FALSE, responsive = TRUE, modeBarButtonsToRemove = c("lasso2d", "select2d"), toImageButtonOptions = list(format = "png", scale = 2))
  })
  
  output$plot_korelasi_zoning <- renderPlotly({
    d <- ringkasan_skala %>%
      filter(Skala %in% c("Makro - Chicago Sides (9)", "Makro - Zona Alternatif (9)")) %>%
      transmute(
        Skala = factor(
          Skala,
          levels = c("Makro - Chicago Sides (9)", "Makro - Zona Alternatif (9)"),
          labels = c("Sides (9)", "Zona (9)")
        ),
        Korelasi
      )
    
    p <- ggplot(d, aes(x = Skala, y = Korelasi)) +
      geom_hline(yintercept = 0, color = "#B0D5E8", linewidth = 0.55) +
      geom_col(
        aes(fill = Skala),
        width = 0.58,
        show.legend = FALSE
      ) +
      geom_text(
        aes(label = sprintf("%.3f", Korelasi)),
        vjust = ifelse(d$Korelasi >= 0, -0.65, 1.5),
        size = 4.3,
        fontface = "bold",
        color = "#23483E"
      ) +
      scale_fill_manual(values = c(
        "Sides (9)" = "#588333",
        "Zona (9)" = "#6E72BB"
      )) +
      scale_x_discrete(labels = c("Sides (9)", "Zona (9)")) +
      scale_y_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.25),
                         expand = expansion(mult = c(0.02, 0.10))) +
      theme_minimal(base_size = 14) +
      labs(x = NULL, y = "Korelasi kemiskinan–kejahatan") +
      theme(
        text = element_text(family = "sans", color = "#23483E"),
        axis.text.x = element_text(size = 11.5, face = "bold", color = "#23483E",
                                   margin = margin(t = 12)),
        axis.text.y = element_text(size = 11, color = "#588333"),
        axis.title.y = element_text(face = "bold", size = 12, margin = margin(r = 12)),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_line(color = "#EAF4EF", linewidth = 0.55),
        plot.margin = margin(16, 24, 16, 18)
      )
    
    ggplotly(p, tooltip = c("x", "y")) %>%
      layout(
        autosize = TRUE,
        height = 410,
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        font = list(family = "Inter, Arial, sans-serif", color = "#23483E", size = 13),
        margin = list(l = 88, r = 26, b = 82, t = 24)
      ) %>%
      config(displayModeBar = TRUE, displaylogo = FALSE, responsive = TRUE, modeBarButtonsToRemove = c("lasso2d", "select2d"), toImageButtonOptions = list(format = "png", scale = 2))
  })
  
  
  output$tabel_zoning_spasial <- renderDT({
    d <- ringkasan_skala %>%
      filter(Skala %in% c(
        "Makro - Chicago Sides (9)",
        "Makro - Zona Alternatif (9)"
      )) %>%
      rename(
        `Tingkat wilayah` = Skala,
        `Korelasi kemiskinan-kejahatan` = Korelasi,
        `Moran's I kemiskinan` = Moran_Pov,
        `p-value kemiskinan` = P_Pov,
        `Moran's I kejahatan` = Moran_Crime,
        `p-value kejahatan` = P_Crime
      )
    
    datatable(
      d,
      options = list(pageLength = 2, dom = "t", scrollX = TRUE),
      rownames = FALSE
    ) %>%
      formatRound(columns = c(2, 3, 5, 7), digits = 4) %>%
      formatSignif(columns = c(4, 6), digits = 4)
  })
  
  # -------- Zoning effect --------
  output$map_zona <- renderLeaflet({
    pal <- colorFactor(
      palette = c(
        "#7C428C", "#588333", "#B0D5E8", "#6E72BB",
        "#F4F28E", "#D33243", "#A9BF53", "#3B9890", "#F29BB9"
      ),
      domain = peta_zona$Zona_Alternatif
    )
    peta_zona_map <- sf::st_transform(peta_zona_map, 4326)
    bbox_zona <- sf::st_bbox(peta_zona_map)
    
    leaflet(peta_zona_map, options = leafletOptions(zoomControl = TRUE, minZoom = 9, maxZoom = 16)) %>%
      addTiles(urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
               attribution = "&copy; OpenStreetMap contributors") %>%
      addPolygons(
        fillColor = ~pal(Zona_Alternatif),
        fillOpacity = 0.98,
        color = "#FFFFFF",
        weight = 1.5,
        popup = ~paste0(
          "<b>Zona ", Zona_Alternatif, "</b><br>",
          "Jumlah area: ", n_area, "<br>",
          "Pov185 agregat: ", round(Pov185_mean, 2), "<br>",
          "Crime agregat: ", round(PropCrime_mean, 4)
        )
      ) %>%
      addLegend(
        "bottomright",
        pal = pal,
        values = ~Zona_Alternatif,
        title = "Random Region Growing"
      ) %>%
      fitBounds(
        lng1 = unname(bbox_zona["xmin"]),
        lat1 = unname(bbox_zona["ymin"]),
        lng2 = unname(bbox_zona["xmax"]),
        lat2 = unname(bbox_zona["ymax"])
      )
  })
  
  output$tabel_zoning <- renderDT({
    d <- ringkasan_zoning %>%
      rename(
        `Variabel` = Variabel,
        `Kategori tetap` = Tetap,
        `Kategori berubah` = Berubah,
        `% tetap` = Persen_Tetap,
        `% berubah` = Persen_Berubah
      )
    
    datatable(
      d,
      options = list(pageLength = 5, dom = "t", scrollX = TRUE),
      rownames = FALSE
    ) %>%
      formatRound(columns = c("% tetap", "% berubah"), digits = 2)
  })
  
  output$perubahan_pov <- renderDT({
    d <- peta_zoning_effect %>%
      st_drop_geometry() %>%
      filter(Selisih_Pov != 0) %>%
      transmute(
        `Kode area` = ComAreaID,
        `Community Area` = community,
        `Chicago Side` = Side,
        `Zona alternatif` = Zona_Alternatif,
        `Kategori di Side` = as.character(Kat_Pov_Side),
        `Kategori di zona` = as.character(Kat_Pov_Alt),
        `Status perubahan` = paste0(
          '<span class="status-badge status-', tolower(Arah_Pov), '">', Arah_Pov, '</span>'
        ),
        `Selisih kategori` = Selisih_Pov
      )
    
    datatable(d, options = list(pageLength = 8, scrollX = TRUE),
              rownames = FALSE, escape = FALSE)
  })
  
  output$perubahan_crime <- renderDT({
    d <- peta_zoning_effect %>%
      st_drop_geometry() %>%
      filter(Selisih_Crime != 0) %>%
      transmute(
        `Kode area` = ComAreaID,
        `Community Area` = community,
        `Chicago Side` = Side,
        `Zona alternatif` = Zona_Alternatif,
        `Kategori di Side` = as.character(Kat_Crime_Side),
        `Kategori di zona` = as.character(Kat_Crime_Alt),
        `Status perubahan` = paste0(
          '<span class="status-badge status-', tolower(Arah_Crime), '">', Arah_Crime, '</span>'
        ),
        `Selisih kategori` = Selisih_Crime
      )
    
    datatable(d, options = list(pageLength = 8, scrollX = TRUE),
              rownames = FALSE, escape = FALSE)
  })
  
  output$narasi_zoning <- renderUI({
    persen_berubah_crime <- ringkasan_zoning$Persen_Berubah[2]
    div(
      class = "zoning-highlight",
      div(class = "zoning-highlight-kicker", "TEMUAN PALING MENONJOL"),
      div(
        class = "zoning-highlight-title",
        paste0(
          "Korelasi berubah dari ", sprintf("%.3f", kor_side),
          " pada Chicago Sides menjadi ", sprintf("%.3f", kor_zona),
          " pada zona alternatif."
        )
      ),
      div(
        class = "zoning-highlight-copy",
        paste0(
          sprintf("%.2f%%", persen_berubah_crime),
          " Community Areas berubah kategori kejahatan setelah pembagian zona diubah."
        )
      ),
      div(
        class = "zoning-highlight-foot",
        "Temuan ini menunjukkan bahwa hasil agregasi dapat sensitif terhadap konfigurasi batas wilayah."
      )
    )
  })
  
  # -------- Perbandingan statistik khusus zoning effect --------
  output$plot_moran_zoning_skater <- renderPlotly({
    d <- ringkasan_skala %>%
      filter(Skala %in% c("Makro - Chicago Sides (9)", "Makro - SKATER (9)")) %>%
      select(Skala, Moran_Pov, Moran_Crime) %>%
      pivot_longer(
        cols = c(Moran_Pov, Moran_Crime),
        names_to = "Variabel",
        values_to = "Moran_I"
      ) %>%
      mutate(
        Variabel = recode(
          Variabel,
          Moran_Pov = "Kemiskinan",
          Moran_Crime = "Kejahatan Properti"
        ),
        Skala = factor(
          Skala,
          levels = c("Makro - Chicago Sides (9)", "Makro - SKATER (9)"),
          labels = c("Sides (9)", "Zona (9)")
        )
      )
    
    p <- ggplot(d, aes(x = Skala, y = Moran_I, fill = Variabel)) +
      geom_hline(yintercept = 0, color = "#B0D5E8", linewidth = 0.55) +
      geom_col(position = position_dodge(width = 0.72), width = 0.60) +
      geom_text(
        aes(label = sprintf("%.3f", Moran_I)),
        position = position_dodge(width = 0.72),
        vjust = ifelse(d$Moran_I >= 0, -0.55, 1.45),
        size = 4.1,
        fontface = "bold",
        color = "#23483E"
      ) +
      scale_fill_manual(values = c(
        "Kemiskinan" = warna$electric_blue,
        "Kejahatan Properti" = warna$vivid_pink
      )) +
      scale_x_discrete(labels = c("Sides (9)", "Zona (9)")) +
      scale_y_continuous(expand = expansion(mult = c(0.14, 0.22))) +
      theme_minimal(base_size = 14) +
      labs(x = NULL, y = "Global Moran's I", fill = "Variabel") +
      theme(
        text = element_text(family = "sans", color = "#23483E"),
        axis.text.x = element_text(size = 11.5, face = "bold", color = "#23483E",
                                   margin = margin(t = 12)),
        axis.text.y = element_text(size = 11, color = "#588333"),
        axis.title.y = element_text(face = "bold", size = 12, margin = margin(r = 12)),
        legend.title = element_text(face = "bold", size = 11),
        legend.text = element_text(size = 11),
        legend.position = "bottom",
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_line(color = "#EAF4EF", linewidth = 0.55),
        plot.margin = margin(16, 22, 16, 18)
      )
    
    ggplotly(p, tooltip = c("x", "y", "fill")) %>%
      layout(
        autosize = TRUE,
        height = 410,
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        font = list(family = "Inter, Arial, sans-serif", color = "#23483E", size = 13),
        margin = list(l = 78, r = 28, b = 82, t = 24),
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.22)
      ) %>%
      config(displayModeBar = TRUE, displaylogo = FALSE, responsive = TRUE, modeBarButtonsToRemove = c("lasso2d", "select2d"), toImageButtonOptions = list(format = "png", scale = 2))
  })
  
  output$plot_korelasi_zoning_skater <- renderPlotly({
    d <- ringkasan_skala %>%
      filter(Skala %in% c("Makro - Chicago Sides (9)", "Makro - SKATER (9)")) %>%
      transmute(
        Skala = factor(
          Skala,
          levels = c("Makro - Chicago Sides (9)", "Makro - SKATER (9)"),
          labels = c("Sides (9)", "Zona (9)")
        ),
        Korelasi
      )
    
    p <- ggplot(d, aes(x = Skala, y = Korelasi)) +
      geom_hline(yintercept = 0, color = "#B0D5E8", linewidth = 0.55) +
      geom_col(
        aes(fill = Skala),
        width = 0.58,
        show.legend = FALSE
      ) +
      geom_text(
        aes(label = sprintf("%.3f", Korelasi)),
        vjust = ifelse(d$Korelasi >= 0, -0.65, 1.5),
        size = 4.3,
        fontface = "bold",
        color = "#23483E"
      ) +
      scale_fill_manual(values = c(
        "Sides (9)" = "#588333",
        "Zona (9)" = "#6E72BB"
      )) +
      scale_x_discrete(labels = c("Sides (9)", "Zona (9)")) +
      scale_y_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.25),
                         expand = expansion(mult = c(0.02, 0.10))) +
      theme_minimal(base_size = 14) +
      labs(x = NULL, y = "Korelasi kemiskinan–kejahatan") +
      theme(
        text = element_text(family = "sans", color = "#23483E"),
        axis.text.x = element_text(size = 11.5, face = "bold", color = "#23483E",
                                   margin = margin(t = 12)),
        axis.text.y = element_text(size = 11, color = "#588333"),
        axis.title.y = element_text(face = "bold", size = 12, margin = margin(r = 12)),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_line(color = "#EAF4EF", linewidth = 0.55),
        plot.margin = margin(16, 24, 16, 18)
      )
    
    ggplotly(p, tooltip = c("x", "y")) %>%
      layout(
        autosize = TRUE,
        height = 410,
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        font = list(family = "Inter, Arial, sans-serif", color = "#23483E", size = 13),
        margin = list(l = 88, r = 26, b = 82, t = 24)
      ) %>%
      config(displayModeBar = TRUE, displaylogo = FALSE, responsive = TRUE, modeBarButtonsToRemove = c("lasso2d", "select2d"), toImageButtonOptions = list(format = "png", scale = 2))
  })
  
  
  output$tabel_zoning_spasial_skater <- renderDT({
    d <- ringkasan_skala %>%
      filter(Skala %in% c(
        "Makro - Chicago Sides (9)",
        "Makro - SKATER (9)"
      )) %>%
      rename(
        `Tingkat wilayah` = Skala,
        `Korelasi kemiskinan-kejahatan` = Korelasi,
        `Moran's I kemiskinan` = Moran_Pov,
        `p-value kemiskinan` = P_Pov,
        `Moran's I kejahatan` = Moran_Crime,
        `p-value kejahatan` = P_Crime
      )
    
    datatable(
      d,
      options = list(pageLength = 2, dom = "t", scrollX = TRUE),
      rownames = FALSE
    ) %>%
      formatRound(columns = c(2, 3, 5, 7), digits = 4) %>%
      formatSignif(columns = c(4, 6), digits = 4)
  })
  
  # -------- Zoning effect --------
  output$map_zona_skater <- renderLeaflet({
    pal <- colorFactor(
      palette = c(
        "#7C428C", "#588333", "#B0D5E8", "#6E72BB",
        "#F4F28E", "#D33243", "#A9BF53", "#3B9890", "#F29BB9"
      ),
      domain = peta_skater$Zona_SKATER
    )
    peta_skater_map <- sf::st_transform(peta_skater_map, 4326)
    bbox_zona <- sf::st_bbox(peta_skater_map)
    
    leaflet(peta_skater_map, options = leafletOptions(zoomControl = TRUE, minZoom = 9, maxZoom = 16)) %>%
      addTiles(urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
               attribution = "&copy; OpenStreetMap contributors") %>%
      addPolygons(
        fillColor = ~pal(Zona_SKATER),
        fillOpacity = 0.98,
        color = "#FFFFFF",
        weight = 1.5,
        popup = ~paste0(
          "<b>Zona ", Zona_SKATER, "</b><br>",
          "Jumlah area: ", n_area, "<br>",
          "Pov185 agregat: ", round(Pov185_mean, 2), "<br>",
          "Crime agregat: ", round(PropCrime_mean, 4)
        )
      ) %>%
      addLegend(
        "bottomright",
        pal = pal,
        values = ~Zona_SKATER,
        title = "SKATER"
      ) %>%
      fitBounds(
        lng1 = unname(bbox_zona["xmin"]),
        lat1 = unname(bbox_zona["ymin"]),
        lng2 = unname(bbox_zona["xmax"]),
        lat2 = unname(bbox_zona["ymax"])
      )
  })
  
  output$tabel_zoning_skater <- renderDT({
    d <- ringkasan_zoning_skater %>%
      rename(
        `Variabel` = Variabel,
        `Kategori tetap` = Tetap,
        `Kategori berubah` = Berubah,
        `% tetap` = Persen_Tetap,
        `% berubah` = Persen_Berubah
      )
    
    datatable(
      d,
      options = list(pageLength = 5, dom = "t", scrollX = TRUE),
      rownames = FALSE
    ) %>%
      formatRound(columns = c("% tetap", "% berubah"), digits = 2)
  })
  
  output$perubahan_pov_skater <- renderDT({
    d <- peta_zoning_effect_skater %>%
      st_drop_geometry() %>%
      filter(Selisih_Pov != 0) %>%
      transmute(
        `Kode area` = ComAreaID,
        `Community Area` = community,
        `Chicago Side` = Side,
        `Zona SKATER` = Zona_SKATER,
        `Kategori di Side` = as.character(Kat_Pov_Side),
        `Kategori di zona` = as.character(Kat_Pov_Alt),
        `Status perubahan` = paste0(
          '<span class="status-badge status-', tolower(Arah_Pov), '">', Arah_Pov, '</span>'
        ),
        `Selisih kategori` = Selisih_Pov
      )
    
    datatable(d, options = list(pageLength = 8, scrollX = TRUE),
              rownames = FALSE, escape = FALSE)
  })
  
  output$perubahan_crime_skater <- renderDT({
    d <- peta_zoning_effect_skater %>%
      st_drop_geometry() %>%
      filter(Selisih_Crime != 0) %>%
      transmute(
        `Kode area` = ComAreaID,
        `Community Area` = community,
        `Chicago Side` = Side,
        `Zona SKATER` = Zona_SKATER,
        `Kategori di Side` = as.character(Kat_Crime_Side),
        `Kategori di zona` = as.character(Kat_Crime_Alt),
        `Status perubahan` = paste0(
          '<span class="status-badge status-', tolower(Arah_Crime), '">', Arah_Crime, '</span>'
        ),
        `Selisih kategori` = Selisih_Crime
      )
    
    datatable(d, options = list(pageLength = 8, scrollX = TRUE),
              rownames = FALSE, escape = FALSE)
  })
  
  output$narasi_zoning_skater <- renderUI({
    persen_berubah_crime <- ringkasan_zoning_skater$Persen_Berubah[2]
    div(
      class = "zoning-highlight",
      div(class = "zoning-highlight-kicker", "TEMUAN PALING MENONJOL"),
      div(
        class = "zoning-highlight-title",
        paste0(
          "Korelasi berubah dari ", sprintf("%.3f", kor_side),
          " pada Chicago Sides menjadi ", sprintf("%.3f", kor_skater),
          " pada zona SKATER."
        )
      ),
      div(
        class = "zoning-highlight-copy",
        paste0(
          sprintf("%.2f%%", persen_berubah_crime),
          " Community Areas berubah kategori kejahatan setelah pembagian zona diubah."
        )
      ),
      div(
        class = "zoning-highlight-foot",
        "Temuan ini menunjukkan bahwa hasil agregasi dapat sensitif terhadap konfigurasi batas wilayah."
      )
    )
  })
  
  # -------- Data --------
  output$tabel_data_mikro <- renderDT({
    d <- peta_merged %>%
      st_drop_geometry() %>%
      select(
        ComAreaID, community, Side,
        Pov185P, PropCrRt,
        Kat_Pov_Mikro, Kat_Crime_Mikro,
        Zona_Alternatif, Zona_SKATER
      )
    
    datatable(d, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) %>%
      formatRound(columns = intersect(c("Pov185P", "Pov185_mean"), names(d)), digits = 2) %>%
      formatRound(columns = intersect(c("PropCrRt", "PropCrime_mean"), names(d)), digits = 4)
  })
  
  output$tabel_data_side <- renderDT({
    d <- peta_side %>%
      st_drop_geometry() %>%
      select(Side, n_area, Pov185_mean, PropCrime_mean, Kat_Pov_Side, Kat_Crime_Side)
    
    datatable(d, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) %>%
      formatRound(columns = intersect(c("Pov185P", "Pov185_mean"), names(d)), digits = 2) %>%
      formatRound(columns = intersect(c("PropCrRt", "PropCrime_mean"), names(d)), digits = 4)
  })
  
  output$tabel_data_zona <- renderDT({
    d <- peta_zona %>%
      st_drop_geometry() %>%
      select(Zona_Alternatif, n_area, Pov185_mean, PropCrime_mean, Kat_Pov_Alt, Kat_Crime_Alt)
    
    datatable(d, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) %>%
      formatRound(columns = intersect(c("Pov185P", "Pov185_mean"), names(d)), digits = 2) %>%
      formatRound(columns = intersect(c("PropCrRt", "PropCrime_mean"), names(d)), digits = 4)
  })
  
  # -------- Tambahan hasil MAUP --------
  for (n in names(perbandingan)) local({
    id <- n
    p <- perbandingan[[id]]
    d <- ringkasan_lengkap[match(c(p$a, p$b), ringkasan_lengkap$Skema), ]
    d$Skala <- factor(d$Skala, levels = d$Skala)
    
    output[[paste0(id, "_cor")]] <- renderPlotly({
      data_plot <- d %>%
        select(Skala, Korelasi, Spearman) %>%
        pivot_longer(-Skala, names_to = "Metode", values_to = "r") %>%
        mutate(Metode = recode(Metode, Korelasi = "Pearson"))
      bar_dua(data_plot, "Skala", "r", "Metode", c("#6E72BB", "#A9BF53"), "Korelasi")
    })
    
    output[[paste0(id, "_summary")]] <- renderDT({
      dt(ringkas_ubah(id) %>% select(-Metode))
    })
    
    output[[paste0(id, "_change_map")]] <- renderLeaflet({
      v <- input[[paste0(id, "_var")]]
      req(v)
      x <- peta_perubahan_tampil[[paste(id, v, sep = "|")]]
      note_map(x, unname(warna_perubahan[x$Arah]), "Arah perubahan",
               colors = warna_perubahan,
               popup = paste0("<b>", htmltools::htmlEscape(x$community), "</b><br>",
                              x$Sebelum, " -> ", x$Sesudah, "<br>Selisih: ", x$Selisih))
    })
    
    output[[paste0(id, "_delta")]] <- renderDT(dt(selisih_stat[[id]]))
    
    for (v in names(variabel_lengkap)) local({
      vv <- v
      suffix <- if (vv == "Kemiskinan") "pov" else "crime"
      key <- paste(id, vv, sep = "|")
      output[[paste0(id, "_trans_", suffix)]] <- renderDT({
        x <- transisi[[key]]
        dt(cbind(Sebelum = rownames(x), x))
      })
      if (id == "Scale") {
        output[[paste0(id, "_change_", suffix)]] <- renderDT({
          dt(perubahan[[key]] %>% filter(Selisih != 0) %>%
               select(ComAreaID, community, Side, Sebelum, Sesudah,
                      Selisih, Arah, Nilai_Sebelum, Nilai_Sesudah))
        })
      }
    })
  })
  
  # -------- Sensitivitas bobot spasial --------
  output$sens_plot <- renderPlotly({
    req(input$sens_var)
    d <- tabel_moran_lengkap %>% filter(Variabel == input$sens_var)
    d$Skema <- factor(label_skema[d$Skema], levels = unname(label_skema))
    bar_dua(d, "Skema", "Moran_I", "Bobot", c("#0998A3", "#6E72BB", "#A9BF53"), "Moran's I")
  })
  output$moran_all <- renderDT(dt(tabel_moran_lengkap))
  output$moran_delta <- renderDT(dt(tabel_selisih_bobot))
  output$lisa_all <- renderDT(dt(tabel_lisa_signifikan))
  output$perubahan_all <- renderDT(dt(tabel_perubahan))
  
  output$lisa_sens_plot <- renderPlotly({
    req(input$sens_var)
    d <- tabel_lisa_signifikan %>% filter(Variabel == input$sens_var)
    d$Skema <- factor(label_skema[d$Skema], levels = unname(label_skema))
    gg(ggplot(d, aes(Skema, Persen_Signifikan, fill = Koreksi)) +
         geom_col(position = "dodge") + facet_wrap(~Bobot) +
         scale_fill_manual(values = c(Raw = "#0998A3", BH = "#D14063")) +
         theme_minimal() + labs(x = NULL, y = "Persentase signifikan (%)") +
         theme(axis.text.x = element_text(angle = 35, hjust = 1)))
  })
  
  # -------- Variasi antar dan dalam kelompok --------
  output$variasi_all <- renderDT({
    dt(ringkasan_lengkap %>% select(Skala, Mean_Pov, SD_Pov, CV_Pov, Range_Pov,
                                    Mean_Crime, SD_Crime, CV_Crime, Range_Crime))
  })
  output$within_table <- renderDT({
    req(input$within_skema)
    dt(within[[input$within_skema]])
  })
  output$eta2 <- renderDT(dt(tabel_eta2))
  output$within_plot <- renderPlotly({
    req(input$within_skema, input$within_var)
    d <- st_drop_geometry(peta_merged)
    d$Kelompok <- as.character(d[[kolom_id[[input$within_skema]]]])
    d$Nilai <- d[[if (input$within_var == "Kemiskinan") "Pov185P" else "PropCrRt"]]
    gg(ggplot(d, aes(Kelompok, Nilai)) +
         geom_boxplot(fill = if (input$within_var == "Kemiskinan") "#0998A3" else "#D14063") +
         coord_flip() + theme_minimal() + labs(x = NULL, y = input$within_var))
  })
  
  # -------- Tambahan data --------
  output$deskriptif <- renderDT({
    d <- bind_rows(lapply(c("Pov185P", "PropCrRt"), function(v) {
      x <- peta_merged[[v]]
      data.frame(Variabel = v, N = length(x), Mean = mean(x), Median = median(x),
                 SD = sd(x), Min = min(x), Max = max(x),
                 Q1 = unname(quantile(x, .25)), Q3 = unname(quantile(x, .75)), IQR = IQR(x))
    }))
    dt(d)
  })
  output$hist_pov <- renderPlotly({
    gg(ggplot(st_drop_geometry(peta_merged), aes(Pov185P)) +
         geom_histogram(bins = 10, fill = "#0998A3", color = "white") +
         theme_minimal() + labs(x = "Pov185P", y = "Frekuensi"))
  })
  output$hist_crime <- renderPlotly({
    gg(ggplot(st_drop_geometry(peta_merged), aes(PropCrRt)) +
         geom_histogram(bins = 10, fill = "#D14063", color = "white") +
         theme_minimal() + labs(x = "PropCrRt", y = "Frekuensi"))
  })
  output$data_skater <- renderDT({
    dt(skema_lengkap$SKATER %>% select(Wilayah, n_area, Pov185_mean,
                                       PropCrime_mean, Kat_Pov, Kat_Crime))
  })
  output$cek_output <- renderDT(dt(cek_output))
  
  # Pengaturan output peta dilakukan setelah renderLeaflet didaftarkan.
  outputOptions(output, "map_penting", suspendWhenHidden = FALSE)
  outputOptions(output, "map_lisa", suspendWhenHidden = FALSE)
  outputOptions(output, "map_zona", suspendWhenHidden = FALSE)
  outputOptions(output, "map_zona_skater", suspendWhenHidden = FALSE)
}

# -------------------------
# 18. JALANKAN APLIKASI
# -------------------------
shinyApp(ui = ui, server = server)
