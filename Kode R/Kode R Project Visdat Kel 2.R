# 0. MEMANGGIL LIBRARY
library(readxl)
library(dplyr)
library(ggplot2)
library(ggcorrplot)
library(scales)

# 1. MEMBACA, MEMBERSIHKAN, DAN MENGONVERSI KOLOM KE NUMERIK
df_padi <- read_excel(
  "D:/Project Visdat UAS (Kel 2)/Dataset/Luas Panen, Produksi, dan Produktivitas Padi Menurut Provinsi, 2024.xlsx",
  skip = 4,
  col_names = c("Provinsi", "Luas_Panen", "Produktivitas", "Produksi")
) %>%
  mutate(
    Provinsi = trimws(toupper(Provinsi)),
    Luas_Panen = as.numeric(Luas_Panen),
    Produktivitas = as.numeric(Produktivitas),
    Produksi = as.numeric(Produksi)
  ) %>%
  filter(Provinsi != "INDONESIA", !is.na(Produksi))

head(df_padi)


df_pou <- read_excel(
  "D:/Project Visdat UAS (Kel 2)/Dataset/Prevalensi Ketidakcukupan Konsumsi Pangan, 2025.xlsx",
  skip = 3,
  col_names = c("Provinsi", "PoU")
) %>%
  mutate(
    Provinsi = trimws(toupper(Provinsi)),
    PoU = as.numeric(PoU)
  ) %>%
  filter(Provinsi != "INDONESIA", !is.na(PoU))

View(df_pou)


# 2. MENGGABUNGKAN KEDUA DATASET (38 PROVINSI)
df_gabungan <- inner_join(df_padi, df_pou, by = "Provinsi")

# Pastikan tipe data sudah numerik dan jumlah baris = 38
str(df_gabungan)

# 3. UJI NORMALITAS (SHAPIRO-WILK)
shapiro.test(df_gabungan$Produksi)

shapiro.test(df_gabungan$Produktivitas)

shapiro.test(df_gabungan$PoU)

# 4. ANALISIS KORELASI (PEARSON & SPEARMAN)
cor.test(df_gabungan$Produksi, df_gabungan$PoU,
         method = "pearson")

cor.test(df_gabungan$Produksi, df_gabungan$PoU,
         method = "spearman")

cor.test(df_gabungan$Produktivitas, df_gabungan$PoU,
         method = "pearson")

cor.test(df_gabungan$Produktivitas, df_gabungan$PoU,
         method = "spearman")

cor.test(df_gabungan$Luas_Panen, df_gabungan$PoU,
         method = "spearman")

# 5. MATRIKS KORELASI & VISUALISASI
variabel_num <- df_gabungan %>%
  select(Luas_Panen, Produktivitas, Produksi, PoU)

matriks_cor <- cor(variabel_num, method = "spearman")

print(round(matriks_cor, 4))


# Visualisasi 1: HEATMAP KORELASI
# 1. Pilih hanya 3 variabel (tanpa kolom Produksi)
variabel_num <- df_gabungan %>%
  select(Luas_Panen, Produktivitas, PoU)

# 2. Hitung matriks korelasi Spearman
matriks_cor <- cor(variabel_num, method = "spearman")
print(round(matriks_cor, 4))

# 3. Buat Heatmap Korelasi
ggcorrplot(
  matriks_cor,
  method = "square",
  type = "lower",
  lab = TRUE,
  lab_size = 4.5,
  colors = c("#B2182B", "white", "#2166AC"),
  title = "Matriks Korelasi Spearman: Luas Panen, Produktivitas (2024) & PoU (2025)",
  ggtheme = theme_minimal()
)

# Visualisasi 2: SCATTER PLOT 1 (PRODUKTIVITAS PADI VS PoU)
ggplot(df_gabungan, aes(x = Produktivitas, y = PoU)) +
  geom_point(color = "#1B7837", size = 3, alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE,
              color = "#D95F02", fill = "#FDB863", alpha = 0.2) +
  geom_text(
    aes(label = ifelse(PoU > 20 | Produktivitas > 58,
                       Provinsi, "")),
    vjust = -0.7, size = 2.8, check_overlap = TRUE
  ) +
  labs(
    title = "Hubungan Produktivitas Padi (2024) dan Ketidakcukupan Pangan (2025)",
    subtitle = "Cakupan 38 Provinsi di Indonesia (Sumber: BPS)",
    x = "Produktivitas Padi (Kuintal/Hektar)",
    y = "Prevalensi Ketidakcukupan Konsumsi Pangan / PoU (%)"
  ) +
  theme_minimal()


# Visualisasi 3: Horizontal Bar Chart
# Rata-rata PoU Nasional dari tabel BPS (7.89%)
rata_nasional_pou <- 7.89

# Membuat kategori status berdasarkan rata-rata nasional
df_bar <- df_gabungan %>%
  mutate(
    Status = ifelse(PoU > rata_nasional_pou, "Di Atas Rata-Rata Nasional", "Di Bawah/Sama dengan Nasional")
  )

ggplot(df_bar, aes(x = reorder(Provinsi, PoU), y = PoU, fill = Status)) +
  geom_col(width = 0.75) +
  geom_hline(yintercept = rata_nasional_pou, linetype = "dashed", color = "black", linewidth = 0.8) +
  geom_text(aes(label = sprintf("%.1f%%", PoU)), hjust = -0.15, size = 2.6) +
  coord_flip() +
  scale_fill_manual(values = c(
    "Di Atas Rata-Rata Nasional" = "#D73027",
    "Di Bawah/Sama dengan Nasional" = "#4575B4"
  )) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  annotate(
    "text", x = 5, y = rata_nasional_pou + 0.8,
    label = "Rata-rata Nasional (7.89%)", hjust = 0, size = 3, fontface = "italic"
  ) +
  labs(
    title = "Peringkat Prevalensi Ketidakcukupan Konsumsi Pangan (PoU) 2025",
    subtitle = "Perbandingan 38 Provinsi terhadap Rata-Rata Nasional (Sumber: BPS)",
    x = NULL,
    y = "Prevalensi Ketidakcukupan Konsumsi Pangan / PoU (%)",
    fill = "Kategori"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    axis.text.y = element_text(size = 7.5)
  )


# 6. TAMBAHAN: PEMERIKSAAN KUALITAS DATA
# Memeriksa jumlah baris dan kolom
dim(df_gabungan)

# Memeriksa nama variabel
names(df_gabungan)

# Memeriksa tipe data
str(df_gabungan)

# Memeriksa missing value setiap variabel
colSums(is.na(df_gabungan))

# Memeriksa jumlah data duplikat
sum(duplicated(df_gabungan))

# Memeriksa jumlah provinsi
n_distinct(df_gabungan$Provinsi)

# Memeriksa nama provinsi yang muncul lebih dari satu kali
df_gabungan %>%
  count(Provinsi) %>%
  filter(n > 1)

# Memeriksa provinsi pada data padi yang tidak ditemukan
# pada dataset PoU
anti_join(df_padi, df_pou, by = "Provinsi")

# Memeriksa provinsi pada data PoU yang tidak ditemukan
# pada dataset padi
anti_join(df_pou, df_padi, by = "Provinsi")

# 7. TAMBAHAN: MEMERIKSA NILAI YANG TIDAK WAJAR
# Memeriksa nilai negatif pada indikator padi
df_gabungan %>%
  filter(
    Luas_Panen < 0 |
      Produktivitas < 0 |
      Produksi < 0
  )

# Memeriksa nilai PoU di luar rentang 0-100 persen
df_gabungan %>%
  filter(PoU < 0 | PoU > 100)

# 8. TAMBAHAN: STATISTIK DESKRIPTIF
statistik_deskriptif <- df_gabungan %>%
  summarise(
    across(
      c(Luas_Panen, Produktivitas, Produksi, PoU),
      list(
        Minimum = ~min(.x, na.rm = TRUE),
        Maksimum = ~max(.x, na.rm = TRUE),
        Rata_rata = ~mean(.x, na.rm = TRUE),
        Median = ~median(.x, na.rm = TRUE),
        Standar_Deviasi = ~sd(.x, na.rm = TRUE)
      )
    )
  )

print(statistik_deskriptif)

# 9. TAMBAHAN: MENAMPILKAN HASIL KORELASI DALAM TABEL
# Membuat fungsi untuk mengambil hasil korelasi
ambil_korelasi <- function(x, y, metode, nama_x) {
  
  hasil <- cor.test(x, y, method = metode)
  
  data.frame(
    Variabel = nama_x,
    Metode = metode,
    Koefisien = as.numeric(hasil$estimate),
    P_Value = hasil$p.value
  )
}

# Menggabungkan hasil pengujian korelasi
hasil_korelasi <- bind_rows(
  
  ambil_korelasi(
    df_gabungan$Produksi,
    df_gabungan$PoU,
    "pearson",
    "Produksi - PoU"
  ),
  
  ambil_korelasi(
    df_gabungan$Produksi,
    df_gabungan$PoU,
    "spearman",
    "Produksi - PoU"
  ),
  
  ambil_korelasi(
    df_gabungan$Produktivitas,
    df_gabungan$PoU,
    "pearson",
    "Produktivitas - PoU"
  ),
  
  ambil_korelasi(
    df_gabungan$Produktivitas,
    df_gabungan$PoU,
    "spearman",
    "Produktivitas - PoU"
  ),
  
  ambil_korelasi(
    df_gabungan$Luas_Panen,
    df_gabungan$PoU,
    "spearman",
    "Luas Panen - PoU"
  )
)

print(hasil_korelasi)

# 10. TAMBAHAN: INTERPRETASI OTOMATIS HASIL KORELASI
# Menginterpretasikan kekuatan korelasi
interpretasi_korelasi <- function(r) {
  
  if (abs(r) < 0.20) {
    kekuatan <- "sangat lemah"
  } else if (abs(r) < 0.40) {
    kekuatan <- "lemah"
  } else if (abs(r) < 0.60) {
    kekuatan <- "sedang"
  } else if (abs(r) < 0.80) {
    kekuatan <- "kuat"
  } else {
    kekuatan <- "sangat kuat"
  }
  
  arah <- ifelse(r < 0, "negatif", "positif")
  
  paste("Hubungan", arah, "dengan kekuatan", kekuatan)
}

# Menambahkan kolom interpretasi
hasil_korelasi <- hasil_korelasi %>%
  mutate(
    Interpretasi = sapply(Koefisien, interpretasi_korelasi),
    Keputusan = ifelse(
      P_Value < 0.05,
      "Signifikan",
      "Tidak signifikan"
    )
  )

print(hasil_korelasi)

# 11. TAMBAHAN: MENYIMPAN HASIL ANALISIS
# Menyimpan data hasil penggabungan
write.csv(
  df_gabungan,
  "data_gabungan_padi_pou.csv",
  row.names = FALSE
)

# Menyimpan statistik deskriptif
write.csv(
  statistik_deskriptif,
  "statistik_deskriptif.csv",
  row.names = FALSE
)

# Menyimpan hasil korelasi
write.csv(
  hasil_korelasi,
  "hasil_korelasi.csv",
  row.names = FALSE
)

# 12. TAMBAHAN: MENYIMPAN VISUALISASI
# Menyimpan heatmap
grafik_heatmap <- ggcorrplot(
  matriks_cor,
  method = "square",
  type = "lower",
  lab = TRUE,
  lab_size = 4,
  colors = c("#B2182B", "white", "#2166AC"),
  title = "Matriks Korelasi Spearman: Indikator Padi (2024) vs PoU (2025)",
  ggtheme = theme_minimal()
)

ggsave(
  "heatmap_korelasi.png",
  plot = grafik_heatmap,
  width = 8,
  height = 6,
  dpi = 300
)


# Menyimpan scatter plot produktivitas vs PoU
grafik_produktivitas <- ggplot(
  df_gabungan,
  aes(x = Produktivitas, y = PoU)
) +
  geom_point(color = "#1B7837", size = 3, alpha = 0.8) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "#D95F02",
    fill = "#FDB863",
    alpha = 0.2
  ) +
  labs(
    title = "Hubungan Produktivitas Padi (2024) dan PoU (2025)",
    x = "Produktivitas Padi (Kuintal/Hektar)",
    y = "Prevalensi Ketidakcukupan Konsumsi Pangan / PoU (%)"
  ) +
  theme_minimal()

ggsave(
  "scatter_produktivitas_pou.png",
  plot = grafik_produktivitas,
  width = 8,
  height = 6,
  dpi = 300
)


# Menyimpan scatter plot produksi vs PoU
grafik_produksi <- ggplot(
  df_gabungan,
  aes(x = Produksi, y = PoU)
) +
  geom_point(color = "#2B8CBE", size = 3, alpha = 0.8) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "#E34A33",
    alpha = 0.2
  ) +
  scale_x_log10(labels = comma) +
  labs(
    title = "Hubungan Total Produksi Padi (2024) dan PoU (2025)",
    x = "Produksi Padi (Ton GKG - Skala Log10)",
    y = "Prevalensi Ketidakcukupan Konsumsi Pangan / PoU (%)"
  ) +
  theme_minimal()

ggsave(
  "scatter_produksi_pou.png",
  plot = grafik_produksi,
  width = 8,
  height = 6,
  dpi = 300
)
