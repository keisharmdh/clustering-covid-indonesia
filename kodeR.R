library(dplyr)
library(ggplot2)
library(lubridate)
library(stats)

# Data Preparation
dataset_covid <- read.csv(
  file = 'dataset_covid.csv',
  header = TRUE,
  sep = ","
)

# Kolom yang dipakai (Sama seperti perbaikan sebelumnya, menghilangkan kolom bermasalah)
kolom_penting <- c(
  "Date", "Province", "Location.Level", "Population", "Country", "Population.Density",
  "New.Cases", "New.Deaths", "Total.Cases", "Total.Deaths"
)
data_seleksi <- dataset_covid[, kolom_penting]
data_provinsi <- data_seleksi[data_seleksi$Location.Level == "Province", ]

# Convert ke Date di awal untuk filtering
data_provinsi$Date <- as.Date(data_provinsi$Date)

# === LANGKAH VALIDASI DAN KOREKSI MONOTONIK TOTAL KASUS/KEMATIAN ===
# Memastikan Total Cases dan Total Deaths selalu meningkat (monoton)
data_validasi <- data_provinsi %>%
  arrange(Province, Date) %>%
  group_by(Province) %>%
  mutate(
    # Jika Total.Cases hari ini lebih kecil dari Total.Cases kemarin, gunakan Total.Cases kemarin
    # Namun, karena New.Cases dan New.Deaths juga ada, kita bisa menggunakan cumsum dari New.Cases/Deaths
    # Pilihan 1: Isi NA dengan 0 pada New.Cases/New.Deaths untuk perhitungan kumulatif
    New.Cases = ifelse(is.na(New.Cases), 0, New.Cases),
    New.Deaths = ifelse(is.na(New.Deaths), 0, New.Deaths),
    
    # Pilihan 2: Recalculate Total Cases and Deaths using cumulative sum (lebih aman)
    Total.Cases.Recalculated = cumsum(New.Cases),
    Total.Deaths.Recalculated = cumsum(New.Deaths)
  ) %>%
  # Gunakan kolom yang dihitung ulang sebagai Total Cases/Deaths yang baru
  mutate(
    Total.Cases = Total.Cases.Recalculated,
    Total.Deaths = Total.Deaths.Recalculated
  ) %>%
  select(-Total.Cases.Recalculated, -Total.Deaths.Recalculated) %>% # Hapus kolom sementara
  ungroup()

# Hapus baris yang masih memiliki NA pada kolom penting yang diperlukan untuk K-Means
kolom_na_check <- c("Total.Cases", "Total.Deaths", "Population.Density")
data_bersih <- data_validasi[complete.cases(data_validasi[, kolom_na_check]), ]


# Hitung rasio kematian (setelah data divalidasi)
data_bersih$Rasio.Kematian <- ifelse(
  data_bersih$Total.Cases > 0,
  round((data_bersih$Total.Deaths / data_bersih$Total.Cases) * 100 , 2),
  0
)

# ===============================
# 1. Buat Kolom Bulan & Tahun
# ===============================
data_bersih$YearMonth <- format(data_bersih$Date, "%Y-%m")

# ===============================
# 2. Agregasi per Provinsi per Bulan
# ===============================
data_bulanan <- data_bersih %>%
  group_by(Province, YearMonth) %>%
  summarise(
    Avg_Cases = mean(Total.Cases, na.rm = TRUE),
    Avg_Deaths = mean(Total.Deaths, na.rm = TRUE),
    Avg_Rasio_Kematian = mean(Rasio.Kematian, na.rm = TRUE),
    Avg_PopDensity = mean(Population.Density, na.rm = TRUE),
    .groups = 'drop'
  )

# ... (Langkah 3 dan 4 K-Means dan Plot tetap sama)
# ===============================
# 3. K-MEANS dari data bulanan
# ===============================
data_kmeans <- data_bulanan %>%
  select(Avg_Cases, Avg_Deaths, Avg_Rasio_Kematian, Avg_PopDensity)

# Standarisasi
data_scaled <- scale(data_kmeans)
set.seed(123)
kmeans_result <- kmeans(data_scaled, centers = 3)

# Tambahkan cluster ke data bulanan
data_bulanan$Cluster <- as.factor(kmeans_result$cluster)

# ===============================
# 4. Scatter Plot per bulan (menggunakan data_bulanan hasil agregasi)
# ===============================
ggplot(data_bulanan, aes(
  x = Avg_Cases,
  y = Avg_Deaths,
  color = Province
)) +
  geom_point(alpha = 0.8, size = 3) +
  labs(
    title = "Scatter Plot Rata-rata Total Kasus vs Kematian (Per Bulan)\n(Data Kumulatif Telah Divalidasi)",
    x = "Rata-rata Total Kasus per Bulan",
    y = "Rata-rata Total Kematian per Bulan",
    color = "Provinsi"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold")
  )


ggplot(data_bulanan, aes(
  x = Avg_Cases,
  y = Avg_Deaths,
  color = Cluster # <-- Kunci: Menggunakan Cluster sebagai warna
)) +
  geom_point(alpha = 0.8, size = 3) +
  labs(
    title = "Visualisasi Penyebaran K-Means (Rata-rata Total Kasus vs Kematian)",
    x = "Rata-rata Total Kasus Kumulatif per Bulan",
    y = "Rata-rata Total Kematian Kumulatif per Bulan",
    color = "Cluster"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold")
  )
 