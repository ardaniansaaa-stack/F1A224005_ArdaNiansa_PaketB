# 1. DATA COLLECTION DAN EXPLORATORY DATA ANALYSIS (EDA)

folder_output <- "C:/Users/HP/OneDrive/文档/TP DAN HP SPS/PTK SAINS DATA/OUTPUT SOAL B UPRAK"

if (!dir.exists(folder_output)) {
  dir.create(folder_output, recursive = TRUE)
}

cat("FOLDER PENYIMPANAN OUTPUT\n")
cat(folder_output, "\n")


# Memeriksa dan memasang paket yang diperlukan
paket <- c(
  "ggplot2",
  "corrplot",
  "factoextra",
  "cluster",
  "dplyr",
  "tidyr"
)

paket_belum <- paket[
  !vapply(paket, requireNamespace, logical(1), quietly = TRUE)
]

if (length(paket_belum) > 0) {
  install.packages(paket_belum)
}

# Memanggil seluruh paket
invisible(lapply(paket, library, character.only = TRUE))


# Membaca dataset langsung dari GitHub
url <- "https://raw.githubusercontent.com/gakudo-ai/open-datasets/refs/heads/main/Mall_Customers.csv"

data <- read.csv(
  url,
  stringsAsFactors = FALSE
)


# Menampilkan dimensi dataset
cat("\nDIMENSI DATASET\n")
cat("Jumlah baris:", nrow(data), "\n")
cat("Jumlah kolom:", ncol(data), "\n")


# Menampilkan struktur dan tipe data
cat("\nSTRUKTUR DAN TIPE DATA\n")
str(data)


# Memeriksa missing value
cat("\nJUMLAH MISSING VALUE\n")
print(colSums(is.na(data)))


# Memeriksa data duplikat
cat("\nJUMLAH DATA DUPLIKAT\n")
print(sum(duplicated(data)))


# Menampilkan ringkasan statistik
cat("\nRINGKASAN STATISTIK DATASET\n")
print(summary(data))


# Memilih variabel numerik untuk analisis
# CustomerID tidak digunakan karena hanya identitas pelanggan
data_numerik <- data[, c(
  "Age",
  "Annual.Income..k..",
  "Spending.Score..1.100."
)]


# Menampilkan statistik deskriptif
cat("\nSTATISTIK DESKRIPTIF VARIABEL NUMERIK\n")

statistik <- data.frame(
  Variabel = names(data_numerik),
  Mean = sapply(data_numerik, mean),
  Median = sapply(data_numerik, median),
  Minimum = sapply(data_numerik, min),
  Maksimum = sapply(data_numerik, max),
  SD = sapply(data_numerik, sd)
)

print(statistik)


# Visualisasi 1: Boxplot distribusi usia pelanggan
p1 <- ggplot(data, aes(y = Age)) +
  geom_boxplot(
    fill = "steelblue",
    color = "black",
    width = 0.4
  ) +
  labs(
    title = "Boxplot Distribusi Usia Pelanggan",
    y = "Usia (Tahun)",
    x = ""
  ) +
  theme_minimal()

print(p1)

ggsave(
  file.path(folder_output, "01_boxplot_usia.png"),
  plot = p1,
  width = 8,
  height = 6
)


# Visualisasi 2: Histogram distribusi pendapatan tahunan
p2 <- ggplot(data, aes(x = Annual.Income..k..)) +
  geom_histogram(
    bins = 20,
    fill = "orange",
    color = "black"
  ) +
  labs(
    title = "Distribusi Pendapatan Tahunan",
    x = "Annual Income (k$)",
    y = "Frekuensi"
  ) +
  theme_minimal()

print(p2)

ggsave(
  file.path(folder_output, "02_distribusi_pendapatan.png"),
  plot = p2,
  width = 8,
  height = 6
)


# Visualisasi 3: Density plot Spending Score
p3 <- ggplot(data, aes(x = Spending.Score..1.100.)) +
  geom_density(
    fill = "seagreen",
    color = "darkgreen",
    alpha = 0.5
  ) +
  labs(
    title = "Density Plot Spending Score Pelanggan",
    x = "Spending Score (1-100)",
    y = "Kepadatan"
  ) +
  theme_minimal()

print(p3)

ggsave(
  file.path(folder_output, "03_distribusi_spending_score.png"),
  plot = p3,
  width = 8,
  height = 6
)


# Membuat matriks korelasi
matriks_korelasi <- cor(data_numerik)

cat("\nMATRIKS KORELASI\n")
print(round(matriks_korelasi, 3))


# Menyimpan visualisasi matriks korelasi
png(
  file.path(folder_output, "04_matriks_korelasi.png"),
  width = 1000,
  height = 800
)

corrplot(
  matriks_korelasi,
  method = "color",
  addCoef.col = "black",
  tl.col = "black",
  number.cex = 0.8
)

dev.off()


# ============================================================
# 2. PREPROCESSING DAN FEATURE SELECTION
# ============================================================

# Memeriksa missing value
cat("\nMISSING VALUE SETIAP VARIABEL\n")
print(colSums(is.na(data)))


# Menangani missing value
data_clean <- na.omit(data)


# Memeriksa jumlah data duplikat
cat("\nJUMLAH DATA DUPLIKAT\n")
print(sum(duplicated(data_clean)))


# Menghapus data duplikat
data_clean <- data_clean[!duplicated(data_clean), ]


# Menampilkan dimensi data setelah preprocessing
cat("\nDIMENSI DATA SETELAH PREPROCESSING\n")
cat("Jumlah baris:", nrow(data_clean), "\n")
cat("Jumlah kolom:", ncol(data_clean), "\n")


# Feature Selection
# CustomerID tidak digunakan karena hanya identitas
# Gender tidak digunakan dalam pemilihan fitur numerik
fitur <- data_clean[, c(
  "Age",
  "Annual.Income..k..",
  "Spending.Score..1.100."
)]


# Menampilkan fitur yang digunakan
cat("\nFITUR YANG DIGUNAKAN UNTUK CLUSTERING\n")
print(names(fitur))


# Menampilkan beberapa data fitur terpilih
cat("\nLIMA DATA PERTAMA FITUR TERPILIH\n")
print(head(fitur))


# Standardisasi data menggunakan Z-Score
data_scaled <- scale(fitur)

data_scaled <- as.data.frame(data_scaled)


# Menampilkan hasil standardisasi
cat("\nHASIL STANDARDISASI DATA\n")
print(head(data_scaled))


# Memeriksa rata-rata setelah standardisasi
cat("\nRATA-RATA SETELAH STANDARDISASI\n")
print(round(colMeans(data_scaled), 3))


# Memeriksa standar deviasi setelah standardisasi
cat("\nSTANDAR DEVIASI SETELAH STANDARDISASI\n")
print(round(apply(data_scaled, 2, sd), 3))


# ============================================================
# 3. PENERAPAN CLUSTERING
# ============================================================

# Menentukan random seed
set.seed(123)


# Menguji K-Means dengan k = 2, 3, 4, 5, dan 6
nilai_k <- 2:6

hasil_kmeans <- lapply(nilai_k, function(k) {
  kmeans(
    data_scaled,
    centers = k,
    nstart = 25
  )
})


# Menghitung nilai WSS setiap model
nilai_wss <- sapply(hasil_kmeans, function(model) {
  model$tot.withinss
})


# Menghitung nilai Silhouette setiap model
jarak_data <- dist(data_scaled)

nilai_silhouette <- sapply(seq_along(nilai_k), function(i) {
  
  model <- hasil_kmeans[[i]]
  
  sil <- silhouette(
    model$cluster,
    jarak_data
  )
  
  mean(sil[, 3])
})


# Membuat tabel evaluasi jumlah cluster
evaluasi_cluster <- data.frame(
  Jumlah_Cluster = nilai_k,
  WSS = round(nilai_wss, 3),
  Silhouette = round(nilai_silhouette, 3)
)

cat("\nHASIL EVALUASI JUMLAH CLUSTER\n")
print(evaluasi_cluster)


# Membuat grafik Elbow
grafik_elbow <- fviz_nbclust(
  data_scaled,
  kmeans,
  method = "wss",
  k.max = 6,
  nstart = 25
) +
  labs(
    title = "Metode Elbow untuk Menentukan Jumlah Cluster",
    x = "Jumlah Cluster (k)",
    y = "Total Within-Cluster Sum of Squares"
  ) +
  theme_minimal()

print(grafik_elbow)

ggsave(
  file.path(folder_output, "05_grafik_elbow.png"),
  plot = grafik_elbow,
  width = 8,
  height = 6
)


# Membuat grafik Silhouette
grafik_silhouette <- fviz_nbclust(
  data_scaled,
  kmeans,
  method = "silhouette",
  k.max = 6,
  nstart = 25
) +
  labs(
    title = "Metode Silhouette untuk Menentukan Jumlah Cluster",
    x = "Jumlah Cluster (k)",
    y = "Rata-rata Silhouette Width"
  ) +
  theme_minimal()

print(grafik_silhouette)

ggsave(
  file.path(folder_output, "06_grafik_silhouette.png"),
  plot = grafik_silhouette,
  width = 8,
  height = 6
)


# Menentukan jumlah cluster terbaik berdasarkan Silhouette
k_terbaik <- evaluasi_cluster$Jumlah_Cluster[
  which.max(evaluasi_cluster$Silhouette)
]

cat("\nJUMLAH CLUSTER TERBAIK:", k_terbaik, "\n")


# Membangun model K-Means akhir
set.seed(123)

model_kmeans <- kmeans(
  data_scaled,
  centers = k_terbaik,
  nstart = 25
)


# Menambahkan label cluster ke dataset
data_clustered <- data_clean

data_clustered$Cluster <- as.factor(
  model_kmeans$cluster
)


# Menampilkan jumlah anggota setiap cluster
cat("\nJUMLAH ANGGOTA SETIAP CLUSTER\n")
print(table(data_clustered$Cluster))


# Visualisasi hasil K-Means
grafik_cluster <- fviz_cluster(
  model_kmeans,
  data = data_scaled,
  geom = "point",
  ellipse.type = "convex",
  palette = "jco",
  ggtheme = theme_minimal()
) +
  labs(
    title = "Hasil K-Means Clustering Pelanggan",
    subtitle = paste("Jumlah Cluster =", k_terbaik),
    x = "Dimensi 1",
    y = "Dimensi 2",
    color = "Cluster"
  )

print(grafik_cluster)

ggsave(
  file.path(folder_output, "07_hasil_kmeans_clustering.png"),
  plot = grafik_cluster,
  width = 8,
  height = 6
)


# ------------------------------------------------------------
# HIERARCHICAL CLUSTERING SEBAGAI PEMBANDING
# ------------------------------------------------------------

# Menghitung jarak antarobservasi
jarak_hierarki <- dist(data_scaled)


# Membentuk model Hierarchical Clustering
model_hierarki <- hclust(
  jarak_hierarki,
  method = "ward.D2"
)


# Menyimpan dendrogram
png(
  file.path(folder_output, "08_dendrogram_hierarchical.png"),
  width = 1000,
  height = 700
)

plot(
  model_hierarki,
  main = "Dendrogram Hierarchical Clustering",
  xlab = "Pelanggan",
  ylab = "Jarak",
  sub = "",
  cex = 0.6
)

rect.hclust(
  model_hierarki,
  k = k_terbaik,
  border = 2:(k_terbaik + 1)
)

dev.off()


# Menentukan cluster Hierarchical
cluster_hierarki <- cutree(
  model_hierarki,
  k = k_terbaik
)


# Menampilkan jumlah anggota Hierarchical Clustering
cat("\nJUMLAH ANGGOTA HIERARCHICAL CLUSTERING\n")
print(table(cluster_hierarki))


# ============================================================
# 4. VISUALISASI DAN EKSPOR HASIL
# ============================================================

# Membuat scatter plot hasil clustering
grafik_scatter <- ggplot(
  data_clustered,
  aes(
    x = Annual.Income..k..,
    y = Spending.Score..1.100.,
    color = Cluster
  )
) +
  geom_point(
    size = 3,
    alpha = 0.8
  ) +
  labs(
    title = "Hasil K-Means Clustering Pelanggan",
    subtitle = paste("Jumlah Cluster =", k_terbaik),
    x = "Annual Income (k$)",
    y = "Spending Score (1-100)",
    color = "Cluster"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )


# Menampilkan scatter plot
print(grafik_scatter)


# Menyimpan scatter plot
ggsave(
  file.path(folder_output, "09_scatter_plot_clustering.png"),
  plot = grafik_scatter,
  width = 8,
  height = 6
)


# Menghitung profil setiap cluster
profil_cluster <- data_clustered %>%
  group_by(Cluster) %>%
  summarise(
    Jumlah_Anggota = n(),
    Rata_rata_Usia = round(mean(Age), 2),
    Rata_rata_Pendapatan = round(
      mean(Annual.Income..k..), 2
    ),
    Rata_rata_Spending_Score = round(
      mean(Spending.Score..1.100.), 2
    ),
    .groups = "drop"
  )


# Menampilkan profil cluster
cat("\nPROFIL SETIAP CLUSTER\n")
print(profil_cluster)


# Membuat data profil dalam format panjang
profil_long <- data_clustered %>%
  group_by(Cluster) %>%
  summarise(
    Usia = mean(Age),
    Pendapatan = mean(Annual.Income..k..),
    Spending_Score = mean(Spending.Score..1.100.),
    .groups = "drop"
  ) %>%
  tidyr::pivot_longer(
    cols = c(Usia, Pendapatan, Spending_Score),
    names_to = "Variabel",
    values_to = "Rata_rata"
  )


# Membuat visualisasi profil cluster
grafik_profil <- ggplot(
  profil_long,
  aes(
    x = Cluster,
    y = Rata_rata,
    fill = Cluster
  )
) +
  geom_col(width = 0.7) +
  facet_wrap(
    ~Variabel,
    scales = "free_y"
  ) +
  labs(
    title = "Profil Rata-rata Setiap Cluster",
    x = "Cluster",
    y = "Nilai Rata-rata"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "none"
  )


# Menampilkan grafik profil cluster
print(grafik_profil)


# Menyimpan grafik profil cluster
ggsave(
  file.path(folder_output, "10_profil_rata_rata_cluster.png"),
  plot = grafik_profil,
  width = 10,
  height = 6
)


# Mengekspor dataset hasil clustering
write.csv(
  data_clustered,
  file.path(folder_output, "mall_customer_clustered.csv"),
  row.names = FALSE
)


# ============================================================
# 5. EKSEKUSI AKHIR DAN PEMERIKSAAN OUTPUT
# ============================================================

# Memastikan folder output tersedia
if (!dir.exists(folder_output)) {
  dir.create(folder_output, recursive = TRUE)
}


# Memeriksa keberadaan file CSV
file_csv <- file.path(
  folder_output,
  "mall_customer_clustered.csv"
)


# Daftar file visualisasi yang dihasilkan
file_visualisasi <- c(
  "01_boxplot_usia.png",
  "02_distribusi_pendapatan.png",
  "03_distribusi_spending_score.png",
  "04_matriks_korelasi.png",
  "05_grafik_elbow.png",
  "06_grafik_silhouette.png",
  "07_hasil_kmeans_clustering.png",
  "08_dendrogram_hierarchical.png",
  "09_scatter_plot_clustering.png",
  "10_profil_rata_rata_cluster.png"
)


# Memeriksa keberadaan setiap file
status_file <- data.frame(
  Nama_File = c(
    "mall_customer_clustered.csv",
    file_visualisasi
  ),
  Status = c(
    ifelse(
      file.exists(file_csv),
      "Berhasil",
      "Belum tersedia"
    ),
    ifelse(
      file.exists(file.path(folder_output, file_visualisasi)),
      "Berhasil",
      "Belum tersedia"
    )
  )
)


# Menampilkan hasil pemeriksaan
cat("\n========================================\n")
cat("PEMERIKSAAN HASIL EKSEKUSI AKHIR\n")
cat("========================================\n")

print(status_file)


# Menghitung jumlah file berhasil dibuat
cat(
  "\nJumlah file berhasil:",
  sum(status_file$Status == "Berhasil"),
  "dari",
  nrow(status_file),
  "file\n"
)


# Membaca kembali hasil clustering
if (file.exists(file_csv)) {
  
  hasil_akhir <- read.csv(file_csv)
  
  cat("\nDIMENSI DATA HASIL CLUSTERING\n")
  print(dim(hasil_akhir))
  
  cat("\nJUMLAH ANGGOTA SETIAP CLUSTER\n")
  print(table(hasil_akhir$Cluster))
  
} else {
  
  cat("\nFile CSV belum berhasil dibuat.\n")
  
}


# Menampilkan lokasi penyimpanan
cat("\nLOKASI SELURUH OUTPUT:\n")
cat(folder_output, "\n")


# Menampilkan daftar file dalam folder output
cat("\nDAFTAR FILE DALAM FOLDER OUTPUT\n")
print(list.files(folder_output))
