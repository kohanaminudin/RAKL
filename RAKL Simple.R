# ======================================================
# FUNGSI ANALISIS RAKL (LENGKAP)
# ======================================================

analisis_RAKL <- function(response, perlakuan, blok, alpha = 0.05) {
  # Pastikan library terpasang
  if (!require(agricolae)) install.packages("agricolae")
  library(agricolae)
  
  cat("===========================================\n")
  cat(" ANALISIS RAKL (RANCANGAN ACAK KELOMPOK LENGKAP)\n")
  cat("===========================================\n\n")
  
  # Buat model ANOVA
  model <- aov(response ~ perlakuan + blok)
  hasil <- summary(model)
  tabel <- hasil[[1]]
  
  # Ambil nilai Fhitung dan p-value
  Fhitung_perlakuan <- tabel["perlakuan", "F value"]
  Fhitung_blok <- tabel["blok", "F value"]
  p_perlakuan <- tabel["perlakuan", "Pr(>F)"]
  p_blok <- tabel["blok", "Pr(>F)"]
  
  # Derajat bebas
  df1_p <- tabel["perlakuan", "Df"]
  df1_b <- tabel["blok", "Df"]
  df2 <- tabel["Residuals", "Df"]
  
  # Hitung Ftabel
  Ftabel_p <- qf(1 - alpha, df1_p, df2)
  Ftabel_b <- qf(1 - alpha, df1_b, df2)
  
  # ===== UJI ASUMSI =====
  shapiro <- shapiro.test(residuals(model))
  bartlett <- bartlett.test(response ~ perlakuan)
  
  cat(">> Uji Asumsi Model\n")
  cat("Normalitas (Shapiro-Wilk): p =", round(shapiro$p.value, 3), "\n")
  if (shapiro$p.value > alpha) {
    cat("✅ Data residual berdistribusi normal\n")
  } else {
    cat("❌ Data residual tidak normal\n")
  }
  
  cat("Homogenitas (Bartlett): p =", round(bartlett$p.value, 3), "\n")
  if (bartlett$p.value > alpha) {
    cat("✅ Varians antar perlakuan homogen\n\n")
  } else {
    cat("❌ Varians antar perlakuan tidak homogen\n\n")
  }
  
  # ===== HASIL ANOVA =====
  cat(">> Hasil ANOVA\n")
  print(tabel)
  
  cat("\n>> Ringkasan F dan Keputusan\n")
  cat("Perlakuan: Fhitung =", round(Fhitung_perlakuan,3), 
      ", Ftabel =", round(Ftabel_p,3), ", p =", round(p_perlakuan,3), "\n")
  if (Fhitung_perlakuan > Ftabel_p) {
    cat("✅ Tolak H0 → Ada pengaruh nyata antar perlakuan\n")
  } else {
    cat("❌ Gagal tolak H0 → Tidak ada pengaruh nyata antar perlakuan\n")
  }
  
  cat("Blok: Fhitung =", round(Fhitung_blok,3), 
      ", Ftabel =", round(Ftabel_b,3), ", p =", round(p_blok,3), "\n")
  if (Fhitung_blok > Ftabel_b) {
    cat("✅ Tolak H0 → Ada pengaruh nyata antar blok\n\n")
  } else {
    cat("❌ Gagal tolak H0 → Tidak ada pengaruh nyata antar blok\n\n")
  }
  
  # ===== UJI LANJUT =====
  if (p_perlakuan < alpha) {
    cat(">> Uji Lanjut Tukey HSD:\n")
    print(TukeyHSD(model, "perlakuan"))
    
    cat("\n>> Uji Lanjut LSD (BNT):\n")
    hasil_lsd <- LSD.test(model, "perlakuan", p.adj = "none")
    print(hasil_lsd$groups)
    
    cat("\nInterpretasi: Huruf berbeda menunjukkan beda nyata antar perlakuan.\n")
  } else {
    cat("Uji lanjut tidak dilakukan karena perlakuan tidak signifikan.\n")
  }
  
  cat("\n===========================================\n")
  cat(" ANALISIS SELESAI ✅\n")
  cat("===========================================\n")
}

# ======================================================
# CONTOH PEMAKAIAN (Data Soal Latihan No.1)
# ======================================================

response <- c(
  42.7, 39.3, 48.5, 32.8,
  50.0, 38.0, 50.9, 40.2,
  51.9, 46.3, 53.5, 51.1
)
perlakuan <- factor(rep(c("f1","f2","f3","f4"), times=3))
blok <- factor(rep(1:3, each=4))

# Jalankan analisis:
analisis_RAKL(response, perlakuan, blok)
