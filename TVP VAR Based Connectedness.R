if (!requireNamespace("devtools", quietly = TRUE)) {
  install.packages("devtools", repos = "https://cloud.r-project.org")
}
library(devtools)

if ("ConnectednessApproach" %in% rownames(installed.packages())) {
  remove.packages("ConnectednessApproach")
}


# Load package yang dibutuhkan
library(readxl)
library(xts)
library(vars)
library(knitr)
library(urca)
library(ConnectednessApproach)

# Import Data
data <- read_excel("D:/Python/data/skrisiwww.xlsx", sheet = "Sheet1")
date <- as.Date(data$Date)
ts_data <- xts(data[,-1], order.by = date)

ts_data$`GPR Global` <- log(ts_data$`GPR Global`)
ts_data$`Ketidakpastian energi` <- log(ts_data$`GPR Global`)


# Uji Stasioneritas (ADF Test)
# Uji ADF level (type = "drift")
adf_results <- lapply(data[,-1], function(x) {
  test <- ur.df(x, type = "drift", selectlags = "BIC")
  summary(test)
})

for (i in 1:length(adf_results)) {
  cat("\n============================================================\n")
  cat("Uji ADF untuk:", names(data)[i+1], "\n")
  print(adf_results[[i]]@teststat)
  print(adf_results[[i]]@cval)
}

# Uji ADF untuk first difference (Suku bunga dan Inflasi)
adf_diff_results <- list()
adf_diff_results[["ΔBIRATE"]] <- ur.df(na.omit(diff(ts_data$BIRATE)), type = "none", selectlags = "BIC")
adf_diff_results[["ΔInflasi"]] <- ur.df(na.omit(diff(ts_data$Inflasi)), type = "none", selectlags = "BIC")

for (i in names(adf_diff_results)) {
  cat("\n============================================================\n")
  cat("Uji ADF untuk:", i, "(First Difference)\n")
  print(adf_diff_results[[i]]@teststat)
  print(adf_diff_results[[i]]@cval)
}

# Pemilihan Lag Optimal (BIC/SC)
lag_selection <- VARselect(ts_data, lag.max = 6, type = "const")
print(lag_selection$selection)


# Buat tabel nilai kriteria
lag_table <- as.data.frame(t(lag_selection$criteria))
colnames(lag_table) <- c("AIC", "HQ", "SC", "FPE")
lag_table <- cbind(Lag = 1:nrow(lag_table), lag_table)
kable(lag_table, caption = "Hasil Pemilihan Lag Optimal Berdasarkan Kriteria Informasi")

# Simpan lag optimal berdasarkan BIC
opt_lag_bic <- lag_selection$selection["SC(n)"]
cat("\nLag optimal (BIC):", opt_lag_bic, "\n")

#Persiapan Data Stasioner untuk Estimasi TVP-VAR
ts_stationer <- na.omit(merge(
  ts_data$`GPR Global`,
  ts_data$`Ketidakpastian energi`,
  diff(ts_data$Inflasi),
  diff(ts_data$BIRATE)
))
colnames(ts_stationer) <- c("GPR_Global", "Ketidakpastian_Energi", "ΔInflasi", "ΔBIRATE")

# Estimasi Model Utama: TVP-VAR Connectedness
ts_stationer
ca_tvp <- ConnectednessApproach(
  ts_stationer,
  nlag = as.numeric(opt_lag_bic),
  nfore = 10,
  model = "TVP-VAR",
  connectedness = "Time",
  VAR_config = list(
    TVPVAR = list(
      kappa1 = 0.99,
      kappa2 = 0.99,
      prior = "BayesPrior"
    )
  )
)

# Estimasi Rolling Window Connectedness (Perbandingan)
WINDOW.SIZE <- c(50, 100, 200)
DCA <- list()

for (i in seq_along(WINDOW.SIZE)) {
  DCA[[i]] <- suppressMessages(
    ConnectednessApproach(
      ts_stationer,
      nlag = 1,
      nfore = 10,
      window.size = WINDOW.SIZE[i]
    )
  )
}


## TCI
kable(ca_tvp$TABLE)

# Menampilkan Hasil Tabel Connectedness untuk Rolling Window
library(knitr)

for (i in seq_along(WINDOW.SIZE)) {
  cat("\n============================================================\n")
  cat("📊 Hasil Connectedness Table untuk Rolling Window =", WINDOW.SIZE[i], "\n")
  cat("============================================================\n")
  print(kable(DCA[[i]]$TABLE, caption = paste("Tabel Connectedness (Window =", WINDOW.SIZE[i], ")")))
}

png("Plot_TCI.png", width = 2000, height = 1200, res = 300)

PlotTCI(ca_tvp, ca = DCA, ylim = c(0, 80))
# Tambahkan legend secara manual
legend("topright",
       legend = c("TVP-VAR", "Window 50", "Window 100", "Window 200"),
       col = c("black", "red", "blue", "green"),
       lty = 1, lwd = 2,
       bty = "n", cex = 0.8,
       inset = c(-0.05, 0))
dev.off()


png("Plot_ToOthers(2).png", width = 2000, height = 1200, res = 300)
PlotTO(ca_tvp, ca = DCA, ylim = c(-50, 150))
dev.off()

png("Plot_FromOthers(2).png", width = 2000, height = 1200, res = 300)
PlotFROM(ca_tvp, ca = DCA, ylim = c(-50, 100))
dev.off()

png("Plot_Net(2).png", width = 2000, height = 1200, res = 300)
PlotNET(ca_tvp, ca = DCA, ylim = c(-100,100))
dev.off()

png("Plot_NPDC(2).png", width = 2000, height = 1200, res = 300)
PlotNPDC(ca_tvp, ca = DCA, ylim = c(-60,30))
dev.off()


PlotPCI(ca_tvp, ca = DCA)
PlotINF(ca_tvp)

PlotNetwork(ca_tvp, method = "NPDC")

png("Plot_Network(2).png", width = 2000, height = 1200, res = 300)
PlotNetwork(ca_tvp, method="NPDC")
dev.off()

png("Plot_Influence(2).png", width = 2000, height = 1200, res = 300)
PlotINF(ca_tvp, ca = DCA, ylim = c(0,100))
dev.off()

ca_tvp$INFLUENCE
PlotINF(ca_tvp)
PlotPCI(ca_tvp, ca=DCA)

PlotNetwork(ca_tvp, threshold=0.01)
PlotNPDC()

PlotTCI(ca_tvp, DCA = DCA)


## Extract Nilai Influence
library(openxlsx)

str(ca_tvp$INFLUENCE)
influence_df <- as.data.frame.table(ca_tvp$INFLUENCE)
colnames(influence_df) <- c("From", "To", "Date", "Influence")
write.xlsx(influence_df, file = "INFLUENCE_tvp_connectedness(3).xlsx", rowNames = FALSE)
