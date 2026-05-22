packages <- c(
  "lavaan",
  "semPlot",
  "psych",
  "MVN",
  "car",
  "ggplot2",
  "dplyr",
  "corrplot",
  "reshape2",
  "FactoMineR",
  "factoextra"
)

installed <- packages %in% rownames(installed.packages())

if(any(!installed)){
  install.packages(
    packages[!installed],
    dependencies = TRUE
  )
}

library(lavaan)
library(semPlot)
library(psych)
library(MVN)
library(car)
library(ggplot2)
library(dplyr)
library(corrplot)
library(reshape2)
library(FactoMineR)
library(factoextra)


# --- LOAD DATASET ---
data_customer <- read.csv(
  "D:/UAS tableau/customer_feedback_survey.csv"
)

cat("JUMLAH DATA:")
cat("Jumlah baris:", nrow(data_customer))
cat("Jumlah kolom:", ncol(data_customer))

# === PREPROCESSING ---
    # NORMALISASI NAMA KOLOM
names(data_customer) <- gsub(
  "\\.",
  "_",
  names(data_customer)
)

names(data_customer) <- gsub(
  " ",
  "_",
  names(data_customer)
)

names(data_customer) <- gsub(
  "[^A-Za-z0-9_]",
  "",
  names(data_customer)
)

cat("NAMA KOLOM DATASET")
print(names(data_customer))


# --- KONVERSI DATA KATEGORIK ---
data_customer$Experience_with_Brand <-
  ifelse(
    data_customer$Experience_with_Brand == "Positive", 5,
    
    ifelse(
      data_customer$Experience_with_Brand == "Neutral", 3,
      
      ifelse(
        data_customer$Experience_with_Brand == "Negative", 1, NA
      )
    )
  )

data_customer$Experience_with_Brand <-
  as.numeric(data_customer$Experience_with_Brand)


# --- PEMILIHAN VARIABEL ---
data <- data.frame(
  
  X1 = data_customer$Product_Quality,
  
  X2 = data_customer$Service_Speed,
  
  X3 = data_customer$Support_Helpfulness,
  
  X4 = data_customer$Website_Ease_of_Use
)


# --- CEK MISSING VALUE ---
cat("MISSING VALUE")
print(colSums(is.na(data)))

    # HAPUS MISSING VALUE
data <- na.omit(data)

cat("JUMLAH DATA SETELAH na.omit()")
print(nrow(data))


# --- STRUKTUR DATA ---
cat("STRUKTUR DATA")
str(data)


# --- STANDARISASI DATA ---
data_scaled <- as.data.frame(
  scale(data)
)


# --- STATISTIK DESKRIPTIF ---
cat("STATISTIK DESKRIPTIF")

desc <- describe(data_scaled)

print(round(
  desc[, c(
    "mean",
    "sd",
    "min",
    "max",
    "skew",
    "kurtosis"
  )], 3))


# --- VISUALISASI DISTRIBUSI DATA ---
data_long <- melt(data_scaled)

p1 <- ggplot(
  data_long,
  aes(
    x = value,
    fill = variable
  )
) +
  
  geom_histogram(
    bins = 10,
    color = "white"
  ) +
  
  facet_wrap(
    ~variable,
    scales = "free"
  ) +
  
  theme_bw() +
  
  labs(
    title = "Distribusi Variabel",
    x = "Nilai",
    y = "Frekuensi"
  )

print(p1)


# --- MATRIKS KORELASI ---
cor_matrix <- cor(data_scaled)

cat("MATRKS KORELASI")
print(round(cor_matrix, 3))

corrplot(
  cor_matrix,
  method = "color",
  type = "upper",
  addCoef.col = "yellow",
  tl.col = "black",
  tl.srt = 45
)


# --- UJI ASUMSI ---
    # KMO
kmo_result <- KMO(cor_matrix)

cat("KMO TEST")

cat(
  "MSA :",
  round(kmo_result$MSA, 3),
  "\n"
)

cat("MSA PER VARIABEL")
print(round(kmo_result$MSAi, 3))

    # BARTLETT TEST
bartlett_result <- cortest.bartlett(
  cor_matrix,
  n = nrow(data_scaled)
)

cat("BARTLETT TEST")

cat(
  "Chi-Square :",
  round(bartlett_result$chisq, 3),
  "\n"
)

cat(
  "df :",
  bartlett_result$df,
  "\n"
)

cat(
  "p-value :",
  round(bartlett_result$p.value, 4),
  "\n"
)


    # NORMALITAS MULTIVARIAT
cat("UJI NORMALITAS MULTIVARIAT")

result_mardia <- psych::mardia(
  data_scaled
)

print(result_mardia)


    # MULTIKOLINIERITAS
cat("UJI MULTIKOLINIERITAS")

model_vif <- lm(
  X1 ~ X2 + X3 + X4,
  data = data_scaled
)

vif_result <- vif(model_vif)
print(round(vif_result, 3))


# --- PCA ---
pca_result <- PCA(
  data_scaled,
  scale.unit = TRUE,
  graph = FALSE
)

cat("EIGENVALUE PCA")
print(round(pca_result$eig, 3))

    # SCREE PLOT
fviz_eig(
  pca_result,
  addlabels = TRUE,
  ylim = c(0, 80)
)


# --- EFA ---
eig_value <- pca_result$eig[,1]

n_factor <- sum(eig_value > 1)

cat("JUMLAH FAKTOR")
print(n_factor)

efa_result <- fa(
  data_scaled,
  nfactors = 1,
  rotate = "varimax",
  fm = "pa"
)

cat("HASIL EFA")
print(efa_result)


# --- FIRST ORDER CFA ---
model_first_order <- '

KP =~
X1 + X2 + X3 + X4
'

cat("MODEL FIRST ORDER CFA")
cat(model_first_order)

fit_first <- cfa(
  model_first_order,
  data = data_scaled,
  estimator = "ML",
  std.lv = TRUE
)

inspect(fit_first, "converged")

summary(
  fit_first,
  standardized = TRUE,
  fit.measures = TRUE
)

    # GOF 1
fit_first_indices <- fitMeasures(
  fit_first,
  c(
    "chisq",
    "df",
    "pvalue",
    "cfi",
    "tli",
    "rmsea",
    "srmr",
    "gfi",
    "agfi",
    "nfi"
  )
)

gof_first <- data.frame(
  Indeks = names(fit_first_indices),
  Nilai = round(
    as.numeric(fit_first_indices),
    3
  )
)

cat("GOODNESS OF FIT")
print(gof_first)

    # CMIN/DF 1
cmin_df <- fitMeasures(
  fit_first,
  "chisq"
) /
  fitMeasures(
    fit_first,
    "df"
  )

cat(
  "\nCMIN/DF:",
  round(cmin_df, 3),
  "\n"
)


    # LOADING FACTOR 1
std_solution <- standardizedSolution(
  fit_first
)

loading_factor <- std_solution[
  std_solution$op == "=~",
]

cat("LOADING FACTOR")

print(
  loading_factor[, c(
    "lhs",
    "rhs",
    "est.std",
    "se",
    "z",
    "pvalue"
  )]
)


    # CR & AVE 1
cat("CR DAN AVE")

loading_data <- loading_factor

lambda <- loading_data$est.std

error_var <- 1 - lambda^2

    # CONSTRUCT RELIABILITY
CR <- (sum(lambda)^2) /
  (
    (sum(lambda)^2) +
      sum(error_var)
  )

    # AVERAGE VARIANCE EXTRACTED
AVE <- sum(lambda^2) /
  (
    sum(lambda^2) +
      sum(error_var)
  )

hasil_cr_ave <- data.frame(
  Konstruk = "KepuasanPelanggan",
  CR = round(CR, 3),
  AVE = round(AVE, 3)
)

print(hasil_cr_ave)


# --- MODIFICATION INDICES 1 ---
mi_first <- modificationIndices(
  fit_first,
  sort. = TRUE
)

cat("TOP MODIFICATION INDICES")
print(head(mi_first, 10))


# --- PATH DIAGRAM 1 ---
semPaths(
  fit_first,
  
  what = "std",
  whatLabels = "std",
  
  layout = "tree",
  
  style = "lisrel",
  
  residuals = FALSE,
  
  intercepts = FALSE,
  
  edge.label.cex = 1.8,
  
  sizeLat = 14,
  sizeMan = 10,
  
  label.cex = 2,
  
  nCharNodes = 0,
  
  fade = FALSE,
  
  mar = c(6,6,6,6)
)

title("First Order - CFA")


# --- SECOND ORDER CFA ---
model_second_order <- '

    # FIRST ORDER LATENT
KlP =~
X1 + X2

KL =~
X3 + X4

    # SECOND ORDER LATENT
KP =~
KlP +
KL
'

cat("MODEL SECOND ORDER CFA")
cat(model_second_order)

fit_second <- cfa(
  model_second_order,
  data = data_scaled,
  estimator = "ML",
  std.lv = TRUE
)

inspect(fit_second, "converged")

summary(
  fit_second,
  standardized = TRUE,
  fit.measures = TRUE
)
  
    # GOF 2 
fit_second_indices <- fitMeasures(
  fit_second,
  c(
    "chisq",
    "df",
    "pvalue",
    "cfi",
    "tli",
    "rmsea",
    "srmr",
    "gfi",
    "agfi",
    "nfi"
  )
)

gof_second <- data.frame(
  Indeks = names(fit_second_indices),
  Nilai = round(
    as.numeric(fit_second_indices),
    3
  )
)

cat("GOODNESS OF FIT SECOND ORDER")
print(gof_second)
  
    # CMIN/DF 2
cmin_df_second <- fitMeasures(
  fit_second,
  "chisq"
) /
  fitMeasures(
    fit_second,
    "df"
  )

cat(
  "\nCMIN/DF :",
  round(cmin_df_second, 3),
  "\n"
)
  
    # LOADING FACTOR 2
std_second <- standardizedSolution(
  fit_second
)

loading_second <- std_second[
  std_second$op == "=~",
]

cat("LOADING FACTOR SECOND ORDER")

print(
  loading_second[, c(
    "lhs",
    "rhs",
    "est.std",
    "se",
    "z",
    "pvalue"
  )]
)
  

    # CR & AVE 2
cat("CR DAN AVE SECOND ORDER")

loading_data <- loading_second

constructs <- unique(
  loading_data$lhs
)

hasil_cr_ave_second <- data.frame()

for(k in constructs){
  
  lambda <- loading_data$est.std[
    loading_data$lhs == k
  ]
  
  error_var <- 1 - lambda^2
  
  # CONSTRUCT RELIABILITY
  CR <- (sum(lambda)^2) /
    (
      (sum(lambda)^2) +
        sum(error_var)
    )
  
  # AVERAGE VARIANCE EXTRACTED
  AVE <- sum(lambda^2) /
    (
      sum(lambda^2) +
        sum(error_var)
    )
  
  hasil_cr_ave_second <- rbind(
    hasil_cr_ave_second,
    
    data.frame(
      Konstruk = k,
      CR = round(CR, 3),
      AVE = round(AVE, 3)
    )
  )
}

print(hasil_cr_ave_second)
  
  
# --- MODIFICATION INDICES 2 ---
mi_second <- modificationIndices(
  fit_second,
  sort. = TRUE
)

cat("TOP MODIFICATION INDICES SECOND ORDER")
print(head(mi_second, 10))
  

# --- PATH DIAGRAM 2 ---
semPaths(
  fit_second,
  
  what = "std",
  whatLabels = "std",
  
  layout = "tree",
  
  style = "lisrel",
  
  residuals = FALSE,
  
  intercepts = FALSE,
  
  edge.label.cex = 1.8,
  
  sizeLat = 14,
  sizeMan = 10,
  
  label.cex = 2,
  
  nCharNodes = 0,
  
  fade = FALSE,
  
  mar = c(6,6,6,6)
)
  
title("Second Order - CFA")