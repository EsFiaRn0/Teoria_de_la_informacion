library(plot3D)

# --- Cargar datos ---
diag <- read.csv("DIAG1.csv", 
                 header = TRUE, sep = "\t", stringsAsFactors = FALSE)
egr_int <- read.csv("EgresosRM_Min.csv", 
                    header = TRUE, sep = "\t", stringsAsFactors = FALSE)
pais_o <- read.csv("PAIS_ORIGEN.csv", 
                   header = TRUE, sep = "\t", stringsAsFactors = FALSE)

# --- Limpiar datos de NA---
egr_int <- subset(egr_int, !is.na(PAIS_ORIGEN) & !is.na(DIAG1) &
                           PAIS_ORIGEN != "" & DIAG1 != "")

# --- Normalizar IDs (Todos en Mayusculas y eliminar espacios en blanco al principio y final) ---
diag$ID <- toupper(trimws(as.character(diag$ID)))
egr_int$DIAG1 <- toupper(trimws(as.character(egr_int$DIAG1)))
pais_o$ID <- toupper(trimws(as.character(pais_o$ID)))
egr_int$PAIS_ORIGEN <- toupper(trimws(as.character(egr_int$PAIS_ORIGEN)))

# --- Mapear IDs a Glosa ---
# País
egr_int <- merge(egr_int, pais_o[, c("ID", "Glosa")], 
                 by.x="PAIS_ORIGEN", by.y="ID", all.x=TRUE)
colnames(egr_int)[ncol(egr_int)] <- "PAIS_NOMBRE"
egr_int$PAIS_NOMBRE[is.na(egr_int$PAIS_NOMBRE)] <- "DESCONOCIDO"

# Diagnóstico
egr_int <- merge(egr_int, diag[, c("ID", "Glosa")], 
                 by.x="DIAG1", by.y="ID", all.x=TRUE)
colnames(egr_int)[ncol(egr_int)] <- "DIAG_NOMBRE"
egr_int$DIAG_NOMBRE[is.na(egr_int$DIAG_NOMBRE)] <- "DESCONOCIDO"

# --- Valores únicos ---
paises <- unique(egr_int$PAIS_NOMBRE)
diagnosticos <- unique(egr_int$DIAG_NOMBRE)
n_pais <- length(paises)
n_diag <- length(diagnosticos)

# --- Matriz de frecuencias absoluta---
freq <- matrix(0, nrow=n_pais, ncol=n_diag)
for (i in 1:n_pais) {
  for (j in 1:n_diag) {
    freq[i,j] <- sum(egr_int$PAIS_NOMBRE == paises[i] & 
                     egr_int$DIAG_NOMBRE == diagnosticos[j])
  }
}
rownames(freq) <- paises
colnames(freq) <- diagnosticos

# --- Probabilidades ---
N <- sum(freq)  

# Probabilidad conjunta
P_joint <- freq / N

# Marginales 
P_pais <- rowSums(freq) / N 
P_diag <- colSums(freq) / N

# --- Ordenar países y diagnósticos por frecuencia marginal ---
orden_pais <- order(P_pais, decreasing = TRUE)
orden_diag <- order(P_diag, decreasing = TRUE)

# --- Reordenar frecuencias por marginales ---
freq_ord <- freq[orden_pais, orden_diag]
paises_ord <- paises[orden_pais]
diagnosticos_ord <- diagnosticos[orden_diag]

# --- Matriz esperada bajo independencia (Producto)---
P_indep <- outer(P_pais, P_diag)

# --- Diferencias ---
P_diff <- P_joint - P_indep

# --- Top 10 diferencias ---
df_all <- data.frame(
  Pais = rep(paises, times=n_diag),
  Diagnostico = rep(diagnosticos, each=n_pais),
  Diff = as.vector(P_diff),
  P_joint = as.vector(P_joint),
  P_indep = as.vector(P_indep)
)

top10 <- df_all[order(-df_all$Diff), ][1:10, ]

cat("\n==== Top 10 diferencias ====\n")
print(top10)

# --- Guardar CSV Top 10
write.csv(top10, "top10_diferencias.csv", 
          row.names = FALSE)

# --- Diferencia máxima ---
max_diff <- max(P_diff)
cat("Máxima diferencia absoluta:", max_diff, "\n")

# Graficar frecuencia, pais de origen y diagnostico plot3D .zip, packetes. plot3d(x,y,z,main =""....) 
# buscar ordenas a menos a mas probable, ordenar las marginales ordenar un data frame orden(...). 

# --- Reordenar matriz de frecuencias por marginales ---
freq_ord <- freq[orden_pais, orden_diag]
paises_ord <- paises[orden_pais]
diagnosticos_ord <- diagnosticos[orden_diag]

# --- dataframe para graficar ---
df_plot <- expand.grid(
  Pais = 1:length(paises_ord),
  Diagnostico = 1:length(diagnosticos_ord)
)
df_plot$Frecuencia <- as.vector(freq_ord)

# --- Gráfico 3D ordenado ---
scatter3D(
  x = df_plot$Pais,
  y = df_plot$Diagnostico,
  z = df_plot$Frecuencia,
  colvar = df_plot$Frecuencia,
  pch = 19, cex = 1.5,
  xlab = "País", ylab = "Diagnóstico", zlab = "Frecuencia",
  ticktype = "detailed", colkey = TRUE,
  main = "Frecuencia País - Diagnóstico"
)

# Etiquetas
axis(1, at = 1:length(paises_ord), labels = paises_ord, las = 2, cex.axis = 0.6)
axis(2, at = 1:length(diagnosticos_ord), labels = diagnosticos_ord, las = 2, cex.axis = 0.6)
