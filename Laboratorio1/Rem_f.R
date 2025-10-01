# Se abre el archivo
egr <- read.csv("/home/esfiarn0/Teoria_de_la_informacion/EgresosRM.csv",
                header = TRUE, sep = "\t", stringsAsFactors = FALSE)

# Se eligen las columnas de interés
egr_int <- egr[, c("PAIS_ORIGEN", "DIAG1")]

# --- Normalizar IDs ---
trim_upper <- function(x) toupper(trimws(as.character(x)))
egr_int$PAIS_ORIGEN <- trim_upper(egr_int$PAIS_ORIGEN)
egr_int$DIAG1 <- trim_upper(egr_int$DIAG1)

# Se eliminan filas vacías o NAs por seguridad
egr_int <- subset(egr_int, !is.na(PAIS_ORIGEN) & !is.na(DIAG1) &
                           PAIS_ORIGEN != "" & DIAG1 != "")

# Se escribe el egr en un CSV limpio y normalizado
write.table(egr_int, 
            file = "EgresosRM_Min.csv", 
            sep = "\t",        
            row.names = FALSE, 
            col.names = TRUE,
            quote = FALSE)
