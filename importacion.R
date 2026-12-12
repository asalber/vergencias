# Importación de la hoja "MACRO EXCEL" del fichero de datos de la clínica
# y conversión a data/datos.csv con los nombres de variables usados en el proyecto.

library(tidyverse)
library(readxl)

fichero <- "data/datos-2026-12-02.xlsx"

df <- read_excel(fichero, sheet = "MACRO EXCEL", .name_repair = "unique_quiet")

# Nos quedamos con las 159 columnas con nombre (las siguientes no tienen
# cabecera y solo contienen restos sueltos) y eliminamos las filas sin ID
# (filas finales con fórmulas arrastradas, sin datos de pacientes).
df <- df[!is.na(df$ID), 1:159]

# Nombres de las variables (mismos que en la versión anterior de datos.csv).
# Las columnas nuevas de esta versión son AMPLITUD.ACOMODACION.D/I y AMETROPIA.D/I.
nombres <- c(
  "ID", "REVISION", "FECHA.REVISION", "TIEMPO.ENTRE.REVISIONES", "NOMBRE",
  "PACIENTE", "FECHA.NACIMIENTO", "EDAD", "INTERVALO.EDAD", "SEXO", "OJO",
  "MANO.DOMINANTE", "OJO.DOMINANTE", "DOMINANCIA.OJO.MANO",
  "MANO DOMINANTE valor", "OJO", "SEXO nº", "OJO DOMINANTE valor",
  "DOM VALOR", "Nº rango",
  "FLL", "FLL.RANGO", "FLL.EQUIVALENCIA",
  "BORROSIDAD.VFP", "BORROSIDAD.VFP.RANGO", "BORROSIDAD.VFP.EQUIVALENCIA",
  "VHL.BT1", "VHL.BT1.RANGO", "VHL.BT1.EQUIVALENCIA",
  "VHL.BT2", "VHL.BT2.RANGO", "VHL.BT2.EQUIVALENCIA",
  "VHL.BN1", "VHL.BN1.RANGO", "VHL.BN1.EQUIVALENCIA",
  "VHL.BN2", "VHL.BN2.RANGO", "VHL.BN2.EQUIVALENCIA",
  "FVL", "FVL.RANGO", "FVL.EQUIVALENCIA",
  "FLC", "FLC.RANGO", "FLC.EQUIVALENCIA",
  "ACA", "ACA.RANGO", "ACA.EQUIVALENCIA",
  "CCF", "CCF.RANGO", "CCF.EQUIVALENCIA",
  "FLCC", "FLCC.RANGO", "FLCC.EQUIVALENCIA",
  "VHC.BT1", "VHC.BT1.RANGO", "VHC.BT1.EQUIVALENCIA",
  "VHC.BT2", "VHC.BT2.RANGO", "VHC.BT2.EQUIVALENCIA",
  "VHC.BT3", "VHC.BT3.RANGO", "VHC.BT3.EQUIVALENCIA",
  "VHC.BN1", "VHC.BN1.RANGO", "VHC.BN1.EQUIVALENCIA",
  "VHC.BN2", "VHC.BN2.RANGO", "VHC.BN2.EQUIVALENCIA",
  "VHC.BN3", "VHC.BN3.RANGO", "VHC.BN3.EQUIVALENCIA",
  "FVC", "FVC.RANGO", "FVC.EQUIVALENCIA",
  "AAOD", "AAOD.formula.hofstetter", "Dif.AAOD.hofstetter", "AAOD.RANGO", "AAOD.EQUIVALENCIA",
  "AAOI", "AAOI.formula.hofstetter", "Dif.AAOI.hofstetter", "AAOI.RANGO", "AAOI.EQUIVALENCIA",
  "ARP", "ARP.RANGO", "ARP.EQUIVALENCIA",
  "ARN", "ARN.RANGO", "ARN.EQUIVALENCIA",
  "AMPLITUD.ACOMODACION.D", "AMPLITUD.ACOMODACION.I",
  "EME.D", "EME.D.VALOR", "EME D LETRA", "EME.I", "EME.I.VALOR", "EME I LETRA",
  "HIP.D", "HIP.D.VALOR", "HIP D LETRA", "HIP.I", "HIP.I.VALOR", "HIP I LETRA",
  "MIO.D", "MIO.D.VALOR", "MIO D LETRA", "MIO.I", "MIO.I.VALOR", "MIO I LETRA",
  "AMETROPIA.D", "AMETROPIA.I",
  "AST.D", "AST.D.VALOR", "AST D LETRA", "AST.I", "AST.I.VALOR", "AST I LETRA",
  "PRE.D", "PRE.D.VALOR", "PRE D LETRA", "PRE.I", "PRE.I.VALOR", "PRE I LETRA",
  "DV.D", "DV.I", "REL", "DR", "A", "A.valor",
  "AUMENTO.HIP.D", "AUMENTO.HIP.D.CATEGORÍA", "AUMENTO.HIP.D.RANGO",
  "AUMENTO.HIP.I", "AUMENTO.HIP.I.CATEGORÍA", "AUMENTO.HIP.I.RANGO",
  "AUMENTO.MIO.D", "AUMENTO.MIO.D.CATEGORÍA", "AUMENTO.MIO.D.RANGO",
  "AUMENTO.MIO.I", "AUMENTO.MIO.I.CATEGORÍA", "AUMENTO.MIO.I.RANGO",
  "AUMENTO.AST.D", "AUMENTO.AST.D.CATEGORÍA", "AUMENTO.AST.D.RANGO",
  "AUMENTO.AST.I", "AUMENTO.AST.I.CATEGORÍA", "AUMENTO.AST.I.RANGO",
  "AUMENTO.PRE.D", "AUMENTO.PRE.D.CATEGORÍA", "AUMENTO.PRE.D.RANGO",
  "AUMENTO.PRE.I", "AUMENTO.PRE.I.CATEGORÍA", "AUMENTO.PRE.I.RANGO",
  "T", "RANGO.REVISIÓN", "Nº.RANGO.REVISIÓN", "EXISTENCIA DISFUNCIÓN",
  "ANOMALÍAS VISUALES"
)
stopifnot(length(nombres) == ncol(df))
names(df) <- nombres

# Fecha de nacimiento: viene como texto con el número de serie de Excel,
# salvo un valor erróneo ("34/05/1981", paciente 316) que se corrige a
# 31/05/1981, la fecha que figuraba en la versión anterior de los datos.
fn <- df$FECHA.NACIMIENTO
fn[fn == "34/05/1981"] <- as.character(as.numeric(as.Date("1981-05-31") - as.Date("1899-12-30")))
stopifnot(!is.na(suppressWarnings(as.numeric(fn))))
df$FECHA.NACIMIENTO <- as.Date(as.numeric(fn), origin = "1899-12-30")
df$FECHA.REVISION <- as.Date(df$FECHA.REVISION)

# La ametropía viene como texto con coma decimal.
# (Se usa asignación directa porque hay nombres duplicados: OJO y HIP I LETRA).
for (v in c("AMETROPIA.D", "AMETROPIA.I")) df[[v]] <- suppressWarnings(as.numeric(str_replace(df[[v]], ",", ".")))

# ID 159, revisión 2: en versiones anteriores del Excel HIP I tenía la letra "O"
# en lugar de un 0 y la ametropía OI ("0-0.5") no se podía leer. En la versión
# 2026-12-02 HIP I viene vacío y la ametropía OI ya es -0,5. Se mantiene HIP I = 0
# y la ametropía OI = HIP I + MIO I = -0.5 (mismo resultado que trae el Excel).
i <- which(df$ID == 159 & df$REVISION == 2)
stopifnot(length(i) == 1)
df$HIP.I[i] <- 0
df$HIP.I <- as.numeric(df$HIP.I)
df$AMETROPIA.I[i] <- df$HIP.I[i] + as.numeric(df$MIO.I[i])

# Guardado con el mismo formato de fechas (mes/día/año) que la versión anterior,
# que es el que espera preprocesamiento.R.
for (v in c("FECHA.REVISION", "FECHA.NACIMIENTO")) df[[v]] <- format(df[[v]], "%m/%d/%Y")
write_csv(df, "data/datos.csv", na = "")
