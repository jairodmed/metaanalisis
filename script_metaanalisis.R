# =============================================================================
# Metaanálisis del alfa de Cronbach con el paquete metafor (Viechtbauer, 2010)
# Hernández-Mendo, Morales-Sánchez, Reigal y Rodríguez-Medina (2026)
# https://doi.org/10.5281/zenodo.25721398
#
# DATOS SIMULADOS CON FINES DIDÁCTICOS, construidos a partir de la estructura
# de una revisión real (SMS-II/SCQ). Se conservan el instrumento (SMS-II), la
# subescala, los países y el rango de tamaños muestrales de la revisión real,
# pero los valores de alfa, la edad y el formato se han ajustado para ilustrar
# cada análisis. NO son resultados de la literatura y no deben citarse como tales.
#
# Ejemplo: generalización de la fiabilidad (alfa de Cronbach) de la subescala
# de regulación introyectada (3 ítems) de la Sport Motivation Scale-II.
# =============================================================================
 
# 0. Paquetes -----------------------------------------------------------------
# install.packages("metafor")   # ejecutar una sola vez
library(metafor)
 
# 1. Datos --------------------------------------------------------------------
# Una fila por muestra independiente (15 muestras de 13 estudios simulados).
# n = tamaño muestral; edad_media = edad media de la muestra (años);
# formato = forma de administración (papel u online); alfa = alfa de la
# subescala introyectada; items = número de ítems de la subescala.
datos <- data.frame(
  muestra    = sprintf("S%02d", 1:15),
  estudio    = c("E01","E01","E02","E03","E04","E04","E05","E06","E07",
                 "E08","E09","E10","E11","E12","E13"),
  pais       = c("Brasil","Brasil","Serbia","Malasia","Canadá","Canadá",
                 "España","Portugal","Portugal","República Checa","China",
                 "España","Grecia","Argentina","Paraguay"),
  n          = c(590, 173, 365, 436, 412, 290, 766, 1148, 239, 243, 526,
                 150, 134, 669, 120),
  edad_media = c(14.9, 13.0, 13.8, 16.4, 40.4, 17.4, 13.7, 18.5, 14.4,
                 21.5, 19.8, 26.5, 24.0, 15.2, 16.8),
  formato    = c("papel","papel","papel","papel","online","online","papel",
                 "online","papel","online","papel","online","papel",
                 "online","papel"),
  alfa       = c(.58, .72, .60, .58, .74, .69, .59, .65, .71, .74, .64,
                 .78, .79, .59, .78),
  items      = 3
)
datos$formato <- factor(datos$formato, levels = c("papel", "online"))
datos$etiqueta <- paste0(datos$muestra, " (", datos$pais, ", ", datos$formato, ")")
 
# 2. Tamaño del efecto --------------------------------------------------------
# escalc() calcula el tamaño del efecto (yi) y su varianza (vi).
# measure = "ABT": transformación de Bonett (2002) del alfa, que normaliza su
# distribución. En otros diseños se usarían, por ejemplo, "SMD" (g de Hedges),
# "ZCOR" (correlación transformada a z de Fisher) u "OR" (razón de ventajas).
datos <- escalc(measure = "ABT", ai = alfa, mi = items, ni = n, data = datos)
print(datos[, c("muestra", "n", "alfa", "yi", "vi")])
 
# 3. Modelo de efectos aleatorios --------------------------------------------
# REML estima la varianza entre estudios (tau²); test = "knha" aplica la
# corrección de Knapp-Hartung, recomendable con pocos estudios.
modelo <- rma(yi, vi, data = datos, method = "REML", test = "knha")
print(summary(modelo))
 
# Resultado en la métrica original del alfa, con intervalo de confianza (IC)
# e intervalo de predicción (IP). El IP indica dónde se situaría el alfa de
# una nueva muestra y es clave para interpretar la heterogeneidad.
print(predict(modelo, transf = transf.iabt, digits = 3))
 
# 4. Heterogeneidad -----------------------------------------------------------
# Q: prueba de homogeneidad; I²: % de variabilidad atribuible a diferencias
# reales entre muestras; tau²: varianza entre muestras.
cat("Q =", round(modelo$QE, 2), "; p =", signif(modelo$QEp, 3),
    "; I2 =", round(modelo$I2, 1), "%; tau2 =", round(modelo$tau2, 4), "\n")
print(confint(modelo))   # IC de tau² e I²
 
# 5. Metarregresión -----------------------------------------------------------
# 5a. Moderador continuo: ¿explica la edad media parte de la heterogeneidad?
#     R² = proporción de tau² explicada por el moderador.
mr_edad <- rma(yi, vi, mods = ~ edad_media, data = datos,
               method = "REML", test = "knha")
print(summary(mr_edad))
# Alfa estimado para muestras de 15 y de 25 años de edad media
print(predict(mr_edad, newmods = c(15, 25), transf = transf.iabt, digits = 3))
# Diagnóstico: S05 (40.4 años) está muy alejada del resto (13.0-26.5 años), por
# lo que puede determinar por sí sola la pendiente. Se comprueba y se repite el
# análisis sin ella.
print(influence(mr_edad))
mr_edad_sinS05 <- rma(yi, vi, mods = ~ edad_media, data = datos,
                      subset = muestra != "S05", method = "REML", test = "knha")
print(summary(mr_edad_sinS05))
print(predict(mr_edad_sinS05, newmods = c(15, 25), transf = transf.iabt, digits = 3))
 
# 5b. Moderador categórico: ¿difiere la fiabilidad entre papel y online?
mr_formato <- rma(yi, vi, mods = ~ formato, data = datos,
                  method = "REML", test = "knha")
print(summary(mr_formato))
# Alfa estimado para cada formato (0 = papel, 1 = online)
print(predict(mr_formato, newmods = c(0, 1), transf = transf.iabt, digits = 3))

# 5c. Ambos moderadores a la vez: las muestras online tienen mayor edad media,
#     así que los dos efectos están parcialmente confundidos. Con 15 muestras,
#     este modelo es solo exploratorio.
print(aggregate(edad_media ~ formato, data = datos, FUN = mean))
mr_ambos <- rma(yi, vi, mods = ~ edad_media + formato, data = datos,
                method = "REML", test = "knha")
print(summary(mr_ambos))
 
# 6. Gráfico de bosque (forest plot) -----------------------------------------
# La línea vertical (.70) es el criterio convencional de fiabilidad aceptable.
# addpred = TRUE añade el intervalo de predicción al efecto global.
png("forest_plot.png", width = 2200, height = 1500, res = 220)
par(mar = c(4, 4, 0, 2))
forest(modelo, transf = transf.iabt, slab = datos$etiqueta,
       xlab = "Alfa de Cronbach (regulación introyectada)",
       header = c("Muestra (país, formato)", "Alfa [IC 95%]"),
       refline = .70, digits = 2, order = "obs",
       alim = c(.4, .9), steps = 6,
       addpred = TRUE, mlab = "Modelo de efectos aleatorios (IC e IP 95%)")
dev.off()
 
# 7. Sesgo de publicación -----------------------------------------------------
# 7a. Prueba de regresión de Egger et al. (1997): asimetría del embudo
egger <- regtest(modelo)
print(egger)
 
# 7b. Trim-and-fill (Duval y Tweedie, 2000): estima cuántas muestras
#     "faltarían" para que el embudo fuese simétrico y recalcula el efecto.
#     trimfill() no conserva la corrección de Knapp-Hartung, así que se reajusta
#     el modelo con las muestras imputadas para que el IC y el IP sean
#     comparables con los del modelo principal. Con heterogeneidad alta, el
#     resultado es solo un análisis de sensibilidad.
tf <- trimfill(modelo)
print(tf)
modelo_tf <- rma(tf$yi, tf$vi, method = "REML", test = "knha")
print(predict(modelo_tf, transf = transf.iabt, digits = 3))
 
# 7c. Gráfico de embudo con las muestras imputadas (círculos blancos).
#     La asimetría puede deberse a sesgo de publicación o a otros efectos
#     de estudios pequeños (p. ej., diferencias reales entre muestras).
png("funnel_plot.png", width = 1800, height = 1500, res = 220)
par(mar = c(5, 4, 1, 2))
funnel(tf, xlab = "Alfa transformado (Bonett)", ylab = "Error típico", legend = FALSE)
dev.off()
 
# 8. Análisis de sensibilidad -------------------------------------------------
# Excluir cada muestra por turnos (leave-one-out) y buscar casos influyentes.
print(leave1out(modelo, transf = transf.iabt, digits = 3))
inf <- influence(modelo)
print(inf)   # las muestras influyentes aparecen marcadas con un asterisco
 
# 9. Dependencia de las muestras ----------------------------------------------
# E01 y E04 aportan dos muestras cada uno. Como comprobación se ajusta un modelo
# multinivel (muestras dentro de estudios). test = "t" con dfs = "contain" usa la
# distribución t, para que el IC sea comparable con el de Knapp-Hartung.
# Con solo dos estudios con más de una muestra, la varianza entre estudios
# (sigma^2.1) se estima con muy poca información.
mm <- rma.mv(yi, vi, random = ~ 1 | estudio/muestra, data = datos,
             method = "REML", test = "t", dfs = "contain")
print(mm)
print(predict(mm, transf = transf.iabt, digits = 3))

# 10. Versiones (reproducibilidad) --------------------------------------------
print(sessionInfo())
