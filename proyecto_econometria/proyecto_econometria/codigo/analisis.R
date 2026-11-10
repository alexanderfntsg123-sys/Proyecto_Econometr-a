# =============================================================================
# Determinantes de la producción manufacturera y elasticidades del sector
# industrial en México, 2024
# Proyecto de Econometría II
# Integrantes: María Fernanda Yañez Obregón, Nataly Pamela Ramírez Cano,
#              Alexander Fuentes Gómez
#
# Datos: Encuesta Mensual de la Industria Manufacturera (EMIM), INEGI.
#        Corte transversal de las clases de actividad SCIAN (6 dígitos), 2024.
# Modelo: regresión lineal múltiple log-log (tipo Cobb-Douglas), MCO.
#
# Cómo correrlo: abrir R o RStudio con la carpeta del proyecto como directorio
# de trabajo (la que contiene "codigo", "datos" y "resultados") y ejecutar
#   source("codigo/analisis.R")
# =============================================================================

# ---- 0. Paquetes ------------------------------------------------------------
paquetes <- c("xml2", "car", "lmtest", "sandwich", "nortest")
for (p in paquetes) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(xml2)
library(car)       # vif(), linearHypothesis()
library(lmtest)    # bptest(), coeftest()
library(sandwich)  # vcovHC() para errores robustos
library(nortest)   # lillie.test() (Kolmogorov-Smirnov con corrección de Lilliefors)

# Carpeta raíz del proyecto. Funciona tanto con source() desde la carpeta del
# proyecto como con File -> Compile Report (que corre desde la carpeta "codigo").
raiz <- if (dir.exists("datos")) "." else ".."
dir.create(file.path(raiz, "resultados"), showWarnings = FALSE)
options(scipen = 999)

# ---- 1. Lectura de los archivos del INEGI -----------------------------------
# El tabulado se descargó en dos partes (enero-junio y julio-diciembre) en
# formato XML de Excel. El INEGI agrega código HTML después de </Workbook>,
# así que primero se recorta el texto y luego se lee como XML.
leer_emim <- function(archivo) {
  r <- readBin(archivo, "raw", file.info(archivo)$size)
  pos <- grepRaw("</Workbook>", r, fixed = TRUE)
  r <- r[1:(pos + nchar("</Workbook>") - 1)]
  if (identical(r[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) r <- r[-(1:3)]   # quita el BOM
  doc <- xml_ns_strip(read_xml(r, encoding = "UTF-8"))
  filas <- xml_find_all(doc, "//Row")

  # Convierte cada fila en un vector de celdas (respetando ss:Index)
  leer_fila <- function(fila) {
    celdas <- xml_find_all(fila, "./Cell")
    valores <- character(0)
    for (c in celdas) {
      idx <- xml_attr(c, "Index")
      if (!is.na(idx)) {
        while (length(valores) < as.integer(idx) - 1) valores <- c(valores, NA)
      }
      dato <- xml_find_first(c, "./Data")
      valores <- c(valores, if (inherits(dato, "xml_missing")) NA else xml_text(dato))
    }
    valores
  }
  tabla <- lapply(filas, leer_fila)

  meses <- tabla[[5]][-(1:3)]          # la fila 5 tiene los nombres de los meses
  registros <- list()
  variable <- NA
  for (f in tabla[-(1:5)]) {
    if (length(f) < 4 || is.na(f[3])) next          # notas al pie, filas vacías
    if (!is.na(f[1])) variable <- f[1]
    valores <- f[4:(3 + length(meses))]
    registros[[length(registros) + 1]] <- data.frame(
      variable = variable, scian = f[3], mes = meses,
      valor = suppressWarnings(as.numeric(valores)),  # "ND" y "NC" pasan a NA
      stringsAsFactors = FALSE)
  }
  do.call(rbind, registros)
}

emim <- rbind(leer_emim(file.path(raiz, "datos/EMIM_2024_ene-jun.xml")),
              leer_emim(file.path(raiz, "datos/EMIM_2024_jul-dic.xml")))

# Nombres cortos para las variables que se usan
emim$var <- NA
emim$var[grepl("^-Personal ocupado total", emim$variable)] <- "personal"
emim$var[grepl("^-Horas trabajadas por el personal ocupado total", emim$variable)] <- "horas"
emim$var[grepl("^-Remuneraciones pagadas al personal ocupado", emim$variable)] <- "remuneraciones"
emim$var[grepl("^-Total de valor de producci", emim$variable)] <- "produccion"
emim <- emim[!is.na(emim$var), ]

# Solo las clases de actividad (código SCIAN de 6 dígitos)
emim <- emim[grepl("^[0-9]{6} ", emim$scian), ]
cat("Clases de actividad en los archivos:", length(unique(emim$scian)), "\n")

# ---- 2. De datos mensuales a anuales ----------------------------------------
# Flujos (producción, horas, remuneraciones): suma de los 12 meses.
# Acervo (personal ocupado): promedio de los 12 meses.
# Si falta algún mes (dato confidencial), el total anual queda como NA.
anual <- function(v, f) {
  x <- emim[emim$var == v, ]
  r <- tapply(x$valor, x$scian, function(z) if (length(z) == 12 && all(!is.na(z))) f(z) else NA)
  r[sort(names(r))]
}
datos <- data.frame(
  scian          = sort(unique(emim$scian)),
  produccion     = as.numeric(anual("produccion", sum)),       # miles de pesos
  horas          = as.numeric(anual("horas", sum)),            # miles de horas
  remuneraciones = as.numeric(anual("remuneraciones", sum)),   # miles de pesos
  personal       = as.numeric(anual("personal", mean)),        # personas
  stringsAsFactors = FALSE)
datos$codigo    <- substr(datos$scian, 1, 6)
datos$subsector <- substr(datos$scian, 1, 3)

# Variables derivadas
datos$rem_media     <- datos$remuneraciones / datos$personal          # miles de pesos por trabajador al año
datos$horas_por_trab <- datos$horas * 1000 / datos$personal           # horas por trabajador al año

# Limpieza: se eliminan las clases con datos faltantes o en cero
eliminadas <- datos$scian[!complete.cases(datos[, c("produccion","horas","remuneraciones","personal")]) |
                          datos$produccion <= 0 | datos$horas <= 0 |
                          datos$remuneraciones <= 0 | datos$personal <= 0]
cat("Clases eliminadas por datos faltantes o en cero:", length(eliminadas), "\n")
print(eliminadas)
datos <- datos[!(datos$scian %in% eliminadas), ]
cat("Observaciones finales:", nrow(datos), "\n")

# Transformación logarítmica
datos$lnY  <- log(datos$produccion)
datos$lnL  <- log(datos$personal)
datos$lnH  <- log(datos$horas)
datos$lnW  <- log(datos$rem_media)
datos$lnHL <- log(datos$horas_por_trab)

write.csv(datos, file.path(raiz, "resultados/base_final.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- 3. Análisis exploratorio -----------------------------------------------
descriptiva <- function(x) c(Media = mean(x), Mediana = median(x), Desv.Est = sd(x),
                             Minimo = min(x), Maximo = max(x))
tab_desc <- t(sapply(datos[, c("produccion","personal","horas","rem_media","horas_por_trab")], descriptiva))
rownames(tab_desc) <- c("Valor de producción (miles de pesos)",
                        "Personal ocupado (personas)",
                        "Horas trabajadas (miles de horas)",
                        "Remuneración media (miles de pesos por trabajador)",
                        "Horas por trabajador al año")
print(round(tab_desc, 2))
write.csv(round(tab_desc, 2), file.path(raiz, "resultados/tabla1_descriptiva.csv"), fileEncoding = "UTF-8")

# Histogramas: justifican la transformación logarítmica
png(file.path(raiz, "resultados/fig1_histogramas.png"), width = 1600, height = 800, res = 150)
par(mfrow = c(1, 2))
hist(datos$produccion / 1e6, breaks = 30, col = "grey75", border = "white",
     main = "Valor de producción", xlab = "Miles de millones de pesos", ylab = "Frecuencia")
hist(datos$lnY, breaks = 30, col = "steelblue", border = "white",
     main = "Logaritmo del valor de producción", xlab = "ln(producción)", ylab = "Frecuencia")
dev.off()

# Dispersión de ln(Y) contra cada variable explicativa
png(file.path(raiz, "resultados/fig2_dispersion.png"), width = 1800, height = 600, res = 150)
par(mfrow = c(1, 3))
for (v in c("lnL","lnHL","lnW")) {
  etiqueta <- c(lnL = "ln(personal ocupado)", lnHL = "ln(horas por trabajador)",
                lnW = "ln(remuneración media)")[v]
  plot(datos[[v]], datos$lnY, pch = 19, col = adjustcolor("steelblue", 0.6),
       xlab = etiqueta, ylab = "ln(valor de producción)")
  abline(lm(datos$lnY ~ datos[[v]]), col = "firebrick", lwd = 2)
}
dev.off()

correlaciones <- cor(datos[, c("lnY","lnL","lnH","lnHL","lnW")])
print(round(correlaciones, 3))
write.csv(round(correlaciones, 3), file.path(raiz, "resultados/tabla_correlaciones.csv"), fileEncoding = "UTF-8")

# ---- 4. Estimación ----------------------------------------------------------
# Modelo 1: ln(Y) = b0 + b1 ln(L) + b2 ln(H) + b3 ln(W) + u
m1 <- lm(lnY ~ lnL + lnH + lnW, data = datos)
# Modelo 2 (misma información, sin colinealidad): ln(Y) = g0 + g1 ln(L) + g2 ln(H/L) + g3 ln(W) + u
m2 <- lm(lnY ~ lnL + lnHL + lnW, data = datos)
print(summary(m1))
print(summary(m2))

# ---- 5. Pruebas de hipótesis y de supuestos ---------------------------------
cat("\nVIF modelo 1:\n"); print(vif(m1))
cat("\nVIF modelo 2:\n"); print(vif(m2))

# Rendimientos constantes a escala del trabajo: H0: b1 + b2 = 1  (equivale a g1 = 1)
rce_m1 <- linearHypothesis(m1, "lnL + lnH = 1")
rce_m2 <- linearHypothesis(m2, "lnL = 1")
print(rce_m1); print(rce_m2)

# Elasticidad unitaria de la remuneración media: H0: b3 = 1
w_unit <- linearHypothesis(m2, "lnW = 1")
print(w_unit)

# Heterocedasticidad (Breusch-Pagan) y normalidad de los residuos (Shapiro-Wilk)
bp <- bptest(m2); print(bp)
sw <- shapiro.test(residuals(m2)); print(sw)

# Jarque-Bera: JB = n/6 * (S^2 + (K - 3)^2 / 4) ~ chi-cuadrada con 2 g.l.
# (S = asimetría, K = curtosis; da el mismo resultado que tseries::jarque.bera.test)
e <- residuals(m2); n_e <- length(e); ec <- e - mean(e)
asimetria <- mean(ec^3) / mean(ec^2)^1.5
curtosis  <- mean(ec^4) / mean(ec^2)^2
jb_est <- n_e / 6 * (asimetria^2 + (curtosis - 3)^2 / 4)
jb_p   <- pchisq(jb_est, df = 2, lower.tail = FALSE)
cat("\nJarque-Bera: asimetría =", round(asimetria, 4), " curtosis =", round(curtosis, 4),
    " JB =", round(jb_est, 4), " p-valor =", signif(jb_p, 4), "\n")

# Kolmogorov-Smirnov contra la normal (residuos estandarizados) y su versión
# con corrección de Lilliefors, que es la adecuada cuando la media y la varianza se estiman
ks <- ks.test((e - mean(e)) / sd(e), "pnorm"); print(ks)
lil <- lillie.test(e); print(lil)

# Errores estándar robustos (HC1), por si hay heterocedasticidad
vc_rob <- vcovHC(m2, type = "HC1")
print(coeftest(m2, vcov. = vc_rob))
rce_rob <- linearHypothesis(m2, "lnL = 1", vcov. = vc_rob)
print(rce_rob)

# ---- 6. Tablas de resultados ------------------------------------------------
estrellas <- function(p) ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.1, "*", "")))
resumen_modelo <- function(m, vc = vcov(m)) {
  b <- coef(m); se <- sqrt(diag(vc)); p <- 2 * pt(-abs(b / se), df.residual(m))
  data.frame(coeficiente = round(b, 4), error_est = round(se, 4),
             t = round(b / se, 3), p_valor = round(p, 4), signif = estrellas(p))
}
tab2 <- list(modelo1 = resumen_modelo(m1), modelo2 = resumen_modelo(m2),
             modelo2_robusto = resumen_modelo(m2, vc_rob))
for (n in names(tab2)) write.csv(tab2[[n]], paste0(raiz, "/resultados/tabla2_", n, ".csv"), fileEncoding = "UTF-8")
s2 <- summary(m2)
ajuste <- data.frame(
  medida = c("R2", "R2 ajustado", "F", "p-valor F", "Observaciones"),
  valor  = c(round(s2$r.squared, 4), round(s2$adj.r.squared, 4), round(s2$fstatistic[1], 2),
             signif(pf(s2$fstatistic[1], s2$fstatistic[2], s2$fstatistic[3], lower.tail = FALSE), 4),
             nobs(m2)))
write.csv(ajuste, file.path(raiz, "resultados/tabla2_ajuste.csv"), row.names = FALSE, fileEncoding = "UTF-8")

tab3 <- data.frame(
  prueba = c("Rendimientos constantes a escala del trabajo (b1 + b2 = 1)",
             "Rendimientos constantes a escala, errores robustos",
             "Elasticidad unitaria de la remuneración media (b3 = 1)",
             "Heterocedasticidad (Breusch-Pagan)",
             "Normalidad de los residuos (Shapiro-Wilk)",
             "Normalidad de los residuos (Jarque-Bera)",
             "Normalidad de los residuos (Kolmogorov-Smirnov)",
             "Normalidad de los residuos (Kolmogorov-Smirnov con corrección de Lilliefors)"),
  estadistico = round(c(rce_m2$F[2], rce_rob$F[2], w_unit$F[2], bp$statistic, sw$statistic,
                        jb_est, ks$statistic, lil$statistic), 4),
  p_valor = signif(c(rce_m2$`Pr(>F)`[2], rce_rob$`Pr(>F)`[2], w_unit$`Pr(>F)`[2], bp$p.value, sw$p.value,
                     jb_p, ks$p.value, lil$p.value), 4))
tab3$decision_5pct <- ifelse(tab3$p_valor < 0.05, "Se rechaza H0", "No se rechaza H0")
print(tab3)
write.csv(tab3, file.path(raiz, "resultados/tabla3_pruebas.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- 7. Intervalos de confianza ---------------------------------------------
# 7a. Intervalos al 95% de las elasticidades
ic_coef <- cbind(estimacion = coef(m2), confint(m2, level = 0.95))
print(round(ic_coef, 4))
write.csv(round(ic_coef, 4), file.path(raiz, "resultados/tabla4a_ic_elasticidades.csv"), fileEncoding = "UTF-8")

# 7b. Intervalos de la predicción promedio y puntual (individual)
# Escenario A: clase típica (valores medianos). Escenario B: 10% más personal.
tipica <- data.frame(lnL = median(datos$lnL), lnHL = median(datos$lnHL), lnW = median(datos$lnW))
mas10  <- transform(tipica, lnL = lnL + log(1.10))
nuevo  <- rbind(tipica, mas10)
prom   <- predict(m2, nuevo, interval = "confidence", level = 0.95)   # media condicional
indiv  <- predict(m2, nuevo, interval = "prediction", level = 0.95)   # una clase concreta
# Se regresa a pesos con exp(); se expresa en millones de pesos (los datos están en miles)
a_millones <- function(x) round(exp(x) / 1000, 1)
tab4b <- data.frame(
  escenario = c("Clase típica (medianas)", "Clase típica con 10% más personal"),
  prediccion = a_millones(prom[, "fit"]),
  promedio_inf = a_millones(prom[, "lwr"]), promedio_sup = a_millones(prom[, "upr"]),
  puntual_inf = a_millones(indiv[, "lwr"]), puntual_sup = a_millones(indiv[, "upr"]))
cat("\nPredicciones del valor anual de producción (millones de pesos):\n")
print(tab4b)
write.csv(tab4b, file.path(raiz, "resultados/tabla4b_ic_predicciones.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- 8. Gráfica de residuos -------------------------------------------------
png(file.path(raiz, "resultados/fig3_residuos.png"), width = 1600, height = 800, res = 150)
par(mfrow = c(1, 2))
plot(fitted(m2), residuals(m2), pch = 19, col = adjustcolor("steelblue", 0.6),
     xlab = "Valores ajustados de ln(producción)", ylab = "Residuos", main = "Residuos contra ajustados")
abline(h = 0, lty = 2)
qqnorm(residuals(m2), pch = 19, col = adjustcolor("steelblue", 0.6), main = "Gráfica Q-Q de los residuos",
       xlab = "Cuantiles teóricos (normal)", ylab = "Cuantiles de los residuos")
qqline(residuals(m2), col = "firebrick", lwd = 2)
dev.off()

cat("\nListo. Las tablas y figuras quedaron en la carpeta 'resultados'.\n")
