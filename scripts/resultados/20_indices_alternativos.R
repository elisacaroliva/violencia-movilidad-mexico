# 20_indices_alternativos.R — ¿depende el resultado de cómo se agregan los
#                             cuatro delitos? y ¿de los corresidentes?
#
# Propósito
#   1. El índice estatal promedia cuatro tasas estandarizadas con el mismo
#      peso. Es una decisión de medición: otra igual de defendible daría otra
#      intensidad. Se reestima el diseño estatal con siete formas del índice:
#      el promedio simple (principal); los pesos del primer componente
#      principal de los cuatro delitos (los que mejor resumen su variación
#      común); el promedio sin homicidio; y cada delito por separado.
#      Para cada forma se reporta la correlación de su intensidad 2007-2017
#      con la principal: si es alta y b3 no cambia, la agregación no importa.
#   2. Quienes todavía viven con sus padres tienen un "destino" que en buena
#      parte es el hogar de origen, lo que mecánicamente sube la persistencia.
#      Se reestima el diseño municipal (aumento y nivel del INEGI) con y sin
#      ellos, volviendo a estandarizar la medida dentro de cada submuestra.
#
# Correspondencia con el artículo: cuadro 3, renglón 10 (sin corresidentes).
# Las siete formas del índice son material de consulta.
# Salida: output/resultados/indices_alternativos.rds

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("20. FORMAS ALTERNATIVAS DEL ÍNDICE Y CORRESIDENTES")

# Datos ----
# Z: las cuatro tasas estandarizadas del panel entidad-año (script 02).
panel <- leer_limpio("panel_sesnsp")
M0 <- leer_limpio("muestra_estatal")
DEL <- c("homicidio", "extorsion", "secuestro", "robo_carr")
Z <- as.matrix(panel[, paste0(DEL, "_z")])

# Pesos del componente principal ----
# Pesos del primer componente principal, con signo positivo y normalizados
# para sumar 1. Se calculan con 2002-2017, los años en que se registran los
# cuatro delitos: antes de 2002 el robo en carreteras no tiene registro y entra
# como cero, lo que le quitaría peso de manera artificial. Es el mismo periodo
# del diagnóstico de 02_panel_sesnsp_estatal.R, así que las dos cifras
# coinciden. Los pesos se aplican después a todo el panel; la intensidad usa
# solo 2007-2017.
comp <- Z[panel$year >= 2002 & stats::complete.cases(Z), ]
ev <- eigen(stats::cov(comp), symmetric = TRUE)
v1 <- ev$vectors[, 1] * sign(sum(ev$vectors[, 1]))
w_pca <- v1 / sum(v1); names(w_pca) <- DEL
var_pc1 <- ev$values[1] / sum(ev$values)
registrar(sprintf("  Primer componente: %.0f%% de la varianza; pesos %s", 100 * var_pc1,
                  paste(sprintf("%s %.2f", DEL, w_pca), collapse = ", ")))
comprobar("Los pesos del componente principal suman 1", abs(sum(w_pca) - 1) < 1e-12)

# Las siete formas del índice, calculadas para cada celda entidad-año.
VERS <- list(
  "Promedio simple de los cuatro delitos (principal)" = panel$indice,
  "Pesos del primer componente principal" = as.vector(Z %*% w_pca),
  "Sin homicidio: extorsión, secuestro y robo en carreteras" = rowMeans(Z[, -1], na.rm = TRUE),
  "Sólo homicidio doloso" = Z[, 1], "Sólo extorsión" = Z[, 2], "Sólo secuestro" = Z[, 3],
  "Sólo robo en carreteras con violencia" = Z[, 4])
ventana <- panel$year >= 2007 & panel$year <= 2017
I_princ <- tapply(panel$indice[ventana], panel$cve[ventana], mean)

# A. Diseño estatal con siete formas del índice ----
# Para cada forma: intensidad 2007-2017, dosis, triple diferencia y
# correlación de su intensidad con la principal.
titulo("A. DISEÑO ESTATAL CON SIETE FORMAS DEL ÍNDICE")
EST <- list()
for (nombre in names(VERS)) {
  I <- tapply(VERS[[nombre]][ventana], panel$cve[ventana], mean)
  M <- M0
  M$intens <- unname(I[as.character(M$p19)]); M$dosis <- M$intens * M$frac
  M <- M[!is.na(M$dosis), ]
  K <- escala_intensidad(M); m <- ddd_estatal(M)
  c25 <- comb_lineal(m, c(dosis = 1, b3 = 0.25))
  r <- list(b3 = m$coef[["b3"]] * K, se = m$se[["b3"]] * K, p25 = c25$est * K * 100, se_p25 = c25$se * K * 100,
            corr_con_principal = cor(I[names(I_princ)], I_princ), n = nrow(M))
  r$ic_b3 <- c(r$b3 - 1.96 * r$se, r$b3 + 1.96 * r$se)
  EST[[nombre]] <- r
  registrar(sprintf("  %-58s b3 %+.4f (%.4f)  p25 %+5.2f (%.2f)  corr. con principal %.2f", nombre, r$b3, r$se,
                    r$p25, r$se_p25, r$corr_con_principal))
}
comprobar("La forma principal reproduce la intensidad del diseño estatal",
          max(abs(I_princ[as.character(M0$p19)] - M0$intens)) < 1e-10)

# B. Diseño municipal con y sin corresidentes ----
titulo("B. DISEÑO MUNICIPAL CON Y SIN CORRESIDENTES")
exigir_poblacion_municipal()
Mm <- leer_limpio("muestra_municipal")
inegi <- leer_limpio("inegi_municipal")
tdum <- dummies(Mm$tam, "t_"); for (cc in colnames(tdum)) Mm[[cc]] <- tdum[, cc]; TAMS <- colnames(tdum)
post <- inegi$post[match(Mm$mun, inegi$cvemun)]; pre <- inegi$pre[match(Mm$mun, inegi$cvemun)]
Mm$v_aum <- log1p(post) - log1p(pre); Mm$v_niv <- log1p(post)
Mm <- Mm[!is.na(Mm$v_aum), ]
MUN <- list()
for (z in list(c("v_aum", "aumento"), c("v_niv", "nivel"))) for (incl in c(TRUE, FALSE)) {
  d <- if (incl) Mm else Mm[Mm$corresid == 0, ]
  d$D <- intraestatal(d[[z[1]]], d$p19)          # estandarizada dentro de la submuestra
  dos <- d$D * d$frac
  X <- cbind(const = 1, r_ori = d$r_ori, trat = dos, b3 = d$r_ori * dos, bloque_fijos(d, tams = TAMS))
  m <- mco_agrupado(d$r_des, X, d$factor, d$mun); k <- sd(d$D)
  c25 <- comb_lineal(m, c(trat = 1, b3 = 0.25))
  clave <- sprintf("%s, %s corresidentes", z[2], if (incl) "con" else "sin")
  MUN[[clave]] <- list(b3 = m$coef[["b3"]] * k, se = m$se[["b3"]] * k, p25 = c25$est * k * 100, se_p25 = c25$se * k * 100,
                       n = nrow(d), municipios = length(unique(d$mun)))
  registrar(sprintf("  %-32s b3 %+.4f (%.4f)  p25 %+5.2f (%.2f)  n %d en %d municipios", clave, MUN[[clave]]$b3,
                    MUN[[clave]]$se, MUN[[clave]]$p25, MUN[[clave]]$se_p25, nrow(d), length(unique(d$mun))))
}
diagnostico("Corresidentes con sus padres en la muestra municipal", sprintf("(%.1f%%)", 100 * mean(Mm$corresid == 1)))

# Salidas ----
guardar_tabla(data.frame(indice = names(EST), t(sapply(EST, function(r) unlist(r[c("b3", "se", "p25", "se_p25", "corr_con_principal", "n")])))),
              "tf2_indices_alternativos")
R <- list(indices_alternativos = list(pesos_pca = as.list(w_pca), varianza_pc1 = var_pc1, estatal = EST,
                                      municipal_corresidentes = MUN))
guardar_resultado("indices_alternativos", R)
escribir_log("20_indices_alternativos")
