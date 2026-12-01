# 23_figuras.R — figuras del artículo y figuras de consulta
#
# Propósito
#   Dibujar las figuras a partir de lo que ya calcularon los scripts
#   anteriores; aquí no se estima nada nuevo. Los archivos conservan su
#   nombre; la correspondencia con el artículo es la siguiente.
#
#   figura_1_delitos.png           Figura 1 del artículo. Delitos registrados
#                                  por 100 000 habitantes, 1997-2017 (SESNSP):
#                                  (a) homicidio doloso; (b) extorsión,
#                                  secuestro y robo en carreteras con
#                                  violencia. Sombreado: 2007-2012.
#   figura_3_evento.png            Figura 2 del artículo. Estudio de eventos:
#                                  (a) diseño estatal; (b) diseño municipal
#                                  con el aumento de homicidios del INEGI.
#                                  Círculos abiertos: grupos cuya ventana
#                                  formativa terminó antes del repunte;
#                                  cuadrados: grupos alcanzados por él.
#                                  Intervalos de 95 %.
#   figura_4_perfil_percentil.png  Figura 3 del artículo. Efecto sobre el
#                                  rango esperado de destino por percentil de
#                                  origen (p10 a p90), con intervalos de 95 %:
#                                  diseño municipal con el aumento
#                                  (principal) y con el nivel de homicidios, y
#                                  diseño estatal. Asterisco: el referente de
#                                  EE. UU. en p25 (-1.57).
#
#   Figuras de consulta (no están en la versión final del artículo):
#   figura_2_exposicion.png        Los dos componentes de la dosis estatal:
#                                  (a) fracción de la ventana 10-18 posterior
#                                  a 2007 por año de nacimiento; (b) índice
#                                  medio de violencia 2007-2017 por entidad
#                                  (rayadas: entidades sin observaciones).
#   figura_5_conglomerados.png     (a) dendrograma de Ward; (b) silueta media
#                                  por número de conglomerados; (c)
#                                  trayectoria media de cada conglomerado con
#                                  bandas de más/menos una d.e.
#   figura_6_lisa_bivariado.png    Movilidad del municipio contra (a) la tasa
#                                  de homicidio y (b) el aumento de homicidios
#                                  de sus vecinos.
#   figura_G1 a figura_G6          G1 LISA de la violencia; G2 índice de
#                                  cuatro delitos; G3 cada delito; G4
#                                  movilidad; G5 riqueza de origen y de
#                                  destino; G6 riqueza de origen contra la
#                                  violencia de los vecinos.
#
# Formato
#   174 mm de ancho (una columna de texto), tipografía sin serifa, 600 ppp en
#   las gráficas y 300 ppp en los mapas. Cada serie lleva marcador y trazo
#   distintos para que la figura se lea en blanco y negro. Los mapas usan la
#   convención de GeoDa (rojo alto-alto, azul bajo-bajo, tonos claros para los
#   atípicos) y cada categoría lleva su cuenta en la leyenda.
#
# Sin los microdatos de la ESRU-EMOVI se dibujan sólo las figuras que usan
# fuentes públicas: figura_1, figura_5, G1 y G3.
# Salida: output/figuras/*.png

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("23. FIGURAS")

# Paleta, dispositivo gráfico y funciones de apoyo ----
# abrir() abre un PNG con el tamaño en pulgadas y la resolución indicados;
# cerrar() lo cierra y lo anota en ESCRITAS para la comprobación final.
GRIS <- "#595959"; NEGRO <- "#1A1A1A"; AZUL <- "#1F4E79"; ROJO <- "#A63A2B"; VERDE <- "#2E6B2E"
TIPO_PNG <- if (isTRUE(capabilities("cairo"))) "cairo" else getOption("bitmapType")
abrir <- function(nombre, ancho_pulg, alto_pulg, ppp = 600, puntos = 9) {
  png(file.path(RUTAS$figuras, nombre), width = ancho_pulg, height = alto_pulg, units = "in", res = ppp,
      pointsize = puntos, type = TIPO_PNG, bg = "white")
  par(family = "sans")
}
ANCHO <- 174 / 25.4
ESCRITAS <- character(0)
cerrar <- function(nombre) { dev.off(); ESCRITAS <<- c(ESCRITAS, nombre); registrar("  ", nombre) }

# Ejes "limpios": sólo izquierdo e inferior, con rejilla horizontal tenue.
lienzo <- function(xlim, ylim, xlab = "", ylab = "", xticks = NULL, sombra = NULL) {
  plot(NA, xlim = xlim, ylim = ylim, axes = FALSE, xlab = xlab, ylab = ylab)
  if (!is.null(sombra)) rect(sombra[1], par("usr")[3], sombra[2], par("usr")[4], col = adjustcolor("black", 0.055), border = NA)
  abline(h = axTicks(2), col = "#D9D9D9", lwd = 0.6)
  axis(1, at = if (is.null(xticks)) axTicks(1) else xticks, lwd = 0.7); axis(2, las = 1, lwd = 0.7)
  box(bty = "l", lwd = 0.7)
}

# figura_1_delitos.png (figura 1 del artículo) ----
panel <- leer_limpio("panel_sesnsp")
DEL <- c("homicidio", "extorsion", "secuestro", "robo_carr")
nac <- aggregate(panel[, c(DEL, "pob")], by = list(year = panel$year), FUN = sum, na.rm = TRUE)
tasa <- nac; for (k in DEL) tasa[[k]] <- nac[[k]] / nac$pob * 1e5
tasa$robo_carr[tasa$year < 2002] <- NA            # no se registra antes de 2002
abrir("figura_1_delitos.png", ANCHO, 3.1)
par(mfrow = c(1, 2), mar = c(3.6, 4.2, 2, 0.8), mgp = c(2.4, 0.6, 0))
lienzo(c(1997, 2017), c(0, max(tasa$homicidio) * 1.05), "Año", "Delitos registrados por cada 100 000 habitantes",
       seq(1997, 2017, 4), sombra = c(2007, 2012))
lines(tasa$year, tasa$homicidio, type = "o", pch = 16, cex = 0.55, col = ROJO, lwd = 1.3)
title("(a) Homicidio doloso", font.main = 1, cex.main = 1.05)
ser <- list(c("extorsion", "Extorsión", 15, 2, AZUL), c("secuestro", "Secuestro", 17, 4, VERDE),
            c("robo_carr", "Robo en carreteras con violencia", 18, 3, "#8C6D1F"))
lienzo(c(1997, 2017), c(0, max(unlist(tasa[, DEL[-1]]), na.rm = TRUE) * 1.05), "Año", "", seq(1997, 2017, 4), sombra = c(2007, 2012))
for (s in ser) lines(tasa$year, tasa[[s[1]]], type = "o", pch = as.integer(s[3]), cex = 0.55, lty = as.integer(s[4]), col = s[5], lwd = 1.3)
title("(b) Delitos de depredación económica", font.main = 1, cex.main = 1.05)
legend("topleft", legend = sapply(ser, `[`, 2), pch = as.integer(sapply(ser, `[`, 3)), lty = as.integer(sapply(ser, `[`, 4)),
       col = sapply(ser, `[`, 5), bty = "n", cex = 0.9, seg.len = 2.6)
cerrar("figura_1_delitos.png")

# figura_2_exposicion.png (consulta) ----
# Esta figura y las dos siguientes usan la encuesta.
if (HAY_EMOVI) {
M <- leer_limpio("muestra_estatal")
anios <- 1959:1998
phi <- fraccion_ventana(anios)
v <- panel[panel$year >= 2007 & panel$year <= 2017, ]
ints <- sort(tapply(v$indice, v$cve, mean))
usada <- as.integer(names(ints)) %in% unique(M$p19)
abrir("figura_2_exposicion.png", ANCHO, 3.3)
layout(matrix(1:2, 1), widths = c(1, 1.5))
par(mar = c(3.6, 4.2, 2, 0.8), mgp = c(2.4, 0.6, 0))
lienzo(c(1958.5, 1998.5), c(-0.03, 1.05), "Año de nacimiento", "φ(c): fracción de los 10 a 18 años después de 2007",
       seq(1960, 1990, 10))
xs <- c(anios - 0.5, max(anios) + 0.5); ys <- c(phi, phi[length(phi)])
n_ <- length(xs)                                   # escalones centrados en cada año
polygon(c(xs[1], c(rbind(xs[-n_], xs[-1])), xs[n_]), c(0, rep(ys[-n_], each = 2), 0), col = adjustcolor(ROJO, 0.16), border = NA)
lines(xs, ys, type = "s", col = NEGRO, lwd = 1.5)
arrows(1985, 0.78, 1997.5, 1.0, length = 0.05, col = GRIS, lwd = 0.7)
text(1985, 0.78, "exposición\ncompleta", pos = 1, cex = 0.85, col = GRIS)
title("(a) El componente de cohorte", font.main = 1, cex.main = 1.05)
par(mar = c(3.6, 4.2, 2, 0.5))
bp <- barplot(ints, names.arg = ABREV_ENT[as.integer(names(ints))], las = 2, cex.names = 0.66,
              col = ifelse(usada, ROJO, "#BFBFBF"), border = NEGRO, lwd = 0.4, axes = FALSE,
              ylab = "Índice medio de violencia, 2007-2017")
barplot(ifelse(usada, 0, ints), col = NEGRO, density = 25, angle = 45, border = NA, add = TRUE, axes = FALSE,
        names.arg = rep("", length(ints)))                 # rayado sólo en las entidades sin observaciones
axis(2, las = 1, lwd = 0.7); abline(h = 0, col = NEGRO, lwd = 0.7)
title("(b) El componente de entidad", font.main = 1, cex.main = 1.05)
legend("topleft", legend = c("En la muestra de estimación", "Sin observaciones"), fill = c(ROJO, "#BFBFBF"),
       border = NA, bty = "n", cex = 0.9)
cerrar("figura_2_exposicion.png")

# figura_3_evento.png (figura 2 del artículo) ----
# Lee los coeficientes del estudio de eventos guardados por los scripts 10 y
# 14. Los grupos previos al repunte (y el de referencia) van en azul.
est <- readRDS(file.path(RUTAS$resultados, "estatal.rds"))
mun <- readRDS(file.path(RUTAS$resultados, "municipal_inegi.rds"))$municipal_inegi$estimaciones$aum
ETQ <- c("≤1970", "1971-74", "1975-78", "1979-82", "1983-86", "1987-90", "1991-94", "1995-98")
de_lista <- function(coef) list(b = sapply(coef, `[[`, "b"), se = sapply(coef, `[[`, "se"),
                                prev = sapply(coef, function(c) isTRUE(c$previo) || isTRUE(c$ref) || identical(c$grupo, "1979-82")))
paneles <- list(c(de_lista(est$evento_estatal$coef), tit = "(a) Diseño estatal", F = est$evento_estatal$F, p = est$evento_estatal$p),
                c(de_lista(mun$evento), tit = "(b) Diseño municipal, aumento de homicidios", F = mun$F, p = mun$p))
abrir("figura_3_evento.png", 10.4, 4.2, puntos = 10)
par(mfrow = c(1, 2), mar = c(5.2, 4.6, 2, 0.8), oma = c(1.6, 0, 0, 0), mgp = c(2.6, 0.6, 0))
for (j in 1:2) {
  P <- paneles[[j]]; x <- 0:7
  lo <- P$b - 1.96 * P$se; hi <- P$b + 1.96 * P$se
  plot(NA, xlim = c(-0.5, 7.5), ylim = range(c(lo, hi, 0)) * 1.08, axes = FALSE, xlab = "", ylab = "")
  rect(4.5, par("usr")[3], 7.5, par("usr")[4], col = adjustcolor(ROJO, 0.06), border = NA)
  abline(h = axTicks(2), col = "#D9D9D9", lwd = 0.6); abline(h = 0, col = NEGRO, lwd = 0.8)
  axis(1, at = x, labels = FALSE, lwd = 0.8); axis(2, las = 1, lwd = 0.8); box(bty = "l", lwd = 0.8)
  text(x, par("usr")[3] - 0.04 * diff(par("usr")[3:4]), ETQ, srt = 45, adj = 1, xpd = TRUE, cex = 0.84)
  mtext("Grupo de año de nacimiento", side = 1, line = 4)
  if (j == 1) mtext("Cambio en la pendiente origen-destino\npor desviación estándar de intensidad", side = 2, line = 2.8)
  ok <- P$se > 0
  arrows(x[ok & P$prev], lo[ok & P$prev], x[ok & P$prev], hi[ok & P$prev], angle = 90, code = 3, length = 0.03, col = AZUL, lwd = 1.2)
  arrows(x[ok & !P$prev], lo[ok & !P$prev], x[ok & !P$prev], hi[ok & !P$prev], angle = 90, code = 3, length = 0.03, col = ROJO, lwd = 1.2)
  points(x[P$prev], P$b[P$prev], pch = 21, bg = "white", col = AZUL, cex = 1.1)
  points(x[!P$prev], P$b[!P$prev], pch = 15, col = ROJO, cex = 1.1)
  title(P$tit, font.main = 1, cex.main = 1.05)
  u <- par("usr")
  if (j == 1) text(u[1] + 0.03 * diff(u[1:2]), u[4] - 0.03 * diff(u[3:4]), sprintf("Prueba conjunta de\ntendencias previas:\nF = %.2f, p = %.2f", P[["F"]], P[["p"]]),
                   adj = c(0, 1), cex = 0.84, col = GRIS)
  else text(u[1] + 0.36 * diff(u[1:2]), u[3] + 0.04 * diff(u[3:4]), sprintf("Prueba conjunta de\ntendencias previas:\nF = %.2f, p = %.2f", P[["F"]], P[["p"]]),
            adj = c(0, 0), cex = 0.84, col = GRIS)
}
par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
plot(0, 0, type = "n", bty = "n", xaxt = "n", yaxt = "n")
legend("bottom", legend = c("Ventana formativa previa al repunte", "Ventana formativa alcanzada por el repunte"),
       pch = c(21, 15), pt.bg = c("white", NA), col = c(AZUL, ROJO), lty = 1, lwd = 1.2, horiz = TRUE, bty = "n", cex = 0.9, xpd = TRUE)
cerrar("figura_3_evento.png")

# figura_4_perfil_percentil.png (figura 3 del artículo) ----
# Perfil del efecto por percentil de origen. Lee el perfil municipal que
# guarda 14_municipal_inegi.R y el estatal de 10_disenio_estatal.R. Las tres
# series se desplazan un poco en el eje horizontal (dx) para que los
# intervalos no se encimen.
perf <- readRDS(file.path(RUTAS$resultados, "municipal_inegi.rds"))$complementos$perfil_municipal_inegi
perf_est <- est$movilidad_absoluta$por_percentil
a_df <- function(l) data.frame(p = 100 * sapply(l, `[[`, "percentil"), e = sapply(l, `[[`, "efecto"),
                               lo = sapply(l, `[[`, "ic_bajo"), hi = sapply(l, `[[`, "ic_alto"))
SER <- list(list(d = a_df(perf$D_aum), etq = "Diseño municipal: aumento de homicidios (principal)", col = ROJO, pch = 15, lty = 1, dx = -1.4),
            list(d = a_df(perf$D_niv), etq = "Diseño municipal: nivel de homicidios", col = AZUL, pch = 21, lty = 2, dx = 0),
            list(d = a_df(perf_est), etq = "Diseño estatal: índice de cuatro delitos", col = GRIS, pch = 17, lty = 3, dx = 1.4))
comprobar("El perfil de la figura 4 tiene los cinco percentiles en las tres series",
          all(sapply(SER, function(s) identical(s$d$p, c(10, 25, 50, 75, 90)))))
yl <- range(c(unlist(lapply(SER, function(s) c(s$d$lo, s$d$hi))), SHARKEY, 0))
abrir("figura_4_perfil_percentil.png", ANCHO, 3.6)
par(mar = c(3.6, 4.6, 0.8, 0.8), mgp = c(2.4, 0.6, 0))
lienzo(c(5, 95), yl * 1.05, "Percentil de origen", "Efecto sobre el rango esperado de destino\n(puntos de rango por d.e. de violencia)",
       c(10, 25, 50, 75, 90))
abline(h = 0, col = NEGRO, lwd = 0.8)
for (s in SER) {
  x <- s$d$p + s$dx
  arrows(x, s$d$lo, x, s$d$hi, angle = 90, code = 3, length = 0.025, col = s$col, lwd = 1.1)
  lines(x, s$d$e, lty = s$lty, col = s$col, lwd = 1)
  points(x, s$d$e, pch = s$pch, col = s$col, bg = "white", cex = 1.05)
}
points(25 + 2.8, SHARKEY, pch = 8, col = NEGRO, cex = 1.1, lwd = 1.2)
text(25 + 4.2, SHARKEY, "Referente de EE. UU. (p25)", adj = c(0, 0.5), cex = 0.82, col = NEGRO)
legend("bottomleft", legend = sapply(SER, `[[`, "etq"), pch = sapply(SER, `[[`, "pch"), lty = sapply(SER, `[[`, "lty"),
       col = sapply(SER, `[[`, "col"), pt.bg = "white", bty = "n", cex = 0.82, seg.len = 2.4)
cerrar("figura_4_perfil_percentil.png")

}  # fin de las figuras 2, 3 y 4, que usan la encuesta

# figura_5_conglomerados.png (consulta) ----
# Lee el árbol y la partición guardados por 12_conglomerados.R.
cg <- readRDS(file.path(RUTAS$clean, "conglomerados.rds"))
cr <- readRDS(file.path(RUTAS$resultados, "conglomerados.rds"))$conglomerados
ward <- cg$ward; Fm <- cg$Fm; h <- cg$h
COLS_CG <- c(AZUL, ROJO, VERDE)
abrir("figura_5_conglomerados.png", 10.4, 8.0, puntos = 10)
layout(matrix(c(1, 2, 3, 3), 2, byrow = TRUE), widths = c(1.55, 1), heights = c(1, 1.05))
par(mar = c(4.2, 4.4, 2.2, 0.8), mgp = c(2.6, 0.6, 0))
# Cada rama toma el color de su conglomerado; las uniones por encima del corte
# en k conglomerados (la rama que llega a cada conglomerado incluida) van en gris.
colorear <- function(n, padre_mixto) {
  g <- unique(ward[labels(n)])
  attr(n, "edgePar") <- list(col = if (length(g) == 1 && !padre_mixto) COLS_CG[g] else "#8C8C8C", lwd = 1)
  if (is.leaf(n)) {
    attr(n, "label") <- ABREV_ENT[as.integer(attr(n, "label"))]; attr(n, "nodePar") <- list(pch = NA, lab.cex = 0.74)
  } else for (i in seq_along(n)) n[[i]] <- colorear(n[[i]], length(g) > 1)
  n
}
dd <- colorear(as.dendrogram(h), TRUE)
plot(dd, ylab = "Distancia", axes = FALSE); axis(2, las = 1, lwd = 0.8)
title("(a) Dendrograma de Ward sobre las trayectorias", font.main = 1, cex.main = 1.05)
ks <- as.integer(names(cr$silueta_ward)); sw <- unlist(cr$silueta_ward); sk <- unlist(cr$silueta_kmedias)
lienzo(range(ks), range(c(sw, sk)) + c(-0.02, 0.02), "Número de conglomerados (k)", "Silueta media", ks)
abline(v = K_CONGLOM, col = GRIS, lty = 3, lwd = 1)
lines(ks, sw, type = "o", pch = 16, lty = 1, col = AZUL, cex = 0.9); lines(ks, sk, type = "o", pch = 15, lty = 2, col = ROJO, cex = 0.9)
legend("topright", legend = c("Ward", "k-medias"), pch = c(16, 15), lty = c(1, 2), col = c(AZUL, ROJO), bty = "n", seg.len = 2.4)
title("(b) Elección de k", font.main = 1, cex.main = 1.05)
anios_t <- as.integer(colnames(Fm))
tray <- lapply(cr$perfiles, function(p) { e <- names(ward)[ward == p$cg]; list(p = p, mu = colMeans(Fm[e, , drop = FALSE]),
                                                                        sd = apply(Fm[e, , drop = FALSE], 2, sd)) })
yl <- range(unlist(lapply(tray, function(t) c(t$mu - t$sd, t$mu + t$sd))), na.rm = TRUE)
lienzo(range(anios_t), yl, "Año", "Índice de violencia\n(estandarizado dentro de cada entidad)", seq(1997, 2017, 2))
abline(h = 0, col = GRIS, lwd = 0.8); abline(v = 2007, col = NEGRO, lty = 2, lwd = 1)
text(2007, par("usr")[4], "2007", adj = c(-0.15, 1.3), cex = 0.86)
EST_CG <- list(c(1, 16), c(2, 15), c(3, 17))
for (t in tray) {
  c_ <- t$p$cg; s <- EST_CG[[c_]]
  ok <- !is.na(t$sd)
  if (any(ok)) polygon(c(anios_t[ok], rev(anios_t[ok])), c(t$mu[ok] - t$sd[ok], rev(t$mu[ok] + t$sd[ok])), col = adjustcolor(COLS_CG[c_], 0.08), border = NA)
  lines(anios_t, t$mu, type = "o", lty = s[1], pch = s[2], col = COLS_CG[c_], lwd = 1.7, cex = 0.7)
}
legend("topleft", legend = sapply(tray, function(t) sprintf("Conglomerado %d: %d entidades, pico %d", t$p$cg, t$p$n_entidades, t$p$pico)),
       lty = sapply(tray, function(t) EST_CG[[t$p$cg]][1]), pch = sapply(tray, function(t) EST_CG[[t$p$cg]][2]),
       col = COLS_CG[sapply(tray, function(t) t$p$cg)], bty = "n", seg.len = 2.6)
title("(c) Trayectoria media de cada conglomerado", font.main = 1, cex.main = 1.05)
cerrar("figura_5_conglomerados.png")

# Mapas (consulta) ----
# Leen el mapa con las medidas y los cuadrantes LISA que escribe
# 17_espacial.R. mapa() colorea los municipios según su cuadrante; con
# 'mascara', los municipios sin datos suficientes de movilidad quedan en
# blanco. dos_paneles() arma una figura con dos mapas y una nota.
archivo_mapa <- file.path(RUTAS$tablas, "espacial_municipios.gpkg")
if (EJECUTAR_ESPACIAL && file.exists(archivo_mapa)) {
  suppressPackageStartupMessages(library(sf))
  G <- sf::st_make_valid(sf::st_read(archivo_mapa, quiet = TRUE))
  geo <- sf::st_simplify(sf::st_geometry(G), preserveTopology = TRUE, dTolerance = 600)
  EST <- sf::st_simplify(sf::st_geometry(aggregate(G["ent"], by = list(e = G$ent), FUN = function(x) x[1])),
                         preserveTopology = TRUE, dTolerance = 600)
  con <- as.logical(G$con_mov); con[is.na(con)] <- FALSE
  TINTA <- "#1f1f1f"; TINTA2 <- "#5c5c5c"
  COL <- c(`1` = "#b2182b", `3` = "#1f4e9a", `2` = "#4a9fd8", `4` = "#ef8a62", `0` = "#e4e3df")
  ORDEN <- c("1", "3", "2", "4", "0")
  miles <- function(n) format(n, big.mark = " ", trim = TRUE)
  mapa <- function(col, etiquetas, tit, mascara = NULL) {
    q <- G[[col]]; q[is.na(q)] <- -1
    if (!is.null(mascara)) q[!mascara] <- -1
    color <- ifelse(as.character(q) %in% names(COL), COL[as.character(q)], "#ffffff")
    par(mar = c(0, 0, 1.4, 0))
    plot(geo, col = color, border = if (is.null(mascara)) "#ffffff" else "#bdbcb7", lwd = 0.08)
    plot(EST, col = NA, border = "#4a4a4a", lwd = 0.45, add = TRUE)
    title(tit, adj = 0, font.main = 2, cex.main = 1.1, col.main = TINTA, line = 0.3)
    leg <- sprintf("%s  (%s)", etiquetas[ORDEN], miles(sapply(ORDEN, function(k) sum(q == as.numeric(k)))))
    fill <- COL[ORDEN]; brd <- rep(NA, 5)
    if (!is.null(mascara)) { leg <- c(leg, sprintf("Menos de 5 encuestados  (%s)", miles(sum(q == -1)))); fill <- c(fill, "#ffffff"); brd <- c(brd, "#bdbcb7") }
    legend("bottomleft", legend = leg, fill = fill, border = brd, bty = "n", cex = 0.85, text.col = TINTA, y.intersp = 1.1)
  }
  nota <- function(txt) mtext(txt, side = 1, outer = TRUE, adj = 0, cex = 0.8, col = TINTA2, line = 0.3)
  dos_paneles <- function(nombre, p1, p2, txt) {
    abrir(nombre, ANCHO, 218 / 25.4, ppp = 300, puntos = 8.5)
    par(mfrow = c(2, 1), oma = c(1.4, 0, 0, 0))
    do.call(mapa, p1); do.call(mapa, p2); nota(txt); cerrar(nombre)
  }
  UNI <- c(`1` = "Alto rodeado de altos", `3` = "Bajo rodeado de bajos", `2` = "Bajo rodeado de altos", `4` = "Alto rodeado de bajos", `0` = "No significativo")
  BIV <- c(`1` = "Alta movilidad, vecinos violentos", `3` = "Baja movilidad, vecinos tranquilos", `2` = "Baja movilidad, vecinos violentos",
           `4` = "Alta movilidad, vecinos tranquilos", `0` = "No significativo")
  RIQ <- c(`1` = "Rico rodeado de ricos", `3` = "Pobre rodeado de pobres", `2` = "Pobre rodeado de ricos", `4` = "Rico rodeado de pobres", `0` = "No significativo")
  BIV_RIQ <- c(`1` = "Origen rico, vecinos violentos", `3` = "Origen pobre, vecinos tranquilos", `2` = "Origen pobre, vecinos violentos",
               `4` = "Origen rico, vecinos tranquilos", `0` = "No significativo")
  NOTA_BIV <- "LISA bivariado. La violencia de los vecinos sale de los 2 469 municipios (vecindad reina); 999 permutaciones condicionales, p < 0.05."

  if (HAY_EMOVI) dos_paneles("figura_6_lisa_bivariado.png",
              list("qb_v_nivel", BIV, "a) Movilidad del municipio contra la tasa de homicidio de sus vecinos, 2007-2017", con),
              list("qb_v_aumento", BIV, "b) Movilidad del municipio contra el aumento de homicidios de sus vecinos", con), NOTA_BIV)
  dos_paneles("figura_G1_lisa_violencia.png",
              list("q_v_nivel", UNI, "a) Tasa de homicidio 2007-2017"),
              list("q_v_aumento", UNI, "b) Aumento de la tasa de homicidio respecto de 1990-2006"),
              "LISA univariado, vecindad tipo reina, 999 permutaciones, p < 0.05. Tasas suavizadas con Bayes empírico. Fuente: defunciones del INEGI y población de CONAPO.")
  if (HAY_EMOVI) dos_paneles("figura_G2_lisa_cuatro_delitos.png",
              list("q_v4", UNI, "a) Índice de cuatro delitos del SESNSP, 2011-2017"),
              list("qb_v4", BIV, "b) Movilidad del municipio contra el índice de cuatro delitos de sus vecinos", con),
              "Homicidio doloso, extorsión, secuestro y robo en carreteras con violencia; tasas suavizadas con Bayes empírico. LISA con 999 permutaciones, p < 0.05.")

  # G3: cada delito, cuatro paneles con una sola leyenda
  CORTO <- c(`1` = "AA", `3` = "BB", `2` = "BA", `4` = "AB")
  abrir("figura_G3_lisa_delitos_separados.png", ANCHO, 132 / 25.4, ppp = 300, puntos = 8)
  layout(matrix(c(1, 2, 3, 4, 5, 5), 3, byrow = TRUE), heights = c(1, 1, 0.28)); par(oma = c(1.2, 0, 0, 0))
  for (z in list(c("q_homicidio", "a) Homicidio doloso"), c("q_extorsion", "b) Extorsión"), c("q_secuestro", "c) Secuestro"),
                 c("q_robo_carr", "d) Robo en carreteras con violencia"))) {
    q <- G[[z[1]]]; q[is.na(q)] <- 0
    par(mar = c(0.2, 0, 1.2, 0))
    plot(geo, col = COL[as.character(q)], border = "#ffffff", lwd = 0.05)
    plot(EST, col = NA, border = "#4a4a4a", lwd = 0.3, add = TRUE)
    title(z[2], adj = 0, font.main = 2, cex.main = 1.05, col.main = TINTA, line = 0.2)
    u <- par("usr")
    text(u[1], u[3] + 0.02 * diff(u[3:4]), paste(sprintf("%s %d", CORTO[c("1", "3", "2", "4")], sapply(c(1, 3, 2, 4), function(k) sum(q == k))), collapse = "   "),
         adj = c(0, 0), cex = 0.85, col = TINTA2)
  }
  par(mar = c(0, 0, 0, 0)); plot.new()
  legend("center", legend = c(paste0(UNI[c("1", "3", "2", "4")], " (", CORTO[c("1", "3", "2", "4")], ")"), UNI[["0"]]),
         fill = COL[ORDEN], border = NA, ncol = 3, bty = "n", cex = 0.95)
  nota("SESNSP municipal, 2011-2017; tasas por 100 000 suavizadas con Bayes empírico. LISA univariado, vecindad reina, 999 permutaciones, p < 0.05.")
  cerrar("figura_G3_lisa_delitos_separados.png")

  if (HAY_EMOVI) {
  abrir("figura_G4_lisa_movilidad.png", ANCHO, 112 / 25.4, ppp = 300, puntos = 8.5)
  par(oma = c(1.4, 0, 0, 0))
  mapa("q_mov", UNI, "Movilidad relativa del municipio de origen", con)
  nota("LISA univariado, seis vecinos más cercanos con datos, 999 permutaciones, p < 0.05. Movilidad suavizada con Bayes empírico. Fuente: ESRU-EMOVI 2023.")
  cerrar("figura_G4_lisa_movilidad.png")

  dos_paneles("figura_G5_lisa_riqueza.png",
              list("q_riq_ori", RIQ, "a) Riqueza del hogar a los 14 años de quienes crecieron en el municipio", con),
              list("q_riq_des", RIQ, "b) Riqueza del hogar hoy de quienes crecieron en el municipio", con),
              "Índice de activos del hogar, rango nacional de 0 a 100 dentro de cada generación, suavizado con Bayes empírico. Seis vecinos con datos; 999 permutaciones, p < 0.05.")
  dos_paneles("figura_G6_bivariado_riqueza.png",
              list("qb_riq_ori_v_nivel", BIV_RIQ, "a) Riqueza de origen contra la tasa de homicidio de los vecinos, 2007-2017", con),
              list("qb_riq_ori_v4", BIV_RIQ, "b) Riqueza de origen contra el índice de cuatro delitos de los vecinos, 2011-2017", con), NOTA_BIV)
  }
} else {
  registrar("  Sin output/tablas/espacial_municipios.gpkg: corre antes 17_espacial.R para dibujar los mapas")
}

# Comprobación final ----
# Número esperado de archivos: 5 gráficas (2 sin la encuesta) más 7 mapas
# (2 sin la encuesta) si corrió el módulo espacial.
comprobar("Se escribieron todas las figuras",
          all(file.exists(file.path(RUTAS$figuras, ESCRITAS))) && length(ESCRITAS) == (if (HAY_EMOVI) 5 else 2) + (if (EJECUTAR_ESPACIAL) (if (HAY_EMOVI) 7 else 2) else 0),
          sprintf("(%d archivos)", length(ESCRITAS)))
escribir_log("23_figuras")
