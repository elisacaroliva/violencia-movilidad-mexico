# 16_desenlaces_alternativos.R — ocho desenlaces en lugar del rango de activos
#
# Propósito
#   Comprobar que el resultado no depende de medir el destino con activos del
#   hogar. La lista se fijó antes de estimar: rango de ingreso per cápita (el
#   más cercano a la literatura estadounidense), rango de escolaridad, años de
#   escolaridad, terminar la media superior, superar la escolaridad de los
#   padres, trabajar, estar afiliado al IMSS y tener una ocupación no manual;
#   más dos transiciones desde el quintil más bajo. Tres diseños: municipal con
#   el aumento, municipal con el nivel y estatal. Con nueve desenlaces y tres
#   diseños, algún valor p bajo aparecería por azar; por eso se corrige por
#   pruebas múltiples con Holm sobre los ocho alternativos.
#
# Correspondencia con el artículo: cuadro 5.
# Salida: output/resultados/desenlaces.rds

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("16. DESENLACES ALTERNATIVOS")
exigir_poblacion_municipal()

# Datos ----
df <- leer_limpio("emovi_construida")
Mm <- leer_limpio("muestra_municipal")
M <- leer_limpio("muestra_estatal")
inegi <- leer_limpio("inegi_municipal")
num <- function(x) suppressWarnings(as.numeric(x))
na_si <- function(x, cond) { x <- as.numeric(x); x[cond] <- NA; x }

# Desenlaces ----
# Cada desenlace se construye para todos los encuestados y se une a las
# muestras por 'index'. na_si() deja como faltante a quien no respondió la
# pregunta, para no contarlo como un cero. Variables de la encuesta: ingc_pc
# (ingreso per cápita del hogar), p59 (1 a 5 = trabaja), p18_1 (1 = afiliado
# al IMSS) y clase (5 y 6 = ocupación no manual).
Y <- data.frame(index = df$index,
  r_ing = rango_ponderado(num(df$ingc_pc), df$factor, df$cohorte),
  r_esc = df$r_des_ed, anios_esc = df$ed_yo,
  media_sup = na_si(df$ed_yo >= 12, is.na(df$ed_yo)),
  supera_padres = na_si(df$ed_yo > df$ed_pad, is.na(df$ed_yo) | is.na(df$ed_pad)),
  trabaja = na_si(num(df$p59) %in% 1:5, is.na(num(df$p59))),
  imss = na_si(num(df$p18_1) %in% 1, is.na(num(df$p18_1))),
  no_manual = na_si(num(df$clase) %in% c(5, 6), is.na(num(df$clase))))
# Lista de desenlaces: variable, etiqueta y factor de escala (100 para leer
# rangos y proporciones en puntos; 1 para años de escolaridad).
LISTA <- list(c("r_des", "Rango de activos (principal)", 100), c("r_ing", "Rango de ingreso per cápita", 100),
              c("r_esc", "Rango de escolaridad", 100), c("anios_esc", "Años de escolaridad", 1),
              c("media_sup", "Terminó media superior", 100), c("supera_padres", "Superó la escolaridad de sus padres", 100),
              c("trabaja", "Trabaja", 100), c("imss", "Afiliado al IMSS", 100), c("no_manual", "Ocupación no manual", 100))

# Medidas de violencia de cada diseño: aumento y nivel municipales (INEGI) e
# intensidad estatal (SESNSP). En el diseño estatal la entidad hace el papel
# de 'mun' para reutilizar las mismas funciones.
tdum <- dummies(Mm$tam, "t_"); for (cc in colnames(tdum)) Mm[[cc]] <- tdum[, cc]; TAMS <- colnames(tdum)
Mm <- merge(Mm, Y, by = "index", all.x = TRUE, sort = FALSE)
post <- inegi$post[match(Mm$mun, inegi$cvemun)]; pre <- inegi$pre[match(Mm$mun, inegi$cvemun)]
Mm$D_aum <- intraestatal(log1p(post) - log1p(pre), Mm$p19)
Mm$D_niv <- intraestatal(log1p(post), Mm$p19)
Me <- merge(M, Y, by = "index", all.x = TRUE, sort = FALSE)
Me$D_est <- Me$intens; Me$mun <- Me$p19
K <- sd(tapply(M$intens, M$p19, function(x) x[1]))

# Funciones de estimación ----
# estimar(): triple diferencia con el desenlace y; devuelve b3 y el efecto en
# p25 por d.e. de la medida, sus valores p, la media y la d.e. del desenlace.
# transicion(): entre quienes tienen origen en el quintil 1, modelo lineal de
# probabilidad de un desenlace binario sobre la dosis.
estimar <- function(d, y, D, cl, controles, k) {
  d <- d[!is.na(d[[y]]), ]
  dos <- d[[D]] * d$frac
  X <- cbind(const = 1, r_ori = d$r_ori, trat = dos, b3 = d$r_ori * dos, bloque_fijos(d, tams = controles))
  m <- mco_agrupado(as.numeric(d[[y]]), X, d$factor, d[[cl]], quitar_constantes = TRUE)
  k <- if (is.null(k)) sd(d[[D]]) else k
  cl25 <- comb_lineal(m, c(trat = 1, b3 = 0.25))
  b3 <- m$coef[["b3"]] * k; se3 <- m$se[["b3"]] * k
  list(b3 = b3, se_b3 = se3, p_b3 = pval_normal(b3, se3), p25 = cl25$est * k, se_p25 = cl25$se * k,
       p_p25 = pval_normal(cl25$est, cl25$se), n = nrow(d),
       media = sum(d[[y]] * d$factor) / sum(d$factor), de_y = sd(d[[y]]))
}
transicion <- function(d, yfun, D, cl, k) {
  d <- d[d$q_ori == 1, ]; d$y <- as.numeric(yfun(d))
  X <- cbind(const = 1, trat = d[[D]] * d$frac, r_ori = d$r_ori,
             dummies(as.integer(d$nac), "c_"), dummies(as.integer(d$p19), "e_"))
  m <- mco_agrupado(d$y, X, d$factor, d[[cl]], quitar_constantes = TRUE)
  k <- if (is.null(k)) sd(d[[D]]) else k
  b <- m$coef[["trat"]] * k; se <- m$se[["trat"]] * k
  list(b = b, se = se, p = pval_normal(b, se), n = nrow(d), media = sum(d$y * d$factor) / sum(d$factor))
}

# Estimación por diseño ----
# Para cada diseño se estiman los nueve desenlaces y las dos transiciones; la
# corrección de Holm se aplica sobre los ocho desenlaces alternativos (el
# primero es el resultado principal).
DISENOS <- list(list("mun_aumento", "Municipal, aumento (INEGI)", Mm, "D_aum", "mun", TAMS, NULL),
                list("mun_nivel", "Municipal, nivel (INEGI)", Mm, "D_niv", "mun", TAMS, NULL),
                list("estatal", "Estatal (SESNSP)", Me, "D_est", "p19", NULL, K))
RES <- list()
for (z in DISENOS) {
  filas <- lapply(LISTA, function(l) {
    r <- estimar(z[[3]], l[1], z[[4]], z[[5]], z[[6]], z[[7]])
    mult <- as.numeric(l[3])
    for (cc in c("b3", "se_b3", "p25", "se_p25")) r[[cc]] <- r[[cc]] * mult
    c(r, list(desenlace = l[2], clave = l[1]))
  })
  alt <- which(sapply(filas, `[[`, "clave") != "r_des")
  hb <- holm(sapply(filas[alt], `[[`, "p_b3")); hp <- holm(sapply(filas[alt], `[[`, "p_p25"))
  for (i in seq_along(alt)) { filas[[alt[i]]]$p_b3_holm <- hb[i]; filas[[alt[i]]]$p_p25_holm <- hp[i] }
  tr <- list(sigue_q1 = transicion(z[[3]], function(x) x$q_des == 1, z[[4]], z[[5]], z[[7]]),
             llega_q45 = transicion(z[[3]], function(x) x$q_des >= 4, z[[4]], z[[5]], z[[7]]))
  minp <- min(sapply(filas[alt], function(f) min(f$p_b3_holm, f$p_p25_holm)))
  RES[[z[[1]]]] <- list(etiq = z[[2]], desenlaces = filas, transiciones = tr, min_p_holm = minp)
  registrar(sprintf("\n  %s", z[[2]]))
  for (f in filas) registrar(sprintf("    %-38s b3 %+7.3f (%.3f)  p25 %+7.3f (%.3f)  n %d", f$desenlace,
                                     f$b3, f$se_b3, f$p25, f$se_p25, f$n))
  registrar(sprintf("    Menor p corregido por Holm: %.3f", minp))
}

# Comprobaciones y salidas ----
comprobar("Holm: los valores p corregidos nunca son menores que los originales",
          all(unlist(lapply(RES, function(r) sapply(r$desenlaces, function(x) is.null(x$p_b3_holm) || x$p_b3_holm >= x$p_b3 - 1e-12)))))
guardar_tabla(do.call(rbind, lapply(names(RES), function(k) cbind(disenio = k,
  filas_a_df(lapply(RES[[k]]$desenlaces, function(f) f[c("clave", "b3", "se_b3", "p25", "se_p25", "n")]))))),
  "ty_desenlaces_alternativos")
guardar_resultado("desenlaces", list(desenlaces_alternativos = RES))
escribir_log("16_desenlaces_alternativos")
