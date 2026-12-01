# 21_transiciones_y_cotejo_ceey.R — matrices de transición, canal del trabajo
#                                   del padre y cotejo con las cifras del CEEY
#
# Propósito
#   A. Canal del negocio familiar (diseño estatal). La extorsión golpea a
#      quien tiene un negocio: si ése es el canal, la triple diferencia debería
#      ser más fuerte entre hijos de padres con negocio propio que entre hijos
#      de asalariados o jornaleros (p49, trabajo del principal sostén a los 14).
#   B. Transiciones por quintil. La pendiente rango-rango resume toda la
#      matriz de movilidad; las autoridades y el CEEY suelen reportar celdas
#      concretas (quedarse en el quintil más bajo). Se estima el efecto de la
#      dosis sobre la probabilidad de quedarse abajo (origen Q1) y arriba
#      (origen Q5) con un modelo lineal de probabilidad, y se traduce a la
#      escala de la pendiente para ver si esta métrica gana potencia:
#      con celdas entidad x grupo de nacimiento se estima cuánto sube la
#      permanencia en Q1 cuando la pendiente sube una unidad ("tipo de
#      cambio"); el efecto mínimo detectable de la transición, dividido entre
#      ese tipo de cambio, es el EMD equivalente en pendiente.
#   C. Cotejo con las cifras publicadas por el CEEY (Informe de Movilidad
#      Social en México 2025, ESRU-EMOVI 2023). Las cifras dependen de cómo se
#      calculan los quintiles: dentro de cada cohorte de nacimiento (como en
#      este artículo) o sobre toda la población de 25 a 64 años (como el
#      CEEY), y de si la región es la de los 14 años o la actual.
#
# Correspondencia con el artículo: cuadro 4 (con el script 15) y cuadro A3
# (cotejo con el CEEY).
# Salida: output/resultados/transiciones.rds

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("21. TRANSICIONES, TRABAJO DEL PADRE Y COTEJO CON EL CEEY")

# Datos ----
df <- leer_limpio("emovi_construida")
M <- leer_limpio("muestra_estatal")
K <- escala_intensidad(M); PEND <- pendiente(M$r_ori, M$r_des, M$factor)
num <- function(x) suppressWarnings(as.numeric(x))
media_w <- function(y, w) sum(w * y) / sum(w)

# A. Triple diferencia según el trabajo del padre ----
# p49: trabajo del principal sostén del hogar a los 14 años. Negocio propio
# (4, 5, 6), asalariado (1, 2), jornalero (3) u otro.
titulo("A. TRIPLE DIFERENCIA SEGÚN EL TRABAJO DEL PADRE A LOS 14 AÑOS")
p49 <- num(M$p49)
M$padre <- ifelse(p49 %in% c(4, 5, 6), "negocio", ifelse(p49 %in% c(1, 2), "asalariado", ifelse(p49 %in% 3, "jornalero", "otro")))
PADRE <- list()
for (g in c("negocio", "asalariado", "jornalero")) {
  d <- M[M$padre == g, ]
  m <- ddd_estatal(d); c25 <- comb_lineal(m, c(dosis = 1, b3 = 0.25))
  PADRE[[g]] <- list(n = nrow(d), b3 = m$coef[["b3"]] * K, se = m$se[["b3"]] * K,
                     p25 = c25$est * K * 100, se_p25 = c25$se * K * 100)
  registrar(sprintf("  %-11s n %5d  b3 %+.4f (%.4f)  p25 %+5.2f (%.2f)", g, nrow(d), PADRE[[g]]$b3, PADRE[[g]]$se,
                    PADRE[[g]]$p25, PADRE[[g]]$se_p25))
}
diagnostico("Clasificación del trabajo del padre", sprintf("(negocio propio %.1f%%, asalariado %.1f%%, jornalero %.1f%%, otro o sin dato %.1f%%)",
            100 * mean(M$padre == "negocio"), 100 * mean(M$padre == "asalariado"), 100 * mean(M$padre == "jornalero"), 100 * mean(M$padre == "otro")))

# B. Transiciones por quintil ----
# lpm(): modelo lineal de probabilidad del desenlace binario sobre la dosis,
# con efectos fijos de entidad y de año de nacimiento.
titulo("B. TRANSICIONES POR QUINTIL (modelo lineal de probabilidad)")
lpm <- function(d, y, etq) {
  X <- cbind(const = 1, dosis = d$dosis, dummies(as.integer(d$p19), "e_"), dummies(as.integer(d$nac), "c_"))
  m <- mco_agrupado(as.numeric(y), X, d$factor, d$p19)
  b <- m$coef[["dosis"]] * K; se <- m$se[["dosis"]] * K
  registrar(sprintf("  %-40s efecto por d.e. de intensidad %+.4f (%.4f)  tasa media %.3f  n %d", etq, b, se,
                    media_w(as.numeric(y), d$factor), nrow(d)))
  list(etiq = etq, b = b, se = se, t = b / se, n = nrow(d))
}
q1 <- M[M$q_ori == 1, ]; q5 <- M[M$q_ori == 5, ]
TR <- list(lpm(q1, q1$q_des == 1, "Quedarse en el quintil más bajo (origen Q1)"),
           lpm(q5, q5$q_des == 5, "Quedarse en el quintil más alto (origen Q5)"))
# Tipo de cambio entre la pendiente y la permanencia en Q1: en celdas entidad
# x grupo de nacimiento (con al menos 60 personas y 15 en Q1), regresión de la
# tasa de permanencia en Q1 sobre la pendiente rango-rango de la celda.
M$gc <- cut(M$nac, c(1958, 1970, 1978, 1986, 1998), labels = paste0("g", 1:4))
cel <- do.call(rbind, lapply(split(M, list(M$p19, M$gc), drop = TRUE), function(s) {
  if (nrow(s) < 60 || sum(s$q_ori == 1) < 15) return(NULL)
  data.frame(pend = pendiente(s$r_ori, s$r_des, s$factor), tasa = mean(s$q_des[s$q_ori == 1] == 1))
}))
tc <- unname(coef(lm(tasa ~ pend, data = cel))[2])
emd_tr <- 2.8 * TR[[1]]$se / abs(tc)
registrar(sprintf("  Tipo de cambio (%d celdas): +1 en la pendiente sube la permanencia en Q1 en %.3f", nrow(cel), tc))
registrar(sprintf("  EMD de la transición expresado en pendiente: %.3f (%.0f%% de la pendiente base)", emd_tr, 100 * emd_tr / PEND))
comprobar("Las tasas de transición de cada celda están entre 0 y 1", all(cel$tasa >= 0 & cel$tasa <= 1))

# C. Cotejo con las cifras publicadas por el CEEY ----
# Variante A: quintiles dentro de la cohorte y región a los 14 años (la
# definición de este proyecto). B: quintiles sobre toda la muestra, región a
# los 14. C: como B, con la región actual.
titulo("C. COTEJO CON LAS CIFRAS PUBLICADAS POR EL CEEY")
# Cifras del boletín del 30 de junio de 2025 y de la presentación del Informe
# de Movilidad Social en México 2025 (CEEY), en por ciento.
PUB <- c(nacional_q1_sigue = 50, norte_q1_sigue = 37, centro_norte_q1_sigue = 31, sur_q1_sigue = 64,
         nacional_q1_llega_q5 = 2, mujeres_q5_sigue = 47, hombres_q5_sigue = 53)
REG <- c(norte = 1, centro_norte = 3, sur = 5)
uno <- rep(1, nrow(df))
df$qA_ori <- df$q_ori; df$qA_des <- df$q_des
for (v in c("ori", "des")) {
  r <- rango_ponderado(df[[paste0("idx_", v)]], df$factor, uno)
  df[[paste0("qB_", v)]] <- pmin(pmax(ceiling(r * 5), 1), 5)
}
pct <- function(s, y) 100 * media_w(as.numeric(y), s$factor)
cifras <- function(q, region) {
  o <- df[[paste0(q, "_ori")]]; d <- df[[paste0(q, "_des")]]
  out <- list(); n <- list()
  a <- o == 1; out$nacional_q1_sigue <- pct(df[a, ], d[a] == 1); n$nacional_q1_sigue <- sum(a)
  out$nacional_q1_llega_q5 <- pct(df[a, ], d[a] == 5); n$nacional_q1_llega_q5 <- sum(a)
  for (k in names(REG)) { s <- a & region %in% REG[[k]]; out[[paste0(k, "_q1_sigue")]] <- pct(df[s, ], d[s] == 1); n[[paste0(k, "_q1_sigue")]] <- sum(s) }
  for (k in list(c("mujeres", 1), c("hombres", 0))) {
    s <- o == 5 & df$mujer == as.numeric(k[2]); out[[paste0(k[1], "_q5_sigue")]] <- pct(df[s, ], d[s] == 5); n[[paste0(k[1], "_q5_sigue")]] <- sum(s)
  }
  list(cifras = out, n = n)
}
VAR <- list(A = cifras("qA", num(df$region_14)), B = cifras("qB", num(df$region_14)), C = cifras("qB", num(df$region)))
registrar(sprintf("  %-24s %8s %8s %8s %8s", "cifra (%)", "CEEY", "A", "B", "C"))
for (k in names(PUB)) registrar(sprintf("  %-24s %8.1f %8.1f %8.1f %8.1f", k, PUB[[k]], VAR$A$cifras[[k]], VAR$B$cifras[[k]], VAR$C$cifras[[k]]))
registrar("  A: quintiles dentro de cohorte, región a los 14; B: quintiles sobre toda la muestra, región a los 14; C: como B con la región actual")
comprobar("Con quintiles sobre toda la muestra cada quintil de origen pesa 20% de la población",
          all(abs(tapply(df$factor, df$qB_ori, sum) / sum(df$factor) - 0.2) < 0.02))
CEEY_COMP <- list(
  publicado = list(norte_bajo_no_supera = 37, sur_bajo_no_supera = 64, mujeres_alto_permanece = 47, hombres_alto_permanece = 53),
  nuestro = list(norte_bajo_no_supera = VAR$A$cifras$norte_q1_sigue, sur_bajo_no_supera = VAR$A$cifras$sur_q1_sigue,
                 mujeres_alto_permanece = VAR$A$cifras$mujeres_q5_sigue, hombres_alto_permanece = VAR$A$cifras$hombres_q5_sigue,
                 nacional_bajo_permanece = VAR$A$cifras$nacional_q1_sigue, nacional_bajo_llega_alto = VAR$A$cifras$nacional_q1_llega_q5),
  n = list(norte_bajo_no_supera = VAR$A$n$norte_q1_sigue, sur_bajo_no_supera = VAR$A$n$sur_q1_sigue,
           mujeres_alto_permanece = VAR$A$n$mujeres_q5_sigue, hombres_alto_permanece = VAR$A$n$hombres_q5_sigue,
           nacional_bajo_permanece = VAR$A$n$nacional_q1_sigue, nacional_bajo_llega_alto = VAR$A$n$nacional_q1_llega_q5),
  fuente = "CEEY, boletín de prensa del 30 de junio de 2025, Informe de Movilidad Social en México 2025",
  definicion = "Toda la ESRU-EMOVI 2023 (25 a 64 años); quintiles del índice de activos dentro de cada cohorte; región a los 14 años")

# Salidas ----
guardar_tabla(data.frame(cifra = names(PUB), ceey = unname(PUB), A = unlist(VAR$A$cifras[names(PUB)]),
                         B = unlist(VAR$B$cifras[names(PUB)]), C = unlist(VAR$C$cifras[names(PUB)]),
                         n_A = unlist(VAR$A$n[names(PUB)])), "tf5_cotejo_ceey")
R <- list(complementos = list(padre_estatal = PADRE, ceey = CEEY_COMP),
          transiciones = list(modelos = TR, tipo_de_cambio = tc, celdas = nrow(cel), emd_pendiente = emd_tr, emd_pct = emd_tr / PEND),
          cotejo_ceey = list(publicado = as.list(PUB), variantes = VAR,
                             definiciones = list(A = "quintiles dentro de cohorte, región a los 14",
                                                 B = "quintiles sobre toda la muestra, región a los 14",
                                                 C = "quintiles sobre toda la muestra, región actual"),
                             fuente = "CEEY (2025), boletín del 30 de junio de 2025 y presentación del informe"))
guardar_resultado("transiciones", R)
escribir_log("21_transiciones_y_cotejo_ceey")
