# 03_emovi_muestra.R — índices de recursos, rangos, dosis y muestra analítica
#
# Propósito
#   Pasar de la ESRU-EMOVI 2023 a las variables del modelo:
#
#   * Origen y destino. La encuesta no pregunta el ingreso del hogar a los 14
#     años, y recordar un ingreso de hace décadas no es confiable; los activos
#     (refrigerador, auto, piso firme) sí se recuerdan bien. Por eso origen y
#     destino se miden con índices de recursos del hogar: primer componente
#     principal de 42 reactivos de servicios, vivienda, bienes y activos más el
#     número de cuartos (origen) y de 39 reactivos más cuartos (destino).
#   * Rangos. Cada índice se convierte en rango percentil ponderado dentro de
#     la cohorte de nacimiento del CEEY. La pendiente rango-rango resultante es
#     la medida de persistencia intergeneracional (Chetty et al., 2014).
#   * Dosis de exposición. D = I(e) x phi(c): la intensidad de violencia de la
#     entidad donde vivía a los 14 años por la fracción de su ventana formativa
#     (10 a 18 años) que cayó en 2007 o después.
#   * Otras variables: años de escolaridad propios y del padre más escolarizado,
#     origen rural (localidad de menos de 2 500 habitantes, definición del
#     INEGI), corresidencia con los padres y migración entre entidades.
#
# Muestra analítica
#   Personas con entidad a los 14 años en el país que viven hoy en esa misma
#   entidad, porque la dosis se asigna por el lugar de la ventana formativa.
#   La especificación que incluye a los migrantes se estima como robustez.
#
# Salidas (data/clean)
#   emovi_construida.rds   todos los encuestados con dosis y rangos válidos
#   muestra_estatal.rds    muestra analítica

source(file.path(Sys.getenv("REPLICA_RAIZ", "."), "scripts", "00_configuracion.R"), encoding = "UTF-8")
iniciar_log()
titulo("03. ESRU-EMOVI 2023: ÍNDICES, RANGOS, DOSIS Y MUESTRA")

# Reactivos de los índices ----
# Origen: preguntas sobre el hogar a los 14 años; destino: preguntas sobre el
# hogar actual. Los nombres son los de las variables de la encuesta.
ORIGEN <- c(paste0("p26", letters[1:5]),    # servicios de la vivienda a los 14
            paste0("p29", letters[1:7]),    # características de la vivienda
            paste0("p31", letters[1:15]),   # bienes duraderos
            paste0("p32", letters[1:15]))   # propiedades y activos
DEST <- c(paste0("p94", letters[1:7]), paste0("p96", letters[1:18]), paste0("p97", letters[1:14]))
# Escolaridad: los trece niveles de p9 (y 97 = ninguno) a años completos.
ANIOS_ESC <- c(`97` = 0, `1` = 0, `2` = 6, `3` = 9, `4` = 9, `5` = 12, `6` = 12, `7` = 8,
               `8` = 11, `9` = 14, `10` = 11, `11` = 16, `12` = 16, `13` = 18)
num <- function(x) suppressWarnings(as.numeric(x))
a_anios <- function(v) unname(ANIOS_ESC[as.character(num(v))])

# Lectura de la encuesta ----
# 'entrevistado' tiene un renglón por persona; 'hogar' un renglón por
# integrante del hogar actual, que sirve para saber quién vive con sus padres.
df <- as.data.frame(haven::zap_labels(haven::read_dta(ARCHIVOS$entrevistado)))
hg <- as.data.frame(haven::zap_labels(haven::read_dta(ARCHIVOS$hogar)))
N_ENTREVISTAS <- nrow(df)
registrar(sprintf("  Entrevistas: %s", format(nrow(df), big.mark = ",")))

# Índices de recursos de origen y de destino ----
# Año de nacimiento aproximado a partir de la edad en 2023.
df$nac <- 2023 - num(df$edad)
io <- indice_pca(df, ORIGEN, numericas = "p30")
id <- indice_pca(df, DEST, numericas = "p99")
df$idx_ori <- io$indice; df$idx_des <- id$indice
registrar(sprintf("  Índice de origen: %d reactivos, %.1f%% de la varianza en el primer componente",
                  length(ORIGEN) + 1, 100 * io$varianza))
registrar(sprintf("  Índice de destino: %d reactivos, %.1f%% de la varianza", length(DEST) + 1, 100 * id$varianza))

# Variables individuales ----
# p19: entidad a los 14 años; entidad: entidad de residencia actual.
# corresid: algún integrante del hogar actual es padre o madre (p5 = 4).
# rural: localidad de menos de 2 500 habitantes a los 14 años (p21 = 5).
# ed_pad: años de escolaridad del padre o la madre más escolarizado.
df$p19 <- num(df$p19); df$entidad <- num(df$entidad)
df$corresid <- as.integer(df$index %in% hg$index[num(hg$p5) == 4])
df$migro <- as.integer(is.na(df$p19) | is.na(df$entidad) | df$p19 != df$entidad)
df$mujer <- as.integer(num(df$sexo) == 2)
df$rural <- as.integer(!is.na(num(df$p21)) & num(df$p21) == 5)
df$ed_yo <- a_anios(df$p9)
df$ed_pad <- pmax(a_anios(df$p42a), a_anios(df$p42b), na.rm = TRUE)

# Rangos percentiles ----
# Rangos dentro de la cohorte de nacimiento del CEEY, con el factor de
# expansión. q_ori y q_des son los quintiles correspondientes (1 a 5).
df$factor <- num(df$factor); df$cohorte <- num(df$cohorte)
df$r_ori <- rango_ponderado(df$idx_ori, df$factor, df$cohorte)
df$r_des <- rango_ponderado(df$idx_des, df$factor, df$cohorte)
df$r_des_ed <- rango_ponderado(df$ed_yo, df$factor, df$cohorte)
df$q_ori <- pmin(pmax(ceiling(df$r_ori * 5), 1), 5)
df$q_des <- pmin(pmax(ceiling(df$r_des * 5), 1), 5)

# Dosis y muestra analítica ----
# frac: fracción de la ventana de 10 a 18 años que cayó en 2007 o después.
# M: quienes vivían a los 14 en una entidad del país (p19 <= 32) y viven hoy
# en esa misma entidad.
df$frac <- fraccion_ventana(df$nac)
intens <- readRDS(file.path(RUTAS$clean, "intensidad_estatal.rds"))
df$intens <- intens$intens[match(df$p19, intens$cve)]
df$dosis <- df$intens * df$frac
df <- df[!is.na(df$intens) & !is.na(df$r_ori) & !is.na(df$r_des), ]
M <- df[df$p19 <= 32 & df$migro == 0, ]

registrar(sprintf("  Con entidad a los 14 en el país y rangos válidos: %s", format(nrow(df), big.mark = ",")))
registrar(sprintf("  Muestra analítica (viven en su entidad de los 14): %s en %d entidades, nacidos %d-%d",
                  format(nrow(M), big.mark = ","), length(unique(M$p19)), min(M$nac), max(M$nac)))
registrar(sprintf("  Entidades sin observaciones: %s", paste(setdiff(1:32, unique(M$p19)), collapse = ", ")))
registrar(sprintf("  Pendiente rango-rango base: %.4f", pendiente(M$r_ori, M$r_des, M$factor)))
registrar(sprintf("  D.e. de la intensidad entre las entidades de la muestra: %.4f",
                  sd(tapply(M$intens, M$p19, function(x) x[1]))))
registrar(sprintf("  Con alguna exposición (fracción > 0): %.1f%%", 100 * mean(M$frac > 0)))

# Comprobaciones de la medición ----
comprobar("Rangos de origen y destino estrictamente entre 0 y 1",
          all(df$r_ori > 0 & df$r_ori < 1 & df$r_des > 0 & df$r_des < 1))
wq <- tapply(df$factor, list(df$cohorte, df$q_ori), sum); wq <- wq / rowSums(wq)
comprobar("Cada quintil de origen agrupa cerca de 20% de la población de su cohorte (entre 15% y 25%)",
          all(wq > 0.15 & wq < 0.25, na.rm = TRUE), sprintf("(rango %.3f-%.3f)", min(wq, na.rm = TRUE), max(wq, na.rm = TRUE)))
mr <- tapply(df$r_ori * df$factor, df$cohorte, sum) / tapply(df$factor, df$cohorte, sum)
comprobar("El rango medio ponderado es 0.5 en cada cohorte", all(abs(mr - 0.5) < 0.01))
comprobar("El primer componente explica más varianza que un reactivo promedio (origen y destino)",
          io$varianza > 1 / (length(ORIGEN) + 1) && id$varianza > 1 / (length(DEST) + 1))
comprobar("Índice orientado: más activos, rango más alto (correlación con el número de reactivos poseídos > 0)",
          cor(df$idx_ori, rowSums(sapply(ORIGEN, function(cc) num(df[[cc]]) %in% 1))) > 0)
comprobar("Fracción de la ventana entre 0 y 1 y no decreciente con el año de nacimiento",
          all(df$frac >= 0 & df$frac <= 1) && all(diff(tapply(df$frac, df$nac, mean)) >= 0))
comprobar("Dosis cero para todos los nacidos antes de 1989", all(df$dosis[df$nac < 1989] == 0))
comprobar("Una sola intensidad por entidad", all(tapply(M$intens, M$p19, function(x) length(unique(x))) == 1))
comprobar("Escolaridad entre 0 y 18 años", all(df$ed_yo >= 0 & df$ed_yo <= 18, na.rm = TRUE))
diagnostico("Flujo de la muestra", sprintf("(entrevistas %d; con entidad a los 14 en el país %d; muestra analítica %d)",
                                          N_ENTREVISTAS, nrow(df), nrow(M)))
diagnostico("Faltantes en la escolaridad del padre más escolarizado", sprintf("(%.1f%% de la muestra)", 100 * mean(is.na(M$ed_pad))))

# Salidas ----
saveRDS(df, file.path(RUTAS$clean, "emovi_construida.rds"))
saveRDS(M, file.path(RUTAS$clean, "muestra_estatal.rds"))
escribir_log("03_emovi_muestra")
