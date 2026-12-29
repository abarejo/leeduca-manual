# vel_tablas.R (Claude, 23/12/2026) · Tablas del texto de la ficha de velocidad (VEL.qmd y VEL.en.qmd), leídas de datos/agregados/VEL*.
# Así ninguna cifra de esas tablas se copia a mano. Las genera construccion/manual/vel/ficha_velocidad_base14_v1.R (leeduca-datos).
VEL_EN <- c("Palabras aisladas" = "Isolated words", "Pseudopalabras" = "Pseudowords", "Texto en voz alta" = "Text read aloud",
            "Lectura para comprender" = "Reading for comprehension", "Texto continuo (60 s)" = "Continuous text (60 s)")
vt <- function(es, en) if (libro_en_ingles()) en else es
vmed <- function(x) if (libro_en_ingles()) unname(VEL_EN[x]) else x
vtab <- function(d, es, en) { rownames(d) <- NULL; tabla(d, vt(es, en), digitos = 1) }
# los CSV ya vienen redondeados: el empate (34,5; 0,565) se redondea hacia arriba, para que todas las tablas den la misma cifra
sube <- function(x) x + sign(x) * 1e-7
n0 <- function(x) ifelse(is.na(x), "—", num_es(sube(x), 0)); n1 <- function(x) ifelse(is.na(x), "—", num_es(sube(x), 1)); n2 <- function(x) ifelse(is.na(x), "—", num_es(sube(x), 2))
rg <- function(a, b, d = 2) paste0(num_es(a, d), if (libro_en_ingles()) " to " else " a ", num_es(b, d))
VEL_ORD <- names(VEL_EN)

vel_baremo <- function() {
  B <- leer("VEL", "1_Baremo_ppm"); S <- B[B$grupo == "SIN", ]; T <- B[B$grupo != "SIN", ]
  k <- list(c("Palabras aisladas", "6.3"), c("Palabras aisladas", "7.2"), c("Palabras aisladas", "8.3"), c("Pseudopalabras", "6.3"), c("Pseudopalabras", "7.2"), c("Pseudopalabras", "8.3"),
            c("Texto en voz alta", "6.3"), c("Texto en voz alta", "7.1"), c("Texto en voz alta", "7.2"), c("Texto en voz alta", "7.3"), c("Texto en voz alta", "8.1"), c("Texto en voz alta", "8.2"),
            c("Lectura para comprender", "6.3"), c("Lectura para comprender", "7.2"), c("Lectura para comprender", "8.1"))
  d <- do.call(rbind, lapply(k, function(z) { s <- S[S$medida == z[1] & S$momento == z[2], ]; t <- T[T$medida == z[1] & T$momento == z[2], ]
    data.frame(vmed(z[1]), z[2], n0(s$N), n0(s$P10), n0(s$P25), n0(s$P50), n0(s$P75), n0(s$P90), n0(t$N), paste(n0(t$P10), "/", n0(t$P50), "/", n0(t$P90))) }))
  vtab(d, c("Medida", "Momento", "N SIN", "P10", "P25", "P50", "P75", "P90", "N todos", "Todos: P10 / P50 / P90"),
       c("Measure", "Time point", "N", "P10", "P25", "P50", "P75", "P90", "N all", "All: P10 / P50 / P90")) }
# Las tres listas de 1.º (INC-GEN-54): baremo SIN de cada una
vel_listas <- function() { L <- leer("VEL", "1c_Listas_de_1o"); L <- L[L$grupo == "SIN", ]
  vtab(data.frame(vmed(L$medida), as.character(L$lista), L$momento, n0(L$N), n0(L$P10), n0(L$P25), n0(L$P50), n0(L$P75), n0(L$P90)),
       c("Medida", "Lista", "Momento", "N SIN", "P10", "P25", "P50", "P75", "P90"), c("Measure", "List", "Time point", "N", "P10", "P25", "P50", "P75", "P90")) }
vel_muestra <- function() { M <- leer("VEL_indicadores", "1b_Muestra_resumen"); en <- ifelse(grepl("^s", M$en_analisis), vt("sí", "yes"), vt("no (desde 2020/21)", "no (from 2020/21)"))
  vtab(data.frame(vmed(M$medida), en, n0(M$aplicaciones), n0(M$ninos), n0(M$SIN), M$cohortes, rg(M$desde |> as.numeric(), M$hasta |> as.numeric(), 1) |> gsub(pattern = ",", replacement = ".")),
       c("Medida", "En los análisis", "Aplicaciones", "Niños", "De ellos, SIN", "Cohortes", "Momentos"), c("Measure", "In the analyses", "Administrations", "Children", "Of whom non-Preleo", "Cohorts", "Time points")) }
vel_retest <- function() { R <- leer("VEL", "2b_Test_retest_resumen"); R <- R[R$medida != "Texto continuo (60 s)", ]
  vtab(data.frame(vmed(R$medida), R$pares, paste0(n0(R$n_min), "–", n0(R$n_max)), paste0(n2(R$r_min), "–", n2(R$r_max)), n2(R$r_mediana), paste0(n0(R$cambio_min_90_min), "–", n0(R$cambio_min_90_max))),
       c("Medida", "Pares de trimestres", "Niños por par", "r entre trimestres", "r mediana", "Cambio mínimo fiable (90 %), ppm"), c("Measure", "Pairs of terms", "Children per pair", "r between terms", "Median r", "Minimum reliable change (90%), WCPM")) }
vel_formas <- function() { F <- leer("VEL", "3_Formas_A_B"); F <- F[F$medida == "Texto en voz alta" & F$n >= 100, ]
  esc <- ifelse(F$escala == "equiparada", vt("equiparadas", "equated"), vt("sin equiparar", "not equated")); ep <- ifelse(grepl("^hasta", F$epoca), vt("hasta 2019/20", "up to 2019/20"), vt("desde 2020/21", "from 2020/21"))
  vtab(data.frame(F$momento, ep, esc, n0(F$n), n2(F$r), n1(F$sesgo_B_menos_A), rg(F$loa_inf, F$loa_sup, 0)),
       c("Momento", "Cursos", "Formas", "n", "r", "B − A (ppm)", "Límites de acuerdo (95 %)"), c("Time point", "School years", "Forms", "n", "r", "B − A (WCPM)", "Limits of agreement (95%)")) }
vel_12meses <- function() { G <- leer("VEL", "2c_Ganancia_12_meses"); G <- G[G$medida %in% VEL_ORD[1:3] & as.numeric(G$desde) >= 6, ]
  s <- split(G, list(G$medida, G$desde), drop = TRUE); d <- do.call(rbind, lapply(s, function(g) data.frame(medida = g$medida[1], desde = g$desde[1], hasta = g$hasta[1], n = sum(g$n), g = weighted.mean(g$ganancia_12_meses, g$n))))
  d <- d[order(match(d$medida, VEL_ORD), as.numeric(d$desde)), ]
  vtab(data.frame(vmed(d$medida), paste(d$desde, "→", d$hasta), n0(d$n), paste0("+", n0(d$g))), c("Medida", "De → a", "n", "Ganancia media en 12 meses (ppm)"), c("Measure", "From → to", "n", "Mean gain in 12 months (WCPM)")) }
vel_coste <- function() { C <- leer("VEL_contexto", "3_Coste_tiempo"); C <- C[C$medida == "Texto en voz alta" & C$grupo == "SIN", ]
  k <- c("6.3", "7.3", "8.2"); L <- vt(c("Final de 1.º", "Final de 2.º", "Mitad de 3.º"), c("End of Grade 1", "End of Grade 2", "Middle of Grade 3"))
  g <- function(m, p, v) C[[v]][C$momento == m & C$percentil == p]
  d <- do.call(rbind, lapply(1:3, function(i) data.frame(L[i], n0(g(k[i], "P10", "min_por_1000_palabras")), n0(g(k[i], "P50", "min_por_1000_palabras")), n0(g(k[i], "P90", "min_por_1000_palabras")),
    paste0("×", n1(g(k[i], "P10", "multiplicador_vs_adulto")), " / ×", n1(g(k[i], "P50", "multiplicador_vs_adulto")), " / ×", n1(g(k[i], "P90", "multiplicador_vs_adulto"))))))
  vtab(d, c("Minutos para 1.000 palabras en voz alta", "P10", "P50", "P90", "Frente a un adulto (P10 / P50 / P90)"), c("Minutes for 1,000 words aloud", "P10", "P50", "P90", "Relative to an adult (P10 / P50 / P90)")) }
vel_literatura <- function() { L <- leer("VEL_contexto", "1_Comparacion_literatura")
  vtab(data.frame(vt(L$curso, paste("Grade", 1:3)), paste0(n0(L$Ripoll_voz_alta_M), " (", L$Ripoll_voz_alta_rango, ")"), L$ORF_ingles_P50_equiv, paste0(L$momento, ": ", n0(L$LEEDUCA_SIN_M)), paste0(n0(L$LEEDUCA_SIN_P50), " (", L$LEEDUCA_SIN_P10_P90, ")"), n0(L$LEEDUCA_SIN_N), paste0(n0(L$LEEDUCA_todos_M), " / ", n0(L$LEEDUCA_todos_P50)), n0(L$LEEDUCA_todos_N)),
       c("Curso", "Ripoll: M (±1 DT)", "ORF inglés, P50*", "LEEDUCA SIN: M", "LEEDUCA SIN: P50 (P10–P90)", "N SIN", "LEEDUCA todos: M / P50", "N todos"),
       c("Grade", "Ripoll: M (±1 SD)", "English ORF, P50*", "LEEDUCA non-Preleo: M", "LEEDUCA non-Preleo: P50 (P10–P90)", "N non-Preleo", "LEEDUCA all: M / P50", "N all")) }
vel_descriptivos <- function() { D <- leer("VEL_indicadores", "2_Descriptivos_SIN")
  k <- list("Palabras aisladas" = c("5.2", "5.3", "6.1", "6.3", "7.3", "8.3"), "Pseudopalabras" = c("5.2", "6.3", "7.3", "8.3"), "Texto en voz alta" = c("6.3", "7.1", "7.2", "7.3", "8.1", "8.2"), "Lectura para comprender" = c("6.3", "7.3"), "Texto continuo (60 s)" = c("5.3", "6.2"))
  D <- do.call(rbind, lapply(names(k), function(m) D[D$medida == m & D$mom %in% k[[m]], ]))
  vtab(data.frame(vmed(D$medida), D$mom, n0(D$N), n1(D$M), n1(D$DT), n1(D$Md), n2(D$asimetria), n0(D$pct_suelo), n0(D$pct_techo_aciertos)),
       c("Medida", "Momento", "N", "M", "DT", "Md", "Asimetría", "% lee 0", "% con las 12 bien"), c("Measure", "Time point", "N", "M", "SD", "Mdn", "Skewness", "% reading 0", "% with all 12 correct")) }
vel_validez <- function() { P <- leer("VEL_indicadores", "3_Validez_predictiva"); P <- P[!grepl("^3c", P$criterio), ]; a <- grepl("^3a", P$criterio)
  P <- P[a | (P$medida %in% VEL_ORD[1:2] & P$mom %in% c("6.1", "6.3")) | (P$medida %in% VEL_ORD[3:4] & P$mom %in% c("6.3", "7.1")), ]; a <- grepl("^3a", P$criterio); s <- grepl("^0", P$corte)
  vtab(data.frame(ifelse(a, vt("3a dificultad lectora", "3a reading difficulty"), vt("3b comprensión", "3b comprehension")), vmed(P$medida), P$mom, n0(P$n), n0(P$casos), paste0(n2(P$AUC), " (", n2(P$IC_inf), "–", n2(P$IC_sup), ")"),
       ifelse(s, vt("lee 0", "reads 0"), "P16 / P25"), ifelse(s, n2(P$sens_p16), paste(n2(P$sens_p16), "/", n2(P$sens_p25))), ifelse(s, n2(P$esp_p16), paste(n2(P$esp_p16), "/", n2(P$esp_p25)))),
       c("Criterio", "Medida", "Momento", "n", "Casos", "AUC (IC 95 %)", "Corte", "Sens.", "Esp."), c("Criterion", "Measure", "Time point", "n", "Cases", "AUC (95% CI)", "Cut-off", "Sens.", "Spec.")) }
vel_efectos <- function() { E <- leer("VEL_indicadores", "4b_Efectos_resumen"); v <- c("^ISE", "^Edad", "^Sexo", "^Centro")
  cel <- function(m, p) { e <- E[E$medida == m & grepl(p, E$variable), ]; paste0(rg(e$minimo, e$maximo), " (Md ", n2(e$mediana), ")") }
  d <- data.frame(vmed(VEL_ORD), sapply(VEL_ORD, cel, v[1]), sapply(VEL_ORD, cel, v[2]), sapply(VEL_ORD, cel, v[3]), sapply(VEL_ORD, cel, v[4]))
  vtab(d, c("Medida", "ISE (d alto − bajo)", "Edad relativa (d mitad mayor − mitad menor)", "Sexo (d niña − niño)", "Centro (CCI)"), c("Measure", "SES (d high − low)", "Relative age (d older half − younger half)", "Sex (d girl − boy)", "School (ICC)")) }
vel_diferencial <- function() { D <- leer("VEL_indicadores", "5_Prediccion_diferencial"); o <- c("niña", "niño", "bajo (1–3)", "medio (4–6)", "alto (7–10)"); D <- D[order(D$medida != "Texto en voz alta", match(D$grupo, o)), ]
  g <- vt(o, c("girls", "boys", "low (1–3)", "medium (4–6)", "high (7–10)"))[match(D$grupo, o)]; p <- function(x) ifelse(x < .001, "< .001", sub("^[^.,]*[.,]", ".", num_es(x, 3)))
  vtab(data.frame(vmed(D$medida), vt(c(sexo = "Sexo", ise = "ISE"), c(sexo = "Sex", ise = "SES"))[D$variable], g, n0(D$n), n0(D$pct_baja_comprension), n0(D$pct_baja_comp_con_z_medio), n2(D$AUC), p(D$p_intercepto), p(D$p_pendiente)),
       c("Medida", "Variable", "Grupo", "n", "% baja comprensión", "Ídem con velocidad media", "AUC", "p intercepto", "p pendiente"), c("Measure", "Variable", "Group", "n", "% poor comprehension", "Same, at mean speed", "AUC", "p intercept", "p slope")) }
