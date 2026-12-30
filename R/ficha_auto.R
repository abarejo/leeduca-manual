# Ficha automática de una tarea a partir de datos/agregados/AUTO_<tarea>/ (salida de scripts/R/ficha_generica.R) y del catálogo.
# Uso en un .qmd:  ```{r} #| results: asis
#                  ficha_auto("LEC_PAL_2sil") ```
# Genera texto, tablas y figuras con la misma estructura para todas las tareas. El marco teórico y la interpretación se escriben a mano.
FAM_NOM <- c(A = "A · Precisión", B = "B · Denominación rápida", C = "C · Fluidez lectora oral", D = "D · Eficiencia con tiempo limitado",
             E = "E · Decisión con tiempo de respuesta", F = "F · Amplitud y memoria", G = "G · Comprensión")
PANT <- c("imágenes en pantalla" = "formato_imagenes.png", "lectura en voz alta de una lista" = "formato_lista.png",
          "denominación rápida de una serie" = "formato_ran.png", "elección entre opciones" = "formato_decision.png")
y_es <- function(v) if (length(v) < 2) paste(v) else paste(paste(head(v, -1), collapse = ", "), "y", tail(v, 1))
r2 <- function(x) sub("^(-?)0", "\\1", sprintf("%.2f", x))
# marco teórico escrito a mano, compartido por las tareas de un mismo constructo (fichas/marcos/<id>.md)
MARCO_DE <- c(setNames(rep("decodificacion", 9), c("LEC_PAL_1sil", "LEC_PAL_2sil", "LEC_PAL_3sil", "LEC_PAL_4sil", "LEC_PSEUDO_2sil", "LEC_PSEUDO_3sil",
                                                     "LEC_PSEUDO_4sil", "LEC_SILABAS_SIMPLE", "LEC_SILABAS_COMPLEJA")),
              LEC_VEL_TEXTO = "texto", LEC_LECT_COMPRENSIVA = "texto", LEC_DECISION_ORTOGRAFICA = "ortografico",
              LECTURA_DECODIFIC_VOCABULARIO = "vocabulario", L_ORAL_SEM_VOCABULARIO_DEFINICIONES = "vocabulario",
              LEC_LETRAS = "letras", LECTURA_RF_ESCRIBIR_LETRA_INICIAL = "letras",
              setNames(rep("conciencia_fonologica", 11), c("CF_CONTAR_SILABAS", "CF_IDENTIFICACION_FONEMA_INICIAL", "CF_IDENTIFICACION_FONEMA_FINAL",
                "CF_SEGMENTACION_FONEMICA", "CF_SUPRESION_SILABA_INICIAL", "CF_SUPRESION_SILABA_FINAL", "CF_SUPRESION_SILABAS_TP",
                "CF_SUPRESION_SILABA_JA_TODAS_POSIC", "CF_SUPRESION_FONEMA_INICIAL", "CF_SUPRESION_FONEMA_FINAL", "CF_SUPRESION_FONEMAS_TP")),
              setNames(rep("numerico", 4), c("MATE_CONTAR_H_DELANTE_2A_DECENA", "MATE_CONTAR_H_ATRAS_1O_DECENA", "MATE_CONTAR_H_ATRAS_2A_DECENA", "MATE_ET_VERB_ARABIGOS")),
              # 28/10/2026: tareas de clase B y C
              setNames(rep("conciencia_fonologica", 4), c("CF_EMPAREJA_SILABA_FINAL", "CF_EMPAREJA_SILABA_INICIAL", "CF_SUPRESION_SILABA_INICIAL_Y_FINAL", "CF_SINTESIS_FONEMICA")),
              LEC_PSEUDO_1sil = "decodificacion", LEC_SILABAS_MEDIA = "decodificacion",
              setNames(rep("ran_objetos", 7), c("RAN_OBJETOS_SILABA", "RAN_OBJETOS_FONEMA", "RAN_OBJETOS_REPETIDOS_CORTOS", "RAN_OBJETOS_REPETIDOS_LARGOS",
                "RAN_OBJETOS_VARIADOS_CORTOS", "RAN_OBJETOS_VARIADOS_LARGOS", "RAN_OBJETOS_CONTROL")),
              setNames(rep("memoria_verbal", 4), c("HFON_MEMVERB_MEMORIA_VERBAL", "HFON_MEMVERB_MEMORIA_VERBAL_1_4_CV", "HFON_MEMVERB_MEMORIA_VERBAL_CVC_1_5",
                "HFON_MEMVERB_MEMORIA_VERBAL_CORTO_PLAZO_COMPLETA")),
              setNames(rep("decision_lexica", 9), c(paste0("LEC_DECLEX_PAL_", 1:4, "sil"), paste0("LEC_DECLEX_PSEUDO_", 1:4, "sil"), "LEC_HOMOGRAFOS")),
              setNames(rep("visoatencion", 12), c(paste0("HVIS_CAP_VAten_LETRAS_", 1:4), "HVIS_CAP_VAten_NUMEROS_5", "HVIS_CAP_VAten_NUMEROS_LETRAS_2_3",
                paste0("HVIS_CAP_VAten_SIMBOLOS_", 1:4), "HVIS_OR_ESP_BUSQUEDA_SERIAL", "F_EJEC_ATENCIÓN_ATENCION_SOSTENIDA")),
              setNames(rep("percepcion_habla", 7), c("L_ORAL_FON_PARES_MINIMOS", "L_ORAL_PERCEP_PARES_MINIMOS", "L_ORAL_FON_PC_DISCRIMINA", "L_ORAL_FON_PC_DISCRIMINA_II",
                "L_ORAL_FON_PC_IDENTIFICA", "L_ORAL_FON_PC_IDENTIFICA_II", "L_ORAL_FON_FLUIDEZ_FONOLOGICA")),
              L_ORAL_PROSODIA_ACENTO_DE_PALABRAS = "prosodia", L_ORAL_PROSODIA_ACENTO_PSEUDOP = "prosodia",
              setNames(rep("morfosintaxis", 7), c("L_ORAL_MF_STX_MORFOLOGIA_GENERO_PAL", "L_ORAL_MF_STX_MORFOLOGIA_GENERO_PSEUDOPAL", "L_ORAL_MF_STX_MORFOLOGIA_NUMERO_PAL",
                "L_ORAL_MF_STX_MORFOLOGIA_NUMERO_PSEUDOPAL", "L_ORAL_MF_STX_MORFOLOGIA_TIEMPO_PAL", "L_ORAL_MF_STX_ORDENAR_FRASES", "L_ORAL_MF_STX_RECEPCION_GRAMATICAL")),
              L_ORAL_SEM_COMPRENSION_NCP = "comprension_oral", L_ORAL_SEM_VOCABULARIO_OPCIONES = "comprension_oral",
              setNames(rep("aritmetica", 6), c("MATE_ARITMETIC_SUMA_1_DIGITO", "MATE_ARITMETIC_RESTA_1_DIGITO", "MATE_ARITMETIC_SUMA_2_DIGITOS", "MATE_ARITMETIC_RESTA_2_DIGITOS",
                "MATE_ARITMETIC_SUMA_Y_RESTA_2_DIGITOS", "MATE_ARITM_SUMA_RESTA_2_DIGITOS")),
              MATE_SEN_NUM_MAGNITUDES_NO_SIMB = "magnitudes", MATE_SEN_NUM_MAGNITUDES_SIMBOLICAS = "magnitudes",
              MATE_ARIT_CONTEO_1_10 = "conteo", MATE_CONTAR_H_DELANTE_1O_DECENA = "conteo")
# criterios externos (capítulos «Validez frente a un criterio externo» y «Cognición numérica»)
criterio_ext <- function(ficha, TAREA, col = "AUC") {
  f <- file.path(raiz_libro(), "datos", "agregados", ficha, "2a_Validez_tarea_momento.csv"); if (!file.exists(f)) return(data.frame())
  V <- leer(ficha, "2a_Validez_tarea_momento"); if ("tipo" %in% names(V)) V <- V[V$tipo == "predictiva", ]
  V <- V[V$tarea_canonica == TAREA, ]; if (nrow(V)) V$auc <- V[[col]]; V }
rango <- function(v, f = r2) { v <- v[is.finite(v)]; if (!length(v)) return("—"); if (length(v) == 1 || diff(range(v)) < .005) f(v[1]) else paste0(f(min(v)), "–", f(max(v))) }

txt0 <- function(x) if (is.null(x) || !length(x) || is.na(x) || !nzchar(x)) "—" else x
# 30/12/2026: tareas cuya puntuación de la plataforma no son respuestas correctas: sin fiabilidad ni validez en el texto para publicar
no_valida <- function(TAREA) { f <- file.path(raiz_libro(), "datos", "auditoria", "auditoria_plataforma.csv"); if (!file.exists(f)) return(FALSE)
  A <- utils::read.csv(f, encoding = "UTF-8", stringsAsFactors = FALSE); any(A$tarea_canonica == TAREA & A$tipo == "puntuacion_no_valida") }
ficha_auto <- function(TAREA) {
  rl <- raiz_libro(); dir <- file.path(rl, "datos", "agregados", paste0("AUTO_", TAREA))
  C <- utils::read.csv(file.path(rl, "datos", "agregados", "CATALOGO", "Catalogo.csv"), encoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE)
  ct <- C[C$tarea_canonica == TAREA, ]
  # 23/12/2026: las celdas con menos de 10 niños no se publican (salvo los recuentos de las hojas 0_)
  lee <- function(h) {
    if (!file.exists(file.path(dir, paste0(h, ".csv")))) return(data.frame())
    t <- leer(paste0("AUTO_", TAREA), h)
    k <- intersect(c("N", "n"), names(t))[1]
    if (!is.na(k) && !grepl("^0_", h) && nrow(t)) { v <- suppressWarnings(as.numeric(t[[k]])); t <- t[is.na(v) | v >= 10, , drop = FALSE]; rownames(t) <- NULL }
    t
  }
  FI <- lee("0_Ficha"); MU <- lee("1_Muestra"); DS <- lee("2_Descriptivos_SIN"); ES <- lee("3_Fiabilidad_estabilidad"); VC <- lee("4a_Validez_concurrente")
  VE <- lee("4b_Validez_frente_etiqueta"); BC <- lee("4c_Baja_comprension_posterior"); BA <- lee("5_Baremo_SIN"); EF <- lee("6_Efectos_variables"); EQ <- lee("5b_Equivalencia_formas")
  # v3 de ficha_generica (03/11/2026): descriptivos y baremo por forma (código). Si hay más de una forma, se muestran por separado.
  for (nm in c("MU", "DS", "BA")) { d <- get(nm); if ("forma" %in% names(d)) { d$forma <- as.character(d$forma); assign(nm, d) } }   # códigos: sin separador de miles
  if (nrow(EQ)) { EQ$forma_1 <- as.character(EQ$forma_1); EQ$forma_2 <- as.character(EQ$forma_2) }
  ff <- "forma" %in% names(DS) && length(unique(DS$forma)) > 1
  etq <- function(D) if (ff && "forma" %in% names(D)) paste0(D$mom, " (forma ", D$forma, ")") else D$mom
  fam <- ct$familia; circ <- isTRUE(as.logical(FI$circular_con_etiqueta))
  out <- function(...) cat(..., "\n\n", sep = "")

  out('::: {.callout-note appearance="minimal"}\n**Ficha automática** (', FAM_NOM[[fam]], '; clase de calidad ', ct$clase, '). Generada el ', format(Sys.Date(), "%d/%m/%Y"),
      ' con `scripts/R/ficha_generica_v3.R --tarea ', TAREA, '`. Las cifras salen de los datos; ', if (!is.na(MARCO_DE[TAREA]) && file.exists(file.path(rl, "fichas", "marcos", paste0(MARCO_DE[[TAREA]], ".md")))) "el marco teórico es común a las tareas del mismo constructo. **Falta la interpretación y la revisión del equipo.**" else "**falta el marco teórico, la interpretación y la revisión del equipo**.", '\n:::')
  if (ct$clase %in% c("B", "C")) out('::: {.callout-warning appearance="simple"}\n**Clase ', ct$clase, '.** ',
      if (ct$clase == "B") "Tiene datos suficientes para describirla, pero le falta alguna garantía de la clase A (estabilidad entre momentos, fiabilidad ítem a ítem o validez). Úsese con cautela y no para decisiones individuales."
      else "Se aplicó a pocos niños, en pocos momentos o con versiones distintas. La ficha documenta la tarea y sus primeros datos; las cifras son descriptivas y no sirven todavía como baremo.",
      ' [Qué significa cada clase](../../limites.qmd#sec-clases).\n:::')
  au <- auditoria_tarea(TAREA, "es"); if (nzchar(au)) out(au)
  # ---- en una frase ----
  est <- if (nrow(ES)) median(ES$rho) else NA
  auc_txt <- if (nrow(VE)) paste0("AUC ", rango(VE$AUC), if (circ) " frente a la dificultad persistente (circular: la etiqueta usa esta tarea)" else " frente a la dificultad lectora persistente") else NULL
  ed <- as.numeric(strsplit(as.character(ct$edades), ", ")[[1]]); ed_txt <- if (length(ed) > 1) paste0("de ", min(ed), " a ", max(ed), " años") else paste0("a los ", ed, " años")
  out("**En una frase.** Mide ", ct$constructo, " ", ed_txt, " (", num_es(sum(MU$N), 0), " aplicaciones en ", length(unique(MU$cohorte)), " cohortes", if (ff) paste0("; ", length(unique(DS$forma)), " formas") else "", "). ",
      if (is.finite(est)) paste0("Estabilidad entre momentos ρ = ", r2(est), ". ") else "", if (!is.null(auc_txt)) paste0(auc_txt, ".") else "")
  # ---- descripción ----
  out("## Descripción")
  PL <- plataforma_actividades(); PL <- if (nrow(PL)) PL[PL$tarea_canonica == TAREA, ] else PL
  items_txt <- if (nrow(PL)) paste0(paste0(ifelse(is.na(PL$n_items) | PL$n_items == "", "—", PL$n_items), " (", PL$codigo, ")", collapse = "; "), " según la plataforma") else ifelse(is.na(ct$n_items), "—", ct$n_items)
  cods0 <- strsplit(as.character(ct$codigos), " ")[[1]]
  pant <- if (any(file.exists(file.path(rl, "figuras", "plataforma", paste0(cods0, ".jpg"))))) "" else if (!is.na(ct$formato) && ct$formato %in% names(PANT)) sprintf('\n\n![Ejemplo del formato de pantalla (captura de 2018; no es necesariamente un ítem de esta tarea).](../../figuras/pantallas/%s){width=45%%}', PANT[[ct$formato]]) else ""
  out("| | |\n|---|---|\n| Códigos | ", ct$codigos, " |\n| Batería | ", ifelse(is.na(ct$bateria) | ct$bateria == "", "—", ct$bateria), " |\n| Formato | ", ifelse(is.na(ct$formato), "—", ct$formato),
      " |\n| Ítems | ", items_txt, " |\n| Familia de ficha | ", FAM_NOM[[fam]], " |\n| Puntuación | ", FI$puntuacion, " |\n| Límite de tiempo | ", txt0(ct$limite), " |\n| Respuesta al azar | ", txt0(ct$azar), " |\n| Procedimiento (leído de la plataforma) | ", ifelse(is.na(ct$descripcion), "—", ct$descripcion), " |", pant)
  # ---- configuración en la plataforma ----
  cods <- strsplit(as.character(ct$codigos), " ")[[1]]
  tiene_pl <- nrow(plataforma_actividades()) && any(plataforma_actividades()$tarea_canonica == TAREA)
  tiene_cap <- any(file.exists(file.path(rl, "figuras", "plataforma", paste0(cods, ".jpg"))))
  if (tiene_pl || tiene_cap) { out("## Cómo está programada en la plataforma"); if (tiene_pl) plataforma_tabla(tarea = TAREA); plataforma_capturas(cods, pre = "../../") }
  # ---- marco teórico ----
  fm <- if (!is.na(MARCO_DE[TAREA])) file.path(rl, "fichas", "marcos", paste0(MARCO_DE[[TAREA]], ".md")) else ""
  if (nzchar(fm) && file.exists(fm)) { out("## Marco teórico"); out(paste(readLines(fm, encoding = "UTF-8", warn = FALSE), collapse = "\n")) }
  # ---- muestra y descriptivos ----
  out("## Muestra y descriptivos")
  if (ff && "forma" %in% names(MU)) print(tabla(MU[, c("mom", "forma", "cohorte", "sesion", "curso_escolar", "N", "SIN", "CON", "colegios")], c("Momento", "Forma", "Cohorte", "Sesión", "Curso escolar", "N", "Sin Preleo", "Con Preleo", "Colegios"), digitos = 0)) else
  print(tabla(MU[, c("mom", "cohorte", "sesion", "curso_escolar", "N", "SIN", "CON", "colegios")], c("Momento", "Cohorte", "Sesión", "Curso escolar", "N", "Sin Preleo", "Con Preleo", "Colegios"), digitos = 0))
  cat("\n\n")
  if (nrow(DS)) { cs <- c(if (ff) "forma", "mom", "N", "cohortes", "M", "DT", "Md", "asimetria", "pct_suelo", "pct_techo")
                  print(tabla(DS[, cs], c(if (ff) "Forma", "Momento", "N", "Cohortes", "Media", "DT", "Mediana", "Asimetría", "% suelo", "% techo"), digitos = 2)); cat("\n\n") }
  avisos <- character()
  if (nrow(DS) && "minimo" %in% names(DS)) {
    pos <- if (fam %in% c("A", "F", "G") && !is.na(ct$n_items)) paste0("0–", ct$n_items) else NULL
    uni <- c(A = "aciertos", B = "segundos", C = "ítems correctos por minuto", D = "aciertos − errores/3", E = "aciertos", F = "aciertos", G = "aciertos")[[fam]]
    out("**Rango de puntuaciones** (grupo SIN, en ", uni, "). El rango habitual va del P1 al P99 (el 98 % de los niños). El mínimo–máximo es el observado tras la limpieza",
        if (!is.null(pos)) paste0("; el rango posible es ", pos, " aciertos") else "", ".")
    print(tabla_rango(DS, grupo = if (ff) "forma" else NULL, posible = if (!is.null(pos)) rep(pos, sum(is.finite(DS$minimo))) else NULL)); cat("\n\n")
    if (any(extremo(DS) %in% TRUE)) avisos <- c(avisos, sprintf("Valor extremo en %s: el máximo o el mínimo se aleja más de 2 DT del P99 o del P1. Revisar en los brutos (posible error de tiempo o de registro).",
                                                    paste(etq(DS)[extremo(DS) %in% TRUE], collapse = ", ")))
  }
  if (nrow(DS) && any(DS$pct_techo > 15, na.rm = TRUE)) avisos <- c(avisos, sprintf("Efecto techo en %s (más del 15 %% de los niños con la puntuación máxima).", paste(etq(DS)[DS$pct_techo > 15 & !is.na(DS$pct_techo)], collapse = ", ")))
  if (nrow(DS) && any(DS$pct_suelo > 15, na.rm = TRUE)) avisos <- c(avisos, sprintf("Efecto suelo en %s (más del 15 %% con cero aciertos).", paste(etq(DS)[DS$pct_suelo > 15 & !is.na(DS$pct_suelo)], collapse = ", ")))
  # Efecto suelo en el baremo (03/11/2026, M3): si el P10 coincide con la peor puntuación observada, al menos el 10 % de los niños
  # empata en el mínimo y el P10 no existe. Vale para todas las familias salvo la B (tiempos: menor es mejor).
  suelo10 <- suelo25 <- character()
  if (nrow(BA) && nrow(DS) && "minimo" %in% names(DS) && fam != "B") {
    k <- if (ff && "forma" %in% names(BA)) c("mom", "forma") else "mom"
    mm <- merge(BA[, c(k, "P10", "P25")], DS[, c(k, "minimo")], by = k)
    suelo10 <- etq(mm)[is.finite(mm$P10) & is.finite(mm$minimo) & mm$P10 <= mm$minimo]
    suelo25 <- etq(mm)[is.finite(mm$P25) & is.finite(mm$minimo) & mm$P25 <= mm$minimo]
    if (length(suelo10)) avisos <- c(avisos, sprintf("Efecto suelo en el baremo en %s: al menos el 10 %% de los niños tiene la peor puntuación posible, así que el P10 no existe. En esos momentos no deben asignarse los niveles «severa» ni «muy severa» con esta tarea (estudio M3).", y_es(suelo10)))
  }
  if (ff) { nd <- if (nrow(EQ)) sum(EQ$veredicto == "escalas distintas") else NA
    avisos <- c(avisos, if (is.na(nd)) "La tarea tiene varias formas que no coinciden en ningún momento: no se puede comprobar si son equivalentes; el baremo va por forma." else
      sprintf("La tarea tiene %d formas; en %d de %d comparaciones tienen escalas distintas. El baremo va por forma (ver «Formas»).", length(unique(DS$forma)), nd, nrow(EQ)))
  } else if (length(unique(unlist(strsplit(ct$codigos, " ")))) > 1) avisos <- c(avisos, "La tarea tiene varios códigos (versiones o formas): comprobar que los momentos son comparables antes de unir baremos.")
  # ---- fiabilidad ----
  out("## Fiabilidad")
  if (nrow(ES)) {
    out("Estabilidad entre momentos en los mismos niños: ρ de ", rango(ES$rho), " (mediana ", r2(median(ES$rho)), ", ", nrow(ES), " pares de momentos). ",
        if (!is.na(ct$alfa_2021)) paste0("Consistencia interna en los análisis de 2021: α = ", r2(ct$alfa_2021), ". ") else "Falta la consistencia interna con las respuestas ítem a ítem. ",
        if (fam %in% c("B", "C", "D")) "Al ser una tarea con tiempo, la estabilidad es la estimación de fiabilidad preferible." else "")
    print(tabla(ES[, c("cohorte", "desde", "hasta", "n", "r", "rho")], c("Cohorte", "Desde", "Hasta", "n", "r", "ρ"), digitos = 2)); cat("\n\n")
  } else out("No hay dos momentos con los mismos niños (al menos 80). ", if (!is.na(ct$alfa_2021)) paste0("α (2021) = ", r2(ct$alfa_2021), ".") else "")
  # ---- validez ----
  out("## Validez")
  propio <- if (startsWith(TAREA, "RAN_")) "Denominación rápida (RAN)" else if (startsWith(TAREA, "CF_")) "Conciencia fonológica" else if (TAREA == "LEC_LETRAS") "Conocimiento de letras" else
    if (grepl("^LEC_(PAL|PSEUDO|SILABAS|VEL|TECLE|LECT)", TAREA)) "Lectura de palabras y texto" else if (startsWith(TAREA, "HFON_MEMVERB")) "Memoria verbal" else ""
  if (nrow(VC)) {
    pr <- VC[VC$dominio == propio, ]; ot <- VC[VC$dominio != propio, ]; ot <- ot[!duplicated(ot$mom), ]; ot <- ot[order(as.numeric(ot$mom)), ]
    out("**Concurrente.** ", if (nrow(pr)) paste0("Con otras tareas de su mismo dominio (", propio, "), r = ", rango(pr$r), ". ") else "",
        if (nrow(ot)) paste0("Fuera de su dominio, la relación más alta es con: ", paste(sprintf("%s (%s, r = %s)", ot$dominio, ot$mom, r2(ot$r)), collapse = "; "), ".") else "") }
  if (nrow(VE) || nrow(BC)) {
    out("**Frente a la dificultad lectora y la comprensión.** ", if (nrow(VE)) paste0("Frente a la dificultad persistente, AUC ", rango(VE$AUC), if (circ) " (circular: solo acuerdo)" else "", ". ") else "",
        if (nrow(BC)) paste0("Frente a la baja comprensión uno o dos cursos después (criterio no circular), AUC ", rango(BC$AUC), ".") else "")
    f2 <- file.path(rl, "figuras", paste0("Ficha_auto_", TAREA, "_F2_validez_base10.png")); if (file.exists(f2)) out("![Validez: AUC con intervalo de confianza del 95 %.](../../figuras/Ficha_auto_", TAREA, "_F2_validez_base10.png){width=85%}") }
  WC <- criterio_ext("WOODCOCK", TAREA); MC <- if (startsWith(TAREA, "MATE_")) criterio_ext("MATE_CRITERIO", TAREA, "AUC_mate") else data.frame()
  if (nrow(WC) || nrow(MC)) {
    out("**Frente a un criterio externo, años después.** ",
        if (nrow(WC)) paste0("Frente a la baja fluidez lectora de Woodcock-Muñoz en 2021/22 ([capítulo](../../criterio-woodcock.qmd)), AUC ", rango(WC$auc),
                             " (", nrow(WC), if (nrow(WC) == 1) " momento" else " momentos", "; ", num_es(min(WC$n), 0), "–", num_es(max(WC$n), 0), " niños). ") else "",
        if (nrow(MC)) paste0("Frente a la baja aritmética de 10–11 años ([criterio provisional](../../cognicion-numerica.qmd#sec-mate-criterio)), AUC ", rango(MC$auc), ".") else "") }
  # ---- baremo ----
  out("## Baremo provisional")
  if (nrow(BA)) {
    cb <- c(if (ff && "forma" %in% names(BA)) "forma", "mom", "N", "cohortes", "P5", "P10", "P16", "P25", "P50", "P75", "P90")
    print(tabla(BA[, cb], c(if (ff && "forma" %in% names(BA)) "Forma", "Momento", "N", "Cohortes", "P5", "P10", "P16", "P25", "P50", "P75", "P90"), digitos = 1)); cat("\n\n")
    if (ff) out("Cada forma (código de la plataforma) tiene su propio baremo, porque las formas no tienen por qué medir en la misma escala.")
    if (fam == "B") out("En la denominación rápida, menos tiempo es mejor: el P10 es el tiempo del 10 % más lento.")
    if (length(suelo10)) out("**Efecto suelo.** En ", y_es(suelo10), " el P10 coincide con la peor puntuación posible",
                             if (length(suelo25)) paste0(" (en ", y_es(suelo25), ", también el P25)") else "",
                             ": muchos niños empatan en el mínimo y el baremo no distingue entre ellos. En esos momentos esta tarea no sirve para graduar la dificultad.")
    out("Es un baremo por momento (curso × trimestre). Para fechas entre evaluaciones y momentos sin muestra normativa, el estudio M3 propone un baremo continuo sobre los **meses de enseñanza**, no sobre la edad, con la edad relativa dentro del curso como ajuste.")
    f1 <- file.path(rl, "figuras", paste0("Ficha_auto_", TAREA, "_F1_baremo_base10.png")); if (file.exists(f1)) out("![Baremo provisional (centros sin Preleo).](../../figuras/Ficha_auto_", TAREA, "_F1_baremo_base10.png){width=85%}")
  } else out("No hay momentos con al menos 100 niños de referencia.")
  if (ff && nrow(EQ)) {
    out("### Formas: ¿se pueden unir?")
    out("Se comparan las formas que se aplicaron en un mismo momento. Se consideran **equivalentes** si la diferencia de medias es menor de 0,20 DT y la razón de DT está entre 0,80 y 1,25. Si las hicieron los mismos niños, se calcula además la **igualación lineal**, que pasa la segunda forma a la escala de la primera, y la correlación entre formas (fiabilidad de formas paralelas). Si son grupos distintos, la diferencia mezcla forma y cohorte.")
    EQ$igualacion <- ifelse(is.finite(EQ$pendiente), sprintf("%s = %s × %s %s %s", EQ$forma_1, num_es(EQ$pendiente, 2), EQ$forma_2, ifelse(EQ$intercepto < 0, "−", "+"), num_es(abs(EQ$intercepto), 1)), "—")
    EQ$r <- ifelse(is.finite(EQ$r_entre_formas), r2(EQ$r_entre_formas), "—")
    EQ$grupos <- ifelse(EQ$mismos_ninos >= 100, "mismos niños", "grupos distintos")
    print(tabla(EQ[, c("mom", "forma_1", "forma_2", "grupos", "d_2_menos_1", "razon_DT", "veredicto", "r", "igualacion")],
                c("Momento", "Forma 1", "Forma 2", "Comparación", "d (2 − 1)", "Razón de DT", "Veredicto", "r entre formas", "Igualación"), digitos = 2)); cat("\n\n")
  }
  # ---- propiedades de los ítems (08/11/2026; decisión de PJ López: edad de adquisición y vecinas en las listas de lectura) ----
  PI <- lee("7_Propiedades_items")
  if (nrow(PI)) {
    out("## Propiedades de los ítems")
    out("Además de su longitud, cada palabra de la lista se describe por su **edad de adquisición** (a qué edad se aprende oralmente; normas de Alonso et al., 2015) y por sus **vecinas ortográficas** (palabras que se escriben casi igual; EsPal). Una palabra que se aprende pronto o que tiene muchas vecinas se lee más deprisa de lo que le toca por su longitud (ver [Qué hace difícil una lista de palabras](../../avances.qmd#sec-listas)). Para proteger la prueba, aquí solo se dan resúmenes de la lista, no las palabras.")
    PI$aoa_rango <- paste0(num_es(PI$aoa_min, 1), "–", num_es(PI$aoa_max, 1))
    PI$cob <- paste(PI$items_con_aoa, "de", PI$items)
    PI$forma <- as.character(PI$forma)
    print(tabla(PI[, c("forma", "letras_media", "cob", "aoa_media", "aoa_rango", "pct_aoa_hasta_4", "vecinas_media", "pct_sin_vecinas")],
                c("Forma", "Letras (media)", "Ítems con norma", "Edad de adquisición (media, años)", "Rango", "% aprendidas hasta los 4 años", "Vecinas (media)", "% sin vecinas"), digitos = 1)); cat("\n\n")
    out("Las otras formas de la tarea se describirán cuando estén verificados sus ítems.")
  }
  # ---- efectos ----
  if (nrow(EF)) { out("## Variables que la afectan")
    print(tabla(EF[, c("variable", "mom", "n", "efecto", "p")], c("Variable", "Momento", "n", "Efecto", "p"), digitos = 3)); cat("\n\n") }
  # ---- publicaciones ----
  out("## Para publicaciones")
  extra_es <- paste0(if (nrow(ES)) paste0(" La estabilidad entre momentos fue ρ = ", rango(ES$rho), ".") else "", if (nrow(BC)) paste0(" Frente a la baja comprensión posterior, AUC = ", rango(BC$AUC), ".") else "")
  extra_en <- paste0(if (nrow(ES)) paste0(" Stability across time points was ρ = ", rango(ES$rho), ".") else "", if (nrow(BC)) paste0(" Against later poor reading comprehension, AUC = ", rango(BC$AUC), ".") else "")
  if (no_valida(TAREA)) extra_es <- extra_en <- ""
  out("**Español.** ", ct$texto_es, extra_es)
  out("**English.** ", ct$texto_en, extra_en)
  # ---- pendientes ----
  out("## Pendientes e incidencias")
  if (!is.na(ct$aviso) && ct$aviso != "") avisos <- c(avisos, ct$aviso)
  if (txt0(ct$aviso_es) != "—") avisos <- c(ct$aviso_es, avisos)
  if ("nota_puntuacion" %in% names(ct) && !is.na(ct$nota_puntuacion) && ct$nota_puntuacion != "") avisos <- c(avisos, ct$nota_puntuacion)
  if ("correccion" %in% names(ct) && !is.na(ct$correccion) && ct$correccion != "") avisos <- c(avisos, paste0("**Corrección del diccionario.** ", ct$correccion))
  if (circ) avisos <- c(avisos, "La etiqueta de dificultad persistente usa esta tarea: la validez frente a ella es circular.")
  avisos <- c(avisos, "Escribir el marco teórico y la interpretación; revisar con el equipo.")
  cat(paste0("- ", avisos, collapse = "\n"), "\n\n")
  out("<details><summary>Tablas completas <code>datos/agregados/AUTO_", TAREA, "/</code></summary>")
  tablas_completas(paste0("AUTO_", TAREA)); cat("\n\n</details>\n")
}
