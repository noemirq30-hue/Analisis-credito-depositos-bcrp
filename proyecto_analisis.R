# =====================================================================
#  EVALUACIÓN FINAL - MÓDULO IV R STUDIO
#  Tema: Concentración e intermediación financiera regional en el Perú
#        (crédito directo y depósitos por departamento, BCRP 2015-2026)
#  Integrantes: 1) ____________  2) ____________  3) ____________
#  Fuente: BCRPData - series mensuales por departamento (millones S/)
# ---------------------------------------------------------------------
#  Cómo ejecutar:
#   1. Abrir PROYECTO_ANALISIS_ECONOMICO.Rproj (fija la carpeta de trabajo).
#   2. Abrir este script y ejecutar todo con Ctrl + Shift + Enter.
#   3. Ver el índice de secciones con Ctrl + Shift + O.
#  Pregunta guía: ¿el crédito está concentrado en Lima y qué regiones
#  prestan menos de lo que ahorran localmente?
# =====================================================================


# 0. Entorno y librerías ----------------------------------------------
# Pseudocódigo: limpiar memoria -> instalar lo que falte -> cargar paquetes

rm(list = ls())          # borra todos los objetos (buena práctica, como en clase)

options(scipen = 999)    # evita la notación científica (1e+05)
set.seed(123)            # el jitter del boxplot sale igual en cada corrida

paquetes <- c("tidyverse", "lubridate", "janitor", "scales", "skimr",
              "moments", "ggrepel", "stringi", "sf", "geodata", "writexl")
faltantes <- paquetes[!(paquetes %in% rownames(installed.packages()))]
if (length(faltantes) > 0) install.packages(faltantes)

library(tidyverse)   # dplyr, tidyr, readr, ggplot2, stringr, forcats
library(lubridate)   # fechas: make_date(), month(), year()
library(janitor)     # get_dupes(): detectar duplicados
library(scales)      # formatos: comas y porcentajes
library(skimr)       # resumen rápido de variables
library(ggrepel)     # etiquetas que no se superponen
library(sf)          # objetos espaciales para el mapa
# moments, stringi y geodata se usan con paquete::funcion() sin cargarlos:
# geodata carga 'terra', que tapa funciones de dplyr/tidyr si se carga entero.


# 1. Carpeta de trabajo y carpetas de salida ---------------------------

if (!file.exists("data/raw/bcrp_credito_departamentos.csv") ||
    !file.exists("data/raw/bcrp_depositos_departamentos.csv")) {
  stop("No encuentro los CSV en data/raw/. Abrir el proyecto con el archivo .Rproj ",
       "o usar Session -> Set Working Directory -> To Source File Location.")
}

dir.create("data/processed",   recursive = TRUE, showWarnings = FALSE)
dir.create("data/raw/mapas",   recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/graficos", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tablas",   recursive = TRUE, showWarnings = FALSE)


# 2. Importar datos del BCRP ------------------------------------------
# Formato del archivo descargado de BCRPData:
#   fila 1    = códigos de serie (se salta con skip = 1)
#   fila 2    = nombres: "... por departamentos - fin de periodo (millones S/) - Huánuco (moneda nacional)"
#   columna 1 = periodo en texto: "Ene15", "Feb15", ...
#   "n.d."    = dato no disponible (se lee como NA)

leer_bcrp <- function(ruta) {
  read_csv(ruta,
           skip = 1,
           na = c("", "NA", "n.d."),
           locale = locale(encoding = "Latin1"),
           show_col_types = FALSE) %>%
    rename(periodo_bcrp = 1)
}

raw_credito   <- leer_bcrp("data/raw/bcrp_credito_departamentos.csv")
raw_depositos <- leer_bcrp("data/raw/bcrp_depositos_departamentos.csv")

# Exploración inicial (como en clase): dimensiones y primeras columnas
dim(raw_credito)       # filas = meses; columnas = periodo + series (departamento x moneda)
dim(raw_depositos)
glimpse(raw_credito[, 1:4])


# 3. Limpieza: de formato ancho a panel departamento-mes ---------------
# Pseudocódigo: columnas -> filas (pivot_longer) -> sacar departamento y moneda
# del nombre de la serie -> "Ene15" a fecha -> una columna por moneda (pivot_wider)

meses_es <- c(Ene = 1, Feb = 2, Mar = 3, Abr = 4, May = 5, Jun = 6,
              Jul = 7, Ago = 8, Sep = 9, Set = 9, Oct = 10, Nov = 11, Dic = 12)

# Expresión regular: toma el último "- Departamento (moneda)" del nombre
patron_serie <- "-\\s*([^-]+?)\\s*\\(([^)]+)\\)\\s*$"

limpiar_bcrp <- function(df, prefijo) {
  df %>%
    pivot_longer(-periodo_bcrp, names_to = "serie", values_to = "valor",
                 values_transform = list(valor = as.character)) %>%
    mutate(
      departamento = str_trim(str_match(serie, patron_serie)[, 2]),
      moneda_txt   = str_to_lower(str_trim(str_match(serie, patron_serie)[, 3])),
      moneda = case_when(
        moneda_txt == "moneda nacional"   ~ "mn",
        moneda_txt == "moneda extranjera" ~ "me",
        moneda_txt == "total"             ~ "total",
        TRUE                              ~ NA_character_
      ),
      mes   = unname(meses_es[str_sub(periodo_bcrp, 1, 3)]),
      anio  = 2000L + as.integer(str_sub(periodo_bcrp, 4, 5)),
      fecha = make_date(anio, mes, 1),
      valor = parse_number(valor)
    ) %>%
    select(periodo_bcrp, fecha, anio, mes, departamento, moneda, valor) %>%
    pivot_wider(names_from = moneda, values_from = valor,
                names_prefix = paste0(prefijo, "_"))
}

credito_tidy   <- limpiar_bcrp(raw_credito, "credito")
depositos_tidy <- limpiar_bcrp(raw_depositos, "depositos")

# Controles: si algo falla aquí, el mensaje dice qué revisar
if (any(is.na(credito_tidy$fecha)) || any(is.na(depositos_tidy$fecha))) {
  stop("Hay periodos que no se convirtieron a fecha: revisar la columna 1 del CSV.")
}
if (any(is.na(credito_tidy$departamento)) || any(is.na(depositos_tidy$departamento))) {
  stop("Hay series cuyo nombre no termina en '- Departamento (moneda)'.")
}
stopifnot(all(c("credito_mn", "credito_me", "credito_total") %in% names(credito_tidy)),
          all(c("depositos_mn", "depositos_me", "depositos_total") %in% names(depositos_tidy)))

panel_completo <- inner_join(
  credito_tidy,
  depositos_tidy,
  by = c("periodo_bcrp", "fecha", "anio", "mes", "departamento")
)


# 4. Valores faltantes y duplicados -----------------------------------

# Meses con algún "n.d." (suelen ser los últimos meses que el BCRP aún no publica)
panel_completo %>%
  group_by(fecha, periodo_bcrp) %>%
  summarise(na_credito   = sum(is.na(credito_total)),
            na_depositos = sum(is.na(depositos_total)),
            .groups = "drop") %>%
  filter(na_credito > 0 | na_depositos > 0)

# Se quedan solo las filas con las 6 variables completas
panel_limpio <- panel_completo %>%
  filter(if_all(c(credito_mn, credito_me, credito_total,
                  depositos_mn, depositos_me, depositos_total), ~ !is.na(.x)))

nrow(get_dupes(panel_limpio, fecha, departamento))   # debe ser 0
count(panel_limpio, departamento)                    # meses por departamento (iguales = panel balanceado)


# 5. Indicadores y macrorregiones --------------------------------------
# Pseudocódigo: separar el Total nacional -> asignar macrorregión ->
# calcular ratio crédito/depósitos, dolarización, participación y variación anual

# Clave sin tildes y en mayúsculas para unir tablas sin errores de tildes
# o codificación (mismo truco de la clase: toupper + quitar tildes)
normalizar <- function(x) toupper(stringi::stri_trans_general(str_trim(x), "Latin-ASCII"))

panel_limpio <- panel_limpio %>% mutate(clave = normalizar(departamento))

# Agrupación propia del equipo (justificarla en la exposición)
tabla_macrorregiones <- tribble(
  ~clave,          ~macrorregion,
  "LIMA",          "Lima y Callao",
  "CALLAO",        "Lima y Callao",
  "TUMBES",        "Norte",
  "PIURA",         "Norte",
  "LAMBAYEQUE",    "Norte",
  "LA LIBERTAD",   "Norte",
  "CAJAMARCA",     "Norte",
  "ANCASH",        "Norte",
  "HUANUCO",       "Centro",
  "PASCO",         "Centro",
  "JUNIN",         "Centro",
  "HUANCAVELICA",  "Centro",
  "ICA",           "Centro",
  "AYACUCHO",      "Centro",
  "AREQUIPA",      "Sur",
  "MOQUEGUA",      "Sur",
  "TACNA",         "Sur",
  "PUNO",          "Sur",
  "CUSCO",         "Sur",
  "APURIMAC",      "Sur",
  "AMAZONAS",      "Oriente",
  "SAN MARTIN",    "Oriente",
  "LORETO",        "Oriente",
  "UCAYALI",       "Oriente",
  "MADRE DE DIOS", "Oriente"
)

# 5.1 Serie nacional (fila "Total" del BCRP)
serie_nacional <- panel_limpio %>%
  filter(clave == "TOTAL") %>%
  arrange(fecha) %>%
  mutate(
    ratio_intermediacion       = credito_total / depositos_total,
    dolarizacion_credito_pct   = (credito_me / credito_total) * 100,
    dolarizacion_depositos_pct = (depositos_me / depositos_total) * 100,
    var_anual_credito_pct      = (credito_total / lag(credito_total, 12) - 1) * 100,
    var_anual_depositos_pct    = (depositos_total / lag(depositos_total, 12) - 1) * 100
  )

if (nrow(serie_nacional) == 0) stop("No se encontró la serie 'Total' en los CSV.")

# 5.2 Panel de departamentos
panel_departamental <- panel_limpio %>%
  filter(clave != "TOTAL") %>%
  left_join(tabla_macrorregiones, by = "clave") %>%
  mutate(
    zona = if_else(clave %in% c("LIMA", "CALLAO"), "Lima y Callao", "Resto del Perú"),
    ratio_intermediacion       = credito_total / depositos_total,
    dolarizacion_credito_pct   = (credito_me / credito_total) * 100,
    dolarizacion_depositos_pct = (depositos_me / depositos_total) * 100,
    brecha_dolarizacion_pp     = dolarizacion_depositos_pct - dolarizacion_credito_pct
  ) %>%
  group_by(fecha) %>%
  mutate(
    part_credito_pct   = (credito_total / sum(credito_total)) * 100,
    part_depositos_pct = (depositos_total / sum(depositos_total)) * 100
  ) %>%
  ungroup() %>%
  arrange(departamento, fecha) %>%
  group_by(departamento) %>%
  mutate(
    var_anual_credito_pct   = (credito_total / lag(credito_total, 12) - 1) * 100,
    var_anual_depositos_pct = (depositos_total / lag(depositos_total, 12) - 1) * 100
  ) %>%
  ungroup()

# Control: todos los departamentos deben tener macrorregión
sin_macro <- panel_departamental %>% filter(is.na(macrorregion)) %>% distinct(departamento)
if (nrow(sin_macro) > 0) {
  print(sin_macro)
  stop("Estos departamentos no están en tabla_macrorregiones: revisar el nombre.")
}

# Control: la suma de departamentos debe coincidir con el Total del BCRP
panel_departamental %>%
  group_by(fecha) %>%
  summarise(suma_cred = sum(credito_total), suma_dep = sum(depositos_total), .groups = "drop") %>%
  inner_join(select(serie_nacional, fecha, credito_total, depositos_total), by = "fecha") %>%
  summarise(dif_max_credito   = max(abs(suma_cred - credito_total)),
            dif_max_depositos = max(abs(suma_dep - depositos_total)))

# Guardar bases limpias
write_excel_csv(panel_departamental, "data/processed/panel_financiero_departamental.csv")
write_excel_csv(serie_nacional,      "data/processed/serie_nacional.csv")


# 6. Análisis univariado: estadísticos y distribución ------------------

# Corte más reciente con datos completos (se calcula solo, no se escribe a mano)
fecha_corte  <- max(panel_departamental$fecha)
fecha_inicio <- min(panel_departamental$fecha)
corte_actual <- panel_departamental %>% filter(fecha == fecha_corte)

meses_largos <- c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio", "Julio",
                  "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre")
etiqueta_corte  <- paste(meses_largos[month(fecha_corte)], year(fecha_corte))
etiqueta_inicio <- paste(meses_largos[month(fecha_inicio)], year(fecha_inicio))
etiqueta_corte

# Atípicos por regla IQR (Lima sale atípico, pero se mantiene porque es un dato real)
corte_actual %>%
  mutate(q1 = quantile(credito_total, 0.25),
         q3 = quantile(credito_total, 0.75),
         atipico = credito_total > (q3 + 1.5 * (q3 - q1))) %>%
  filter(atipico) %>%
  select(departamento, credito_total, part_credito_pct)

corte_actual %>%
  select(credito_total, depositos_total, ratio_intermediacion,
         dolarizacion_credito_pct, dolarizacion_depositos_pct) %>%
  skim()

# Los estadísticos vistos en clase: media, mediana, sd, varianza,
# coeficiente de variación y los momentos 3 y 4 (asimetría y curtosis)
calcular_univariado <- function(df, nombre) {
  vars <- c("credito_total", "depositos_total", "ratio_intermediacion",
            "dolarizacion_credito_pct", "dolarizacion_depositos_pct", "brecha_dolarizacion_pp")
  map_dfr(vars, function(v) {
    x   <- df[[v]]
    q1  <- quantile(x, 0.25, na.rm = TRUE)
    q3  <- quantile(x, 0.75, na.rm = TRUE)
    iqr <- q3 - q1
    tibble(
      Alcance      = nombre,
      Variable     = v,
      N            = sum(!is.na(x)),
      Media        = round(mean(x, na.rm = TRUE), 2),
      Mediana      = round(median(x, na.rm = TRUE), 2),
      Desv_Est     = round(sd(x, na.rm = TRUE), 2),
      Varianza     = round(var(x, na.rm = TRUE), 2),
      CV_pct       = round(sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE) * 100, 2),
      Asimetria    = round(moments::skewness(x, na.rm = TRUE), 2),
      Curtosis     = round(moments::kurtosis(x, na.rm = TRUE), 2),   # normal = 3
      Min          = round(min(x, na.rm = TRUE), 2),
      Q1           = round(as.numeric(q1), 2),
      Q3           = round(as.numeric(q3), 2),
      Max          = round(max(x, na.rm = TRUE), 2),
      Atipicos_IQR = sum(x < (q1 - 1.5 * iqr) | x > (q3 + 1.5 * iqr), na.rm = TRUE)
    )
  })
}

sin_lima <- filter(corte_actual, clave != "LIMA")

tabla1_univariados <- bind_rows(
  calcular_univariado(corte_actual,
                      paste0("Corte ", etiqueta_corte, " (N=", nrow(corte_actual), ")")),
  calcular_univariado(sin_lima,
                      paste0("Corte ", etiqueta_corte, " sin Lima (N=", nrow(sin_lima), ")")),
  calcular_univariado(panel_departamental,
                      paste0("Panel ", etiqueta_inicio, " - ", etiqueta_corte,
                             " (N=", nrow(panel_departamental), ")"))
)
print(tabla1_univariados, n = Inf, width = Inf)

# 6.1 Estilo común de todos los gráficos
paleta_macro <- c(
  "Lima y Callao" = "#1B365D",
  "Norte"         = "#2E86AB",
  "Sur"           = "#4A7C59",
  "Centro"        = "#E07A5F",
  "Oriente"       = "#C1121F"
)

tema_graf <- theme_minimal(base_size = 11) +
  theme(
    plot.title       = element_text(face = "bold", size = 13, color = "#111827"),
    plot.subtitle    = element_text(size = 9.5, color = "#4B5563", margin = margin(b = 10)),
    plot.caption     = element_text(size = 8.5, color = "#6B7280", hjust = 0, margin = margin(t = 10)),
    panel.grid.minor = element_blank(),
    legend.position  = "bottom",
    legend.title     = element_text(face = "bold", size = 9.5)
  )

fuente <- "Fuente: Banco Central de Reserva del Perú (BCRPData). Elaboración propia."

# Gráfico 1 (univariado): distribución del crédito por departamento.
# Como en clase, se usa escala logarítmica porque la variable es muy asimétrica.
g1 <- ggplot(corte_actual, aes(x = credito_total)) +
  geom_histogram(bins = 10, fill = "steelblue", color = "white") +
  geom_vline(xintercept = median(corte_actual$credito_total),
             linetype = "dashed", color = "#111827") +
  scale_x_log10(labels = label_comma()) +
  labs(
    title    = "Distribución del crédito directo por departamento",
    subtitle = paste0(etiqueta_corte, ", ", nrow(corte_actual), " jurisdicciones. Eje X en escala logarítmica.\n",
                      "Línea punteada = mediana."),
    x        = "Crédito directo total (millones S/, escala log)",
    y        = "Número de departamentos",
    caption  = fuente
  ) +
  tema_graf
print(g1)


# 7. Tablas resumen ----------------------------------------------------

# 7.1 Ranking departamental y cambio desde el inicio del periodo
corte_inicial <- panel_departamental %>%
  filter(fecha == fecha_inicio) %>%
  select(clave, cred_inicio = credito_total, dep_inicio = depositos_total,
         dol_cred_inicio = dolarizacion_credito_pct)

tabla2_ranking <- corte_actual %>%
  left_join(corte_inicial, by = "clave") %>%
  mutate(
    crec_acum_credito_pct   = (credito_total / cred_inicio - 1) * 100,
    crec_acum_depositos_pct = (depositos_total / dep_inicio - 1) * 100,
    cambio_dol_credito_pp   = dolarizacion_credito_pct - dol_cred_inicio
  ) %>%
  arrange(desc(credito_total)) %>%
  select(departamento, macrorregion, credito_total, depositos_total,
         part_credito_pct, part_depositos_pct, ratio_intermediacion,
         dolarizacion_credito_pct, dolarizacion_depositos_pct,
         crec_acum_credito_pct, crec_acum_depositos_pct, cambio_dol_credito_pp) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))
print(tabla2_ranking, n = Inf, width = Inf)

# 7.2 Resumen por macrorregión
tabla3_macrorregiones <- corte_actual %>%
  group_by(macrorregion) %>%
  summarise(
    n_deptos        = n(),
    credito_total   = sum(credito_total),
    depositos_total = sum(depositos_total),
    credito_me      = sum(credito_me),
    depositos_me    = sum(depositos_me),
    .groups = "drop"
  ) %>%
  mutate(
    part_credito_pct           = (credito_total / sum(credito_total)) * 100,
    part_depositos_pct         = (depositos_total / sum(depositos_total)) * 100,
    ratio_intermediacion       = credito_total / depositos_total,
    dolarizacion_credito_pct   = (credito_me / credito_total) * 100,
    dolarizacion_depositos_pct = (depositos_me / depositos_total) * 100
  ) %>%
  arrange(desc(credito_total)) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))
print(tabla3_macrorregiones, width = Inf)

# 7.3 Evolución nacional (diciembre de cada año + último corte)
tabla4_evolucion_nacional <- serie_nacional %>%
  filter(mes == 12 | fecha == fecha_corte) %>%
  select(periodo_bcrp, fecha, credito_mn, credito_me, credito_total,
         depositos_mn, depositos_me, depositos_total,
         ratio_intermediacion, dolarizacion_credito_pct, dolarizacion_depositos_pct) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))
print(tabla4_evolucion_nacional, n = Inf, width = Inf)


# 8. Gráficos univariados y bivariados ---------------------------------

# Gráfico 2 (univariado en el tiempo): crédito y depósitos a nivel nacional
g2_datos <- serie_nacional %>%
  select(fecha, `Crédito directo total` = credito_total, `Depósitos totales` = depositos_total) %>%
  pivot_longer(-fecha, names_to = "indicador", values_to = "millones_soles")

g2 <- ggplot(g2_datos, aes(x = fecha, y = millones_soles / 1000,
                           color = indicador, linetype = indicador)) +
  geom_line(linewidth = 1.1) +
  geom_vline(xintercept = as.Date("2020-03-01"), linetype = "dotted", color = "#6B7280") +
  annotate("text", x = as.Date("2020-05-01"),
           y = max(g2_datos$millones_soles) / 1000 * 0.97,   # posición calculada, no a mano
           label = "COVID-19 y\nReactiva Perú", hjust = 0, vjust = 1, size = 3.2, color = "#4B5563") +
  scale_color_manual(values = c("Crédito directo total" = "#1B365D", "Depósitos totales" = "#2E86AB")) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title    = "Crédito directo y depósitos del sistema financiero peruano",
    subtitle = paste0("Saldos mensuales a fin de periodo, miles de millones de S/ (",
                      etiqueta_inicio, " - ", etiqueta_corte, ")"),
    x = "Periodo mensual", y = "Miles de millones de soles (S/)",
    color = NULL, linetype = NULL, caption = fuente
  ) +
  tema_graf
print(g2)

# Gráfico 3 (univariado por categoría): crédito por departamento sin Lima
lima_corte <- corte_actual %>% filter(clave == "LIMA")

g3_datos <- sin_lima %>%
  mutate(departamento = fct_reorder(departamento, credito_total))

g3 <- ggplot(g3_datos, aes(x = credito_total, y = departamento, fill = macrorregion)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = paste0("S/ ", comma(round(credito_total, 0)), " M")),
            hjust = -0.1, size = 2.8, color = "#1F2937") +
  scale_fill_manual(values = paleta_macro) +
  scale_x_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.22))) +
  labs(
    title    = paste0("Crédito directo por departamento sin Lima (", etiqueta_corte, ")"),
    subtitle = sprintf("Lima concentra S/ %s millones (%.1f%% del total) y se excluye para que se vea la brecha regional",
                       comma(round(lima_corte$credito_total)), lima_corte$part_credito_pct),
    x = "Millones de soles (S/)", y = NULL, fill = "Macrorregión", caption = fuente
  ) +
  tema_graf
print(g3)

# Gráfico 4 (bivariado numérica vs categórica): ratio crédito/depósitos por macrorregión
g4_datos <- corte_actual %>%
  mutate(macrorregion = factor(macrorregion,
                               levels = c("Oriente", "Norte", "Centro", "Sur", "Lima y Callao")))

g4 <- ggplot(g4_datos, aes(x = macrorregion, y = ratio_intermediacion, fill = macrorregion)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "#6B7280") +
  geom_boxplot(alpha = 0.75, width = 0.55, outlier.shape = NA) +
  geom_jitter(width = 0.12, size = 2.2, alpha = 0.85, color = "#111827") +
  scale_fill_manual(values = paleta_macro, guide = "none") +
  labs(
    title    = "Ratio de intermediación (Crédito / Depósitos) por macrorregión",
    subtitle = paste0(etiqueta_corte, ", ", nrow(corte_actual),
                      " jurisdicciones. Mayor a 1 = se presta más de lo que se capta localmente"),
    x = "Macrorregión", y = "Crédito / Depósitos (veces)", caption = fuente
  ) +
  tema_graf
print(g4)

# Gráfico 5 (bivariado numérica vs numérica): tamaño de depósitos vs ratio
cor_log_ratio <- cor.test(log10(corte_actual$depositos_total), corte_actual$ratio_intermediacion)

g5 <- ggplot(corte_actual, aes(x = depositos_total, y = ratio_intermediacion, color = macrorregion)) +
  geom_hline(yintercept = 1, linetype = "dotted", color = "#6B7280") +
  geom_smooth(aes(group = 1), method = "lm", formula = y ~ x, se = FALSE,
              linetype = "dashed", color = "#374151", linewidth = 0.8) +
  geom_point(size = 3.2, alpha = 0.9) +
  geom_text_repel(aes(label = departamento), size = 2.8, show.legend = FALSE, max.overlaps = Inf) +
  scale_x_log10(labels = label_comma()) +
  scale_color_manual(values = paleta_macro) +
  labs(
    title    = paste0("Volumen de depósitos y ratio de intermediación (", etiqueta_corte, ")"),
    subtitle = sprintf("Depósitos en escala logarítmica. Correlación r = %.2f (p = %.4f)",
                       cor_log_ratio$estimate, cor_log_ratio$p.value),
    x = "Depósitos totales (millones S/, escala log)", y = "Crédito / Depósitos (veces)",
    color = "Macrorregión", caption = fuente
  ) +
  tema_graf
print(g5)

# Gráfico 6 (bivariado): dolarización de depósitos vs dolarización del crédito
cor_dol  <- cor.test(corte_actual$dolarizacion_depositos_pct, corte_actual$dolarizacion_credito_pct)
n_bajo45 <- sum(corte_actual$dolarizacion_credito_pct < corte_actual$dolarizacion_depositos_pct)

g6 <- ggplot(corte_actual, aes(x = dolarizacion_depositos_pct, y = dolarizacion_credito_pct,
                               color = macrorregion)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dotted", color = "#9CA3AF") +
  geom_smooth(aes(group = 1), method = "lm", formula = y ~ x, se = FALSE,
              linetype = "dashed", color = "#374151", linewidth = 0.8) +
  geom_point(size = 3.2, alpha = 0.9) +
  geom_text_repel(aes(label = departamento), size = 2.8, show.legend = FALSE, max.overlaps = Inf) +
  scale_color_manual(values = paleta_macro) +
  labs(
    title    = paste0("Dolarización de depósitos vs. dolarización del crédito (", etiqueta_corte, ")"),
    subtitle = sprintf("%d de %d departamentos están bajo la línea de 45° (ahorro más dolarizado que el crédito). r = %.2f",
                       n_bajo45, nrow(corte_actual), cor_dol$estimate),
    x = "Dolarización de depósitos (%)", y = "Dolarización del crédito (%)",
    color = "Macrorregión", caption = fuente
  ) +
  tema_graf
print(g6)

# Gráfico 7 (bivariado en el tiempo): dolarización del crédito por macrorregión
g7_datos <- panel_departamental %>%
  group_by(fecha, macrorregion) %>%
  summarise(dolarizacion_credito_pct = (sum(credito_me) / sum(credito_total)) * 100,
            .groups = "drop")

g7 <- ggplot(g7_datos, aes(x = fecha, y = dolarizacion_credito_pct, color = macrorregion)) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = paleta_macro) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    title    = "Desdolarización del crédito por macrorregión",
    subtitle = paste0("% del crédito en moneda extranjera (", etiqueta_inicio, " - ", etiqueta_corte, ")"),
    x = "Periodo mensual", y = "Dolarización del crédito (%)",
    color = "Macrorregión", caption = fuente
  ) +
  tema_graf
print(g7)


# 9. Priorización del segmento -----------------------------------------
# Criterio: departamentos fuera de Lima y Callao cuyo crédito es MENOR que sus
# depósitos (ratio < 1). Ahí el ahorro local no se presta localmente: es el
# segmento con oportunidad de expandir crédito regional.
# (Igual que en clase con ifelse: se resalta solo el grupo que cumple la condición)

umbral_ratio <- 1

seg_prior <- "Priorizado: depósitos > crédito"
seg_resto <- "Resto: crédito >= depósitos"
seg_lima  <- "Lima y Callao (referencia)"

segmentos <- corte_actual %>%
  mutate(segmento = case_when(
    zona == "Lima y Callao"             ~ seg_lima,
    ratio_intermediacion < umbral_ratio ~ seg_prior,
    TRUE                                ~ seg_resto
  )) %>%
  select(clave, segmento)

deptos_priorizados <- corte_actual %>%
  inner_join(segmentos, by = "clave") %>%
  filter(segmento == seg_prior) %>%
  pull(departamento)

if (length(deptos_priorizados) == 0) {
  stop("Ningún departamento cumple ratio < umbral_ratio: cambiar el umbral o el criterio.")
}
deptos_priorizados

g8_datos <- corte_actual %>%
  left_join(segmentos, by = "clave") %>%
  mutate(departamento = fct_reorder(departamento, ratio_intermediacion))

# ¿Cuánto ahorro y cuánto crédito tiene cada segmento?
resumen_segmentos <- g8_datos %>%
  group_by(segmento) %>%
  summarise(
    n_deptos           = n(),
    part_credito_pct   = round(sum(part_credito_pct), 2),
    part_depositos_pct = round(sum(part_depositos_pct), 2),
    ratio_agregado     = round(sum(credito_total) / sum(depositos_total), 2),
    .groups = "drop"
  )
print(resumen_segmentos)

tabla7_segmento_priorizado <- g8_datos %>%
  filter(segmento == seg_prior) %>%
  arrange(ratio_intermediacion) %>%
  mutate(departamento = as.character(departamento)) %>%
  select(departamento, macrorregion, credito_total, depositos_total, ratio_intermediacion,
         part_credito_pct, part_depositos_pct, dolarizacion_credito_pct) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))
print(tabla7_segmento_priorizado, n = Inf, width = Inf)

# Gráfico 8 (priorización): ranking del ratio con el segmento resaltado
g8 <- ggplot(g8_datos, aes(x = ratio_intermediacion, y = departamento, fill = segmento)) +
  geom_col(width = 0.72) +
  geom_vline(xintercept = umbral_ratio, linetype = "dashed", color = "#111827") +
  geom_text(aes(label = number(ratio_intermediacion, accuracy = 0.01)),
            hjust = -0.15, size = 2.8, color = "#1F2937") +
  scale_fill_manual(values = setNames(c("#C1121F", "#9CA3AF", "#1B365D"),
                                      c(seg_prior, seg_resto, seg_lima))) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(
    title    = "Priorización: departamentos que prestan menos de lo que captan",
    subtitle = paste0("Ratio Crédito / Depósitos, ", etiqueta_corte,
                      ". Rojo = segmento priorizado (ratio < ", umbral_ratio, ")"),
    x = "Crédito / Depósitos (veces)", y = NULL, fill = NULL, caption = fuente
  ) +
  tema_graf
print(g8)


# 10. Mapa del ratio de intermediación ---------------------------------
# Pseudocódigo (como en clase): descargar mapa GADM nivel 1 (departamentos) ->
# convertir a sf -> crear la misma clave sin tildes -> unir mapa + datos
# (siempre el MAPA a la izquierda del left_join para no perder la geometría)
# La primera vez necesita internet; luego lo lee desde data/raw/mapas.

mapa_raw <- geodata::gadm(country = "PER", level = 1, path = "data/raw/mapas")
if (is.null(mapa_raw)) stop("No se pudo descargar el mapa: revisar la conexión a internet.")

mapa_peru <- st_as_sf(mapa_raw) %>%
  mutate(
    clave = normalizar(NAME_1),
    # GADM separa "Lima" y "Lima Province" (Lima Metropolitana); el BCRP los reporta juntos
    clave = if_else(str_starts(clave, "LIMA"), "LIMA", clave)
  )

datos_mapa <- g8_datos %>%
  mutate(departamento = as.character(departamento)) %>%
  select(clave, departamento, ratio_intermediacion, segmento)

# Control: departamentos de los datos que no encontraron polígono (debe salir vacío)
anti_join(datos_mapa, st_drop_geometry(mapa_peru), by = "clave")

mapa_datos     <- mapa_peru %>% left_join(datos_mapa, by = "clave")
etiquetas_mapa <- mapa_datos %>% distinct(clave, .keep_all = TRUE)   # una etiqueta por departamento

# Gráfico 9 (mapa). Puede salir un aviso de st_point_on_surface: es advertencia, no error.
g9 <- ggplot(mapa_datos) +
  geom_sf(aes(fill = ratio_intermediacion), color = "white", linewidth = 0.2) +
  geom_sf_text(data = etiquetas_mapa,
               aes(label = paste0(departamento, "\n", number(ratio_intermediacion, accuracy = 0.01))),
               size = 2.3, color = "#111827") +
  scale_fill_gradient2(low = "#C1121F", mid = "#F7F7F7", high = "#1B365D",
                       midpoint = umbral_ratio, name = "Crédito /\nDepósitos") +
  labs(
    title    = "Distribución geográfica del ratio de intermediación",
    subtitle = paste0(etiqueta_corte, ". Rojo = el departamento presta menos de lo que capta (ratio < 1)"),
    caption  = fuente
  ) +
  theme_void(base_size = 11) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 9.5, color = "#4B5563"),
    plot.caption  = element_text(size = 8.5, color = "#6B7280", hjust = 0),
    legend.position = "right"
  )
print(g9)


# 11. Análisis final: relación entre las variables elegidas ------------
# Pseudocódigo: para cada par de variables -> correlación de Pearson (lineal)
# y de Spearman (por rangos, robusta a atípicos como Lima) -> tabla

fila_cor <- function(x, y, nombre) {
  p <- cor.test(x, y, method = "pearson")
  s <- cor.test(x, y, method = "spearman", exact = FALSE)
  tibble(
    Relacion     = nombre,
    N            = sum(complete.cases(x, y)),
    r_Pearson    = round(unname(p$estimate), 3),
    p_Pearson    = signif(p$p.value, 3),
    rho_Spearman = round(unname(s$estimate), 3),
    p_Spearman   = signif(s$p.value, 3)
  )
}

resto_peru <- corte_actual %>% filter(zona == "Resto del Perú")

tabla5_correlaciones <- bind_rows(
  fila_cor(log10(corte_actual$depositos_total), log10(corte_actual$credito_total),
           "log10(Depósitos) vs log10(Crédito) - todas las jurisdicciones"),
  fila_cor(log10(resto_peru$depositos_total), log10(resto_peru$credito_total),
           "log10(Depósitos) vs log10(Crédito) - sin Lima y Callao"),
  fila_cor(log10(corte_actual$depositos_total), corte_actual$ratio_intermediacion,
           "log10(Depósitos) vs Ratio Crédito/Depósitos"),
  fila_cor(corte_actual$dolarizacion_depositos_pct, corte_actual$dolarizacion_credito_pct,
           "Dolarización depósitos vs Dolarización crédito"),
  fila_cor(log10(corte_actual$credito_total), corte_actual$dolarizacion_credito_pct,
           "log10(Crédito) vs Dolarización crédito")
)
print(tabla5_correlaciones, width = Inf)

# Diferencias entre macrorregiones (Kruskal-Wallis: no paramétrica, muestras pequeñas)
kw_ratio <- kruskal.test(ratio_intermediacion ~ macrorregion, data = corte_actual)
kw_dol   <- kruskal.test(dolarizacion_credito_pct ~ macrorregion, data = corte_actual)

tabla6_kruskal <- tibble(
  Prueba      = c("Ratio Crédito/Depósitos por macrorregión",
                  "Dolarización del crédito por macrorregión"),
  H           = round(c(kw_ratio$statistic, kw_dol$statistic), 3),
  gl          = c(kw_ratio$parameter, kw_dol$parameter),
  p_valor     = signif(c(kw_ratio$p.value, kw_dol$p.value), 3)
)
print(tabla6_kruskal)

# Gráfico 10 (análisis final): ¿la brecha del segmento es reciente o persistente?
g10_datos <- panel_departamental %>%
  left_join(segmentos, by = "clave") %>%
  group_by(fecha, segmento) %>%
  summarise(ratio = sum(credito_total) / sum(depositos_total), .groups = "drop")

g10 <- ggplot(g10_datos, aes(x = fecha, y = ratio, color = segmento)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "#6B7280") +
  geom_line(linewidth = 1.1) +
  scale_color_manual(values = setNames(c("#C1121F", "#9CA3AF", "#1B365D"),
                                       c(seg_prior, seg_resto, seg_lima))) +
  labs(
    title    = "Evolución del ratio Crédito / Depósitos por segmento",
    subtitle = paste0("Ratio agregado de cada grupo, ", etiqueta_inicio, " - ", etiqueta_corte,
                      " (segmentos definidos con el corte de ", etiqueta_corte, ")"),
    x = "Periodo mensual", y = "Crédito / Depósitos (veces)", color = NULL, caption = fuente
  ) +
  tema_graf
print(g10)


# 12. Exportar tablas y gráficos ---------------------------------------

write_excel_csv(tabla1_univariados,          "outputs/tablas/tabla1_estadisticos_univariados.csv")
write_excel_csv(tabla2_ranking,              "outputs/tablas/tabla2_ranking_departamentos.csv")
write_excel_csv(tabla3_macrorregiones,       "outputs/tablas/tabla3_resumen_macrorregiones.csv")
write_excel_csv(tabla4_evolucion_nacional,   "outputs/tablas/tabla4_evolucion_nacional.csv")
write_excel_csv(tabla5_correlaciones,        "outputs/tablas/tabla5_correlaciones.csv")
write_excel_csv(tabla6_kruskal,              "outputs/tablas/tabla6_kruskal_wallis.csv")
write_excel_csv(tabla7_segmento_priorizado,  "outputs/tablas/tabla7_segmento_priorizado.csv")

# write_excel_csv() guarda en UTF-8 con marca BOM para que Excel lea bien las
# tildes (Junín, Huánuco). Igual, en un Excel en español que separa con punto y
# coma el CSV sale en una sola columna; por eso también se guarda este .xlsx
# con todas las tablas (una hoja por tabla), que se abre bien con doble clic.
writexl::write_xlsx(
  list(univariados    = tabla1_univariados,
       ranking        = tabla2_ranking,
       macrorregiones = tabla3_macrorregiones,
       evolucion      = tabla4_evolucion_nacional,
       correlaciones  = tabla5_correlaciones,
       kruskal        = tabla6_kruskal,
       segmento       = tabla7_segmento_priorizado),
  "outputs/tablas/tablas_resultados.xlsx"
)

ggsave("outputs/graficos/g01_histograma_credito.png",            g1,  width = 9,  height = 5.5, dpi = 300, bg = "white")
ggsave("outputs/graficos/g02_evolucion_credito_depositos.png",   g2,  width = 10, height = 5.5, dpi = 300, bg = "white")
ggsave("outputs/graficos/g03_ranking_credito_sin_lima.png",      g3,  width = 10, height = 7.2, dpi = 300, bg = "white")
ggsave("outputs/graficos/g04_boxplot_ratio_macrorregion.png",    g4,  width = 9.5, height = 5.5, dpi = 300, bg = "white")
ggsave("outputs/graficos/g05_depositos_vs_ratio.png",            g5,  width = 10, height = 6,   dpi = 300, bg = "white")
ggsave("outputs/graficos/g06_dolarizacion_dep_vs_cred.png",      g6,  width = 10, height = 6,   dpi = 300, bg = "white")
ggsave("outputs/graficos/g07_dolarizacion_macrorregion.png",     g7,  width = 10, height = 5.5, dpi = 300, bg = "white")
ggsave("outputs/graficos/g08_priorizacion_segmento.png",         g8,  width = 10, height = 7.2, dpi = 300, bg = "white")
ggsave("outputs/graficos/g09_mapa_ratio_intermediacion.png",     g9,  width = 8,  height = 9.5, dpi = 300, bg = "white")
ggsave("outputs/graficos/g10_evolucion_ratio_segmentos.png",     g10, width = 10, height = 5.5, dpi = 300, bg = "white")

cat("\nListo: tablas en outputs/tablas y gráficos en outputs/graficos\n")
